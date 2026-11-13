;;; anvil-web.el --- Web API wrappers (X/Twitter, Reddit) -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Anvil contributors

;; Author: Anvil contributors
;; Keywords: http, twitter, reddit, tools
;; Package-Requires: ((emacs "28.1"))
;; Version: 0.1.0

;;; Commentary:

;; Small, focused wrappers around a handful of public web endpoints that
;; `anvil-http' alone does not normalise.  The goal is not "a generic web
;; client" - it is to remove a class of recurring tool-use patterns that
;; otherwise show up as curl + jq + parsing loops in agent transcripts.
;;
;; Currently provided:
;;
;;   * `anvil-web-tweet-fetch' - fetch a single tweet by numeric ID via the
;;     public Twitter syndication endpoint (no auth, no token), and return a
;;     normalised plist.  Works for tweets that X WebFetch can't reach.
;;
;;   * `anvil-web-reddit-thread' - fetch a Reddit thread (title + OP body +
;;     top-N comments) from either a canonical `/comments/<id>/...' URL or a
;;     short `/r/<sub>/s/<hash>' share URL, which requires a redirect-resolve
;;     step before appending `.json'.
;;
;; Both tools go through `anvil-http-get' so caching, retry/backoff and the
;; scheme allow-list come for free.  A browser-ish User-Agent is attached by
;; default since Reddit and a few others return 403 to bare
;; `Mozilla-only' / libcurl-style UAs.

;;; Code:

(require 'anvil-http)
(require 'anvil-server)
(require 'cl-lib)
(require 'json)
(require 'xml)
(require 'subr-x)
(require 'seq)

(declare-function libxml-parse-xml-region "xml.c"
                  (&optional start end base-url discard-comments))
(declare-function libxml-available-p "xml.c" ())

(defgroup anvil-web nil
  "Normalised wrappers around a few public web endpoints."
  :group 'anvil
  :prefix "anvil-web-")

(defcustom anvil-web-default-user-agent
  "Mozilla/5.0 (Macintosh; Intel Mac OS X 10_15_7) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/120.0 Safari/537.36"
  "Default User-Agent for `anvil-web' requests.
Reddit and various CDN-fronted endpoints respond 403 to libcurl or
empty UAs, so we present as a generic desktop browser by default.
Callers can override with the :user-agent argument."
  :type 'string
  :group 'anvil-web)

(defcustom anvil-web-default-timeout-sec 15
  "Default per-request timeout (seconds) for `anvil-web' tools."
  :type 'integer
  :group 'anvil-web)

(defcustom anvil-web-reddit-default-top-n 10
  "Default number of top-level comments returned by `anvil-web-reddit-thread'."
  :type 'integer
  :group 'anvil-web)

;; Reddit routes: OAuth (when credentials exist) -> legacy .json -> RSS.

(defcustom anvil-web-reddit-credentials-file
  (expand-file-name "anvil/reddit-oauth.json"
                    (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "JSON file with Reddit \"script\" app credentials, kept outside the repo.
Keys: `client_id', `client_secret' and optionally `username' (used only
in the User-Agent).  A missing or unreadable file silently skips the
OAuth route of `anvil-web-reddit-thread'."
  :type 'file
  :group 'anvil-web)

(defcustom anvil-web-reddit-user-agent nil
  "User-Agent for Reddit API / RSS requests, or nil to build one.
The built value is \"emacs:anvil-web:1.0 (by /u/<username>)\" when the
credentials file names a username, else \"emacs:anvil-web:1.0\"."
  :type '(choice (const :tag "Build automatically" nil) string)
  :group 'anvil-web)

(defcustom anvil-web-reddit-total-budget-sec 25
  "Wall-clock budget (seconds) for one `anvil-web-reddit-thread' call.
Kept below the 30s MCP tool timeout.  Per-request timeouts and 429
waits are clamped to what is left, and routes are skipped once spent."
  :type 'integer
  :group 'anvil-web)

(defcustom anvil-web-reddit-routes '(oauth rss json)
  "Routes `anvil-web-reddit-thread' tries, in order.
Symbols: `oauth' (skipped silently without a credentials file), `rss'
and `json' (the legacy endpoint, currently blocked from many hosts).
Unknown symbols are ignored."
  :type '(repeat (choice (const oauth) (const rss) (const json)))
  :group 'anvil-web)

(defcustom anvil-web-reddit-cache-ttl-sec 600
  "Seconds a successful `anvil-web-reddit-thread' result is reused.
0 disables the in-memory cache.  Failures are never cached."
  :type 'integer
  :group 'anvil-web)

(defcustom anvil-web-reddit-rss-max-wait-sec 30
  "Upper bound (seconds) on one `Retry-After' wait in the RSS fallback."
  :type 'integer
  :group 'anvil-web)

(defcustom anvil-web-reddit-rss-retries 1
  "Maximum number of HTTP 429 retries in the RSS fallback."
  :type 'integer
  :group 'anvil-web)

(defconst anvil-web--server-id "emacs-eval"
  "MCP server id under which `anvil-web' tools register.
Matches the id used by `anvil-http', `anvil-file', etc. so that all
anvil MCP tools end up on the same transport.")

;;;; --- internal HTTP + JSON helpers --------------------------------------
;;
;; All anvil-web fetches pass `:skip-robots-check t' to `anvil-http-get'.
;; These tools are first-party wrappers around specific public endpoints
;; (Reddit `.json', Twitter syndication, ...) that the user invokes one
;; URL at a time through a browser-style User-Agent.  Reddit's robots.txt
;; in particular blocks every UA except a small allow-list, so the
;; default robots-aware path raises `user-error' before any network
;; round-trip and the dedicated tool ends up unable to reach its own
;; target endpoint.  The opt-out is scoped to this module.

(defun anvil-web--merge-ua (headers user-agent)
  "Return HEADERS alist with a User-Agent entry guaranteed.
USER-AGENT (nil → default) wins over any UA already in HEADERS."
  (let* ((ua (or user-agent anvil-web-default-user-agent))
         (stripped (cl-remove-if
                    (lambda (h)
                      (and (consp h) (stringp (car h))
                           (string-equal-ignore-case (car h) "User-Agent")))
                    headers)))
    (cons (cons "User-Agent" ua) stripped)))

(cl-defun anvil-web--http-json (url &key headers user-agent
                                    (timeout-sec anvil-web-default-timeout-sec)
                                    (no-cache t)
                                    accept)
  "GET URL through `anvil-http-get' and return its body parsed as JSON.
Signals a user-error for non-2xx status or invalid JSON payloads.
Returns whatever `json-parse-string' produces (plists + vectors)."
  (let* ((merged (anvil-web--merge-ua headers user-agent))
         (resp (anvil-http-get url
                               :headers merged
                               :accept (or accept "application/json")
                               :timeout-sec timeout-sec
                               :no-cache no-cache
                               :skip-robots-check t))
         (status (plist-get resp :status))
         (body (plist-get resp :body)))
    (unless (and (integerp status) (>= status 200) (< status 300))
      (user-error "anvil-web: HTTP %s for %s" status url))
    (unless (and (stringp body) (not (string-empty-p body)))
      (user-error "anvil-web: empty body from %s" url))
    (condition-case err
        (json-parse-string body
                           :object-type 'plist
                           :null-object nil
                           :false-object nil)
      (error
       (user-error "anvil-web: JSON parse failed for %s: %s"
                   url (error-message-string err))))))

(defun anvil-web--resolve-redirect (url &optional user-agent)
  "GET URL via `anvil-http-get' and return `:final-url' after redirects.
Used for Reddit `/s/<hash>' share links that only resolve via redirect.
Returns URL unchanged if the server didn't redirect."
  (let* ((resp (anvil-http-get url
                               :headers (anvil-web--merge-ua nil user-agent)
                               :accept "text/html"
                               :timeout-sec anvil-web-default-timeout-sec
                               :no-cache t
                               :skip-robots-check t))
         (final (plist-get resp :final-url)))
    (or (and (stringp final) (not (string-empty-p final)) final)
        url)))

;;;; --- tweet -------------------------------------------------------------

(defconst anvil-web--tweet-syndication-url
  "https://cdn.syndication.twimg.com/tweet-result?id=%s&token=x"
  "Public syndication endpoint for tweet-by-id retrieval.
Requires no OAuth; the `token' query parameter is a deliberate
placeholder the endpoint accepts.  Returns a single-tweet JSON
document (no thread traversal).")

(defun anvil-web--tweet-normalise (json tweet-id)
  "Flatten the syndication response JSON into a stable plist.
Fields that the caller is likely to want are exposed at the top level;
the raw response is returned under `:raw' for anything else."
  (let* ((user (plist-get json :user))
         (quoted (plist-get json :quoted_tweet))
         (quoted-user (and quoted (plist-get quoted :user)))
         (article (plist-get json :article))
         (entities (plist-get json :entities))
         (url-entries (and entities (plist-get entities :urls)))
         (screen (and user (plist-get user :screen_name))))
    (list
     :id tweet-id
     :url (format "https://x.com/%s/status/%s" (or screen "i") tweet-id)
     :text (plist-get json :text)
     :lang (plist-get json :lang)
     :created-at (plist-get json :created_at)
     :favorite-count (plist-get json :favorite_count)
     :conversation-count (plist-get json :conversation_count)
     :possibly-sensitive (plist-get json :possibly_sensitive)
     :user-name (and user (plist-get user :name))
     :screen-name screen
     :is-blue-verified (and user (plist-get user :is_blue_verified))
     :quoted-screen-name (and quoted-user (plist-get quoted-user :screen_name))
     :quoted-text (and quoted (plist-get quoted :text))
     :article-id (and article (plist-get article :rest_id))
     :article-title (and article (plist-get article :title))
     :article-preview-text (and article (plist-get article :preview_text))
     :expanded-urls
     (cl-loop for u across (or url-entries [])
              for expanded = (plist-get u :expanded_url)
              when expanded collect expanded)
     :raw json)))

(defun anvil-web-tweet-fetch (tweet_id)
  "Fetch a tweet by TWEET_ID and return a normalised plist.
Uses the public syndication API: no authentication, no rate-limit
headers, no thread traversal.  The response is a single tweet - for
thread continuations, call the tool once per reply id.

MCP Parameters:
  tweet_id - Numeric Twitter/X status id as a string of digits,
             e.g. \"2046898117241635240\".

Returns a plist with at least:
  :id :url :text :lang :created-at :user-name :screen-name
  :favorite-count :quoted-text :quoted-screen-name :article-title
  :article-preview-text :expanded-urls :raw

The tool bypasses the `anvil-http' cache (syndication is cheap and
near-realtime accuracy is preferred for social-media content)."
  (anvil-server-with-error-handling
   (let ((id (cond ((and (stringp tweet_id)
                         (string-match-p "\\`[0-9]+\\'" tweet_id))
                    tweet_id)
                   ((integerp tweet_id) (number-to-string tweet_id))
                   (t (user-error
                       "anvil-web-tweet-fetch: tweet_id must be digit string, got %S"
                       tweet_id)))))
     (let* ((url (format anvil-web--tweet-syndication-url id))
            (json (anvil-web--http-json url)))
       (anvil-web--tweet-normalise json id)))))

;;;; --- reddit ------------------------------------------------------------

(defun anvil-web--reddit-canonicalize (url)
  "Return a canonical `/r/<sub>/comments/<id>/slug/' URL for URL.
Resolves the `/r/<sub>/s/<hash>' share-link form via one redirect
fetch.  If URL is already canonical (or any other reddit URL with a
`/comments/' segment), it is returned stripped of query parameters."
  (unless (stringp url)
    (user-error "anvil-web-reddit: url must be a string, got %S" url))
  (let* ((base url))
    (when (string-match "\\b\\(reddit\\.com\\)/r/[^/]+/s/" url)
      (setq base
            (condition-case err
                (anvil-web--resolve-redirect url)
              (error
               (anvil-web--reddit-guidance
                (list (format "share-link redirect: %s"
                              (error-message-string err))))))))
    (let* ((no-query (replace-regexp-in-string "[?#].*\\'" "" base)))
      (unless (string-match-p "/comments/[^/]+/" no-query)
        (user-error
         "anvil-web-reddit: could not resolve canonical comments URL from %s"
         url))
      no-query)))

(defun anvil-web--reddit-normalise-comments (com-children top-n)
  "Turn Reddit's `t1' children vector into a list of plists, capped at TOP-N.
Comments with nil :body (deleted / mod-removed / MoreComments sentinels)
are skipped.  Scores appear as reported by the API (may be fuzzed)."
  (let (out)
    (cl-loop for c across (or com-children [])
             for d = (plist-get c :data)
             for body = (and d (plist-get d :body))
             when (and (stringp body) (not (string-empty-p body)))
             do (push (list :author (plist-get d :author)
                            :score (plist-get d :score)
                            :body body
                            :created-utc (plist-get d :created_utc))
                      out))
    (setq out (nreverse out))
    (if (and (integerp top-n) (>= top-n 0))
        (seq-take out top-n)
      out)))

(defvar anvil-web--reddit-cache nil
  "Alist ((ID . TOP-N) . (FETCHED-AT . RESULT-PLIST)) of recent successes.")

(defun anvil-web--reddit-now ()
  "Current time in seconds (a seam for tests)."
  (float-time))

(defvar anvil-web--reddit-deadline nil
  "Absolute `anvil-web--reddit-now' time at which the current call must end.")

(defun anvil-web--reddit-remaining ()
  "Seconds left in the current call's budget (large when none is set)."
  (if anvil-web--reddit-deadline
      (- anvil-web--reddit-deadline (anvil-web--reddit-now))
    1.0e9))

(defvar anvil-web--reddit-token nil
  "In-memory OAuth token cache: (TOKEN . EXPIRY-FLOAT-TIME) or nil.
Never logged and never returned to callers.")

(defun anvil-web--reddit-guidance (details)
  "Signal the final user-error listing DETAILS (list of \"step: reason\")."
  (user-error
   "anvil-web-reddit: %s.  Reddit blocked all routes; register OAuth credentials in %s or paste the post text."
   (mapconcat #'identity details "; ")
   anvil-web-reddit-credentials-file))

(defun anvil-web--reddit-request (method url headers &optional body)
  "Issue one METHOD request to URL and return (:status :headers :body).
Single attempt through the `anvil-http' transport primitive, so the
status code and `Retry-After' header stay visible (the high-level
`anvil-http-get' signals on every non-2xx status and drops headers)."
  (anvil-http--check-url url)
  (let* ((remaining (anvil-web--reddit-remaining))
         (_ (when (< remaining 1)
              (user-error "budget exhausted")))
         (resp (anvil-http--request
                method url headers
                (max 1 (min anvil-web-default-timeout-sec (floor remaining)))
                body)))
    (list :status (plist-get resp :status)
          :headers (plist-get resp :headers)
          ;; The url.el buffer is unibyte, so :body is raw UTF-8 bytes.
          ;; Decode once here; otherwise the XML / HTML text steps would
          ;; treat each byte as a separate character.
          :body (let ((b (plist-get resp :body)))
                  (if (and (stringp b) (not (multibyte-string-p b)))
                      (decode-coding-string b 'utf-8)
                    b)))))

(defun anvil-web--reddit-ok-p (resp)
  "Non-nil when RESP carries a 2xx status."
  (let ((s (plist-get resp :status)))
    (and (integerp s) (>= s 200) (< s 300))))

(defun anvil-web--reddit-parse-json (body what)
  "Parse BODY as JSON (plists + vectors); user-error mentioning WHAT on failure."
  (unless (and (stringp body) (not (string-empty-p body)))
    (user-error "empty body from %s" what))
  (condition-case err
      (json-parse-string body :object-type 'plist
                         :null-object nil :false-object nil)
    (error (user-error "JSON parse failed for %s: %s"
                       what (error-message-string err)))))

;;;; reddit: credentials + OAuth

(defun anvil-web--reddit-credentials ()
  "Return (:client-id :client-secret :username) or nil.
A missing, unreadable or incomplete credentials file yields nil: the
OAuth step is then skipped silently."
  (condition-case nil
      (let ((file anvil-web-reddit-credentials-file))
        (when (and (stringp file) (file-readable-p file))
          (let* ((json (with-temp-buffer
                         (insert-file-contents file)
                         (json-parse-string (buffer-string)
                                            :object-type 'plist
                                            :null-object nil
                                            :false-object nil)))
                 (id (plist-get json :client_id))
                 (secret (plist-get json :client_secret))
                 (user (plist-get json :username)))
            (when (and (stringp id) (not (string-empty-p id))
                       (stringp secret) (not (string-empty-p secret)))
              (list :client-id id :client-secret secret
                    :username (and (stringp user)
                                   (not (string-empty-p user))
                                   user))))))
    (error nil)))

(defun anvil-web--reddit-user-agent (creds)
  "Return the Reddit-API User-Agent for CREDS (plist or nil)."
  (or anvil-web-reddit-user-agent
      (let ((user (plist-get creds :username)))
        (if user
            (format "emacs:anvil-web:1.0 (by /u/%s)" user)
          "emacs:anvil-web:1.0"))))

(defun anvil-web--reddit-oauth-token (creds)
  "Return a cached or freshly fetched app-only access token for CREDS.
Signals `user-error' (without secrets) when the token request fails."
  (if (and anvil-web--reddit-token
           (< (float-time) (cdr anvil-web--reddit-token)))
      (car anvil-web--reddit-token)
    (setq anvil-web--reddit-token nil)
    (let* ((basic (base64-encode-string
                   (encode-coding-string
                    (format "%s:%s" (plist-get creds :client-id)
                            (plist-get creds :client-secret))
                    'utf-8)
                   t))
           (resp (anvil-web--reddit-request
                  "POST" "https://www.reddit.com/api/v1/access_token"
                  (list (cons "Authorization" (concat "Basic " basic))
                        (cons "Content-Type"
                              "application/x-www-form-urlencoded")
                        (cons "Accept" "application/json")
                        (cons "User-Agent"
                              (anvil-web--reddit-user-agent creds)))
                  "grant_type=client_credentials")))
      (unless (anvil-web--reddit-ok-p resp)
        (user-error "token request: HTTP %s" (plist-get resp :status)))
      (let* ((json (anvil-web--reddit-parse-json (plist-get resp :body)
                                                 "token response"))
             (token (plist-get json :access_token))
             (ttl (plist-get json :expires_in)))
        (unless (and (stringp token) (not (string-empty-p token)))
          (user-error "token request: no access_token in response"))
        (setq anvil-web--reddit-token
              (cons token (+ (float-time)
                             (max 0 (- (if (numberp ttl) ttl 3600) 60)))))
        token))))

(defun anvil-web--reddit-oauth-fetch (id n creds)
  "Fetch thread ID (N comments) from the OAuth API; return the parsed JSON.
On HTTP 401 the cached token is dropped and the request retried once."
  (let ((url (format "https://oauth.reddit.com/comments/%s?limit=%d&raw_json=1&depth=1"
                     id n))
        (attempt 0)
        resp)
    (while (progn
             (setq resp (anvil-web--reddit-request
                         "GET" url
                         (list (cons "Authorization"
                                     (concat "bearer "
                                             (anvil-web--reddit-oauth-token
                                              creds)))
                               (cons "Accept" "application/json")
                               (cons "User-Agent"
                                     (anvil-web--reddit-user-agent creds)))))
             (when (and (eql (plist-get resp :status) 401) (= attempt 0))
               (setq anvil-web--reddit-token nil
                     attempt 1)
               t)))
    (unless (anvil-web--reddit-ok-p resp)
      (user-error "HTTP %s from oauth.reddit.com" (plist-get resp :status)))
    (anvil-web--reddit-parse-json (plist-get resp :body) "oauth.reddit.com")))

;;;; reddit: RSS fallback

(defun anvil-web--reddit-html-to-text (html)
  "Convert HTML to plain text with a tag strip + entity unescape."
  (let ((s (or html "")))
    (setq s (replace-regexp-in-string "<!--\\(?:.\\|\n\\)*?-->" "" s))
    (setq s (replace-regexp-in-string
             "<br[^>]*>\\|</\\(?:p\\|div\\|li\\|h[1-6]\\|tr\\|blockquote\\|pre\\)>"
             "\n" s))
    (setq s (replace-regexp-in-string "<[^>]*>" "" s))
    (setq s (replace-regexp-in-string
             "&\\(#[xX][0-9a-fA-F]+\\|#[0-9]+\\|[a-zA-Z]+\\);"
             (lambda (m)
               (save-match-data
                (let ((e (substring m 1 -1)))
                 (cond
                  ((string-match "\\`#[xX]\\([0-9a-fA-F]+\\)\\'" e)
                   (string (string-to-number (match-string 1 e) 16)))
                  ((string-match "\\`#\\([0-9]+\\)\\'" e)
                   (string (string-to-number (match-string 1 e))))
                  ((equal e "amp") "&")
                  ((equal e "lt") "<")
                  ((equal e "gt") ">")
                  ((equal e "quot") "\"")
                  ((equal e "apos") "'")
                  ((equal e "nbsp") " ")
                  (t m)))))
             s t t))
    (setq s (replace-regexp-in-string "[ \t]+\n" "\n" s))
    (setq s (replace-regexp-in-string "\n\\{3,\\}" "\n\n" s))
    (string-trim s)))

(defun anvil-web--reddit-xml-children (node tag)
  "Return children of NODE whose (prefix-stripped) tag symbol is TAG."
  (cl-remove-if-not
   (lambda (c)
     (and (consp c) (symbolp (car c))
          (eq (intern (replace-regexp-in-string
                       "\\`.*:" "" (symbol-name (car c))))
              tag)))
   (cddr node)))

(defun anvil-web--reddit-xml-text (node)
  "Concatenate the string children of NODE."
  (mapconcat (lambda (c) (if (stringp c) c "")) (cddr node) ""))

(defun anvil-web--reddit-atom-parse (xml)
  "Parse Atom XML string; return the root element or nil."
  (with-temp-buffer
    (insert xml)
    (let ((root (if (libxml-available-p)
                    (libxml-parse-xml-region (point-min) (point-max))
                  (car (xml-parse-region (point-min) (point-max))))))
      (and (consp root) root))))

(defun anvil-web--reddit-entry-author (entry)
  "Return ENTRY's author name without the `/u/' prefix, or nil."
  (let* ((a (car (anvil-web--reddit-xml-children entry 'author)))
         (nm (and a (car (anvil-web--reddit-xml-children a 'name))))
         (s (and nm (string-trim (anvil-web--reddit-xml-text nm)))))
    (and s (not (string-empty-p s))
         (replace-regexp-in-string "\\`/?u/" "" s))))

(defun anvil-web--reddit-rss-normalise (xml sub canonical n)
  "Normalise Atom XML into the thread plist (SUB, CANONICAL, top-N)."
  (let* ((root (anvil-web--reddit-atom-parse xml))
         (entries (and root (anvil-web--reddit-xml-children root 'entry))))
    (unless entries
      (user-error "no <entry> in RSS response"))
    (let* ((post (car entries))
           (title-n (car (anvil-web--reddit-xml-children post 'title)))
           (content-n (car (anvil-web--reddit-xml-children post 'content)))
           (html (and content-n (anvil-web--reddit-xml-text content-n)))
           (ext-url
            (when html
              (let ((pos 0) found)
                (while (and (not found)
                            (string-match "href=\"\\([^\"]+\\)\"" html pos))
                  (let ((h (replace-regexp-in-string
                            "&amp;" "&" (match-string 1 html))))
                    (setq pos (match-end 0))
                    (unless (string-match-p
                             "\\`https?://[^/]*\\(?:reddit\\.com\\|redd\\.it\\)\\(?:/\\|\\'\\)"
                             h)
                      (when (string-match-p "\\`https?://" h)
                        (setq found h)))))
                found)))
           (selftext (string-trim
                      (replace-regexp-in-string
                       "\\(?:^\\|[ \t\n]\\)submitted by\\(?:.\\|\n\\)*\\'" ""
                       (anvil-web--reddit-html-to-text html))))
           (comments
            (let (out)
              (dolist (e (cdr entries))
                (let* ((c (car (anvil-web--reddit-xml-children e 'content)))
                       (body (and c (anvil-web--reddit-html-to-text
                                     (anvil-web--reddit-xml-text c)))))
                  (when (and body (not (string-empty-p body)))
                    (push (list :author (anvil-web--reddit-entry-author e)
                                :score nil :body body :created-utc nil)
                          out))))
              (setq out (nreverse out))
              (if (and (integerp n) (>= n 0)) (seq-take out n) out))))
      (list :title (and title-n
                        (string-trim (anvil-web--reddit-xml-text title-n)))
            :author (anvil-web--reddit-entry-author post)
            :subreddit sub
            :selftext selftext
            :url ext-url
            :permalink (and (string-match "https?://[^/]+\\(/.*\\)" canonical)
                            (match-string 1 canonical))
            :score nil :created-utc nil :num-comments nil
            :comments comments))))

(defun anvil-web--reddit-rss-fetch (sub id n)
  "Fetch the Atom feed for thread ID (in SUB, may be nil); return its body.
Honours `Retry-After' on HTTP 429, capped by
`anvil-web-reddit-rss-max-wait-sec', at most
`anvil-web-reddit-rss-retries' retries."
  (let ((url (format "https://www.reddit.com/%scomments/%s/.rss?limit=%d"
                     (if sub (format "r/%s/" sub) "") id n))
        (attempt 0)
        body)
    (while (null body)
      (let* ((resp (anvil-web--reddit-request
                    "GET" url
                    (list (cons "Accept" "application/atom+xml")
                          (cons "User-Agent"
                                (anvil-web--reddit-user-agent nil)))))
             (status (plist-get resp :status)))
        (cond
         ((anvil-web--reddit-ok-p resp)
          (setq body (or (plist-get resp :body) "")))
         ((and (eql status 429) (< attempt anvil-web-reddit-rss-retries))
          (let* ((ra (plist-get (plist-get resp :headers) :retry-after))
                 (secs (if (and (stringp ra)
                                (string-match-p "\\`[0-9]+\\'" ra))
                           (string-to-number ra)
                         (* 3 (expt 2 attempt)))))
            (let ((wait (min secs anvil-web-reddit-rss-max-wait-sec
                             (- (anvil-web--reddit-remaining) 3))))
              (when (<= wait 0)
                (user-error "budget exhausted (HTTP 429)"))
              (sleep-for wait))
            (setq attempt (1+ attempt))))
         (t (user-error "HTTP %s from RSS" status)))))
    body))

;;;; reddit: thread normalisation

(defun anvil-web--reddit-listing-normalise (arr n what)
  "Normalise the legacy / OAuth two-listing JSON ARR (top-N comments).
WHAT names the source for error messages."
  (unless (and (vectorp arr) (>= (length arr) 2))
    (user-error "unexpected response shape for %s" what))
  (let* ((post-children (plist-get (plist-get (aref arr 0) :data) :children))
         (com-children (plist-get (plist-get (aref arr 1) :data) :children)))
    (unless (and (vectorp post-children) (> (length post-children) 0))
      (user-error "no post found in %s" what))
    (let ((post-data (plist-get (aref post-children 0) :data)))
      (list
       :title (plist-get post-data :title)
       :author (plist-get post-data :author)
       :subreddit (plist-get post-data :subreddit)
       :selftext (plist-get post-data :selftext)
       :url (plist-get post-data :url)
       :permalink (plist-get post-data :permalink)
       :score (plist-get post-data :score)
       :created-utc (plist-get post-data :created_utc)
       :num-comments (plist-get post-data :num_comments)
       :comments (anvil-web--reddit-normalise-comments com-children n)))))

(defun anvil-web-reddit-thread (url &optional top_n)
  "Fetch a Reddit thread (OP + top comments) and return a normalised plist.
URL may be either a canonical `/r/<sub>/comments/<id>/...' permalink
or a `/r/<sub>/s/<hash>' share-link (the latter is resolved via one
extra redirect fetch).

Routes follow `anvil-web-reddit-routes' (default: the OAuth API when
`anvil-web-reddit-credentials-file' exists, then the public RSS feed,
then the legacy `.json' endpoint).  Successes are cached in memory for
`anvil-web-reddit-cache-ttl-sec' seconds.

MCP Parameters:
  url   - Reddit thread URL (canonical or `/s/<hash>' share link).
  top_n - Optional maximum number of top-level comments to include.
          Integer or digit-string; default `anvil-web-reddit-default-top-n'.

Returns a plist:
  :title :author :subreddit :selftext :url :permalink :score
  :created-utc :num-comments :comments :source

where :comments is a list of (:author :score :body :created-utc)
plists for up to top_n entries and :source is the symbol `oauth',
`json' or `rss' naming the route that succeeded.  RSS results have
nil :score / :created-utc / :num-comments."
  (anvil-server-with-error-handling
   (let* ((anvil-web--reddit-deadline
           (+ (anvil-web--reddit-now) anvil-web-reddit-total-budget-sec))
          (n (cond ((null top_n) anvil-web-reddit-default-top-n)
                   ((integerp top_n) top_n)
                   ((and (stringp top_n)
                         (string-match-p "\\`[0-9]+\\'" top_n))
                    (string-to-number top_n))
                   (t anvil-web-reddit-default-top-n)))
          (canonical (anvil-web--reddit-canonicalize url))
          (json-url (concat (string-trim-right canonical "/") ".json"))
          (id (and (string-match "/comments/\\([^/]+\\)" canonical)
                   (match-string 1 canonical)))
          (sub (and (string-match "/r/\\([^/]+\\)/comments/" canonical)
                    (match-string 1 canonical)))
          (key (cons id n))
          (hit (and (> anvil-web-reddit-cache-ttl-sec 0)
                    (cdr (assoc key anvil-web--reddit-cache))))
          (creds (anvil-web--reddit-credentials))
          (failures nil)
          (result nil))
     (if (and hit (< (- (anvil-web--reddit-now) (car hit))
                     anvil-web-reddit-cache-ttl-sec))
         (cdr hit)
       (cl-flet ((attempt-step (step fn)
                   (unless result
                     (condition-case err
                         (progn
                           (when (< (anvil-web--reddit-remaining) 1)
                             (user-error "budget exhausted"))
                           (setq result (plist-put (funcall fn) :source step)))
                       (error
                        (push (format "%s: %s" step
                                      (error-message-string err))
                              failures))))))
         (dolist (route anvil-web-reddit-routes)
           (pcase route
             ('oauth
              (when creds
                (attempt-step 'oauth
                              (lambda ()
                                (anvil-web--reddit-listing-normalise
                                 (anvil-web--reddit-oauth-fetch id n creds)
                                 n "oauth.reddit.com")))))
             ('json
              (attempt-step 'json
                            (lambda ()
                              (anvil-web--reddit-listing-normalise
                               (let ((anvil-http-retry-max 0))
                                 (anvil-web--http-json
                                  json-url
                                  :timeout-sec
                                  (max 1 (min anvil-web-default-timeout-sec
                                              (floor (anvil-web--reddit-remaining))))))
                               n json-url))))
             ('rss
              (attempt-step 'rss
                            (lambda ()
                              (anvil-web--reddit-rss-normalise
                               (anvil-web--reddit-rss-fetch sub id n)
                               sub canonical n)))))))
       (if result
           (progn
             (when (> anvil-web-reddit-cache-ttl-sec 0)
               (setq anvil-web--reddit-cache
                     (cons (cons key (cons (anvil-web--reddit-now) result))
                           (assoc-delete-all key anvil-web--reddit-cache))))
             result)
         (anvil-web--reddit-guidance
          (append (when (and (memq 'oauth anvil-web-reddit-routes) (not creds))
                    '("oauth: no credentials"))
                  (nreverse failures))))))))

;;;; --- module lifecycle --------------------------------------------------

(defun anvil-web--register-tools ()
  "Register web-* MCP tools under `anvil-web--server-id'."
  (anvil-server-register-tool
   #'anvil-web-tweet-fetch
   :id "web-tweet-fetch"
   :intent '(web http twitter)
   :layer 'io
   :server-id anvil-web--server-id
   :description
   "Fetch a single tweet by numeric ID through the public X/Twitter
syndication endpoint.  No auth required, no thread traversal (single
tweet only).  Returns a normalised plist with body text, author,
created-at, quoted-tweet text and X-native article preview fields when
the tweet wraps an x.com/i/article/<id>.  Bypasses the HTTP cache."
   :read-only t)

  (anvil-server-register-tool
   #'anvil-web-reddit-thread
   :id "web-reddit-thread"
   :intent '(web http reddit)
   :layer 'io
   :server-id anvil-web--server-id
   :description
   "Fetch a Reddit thread (title + OP selftext + top-N comments) from
either a canonical `/r/<sub>/comments/<id>/slug/' URL or a
`/r/<sub>/s/<hash>' share link (redirects are resolved automatically).
Top-level comments only; `MoreComments' sentinels and removed bodies
are skipped.  Bypasses the HTTP cache."
   :read-only t))

(defun anvil-web--unregister-tools ()
  "Remove every web-* MCP tool from the shared server."
  (dolist (id '("web-tweet-fetch" "web-reddit-thread"))
    (anvil-server-unregister-tool id anvil-web--server-id)))

;;;###autoload
(defun anvil-web-enable ()
  "Register the `anvil-web' MCP tools."
  (interactive)
  (anvil-web--register-tools))

;;;###autoload
(defun anvil-web-disable ()
  "Unregister the `anvil-web' MCP tools."
  (interactive)
  (anvil-web--unregister-tools))

(provide 'anvil-web)

;;; anvil-web.el ends here
