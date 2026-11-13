;;; anvil-web-test.el --- Tests for anvil-web -*- lexical-binding: t; -*-

;;; Commentary:

;; Unit tests for `anvil-web'.  The transport layer (`anvil-http--request')
;; is stubbed with a response queue; no live network traffic happens unless
;; the optional smoke test at the bottom is enabled with ANVIL_ALLOW_LIVE=1.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'json)
(require 'anvil-http)
(require 'anvil-state)
(require 'anvil-web)

;;;; --- fixtures -----------------------------------------------------------

(defvar anvil-web-test--calls nil
  "List of `(:method :url :headers :timeout)' recorded by the stub.")

(defvar anvil-web-test--responses nil
  "Queue of fake response plists to hand back.")

(defun anvil-web-test--pop-response ()
  (or (pop anvil-web-test--responses)
      (error "anvil-web-test: response queue exhausted")))

(defun anvil-web-test--response (status &optional headers body final-url)
  (list :status status
        :headers headers
        :body (or body "")
        :final-url (or final-url "https://example.com/")))

(defvar anvil-web-test--creds-file nil
  "When non-nil, the stub macro keeps this as the credentials file.")

(defmacro anvil-web-test--with-stub (responses &rest body)
  "Run BODY with `anvil-http--request' returning successive RESPONSES.
Binds `anvil-http-respect-robots-txt' to nil so anvil-web tests
don't need to queue extra robots.txt responses — the anvil-web
helpers are internal API consumers, not crawlers, and the robots
pre-check is tested separately in anvil-http-test."
  (declare (indent 1))
  `(let ((anvil-web-test--calls nil)
         (anvil-web-test--responses (copy-sequence ,responses))
         (anvil-state-db-path (make-temp-file "anvil-web-st-" nil ".db"))
         (anvil-state--db nil)
         (anvil-http-respect-robots-txt nil)
         (anvil-web-reddit-credentials-file
          (or anvil-web-test--creds-file "/nonexistent/anvil-reddit.json"))
         (anvil-web--reddit-token nil)
         (anvil-web--reddit-cache nil)
         ;; Legacy order keeps the older tests' queued responses valid;
         ;; the routes tests bind the real default explicitly.
         (anvil-web-reddit-routes '(oauth json rss))
         (anvil-http--metrics
          (list :requests 0 :cache-fresh 0 :cache-revalidated 0
                :network-200 0 :errors 0 :log nil)))
     (unwind-protect
         (progn
           (anvil-state-enable)
           (cl-letf (((symbol-function 'anvil-http--request)
                      (lambda (method url headers timeout &optional body)
                        (push (list :method method :url url
                                    :headers headers :timeout timeout
                                    :body body)
                              anvil-web-test--calls)
                        (anvil-web-test--pop-response)))
                     ((symbol-function 'sleep-for)
                      (lambda (&rest _) nil)))
             ,@body))
       (anvil-state-disable)
       (ignore-errors (delete-file anvil-state-db-path)))))

(defun anvil-web-test--json (obj)
  "Serialize OBJ (plist or vector) to JSON text.
`t' → true, `:false' → false, `:null' → null."
  (json-serialize obj :null-object :null :false-object :false))

(defun anvil-web-test--tb (b)
  "Map a test bool B (t or nil) to a JSON-serializable token."
  (if b t :false))

(defun anvil-web-test--tweet-fixture (&optional overrides)
  "Return a minimal syndication tweet response JSON object (plist).
OVERRIDES, if non-nil, is merged onto the defaults."
  (let ((base
         (list :__typename "Tweet"
               :id_str "2046898117241635240"
               :text "hello world"
               :lang "en"
               :created_at "2026-04-22T10:25:15.000Z"
               :favorite_count 42
               :conversation_count 3
               :possibly_sensitive :false
               :user (list :name "Hasan Toor"
                           :screen_name "hasantoxr"
                           :is_blue_verified t)
               :entities (list :urls
                               (vector
                                (list :expanded_url
                                      "https://example.com/article"
                                      :display_url "example.com/article"))))))
    (if overrides
        (let ((merged (copy-sequence base)))
          (cl-loop for (k v) on overrides by #'cddr
                   do (setq merged (plist-put merged k v)))
          merged)
      base)))

(defun anvil-web-test--reddit-post-fixture ()
  (list :kind "t3"
        :data (list :title "Emacs is My Web Browser"
                    :author "joshuablais"
                    :subreddit "emacs"
                    :selftext "Seed body."
                    :url "https://joshblais.com/blog/emacs-as-my-browser/"
                    :permalink "/r/emacs/comments/1sry0vi/emacs_is_my_web_browser/"
                    :score 77
                    :num_comments 10
                    :created_utc 1776799646.0)))

(defun anvil-web-test--reddit-comment (author score body)
  (list :kind "t1"
        :data (list :author author
                    :score score
                    :body body
                    :created_utc 1776800000.0)))

(defun anvil-web-test--reddit-fixture (&optional comments)
  "Return an ARRAY (vector) of two Listings (post + comments).
COMMENTS is a list of plists from `anvil-web-test--reddit-comment';
if nil a small default list is used."
  (let ((com-list
         (or comments
             (list (anvil-web-test--reddit-comment "alice" 15 "first!")
                   (anvil-web-test--reddit-comment "bob" 8 "second.")
                   ;; MoreComments-like sentinel with nil body
                   (list :kind "more" :data (list :author nil :score nil
                                                  :body nil))))))
    (vector
     (list :kind "Listing"
           :data (list :children
                       (vector (anvil-web-test--reddit-post-fixture))))
     (list :kind "Listing"
           :data (list :children (apply #'vector com-list))))))

;;;; --- merge-ua ----------------------------------------------------------

(ert-deftest anvil-web-test-merge-ua-adds-default ()
  (let ((merged (anvil-web--merge-ua nil nil)))
    (should (equal (cdr (assoc "User-Agent" merged))
                   anvil-web-default-user-agent))))

(ert-deftest anvil-web-test-merge-ua-overrides-caller ()
  "An explicit USER-AGENT wins over any UA already in HEADERS."
  (let* ((headers '(("User-Agent" . "libcurl/7.88")
                    ("X-Test" . "1")))
         (merged (anvil-web--merge-ua headers "custom-ua/1.0")))
    (should (equal "custom-ua/1.0" (cdr (assoc "User-Agent" merged))))
    (should (equal "1" (cdr (assoc "X-Test" merged))))
    ;; The libcurl UA must have been removed (case-insensitive).
    (should (= 1 (cl-count-if
                  (lambda (h)
                    (and (stringp (car h))
                         (string-equal-ignore-case (car h) "User-Agent")))
                  merged)))))

(ert-deftest anvil-web-test-merge-ua-strips-case-insensitive ()
  "UA with lowercased key is stripped before adding the default."
  (let* ((headers '(("user-agent" . "bad/1"))) ; lowercase key
         (merged (anvil-web--merge-ua headers nil)))
    (should (equal anvil-web-default-user-agent
                   (cdr (assoc "User-Agent" merged))))
    (should (= 1 (length merged)))))

;;;; --- http-json --------------------------------------------------------

(ert-deftest anvil-web-test-http-json-200 ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json (list :ok t :n 1))
             "https://api.example.com/"))
    (let ((obj (anvil-web--http-json "https://api.example.com/")))
      (should (eq t (plist-get obj :ok)))
      (should (= 1 (plist-get obj :n))))))

(ert-deftest anvil-web-test-http-json-non2xx-errors ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 404 nil "not found"
                                      "https://api.example.com/"))
    (should-error (anvil-web--http-json "https://api.example.com/")
                  :type 'user-error)))

(ert-deftest anvil-web-test-http-json-empty-body-errors ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 200 nil ""
                                      "https://api.example.com/"))
    (should-error (anvil-web--http-json "https://api.example.com/")
                  :type 'user-error)))

(ert-deftest anvil-web-test-http-json-invalid-json-errors ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 200 nil "not-json-at-all"
                                      "https://api.example.com/"))
    (should-error (anvil-web--http-json "https://api.example.com/")
                  :type 'user-error)))

(ert-deftest anvil-web-test-http-json-sends-ua ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 200 nil
                                      (anvil-web-test--json (list :ok t))
                                      "https://api.example.com/"))
    (anvil-web--http-json "https://api.example.com/")
    (let* ((call (car anvil-web-test--calls))
           (headers (plist-get call :headers)))
      (should (assoc "User-Agent" headers))
      (should (equal anvil-web-default-user-agent
                     (cdr (assoc "User-Agent" headers)))))))

;;;; --- tweet-fetch ------------------------------------------------------

(ert-deftest anvil-web-test-tweet-fetch-happy-path ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json (anvil-web-test--tweet-fixture))
             "https://cdn.syndication.twimg.com/"))
    (let ((out (anvil-web-tweet-fetch "2046898117241635240")))
      (should (equal "2046898117241635240" (plist-get out :id)))
      (should (equal "hello world" (plist-get out :text)))
      (should (equal "hasantoxr" (plist-get out :screen-name)))
      (should (equal "Hasan Toor" (plist-get out :user-name)))
      (should (equal "en" (plist-get out :lang)))
      (should (equal 42 (plist-get out :favorite-count)))
      (should (equal "https://x.com/hasantoxr/status/2046898117241635240"
                     (plist-get out :url)))
      (should (equal '("https://example.com/article")
                     (plist-get out :expanded-urls)))
      (should-not (plist-get out :quoted-text))
      (should-not (plist-get out :article-title)))))

(ert-deftest anvil-web-test-tweet-fetch-accepts-integer-id ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json (anvil-web-test--tweet-fixture))
             "https://cdn.syndication.twimg.com/"))
    (let ((out (anvil-web-tweet-fetch 2046898117241635240)))
      (should (equal "2046898117241635240" (plist-get out :id))))))

(ert-deftest anvil-web-test-tweet-fetch-rejects-bad-id ()
  (should-error (anvil-web-tweet-fetch "not-a-number") :type 'user-error)
  (should-error (anvil-web-tweet-fetch "") :type 'user-error)
  (should-error (anvil-web-tweet-fetch nil) :type 'user-error))

(ert-deftest anvil-web-test-tweet-fetch-quoted-and-article ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json
              (anvil-web-test--tweet-fixture
               (list :quoted_tweet
                     (list :text "original thought"
                           :user (list :screen_name "orig_user"))
                     :article
                     (list :rest_id "99999"
                           :title "Top 30 MCP"
                           :preview_text "preview body here"))))
             "https://cdn.syndication.twimg.com/"))
    (let ((out (anvil-web-tweet-fetch "2046898117241635240")))
      (should (equal "original thought" (plist-get out :quoted-text)))
      (should (equal "orig_user" (plist-get out :quoted-screen-name)))
      (should (equal "99999" (plist-get out :article-id)))
      (should (equal "Top 30 MCP" (plist-get out :article-title)))
      (should (equal "preview body here"
                     (plist-get out :article-preview-text))))))

(ert-deftest anvil-web-test-tweet-fetch-hits-syndication-url ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json (anvil-web-test--tweet-fixture))
             "https://cdn.syndication.twimg.com/"))
    (anvil-web-tweet-fetch "12345")
    (let* ((call (car anvil-web-test--calls))
           (url (plist-get call :url)))
      (should (string-match-p
               "\\`https://cdn\\.syndication\\.twimg\\.com/tweet-result\\?id=12345"
               url)))))

;;;; --- reddit thread ----------------------------------------------------

(ert-deftest anvil-web-test-reddit-thread-canonical ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json (anvil-web-test--reddit-fixture))
             "https://www.reddit.com/"))
    (let ((out (anvil-web-reddit-thread
                "https://www.reddit.com/r/emacs/comments/1sry0vi/emacs_is_my_web_browser/")))
      (should (equal "Emacs is My Web Browser" (plist-get out :title)))
      (should (equal "joshuablais" (plist-get out :author)))
      (should (equal "emacs" (plist-get out :subreddit)))
      (should (equal "https://joshblais.com/blog/emacs-as-my-browser/"
                     (plist-get out :url)))
      ;; default top-n = 10, deleted comment skipped
      (let ((comments (plist-get out :comments)))
        (should (= 2 (length comments)))
        (should (equal "alice" (plist-get (nth 0 comments) :author)))
        (should (equal "first!" (plist-get (nth 0 comments) :body)))))))

(ert-deftest anvil-web-test-reddit-thread-shortlink-resolves-redirect ()
  (anvil-web-test--with-stub
      (list
       ;; First call: redirect resolve (HEAD-ish GET)
       (anvil-web-test--response
        200 nil "<html>ignored</html>"
        "https://www.reddit.com/r/emacs/comments/1sry0vi/emacs_is_my_web_browser/?share_id=abc")
       ;; Second call: the .json fetch
       (anvil-web-test--response
        200 nil
        (anvil-web-test--json (anvil-web-test--reddit-fixture))
        "https://www.reddit.com/"))
    (let ((out (anvil-web-reddit-thread
                "https://www.reddit.com/r/emacs/s/lVNi77sfno")))
      (should (equal "Emacs is My Web Browser" (plist-get out :title))))
    ;; Verify the JSON call URL ends with `.json' and has no query string.
    (let* ((json-call (car anvil-web-test--calls))
           (url (plist-get json-call :url)))
      (should (string-suffix-p ".json" url))
      (should-not (string-match-p "\\?" url)))))

(ert-deftest anvil-web-test-reddit-thread-top-n-limits ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json
              (anvil-web-test--reddit-fixture
               (list (anvil-web-test--reddit-comment "a" 5 "one")
                     (anvil-web-test--reddit-comment "b" 4 "two")
                     (anvil-web-test--reddit-comment "c" 3 "three"))))
             "https://www.reddit.com/"))
    (let ((out (anvil-web-reddit-thread
                "https://www.reddit.com/r/emacs/comments/abc/x/"
                2)))
      (should (= 2 (length (plist-get out :comments)))))))

(ert-deftest anvil-web-test-reddit-thread-top-n-string ()
  "top_n accepts digit-strings (MCP transport coerces int→str)."
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json
              (anvil-web-test--reddit-fixture
               (list (anvil-web-test--reddit-comment "a" 5 "one")
                     (anvil-web-test--reddit-comment "b" 4 "two")
                     (anvil-web-test--reddit-comment "c" 3 "three"))))
             "https://www.reddit.com/"))
    (let ((out (anvil-web-reddit-thread
                "https://www.reddit.com/r/emacs/comments/abc/x/" "1")))
      (should (= 1 (length (plist-get out :comments)))))))

(ert-deftest anvil-web-test-reddit-thread-rejects-non-comment-url ()
  (should-error
   (anvil-web-reddit-thread "https://www.reddit.com/r/emacs/")
   :type 'user-error))

(ert-deftest anvil-web-test-reddit-thread-strips-query-string ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             (anvil-web-test--json (anvil-web-test--reddit-fixture))
             "https://www.reddit.com/"))
    (anvil-web-reddit-thread
     "https://www.reddit.com/r/emacs/comments/abc/x/?utm_source=share")
    (let* ((call (car anvil-web-test--calls))
           (url (plist-get call :url)))
      (should (string-suffix-p "/comments/abc/x.json" url))
      (should-not (string-match-p "utm_source" url)))))

(ert-deftest anvil-web-test-reddit-thread-bad-response-shape ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response
             200 nil
             ;; Only one listing instead of [post, comments]
             (anvil-web-test--json (vector (list :kind "Listing")))
             "https://www.reddit.com/"))
    (should-error
     (anvil-web-reddit-thread
      "https://www.reddit.com/r/emacs/comments/abc/x/")
     :type 'user-error)))

;;;; --- reddit: OAuth / RSS / fallback -----------------------------------

(defconst anvil-web-test--reddit-url
  "https://www.reddit.com/r/emacs/comments/abc/x/")

(defmacro anvil-web-test--with-creds (&rest body)
  "Run BODY with a temporary Reddit credentials file in place."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "anvil-web-creds-" t))
          (anvil-web-test--creds-file
           (expand-file-name "reddit-oauth.json" dir))
          (anvil-web-reddit-credentials-file anvil-web-test--creds-file))
     (unwind-protect
         (progn
           (with-temp-file anvil-web-reddit-credentials-file
             (insert "{\"client_id\":\"cid\",\"client_secret\":\"sec\","
                     "\"username\":\"tester\"}"))
           ,@body)
       (delete-directory dir t))))

(defun anvil-web-test--token-response (&optional token)
  (anvil-web-test--response
   200 nil (anvil-web-test--json
            (list :access_token (or token "tok") :expires_in 3600))))

(defun anvil-web-test--thread-response ()
  (anvil-web-test--response
   200 nil (anvil-web-test--json (anvil-web-test--reddit-fixture))))

(defun anvil-web-test--call-header (call name)
  (cdr (assoc name (plist-get call :headers))))

(ert-deftest anvil-web-test-reddit-oauth-token-and-bearer ()
  (anvil-web-test--with-creds
    (anvil-web-test--with-stub
        (list (anvil-web-test--token-response)
              (anvil-web-test--thread-response))
      (let* ((out (anvil-web-reddit-thread anvil-web-test--reddit-url))
             (calls (reverse anvil-web-test--calls))
             (post (nth 0 calls))
             (get (nth 1 calls)))
        (should (eq 'oauth (plist-get out :source)))
        (should (equal "Emacs is My Web Browser" (plist-get out :title)))
        (should (= 2 (length (plist-get out :comments))))
        (should (equal "alice" (plist-get (car (plist-get out :comments))
                                          :author)))
        (should (equal "POST" (plist-get post :method)))
        (should (equal "https://www.reddit.com/api/v1/access_token"
                       (plist-get post :url)))
        (should (equal (concat "Basic " (base64-encode-string "cid:sec" t))
                       (anvil-web-test--call-header post "Authorization")))
        (should (equal "grant_type=client_credentials"
                       (plist-get post :body)))
        (should (equal "application/x-www-form-urlencoded"
                       (anvil-web-test--call-header post "Content-Type")))
        (should (equal "emacs:anvil-web:1.0 (by /u/tester)"
                       (anvil-web-test--call-header post "User-Agent")))
        (should (string-prefix-p
                 "https://oauth.reddit.com/comments/abc?limit=10&raw_json=1&depth=1"
                 (plist-get get :url)))
        (should (equal "bearer tok"
                       (anvil-web-test--call-header get "Authorization")))))))

(ert-deftest anvil-web-test-reddit-oauth-token-cached ()
  (anvil-web-test--with-creds
    (anvil-web-test--with-stub
        (list (anvil-web-test--token-response)
              (anvil-web-test--thread-response)
              (anvil-web-test--thread-response))
      ;; Result cache off, so the second call exercises the token cache.
      (let ((anvil-web-reddit-cache-ttl-sec 0))
        (anvil-web-reddit-thread anvil-web-test--reddit-url)
        (anvil-web-reddit-thread anvil-web-test--reddit-url))
      (should (= 3 (length anvil-web-test--calls)))
      (should (= 1 (cl-count "POST" anvil-web-test--calls
                             :key (lambda (c) (plist-get c :method))
                             :test #'equal))))))

(ert-deftest anvil-web-test-reddit-oauth-401-retries-with-new-token ()
  (anvil-web-test--with-creds
    (anvil-web-test--with-stub
        (list (anvil-web-test--token-response "old")
              (anvil-web-test--response 401)
              (anvil-web-test--token-response "new")
              (anvil-web-test--thread-response))
      (let ((out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
        (should (eq 'oauth (plist-get out :source)))
        (should (equal "bearer new"
                       (anvil-web-test--call-header
                        (car anvil-web-test--calls) "Authorization")))))))

(ert-deftest anvil-web-test-reddit-oauth-skipped-without-credentials ()
  (anvil-web-test--with-stub (list (anvil-web-test--thread-response))
    (let ((out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
      (should (eq 'json (plist-get out :source)))
      (should (= 1 (length anvil-web-test--calls)))
      (should-not (string-match-p "access_token"
                                  (plist-get (car anvil-web-test--calls)
                                             :url))))))

(defconst anvil-web-test--reddit-atom
  (concat
   "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
   "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
   "<title>Post title</title>"
   "<entry><author><name>/u/op</name></author>"
   "<content type=\"html\">&lt;!-- SC_OFF --&gt;&lt;div class=\"md\"&gt;"
   "&lt;p&gt;Hello &amp;amp; welcome&lt;/p&gt;&lt;/div&gt;&lt;!-- SC_ON --&gt;"
   " &amp;#32; submitted by &lt;a href=\"https://www.reddit.com/user/op\"&gt;"
   "/u/op&lt;/a&gt; &lt;a href=\"https://example.com/a?x=1&amp;amp;y=2\"&gt;"
   "[link]&lt;/a&gt;</content>"
   "<title>Post title</title></entry>"
   "<entry><author><name>/u/alice</name></author>"
   "<content type=\"html\">&lt;div class=\"md\"&gt;&lt;p&gt;first!&lt;/p&gt;"
   "&lt;/div&gt;</content><title>/u/alice on Post title</title></entry>"
   "<entry><author><name>/u/bob</name></author>"
   "<content type=\"html\">&lt;div class=\"md\"&gt;&lt;p&gt;second.&lt;/p&gt;"
   "&lt;/div&gt;</content><title>/u/bob on Post title</title></entry>"
   "</feed>")
  "Minimal Reddit Atom feed: one post entry and two comment entries.")

(defun anvil-web-test--rss-response ()
  (anvil-web-test--response 200 nil anvil-web-test--reddit-atom))

(ert-deftest anvil-web-test-reddit-rss-parses-atom ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 403)
            (anvil-web-test--rss-response))
    (let* ((out (anvil-web-reddit-thread anvil-web-test--reddit-url))
           (comments (plist-get out :comments))
           (rss-call (car anvil-web-test--calls)))
      (should (eq 'rss (plist-get out :source)))
      (should (string-prefix-p
               "https://www.reddit.com/r/emacs/comments/abc/.rss?limit="
               (plist-get rss-call :url)))
      (should (equal "Post title" (plist-get out :title)))
      (should (equal "op" (plist-get out :author)))
      (should (equal "emacs" (plist-get out :subreddit)))
      (should (equal "Hello & welcome" (plist-get out :selftext)))
      (should (equal "https://example.com/a?x=1&y=2" (plist-get out :url)))
      (should (= 2 (length comments)))
      (should (equal "alice" (plist-get (nth 0 comments) :author)))
      (should (equal "first!" (plist-get (nth 0 comments) :body)))
      (should (equal "second." (plist-get (nth 1 comments) :body)))
      (should-not (plist-get (nth 0 comments) :score)))))

(ert-deftest anvil-web-test-reddit-429-retries-then-succeeds ()
  (let (sleeps)
    (anvil-web-test--with-stub
        (list (anvil-web-test--response 403)
              (anvil-web-test--response 429 '(:retry-after "99"))
              (anvil-web-test--rss-response))
      (cl-letf (((symbol-function 'sleep-for)
                 (lambda (s &rest _) (push s sleeps)))
                ((symbol-function 'anvil-web--reddit-now)
                 (lambda () 1000.0)))
        (let ((out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
          (should (eq 'rss (plist-get out :source)))
          ;; Retry-After 99 is capped by the max-wait defcustom (30) and
          ;; then by the remaining budget minus 3s (25 - 3 = 22).
          (should (equal '(22.0) sleeps)))))))

(ert-deftest anvil-web-test-reddit-429-gives-up-after-retries ()
  (let (sleeps)
    (anvil-web-test--with-stub
        (list (anvil-web-test--response 403)
              (anvil-web-test--response 429 '(:retry-after "1"))
              (anvil-web-test--response 429 '(:retry-after "1")))
      (cl-letf (((symbol-function 'sleep-for)
                 (lambda (s &rest _) (push s sleeps))))
        (let ((err (should-error
                    (anvil-web-reddit-thread anvil-web-test--reddit-url)
                    :type 'user-error)))
          (should (string-match-p "rss: HTTP 429" (cadr err)))
          (should (= 1 (length sleeps))))))))

(ert-deftest anvil-web-test-reddit-fallback-oauth-and-json-fail-uses-rss ()
  (anvil-web-test--with-creds
    (anvil-web-test--with-stub
        (list (anvil-web-test--response 401)   ; token request
              (anvil-web-test--response 403)   ; legacy .json
              (anvil-web-test--rss-response))
      (let ((out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
        (should (eq 'rss (plist-get out :source)))
        (should (equal "Post title" (plist-get out :title)))))))

(ert-deftest anvil-web-test-reddit-fallback-all-fail-gives-guidance ()
  (anvil-web-test--with-creds
    (anvil-web-test--with-stub
        (list (anvil-web-test--response 401)
              (anvil-web-test--response 403)
              (anvil-web-test--response 500))
      (let ((err (should-error
                  (anvil-web-reddit-thread anvil-web-test--reddit-url)
                  :type 'user-error)))
        (should (string-match-p "oauth:" (cadr err)))
        (should (string-match-p "json:" (cadr err)))
        (should (string-match-p "rss:" (cadr err)))
        (should (string-match-p "paste the post text" (cadr err)))
        (should-not (string-match-p "\\bsec\\b\\|Basic\\|bearer" (cadr err)))))))

(ert-deftest anvil-web-test-reddit-rss-utf8-body-is-decoded ()
  "`anvil-http--request' hands back raw (unibyte) UTF-8 bytes; the RSS
route must decode them instead of inserting them as eight-bit chars."
  (let* ((text (concat "I" (string #x2019) "ve seen "
                       (string #x65e5 #x672c #x8a9e)))
         (atom (concat
                "<?xml version=\"1.0\" encoding=\"UTF-8\"?>"
                "<feed xmlns=\"http://www.w3.org/2005/Atom\">"
                "<entry><author><name>/u/op</name></author>"
                "<content type=\"html\">&lt;p&gt;" text "&lt;/p&gt;</content>"
                "<title>" text "</title></entry>"
                "<entry><author><name>/u/a</name></author>"
                "<content type=\"html\">&lt;p&gt;" text "&lt;/p&gt;</content>"
                "</entry></feed>"))
         (raw (encode-coding-string atom 'utf-8)))
    (should-not (multibyte-string-p raw))
    (anvil-web-test--with-stub
        (list (anvil-web-test--response 403)
              (anvil-web-test--response 200 nil raw))
      (let ((out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
        (should (eq 'rss (plist-get out :source)))
        (should (equal text (plist-get out :selftext)))
        (should (equal text (plist-get out :title)))
        (should (equal text (plist-get (car (plist-get out :comments))
                                       :body)))
        (should (memq #x2019 (string-to-list (plist-get out :selftext))))))))

(ert-deftest anvil-web-test-reddit-429-backoff-without-retry-after ()
  (let (sleeps)
    (anvil-web-test--with-stub
        (list (anvil-web-test--response 403)
              (anvil-web-test--response 429)
              (anvil-web-test--rss-response))
      (cl-letf (((symbol-function 'sleep-for)
                 (lambda (s &rest _) (push s sleeps))))
        (anvil-web-reddit-thread anvil-web-test--reddit-url)
        (should (equal '(3) (nreverse sleeps)))))))

(ert-deftest anvil-web-test-reddit-routes-default-tries-rss-before-json ()
  (anvil-web-test--with-stub (list (anvil-web-test--rss-response))
    (let ((anvil-web-reddit-routes
           (eval (car (get 'anvil-web-reddit-routes 'standard-value)))))
      (should (equal '(oauth rss json) anvil-web-reddit-routes))
      (let ((out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
        (should (eq 'rss (plist-get out :source)))
        (should (= 1 (length anvil-web-test--calls)))
        (should (string-match-p "\\.rss"
                                (plist-get (car anvil-web-test--calls)
                                           :url)))))))

(ert-deftest anvil-web-test-reddit-routes-custom-order-and-unknown ()
  (anvil-web-test--with-stub (list (anvil-web-test--thread-response))
    (let* ((anvil-web-reddit-routes '(bogus json rss))
           (out (anvil-web-reddit-thread anvil-web-test--reddit-url)))
      (should (eq 'json (plist-get out :source)))
      (should (= 1 (length anvil-web-test--calls))))))

(ert-deftest anvil-web-test-reddit-cache-hit-makes-no-request ()
  (let ((now 1000.0))
    (anvil-web-test--with-stub (list (anvil-web-test--rss-response))
      (cl-letf (((symbol-function 'anvil-web--reddit-now) (lambda () now)))
        (let* ((anvil-web-reddit-routes '(rss))
               (first (anvil-web-reddit-thread anvil-web-test--reddit-url)))
          (setq now 1100.0)
          (let ((second (anvil-web-reddit-thread anvil-web-test--reddit-url)))
            (should (= 1 (length anvil-web-test--calls)))
            (should (equal first second))
            (should (eq 'rss (plist-get second :source)))))))))

(ert-deftest anvil-web-test-reddit-cache-expired-refetches ()
  (let ((now 1000.0))
    (anvil-web-test--with-stub (list (anvil-web-test--rss-response)
                                     (anvil-web-test--rss-response))
      (cl-letf (((symbol-function 'anvil-web--reddit-now) (lambda () now)))
        (let ((anvil-web-reddit-routes '(rss)))
          (anvil-web-reddit-thread anvil-web-test--reddit-url)
          (setq now (+ 1000.0 anvil-web-reddit-cache-ttl-sec 1))
          (anvil-web-reddit-thread anvil-web-test--reddit-url)
          (should (= 2 (length anvil-web-test--calls))))))))

(ert-deftest anvil-web-test-reddit-cache-ignores-failures-and-other-top-n ()
  (anvil-web-test--with-stub (list (anvil-web-test--response 500)
                                   (anvil-web-test--rss-response)
                                   (anvil-web-test--rss-response))
    (let ((anvil-web-reddit-routes '(rss)))
      (should-error (anvil-web-reddit-thread anvil-web-test--reddit-url)
                    :type 'user-error)
      (anvil-web-reddit-thread anvil-web-test--reddit-url)
      (anvil-web-reddit-thread anvil-web-test--reddit-url 1)
      (should (= 3 (length anvil-web-test--calls))))))

(defmacro anvil-web-test--with-clock (&rest body)
  "Run BODY with a mocked clock `now'; `sleep-for' advances it.
Each transport call is logged in `timeouts'; every request costs 1s."
  (declare (indent 0))
  `(let ((now 1000.0) (sleeps nil) (timeouts nil))
     (ignore sleeps timeouts)
     (cl-letf (((symbol-function 'anvil-web--reddit-now) (lambda () now))
               ((symbol-function 'sleep-for)
                (lambda (s &rest _) (push s sleeps) (setq now (+ now s)))))
       ,@body)))

(ert-deftest anvil-web-test-reddit-budget-caps-sleep-and-timeout ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 429 '(:retry-after "99"))
            (anvil-web-test--rss-response))
    (anvil-web-test--with-clock
      (let ((anvil-web-reddit-routes '(rss))
            (anvil-web-reddit-total-budget-sec 10))
        (anvil-web-reddit-thread anvil-web-test--reddit-url)
        ;; remaining 10 - 3 = 7 < Retry-After 99 and < max-wait 30
        (should (equal '(7.0) sleeps))
        ;; first request timeout = min(15, 10); second = min(15, 3) = 3
        (should (equal '(3 10)
                       (mapcar (lambda (c) (plist-get c :timeout))
                               anvil-web-test--calls)))))))

(ert-deftest anvil-web-test-reddit-budget-exhausted-stops-requests ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 429 '(:retry-after "1"))
            (anvil-web-test--rss-response))
    (anvil-web-test--with-clock
      (let ((anvil-web-reddit-routes '(rss json))
            (anvil-web-reddit-total-budget-sec 3)
            (orig (symbol-function 'anvil-http--request)))
        ;; Every request consumes the whole budget.
        (cl-letf (((symbol-function 'anvil-http--request)
                   (lambda (&rest args)
                     (setq now (+ now 3))
                     (apply orig args))))
         (let ((err (should-error
                    (anvil-web-reddit-thread anvil-web-test--reddit-url)
                    :type 'user-error)))
          (should (string-match-p "budget exhausted" (cadr err)))
          (should (string-match-p "paste" (cadr err)))
          ;; budget spent: no sleep, no retry, json never tried
          (should (null sleeps))
          (should (= 1 (length anvil-web-test--calls)))))))))

(ert-deftest anvil-web-test-reddit-budget-skips-routes-once-spent ()
  (anvil-web-test--with-stub
      (list (anvil-web-test--response 403))
    (anvil-web-test--with-clock
      (cl-letf (((symbol-function 'anvil-http--request)
                 (lambda (&rest _)
                   (setq now (+ now 30))
                   (anvil-web-test--response 403))))
        (let ((anvil-web-reddit-routes '(json rss)))
          (let ((err (should-error
                      (anvil-web-reddit-thread anvil-web-test--reddit-url)
                      :type 'user-error)))
            (should (string-match-p "rss: budget exhausted" (cadr err)))))))))

;;;; --- module lifecycle -------------------------------------------------

(ert-deftest anvil-web-test-enable-registers-tools ()
  "enable adds both tools, disable removes them."
  (anvil-web-enable)
  (unwind-protect
      (let ((tools (anvil-server--get-server-tools anvil-web--server-id)))
        (should (gethash "web-tweet-fetch" tools))
        (should (gethash "web-reddit-thread" tools)))
    (anvil-web-disable))
  (let ((tools (anvil-server--get-server-tools anvil-web--server-id)))
    (should-not (gethash "web-tweet-fetch" tools))
    (should-not (gethash "web-reddit-thread" tools))))

;;;; --- live smoke (opt-in via ANVIL_ALLOW_LIVE=1) -----------------------

(ert-deftest anvil-web-test-live-tweet-fetch ()
  "Exercises the real syndication endpoint.  Skipped unless
ANVIL_ALLOW_LIVE=1 is set."
  (skip-unless (equal "1" (getenv "ANVIL_ALLOW_LIVE")))
  ;; Jack Dorsey's \"just setting up my twttr\" - stable public tweet.
  (let ((out (anvil-web-tweet-fetch "20")))
    (should (stringp (plist-get out :text)))
    (should (equal "jack" (plist-get out :screen-name)))))

(provide 'anvil-web-test)

;;; anvil-web-test.el ends here
