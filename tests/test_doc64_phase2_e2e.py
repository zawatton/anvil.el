"""Frozen Phase 2 tasks answered by programs through real stdio MCP."""
import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

REPO = Path(__file__).resolve().parents[1]
PHASE2 = REPO / 'benchmarks/doc64/phase2'
TIP = json.loads((PHASE2 / 'tasks.json').read_text())['subject_commit']
BASE = '5277d7800607260024bec4b54476c54503f72391'

# Shared by the programs: list modules, read a file, walk forms with positions.
LIB = r'''
(modules (root)
  (seq-filter (lambda (f) (string-match-p "\\`anvil[^/]*\\.el\\'" f))
              (let ((r (anvil-api-git-diff-names :path (concat root ":")
                         :from "4b825dc642cb6eb9a060e54bf8d69288fbee4904" :to "HEAD")))
                (append r nil))))
(text (root f)
  (let ((off 0) (total 1) (out ""))
    (while (< off total)
      (let ((p (car (read-from-string (anvil-api-file-read :path (concat root ":" f) :offset off :limit 5000)))))
        (setq total (plist-get p :total-lines) off (+ off (max 1 (plist-get p :lines-returned)))
              out (concat out (if (or (equal out "") (string-suffix-p "\n" out)) "" "\n") (plist-get p :content)))))
    out))
(bare (x) (if (symbol-with-pos-p x) (bare-symbol x) x))
(forms (s)
  (with-temp-buffer
    (insert s) (set-syntax-table emacs-lisp-mode-syntax-table) (goto-char (point-min))
    (setq-local parse-sexp-ignore-comments t)
    (let (out (line 1) (last (point-min)))
      (while (progn (forward-comment (point-max)) (not (eobp)))
        (let* ((b (point)) (x (read-positioning-symbols (current-buffer))) (e (point))
               (l1 (+ line (count-lines last b))) (l2 (+ l1 (count-lines b e) -1)))
          (setq line (+ line (count-lines last (save-excursion (goto-char b) (line-beginning-position)))))
          (setq last (save-excursion (goto-char b) (line-beginning-position)))
          (setq l1 line l2 (+ line (1- (count-lines last e))))
          (push (list x l1 l2 (buffer-substring-no-properties b e) b) out)))
      (nreverse out))))
(name (x) (and (consp x) (memq (bare (car x)) '(defun defmacro cl-defun cl-defmacro defsubst))
               (consp (cdr x)) (bare (cadr x))))
(walk (x q fn)
  (cond ((vectorp x) (mapc (lambda (y) (walk y q fn)) x))
        ((consp x) (funcall fn x q)
         (let ((q (or q (memq (bare (car x)) '(quote function \`)))))
           (while (consp x) (walk (car x) q fn) (setq x (cdr x)))
           (when x (walk x q fn))))))
'''
PROGRAMS = {
    'control': r'''
(let* ((d (aref (anvil-api-defs-search :name "anvil-git--tool-log") 0)))
  (princ (json-encode `((name . ,(alist-get 'name d)) (file . ,(file-name-nondirectory (alist-get 'file d)))
                        (start . ,(alist-get 'line d)) (end . ,(alist-get 'end-line d))))))''',
    'e': r'''
(let ((total 0) (n 0) rows)
  (dolist (f (modules "src"))
    (let (ids)
      (dolist (r (forms (text "src" f)))
        (walk (car r) nil
              (lambda (x _)
                (let (e) (while (consp x) (push (bare (car x)) e) (setq x (cdr x)))
                  (setq e (nreverse e))
                  (let ((m (memq :id e)))
                    (when (and m (stringp (cadr m)) (memq :description e))
                      (setq total (1+ total))
                      (unless (memq :intent e) (setq n (1+ n)) (push (cadr m) ids))))))))
      (when ids (push (cons (intern f) (vconcat (sort ids #'string<))) rows))))
  (princ (json-encode `((total . ,total) (missing_intent_total . ,n) (by_file . ,rows)))))''',
    'f': r'''
(let ((counts (make-hash-table :test 'equal)) (n 0) (have (modules "src")) ranked)
  (seq-doseq (c (anvil-api-git-log :path "src:" :limit 120 :no_merges t))
    (when (< n 30)
      (let* ((h (alist-get 'hash c))
             (ms (seq-filter (lambda (f) (string-match-p "\\`anvil[^/]*\\.el\\'" f))
                             (append (anvil-api-git-diff-names :path "src:" :from (concat h "^") :to h) nil))))
        (when ms (setq n (1+ n)) (dolist (f ms) (puthash f (1+ (gethash f counts 0)) counts))))))
  (maphash (lambda (f k) (when (member f have) (push (cons f k) ranked))) counts)
  (setq ranked (seq-take (sort ranked (lambda (a b) (or (> (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))) 5))
  (princ (json-encode
    (vconcat (mapcar (lambda (r)
      (let* ((ds (seq-filter (lambda (x) (name (car x))) (forms (text "src" (car r)))))
             (best (car (sort (mapcar (lambda (x) (cons (symbol-name (name (car x))) (1+ (- (nth 2 x) (nth 1 x))))) ds)
                              (lambda (a b) (or (> (cdr a) (cdr b)) (and (= (cdr a) (cdr b)) (string< (car a) (car b)))))))))
        `((file . ,(car r)) (commits . ,(cdr r)) (definitions . ,(length ds))
          (longest . ((name . ,(car best)) (lines . ,(cdr best)))))))
      ranked)))))''',
    'd': r'''
(let (changed all rows)
  (dolist (f (modules "src")) (push (cons f (text "src" f)) all))
  (setq all (nreverse all))
  (dolist (f (append (anvil-api-git-diff-names :path "src:" :from "%s" :to "HEAD") nil))
    (when (assoc f all)
      (let ((old (mapcar (lambda (r) (cons (name (car r)) (nth 3 r))) (forms (text "base" f)))))
        (dolist (r (forms (cdr (assoc f all))))
          (let ((n (name (car r))))
            (when (and n (not (member (cons n (nth 3 r)) old)))
              (push (list n f (nth 1 r) (nth 2 r)) changed)))))))
  (dolist (a all)
    (let ((s (cdr a)))
      (when (seq-some (lambda (c) (string-search (symbol-name (car c)) s)) changed)
        (let ((fs (forms s)))
          (with-temp-buffer
            (insert s)
            (dolist (r fs)
              (walk (car r) nil
                    (lambda (x q)
                      (when (and (not q) (symbol-with-pos-p (car x)) (assq (bare (car x)) changed))
                        (push (list (bare (car x)) (car a) (line-number-at-pos (symbol-with-pos-pos (car x)))
                                    (let ((n (name (car r)))) (and n (symbol-name n))))
                              rows))))))))))
  (setq rows (nreverse rows))
  (princ (json-encode (vconcat (mapcar (lambda (c)
    `((name . ,(symbol-name (car c))) (file . ,(nth 1 c)) (start . ,(nth 2 c)) (end . ,(nth 3 c))
      (callers . ,(vconcat (mapcar (lambda (r) `((file . ,(nth 1 r)) (line . ,(nth 2 r)) (in . ,(nth 3 r))))
                                   (sort (seq-filter (lambda (r) (eq (car r) (car c))) rows)
                                         (lambda (a b) (or (string< (nth 1 a) (nth 1 b))
                                                           (and (equal (nth 1 a) (nth 1 b)) (< (nth 2 a) (nth 2 b)))))))))))
    (sort changed (lambda (a b) (string< (car a) (car b)))))))))''' % BASE,
}


class FrozenTasks(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.tmp = tempfile.TemporaryDirectory()
        top = Path(cls.tmp.name)
        for name, commit in (('src', TIP), ('base', BASE)):
            subprocess.run(['git', 'init', '-q', str(top / name)], check=True)
            subprocess.run(['git', '-C', str(top / name), 'fetch', '-q', str(REPO), commit], check=True)
            subprocess.run(['git', '-C', str(top / name), 'checkout', '-q', '--detach', commit], check=True)
        cls.config = top / 'config.json'
        cls.config.write_text(json.dumps({'state_root': str(top / 'state'), 'roots': {
            n: {'path': str(top / n), 'export': True} for n in ('src', 'base')}}))
        answers = json.loads((PHASE2 / 'answers.json').read_text())
        cls.want = answers

    @classmethod
    def tearDownClass(cls):
        cls.tmp.cleanup()

    def solve(self, task):
        program = PROGRAMS[task]
        if task != 'control':
            program = f'(progn (setq max-lisp-eval-depth 20000) (cl-labels ({LIB}) {program}))'
        requests = [dict(jsonrpc='2.0', id=1, method='initialize', params={}),
                    dict(jsonrpc='2.0', id=2, method='tools/call', params=dict(
                        name='anvil-code-run', arguments=dict(program=program, output_bytes=16384)))]
        done = subprocess.run([sys.executable, str(REPO / 'code-mode/server.py'), '--config', str(self.config)],
                              input=''.join(json.dumps(r) + '\n' for r in requests),
                              text=True, capture_output=True, timeout=60)
        reply = json.loads(done.stdout.splitlines()[-1])
        value = json.loads(reply['result']['content'][0]['text'])
        if os.environ.get('E2E_VERBOSE'):
            print(task, {k: v for k, v in value.items() if k != 'output'}, value['output'][:200])
        self.assertEqual(value['status'], 'ok', value)
        self.assertNotIn('nested_failed', value)
        self.assertGreater(value['nested_calls'], 0)
        self.assertEqual(json.loads(value['output']), self.want[task])

    def test_control(self):
        self.solve('control')

    def test_d(self):
        self.solve('d')

    def test_e(self):
        self.solve('e')

    def test_f(self):
        self.solve('f')


if __name__ == '__main__':
    unittest.main()
