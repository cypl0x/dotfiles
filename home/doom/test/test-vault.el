;;; test/test-vault.el --- Tests for +vault-contained -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; How self-contained the vault is: what notes link, the degree, and what
;; brings files and web pages in.  Pages come from a server in this Emacs.

;;; Code:

(require 'ert)
(require 'cl-lib)

(eval-and-compile
  (unless (fboundp 'map!) (defmacro map! (&rest _) nil))
  (unless (fboundp 'after!) (defmacro after! (_ &rest body) `(ignore (lambda () ,@body)))))
(defvar org-directory "/nonexistent/")
(defvar +org-graph-directory)
(defvar org-mode-hook)

(let ((lisp (expand-file-name "../lisp/" (file-name-directory (or load-file-name buffer-file-name)))))
  (dolist (file '("+org-graph" "+org-vault" "+vault-contained"))
    (load (expand-file-name file lisp) nil t)))

(defmacro test-vault--with (notes &rest body)
  "Run BODY with a vault of NOTES, ((NAME . TEXT) …), at `dir', files in `out'.
%s in a text is `out'."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "vault" t))))
          (out (file-name-as-directory (file-truename (make-temp-file "outside" t))))
          (+org-graph-directory dir) (+vault-contained-bases (list out)) (+vault-contained-references nil)
          (find-file-hook nil) (org-mode-hook nil) (inhibit-message t) (+vault-contained--saving nil))
     (unwind-protect
         (progn
           (pcase-dolist (`(,name . ,text) ,notes)
             (make-directory (file-name-directory (expand-file-name name dir)) t)
             (write-region (string-replace "%s" out text) nil (expand-file-name name dir) nil 'quiet))
           ,@body)
       (dolist (buffer (buffer-list))
         (when (and (buffer-file-name buffer) (string-prefix-p dir (buffer-file-name buffer)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t) (delete-directory out t))))

(defun test-vault--text (file)
  "The text of FILE."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun test-vault--states (data)
  "DATA's targets as (KIND STATE NAME LINKS)."
  (mapcar (lambda (item) (list (plist-get item :kind) (plist-get item :state)
                               (file-name-nondirectory (plist-get item :target)) (length (plist-get item :places))))
          (plist-get data :targets)))

(ert-deftest vault/links-are-found-and-text-is-not ()
  (with-temp-buffer
    (insert "[[file:a.png]] (see https://x.org/a_(b)) and https://x.org/c.\n"
            "=[[file:no.png]]= ~https://no.org~\n#+begin_src sh\ncurl https://no.org\n#+end_src\n"
            "* H\n:PROPERTIES:\n:URL: https://no.org\n:END:\n# https://no.org\n[[https://y.org][Why: that]] end\n")
    (should (equal (mapcar (lambda (link) (plist-get link :raw)) (+vault-contained-links))
                   '("file:a.png" "https://x.org/a_(b)" "https://x.org/c" "https://y.org")))))

(ert-deftest vault/degree-counts-targets-once-and-references-never ()
  (test-vault--with '(("n.org" . "* A\n:PROPERTIES:\n:ID: i1\n:END:\n[[file:in.png]] [[file:in.png]] [[id:i1]] [[id:i2]]\n[[file:%sout.txt]] [[%sout.txt]] [[file:%sgone.txt]]\n[[file:%s.secret]] [[file:%s]] [[/ssh:h:/x]] [[*A]] [[https://x.org]]\n"))
    (write-region "x" nil (expand-file-name "in.png" dir)) (write-region "x" nil (expand-file-name "out.txt" out))
    (write-region "x" nil (expand-file-name ".secret" out))
    (let ((data (+vault-contained-read)))
      (should (equal (test-vault--states data)
                     `((file inside "in.png" 2) (note inside "id:i1" 1) (note missing "id:i2" 1) (file outside "out.txt" 2)
                       (file missing "gone.txt" 1) (file reference ".secret" 1)
                       (file reference ,(file-name-nondirectory (directory-file-name out)) 1)
                       (file reference "x" 1) (web outside "x.org" 1))))
      ;; 3 + 1 of 3 + 1 + 1 + 3 + 3 + 1.
      (should (= (round (+vault-contained-degree data)) 33))
      ;; The one worth most is first; together they are what is missing.
      (let ((suggestions (+vault-contained-suggestions data)))
        (should (= (length suggestions) 3))
        (should-not (seq-find (lambda (s) (string-search "secret" (format "%S" (plist-get s :why)))) suggestions))
        (should (<= 98 (apply #'+ (mapcar (lambda (s) (plist-get s :impact)) suggestions)) 102))))))

(ert-deftest vault/files-come-in-and-links-follow ()
  (test-vault--with '(("sub/n.org" . "See [[file:%sa b.txt::3][it]] and [[%sa b.txt]].\n") ("m.org" . "[[file:%sa b.txt]]\n"))
    (write-region "hello" nil (expand-file-name "a b.txt" out))
    (+vault-contained-copy-files (+vault-contained--in (plist-get (+vault-contained-read) :targets) 'file 'outside))
    (should (equal (test-vault--text (expand-file-name ".attach/files/a b.txt" dir)) "hello"))
    (should (equal (test-vault--text (expand-file-name "sub/n.org" dir))
                   "See [[file:../.attach/files/a b.txt::3][it]] and [[file:../.attach/files/a b.txt]].\n"))
    (should (equal (test-vault--text (expand-file-name "m.org" dir)) "[[file:.attach/files/a b.txt]]\n"))
    (should (= (+vault-contained-degree (+vault-contained-read)) 100))))

(ert-deftest vault/links-broken-by-a-move-are-mended ()
  (test-vault--with '(("agent/r.org" . "[[file:../Proj/README.org]] [[file:../old.org]] [[file:../nowhere.txt]]\n")
                      ("README.org" . "x\n") ("archive/old.org" . "y\n"))
    (make-directory (expand-file-name "Proj" out)) (write-region "p" nil (expand-file-name "Proj/README.org" out))
    (let ((suggestions (+vault-contained-suggestions (+vault-contained-read))))
      ;; The project's README is not the vault's.
      (should (equal (sort (mapcar (lambda (s) (plist-get s :id)) suggestions) #'string<) '("lost" "moved" "relink")))
      (dolist (id '("moved" "relink"))
        (funcall (plist-get (seq-find (lambda (s) (equal (plist-get s :id) id)) suggestions) :do))))
    (should (equal (test-vault--text (expand-file-name "agent/r.org" dir))
                   (format "[[file:%s]] [[file:../archive/old.org]] [[file:../nowhere.txt]]\n"
                           (file-relative-name (expand-file-name "Proj/README.org" out) (expand-file-name "agent/" dir)))))))

(ert-deftest vault/unsaved-edits-stay-unsaved ()
  (test-vault--with '(("n.org" . "[[file:%sa.txt]]\n"))
    (write-region "x" nil (expand-file-name "a.txt" out))
    (with-current-buffer (find-file-noselect (expand-file-name "n.org" dir))
      (goto-char (point-max)) (insert "mine\n")
      (+vault-contained-copy-files (+vault-contained--in (plist-get (+vault-contained-read) :targets) 'file 'outside))
      (should (buffer-modified-p))
      (should (equal (buffer-string) "[[file:.attach/files/a.txt]]\nmine\n")))
    (should (string-search out (test-vault--text (expand-file-name "n.org" dir))))))

(ert-deftest vault/what-git-ignores-does-not-travel ()
  (skip-unless (executable-find "git"))
  (test-vault--with '(("n.org" . "[[file:a.png]] [[file:b.png]]\n") (".gitignore" . "b.png\n") ("a.png" . "x") ("b.png" . "x"))
    (let ((default-directory dir) (process-environment (append '("GIT_DIR" "GIT_WORK_TREE" "GIT_INDEX_FILE") process-environment)))
      (call-process "git" nil nil nil "init" "-q")
      (should (equal (mapcar #'cadr (test-vault--states (+vault-contained-read))) '(inside ignored))))))

;;;; Web pages

(defvar test-vault--pages nil "What the server has: (PATH TYPE . BODY).")

(defmacro test-vault--serving (pages &rest body)
  "Run BODY with PAGES served at `base'."
  (declare (indent 1))
  `(let* ((test-vault--pages ,pages)
          (server (make-network-process
                   :name "test-web" :server t :host "127.0.0.1" :service t :family 'ipv4 :coding 'binary :noquery t
                   :filter (lambda (process request)
                             (when (string-match "\\`GET \\([^ ?]+\\)" request)
                               (let ((page (cdr (assoc (match-string 1 request) test-vault--pages))))
                                 (process-send-string
                                  process
                                  (if page (format "HTTP/1.1 200 OK\r\nContent-Type: %s\r\nContent-Length: %d\r\nConnection: close\r\n\r\n%s"
                                                   (car page) (string-bytes (cdr page)) (cdr page))
                                    "HTTP/1.1 404 Not Found\r\nContent-Length: 0\r\nConnection: close\r\n\r\n")))))))
          (base (format "http://127.0.0.1:%d" (process-contact server :service))))
     (unwind-protect (progn ,@body) (delete-process server))))

(defun test-vault--wait ()
  "Wait until the pages are saved."
  (let ((deadline (+ (float-time) 20)))
    (while (and +vault-contained--saving (< (float-time) deadline)) (accept-process-output nil 0.05))
    (should-not +vault-contained--saving)))

(ert-deftest vault/a-web-page-is-saved-as-one-file ()
  (skip-unless (executable-find "curl"))
  (let ((words (string-join (make-list 60 "words to read") " ")))
    (test-vault--serving
        (list (cons "/dir/a" (cons "text/html; charset=iso-8859-1"
                                   (concat "<!DOCTYPE html><html><head><title>Caf\351 &amp; more</title><base href=\"/dir/\"><link rel=stylesheet href='s.css'>"
                                           "<link rel=preload href=x.js><script>if (a > b) steal()</script></head><body><p>" words
                                           "<img src=\"tiny.gif\" data-src=\"p.png\" srcset=\"q.png 2x\" alt=\"A pic\"><img src=/gone.png>"
                                           "<a href=\"b?x=1&amp;y=2\">next</a> <a href='#sec'>here</a><iframe src='//v.org/e'></iframe></body></html>")))
              (cons "/dir/s.css" (cons "text/css" "@import 'more.css'; p > a { background: url(bg.png) } b { background: url('nope.png') }"))
              (cons "/dir/p.png" (cons "image/png" "PNG\1")) (cons "/dir/bg.png" (cons "image/png" "BG\2")))
      (test-vault--with (list (cons "n.org" (format "[[%s/dir/a][A]], again %s/dir/a.\n" base base)))
        (+vault-contained-save-pages (list (concat base "/dir/a")))
        (test-vault--wait)
        (let* ((saved (car (directory-files (expand-file-name ".attach/web/" dir) nil "html\\'")))
               (html (test-vault--text (expand-file-name (concat ".attach/web/" saved) dir))))
          (should (string-prefix-p "127.0.0.1-café-amp-more-" saved))
          (should (equal (test-vault--text (expand-file-name "n.org" dir))
                         (format "[[%s/dir/a][A]] ([[file:.attach/web/%s][copy]]), again %s/dir/a ([[file:.attach/web/%s][copy]]).\n" base saved base saved)))
          (should (string-prefix-p "<!DOCTYPE html>\n<!-- saved from " html))
          (should (string-search "Café" html))
          (should (string-search "Content-Security-Policy" html))
          (dolist (gone '("<script" "steal" "@import" "srcset" "x.js" "tiny.gif" "<iframe" "<base" "iso-8859"))
            (should-not (string-search gone html)))
          (should (string-search (concat "<img src=\"data:image/png;base64," (base64-encode-string "PNG\1") "\" alt=\"A pic\">") html))
          (should (string-search (format "p > a { background: url(\"data:image/png;base64,%s\") }" (base64-encode-string "BG\2")) html))
          (should (string-search "b { background: url(\"data:,\") }" html))
          (should (string-search (format "href=\"%s/dir/b?x=1&amp;y=2\"" base) html))
          (should (string-search "<a href='#sec'>" html))
          (should (string-search "https\\?://v.org/e" (replace-regexp-in-string "https?" "https\\\\?" html)))
          ;; Known as here now, and not saved twice into the note.
          (should (= (+vault-contained-degree (+vault-contained-read)) 100))
          (+vault-contained--add-copy (concat base "/dir/a") (expand-file-name (concat ".attach/web/" saved) dir))
          (should (= 2 (cl-count ?\( (test-vault--text (expand-file-name "n.org" dir)))))))))) 

(ert-deftest vault/a-pdf-is-saved-as-it-is-and-a-dead-link-said ()
  (skip-unless (executable-find "curl"))
  (test-vault--serving (list (cons "/x.pdf" (cons "application/pdf" "%PDF-1.4 x")))
    (test-vault--with (list (cons "n.org" (format "%s/x.pdf %s/none\n" base base)))
      (let (said (inhibit-message nil))
        (cl-letf (((symbol-function 'message) (lambda (&rest args) (when (car args) (setq said (apply #'format args))))))
          (+vault-contained-save-pages (list (concat base "/none") (concat base "/x.pdf")) t)
          (test-vault--wait))
        (should (string-match-p "1 page saved.*not saved: .*/none (it could not be loaded)" said)))
      (should (string-match-p "/x\\.pdf (\\[\\[file:\\.attach/web/127\\.0\\.0\\.1-x-pdf-[0-9a-f]+\\.pdf\\]\\[copy\\]\\]) [^ ]*/none\n"
                              (test-vault--text (expand-file-name "n.org" dir)))))))

(ert-deftest vault/import-at-point ()
  (test-vault--with '(("n.org" . "A [[file:%sa.el]] b\n[[file:%s.netrc]]\n[[file:%s]]\nplain\n"))
    (write-region "(foo)\n* x\n" nil (expand-file-name "a.el" out)) (write-region "pw" nil (expand-file-name ".netrc" out))
    (with-current-buffer (find-file-noselect (expand-file-name "n.org" dir))
      (org-mode)
      ;; Its text into the note.
      (goto-char 8) (+vault/import t)
      (should (string-match-p "b\n#\\+caption: a\\.el, [-0-9]+\n#\\+begin_src \\(?:emacs-lisp\\|lisp-data\\)\n(foo)\n,\\* x\n#\\+end_src\n" (buffer-string)))
      ;; Secrets and folders stay out.
      (dolist (what '(".netrc]]" "]]\nplain"))
        (goto-char (point-min)) (search-forward what) (goto-char (match-beginning 0))
        (should-error (+vault/import) :type 'user-error) (should-error (+vault/import t) :type 'user-error))
      (goto-char 8) (+vault/import)
      (should (string-search "[[file:.attach/files/a.el]]" (buffer-string))))
    (should (equal (directory-files (expand-file-name ".attach/files/" dir) nil "\\`[^.]") '("a.el")))
    (should-not (file-exists-p (expand-file-name ".attach/files/.netrc" dir)))))

(ert-deftest vault/the-page-draws ()
  (test-vault--with '(("n.org" . "[[file:%sa.txt]] [[https://x.org]] [[file:%s]]\n"))
    (write-region "x" nil (expand-file-name "a.txt" out))
    (let ((+vault-contained-dismissed-file (expand-file-name "dismissed" out)))
      (with-temp-buffer
        (+vault-contained-mode)
        (+vault-contained--render-page)
        (let ((text (buffer-string)))
          (should (string-match-p "0 % +of what the notes need" text))
          (should (string-match-p " 1 .*Copy 1 file" text))
          (should (string-search "References, not counted" text)))
        (should (= (length (+vault-contained-tables)) 2))))))

(provide 'test-vault)
;;; test-vault.el ends here
