;;; strata-backend-test.el --- Tests for the backends -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-test (expand-file-name "strata-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-backend)

(defmacro strata-backend-test--in (&rest body)
  "Run BODY while recording, with an empty git project `root'."
  (declare (indent 0) (debug t))
  `(strata-test--recording
     (let* ((strata-backend-exclude nil) (strata-backend--jobs (make-hash-table :test 'equal))
            (strata-backend--noted (make-hash-table)) (strata-backend--roots nil)
            (strata-backend--soon nil) (strata-backend-pauses nil)
            (root (file-name-as-directory (file-truename (concat work "a project")))))
       (make-directory root)
       (strata-backend-test--git root "init" "-q" "-b" "main")
       ,@body)))

(defun strata-backend-test--git (root &rest args)
  "Call git with ARGS as one does by hand in ROOT."
  (let ((default-directory root))
    (with-temp-buffer
      (unless (eq 0 (apply #'call-process "git" nil t nil "-c" "user.name=x" "-c" "user.email=x@x"
                           "-c" "commit.gpgsign=false" args))
        (error "Git: %s" (buffer-string)))
      (buffer-string))))

(defun strata-backend-test--write (root name text)
  "Write TEXT, bytes, into the file NAME in ROOT."
  (let ((file (expand-file-name name root)) (coding-system-for-write 'no-conversion))
    (make-directory (file-name-directory file) t)
    (write-region (encode-coding-string text 'utf-8-emacs-unix) nil file nil 'silent)))

(defun strata-backend-test--wait ()
  "Wait until no backend is at work."
  (let ((end (+ (float-time) 30)))
    (while (and (< (float-time) end)
                (cl-loop for job being the hash-values of strata-backend--jobs
                         thereis (or (strata-job-again job) (process-live-p (strata-job-process job))
                                     (get-buffer " *strata version*"))))
      (accept-process-output nil 0.01))
    (should (< (float-time) end))))

(defun strata-backend-test--files (directory)
  "Everything below DIRECTORY but .git: a list of (NAME KIND CONTENT)."
  (let ((default-directory (file-name-as-directory directory)))
    (sort (cl-loop for file in (directory-files-recursively
                                directory "" nil (lambda (dir) (not (equal ".git" (file-name-nondirectory dir)))))
                   collect (list (file-relative-name file directory)
                                 (or (file-symlink-p file) (logand #o100 (file-modes file)))
                                 (if (file-symlink-p file) ""
                                   (with-temp-buffer
                                     (set-buffer-multibyte nil)
                                     (insert-file-contents-literally file) (buffer-string)))))
          (lambda (a b) (string< (car a) (car b))))))

(defun strata-backend-test--back (backend root version)
  "The files of ROOT in VERSION, given back by BACKEND."
  (let ((target (make-temp-file "strata-back" t)))
    (unwind-protect (progn (strata-backend-fetch backend root version target)
                           (strata-backend-test--files target))
      (delete-directory target t))))

(defun strata-backend-test--round-trip (backend)
  "Three versions of a project full of odd files come back from BACKEND."
  (let ((strata-backends (list backend)))
    (strata-backend-test--in
      (let (states)
        (dolist (file '(("plain.org" . "* One\ntext ü €\n") ("no end" . "x") ("empty" . "")
                        ("dos.txt" . "a\r\nb\r\n") ("mixed.txt" . "a\r\nb\n") ("bytes" . "\0\1\377\376\0")
                        ("deep/er/file.el" . "(a)") ("a [b]*?.txt" . "star") ("new\nline" . "odd")
                        ("ünï $HOME 😀" . "name") ("-n" . "dash") ("ident.c" . "$Id$\n")
                        (".gitattributes" . "* text=auto eol=crlf\n*.c ident\n*.org filter=shout\n")
                        (".gitignore" . "*.o\nsecret*\n")))
          (strata-backend-test--write root (car file) (cdr file)))
        (strata-backend-test--git root "config" "filter.shout.clean" "tr a-z A-Z")
        (make-symbolic-link "plain.org" (expand-file-name "link" root))
        (make-symbolic-link "/nowhere" (expand-file-name "dead link" root))
        (set-file-modes (expand-file-name "no end" root) #o755)
        (push (strata-backend-test--files root) states)
        (strata-backend-test--write root "made.o" "ignored")
        (strata-backend-test--write root "secret [1]*.txt" "ignored")
        (strata-backend-save root) (strata-backend-test--wait)
        ;; Nothing new: no version.
        (strata-backend-save root) (strata-backend-test--wait)
        (delete-file (expand-file-name "empty" root))
        (strata-backend-test--write root "plain.org" "* One\nother\n")
        (rename-file (expand-file-name "deep" root) (expand-file-name "shallow" root))
        (cl-flet ((kept () (cl-remove-if (lambda (file) (member (car file) '("made.o" "secret [1]*.txt")))
                                         (strata-backend-test--files root))))
          (push (kept) states)
          (strata-backend-save root) (strata-backend-test--wait)
          (strata-backend-test--write root "plain.org" "* One\nlast\n")
          (push (kept) states)
          (strata-backend-save root) (strata-backend-test--wait))
        (cl-loop for job being the hash-values of strata-backend--jobs
                 do (should-not (strata-job-error job)))
        (let ((versions (strata-backend-versions backend root)))
          (should (= 3 (length versions)))
          (cl-loop for (version time _) in versions for state in states do
                   (should (< (abs (- time (float-time))) 60))
                   (should (equal state (strata-backend-test--back backend root version))))
          ;; One file: when it changed, and what it was.
          (should (= 3 (length (strata-backend-versions backend root "plain.org"))))
          (should (= 1 (length (strata-backend-versions backend root "a [b]*?.txt"))))
          (let ((target (make-temp-file "strata-back" t)))
            (strata-backend-fetch backend root (car (nth 1 versions)) target "plain.org")
            (should (equal '(("plain.org" 0 "* One\nother\n")) (strata-backend-test--files target)))
            (delete-directory target t)))))))

(ert-deftest strata/backend-git ()
  "Git gives every version back byte for byte."
  (strata-backend-test--round-trip 'git))

(ert-deftest strata/backend-restic ()
  "Restic gives every version back byte for byte."
  (skip-unless (executable-find "restic"))
  (let* ((store (make-temp-file "strata-restic" t)) (strata-restic-repository (concat store "/r"))
         (strata-restic-password-command "echo test")
         (process-environment (cons (concat "RESTIC_CACHE_DIR=" store "/cache") process-environment)))
    (unwind-protect (strata-backend-test--round-trip 'restic)
      (delete-directory store t))))

(ert-deftest strata/backend-leaves-git-alone ()
  "The project's own repository is the same before and after, to the byte."
  (strata-backend-test--in
    (strata-backend-test--write root "a.txt" "one\n")
    (strata-backend-test--write root "b.txt" "one\n")
    (strata-backend-test--git root "add" ".")
    (strata-backend-test--git root "commit" "-q" "-m" "first")
    (strata-backend-test--write root "a.txt" "staged\n")
    (strata-backend-test--git root "add" "a.txt")
    (strata-backend-test--write root "a.txt" "not staged\n")
    (strata-backend-test--write root "new.txt" "new\n")
    (strata-backend-test--write root ".git/info/exclude" "private\n")
    (strata-backend-test--write root "private" "not to be kept\n")
    (cl-flet ((all () (cl-loop for file in (directory-files-recursively (concat root ".git") "")
                               collect (cons file (with-temp-buffer (insert-file-contents-literally file)
                                                                    (buffer-hash))))))
      (let ((before (all))
            ;; As in a git hook: these must not lead there.
            (process-environment (append (list (concat "GIT_DIR=" root ".git") (concat "GIT_INDEX_FILE=" root ".git/index"))
                                         process-environment)))
        (strata-backend-save root) (strata-backend-test--wait)
        (should (= 1 (length (strata-backend-versions 'git root))))
        (should (equal before (all)))
        (should (equal '("a.txt" "b.txt" "new.txt")
                       (mapcar #'car (strata-backend-test--back
                                      'git root (caar (strata-backend-versions 'git root))))))))))

(ert-deftest strata/backend-note ()
  "A version says who edited what, and which steps are in it."
  (strata-backend-test--in
    (let ((strata-backend-delay 0.05) (file (concat root "a.org")) (strata-user-name "Ada"))
      (strata-backend-test--write root "a.org" "* One\n")
      (strata-backend-mode 1)
      (unwind-protect
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-max))
            (let ((strata-author-functions (list (lambda () '(:author agent :name "Bot" :id 1)))))
              (insert "by the bot\n") (insert "more\n"))
            (let ((strata-author-functions (list (lambda () '(:author user))))) (insert "mine\n"))
            (save-buffer)
            (let ((end (+ (float-time) 10)))
              (while (and (< (float-time) end) (zerop (hash-table-count strata-backend--jobs)))
                (accept-process-output nil 0.01)))
            (strata-backend-test--wait)
            (let ((note (nth 2 (car (strata-backend-versions 'git root)))))
              (should (string-prefix-p "a.org: 2 by Bot, 1 by Ada\n" note))
              (should (string-match-p "^Strata-Steps: [0-9]+ [0-9]+-[0-9]+$" note)))
            ;; Written by another program: found by the regular look.
            (strata-backend-test--write root "b.org" "outside\n")
            (strata-backend--look) (strata-backend-test--wait)
            (should (equal "Written outside Emacs" (nth 2 (car (strata-backend-versions 'git root))))))
        (strata-backend-mode -1)))))

(ert-deftest strata/backend-view ()
  "A former version is shown, and the text made like it again."
  (require 'strata)
  (strata-backend-test--in
    (strata-backend-test--write root "a.org" "* One\nold ü\n")
    (with-current-buffer (find-file-noselect (concat root "a.org"))
      (strata-document)
      (strata-backend-save root) (strata-backend-test--wait)
      (goto-char (point-max)) (insert "* New\n") (save-buffer)
      (strata-backend-save root) (strata-backend-test--wait)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_ table &rest _) (car (last (all-completions "" table))))))
        (save-window-excursion
          (strata-versions)
          (with-current-buffer (window-buffer)
            (should strata-view-mode)
            (should (equal "* One\nold ü\n" (buffer-string)))
            (should-not (strata-document))
            (strata-view-restore)))
        (should (equal "* One\nold ü\n" (buffer-string)))
        (should-error
         (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) root))) (strata-versions t)))
        (let ((target (concat work "whole")))
          (cl-letf (((symbol-function 'read-directory-name) (lambda (&rest _) target)))
            (save-window-excursion (strata-versions t) (kill-buffer (window-buffer))))
          (should (equal '(("a.org" 0 "* One\nold \303\274\n")) (strata-backend-test--files target))))))))

(ert-deftest strata/backend-too-large ()
  "A large project is not kept unless one asks; a failure is said once."
  (strata-backend-test--in
    (let ((strata-backend-most 1) (said 0))
      (strata-backend-test--write root "big" (make-string 2000000 ?x))
      (strata-backend-save root) (strata-backend-test--wait)
      (let ((job (gethash (cons 'git root) strata-backend--jobs)))
        (should (strata-job-refused job))
        (should-not (strata-backend-versions 'git root))
        (strata-backend-save root t) (strata-backend-test--wait)
        (should-not (strata-job-refused job))
        (should (= 1 (length (strata-backend-versions 'git root))))
        (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf said)))
                  ((symbol-function 'strata-backend-save-command)
                   (lambda (&rest _) (list nil "sh" "-c" "echo broken >&2; exit 1"))))
          (strata-backend-save root) (strata-backend-test--wait)
          (strata-backend-save root) (strata-backend-test--wait))
        (should (= 1 said))
        (should (equal "broken" (strata-job-error job)))
        (strata-backend-save root) (strata-backend-test--wait)
        (should-not (strata-job-error job))))))

(provide 'strata-backend-test)
;;; strata-backend-test.el ends here
