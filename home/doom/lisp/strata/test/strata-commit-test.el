;;; strata-commit-test.el --- Tests for commits out of all that changed -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-backend-test (expand-file-name "strata-backend-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-commit)

(defmacro strata-commit-test--in (&rest body)
  "Run BODY with a git project `root' that has a commit and many changes since."
  (declare (indent 0) (debug t))
  `(let* ((work (file-name-as-directory (file-truename (make-temp-file "strata-commit" t))))
          (root (concat work "p/")) (strata-directory (concat work "s/")) (strata-backend-exclude nil)
          (process-environment (append '("GIT_AUTHOR_NAME=x" "GIT_AUTHOR_EMAIL=x@x" "GIT_COMMITTER_NAME=x"
                                         "GIT_COMMITTER_EMAIL=x@x" "GIT_CONFIG_GLOBAL=/dev/null")
                                       process-environment)))
     (make-directory root) (make-directory strata-directory)
     (unwind-protect
         (progn
           (strata-backend-test--git root "init" "-q" "-b" "main")
           (pcase-dolist (`(,name . ,text)
                          '(("a.el" . "(defun a ()\n  1)\n\n(defun b ()\n  2)\n\n(defun c ()\n  3)\n")
                            ("n.org" . "* One\nold\n* Two\nold\n") ("gone.txt" . "x\n") ("run.sh" . "echo\n")
                            ("bytes" . "\0\1") ("no end" . "a\nb") ("ü b.txt" . "u\n")))
             (strata-backend-test--write root name text))
           (strata-backend-test--git root "add" ".")
           (strata-backend-test--git root "commit" "-q" "-m" "first")
           ,@body)
       (dolist (buffer (buffer-list))
         (when (string-prefix-p work (or (buffer-file-name buffer) (buffer-local-value 'default-directory buffer)))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory work t))))

(defun strata-commit-test--change (root)
  "Change ROOT in all the ways there are."
  (pcase-dolist (`(,name . ,text)
                 '(("a.el" . ";; new\n(defun a ()\n  10)\n\n(defun b ()\n  2)\n\n(defun c ()\n  30)\n")
                   ("n.org" . "* One\nnew\n* Two\nold\n* Three\nx\n** Sub\n* Four\ny\n") ("bytes" . "\0\2")
                   ("no end" . "a\nB") ("ü b.txt" . "U\n") ("dir/new" . "n\n") ("empty" . "")))
    (strata-backend-test--write root name text))
  (delete-file (concat root "gone.txt"))
  (set-file-modes (concat root "run.sh") #o755))

(ert-deftest strata/commit-parts ()
  "The pieces are what changed; an inserted Org text is cut at its headings."
  (strata-commit-test--in
    (strata-commit-test--change root)
    (pcase-let ((`(,_ ,_ ,_ ,parts) (strata-commit--gather root)))
      (should (equal (cl-loop for i from 1 to (length parts) collect i) (mapcar #'strata-part-n parts)))
      (should (equal '(("a.el" ";; new\n") ("a.el" "  10)\n") ("a.el" "  30)\n") ("bytes" nil) ("dir/new" nil)
                       ("empty" nil) ("gone.txt" nil) ("n.org" "new\n") ("n.org" "* Three\nx\n** Sub\n")
                       ("n.org" "* Four\ny\n") ("no end" "B") ("run.sh" nil) ("ü b.txt" "U\n"))
                     (mapcar (lambda (part) (list (strata-part-file part)
                                                  (and (not (strata-part-whole part)) (apply #'concat (strata-part-new part)))))
                             parts)))
      (should (equal '("* One" "* Three" "* Four")
                     (cl-loop for part in parts when (equal "n.org" (strata-part-file part))
                              collect (strata-part-section part)))))))

(ert-deftest strata/commit-same-second ()
  "A change of the same length in the second of the commit is seen.
Git tells it by the time of the index; a copy of it with a time of its own
said that nothing had changed."
  (strata-commit-test--in
    (let ((file (concat root "gone.txt")) (index (concat root ".git/index"))
          (then (time-subtract nil 100)))
      (set-file-times file then)
      (strata-backend-test--git root "add" ".")
      (write-region "y\n" nil file nil 'silent)
      (set-file-times file then)
      ;; The time a change of the file's state can't be set: git is told not to look.
      (strata-backend-test--git root "config" "core.trustctime" "false")
      (set-file-times index then)
      (should (equal "y\n" (strata-commit--git root nil nil "show"
                                               (concat (strata-commit-tree root) ":gone.txt")))))))

(ert-deftest strata/commit-any-order ()
  "However the pieces are sorted, all commits together give the files as they are."
  (random "strata commit")
  (strata-commit-test--in
    (strata-commit-test--change root)
    (pcase-let ((`(,_ ,from ,to ,parts) (strata-commit--gather root)))
      (dotimes (_ 8)
        (let ((groups (make-vector 4 nil)))
          (dolist (part parts) (push part (aref groups (random 4))))
          (should (equal to (car (last (strata-commit-trees root from (append groups nil)))))))))))

(ert-deftest strata/commit-make ()
  "Commits are made, what was left out stays, the files are not touched."
  (strata-commit-test--in
    (strata-commit-test--change root)
    (strata-backend-test--git root "add" "a.el")
    (pcase-let* ((`(,head ,from ,to ,parts) (strata-commit--gather root))
                 (files (strata-backend-test--files root)) (index (strata-backend-test--git root "ls-files" "-s"))
                 (groups (list (list "feat: ünï\n\nWhy." (nth 0 parts) (nth 7 parts)) (cons nil (nthcdr 8 parts))
                               (cons "rest" (append (cl-subseq parts 1 7) nil)))))
      ;; Until one says so, nothing of the project's git has changed.
      (should (equal index (strata-backend-test--git root "ls-files" "-s")))
      (should (= 2 (length (strata-commit-make root head (cons from to) groups))))
      (should (equal files (strata-backend-test--files root)))
      (should (equal "rest\nfeat: ünï\nfirst\n" (strata-backend-test--git root "log" "--format=%s")))
      (should (equal ";; new\n(defun a ()\n  1)\n\n(defun b ()\n  2)\n\n(defun c ()\n  3)\n"
                     (strata-backend-test--git root "show" "HEAD~1:a.el")))
      (should (equal "* One\nnew\n* Two\nold\n" (strata-backend-test--git root "show" "HEAD:n.org")))
      (should (equal " M n.org\n M \"no end\"\n M run.sh\n M \"\\303\\274 b.txt\"\n"
                     (strata-backend-test--git root "status" "--short")))
      ;; Someone else commits meanwhile: nothing is lost, nothing is made.
      (pcase-let ((`(,head ,from ,to ,parts) (strata-commit--gather root)))
        (strata-backend-test--git root "commit" "-q" "--allow-empty" "-m" "between")
        (should-error (strata-commit-make root head (cons from to) (list (cons "x" parts))))
        (should (equal "between" (strata-commit--line root "log" "-1" "--format=%s")))))))

(ert-deftest strata/commit-first ()
  "A project without a commit gets its first."
  (strata-commit-test--in
    (delete-directory (concat root ".git") t)
    (strata-backend-test--git root "init" "-q" "-b" "main")
    (pcase-let ((`(,head ,from ,to ,parts) (strata-commit--gather root)))
      (should-not head)
      (strata-commit-make root head (cons from to) (list (cons "all" parts)))
      (should (equal "" (strata-backend-test--git root "status" "--short"))))))

(ert-deftest strata/commit-groups ()
  "A model's answer is mended: numbers twice, unknown or missing."
  (cl-flet ((part (n file) (strata-part--make :n n :file file)))
    (let ((parts (list (part 1 "a") (part 2 "a") (part 3 "b") (part 4 "c"))))
      (should (equal '(("x" 1 2) ("y" 3) ("Change c" 4))
                     (mapcar (lambda (group) (cons (car group) (mapcar #'strata-part-n (cdr group))))
                             (strata-commit-groups '(("x" 1 9) ("y" 1 3) ("z" 3)) parts)))))))

(defun strata-commit-test--sorted (root)
  "What `strata-commit-sort' gives for ROOT, waited for."
  (let ((parts (nth 3 (strata-commit--gather root))) result (end (+ 20 (float-time))))
    (strata-commit-sort root parts (lambda (&rest args) (setq result args)))
    (while (and (null result) (< (float-time) end)) (accept-process-output nil 0.05))
    result))

(ert-deftest strata/commit-secrets ()
  "What gitleaks marks is not sent; without gitleaks nothing is."
  (strata-commit-test--in
    (let* ((sent nil) (key (concat "ghp_" "a8Kq2LmZ0xTbV5cYw3nR7sJ1dF4gH6uPeQ9i"))
           (strata-commit-ask-function
            (lambda (_ prompt _ then)
              (push prompt sent)
              (funcall then '((commits ((message . "all") (pieces 1 2 3)))) nil))))
      (strata-backend-test--write root "n.org" "* One\nharmless words\n* Two\nold\n")
      (strata-backend-test--write root "ü b.txt" (format "token = \"%s\"\n" key))
      (strata-backend-test--write root "new file" (format "seen\ntoken = \"%s\"\n" key))
      (cl-letf (((symbol-function 'executable-find) #'ignore))
        (pcase-let ((`(,groups ,how ,_) (strata-commit-test--sorted root)))
          (should (= 3 (length groups))) (should (string-search "without gitleaks" how)) (should-not sent)))
      (skip-unless (executable-find "gitleaks"))
      (pcase-let ((`(,groups ,_ ,secrets) (strata-commit-test--sorted root)))
        (should (= 1 (length groups)))
        (should (equal '("new file" "ü b.txt") (sort (mapcar #'strata-part-file secrets) #'string<)))
        (should (= 1 (length sent)))
        (should (string-search "harmless words" (car sent)))
        (should-not (string-search key (car sent))))
      ;; In a heading beside a change it is not sent either.
      (setq sent nil)
      (strata-backend-test--write root "n.org" (format "* token = \"%s\"\nold\n* Two\nold\n" key))
      (strata-backend-test--git root "commit" "-q" "-a" "-m" "second")
      (strata-backend-test--write root "n.org" (format "* token = \"%s\"\nother\n* Two\nnew\n" key))
      (should (string-search "beside the changes" (nth 1 (strata-commit-test--sorted root))))
      (should-not sent))))

(ert-deftest strata/commit-buffer ()
  "The proposal is changed by its keys and then done."
  (strata-commit-test--in
    (strata-backend-test--write root "a.el" "(defun a ()\n  10)\n\n(defun b ()\n  2)\n\n(defun c ()\n  30)\n")
    (strata-backend-test--write root "ü b.txt" "U\n")
    (let ((strata-commit-ask-function nil) (default-directory root))
      (save-window-excursion
        (strata-commit)
        (with-current-buffer "*strata commit: p*"
          (cl-flet ((shape () (mapcar (lambda (group) (cons (car group) (mapcar #'strata-part-n (cdr group))))
                                      strata-commit--groups))
                    (at (n) (goto-char (point-min))
                      (goto-char (prop-match-beginning
                                  (text-property-search-forward
                                   'strata-part n (lambda (n part) (and part (= n (strata-part-n part)))))))))
            (should (equal '(("Change a.el" 1 2) ("Change ü b.txt" 3)) (shape)))
            (at 2) (strata-commit-show) (should (string-search "      +  30)\n" (buffer-string)))
            (strata-commit-split)
            (should (equal '(("Change a.el" 1) ("Change a.el" 2) ("Change ü b.txt" 3)) (shape)))
            (at 2) (strata-commit-join)
            (should (equal '(("Change a.el" 1) ("Change a.el" 2 3)) (shape)))
            (at 1)
            (cl-letf (((symbol-function 'completing-read) (lambda (_ table &rest _) (car (all-completions "" table)))))
              (strata-commit-move))
            (should (equal '(("Change a.el" 1 2 3)) (shape)))
            (at 3) (strata-commit-leave-out)
            (should (equal '(("Change a.el" 1 2) (nil 3)) (shape)))
            (strata-commit-do))))
      (should (equal "Change a.el\nfirst\n" (strata-backend-test--git root "log" "--format=%s")))
      (should (string-search "b.txt" (strata-backend-test--git root "status" "--short")))
      (should (string-search ":commits 1" (with-temp-buffer (insert-file-contents (concat strata-directory "commits.eld"))
                                                            (buffer-string)))))))

(ert-deftest strata/commit-unasked ()
  "Commits are proposed when enough has changed and the project is at rest."
  (strata-commit-test--in
    (let* ((strata-commit-ask-function nil) (told nil) (strata-commit-projects (list root))
           (strata-commit-announce-function (lambda (_ buffer) (push buffer told)))
           (strata-commit--looked (make-hash-table :test 'equal)) (strata-backend--jobs (make-hash-table :test 'equal))
           (job (strata-job--make :backend 'git :root root :version "1" :made (float-time))))
      (puthash (cons 'git root) job strata-backend--jobs)
      (cl-flet ((look ()
                  (strata-commit-look)
                  (let ((end (+ (float-time) 5)))
                    (while (and (< (float-time) end) (process-list)) (accept-process-output nil 0.02)))
                  (length told)))
        (cl-letf (((symbol-function 'run-with-idle-timer) (lambda (_ _ fn) (funcall fn))))
          (strata-backend-test--write root "a.el" "(a)\n")
          (should (= 0 (look)))         ; not at rest
          (setf (strata-job-made job) 0)
          (should (= 0 (look)))         ; too little
          (strata-commit-test--change root)
          (should (= 0 (look)))         ; this version was looked at
          (setf (strata-job-version job) "2")
          (should (= 1 (look)))
          (should (= 1 (look)))
          (should (with-current-buffer (car told) (derived-mode-p 'strata-commit-mode)))
          (should (equal "first" (strata-commit--line root "log" "-1" "--format=%s"))))))))

(provide 'strata-commit-test)
;;; strata-commit-test.el ends here
