;;; strata-test.el --- Tests for strata -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-store)
(require 'strata-record)
(require 'strata-check)
(require 'strata-turn)

(defmacro strata-test--recording (&rest body)
  "Run BODY while recording into a directory of its own, bound to `dir'."
  (declare (indent 0) (debug t))
  `(let* ((dir (file-name-as-directory (make-temp-file "strata" t)))
          (work (file-name-as-directory (make-temp-file "strata-work" t)))
          (strata-directory dir) (strata-record-errors nil)
          (create-lockfiles nil) (make-backup-files nil) (auto-save-default nil)
          (this-command 'strata-test))
     (ignore work)
     (unwind-protect
         (progn (strata-record-mode 1) ,@body)
       (strata-record-mode -1)
       (dolist (buffer (buffer-list))
         (when (string-prefix-p work (or (buffer-file-name buffer) ""))
           (with-current-buffer buffer (set-buffer-modified-p nil))
           (kill-buffer buffer)))
       (delete-directory dir t)
       (delete-directory work t))))

(defun strata-test--check (type)
  "Play back the store TYPE of the recording."
  (let ((store (strata-store-open type)))
    (unwind-protect (strata-check-store store)
      (when (eq type 'sqlite) (sqlite-close (strata-store-handle store))))))

(defun strata-test--right ()
  "End the recording; both stores have to give every saved text back."
  (strata-record-mode -1)
  (should-not strata-record-errors)
  (let ((checks (mapcar #'strata-test--check '(sqlite files))))
    (dolist (check checks)
      (dolist (key '(:bad :misfit :holes :broken :errors))
        (should (equal (list key 0) (list key (plist-get check key)))))
      (should (> (plist-get check :marks) 0)))
    (should (= (plist-get (car checks) :steps) (plist-get (cadr checks) :steps)))
    (car checks)))

(defun strata-test--steps ()
  "The steps recorded so far, in order, without the numbers."
  (dolist (store strata--open) (strata-store-flush store t))
  (let* ((all (strata-store-load (car strata--open))) list)
    (maphash (lambda (_ steps) (setq list (append list (append steps nil)))) (plist-get all :steps))
    (mapcar (lambda (step)
              (list (plist-get step :kind)
                    (plist-get (gethash (plist-get step :who) (plist-get all :who)) :author)
                    (plist-get step :pos) (plist-get step :del) (plist-get step :ins)))
            list)))

(ert-deftest strata/record-simple ()
  "An edit, a change without hooks and a save, as they are written down."
  (strata-test--recording
    (let ((file (expand-file-name "a.txt" work)))
      (write-region "one\ntwo\n" nil file nil 'silent)
      (with-current-buffer (find-file-noselect file)
        (goto-char 5) (insert "x")
        (let ((inhibit-modification-hooks t)) (insert "yz"))
        (let ((strata-author-functions (list (lambda () '(:author agent :id "a:1")))))
          (delete-region 1 5))
        (save-buffer))
      (should (equal (strata-test--steps)
                     '((base disk 1 nil nil) (edit user 5 "" "x") (gap unknown 6 "" "yz")
                       (edit agent 1 "one\n" "") (mark user nil nil nil))))
      (should (= 1 (alist-get 'mark (plist-get (strata-test--right) :kinds)))))))

(defun strata-test-program (text)
  "Insert TEXT as a program does by itself."
  (insert text))

(ert-deftest strata/record-programs ()
  "A program's change is its own, a timer's unknown, a command's the user's."
  (strata-test--recording
    (with-current-buffer (find-file-noselect (expand-file-name "a.txt" work))
      (let ((strata-program-authors '(("\\`strata-test-program" :author agent :name "p")))
            (this-command nil) (buffer (current-buffer)))
        (run-at-time 0 nil (lambda () (with-current-buffer buffer (strata-test-program "a"))))
        (while (= (buffer-size) 0) (sleep-for 0.01))
        (run-at-time 0 nil (lambda () (with-current-buffer buffer (insert "b"))))
        (while (= (buffer-size) 1) (sleep-for 0.01))
        ;; The user gives the command: it is theirs, whatever it calls.
        (call-interactively (lambda () (interactive) (strata-test-program "c")))))
    (should (equal '((agent "a") (unknown "b") (user "c"))
                   (cl-loop for (kind who _ _ ins) in (strata-test--steps)
                            when (eq kind 'edit) collect (list who ins))))))

(ert-deftest strata/record-visit-alone ()
  "A file only looked at, and a buffer a program fills, leave nothing."
  (strata-test--recording
    (let ((file (expand-file-name "a.txt" work)))
      (write-region "one\ntwo\n" nil file nil 'silent)
      (with-current-buffer (find-file-noselect file)
        (revert-buffer t t))
      (let ((this-command nil))
        (with-current-buffer (get-buffer-create "strata-test-output")
          (insert "text") (kill-buffer)))
      (should-not (strata-test--steps)))))

(ert-deftest strata/record-git ()
  "What git wrote is git's, with the command and the commit; other files aren't."
  (skip-unless (executable-find "git"))
  (strata-test--recording
    (let ((file (expand-file-name "a.txt" work)) (default-directory work)
          (process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null" "GIT_AUTHOR_NAME=A" "GIT_AUTHOR_EMAIL=a@example.org"
                                         "GIT_COMMITTER_NAME=A" "GIT_COMMITTER_EMAIL=a@example.org")
                                       process-environment)))
      (cl-flet ((git (&rest args) (should (eq 0 (apply #'call-process "git" nil nil nil args))))
                (names () (dolist (store strata--open) (strata-store-flush store t))
                  (cl-loop for who being the hash-values of (strata-store-who (strata--store))
                           when (eq 'disk (plist-get who :author)) collect (cons (plist-get who :name) (and (plist-get who :commit) t)))))
        (write-region "one\n" nil file nil 'silent)
        (git "init" "-q") (git "add" "a.txt") (git "commit" "-qm" "one") (git "branch" "old")
        (write-region "one\ntwo\n" nil file nil 'silent)
        (git "commit" "-qam" "two")
        (with-current-buffer (find-file-noselect file)
          (goto-char (point-max)) (insert "x") (save-buffer)
          ;; Written by another program, a commit being the last git did.
          (write-region "one\ntwo\n" nil file nil 'silent)
          (revert-buffer t t)
          (should (equal '((nil)) (seq-uniq (names))))
          (git "checkout" "-q" "old")
          (revert-buffer t t)
          (should (equal "one\n" (buffer-string)))
          (should (member '("git checkout" . t) (names))))))))

(ert-deftest strata/record-secrets ()
  "Files that hold secrets, and buffers that are no documents, are left out."
  (strata-test--recording
    (dolist (name '(".env" ".env.local" ".authinfo" "x.gpg" "id_ed25519" "a.key"))
      (let ((file (expand-file-name name work)))
        (should (string-match-p strata-exclude-files file))))
    (dolist (name '("environment.el" "keys.org" "secretsharing.txt" "monkey.org"))
      (should-not (string-match-p strata-exclude-files (expand-file-name name work))))
    (with-current-buffer (find-file-noselect (expand-file-name ".env" work))
      (insert "A=1"))
    (with-temp-buffer (insert "x"))
    (should-not (strata-test--steps))))

(ert-deftest strata/record-reopened ()
  "A file opened again goes on; one put back goes back; one changed begins anew."
  (strata-test--recording
    (let ((file (expand-file-name "a.txt" work)))
      (cl-flet ((edit (text) (with-current-buffer (find-file-noselect file)
                               (goto-char (point-max)) (insert text) (save-buffer) (kill-buffer)))
                (put (text) (write-region text nil file nil 'silent)))
        (put "one\n")
        (edit "two\n") (edit "three\n")
        (put "one\ntwo\n") (edit "four\n")
        (put "else\n") (edit "five\n")
        ;; Never saved: the file has an earlier text, the record keeps this one.
        (with-current-buffer (find-file-noselect file)
          (insert "lost?") (set-buffer-modified-p nil) (kill-buffer))
        (edit "six\n"))
      (let ((kinds (plist-get (strata-test--right) :kinds)))
        (should (= 2 (alist-get 'base kinds)))
        (should (= 2 (alist-get 'goto kinds)))))))

(ert-deftest strata/record-odd-text ()
  "Characters no other program knows, bytes, and what a printer would break."
  (strata-test--recording
    (let ((file (expand-file-name "a.bin" work)) (coding-system-for-write 'utf-8-emacs-unix))
      (with-current-buffer (find-file-noselect file)
        (insert "nul \0 tab\t \r cr \e esc \\n \"q\" ?\n")
        (insert (string #x3fff80 #x3fffff #x110001 #x1f600 #x2028 #x85) "\n;;#(\n")
        (insert (propertize "bold" 'face 'bold))
        (goto-char 1) (delete-char 9)
        (save-buffer))
      (with-current-buffer (find-file-literally (expand-file-name "b.bin" work))
        (insert "\300\200\377 bytes") (save-buffer)
        (goto-char 2) (insert "\201") (save-buffer))
      (strata-test--right))))

(ert-deftest strata/record-full-disk ()
  "What can't be written is said once, kept, and written in order later."
  (strata-test--recording
    (let* ((file (expand-file-name "a.txt" work)) (said 0)
           (strata-store-error-function (lambda (&rest _) (cl-incf said)))
           (write (symbol-function 'strata-store--write)))
      (with-current-buffer (find-file-noselect file)
        (insert "before\n") (save-buffer)
        (cl-letf (((symbol-function 'strata-store--write)
                   (lambda (&rest _) (signal 'file-error '("No space left on device")))))
          (dotimes (i 20)
            (insert (format "line %d\n" i))
            (dolist (store strata--open) (setf (strata-store-retry store) 0.0)))
          (save-buffer))
        (should (equal (symbol-function 'strata-store--write) write))
        (should (= said (length strata--open)))
        (insert "after\n") (save-buffer))
      (strata-test--right))))

(ert-deftest strata/record-tidied ()
  "The database's log is moved by another process while steps are written."
  (strata-test--recording
    (let* ((strata-store-log-size 0) (store (car strata--open)) (said 0)
           (strata-store-error-function (lambda (&rest _) (cl-incf said)))
           (began (float-time)))
      (with-current-buffer (find-file-noselect (expand-file-name "a.txt" work))
        (insert "x")
        (let ((before (float-time)))
          (strata-store-tidy store)
          (should (< (- (float-time) before) 0.1)))
        (while (and (process-live-p (strata-store-tidying store))
                    (< (- (float-time) began) 20))
          (insert "line\n") (accept-process-output nil 0.001))
        (insert "end\n") (save-buffer))
      (should (= 0 (process-exit-status (strata-store-tidying store))))
      ;; Locked for longer than usual, that is not told either.
      (cl-letf (((symbol-function 'process-live-p) #'always)
                ((symbol-function 'strata-store--write) (lambda (&rest _) (error "Locked"))))
        (strata-store-put store '(stat 1 nil)) (strata-store-flush store t))
      (should (= 0 said))
      (should (strata-store-flush store t))
      (strata-test--right))))

(ert-deftest strata/record-error-harmless ()
  "An error in the recorder neither stops the edit nor removes the hooks."
  (strata-test--recording
    (with-current-buffer (find-file-noselect (expand-file-name "a.txt" work))
      (insert "one\n")
      (cl-letf (((symbol-function 'strata--author) (lambda () (error "Broken"))))
        (insert "two\n") (delete-char -1))
      (should (equal (buffer-string) "one\ntwo"))
      (should (= 2 (length strata-record-errors)))
      (should (memq #'strata--after (default-value 'after-change-functions)))
      (setq strata-record-errors nil)
      (plist-put strata--stat :errors 0)
      (insert "!") (save-buffer))
    (strata-test--right)))

(ert-deftest strata/record-hooks-dropped ()
  "Emacs empties the lists when one function fails; the recorder comes back."
  (dolist (how (list (lambda (&rest _) (error "Broken"))
                     (lambda (&rest _) (signal 'quit nil))
                     (lambda (&rest _) (throw 'strata-test 1))))
    (dolist (variable '(before-change-functions after-change-functions))
      (dolist (own '(nil t))
        (strata-test--recording
          (let* ((file (expand-file-name "a.txt" work)) (other (lambda (&rest _))) told
                 (strata-hooks-dropped nil) (last-command 'strata-test)
                 (strata-hooks-dropped-functions
                  (list (lambda (&rest args) (push args told)))))
            (write-region "one\n" nil file nil 'silent)
            (unwind-protect
                (with-current-buffer (find-file-noselect file)
                  (add-hook variable other nil own)
                  (insert "a")
                  (save-buffer)
                  (add-hook variable how nil own)
                  (catch 'strata-test (condition-case nil (insert "b") ((error quit) nil)))
                  (should-not (if own (symbol-value variable) (default-value variable)))
                  ;; Everybody's before the next first change, a buffer's own
                  ;; after the command.
                  (if own (run-hooks 'post-command-hook)
                    (set-buffer-modified-p nil))
                  (insert "c")
                  (should (memq (alist-get variable strata--hooks) (default-value variable)))
                  (should (equal (list variable (and own (current-buffer))) (seq-take (car told) 2)))
                  (should (memq other (nth 2 (car told))))
                  (should (= 1 (length told)))
                  (save-buffer)
                  ;; A function told before a change also prevents it.
                  (should (seq-some (lambda (step) (pcase step (`(edit user ,_ "" "c") t)))
                                    (strata-test--steps))))
              (remove-hook variable other)
              (remove-hook variable how))
            (strata-test--right)))))))

(ert-deftest strata/record-hooks-bound-on-purpose ()
  "A list bound to nil for a while is left alone."
  (strata-test--recording
    (let ((file (expand-file-name "a.txt" work)) (strata-hooks-dropped nil))
      (write-region "one\n" nil file nil 'silent)
      (with-current-buffer (find-file-noselect file)
        (insert "0")
        (let ((before-change-functions nil) (after-change-functions nil))
          (insert "a")
          (should-not before-change-functions)
          (should-not after-change-functions))
        (insert "b")
        (save-buffer))
      (should-not strata-hooks-dropped)
      (should (member '(gap unknown 2 "" "a") (strata-test--steps)))
      (strata-test--right))))

(ert-deftest strata/record-keeps-state ()
  "Point, match data, the mark's state and undo are as without recording."
  (strata-test--recording
    (with-current-buffer (get-buffer-create "strata-test-state")
      (buffer-enable-undo)
      (insert "abc abc") (string-match "b" "abc")
      (let ((data (match-data)) (deactivate-mark 'mine))
        (goto-char 3) (insert "x")
        (should (equal data (match-data)))
        (should (= (point) 4)))
      (undo-boundary) (let ((last-command nil)) (undo))
      (kill-buffer))
    (should (equal '(base edit edit undo undo close)
                   (mapcar #'car (strata-test--steps))))))

(ert-deftest strata/an-edit-costs-what-strata-took ()
  "What others do between the two hooks is not counted as the edit's cost."
  (strata-test--recording
    (with-current-buffer (get-buffer-create "strata-test-cost")
      (insert "abc")
      (setq strata--stat nil)
      (fillarray strata--times 0)
      ;; Another package's function on the hook, after strata's and slow.
      (add-hook 'before-change-functions (lambda (&rest _) (sleep-for 0.12)) 90 t)
      (insert "d")
      (should (= 1 (cl-reduce #'+ strata--times)))
      (should (< (plist-get strata--stat :spent) 0.05))
      (should (< (plist-get strata--stat :worst) 0.05))
      (set-buffer-modified-p nil)
      (kill-buffer))))

(defun strata-test--word ()
  "A few random characters."
  (let ((chars "abcAB \n\n\tüß€漢😀\\\"()*;"))
    (apply #'string (cl-loop repeat (random 12) collect (aref chars (random (length chars)))))))

(defun strata-test--edit ()
  "Change the current buffer in one of the ways Emacs has."
  (let* ((a (+ (point-min) (random (1+ (- (point-max) (point-min))))))
         (b (min (point-max) (+ a (random 40)))))
    (pcase (random 19)
      ((or 0 1 2 3) (goto-char a) (insert (strata-test--word)))
      ((or 4 5) (delete-region a b))
      (6 (upcase-region a b))
      (7 (subst-char-in-region a b ?a ?b))
      (8 (goto-char (point-min))
         (while (re-search-forward "a+\\|ü" nil t) (replace-match (strata-test--word) t t)))
      (9 (sort-lines nil (point-min) (point-max)))
      (10 (when (< (+ a 1) (- b 3)) (transpose-regions a (+ a 1) (- b 2) b)))
      (11 (let ((inhibit-modification-hooks t)) (goto-char a) (insert (strata-test--word))))
      (12 (undo-boundary) (let ((last-command nil)) (ignore-errors (undo))))
      (13 (combine-change-calls a b (goto-char a) (insert "x") (insert "y")))
      (14 (fill-region a b))
      (15 (put-text-property a b 'face 'bold))
      (16 (replace-region-contents a b (lambda () (strata-test--word))))
      (17 (save-restriction (narrow-to-region a b) (goto-char a) (insert "N")
                            (erase-buffer) (insert (strata-test--word))))
      (18 (let ((other (make-indirect-buffer (current-buffer) "strata-test-indirect")))
            (with-current-buffer other (goto-char a) (insert "I"))
            (kill-buffer other))))))

(ert-deftest strata/record-anything ()
  "Random edits of every sort: every saved text comes back, byte for byte."
  (dotimes (round 12)
    (strata-test--recording
      (random (format "strata %d" round))
      (let ((file (expand-file-name "a.txt" work)) (coding-system-for-write 'utf-8-unix)
            (inhibit-message t))
        (dotimes (_ 160)
          (with-current-buffer (find-file-noselect file t)
            (buffer-enable-undo)
            (strata-test--edit)
            (pcase (random 24)
              ((or 0 1 2) (save-buffer))
              (3 (save-buffer) (kill-buffer))
              (4 (when (file-exists-p file) (revert-buffer t t)))
              (5 (save-buffer)
                 (write-region (strata-test--word) nil file t 'silent)
                 (set-file-times file (time-add nil (random 1000)))
                 (revert-buffer t t))
              (6 (set-buffer-modified-p nil) (kill-buffer)))))
        (with-current-buffer (find-file-noselect file t) (save-buffer)))
      (let ((check (strata-test--right)))
        (ert-info ((format "round %d" round))
          (should (= 0 (plist-get check :wrong))))))))

(ert-deftest strata/record-killed ()
  "A killed Emacs loses nothing that was typed before."
  (let* ((dir (file-name-as-directory (make-temp-file "strata" t)))
         (file (expand-file-name "a.txt" dir)))
    (unwind-protect
        (progn
          (write-region "start\n" nil file nil 'silent)
          (call-process
           (expand-file-name invocation-name invocation-directory) nil nil nil
           "-Q" "--batch" "-L" (file-name-directory (locate-library "strata-record"))
           "-l" "strata-record" "--eval"
           (format "%S" `(let ((strata-directory ,dir) (create-lockfiles nil))
                           (strata-record-mode 1)
                           (find-file ,file) (goto-char (point-max))
                           (dotimes (i 300) (insert (format "line %d\n" i)))
                           (signal-process (emacs-pid) 'SIGKILL)
                           (sleep-for 5))))
          (let ((strata-directory dir))
            (dolist (type '(sqlite files))
              (let ((check (strata-test--check type)))
                (should (equal (list type 300)
                               (list type (alist-get 'edit (plist-get check :kinds)))))
                (should (= 0 (plist-get check :misfit)))
                (should (= 0 (plist-get check :broken)))))))
      (delete-directory dir t))))

(ert-deftest strata/record-one-emacs ()
  "A second Emacs doesn't record in the same directory; a dead one is no bar."
  (strata-test--recording
    (let ((script `(progn (setq strata-directory ,dir)
                          (condition-case nil (strata-record-mode 1)
                            (user-error (kill-emacs 7))))))
      (cl-flet ((other () (call-process
                           (expand-file-name invocation-name invocation-directory) nil nil nil
                           "-Q" "--batch" "-L" (file-name-directory (locate-library "strata-record"))
                           "-l" "strata-record" "--eval" (format "%S" script))))
        (should (= 7 (other)))
        (strata-record-mode -1)
        (write-region "(1 . \"0\")" nil (expand-file-name "owner" dir) nil 'silent)
        (should (= 0 (other)))
        (strata-record-mode 1)
        (should strata-record-mode)))))

(ert-deftest strata/record-private ()
  "The record is its owner's only."
  (strata-test--recording
    (with-current-buffer (find-file-noselect (expand-file-name "a.txt" work))
      (insert "x") (save-buffer))
    (dolist (file (directory-files-recursively dir "" t))
      (should (= 0 (logand #o077 (file-modes file)))))))

(ert-deftest strata/a-file-no-buffer-visits-is-kept ()
  "A file a program writes is entered whole and had back when it is gone."
  (strata-test--recording
    (let ((file (expand-file-name "course.org" work))
          (other (expand-file-name "sub/else.org" work)))
      (make-directory (file-name-directory other) t)
      (with-temp-file file (insert "* One\nthe first text\n"))
      (with-temp-file other (insert "elsewhere\n"))
      (should (strata-record-file file '(:author user)))
      (should-not (find-buffer-visiting file))
      ;; The same text again adds no text; another one does.
      (should (strata-record-file file '(:author user)))
      (should (= 1 (length (strata-file-texts file))))
      (with-temp-file file (insert "* One\nthe second text, with ü\n"))
      (should (strata-record-file file '(:author agent :name "horizon")))
      (should (strata-record-file other))
      (delete-file file)
      (let ((texts (strata-file-texts file)))
        (should (= 2 (length texts)))
        (should (equal "* One\nthe second text, with ü\n" (strata-file-text (cdr (car texts)))))
        (should (equal "* One\nthe first text\n" (strata-file-text (cdr (cadr texts))))))
      ;; Only what lies right in the directory, also what is gone.
      (should (equal (list file) (strata-files-under work)))
      (should-not (strata-record-file file))
      (should-not strata-record-errors)
      ;; Both stores play it back.
      (strata-record-mode -1)
      (dolist (check (mapcar #'strata-test--check '(sqlite files)))
        (dolist (key '(:bad :misfit :holes :broken :errors))
          (should (equal (list key 0) (list key (plist-get check key)))))))))

(provide 'strata-test)
;;; strata-test.el ends here
