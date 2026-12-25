;;; strata-forget-test.el --- Tests for removing a text everywhere -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-backend-test
         (expand-file-name "strata-backend-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-forget)
(require 'strata-commit)

(defconst strata-forget-test--word "Zebra-Quux7" "What is removed here.")

(defun strata-forget-test--type (text)
  "Insert TEXT letter by letter."
  (mapc (lambda (char) (insert char)) text))

(defun strata-forget-test--where (directory text)
  "The files below DIRECTORY that have TEXT, as bytes."
  (cl-loop for file in (directory-files-recursively directory "")
           when (with-temp-buffer
                  (set-buffer-multibyte nil)
                  (insert-file-contents-literally file)
                  (let ((case-fold-search nil)) (search-forward (encode-coding-string text 'utf-8) nil t)))
           collect file))

(defun strata-forget-test--states (type)
  "Every text of the record TYPE after every step: a list of (DOC SEQ TEXT)."
  (let ((store (strata-store-open type)) states)
    (unwind-protect
        (maphash (lambda (doc steps)
                   (with-temp-buffer
                     (should (strata-forget--play steps (lambda (hash) (strata-store-body store hash))
                                                  (lambda (i) (push (list doc (plist-get (aref steps i) :seq) (buffer-string))
                                                                    states))))))
                 (plist-get (strata-store-load store) :steps))
      (when (eq type 'sqlite) (sqlite-close (strata-store-handle store))))
    (sort states (lambda (a b) (or (< (car a) (car b)) (and (= (car a) (car b)) (< (cadr a) (cadr b))))))))

(defun strata-forget-test--right (word dir)
  "Remove WORD from the record in DIR; all else has to be as before."
  (strata-record-mode -1)
  (should-not strata-record-errors)
  (dolist (type '(sqlite files))
    (let ((before (strata-forget-test--states type)))
      (when (eq type 'files) (should-not (plist-get (strata-forget-everywhere word) :problems)))
      (when (eq type 'sqlite)
        (let ((store (strata-store-open 'sqlite)))
          (strata-forget--sqlite store word) (sqlite-close (strata-store-handle store))))
      (let ((after (strata-forget-test--states type)))
        (should (= (length before) (length after)))
        (cl-loop for (_ _ old) in before for (_ _ new) in after do
                 (should-not (string-search word new))
                 (should (= (length old) (length new)))
                 ;; Letters are as they were, or an x; and where the word
                 ;; stood nothing else is touched but its own parts.
                 (cl-loop for a across old for b across new do (should (or (eq a b) (eq b ?x))))))))
  (should-not (strata-forget-test--where dir word))
  (strata-test--right))

(ert-deftest strata/forget-record ()
  "A word typed, corrected, pasted, undone or there from the beginning is gone."
  (let ((word strata-forget-test--word))
    (strata-test--recording
      (let ((file (concat work "a.org")))
        (write-region (concat "* Head\nüber " word " done\nZebra stays\n") nil file nil 'silent)
        (with-current-buffer (find-file-noselect file)
          (buffer-enable-undo)
          (goto-char (point-max))
          ;; Typed with a slip, in two halves, the first one last.
          (strata-forget-test--type "-Quux8") (delete-char -1) (insert "7") (save-buffer)
          (goto-char (- (point) 7)) (undo-boundary)
          (strata-forget-test--type "Zebra") (save-buffer)
          (undo-boundary) (delete-region (- (point) 3) (+ (point) 2))
          (undo-boundary) (let ((last-command nil)) (undo)) (save-buffer)
          (goto-char (point-max)) (insert "\n" word "\n")
          (goto-char (point-min))
          (while (search-forward word nil t) (replace-match "none"))
          (insert " after") (save-buffer)
          (kill-buffer))
        ;; Goes on from an earlier state.
        (with-current-buffer (find-file-noselect file) (insert "again") (save-buffer) (kill-buffer)))
      (strata-forget-test--right word dir))))

(ert-deftest strata/forget-random ()
  "Whatever was done to a text, the word is gone and the record is whole."
  (dotimes (round 12)
    (random (format "strata %d" round))
    (strata-test--recording
      (let ((file (concat work "r.txt")) (word "ababa-ü"))
        (write-region "abab\nü-aba\n" nil file nil 'silent)
        (with-current-buffer (find-file-noselect file)
          (buffer-enable-undo)
          (dotimes (_ 120)
            (undo-boundary)
            (goto-char (1+ (random (point-max))))
            (pcase (random 9)
              ((or 0 1) (insert word))
              (2 (insert (seq-random-elt '("a" "ba" "-ü" "ab\n" "aba" "z"))))
              ((or 3 4) (delete-region (point) (min (point-max) (+ (point) (random 9)))))
              (5 (let ((last-command nil)) (ignore-errors (undo (1+ (random 3))))))
              (6 (let ((text (delete-and-extract-region 1 (/ (point-max) 2)))) (goto-char (point-max)) (insert text)))
              (7 (save-buffer))
              (8 (upcase-region (point) (min (point-max) (+ 3 (point)))))))
          (save-buffer) (kill-buffer)))
      (strata-forget-test--right "ababa-ü" dir))))

(ert-deftest strata/forget-nothing ()
  "A word that is nowhere changes nothing."
  (strata-test--recording
    (with-current-buffer (find-file-noselect (concat work "b.txt"))
      (insert "Zebra and Quux7") (save-buffer) (kill-buffer))
    (strata-record-mode -1)
    (let ((before (strata-forget-test--states 'sqlite)))
      (should (equal '(0 0) (let ((result (strata-forget-everywhere strata-forget-test--word)))
                              (list (plist-get result :steps) (plist-get result :versions)))))
      (should (equal before (strata-forget-test--states 'sqlite))))))

(ert-deftest strata/forget-versions ()
  "Strata's repository is written anew: the same versions without the word."
  (let ((word strata-forget-test--word) (strata-backends '(git)))
    (strata-backend-test--in
      (let (states (note (format "data 5\nM 100644 %s" word)))
        (strata-backend-test--write root "b.bin" "\0\1 no word\n")
        (dolist (text (list "one\n" (concat "two " word "\n") (concat "three " word word "\n") "four\n"))
          (strata-backend-test--write root "a ü.txt" text)
          (cl-letf (((symbol-function 'strata-backend--note) (lambda (_) (if (equal text "one\n") "data 5\nM 100644" "x"))))
            (strata-backend-save root))
          (strata-backend-test--wait)
          (push (strata-backend-test--files root) states))
        (ignore note)
        (strata-backend-test--write root ".gitignore" "")
        (let ((before (strata-backend-versions 'git root)))
          (should (= 4 (length before)))
          (should-not (plist-get (strata-forget-everywhere word) :projects))
          (let ((after (strata-backend-versions 'git root)))
            (should (equal (mapcar #'cdr before) (mapcar #'cdr after)))
            (cl-loop for (version) in after for state in states do
                     (should (equal (mapcar (lambda (file) (list (nth 0 file) (nth 1 file)
                                                                 (string-replace word "xxxxx-xxxxx" (nth 2 file))))
                                            state)
                                    (mapcar (lambda (file) (list (nth 0 file) (nth 1 file)
                                                                 (string-replace "xxxxxxxxxxx" "xxxxx-xxxxx" (nth 2 file))))
                                            (strata-backend-test--back 'git root version)))))
            ;; And it goes on from there.
            (strata-backend-save root) (strata-backend-test--wait)
            (should (= 5 (length (strata-backend-versions 'git root))))))
        (should-not (strata-forget--blobs (strata-backend--directory 'git root) word))
        ;; The project's own is told of, not changed.
        (strata-backend-test--write root "own.txt" word)
        (strata-backend-test--git root "add" "own.txt") (strata-backend-test--git root "commit" "-qm" "x")
        (should (equal (list root) (plist-get (strata-forget-everywhere word) :projects)))
        (should (strata-forget--blobs (expand-file-name ".git" root) word))))))

(ert-deftest strata/forget-restic ()
  "Snapshots since the word first showed up are removed, older ones stay."
  (skip-unless (executable-find "restic"))
  (let ((word strata-forget-test--word) (strata-backends '(git restic)))
    (strata-backend-test--in
      (let ((strata-restic-repository (concat dir "restic")) (strata-restic-password-command "echo x"))
        (dolist (text (list "one" word "three"))
          (strata-backend-test--write root "a.txt" text)
          (strata-backend-save root) (strata-backend-test--wait) (sleep-for 1.1))
        (should (= 3 (length (strata-backend-versions 'restic root))))
        (should (= 2 (plist-get (strata-forget-everywhere word) :snapshots)))
        (should (= 1 (length (strata-backend-versions 'restic root))))))))

(ert-deftest strata/forget-while-recording ()
  "The command: buffers and files too, and the recording goes on meanwhile."
  (let ((word strata-forget-test--word) (strata-backends '(git)) (strata-forget--seen '(("x" . "y"))))
    (strata-backend-test--in
      (strata-backend-test--write root "closed.txt" (concat "a " word))
      (let ((buffer (find-file-noselect (expand-file-name "open.txt" root))))
        (with-current-buffer buffer (strata-forget-test--type (concat "b " word)) (save-buffer))
        (strata-backend-save root) (strata-backend-test--wait)
        (should-error (strata-forget "abc") :type 'user-error)
        (cl-letf (((symbol-function 'yes-or-no-p)
                   (lambda (question) (should-not (string-search word question))
                     (should (string-search "open.txt" question)) (should (string-search "closed.txt" question)) t)))
          (strata-forget word))
        (with-current-buffer buffer (goto-char (point-max)) (insert " meanwhile") (save-buffer) (insert "!"))
        (strata-backend-save root)
        (let ((end (+ 30 (float-time))))
          (while (and (or (null strata-forget--process) (process-live-p strata-forget--process)
                          (get-buffer " *strata forget*"))
                      (< (float-time) end))
            (accept-process-output nil 0.05)))
        (strata-backend-test--wait)
        (should-not strata-forget--seen)
        (with-current-buffer buffer
          (should (string-prefix-p "b xxxxxxxxxxx" (buffer-string))) (should (string-search "meanwhile" (buffer-string))) (set-buffer-modified-p nil)))
      (should-not (strata-forget-test--where work word))
      (should-not (strata-forget-test--where dir word))
      (should-not (strata-forget--blobs (strata-backend--directory 'git root) word))
      (strata-test--right))))

(ert-deftest strata/forget-watch ()
  "A key in a new version is told, once, with its file and without itself."
  (skip-unless (executable-find "gitleaks"))
  (let* ((strata-backends '(git)) strata-forget--seen told
         ;; Made up, and in pieces: this file is looked through as well.
         (key (concat "gh" "p_" "Zk3mQ9vT1xB7cN5sD8fG2hJ4lP6rW0yA1eUu"))
         (strata-forget-announce-function (lambda (where) (push where told))))
    (strata-backend-test--in
      (unwind-protect
          (progn
            (strata-watch-mode 1)
            (dolist (text (list "one\n" (concat "one\ntoken = " key "\n") (concat "one\n\ntoken: " key "\n")))
              (strata-backend-test--write root "n.org" text)
              (strata-backend-save root) (strata-backend-test--wait)
              (let ((end (+ 10 (float-time))))
                (while (and (get-buffer " *strata ask*") (< (float-time) end)) (accept-process-output nil 0.05))))
            (should (= 1 (length told)))
            (should (string-search "n.org" (car told))) (should-not (string-search key (car told)))
            (should (equal key (cdar strata-forget--seen))))
        (strata-watch-mode -1)))))

(provide 'strata-forget-test)
;;; strata-forget-test.el ends here
