;;; strata-line-test.el --- Tests for the story of a line -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'strata-test (expand-file-name "strata-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-line)

(defmacro strata-line-test--as (who &rest body)
  "Run BODY as the agent WHO, nil for the user."
  (declare (indent 1) (debug t))
  `(let ((strata-author-functions
          (let ((who ,who)) (and who (list (lambda () (list :author 'agent :name who :id who)))))))
     ,@body))

(defmacro strata-line-test--in (name text &rest body)
  "Run BODY in a recorded buffer for the file NAME with TEXT."
  (declare (indent 2) (debug t))
  `(strata-test--recording
     (clrhash strata-line--known)
     (let ((file (expand-file-name ,name work)))
       (write-region ,text nil file nil 'silent)
       (with-current-buffer (find-file-noselect file)
         (goto-char (point-min))
         ,@body))))

(defun strata-line-test--turns ()
  "The turns of the line at point as (WHO BEFORE AFTER), and how it ends."
  (let* ((story (strata-line-at)) (turns (strata-line-turns (strata--store) story)))
    (cons (car story)
          (mapcar (lambda (turn)
                    (let ((who (plist-get turn :who)))
                      (append (list (if (eq 'agent (plist-get who :author)) (plist-get who :name) (plist-get who :author))
                                    (plist-get turn :before) (plist-get turn :after))
                              (and (plist-get turn :moved) '(moved)))))
                  turns))))

(ert-deftest strata-line/parts ()
  "Who changed a part of a line, and what it was; the lines beside are not meant."
  (strata-line-test--in "a.txt" "one\ntwo three\nfour\n"
    (strata-line-test--as "A" (goto-char 5) (delete-region 5 8) (insert "2"))
    (strata-line-test--as nil (goto-char (pos-eol)) (insert "!"))
    (should (equal '(base (user "2 three" "2 three!") ("A" "two three" "2 three")) (strata-line-test--turns)))
    ;; A line put in above and one taken out below are not this line's.
    (strata-line-test--as "B" (goto-char 1) (insert "new\n") (goto-char (point-max)) (delete-region (- (point) 5) (point)))
    (goto-char 9)
    (should (equal '(user "A") (mapcar #'car (cdr (strata-line-test--turns)))))
    (goto-char 1)
    (should (equal '(born ("B" nil "new")) (strata-line-test--turns)))
    (forward-line 1)
    (should (equal '(base) (strata-line-test--turns)))))

(ert-deftest strata-line/ends ()
  "What is taken away at the ends of a line counts, a whole line beside it doesn't."
  (strata-line-test--in "a.txt" "zero\nabc def ghi\nlast\n"
    (goto-char 6)
    (strata-line-test--as "A" (delete-region 6 10))
    (should (equal '(base ("A" "abc def ghi" "def ghi")) (strata-line-test--turns)))
    (strata-line-test--as "B" (delete-region 9 13))
    (should (equal '(base ("B" "def ghi" "def") ("A" "abc def ghi" "def ghi")) (strata-line-test--turns)))
    (strata-line-test--as "C" (delete-region 1 6) (delete-region 4 9))
    (goto-char 1)
    (should (equal '("B" "A") (mapcar #'car (cdr (strata-line-test--turns)))))))

(ert-deftest strata-line/rewritten ()
  "Several lines written anew at once: each goes on with the one it was."
  (strata-line-test--in "a.txt" "head\nalpha one\nbeta two\ngamma three\ntail\n"
    (strata-line-test--as "A"
      (goto-char 6)
      (let ((inhibit-modification-hooks nil))
        (replace-region-contents 6 36 (lambda () "alpha 1\nquite another thing\nbeta 2\ngamma 3"))))
    (goto-char (point-min)) (search-forward "gamma")
    (let ((turns (strata-line-test--turns)))
      (should (eq 'base (car turns)))
      (should (string-prefix-p "gamma" (nth 1 (car (last turns))))))
    (goto-char (point-min)) (search-forward "another")
    (should (equal "A" (caadr (strata-line-test--turns))))))

(ert-deftest strata-line/moved ()
  "A line that was moved, also into another document, keeps who wrote it."
  (strata-line-test--in "a.txt" "one\n"
    (goto-char (point-max))
    (strata-line-test--as "A" (insert "written by A here\n"))
    (let (text)
      (strata-line-test--as nil (setq text (delete-and-extract-region 5 23)) (goto-char 1) (insert text))
      (goto-char 1)
      (should (equal '(born (user "written by A here" "written by A here" moved) ("A" nil "written by A here"))
                     (strata-line-test--turns)))
      (strata-line-test--as nil (delete-region 1 19)))
    (with-current-buffer (find-file-noselect (expand-file-name "b.txt" work))
      (strata-line-test--as nil (insert "x\nwritten by A here\n"))
      (goto-char 5)
      (let ((turns (strata-line-test--turns)))
        (should (eq 'born (car turns)))
        (should (equal "A" (caar (last turns)))))
      (goto-char 1)
      (should (equal '(born (user nil "x")) (strata-line-test--turns))))))

(ert-deftest strata-line/undone ()
  "What an undo brings back is still whose it was."
  (strata-line-test--in "a.txt" "one\n"
    (buffer-enable-undo)
    (goto-char (point-max))
    (strata-line-test--as "A" (insert "a line of the agent\n"))
    (undo-boundary)
    (strata-line-test--as nil (delete-region 5 25))
    (undo-boundary)
    (strata-line-test--as nil (let ((last-command nil)) (undo)))
    (goto-char 5)
    (should (equal "a line of the agent" (buffer-substring (pos-bol) (pos-eol))))
    (should (equal '(born ("A" nil "a line of the agent")) (strata-line-test--turns)))))

(ert-deftest strata-line/changed-and-undone ()
  "An edit undone, also several at once, is no part of the story."
  (strata-line-test--in "a.txt" "one two three\n"
    (buffer-enable-undo)
    (strata-line-test--as "A" (goto-char 1) (insert "zero "))
    (undo-boundary)
    (strata-line-test--as nil (delete-region 1 6) (insert "x") (insert "y"))
    (undo-boundary)
    (let ((last-command nil)) (undo))
    (should (equal "zero one two three" (buffer-substring 1 (pos-eol))))
    (should (equal '(base ("A" "one two three" "zero one two three")) (strata-line-test--turns)))
    (should (equal "A" (plist-get (gethash (plist-get (cadr (strata-line-at t)) :number) (strata-store-who (strata--store))) :name)))))

(ert-deftest strata-line/looked-at ()
  "A file recorded before has its story when it is opened again; nothing is entered."
  (strata-line-test--in "a.txt" "one\ntwo\n"
    (strata-line-test--as "A" (goto-char 4) (insert " more"))
    (save-buffer)
    (kill-buffer)
    (let ((steps (length (strata-test--steps))))
      (with-current-buffer (find-file-noselect file)
        (goto-char 1)
        (should (equal '(base ("A" "one" "one more")) (strata-line-test--turns)))
        (forward-line 1)
        (should (equal '(base) (strata-line-test--turns))))
      (should (= steps (length (strata-test--steps)))))
    ;; One that was never recorded has none.
    (write-region "x\n" nil (expand-file-name "c.txt" work) nil 'silent)
    (with-current-buffer (find-file-noselect (expand-file-name "c.txt" work))
      (should-not (strata-line-at)))))

(defun strata-line-test--check-story (store doc seq line beg)
  "Check the story of LINE at BEG in DOC of STORE after SEQ against the texts.
Return the number of touches."
  (let* ((story (strata-line-story store doc seq line beg)) (last line))
    (dolist (touch (cdr story))
      (should (equal last (plist-get touch :after)))
      (let ((after (strata-text-at store (plist-get touch :doc) (plist-get touch :seq)))
            (before (plist-get touch :before)))
        (should (string-search (plist-get touch :after) after))
        (when (and before (not (plist-get touch :moved)))
          (should (string-search before (strata-text-at store (plist-get touch :doc) (1- (plist-get touch :seq)))))))
      (setq last (plist-get touch :before)))
    (length (cdr story))))

(ert-deftest strata-line/random ()
  "Random edits: no writer of a character is missed, every text named was there."
  (random "strata-line")
  (let ((checked 0))
    (dotimes (_ 6)
      (strata-line-test--in "a.txt" (mapconcat (lambda (n) (format "line number %d here" n)) (number-sequence 1 12) "\n")
			    (let ((doc (strata-document)))
			      (dotimes (n 60)
				(let* ((from (1+ (random (buffer-size)))) (to (min (point-max) (+ from (random (if (zerop (random 4)) 40 6)))))
				       (new (nth (random 6) '("" "x" "word " "\n" "two\nlines" "a new line of text\nand more\n"))))
				  (strata-line-test--as (nth (random 3) '("A" "B" nil))
							(goto-char from)
							(combine-change-calls from to (delete-region from to) (insert new)))
				  (add-text-properties from (+ from (length new)) (list 'by (strata-doc-seq doc)))
				  (ignore n)))
			      (dolist (store strata--open) (strata-store-flush store t))
			      (goto-char (point-min))
			      (while (not (eobp))
				(let ((line (buffer-substring-no-properties (pos-bol) (pos-eol))) (newest 0))
				  (unless (string-blank-p line)
				    (cl-loop for at from (pos-bol) below (pos-eol)
					     do (setq newest (max newest (or (get-text-property at 'by) 0))))
				    (let ((touches (cdr (strata-line-at))))
				      (should (>= (or (plist-get (car touches) :seq) 0)
						  (if (plist-get (car touches) :moved) 0
						    ;; Undone and moved text aside, the last writer is found.
						    (if (cl-some (lambda (touch) (plist-get touch :moved)) touches) 0 newest)))))
				    (cl-incf checked (strata-line-test--check-story (strata--store) (strata-doc-id doc)
										    (strata-doc-seq doc) line (pos-bol)))))
				(forward-line 1)))))
    (should (> checked 100))))

(ert-deftest strata-line/begun-anew ()
  "Where the record began anew the story goes on with the same line before."
  (strata-line-test--in "a.txt" "one\ntwo\n"
    (strata-line-test--as "A" (goto-char 5) (insert "number "))
    (save-buffer) (kill-buffer)
    (write-region "zero\none\nnumber two\nlast\n" nil file nil 'silent)
    (with-current-buffer (find-file-noselect file)
      (setq strata-line--texts nil)
      (strata-line-test--as "B" (goto-char (point-max)) (insert "more\n"))
      (should (= 2 (cl-count 'base (strata-test--steps) :key #'car)))
      (goto-char 10)
      (should (equal '(base ("A" "two" "number two")) (strata-line-test--turns)))
      (goto-char 1)
      (should (equal '(base (disk nil "zero")) (strata-line-test--turns)))
      (goto-char 6)
      (should (equal '(base) (strata-line-test--turns))))))

(ert-deftest strata-line/pieces ()
  "Steps are fetched in pieces, and those added later are found."
  (let ((strata-line--piece 5))
    (strata-line-test--in "a.txt" "one\ntwo\n"
      (strata-line-test--as "A" (goto-char 4) (insert "!"))
      (goto-char (point-max))
      (dotimes (_ 23) (strata-line-test--as nil (insert "x\n")))
      (goto-char 1)
      (should (equal '(base ("A" "one" "one!")) (strata-line-test--turns)))
      (strata-line-test--as "B" (goto-char 1) (insert "?"))
      (should (equal '("B" "A") (mapcar #'car (cdr (strata-line-test--turns)))))
      (let ((strata-line-most 3))
        (forward-line 1)
        (should (eq 'more (car (strata-line-at))))))))

(provide 'strata-line-test)
;;; strata-line-test.el ends here
