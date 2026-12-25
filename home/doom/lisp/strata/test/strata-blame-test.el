;;; strata-blame-test.el --- Tests for the words beside a line -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'strata-line-test (expand-file-name "strata-line-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-blame)

(ert-deftest strata-blame/words ()
  "What became of the words, whole ones."
  (should (equal '("How" . "Return how") (strata-blame--words "How many" "Return how many")))
  (should (equal '("" . "new") (strata-blame--words "a line" "a new line")))
  (should (equal '("in January" . "") (strata-blame--words "Order in January." "Order.")))
  (should (equal '("handle" . "handles") (strata-blame--words "the handle is" "the handles is")))
  (should (equal '("" . "") (strata-blame--words "same" "same")))
  (should (equal '("" . "all") (strata-blame--words "" "all"))))

(ert-deftest strata-blame/change ()
  "It never takes more columns than there are."
  (dolist (case '(("one two three four" "one 2 three four") ("" "a rather long line of words") ("a rather long line of words" "")
                  ("the quick brown fox jumps" "an entirely different sentence altogether")))
    (cl-loop for width from 12 to 60 do
             (should (<= (string-width (or (strata-blame--change (list :before (car case) :after (cadr case)) width) "")) width))))
  (should-not (strata-blame--change (list :before nil :after "x") 20)))

(ert-deftest strata-blame/ago ()
  "Times as one says them."
  (let ((now (float-time)))
    (should (equal "just now" (strata-blame--ago (- now 20))))
    (should (equal "5 min ago" (strata-blame--ago (- now 310))))
    (should (equal "2 h ago" (strata-blame--ago (- now 7300))))
    (should (string-match-p "\\`[0-9]+ [A-Z][a-z]+ 2020\\'" (strata-blame--ago (float-time (encode-time '(0 0 12 5 5 2020 nil nil nil))))))))

(ert-deftest strata-blame/text ()
  "Who, when, what and who before; less where there is less room."
  (strata-line-test--in "a.txt" "zero\n"
    (goto-char (point-max))
    (strata-line-test--as "Agent" (insert "one two three\n"))
    (goto-char 6)
    (let* ((strata-user-name nil) (entries (strata-blame--line)))
      (should (equal "◆ Agent · just now" (substring-no-properties (strata-blame--text entries 60))))
      (goto-char 6) (strata-line-test--as nil (insert "2 "))
      (setq entries (strata-blame--line))
      (should (equal "● you · just now · + 2   ‹ ◆ Agent just now" (substring-no-properties (strata-blame--text entries 80))))
      (should (equal "● you · just now" (substring-no-properties (strata-blame--text entries 20))))
      (should (equal "● you" (substring-no-properties (strata-blame--text entries 8))))
      (should (equal "●" (substring-no-properties (strata-blame--text entries 3))))
      (should-not (strata-blame--text entries 1))
      (cl-loop for room from 2 to 90 do (should (<= (string-width (strata-blame--text entries room)) room)))
      ;; Nothing for a line without words, nor for one nobody is known for.
      (goto-char 1)
      (should-not (strata-blame--line))
      (goto-char (point-max))
      (should-not (strata-blame--line)))))

(ert-deftest strata-blame/reason ()
  "What the agent was asked is looked for once, and shown when it is there."
  (strata-line-test--in "a.txt" "zero\n"
    (let* ((asked 0) later (strata-blame--reasons (make-hash-table :test 'equal))
           (strata-author-functions (list (lambda () '(:author agent :name "Agent" :id "a" :session "s"))))
           (strata-blame-reason-function (lambda (who _time callback) (should (equal "s" (plist-get who :session)))
                                           (cl-incf asked) (setq later callback))))
      (insert "x")
      (goto-char 1)
      (should-not (string-search "“" (strata-blame--text (strata-blame--line) 80)))
      (should-not (string-search "“" (strata-blame--text (strata-blame--line) 80)))
      (cl-letf (((symbol-function 'strata-blame--changed) #'ignore)) (funcall later "Do\nthis"))
      (should (string-search "“Do this”" (strata-blame--text (strata-blame--line) 80)))
      (should (= 1 asked)))))

(ert-deftest strata-blame/card ()
  "The card tells each step; a line is made what it was before."
  (strata-line-test--in "a.txt" "one two\n"
    (let ((strata-user-name nil))
      (strata-line-test--as "Agent" (goto-char 5) (delete-region 5 8) (insert "2"))
      (strata-line-test--as nil (goto-char (pos-eol)) (insert "!"))
      (goto-char 3)
      (let ((strata-blame--card (list :buffer (current-buffer) :marker (copy-marker (point)) :tick (buffer-chars-modified-tick)
                                      :entries (strata-blame--by-time (strata-blame--line)) :at 0)))
        (let ((text (strata-blame--card-text 80)))
          (should (string-match-p "● you\n" text))
          (should (string-search " − one 2\n" text))
          (should (string-search " + one 2!\n" text))
          (should (string-search "step 1 of 2" text)))
        (plist-put strata-blame--card :at 1)
        (should (string-search " − one two\n" (strata-blame--card-text 80)))
        (strata-blame-restore)
        (should (equal "one two\n" (buffer-string)))
        (should (= 3 (point)))))))

(ert-deftest strata-blame/buttons ()
  "Everything one can press says what it does, and does it."
  (strata-line-test--in "a.txt" "one two\n"
    (let ((strata-user-name nil))
      (strata-line-test--as "Agent" (goto-char 5) (delete-region 5 8) (insert "2"))
      (strata-line-test--as nil (goto-char (pos-eol)) (insert "!"))
      (goto-char 3)
      (let ((strata-blame--card (list :buffer (current-buffer) :marker (copy-marker (point)) :tick (buffer-chars-modified-tick)
                                      :entries (strata-blame--by-time (strata-blame--line)) :at 0 :focus nil))
            (document (current-buffer)) items)
        (cl-letf (((symbol-function 'strata-blame--card-draw-frame)
                   (lambda ()
                     (with-current-buffer (get-buffer-create strata-blame--card-name)
                       (erase-buffer)
                       (insert (strata-blame--card-text 60))
                       (setq items (strata-blame--items))))))
          (strata-blame--card-draw)
          (should (equal '(strata-blame-older strata-blame-turn strata-blame-restore) (seq-take (mapcar #'car items) 3)))
          (should-not (assq 'strata-blame-show-commit items))
          (with-current-buffer strata-blame--card-name
            (pcase-dolist (`(,command ,from . ,_) items)
              (should (commandp command))
              (should (equal (get-text-property from 'help-echo) (nth 3 (assq command strata-blame--buttons)))))
            ;; Too many for a line go on in the next.
            (goto-char (point-min))
            (while (not (eobp)) (should (<= (- (pos-eol) (point)) 62)) (forward-line 1)))
          ;; The focus goes round, and says what the button does.
          (strata-blame-next-button)
          (should (eq 'strata-blame-older (plist-get strata-blame--card :focus)))
          (should (string-search "Choose the step before" (strata-blame--card-text 60)))
          (strata-blame-previous-button)
          (should (eq 'strata-blame-close (plist-get strata-blame--card :focus)))
          (strata-blame-next-button)
          (let ((this-command 'strata-blame-press))
            (should (strata-blame--stay-p))
            (strata-blame-press))
          (should (= 1 (plist-get strata-blame--card :at)))
          (plist-put strata-blame--card :focus 'strata-blame-restore)
          (let ((this-command 'strata-blame-press)) (should-not (strata-blame--stay-p)))
          ;; A step is chosen by its number.
          (strata-blame--do 0)
          (should (= 0 (plist-get strata-blame--card :at)))
          (should (eq document (plist-get strata-blame--card :buffer)))
          (kill-buffer strata-blame--card-name))))))

(ert-deftest strata-blame/menu ()
  "The menu offers what this step has, and copies it."
  (let* ((turn (list :key 1 :count 1 :before "old" :after "new"))
         (entry (list :kind 'agent :name "A" :time 1.0 :turn turn :who '(:author agent :name "A" :session "s")))
         (commit (list :kind 'commit :name "B" :time 0.5 :commit "abc123def456" :summary "why"))
         (strata-blame-reason-function nil)
         (items (strata-blame--menu-items entry (list entry commit) t)) (copy (cdr (assoc "Copy" items))) kill-ring
         (interprogram-cut-function nil))
    (dolist (command '(strata-blame-turn strata-blame-restore strata-blame-conversation strata-blame-show-commit strata-blame-open))
      (should (rassq command items)))
    (should (equal '(0 1) (mapcar #'cdr (cdr (assoc "Steps" items)))))
    (strata-blame--do (cdr (assoc "The line before" copy)))
    (should (equal "old" (car kill-ring)))
    (strata-blame--do (cdr (assoc "The commit's number" copy)))
    (should (equal "abc123def456" (car kill-ring)))
    (let ((items (strata-blame--menu-items commit (list commit) nil)))
      (should (rassq 'strata-blame items))
      (should-not (rassq 'strata-blame-turn items))
      (should-not (rassq 'strata-blame-restore items)))))

(ert-deftest strata-blame/git ()
  "A line older than the record has its commit, and who wrote it with the author."
  (skip-unless (executable-find "git"))
  (strata-line-test--in "a.txt" "one\ntwo\n"
    (let ((default-directory work) (strata-blame--with (make-hash-table :test 'equal))
          (process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null" "GIT_AUTHOR_NAME=Ada" "GIT_AUTHOR_EMAIL=a@example.org"
                                         "GIT_COMMITTER_NAME=Ada" "GIT_COMMITTER_EMAIL=a@example.org")
                                       process-environment)))
      (dolist (args '(("init" "-q") ("add" "a.txt") ("commit" "-q" "-m" "feat: two lines\n\nCo-Authored-By: Helper 1 <h@example.org>")))
        (should (eq 0 (apply #'call-process "git" nil nil nil args))))
      (strata-line-test--as "Agent" (goto-char 1) (insert "new\none, "))
      (goto-char (point-max)) (forward-line -1)
      (should (equal "two" (buffer-substring (pos-bol) (pos-eol))))
      (strata-blame--line)
      (with-timeout (10) (while (not (consp (gethash 3 (cdr strata-blame--commits)))) (accept-process-output nil 0.05)))
      (strata-blame--line)
      (with-timeout (10) (while (not (stringp (car (hash-table-values strata-blame--with)))) (accept-process-output nil 0.05)))
      (let ((entry (car (strata-blame--line))))
        (should (equal "feat: two lines" (plist-get entry :summary)))
        (should (equal "Ada with Helper 1" (strata-blame--name-of entry))))
      ;; The line above was changed since: the record knows better.
      (forward-line -1)
      (should (equal "Agent" (plist-get (car (strata-blame--line t)) :name))))))

(ert-deftest strata-blame/shown ()
  "The words stand behind the line and are gone when it is left."
  (strata-line-test--in "a.txt" "one\ntwo\n"
    (strata-line-test--as "Agent" (insert "x"))
    (goto-char 1)
    (let ((overlay (make-overlay 5 5)) (strata-blame-aside-properties '(mine)))
      (should (strata-blame--room-p 5))
      (overlay-put overlay 'after-string "words")
      (should-not (strata-blame--room-p 5))
      (overlay-put overlay 'mine t)
      (should (strata-blame--room-p 5))
      (should-not (overlay-get overlay 'after-string))
      (strata-blame-hide)
      (should (equal "words" (overlay-get overlay 'after-string))))))

(provide 'strata-blame-test)
;;; strata-blame-test.el ends here
