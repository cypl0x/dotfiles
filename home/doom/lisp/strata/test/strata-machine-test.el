;;; strata-machine-test.el --- Tests for the time machine -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-test (expand-file-name "strata-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-machine)

(defmacro strata-machine-test--in (&rest body)
  "Run BODY in the time machine of a document that you and two agents wrote.
Its buffer is bound to `document', the machine's is current.  The steps are
1 the empty file, 2 you, 3 One, 4 you, 5 One, 6 Two, 7 you, 8 Two taking a
line of yours away."
  (declare (indent 0) (debug t))
  `(strata-test--recording
     (let* ((clock 1.8e12) (document (find-file-noselect (concat work "a.org"))) (strata-machine-rail-width 24))
       (cl-letf (((symbol-function 'strata--now) (lambda () (truncate clock))))
         (cl-flet ((at (minute who edit)
                     (setq clock (+ 1.8e12 (* 60000 minute)))
                     (with-current-buffer document
                       (let ((strata-author-functions (list (lambda () who))))
                         (if (stringp edit) (progn (goto-char (point-max)) (insert edit))
                           (goto-char (point-min)) (search-forward (car edit)) (replace-match ""))))))
           (let ((you '(:author user :command "self-insert-command"))
                 (one '(:author agent :name "One" :session "1" :model "claude-opus-5-6"))
                 (two '(:author agent :name "Two" :session "2" :model "claude-haiku-5-5")))
             (at 0 you "* Top\n") (at 10 one "one starts\n") (at 11 you "you meanwhile\n") (at 12 one "one ends\n")
             (at 200 two "* Low\ntwo\n") (at 210 you "end\n") (at 400 two '("you meanwhile\n"))))
         (save-window-excursion
           (switch-to-buffer document)
           (strata-time-machine)
           (unwind-protect (progn ,@body)
             (when (get-buffer "*a.org in time*") (with-current-buffer "*a.org in time*" (strata-machine-quit)))
             (with-current-buffer document (set-buffer-modified-p nil))))))))

(defconst strata-machine-test--texts
  '((1 . "") (2 . "* Top\n") (3 . "* Top\none starts\n") (4 . "* Top\none starts\nyou meanwhile\n")
    (5 . "* Top\none starts\nyou meanwhile\none ends\n")
    (6 . "* Top\none starts\nyou meanwhile\none ends\n* Low\ntwo\n")
    (7 . "* Top\none starts\nyou meanwhile\none ends\n* Low\ntwo\nend\n")
    (8 . "* Top\none starts\none ends\n* Low\ntwo\nend\n"))
  "The text of the test's document after each step.")

(defun strata-machine-test--shown ()
  "The step and the text shown."
  (cons strata-machine--seq (buffer-substring-no-properties (point-min) (point-max))))

(ert-deftest strata/machine-goes-by-turn ()
  "Each turn back and on again shows the text as it was, byte for byte."
  (strata-machine-test--in
    (should (equal (assq 8 strata-machine-test--texts) (strata-machine-test--shown)))
    (should buffer-read-only)
    (should (eq 'org-mode major-mode))
    ;; One's two edits are one turn, though you wrote between them.
    (dolist (seq '(7 6 5 4 2))
      (strata-machine-older)
      (should (equal (assq seq strata-machine-test--texts) (strata-machine-test--shown))))
    (should-error (strata-machine-older) :type 'user-error)
    (strata-machine-beginning)
    (should (equal '(1 . "") (strata-machine-test--shown)))
    (dolist (seq '(2 4 5 6 7 8))
      (strata-machine-newer)
      (should (equal (assq seq strata-machine-test--texts) (strata-machine-test--shown))))
    (should-error (strata-machine-newer) :type 'user-error)
    ;; Nothing of it reached the document or the record.
    (should (equal (cdr (assq 8 strata-machine-test--texts)) (with-current-buffer document (buffer-string))))
    (should (= 8 (length (cl-remove-if-not (lambda (step) (memq (car step) '(base edit))) (strata-test--steps)))))))

(ert-deftest strata/machine-goes-by-edit-and-author ()
  "Single edits, and the turns of one author alone."
  (strata-machine-test--in
    (dolist (seq '(7 6 5 4 3))
      (strata-machine-older-edit)
      (should (equal (assq seq strata-machine-test--texts) (strata-machine-test--shown))))
    (strata-machine-newer-edit)
    (should (= 4 strata-machine--seq))
    (strata-machine-now)
    ;; The present is Two's: its turn before ended at step 6.
    (strata-machine-older-same)
    (should (= 6 strata-machine--seq))
    (should-error (strata-machine-older-same) :type 'user-error)
    (strata-machine--show 7)
    (strata-machine-older-same)
    (should (= 4 strata-machine--seq))
    (strata-machine-older-same)
    (should (= 2 strata-machine--seq))
    (strata-machine-newer-same)
    (should (= 4 strata-machine--seq))))

(ert-deftest strata/machine-far-is-as-near ()
  "Many steps at once, made in a copy, give the same texts."
  (strata-machine-test--in
    (let ((strata-machine--at-once 0))
      (dolist (seq '(3 7 1 8 5 2 6 4))
        (strata-machine--show seq (and (> seq 2) (- seq 2)))
        (should (equal (assq seq strata-machine-test--texts) (strata-machine-test--shown)))))))

(ert-deftest strata/machine-marks-what-changed ()
  "What the moment shown brought is marked, and what it took away is shown."
  (strata-machine-test--in
    (strata-machine-older-edit)
    (strata-machine-older-edit)
    ;; Step 6: Two wrote a heading and a line.
    (let ((came (cl-remove-if-not (lambda (o) (eq 'strata-machine-came (overlay-get o 'face)))
                                  (overlays-in (point-min) (point-max)))))
      (should (= 1 (length came)))
      (should (equal "* Low\ntwo\n" (buffer-substring-no-properties (overlay-start (car came)) (overlay-end (car came)))))
      (should (equal (list (overlay-start (car came))) strata-machine--changed)))
    (goto-char (point-min))
    (strata-machine-place)
    (should (looking-at-p "\\* Low"))
    ;; Step 8 took a line of yours away: it is shown where it was.
    (strata-machine-now)
    (strata-machine--show 8 7)
    (let ((went (cl-find-if (lambda (o) (overlay-get o 'before-string)) (overlays-in (point-min) (point-max)))))
      (should went)
      (should (equal "you meanwhile⏎" (substring-no-properties (overlay-get went 'before-string))))
      (should (= (overlay-start went) (1+ (length "* Top\none starts\n")))))
    ;; The line at the top names the moment and its author.
    (strata-machine--show 5)
    (should (string-match-p "One" (substring-no-properties header-line-format)))
    (should (string-match-p "step 5 of 8" (substring-no-properties header-line-format)))))

(ert-deftest strata/machine-point-stays-in-its-text ()
  "Point is in the same words after going back, not at the same number."
  (strata-machine-test--in
    (goto-char (point-min))
    (search-forward "* Low")
    (strata-machine--show 7)
    ;; A line came back above it.
    (should (looking-back "\\* Low" (line-beginning-position)))
    (strata-machine--show 8)
    (should (looking-back "\\* Low" (line-beginning-position)))))

(ert-deftest strata/machine-finds-when-a-text-came-or-went ()
  "The edit that brought a text, and the last moment of one that is gone."
  (let* ((steps '((:seq 2 :kind edit :pos 1 :del "" :ins "a") (:seq 3 :kind edit :pos 2 :del "" :ins "xc")
                  (:seq 4 :kind edit :pos 2 :del "x" :ins "b") (:seq 5 :kind mark)
                  (:seq 6 :kind edit :pos 4 :del "" :ins "bc")))
         (fetch (lambda (from to) (cl-remove-if-not (lambda (step) (<= from (plist-get step :seq) to)) steps)))
         (none (lambda (_) (error "No whole text here"))))
    ;; a, axc, abc, abcbc.  The second "bc" came with step 6, the first with 4.
    (should (= 4 (strata-machine-find-change "bc" "abcbc" 6 2 fetch none)))
    (should (= 4 (strata-machine-find-change "ab" "abcbc" 6 2 fetch none)))
    (should (= 6 (strata-machine-find-change "cb" "abcbc" 6 2 fetch none)))
    (should (= 4 (strata-machine-find-change "x" "abcbc" 6 2 fetch none)))
    (should (= 2 (strata-machine-find-change "a" "abcbc" 6 2 fetch none)))
    (should-not (strata-machine-find-change "z" "abcbc" 6 2 fetch none))
    (should-not (strata-machine-find-change "bc" "abcbc" 6 2 fetch none 1)))
  (strata-machine-test--in
    (strata-machine-search "one ends")
    (should (= 5 strata-machine--seq))
    (should (looking-at-p "one ends"))
    (strata-machine-now)
    ;; Gone in the present: the last moment it was there.
    (strata-machine-search "you meanwhile")
    (should (= 7 strata-machine--seq))
    (should (looking-at-p "you meanwhile"))
    ;; From there, where it came from.
    (strata-machine-search "you meanwhile")
    (should (= 4 strata-machine--seq))
    ;; From before it was there: the edit that brought it later.
    (strata-machine--show 2)
    (strata-machine-search "* Low")
    (should (= 6 strata-machine--seq))
    (should (looking-at-p "\\* Low"))
    ;; Or, if it went again, the last moment it was there.
    (strata-machine--show 2)
    (strata-machine-search "you meanwhile")
    (should (= 7 strata-machine--seq))
    (strata-machine--show 2)
    (strata-machine-search "never written")
    (should (= 2 strata-machine--seq))))

(ert-deftest strata/machine-brings-a-piece-back ()
  "A region, a section or all of it becomes the present again, as an edit."
  (should (equal "A2\nB1\nC2\n" (strata-machine-piece "A1\nB1\nC1\n" "A2\nB2\nC2\n" 4 7)))
  (should (equal "A2\nB2\n" (strata-machine-piece "A1\nB1\n" "A2\nB2\n" 1 1)))
  ;; A line that went while others came in its place: it comes back, they stay.
  (should (equal "a\ngone line\nquite another\nand more\n"
                 (strata-machine-piece "a\ngone line\n" "a\nquite another\nand more\n" 3 13)))
  ;; A line that was changed is the old one again, not both.
  (should (equal "a\nthe old line\nz\n" (strata-machine-piece "a\nthe old line\nb\n" "a\nthe new line\nz\n" 3 15)))
  ;; Of two lines changed into one, only the one asked for comes back.
  (should (equal "a\nthe spade\n- [ ] sharpen the shears\nz\n"
                 (strata-machine-piece "a\nthe spade\nsharpen the shears.\nz\n" "a\n- [ ] sharpen the shears\nz\n" 3 13)))
  (should (equal '((5 "gone\n" "") (10 "old line\n" "new line\n") (19 "" "more\n"))
                 (strata-machine--refine 5 "gone\nold line\n" "new line\nmore\n")))
  (should (= 9 (strata-machine-place-now "a\nb\nc\n" "a\nnew\nb\nc\n" 5)))
  (should (= 3 (strata-machine-place-now "a\nb\nc\n" "a\nc\n" 4)))
  (strata-machine-test--in
    ;; The line Two took away, and nothing else of that time.
    (strata-machine--show 4)
    (goto-char (point-min)) (search-forward "you meanwhile")
    (strata-machine-restore (line-beginning-position) (line-beginning-position 2))
    (should (equal (cdr (assq 7 strata-machine-test--texts)) (with-current-buffer document (buffer-string))))
    ;; It is an edit of the record, and the machine knows of it.
    (should (= 9 strata-machine--last))
    (should (= 4 strata-machine--seq))
    (should-error (strata-machine-restore (line-beginning-position) (line-beginning-position 2)) :type 'user-error)
    ;; The section at point: the heading with what was below it then.
    (strata-machine--show 3)
    (goto-char (point-min))
    (strata-machine-restore-section)
    (should (equal "* Top\none starts\n* Low\ntwo\nend\n" (with-current-buffer document (buffer-string))))
    ;; All of it, after a yes.
    (strata-machine--show 2)
    (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
      (strata-machine-restore nil nil))
    (should (equal "* Top\n" (with-current-buffer document (buffer-string))))
    (strata-machine-now)
    (should (equal "* Top\n" (cdr (strata-machine-test--shown))))
    (should-error (strata-machine-restore nil nil) :type 'user-error)
    ;; What was there before is still to be gone to.
    (strata-machine--show 8)
    (should (equal (assq 8 strata-machine-test--texts) (strata-machine-test--shown)))))

(ert-deftest strata/machine-reads-a-time ()
  "A time of day, a date, or how long ago."
  (let ((now (float-time (encode-time '(0 0 12 25 12 2026 nil -1 nil)))))
    (should (= (- now 7200) (strata-machine-read-time "-2h" now)))
    (should (= (- now (* 3 86400)) (strata-machine-read-time "-3d" now)))
    (should (= (- now 1800) (strata-machine-read-time "-30 min" now)))
    (should (= (float-time (encode-time '(0 0 10 24 12 2026 nil -1 nil)))
               (strata-machine-read-time "2026-12-24 10:00" now)))
    (should (= (float-time (encode-time '(0 30 9 25 12 2026 nil -1 nil)))
               (strata-machine-read-time "9:30" now))))
  (strata-machine-test--in
    ;; Three hours after the beginning: before Two came.
    (cl-letf (((symbol-function 'strata-machine-read-time) (lambda (&rest _) (/ (+ 1.8e12 (* 180 60000)) 1000))))
      (strata-machine-to-time "whenever"))
    (should (= 5 strata-machine--seq))
    (strata-machine-now)
    (strata-machine-day-back)
    (should (= 1 strata-machine--seq))))

(ert-deftest strata/machine-rail-and-leaving ()
  "The rail has a row for the day and its hours; a row leads to its text."
  (strata-machine-test--in
    (let ((rail strata-machine--rail) (machine (current-buffer)))
      (should (get-buffer-window rail))
      (with-current-buffer rail
        ;; Hours 0, 3 and 6 after the beginning have edits.
        (should (= 4 (count-lines (point-min) (point-max))))
        (goto-char (point-min))
        (should (= 8 (get-text-property (point) 'strata-machine-seq)))
        (forward-line 3)
        (should (= 5 (get-text-property (point) 'strata-machine-seq)))
        (strata-machine-rail-go))
      (should (eq machine (current-buffer)))
      (should (= 5 strata-machine--seq))
      ;; The moment marked, and a diff with it.
      (strata-machine-mark)
      (should (= 5 strata-machine--marked))
      (strata-machine--show 7)
      (save-window-excursion
        (strata-machine-diff)
        (with-current-buffer "*strata diff*"
          (should (string-match-p "^\\+\\* Low$" (buffer-string)))
          (should (string-match-p "^\\+end$" (buffer-string)))))
      (strata-machine-here-now)
      (should (eq document (current-buffer)))
      (set-buffer machine)
      (strata-machine-quit)
      (should-not (buffer-live-p machine))
      (should-not (buffer-live-p rail)))))

(ert-deftest strata/machine-folder ()
  "A folder as it was: what is gone is named, read and written again."
  (strata-test--recording
    (let* ((clock 1.8e12) (a (find-file-noselect (concat work "a.org")))
           (b (progn (make-directory (concat work "sub")) (find-file-noselect (concat work "sub/b.txt"))))
           (you '(:author user :command "self-insert-command")))
      (cl-letf (((symbol-function 'strata--now) (lambda () (truncate clock)))
                ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (let ((strata-author-functions (list (lambda () you))))
          (with-current-buffer a (insert "a one\n") (save-buffer))
          (setq clock (+ 1.8e12 60000))
          (with-current-buffer b (insert "b one\n") (save-buffer))
          (setq clock (+ 1.8e12 3600000))
          (with-current-buffer a (goto-char (point-max)) (insert "a two\n") (save-buffer))
          (with-current-buffer b (goto-char (point-max)) (insert "b two\n") (save-buffer)))
        (kill-buffer b)
        (delete-file (concat work "sub/b.txt"))
        (setq clock (+ 1.8e12 7200000))
        (dolist (store strata--open) (strata-store-flush store t))
        (cl-flet ((rows (minutes) (strata-machine-folder-rows (strata--store) work (truncate (+ 1.8e12 (* 60000 minutes)))))
                  (name (row) (file-relative-name (plist-get row :file) work)))
          ;; Half a minute in: only the first file was there.
          (let ((rows (rows 0.5)))
            (should (equal '("a.org" "sub/b.txt") (mapcar #'name rows)))
            (should (plist-get (car rows) :seq))
            (should-not (plist-get (cadr rows) :seq)))
          (let ((rows (rows 30)))
            (should (equal '(1 1) (mapcar (lambda (row) (plist-get row :since)) rows)))
            (should (equal '(nil t) (mapcar (lambda (row) (plist-get row :gone)) rows))))
          (should (equal '(0 0) (mapcar (lambda (row) (plist-get row :since)) (rows 90)))))
        (save-window-excursion
          (strata-machine-folder work (truncate (+ 1.8e12 (* 60000 30))))
          (let ((folder (current-buffer)))
            (should (derived-mode-p 'strata-machine-folder-mode))
            (should (string-match-p "1 gone since, 1 changed since" (substring-no-properties header-line-format)))
            (should (string-match-p "^ ● a\\.org +1 edit since" (buffer-string)))
            (should (string-match-p "^ ✗ sub/b\\.txt +gone since" (buffer-string)))
            ;; The file that is gone, as a text and then as a file again.
            (goto-char (point-min)) (forward-line 1)
            (strata-machine-folder-open)
            (should (equal "b one\n" (buffer-string)))
            (should buffer-read-only)
            (kill-buffer)
            (set-buffer folder)
            (strata-machine-folder-restore)
            (should (equal "b one\n" (with-temp-buffer (insert-file-contents (concat work "sub/b.txt")) (buffer-string))))
            (should (string-match-p "0 gone since" (substring-no-properties header-line-format)))
            ;; The file that is there: changed in its buffer, by an edit.
            (goto-char (point-min))
            (strata-machine-folder-restore)
            (should (equal "a one\n" (with-current-buffer a (buffer-string))))
            (should (buffer-modified-p a))
            (should-error (strata-machine-folder-restore) :type 'user-error)
            (with-current-buffer a (primitive-undo 1 (cdr (memq nil buffer-undo-list))))
            ;; A day back there was nothing, a day on is the present.
            (strata-machine-folder-day-back)
            (should (string-match-p "Not there yet (2)" (buffer-string)))
            (should-error (strata-machine-folder-open) :type 'user-error)
            (strata-machine-folder-day-forward 3)
            (should-not strata-machine-folder--time)
            ;; A file that is there opens in the time machine, at the moment.
            (strata-machine-folder--go (truncate (+ 1.8e12 (* 60000 30))))
            (goto-char (point-min))
            (strata-machine-folder-open)
            (should strata-machine-mode)
            (should (equal "a one\n" (buffer-substring-no-properties (point-min) (point-max))))
            (strata-machine-quit)
            (kill-buffer folder)))))))

(provide 'strata-machine-test)
;;; strata-machine-test.el ends here
