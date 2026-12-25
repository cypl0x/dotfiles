;;; strata-turn-test.el --- Tests for turns and the list -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-test (expand-file-name "strata-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata)

(defmacro strata-turn-test--as (name &rest body)
  "Run BODY as the agent NAME, or as the user if nil, then let time pass."
  (declare (indent 1))
  `(let* ((name ,name)
          (strata-author-functions
           (list (lambda () (if name (list :author 'agent :name name :id name)
                              '(:author user))))))
     ,@body))

(defmacro strata-turn-test--in (&rest body)
  "Run BODY in a recorded file with a small Org text; `want' compares it."
  (declare (indent 0))
  `(strata-test--recording
     (let ((file (expand-file-name "a.txt" work)))
       (write-region "* One\nbody of one\n* Two\nbody of two is here\n* Three\nbody of three, long\n"
                     nil file nil 'silent)
       (with-current-buffer (find-file-noselect file)
         (cl-flet ((change (old new)
                     (goto-char (point-min)) (search-forward old) (replace-match new t t))
                   (want (text) (should (equal text (buffer-string))))
                   (take (n)
                     (save-window-excursion
                       (strata)
                       (goto-char (point-min)) (forward-line n)
                       (strata-take-back) (strata-quit))))
           (ignore #'change #'want #'take)
           ,@body)))))

(ert-deftest strata/turn-taken-back ()
  "A turn goes, one's own edits stay; it comes back, and goes again."
  (strata-turn-test--in
    (strata-turn-test--as "bot"
      (change "* One\nbody of one\n" "") (goto-char (point-max)) (insert "* One\nbody of one\n"))
    (strata-turn-test--as nil (change "body of one" "body of one, mine"))
    (let ((both (buffer-string))
          (mine "* One\nbody of one, mine\n* Two\nbody of two is here\n* Three\nbody of three, long\n"))
      (take 1) (want mine)
      (take 0) (want both)
      ;; The agent's own turn once more: it is there again.
      (take 3) (want mine)
      ;; And with what one writes after.
      (strata-turn-test--as nil (change "* Two" "* Two, too"))
      (want (string-replace "* Two" "* Two, too" mine))
      (save-buffer))
    (strata-test--right)))

(ert-deftest strata/turn-older ()
  "An older turn is taken back after a newer one was."
  (strata-turn-test--in
    (strata-turn-test--as "a" (change "body of one" "one, by a"))
    (strata-turn-test--as "b" (change "* Two\nbody of two is here\n" ""))
    (strata-turn-test--as nil (change "* Three" "* Three, mine"))
    (take 1)
    (want "* One\none, by a\n* Two\nbody of two is here\n* Three, mine\nbody of three, long\n")
    (take 3)
    (want "* One\nbody of one\n* Two\nbody of two is here\n* Three, mine\nbody of three, long\n")))

(ert-deftest strata/turn-reopened ()
  "A turn is taken back in a file closed and opened since, or put back by git."
  (strata-turn-test--in
    (strata-turn-test--as "a" (change "body of one" "one, by a"))
    (save-buffer) (kill-buffer)
    (write-region "* One\none, by a\n* Zero, from outside\n* Two\nbody of two is here\n" nil file nil 'silent)
    (with-current-buffer (find-file-noselect file)
      (save-window-excursion
        (strata)
        (goto-char (point-min))
        (should (search-forward "file on disk" nil t))
        (goto-char (point-min)) (search-forward " a  ")
        (strata-take-back) (strata-quit))
      (should (equal (buffer-string)
                     "* One\nbody of one\n* Zero, from outside\n* Two\nbody of two is here\n")))))

(ert-deftest strata/turn-place ()
  "One place of a turn, one section, all since; the preview leaves nothing."
  (strata-turn-test--in
    (strata-turn-test--as "a"
      (change "body of one" "one, by a") (change "body of two" "two, by a") (change "three, long" "three, by a"))
    (let ((before (buffer-string)))
      (save-window-excursion
        (strata)
        (should (= 3 (length (plist-get strata--shown :differences))))
        (strata-next-place)
        (strata-quit)
        (should (equal before (buffer-string)))
        (should-not (overlays-in 1 (point-max)))
        (strata) (strata-next-place) (strata-take-back-place) (strata-quit))
      (want (string-replace "two, by a" "body of two" before))
      (strata-turn-test--as nil (change "* One" "* One, mine"))
      (save-window-excursion
        (strata) (goto-char (point-max)) (forward-line -1) (strata-take-back-since) (strata-quit))
      (want "* One, mine\nbody of one\n* Two\nbody of two is here\n* Three\nbody of three, long\n"))))

(ert-deftest strata/turn-section ()
  "One section of a turn: the heading and its lines, not the next one's."
  (strata-turn-test--in
    (org-mode)
    (let ((before (buffer-string)) after)
      (strata-turn-test--as "a"
        (change "body of one\n" "") (change "* Two\nbody of two" "* II\nbody by a")
        (change "* Three" "* III"))
      (setq after (buffer-string))
      (cl-flet ((section (n)
                  (save-window-excursion
                    (strata) (strata--to-place n) (strata-take-back-section) (strata-quit))))
        (section 0)
        (want (string-replace "* One\n" "* One\nbody of one\n" after))
        (section 0)
        (want (string-replace "* Three" "* III" before))))))

(ert-deftest strata/turn-place-again ()
  "What came back at one place does not come back twice, however short."
  (strata-turn-test--in
    (let ((before (buffer-string)) after one)
      (strata-turn-test--as "a"
        (change "One" "Oe") (change "body of two is here\n" "") (change ", long" ""))
      (setq after (buffer-string))
      (cl-flet ((place (line n)
                  (save-window-excursion
                    (strata) (goto-char (point-min)) (forward-line line)
                    (strata--moved) (strata--to-place n) (strata-take-back-place) (strata-quit))))
        (place 0 0) (want (setq one (string-replace "* Oe" "* One" after)))
        ;; What is left of the turn is on top, below it what took a part.
        (place 0 0) (want (string-replace ", long" "" before))
        (take 1) (want one)
        ;; The first line chosen is one that has something to take back.
        (save-window-excursion
          (strata) (should (plist-get strata--shown :differences)) (strata-quit))
        (take 0) (want (string-replace ", long" "" before))
        ;; Now both parts, the newer one first; between are the two turns
        ;; that changed one's mind about it, and what is left.
        (take 3) (want one)
        (take 5) (want after)
        ;; And the turn itself, the oldest line.
        (take 6) (want before))
      (save-buffer)
      (strata-turn-test--as nil (change "One" "One, mine"))
      (want (string-replace "One" "One, mine" before)))
    (strata-test--right)))

(ert-deftest strata/turn-place-on ()
  "One place after the other, with a change of the text between."
  (strata-turn-test--in
    (let ((before (buffer-string)) (target (current-buffer)))
      (strata-turn-test--as "a"
        (change "of one" "of a") (change "of two" "of b") (change "three, long" "c"))
      (save-window-excursion
        (strata)
        (strata-next-place)
        (strata-take-back-place)
        (should (= 2 (length (plist-get strata--shown :differences))))
        (strata-take-back-place)
        (with-current-buffer target (strata-turn-test--as nil (change "* One" "* 1")))
        (strata-take-back-place)
        (strata-quit))
      (want (string-replace "* One" "* 1" before)))))

(ert-deftest strata/turn-place-by-place ()
  "Taken back place by place, in any order, a turn is gone in the end."
  (random "strata place by place")
  (dotimes (round 12)
    (strata-turn-test--in
      (let ((before (buffer-string)) (left 60) seqs doc)
        (strata-turn-test--as "a"
          (dotimes (_ (+ 2 (random 6)))
            (let* ((from (+ 1 (random (point-max)))) (to (min (point-max) (+ from (random 25)))))
              (goto-char from)
              (pcase (random 4)
                (0 (delete-region from to))
                (1 (insert (nth (random 4) '("x" "new words" "a line\n" "* Head\n"))))
                (2 (delete-region from to) (insert "instead"))
                (_ (let ((text (delete-and-extract-region from to)))
                     (goto-char (1+ (random (point-max)))) (insert text)))))))
        (setq doc (strata-doc-id (strata-document))
              seqs (cl-loop for turn in (strata-turns (strata--store) doc)
                            append (strata--seqs (list turn) doc)))
        (cl-loop for computed = (strata--compute
                                 (current-buffer)
                                 (list (strata-turn--make :who nil :parts (list (cons doc seqs)))))
                 for differences = (plist-get computed :differences)
                 while (and differences (> (cl-decf left) 0))
                 do (strata-apply (list (nth (random (length differences)) differences))
                                  (plist-get computed :takes) differences '(:author agent :name "a"))
                 (strata-document)
                 while (cdr differences)
                 ;; What is left of it is the newest turn.
                 do
                 (setq seqs (strata--seqs (list (car (strata-turns (strata--store) doc))) doc)))
        (should (equal (list round before) (list round (buffer-string))))))))

(ert-deftest strata/turn-marked ()
  "Two marked turns go at once, the one between stays."
  (strata-turn-test--in
    (strata-turn-test--as "a" (change "body of one" "one, by a"))
    (strata-turn-test--as "b" (change "body of two" "two, by b"))
    (strata-turn-test--as "c" (change "body of three" "three, by c"))
    (save-window-excursion
      (strata) (goto-char (point-min)) (strata-mark) (forward-line 1) (strata-mark)
      (should (= 2 (length strata--marked)))
      (strata-take-back) (strata-quit))
    (want "* One\nbody of one\n* Two\ntwo, by b is here\n* Three\nbody of three, long\n")))

(ert-deftest strata/turn-diff ()
  "The diff shows what taking back would do and changes nothing."
  (strata-turn-test--in
    (strata-turn-test--as "a" (change "body of one" "one, by a"))
    (let ((before (buffer-string)))
      (save-window-excursion
        (strata) (strata-diff)
        (with-current-buffer "*strata diff*"
          (goto-char (point-min)) (should (search-forward "\n-one, by a\n+body of one\n"))
          (kill-buffer))
        (set-buffer "*strata*") (strata-quit))
      (want before))))

(ert-deftest strata/turn-preview-gone ()
  "The preview goes with the list, however that is closed."
  (strata-turn-test--in
    (strata-turn-test--as "a" (change "body of one" "one, by a"))
    (let ((text (current-buffer)))
      (cl-flet ((shown () (with-current-buffer text (overlays-in (point-min) (point-max)))))
        (dolist (close (list (lambda () (call-interactively (key-binding [remap quit-window])))
                             (lambda () (delete-window) (run-hooks 'window-configuration-change-hook))
                             (lambda () (kill-buffer))))
          (save-window-excursion
            (switch-to-buffer text)
            (strata)
            (should (shown))
            (funcall close)
            (should-not (shown))))
        (run-hooks 'window-configuration-change-hook)
        (should-not (memq #'strata--out-of-sight window-configuration-change-hook))))))

(ert-deftest strata/turn-moved-shown ()
  "Text that only moves is not shown as if it were lost."
  (strata-turn-test--in
    (strata-turn-test--as "a"
      (change "* Two\nbody of two is here\n" "") (goto-char (point-min))
      (insert "* Two\nbody of two is here\n") (change "body of three" "three, by a"))
    (save-window-excursion
      (strata)
      (let ((faces (mapcar (lambda (overlay) (overlay-get overlay 'face))
                           (plist-get strata--shown :overlays))))
        (should (memq 'strata-moved-away faces)) (should (memq 'strata-gone faces)))
      ;; Both ends of it are one place to take back.
      (strata-take-back-place) (strata-quit))
    (want "* One\nbody of one\n* Two\nbody of two is here\n* Three\nthree, by a, long\n")))

(ert-deftest strata/turn-everywhere ()
  "A turn over several files is taken back in all of them, closed ones too."
  (strata-turn-test--in
    (let ((other (expand-file-name "b.txt" work)))
      (write-region "other text\n" nil other nil 'silent)
      (strata-turn-test--as "a"
        (change "body of one" "one, by a")
        (with-current-buffer (find-file-noselect other)
          (goto-char 1) (insert "by a: ") (save-buffer) (kill-buffer)))
      (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
        (save-window-excursion (strata t) (strata-take-back) (strata-quit)))
      (want "* One\nbody of one\n* Two\nbody of two is here\n* Three\nbody of three, long\n")
      (with-current-buffer (find-file-noselect other)
        (should (equal "other text\n" (buffer-string)))))))

(ert-deftest strata/turn-as-it-was ()
  "The text as it was after a turn."
  (strata-turn-test--in
    (strata-turn-test--as "a" (change "body of one" "one, by a"))
    (let ((then (buffer-string)))
      (strata-turn-test--as nil (change "* Two" "* Two, mine"))
      (save-window-excursion
        (strata) (strata-as-it-was)
        (with-current-buffer (window-buffer)
          (should (equal then (buffer-string)))
          (should-not (strata-document)) (kill-buffer))
        (set-buffer "*strata*") (strata-quit)))))

(ert-deftest strata/user-name ()
  "One's own name: the one set, that of Emacs, of git, or the login name."
  (cl-flet ((name (setting full git)
              (let ((strata-user-name setting) (user-full-name full) (strata--git-name git)
                    (user-login-name "login"))
                (strata--name '(:author user)))))
    (should (equal "Ada Full (you)" (name t "Ada Full" "Ada Git")))
    (should (equal "Ada Git (you)" (name t "" "Ada Git")))
    (should (equal "login (you)" (name t nil 'none)))
    (should (equal "Ada (you)" (name "Ada" "Ada Full" 'none)))
    (should (equal "you" (name nil "Ada Full" "Ada Git")))
    (should (string-suffix-p "… (you)" (name t "A name that is much longer than there is room" 'none)))))

(ert-deftest strata/differences ()
  "What `strata-differences' gives makes one text of the other."
  (random "strata differences")
  (dotimes (_ 200)
    (cl-flet ((text () (apply #'concat (cl-loop repeat (random 12)
                                                collect (nth (random 6) '("line one\n" "line two\n" "\n" "x" "* head\n" "tail"))))))
      (let ((a (text)) (b (text)))
        (should (equal b (with-temp-buffer
                           (insert a)
                           (pcase-dolist (`(,pos ,del ,ins) (reverse (strata-differences a b)))
                             (goto-char pos)
                             (should (equal del (buffer-substring pos (+ pos (length del)))))
                             (delete-region pos (+ pos (length del))) (insert ins))
                           (buffer-string))))))))

(provide 'strata-turn-test)
;;; strata-turn-test.el ends here
