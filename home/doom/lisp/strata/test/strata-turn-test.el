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
          (should (equal then (buffer-string))) (kill-buffer))
        (set-buffer "*strata*") (strata-quit)))))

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
