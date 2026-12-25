;;; strata-timeline-test.el --- Tests for the timeline -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-test (expand-file-name "strata-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-timeline)

(defmacro strata-timeline-test--in (&rest body)
  "Run BODY in the timeline of a document that you and two agents wrote.
Its buffer is bound to `document'."
  (declare (indent 0) (debug t))
  `(strata-test--recording
     (let* ((clock 1.8e12) (document (find-file-noselect (concat work "a.org"))) (strata-timeline-interval 1000))
       (cl-letf (((symbol-function 'strata--now) (lambda () (truncate clock))))
         (cl-flet ((at (minute who text)
                     (setq clock (+ 1.8e12 (* 60000 minute)))
                     (with-current-buffer document
                       (let ((strata-author-functions (list (lambda () who))))
                         (goto-char (point-max)) (insert text)))))
           (let ((you '(:author user :command "self-insert-command"))
                 (one '(:author agent :name "One" :session "1" :model "claude-opus-5-6" :version "2.1"))
                 (two '(:author agent :name "Two" :session "2" :model "claude-haiku-5-5")))
             (at 0 you "* Top\n") (at 10 one "one starts\n") (at 11 you "you meanwhile\n") (at 12 one "one ends\n")
             (at 200 two "* Low\ntwo\n") (at 210 you "end\n")))
         (save-window-excursion
           (switch-to-buffer document)
           (strata-timeline)
           (unwind-protect (progn ,@body)
             (kill-buffer "*strata timeline*")
             (with-current-buffer document (set-buffer-modified-p nil))))))))

(ert-deftest strata/timeline-model ()
  "Models are named as one says them."
  (should (equal '("Opus 5.6" "Fable 5" "Haiku 4.5" "gpt-x" nil)
                 (mapcar #'strata-timeline-model
                         '("claude-opus-5-6" "claude-fable-5" "claude-haiku-4-5-20251001" "gpt-x" nil)))))

(ert-deftest strata/timeline-rows ()
  "What was done at the same time stands side by side, with pauses between."
  (strata-timeline-test--in
    (let ((rows (cl-remove-if (lambda (row) (plist-get row :day)) strata-timeline--rows)))
      (should (= 4 (length (cl-remove-if (lambda (row) (plist-get row :gap)) rows))))
      (should (cl-find-if (lambda (row) (and (plist-get row :left) (plist-get row :right))) rows))
      (should (cl-find-if (lambda (row) (plist-get row :gap)) rows)))
    ;; Each agent has a colour of its own, and its model.
    (let ((agents (cl-remove 'user strata-timeline--agents :key #'car)))
      (should (equal '("claude-opus-5-6" "claude-haiku-5-5")
                     (mapcar (lambda (entry) (plist-get (nth 2 entry) :model)) agents)))
      (should-not (equal (nth 3 (car agents)) (nth 3 (cadr agents)))))))

(ert-deftest strata/timeline-act ()
  "A turn is taken back, brought back, and the text made what it was."
  (strata-timeline-test--in
    (let ((before (with-current-buffer document (buffer-string)))
          (turn (lambda (name) (cl-find name strata--turns :test #'equal
                                        :key (lambda (turn) (plist-get (strata-turn-who turn) :name))))))
      (strata-timeline--to-turn (funcall turn "One"))
      (strata-timeline-take-back)
      (should-not (string-search "one" (with-current-buffer document (buffer-string))))
      (strata-timeline--to-turn (funcall turn "One"))
      (strata-timeline-take-back)
      (should (equal before (with-current-buffer document (buffer-string))))
      (strata-timeline--to-turn (funcall turn "One"))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (strata-timeline-restore))
      (should (equal "* Top\none starts\nyou meanwhile\none ends\n" (with-current-buffer document (buffer-string)))))))

(ert-deftest strata/timeline-filter ()
  "Words and authors narrow what is shown."
  (strata-timeline-test--in
    (let ((all (length strata--turns)))
      (strata-timeline-search "haiku")
      (should (= 1 (length strata--turns)))
      (strata-timeline-search "")
      (strata-timeline--toggle 'user)
      (should (cl-every #'strata-timeline--agent-p strata--turns))
      (strata-timeline--toggle 'user)
      (should (= all (length strata--turns))))))

(ert-deftest strata/timeline-colours ()
  "The colours are ones SVG knows, in the dark and in the light."
  (dolist (dark '(t nil))
    (cl-letf (((symbol-function 'strata-timeline--dark-p) (lambda () dark)))
      (dotimes (n 30)
        (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (strata-timeline--colour n)))))))

(provide 'strata-timeline-test)
;;; strata-timeline-test.el ends here
