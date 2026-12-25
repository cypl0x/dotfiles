;;; strata-weave-test.el --- Tests for taking back -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(add-to-list 'load-path (expand-file-name ".." (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-weave)

(defconst strata-weave-test--text
  "* One\nbody of one\n* Two\nbody of two is here\n* Three\nbody of three, long\n")

(defun strata-weave-test--apply (text step)
  "TEXT after STEP."
  (let ((at (1- (plist-get step :pos))))
    (concat (substring text 0 at) (plist-get step :ins)
            (substring text (+ at (length (plist-get step :del)))))))

(defun strata-weave-test--run (text edits)
  "Take the agent's of EDITS to TEXT back: (WHO OLD NEW) each, WHO `a' or `m'."
  (let ((now text) steps agent mine (n 0))
    (pcase-dolist (`(,who ,old ,new) edits)
      (let ((step (list :pos (1+ (string-search old now)) :del old :ins new)))
        (push step steps)
        (if (eq who 'a) (push n agent) (push n mine))
        (cl-incf n)
        (setq now (strata-weave-test--apply now step))))
    (let ((result (strata-weave text (nreverse steps) agent
                                :groups (list (reverse agent) (reverse mine)))))
      (should (equal now (plist-get result :now)))
      result)))

(defmacro strata-weave-test--is (edits want &optional told)
  "Taking the agent's EDITS back gives WANT; TOLD is what must be reported."
  `(let ((result (strata-weave-test--run strata-weave-test--text ,edits)))
     (should (equal ,want (plist-get result :text)))
     (should (eq ,told (cond ((plist-get result :kept) :kept)
                             ((plist-get result :unsure) :unsure))))))

(ert-deftest strata/weave-edits ()
  "The agent's words go, one's own stay."
  (strata-weave-test--is
   '((a "body of one" "agent text") (m "body of three" "MY three"))
   "* One\nbody of one\n* Two\nbody of two is here\n* Three\nMY three, long\n"))

(ert-deftest strata/weave-moved ()
  "What was written in moved text goes back along with it.
Written at its very end it might belong to what follows: that is told."
  (strata-weave-test--is
   '((a "* One\nbody of one\n" "") (a "* Three\n" "* One\nbody of one\n* Three\n")
     (m "body of one\n" "body of one\nmy note\n") (m "* One" "* TODO One"))
   "* TODO One\nbody of one\nmy note\n* Two\nbody of two is here\n* Three\nbody of three, long\n"
   :unsure)
  ;; Pasted first and cut then, as `org-refile' does.
  (strata-weave-test--is
   '((a "long\n" "long\n* One\nbody of one\n") (a "* One\nbody of one\n* Two" "* Two")
     (m "* One\nbody of one\n" "* One\nbody of one, mine\n"))
   "* One\nbody of one, mine\n* Two\nbody of two is here\n* Three\nbody of three, long\n")
  ;; Moved and renamed.
  (strata-weave-test--is
   '((a "* Two\nbody of two is here\n" "") (a "* One\n" "* Two renamed\nbody of two is here\n* One\n")
     (m "is here" "is not here"))
   "* One\nbody of one\n* Two\nbody of two is not here\n* Three\nbody of three, long\n"))

(ert-deftest strata/weave-beside ()
  "A section moved to right beside its old place is still there."
  (let* ((text "* A\nfirst of the texts\n* B\nsecond of the texts\n* C\n")
         (steps '((:pos 3 :del "A" :ins "Agent")
                  (:pos 9 :del "first of the texts\n" :ins "")
                  (:pos 9 :del "" :ins "first of the texts\n")))
         (result (strata-weave text steps '(0) :groups '((0) (1 2)))))
    (should (equal text (plist-get result :text)))))

(ert-deftest strata/weave-alike ()
  "A word like one deleted elsewhere is no moved one."
  (let* ((text "(one here)\n(two there)\n")
         (steps '((:pos 12 :del "" :ins "agent\n")
                  (:pos 2 :del "one" :ins "") (:pos 2 :del "" :ins "MyWord5")
                  (:pos 23 :del "two" :ins "") (:pos 23 :del "" :ins "MyWord11")
                  (:pos 2 :del "MyWord5" :ins "") (:pos 2 :del "" :ins "MyWord6")))
         (result (strata-weave text steps '(0) :groups '((0) (1 2 3 4 5 6)))))
    (should (equal "(MyWord6 here)\n(MyWord11 there)\n" (plist-get result :text)))))

(ert-deftest strata/weave-deleted ()
  "What one deleted oneself stays away, wherever the agent had put it."
  (strata-weave-test--is
   '((a "* One\nbody of one\n" "") (a "* Three\n" "* One\nbody of one\n* Three\n")
     (m "body of one\n" ""))
   "* One\n* Two\nbody of two is here\n* Three\nbody of three, long\n"))

(ert-deftest strata/weave-moved-since ()
  "The agent's words go from where one has moved them to."
  (strata-weave-test--is
   '((a "body of three, long" "body of three, very long indeed")
     (m "* Three\nbody of three, very long indeed\n" "")
     (m "* One\n" "* Three\nbody of three, very long indeed\n* One\n"))
   "* Three\nbody of three, long\n* One\nbody of one\n* Two\nbody of two is here\n"))

(ert-deftest strata/weave-both ()
  "Where both wrote in the same words it stays as it is, and is told."
  (strata-weave-test--is
   '((a "body of one" "agents words") (m "agents words" "mine"))
   "* One\nmine\n* Two\nbody of two is here\n* Three\nbody of three, long\n" :kept)
  (strata-weave-test--is
   '((a "body of one\n" "body of one\nagent says something\n") (m "says something" "says my something"))
   "* One\nbody of one\nagent says my something\n* Two\nbody of two is here\n* Three\nbody of three, long\n"
   :kept))

(ert-deftest strata/weave-lines ()
  "Of new lines only those stay that others wrote in, and that is told."
  (cl-flet ((is (new edits stays &optional told)
              ;; Once as whole lines, once put at the end of the line before.
              (pcase-dolist (`(,old . ,with) `(("* Two\n" . ,(concat new "\n* Two\n"))
                                               ("one\n* Two" . ,(concat "one\n" new "\n* Two"))))
                (strata-weave-test--is
                 (cons (list 'a old with) edits)
                 (concat "* One\nbody of one\n" stays
                         "* Two\nbody of two is here\n* Three\nbody of three, long\n")
                 told))))
    ;; A new heading above one: what is new begins behind its first star.
    (strata-weave-test--is
     '((a " Two" "* New\n- a\n- b\n* Two") (m "- b" "- b, mine"))
     "* One\nbody of one\n- b, mine\n* Two\nbody of two is here\n* Three\nbody of three, long\n"
     :kept)
    ;; Words added to the last, the first and one between.
    (is "L1\nL2\nL3\nL4" '((m "L4" "L4, mine")) "L4, mine\n" :kept)
    (is "L1\nL2\nL3\nL4" '((m "L1" "Lx1")) "Lx1\n" :kept)
    (is "L1\nL2\nL3\nL4" '((m "L2" "Lx2") (m "L4" "Lx4")) "Lx2\nLx4\n" :kept)
    ;; Words deleted, a whole line deleted, two lines joined, one parted.
    (is "L1\nL2 long\nL3" '((m " long" "")) "L2\n" :kept)
    (is "L1\nL2\nL3\nL4" '((m "L2\n" "")) "")
    (is "L1\nL2\nL3\nL4" '((m "L2\nL3" "L2L3")) "L2L3\n" :kept)
    (is "L1\nL2 long\nL3" '((m "L2 long" "L2\nlong")) "L2\nlong\n" :kept)))

(ert-deftest strata/weave-moved-indented ()
  "A line moved within one step, which is cut to what differs, is known.
Deleted by someone else at its new place, it does not return to the old one."
  (let* ((steps '((:pos 16 :del "# about b\n    pkg.bb\n    pkg.analyzer"
                   :ins "pkg.analyzer\n    # about b\n    pkg.bb\n    pkg.other")
                  (:pos 12 :del "    pkg.analyzer\n" :ins ""))))
    (should (equal "    pkg.aa\n    # about b\n    pkg.bb\n"
                   (plist-get (strata-weave "    pkg.aa\n    # about b\n    pkg.bb\n    pkg.analyzer\n"
                                            steps '(0) :groups '((0) (1)))
                              :text)))))

(ert-deftest strata/weave-lines-anything ()
  "New lines others changed at random: exactly the untouched ones go."
  (random "strata lines")
  (dotimes (round 300)
    ;; Each line: its text, and whether someone else had a hand in it.
    (let* ((lines (cl-loop for i below (+ 2 (random 7)) collect (list (format "new line %d here" i) nil)))
           (block (mapconcat (lambda (line) (concat (car line) "\n")) lines))
           (early (zerop (random 2)))
           (step (if early (list :pos 6 :del "" :ins (concat "\n" (substring block 0 -1)))
                   (list :pos 7 :del "" :ins block)))
           (text "above\nbelow\n") (now (strata-weave-test--apply text step)) (steps (list step)))
      (cl-flet* ((text-of (lines) (concat "above\n" (mapconcat (lambda (line) (concat (car line) "\n")) lines) "below\n"))
                 (start (n) (+ 7 (cl-loop for line in lines repeat n sum (1+ (length (car line))))))
                 (edit (pos del ins)
                   (let ((step (list :pos pos :del del :ins ins)))
                     (push step steps) (setq now (strata-weave-test--apply now step)))))
        (dotimes (i (random 5))
          (when lines
            (let* ((n (random (length lines))) (line (nth n lines)) (old (car line)))
              (pcase (random 4)
                (0 (edit (start n) (concat old "\n") "")
                   (setq lines (append (take n lines) (nthcdr (1+ n) lines))))
                (1 (let ((mine (format "my own %d" i)))
                     (edit (start n) "" (concat mine "\n"))
                     (setq lines (append (take n lines) (list (list mine t)) (nthcdr n lines)))))
                (2 (let ((at (1+ (random (1- (length old))))) (mine (format "<%d>" i)))
                     (edit (+ (start n) at) "" mine)
                     (setf (nth n lines) (list (concat (substring old 0 at) mine (substring old at)) t))))
                (3 (edit (+ (start n) 2) (substring old 2 4) "")
                   (setf (nth n lines) (list (concat (substring old 0 2) (substring old 4)) t)))))))
        (ert-info ((format "round %d: %S" round (reverse steps)))
          (should (equal now (text-of lines)))
          (should (equal (text-of (cl-remove-if-not #'cadr lines))
                         (plist-get (strata-weave text (reverse steps) '(0)
                                                  :groups (list '(0) (number-sequence 1 (1- (length steps)))))
                                    :text))))))))

(ert-deftest strata/weave-between ()
  "Text between two things that part again: its place is told to be a choice."
  (strata-weave-test--is
   '((a "* Two\nbody of two is here\n" "") (m "* Three\n" "* Mine\n* Three\n"))
   "* One\nbody of one\n* Two\nbody of two is here\n* Mine\n* Three\nbody of three, long\n" :unsure))

(ert-deftest strata/weave-nothing ()
  "Nothing taken back is the text as it is; everything is the one before."
  (let* ((text strata-weave-test--text)
         (steps (list '(:pos 1 :del "* One\n" :ins "") '(:pos 13 :del "" :ins "x\n"))))
    (should (equal (plist-get (strata-weave text steps nil) :text)
                   (cl-reduce #'strata-weave-test--apply steps :initial-value text)))
    (should (equal text (plist-get (strata-weave text steps '(0 1)) :text)))
    (should (equal "" (plist-get (strata-weave "" '((:pos 1 :del "" :ins "a")) '(0)) :text)))))

(ert-deftest strata/weave-long ()
  "In a long text only the part touched is woven; the result is the same."
  (let* ((lines (cl-loop for i below 3000 collect (format "line number %d\n" i)))
         (text (apply #'concat lines))
         (at (string-search "line number 1500\n" text))
         (steps (list (list :pos (1+ at) :del "line number 1500\n" :ins "")
                      (list :pos (+ 1 at (length "line number 1501\n")) :del "" :ins "line number 1500\n")
                      (list :pos (+ at (* 2 (length "line number 1500\n"))) :del "" :ins " mine"))))
    (cl-destructuring-bind (front . end) (strata-weave--untouched text steps)
      (should (> (+ front end) (* 0.9 (length text)))))
    (should (equal (strata-weave--all text steps '(0 1) '((0 1) (2)))
                   (strata-weave text steps '(0 1) :groups '((0 1) (2)))))
    (should (equal (string-replace "number 1500\n" "number 1500 mine\n" text)
                   (plist-get (strata-weave text steps '(0 1) :groups '((0 1) (2))) :text)))))

(ert-deftest strata/weave-anything ()
  "Sections moved and lines written at random: right, or told, and complete."
  (random "strata weave")
  (dotimes (round 60)
    (let* ((sections (cl-loop for i below 14
                              collect (format "* Section %d\nfirst line of number %d\nsecond line of number %d\n" i i i)))
           (text (apply #'concat sections)) (now text) steps back groups)
      (cl-flet ((do-step (step) (push step steps) (setq now (strata-weave-test--apply now step))))
        (dotimes (_ 5)
          (let* ((section (nth (random 14) sections)) (at (string-search section now)))
            (when at
              (do-step (list :pos (1+ at) :del section :ins ""))
              (do-step (list :pos (1+ (string-search (nth (random 13) (remove section sections)) now))
                             :del "" :ins section)))))
        (setq back (number-sequence 0 (1- (length steps))))
        (let ((want text))
          (dotimes (i 8)
            (let* ((line (format "%s line of number %d" (if (zerop (random 2)) "first" "second") (random 14)))
                   (end (length line)) (mine (format " mine%d" i)))
              (do-step (list :pos (+ 1 end (string-search (concat line (if (string-search (concat line "\n") now) "\n" " ")) now))
                             :del "" :ins mine))
              (setq want (strata-weave-test--apply
                          want (list :pos (+ 1 end (string-search (concat line (if (string-search (concat line "\n") want) "\n" " ")) want))
                                     :del "" :ins mine)))))
          (setq groups (list back (number-sequence (length back) (1- (length steps)))))
          (let ((result (strata-weave text (reverse steps) back :groups groups)))
            (ert-info ((format "round %d" round))
              (should (equal now (plist-get result :now)))
              (should (equal want (plist-get result :text)))
              (should-not (plist-get result :kept))
              (should-not (plist-get result :unsure)))))))))

(provide 'strata-weave-test)
;;; strata-weave-test.el ends here
