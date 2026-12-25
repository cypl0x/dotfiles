;;; horizon-fsrs.el --- When to see a thing again: FSRS-6 -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; The scheduler of Horizon's review: the Free Spaced Repetition Scheduler,
;; version 6, with its published default weights.  A memory has a stability
;; (days until the chance to recall it falls to 90 %) and a difficulty (1 to
;; 10).  Each answer, graded 1 (again), 2 (hard), 3 (good) or 4 (easy), moves
;; both, and the next date is the day the chance to recall falls to
;; `horizon-fsrs-retention'.
;;
;; Everything here is arithmetic on plain values: no clock is read, no file
;; touched.  A card is a plist (:s STABILITY :d DIFFICULTY :last SECONDS :due
;; SECONDS :reps N :lapses N).

;;; Code:

(require 'cl-lib)

(defgroup horizon nil
  "Lessons, practice and review inside Emacs."
  :group 'applications
  :prefix "horizon-")

(defcustom horizon-fsrs-retention 0.9
  "The chance to recall a thing at which it is shown again, 0.7 to 0.97."
  :type 'number)

(defcustom horizon-fsrs-maximum-interval 36500
  "The longest time between two reviews of one thing, in days."
  :type 'natnum)

(defconst horizon-fsrs-weights
  [0.2172 1.1771 3.2602 16.1507 7.0114 0.5700 2.0966 0.0069 1.5261 0.1120 1.0178
   1.8490 0.1133 0.3127 2.2934 0.2191 3.0004 0.7536 0.3332 0.1437 0.2000]
  "The default weights of FSRS-6, w0 to w20.")

(defconst horizon-fsrs--day 86400.0)

(defun horizon-fsrs--w (i) (aref horizon-fsrs-weights i))

(defun horizon-fsrs--factor ()
  "The factor that makes the chance to recall 90 % after one stability."
  (- (expt 0.9 (/ -1.0 (horizon-fsrs--w 20))) 1))

(defun horizon-fsrs-recall (days stability)
  "The chance to recall after DAYS a memory of STABILITY days."
  (if (<= stability 0) 0.0
    (expt (+ 1 (* (horizon-fsrs--factor) (/ (max 0.0 (float days)) stability)))
          (- (horizon-fsrs--w 20)))))

(defun horizon-fsrs-interval (stability &optional retention)
  "Days until a memory of STABILITY days is recalled with chance RETENTION."
  (let* ((r (or retention horizon-fsrs-retention))
         (days (* (/ stability (horizon-fsrs--factor))
                  (- (expt r (/ -1.0 (horizon-fsrs--w 20))) 1))))
    (min (float horizon-fsrs-maximum-interval) (max 1.0 (fround days)))))

(defun horizon-fsrs--clamp-d (d) (min 10.0 (max 1.0 d)))

(defun horizon-fsrs--d0 (grade)
  (+ (- (horizon-fsrs--w 4) (exp (* (horizon-fsrs--w 5) (1- grade)))) 1))

(defun horizon-fsrs--next-d (d grade)
  (let* ((delta (* (- (horizon-fsrs--w 6)) (- grade 3)))
         (damped (+ d (* delta (/ (- 10 d) 9.0)))))
    (horizon-fsrs--clamp-d (+ (* (horizon-fsrs--w 7) (horizon-fsrs--d0 4))
                              (* (- 1 (horizon-fsrs--w 7)) damped)))))

(defun horizon-fsrs--recalled-s (d s r grade)
  (* s (+ 1 (* (exp (horizon-fsrs--w 8)) (- 11 d) (expt s (- (horizon-fsrs--w 9)))
               (- (exp (* (horizon-fsrs--w 10) (- 1 r))) 1)
               (if (= grade 2) (horizon-fsrs--w 15) 1)
               (if (= grade 4) (horizon-fsrs--w 16) 1)))))

(defun horizon-fsrs--forgotten-s (d s r)
  (min s (* (horizon-fsrs--w 11) (expt d (- (horizon-fsrs--w 12)))
            (- (expt (1+ s) (horizon-fsrs--w 13)) 1)
            (exp (* (horizon-fsrs--w 14) (- 1 r))))))

(defun horizon-fsrs--same-day-s (s grade)
  (let ((new (* s (exp (* (horizon-fsrs--w 17) (+ (- grade 3) (horizon-fsrs--w 18))))
                (expt s (- (horizon-fsrs--w 19))))))
    (if (>= grade 3) (max s new) new)))

(defun horizon-fsrs-review (card grade now)
  "CARD after an answer of GRADE (1 to 4) at NOW, seconds; a new plist.
CARD nil is a thing never seen.  An answer of 1 is due again in ten
minutes; every other on the day the chance to recall has fallen to
`horizon-fsrs-retention'."
  (let* ((grade (min 4 (max 1 grade)))
         (s (plist-get card :s)) (d (plist-get card :d))
         (last (plist-get card :last))
         (days (if last (/ (max 0.0 (- now last)) horizon-fsrs--day) 0.0))
         (new-s (cond ((null s) (horizon-fsrs--w (1- grade)))
                      ((< days 1) (horizon-fsrs--same-day-s s grade))
                      ((= grade 1)
                       (horizon-fsrs--forgotten-s d s (horizon-fsrs-recall days s)))
                      (t (horizon-fsrs--recalled-s d s (horizon-fsrs-recall days s) grade))))
         (new-s (max 0.01 new-s))
         (new-d (if d (horizon-fsrs--next-d d grade)
                  (horizon-fsrs--clamp-d (horizon-fsrs--d0 grade)))))
    (list :s new-s :d new-d :last now
          :due (if (= grade 1) (+ now 600)
                 (+ now (* horizon-fsrs--day (horizon-fsrs-interval new-s))))
          :reps (1+ (or (plist-get card :reps) 0))
          :lapses (+ (or (plist-get card :lapses) 0)
                     (if (and s (= grade 1)) 1 0)))))

(defun horizon-fsrs-due-p (card now)
  "Non-nil when CARD is to be seen at NOW."
  (<= (or (plist-get card :due) 0) now))

(defun horizon-fsrs-tier (card)
  "How settled CARD is, as a symbol: by the days its memory holds."
  (let ((s (or (plist-get card :s) 0)))
    (cond ((< s 1) 'fresh) ((< s 7) 'sprouting) ((< s 30) 'rooted)
          ((< s 180) 'seasoned) (t 'evergreen))))

(provide 'horizon-fsrs)
;;; horizon-fsrs.el ends here
