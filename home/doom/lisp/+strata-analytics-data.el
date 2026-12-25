;;; lisp/+strata-analytics-data.el --- Figures from strata's record -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; For `+strata/analytics' (+strata-analytics.el) and the overview.  Runs in an
;; Emacs of its own, so the one in use never waits:
;;
;;   emacs -Q --batch -l +strata-analytics-data.el \
;;         --eval SETTINGS -f +strata-analytics-batch
;;
;; It reads strata's database, never writes it, and takes lengths and places
;; from it, not text.  From these alone each document is played again as a row
;; of pieces, each with the author it is by.  So it is exact how much of what
;; an author wrote is still there, and who removed whose.
;;
;; It prints one plist, see `+strata-analytics-read'.

;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar +strata-analytics-most 40000
  "So many of the newest edits of one document are played, no more.")
(defvar +strata-analytics-pauses '((user . 60) (agent . 240) (nil . 60))
  "After how many seconds without an edit an author's turn has ended.")

(defun +strata-analytics-key (who)
  "The author WHO, a plist of the record, as a key: (KIND . NAME).
Agents are told apart by their model, not by their conversation."
  (pcase (plist-get who :author)
    ('agent (cons 'agent (or (plist-get who :model) "an agent")))
    ('user '(user . "you"))
    ('program (cons 'program (or (plist-get who :name) "a program")))
    ('disk '(disk . "changed on disk"))
    (_ '(unknown . "unknown"))))

;;;; Whose text is where

;; A document is a list of pieces (OWNER . LENGTH) after a head that is not one
;; of them.  What was there before the record began is of the owner `before',
;; and as long as need be.

(defun +strata-analytics-edit (pieces pos gone new owner)
  "In PIECES take GONE characters away at POS and put NEW by OWNER there.
POS counts from 1.  Changes PIECES; returns whose text went, as a list of
(OWNER . LENGTH)."
  (let ((cell pieces) (left (1- pos)) lost)
    (while (and (cdr cell) (>= left (cdadr cell)) (> left 0))
      (cl-decf left (cdadr cell))
      (setq cell (cdr cell)))
    (cond ((and (> left 0) (cdr cell))
           ;; Within a piece: cut it in two.
           (let ((piece (cadr cell)))
             (setcdr cell (cons (cons (car piece) left) (cons (cons (car piece) (- (cdr piece) left)) (cddr cell))))
             (setq cell (cdr cell))))
          ((> left 0)
           (setcdr cell (list (cons 'before left)))
           (setq cell (cdr cell))))
    (while (> gone 0)
      (let* ((piece (or (cadr cell) (cons 'before gone))) (n (min gone (cdr piece))))
        (cl-incf (alist-get (car piece) lost 0 nil #'equal) n)
        (cl-decf gone n)
        (when (cdr cell)
          (if (= n (cdr piece)) (setcdr cell (cddr cell)) (setcdr piece (- (cdr piece) n))))))
    (when (> new 0)
      (if (and (not (eq cell pieces)) (equal owner (caar cell))) (setcdr (car cell) (+ new (cdar cell)))
        (setcdr cell (cons (cons owner new) (cdr cell)))))
    lost))

;;;; Reading

(defun +strata-analytics--bucket (time hourly)
  "The hour, if HOURLY, or else the day of TIME, in seconds."
  (let ((parts (decode-time time)))
    (float-time (encode-time (list 0 0 (if hourly (nth 2 parts) 0) (nth 3 parts) (nth 4 parts) (nth 5 parts) nil -1 nil)))))

(defun +strata-analytics-count (rows who names from)
  "Work the figures out of ROWS, the edits, by document and in their order.
Each is (DOC SEQ TIME KIND POS GONE NEW NUMBER).  WHO is a table of number to
plist, NAMES one of document to its name.  What was before FROM, in
milliseconds, is played but not counted.  Return a plist."
  (let* ((authors nil) (matrix nil) (documents nil) (commands nil) (stream (make-hash-table :test 'equal)) (stamps nil)
         (rhythm-user (make-vector 168 0)) (rhythm-agent (make-vector 168 0)) (sizes (list (make-vector 9 0) (make-vector 9 0)))
         (edits 0) (written 0) (removed 0) (taken 0) (turns 0) (first nil) (last nil) (hourly nil) (largest nil)
         (open (make-hash-table :test 'equal)) (doc nil) (pieces nil))
    (dolist (row rows) (when (>= (nth 2 row) from) (setq first (min (or first (nth 2 row)) (nth 2 row)) last (max (or last 0) (nth 2 row)))))
    (setq hourly (and first (< (- last first) (* 3 86400000))))
    (cl-labels ((author (key) (or (assoc key authors) (car (push (list key :edits 0 :written 0 :removed 0 :kept 0 :reworked 0 :own 0 :turns 0 :taken 0) authors))))
                (add (entry field n) (cl-incf (plist-get (cdr entry) field) n))
                (document (id) (or (assoc id documents) (car (push (list id :user 0 :agent 0 :other 0 :removed 0 :edits 0 :last 0) documents))))
                (close-turn (key turn)
                  (when (eq (car key) 'agent) (push (list (cdr turn) key (car turn) doc) largest))
                  (let ((n (min 8 (floor (log (max 1 (cdr turn)) 4)))))
                    (when (memq (car key) '(user agent)) (cl-incf (aref (nth (if (eq (car key) 'user) 0 1) sizes) n)))))
                (close-document ()
                  (maphash (lambda (key turn) (close-turn key turn)) open) (clrhash open)
                  (dolist (piece (cdr pieces)) (when (consp (car piece)) (add (author (car piece)) :kept (cdr piece))))))
      (pcase-dolist (`(,id ,_seq ,time ,kind ,pos ,gone ,new ,number) rows)
        (unless (equal id doc) (close-document) (setq doc id pieces (list 'head)))
        (if (member kind '("base" "goto")) (setq pieces (list 'head))
          (when pos
            (let* ((plist (gethash number who)) (key (+strata-analytics-key plist)) (counts (>= time from))
                   ;; What was put in before the range is nobody's of it.
                   (lost (+strata-analytics-edit pieces pos gone new (if counts key 'before))))
              (when counts
                (let* ((entry (author key)) (seconds (/ time 1000)) (parts (decode-time seconds)) (turn (gethash key open))
                       (slot (+ (* 24 (mod (+ 6 (nth 6 parts)) 7)) (nth 2 parts))) (chars (+ gone new)) (paper (document id)))
                  (cl-incf edits) (cl-incf written new) (cl-incf removed gone)
                  (add entry :edits 1) (add entry :written new) (add entry :removed gone)
                  (when (plist-get plist :takes) (cl-incf taken) (add entry :taken 1))
                  (pcase-dolist (`(,owner . ,n) lost)
                    (when (consp owner)
                      (add (author owner) (if (equal owner key) :own :reworked) n)
                      (cl-incf (alist-get (cons key owner) matrix 0 nil #'equal) n)))
                  (add paper (pcase (car key) ('user :user) ('agent :agent) (_ :other)) new)
                  (add paper :removed gone) (add paper :edits 1) (setf (plist-get (cdr paper) :last) (max time (plist-get (cdr paper) :last)))
                  (pcase (car key)
                    ('user (cl-incf (aref rhythm-user slot))) ('agent (cl-incf (aref rhythm-agent slot))))
                  (let ((at (+strata-analytics--bucket seconds hourly)))
                    (cl-pushnew at stamps)
                    (cl-incf (gethash (cons at key) stream 0) chars))
                  (when-let* ((command (or (plist-get plist :command) (plist-get plist :from))))
                    (cl-incf (alist-get (cons (format "%s" command) (car key)) commands 0 nil #'equal)))
                  (if (and turn (<= (- time (car turn)) (* 1000 (alist-get (car key) +strata-analytics-pauses (alist-get nil +strata-analytics-pauses)))))
                      (setcdr turn (+ chars (cdr turn)))
                    (when turn (close-turn key turn))
                    (setq turn (cons time chars))
                    (cl-incf turns) (add entry :turns 1)
                    (puthash key turn open))
                  (setcar turn time)))))))
      (close-document))
    (list :from first :to last :hourly hourly :edits edits :written written :removed removed :taken taken :turns turns
          :authors (sort authors (lambda (a b) (> (plist-get (cdr a) :written) (plist-get (cdr b) :written))))
          :matrix (mapcar (lambda (cell) (list (caar cell) (cdar cell) (cdr cell))) matrix)
          :stream (mapcar (lambda (at)
                            (cons at (cl-loop for entry in authors for n = (gethash (cons at (car entry)) stream) when n collect (cons (car entry) n))))
                          (sort stamps #'<))
          :rhythm (list rhythm-user rhythm-agent) :sizes sizes
          :commands (seq-take (sort (mapcar (lambda (cell) (list (caar cell) (cdar cell) (cdr cell))) commands) (lambda (a b) (> (nth 2 a) (nth 2 b)))) 12)
          :count (length documents)
          :largest (mapcar (pcase-lambda (`(,chars ,key ,time ,id)) (list chars key time (gethash id names)))
                           (seq-take (sort largest (lambda (a b) (> (car a) (car b)))) 5))
          :documents (mapcar (lambda (entry) (append (list (gethash (car entry) names)) (cdr entry)))
                             (seq-take (sort documents (lambda (a b) (> (plist-get (cdr a) :edits) (plist-get (cdr b) :edits)))) 14)))))

(defun +strata-analytics-read (file days &optional under)
  "The figures of the last DAYS (nil: all) from the database FILE.
UNDER, a file or a directory, limits them to what is there.  A plist, see
`+strata-analytics-count'; :names are (NAME . FILE) of a document, :bytes is
how large the record is."
  (let ((db (sqlite-open file)) (who (make-hash-table)) (names (make-hash-table)) rows
        (from (if days (truncate (* 1000 (- (float-time) (* 86400.0 days)))) 0)))
    (unwind-protect
        (progn
          (sqlite-select db "PRAGMA busy_timeout=2000")
          (sqlite-select db "PRAGMA query_only=1")
          (pcase-dolist (`(,id ,data) (sqlite-select db "SELECT id, data FROM who"))
            (puthash id (car (read-from-string data)) who))
          (pcase-dolist (`(,id ,name ,path) (sqlite-select db "SELECT id, name, file FROM doc"))
            (when (or (null under) (equal under path) (and path (directory-name-p under) (string-prefix-p under path)))
              (puthash id (cons name path) names)))
          (maphash (lambda (id _)
                     ;; The last text known as a whole before the range, or the oldest step played.
                     (let* ((top (caar (sqlite-select db "SELECT max(seq) FROM step WHERE doc = ? AND time >= ?" (list id from)))))
                       (when top
                         (let ((begin (or (caar (sqlite-select db "SELECT max(seq) FROM step WHERE doc = ? AND time < ? AND kind IN ('base','goto')" (list id from))) 0)))
                           (setq rows (nconc (sqlite-select db "SELECT doc, seq, time, kind, pos, coalesce(length(del), 0), coalesce(length(ins), 0), who FROM step WHERE doc = ? AND seq >= ? ORDER BY seq"
                                                            (list id (max begin (- top +strata-analytics-most))))
                                             rows))))))
                   names)
          (append (+strata-analytics-count rows who names from)
                  (list :bytes (file-attribute-size (file-attributes file))
                        :since (caar (sqlite-select db "SELECT min(time) FROM step"))
                        :days days :under under)
                  (+strata-analytics--stat db from)))
      (sqlite-close db))))

(defun +strata-analytics--stat (db from)
  "What the recorder noted about itself in DB since FROM: a plist.
:worst is the longest it took to record one edit, in seconds, :stores what
each store took in all, as (NAME WRITES SECONDS)."
  (condition-case nil
      (let (worst stores)
        (pcase-dolist (`(,data) (sqlite-select db "SELECT data FROM stat WHERE time >= ? ORDER BY time" (list from)))
          (let ((plist (car (read-from-string data))))
            ;; Without :own the time is from before an edit to after it, with
            ;; all that others did between: no measure of the recorder.
            (when (plist-get plist :own)
              (setq worst (max (or worst 0) (or (plist-get plist :worst) 0))))
            (pcase-dolist (`(,name ,writes ,seconds) (plist-get plist :stores))
              (let ((cell (or (assq name stores) (car (push (list name 0 0.0) stores)))))
                (cl-incf (nth 1 cell) writes) (cl-incf (nth 2 cell) seconds)))))
        (list :worst worst :stores (nreverse stores)))
    ;; A record without such notes is still a record.
    (error nil)))

;;;; What stands out

(defvar +strata-analytics-limits '(:unknown 1.0 :bytes-a-day 5e6 :write 0.05)
  "What the record is held to: per cent of edits without an author, bytes a
day, seconds to record one edit.")

(defun +strata-analytics--n (n)
  "N with commas between the thousands."
  (let ((s (number-to-string (round n))))
    (while (string-match "\\`\\(-?[0-9]+\\)\\([0-9]\\{3\\}\\)" s)
      (setq s (replace-match "\\1,\\2" nil nil s)))
    s))

(defun +strata-analytics--when (ms)
  "The time MS, in milliseconds, as a day and an hour."
  (let ((system-time-locale "C")) (format-time-string "%a %-d %b %H:%M" (/ ms 1000))))

(defun +strata-analytics-suggestions (data)
  "What the figures DATA say should be looked at, as suggestions.
Plists as +analytics-suggest.el reads them; :do is a function, or nil."
  (let* ((edits (max 1 (plist-get data :edits))) (authors (plist-get data :authors)) (matrix (plist-get data :matrix)) out)
    (cl-flet ((add (id impact title does do &rest why)
                (push (list :id id :impact (round (max 1 (min 100 impact))) :title title :does (and do does) :do do :why (delq nil why)) out))
              (open (place &optional timeline)
                (and (cdr place)
                     (lambda ()
                       (find-file-other-window (cdr place))
                       (when (and timeline (fboundp 'strata-timeline)) (call-interactively 'strata-timeline))))))
      ;; Edits nobody is named for.
      (when-let* ((unknown (cdr (assoc '(unknown . "unknown") authors)))
                  (share (/ (* 100.0 (plist-get unknown :edits)) edits))
                  ((> share (plist-get +strata-analytics-limits :unknown))))
        (add "unknown" (+ 50 (* 3 share))
             (format "Find out who made %.0f %% of the edits: no author is known for them" share)
             "play the record back" (and (fboundp '+strata/check) (lambda () (call-interactively '+strata/check)))
             (format "%s of %s edits, with %s characters written, have no author; at most %.0f %% should."
                     (+strata-analytics--n (plist-get unknown :edits)) (+strata-analytics--n edits)
                     (+strata-analytics--n (plist-get unknown :written)) (plist-get +strata-analytics-limits :unknown))
             "An edit has no author when a program changed the buffer without saying who it is, or the file changed behind Emacs."))
      ;; An agent whose text did not last.
      (pcase-dolist (`(,key . ,plist) authors)
        (let ((written (plist-get plist :written)) (reworked (plist-get plist :reworked)))
          (when (and (eq (car key) 'agent) (>= written 400) (>= (* 100 reworked) (* 15 written)))
            (let* ((by (sort (cl-loop for (remover owner n) in matrix
                                      when (and (equal owner key) (not (equal remover key))) collect (cons (cdr remover) n))
                             (lambda (a b) (> (cdr a) (cdr b)))))
                   (share (/ (* 100.0 reworked) written)))
              (add (format "reworked:%s" (cdr key)) (+ 25 (* 0.8 share))
                   (format "%s: %.0f %% of what it wrote was written over by someone else" (cdr key) share)
                   nil nil
                   (format "%s of the %s characters it wrote in %d turn%s were removed again, most by %s."
                           (+strata-analytics--n reworked) (+strata-analytics--n written) (plist-get plist :turns)
                           (if (= 1 (plist-get plist :turns)) "" "s")
                           (mapconcat (lambda (b) (format "%s (%s)" (car b) (+strata-analytics--n (cdr b)))) (seq-take by 2) " and "))
                   "A narrower task, or the text it should keep to, may save the second round.")))))
      ;; Your text that agents removed.
      (when-let* ((by (sort (cl-loop for (remover owner n) in matrix
                                     when (and (eq (car remover) 'agent) (equal owner '(user . "you"))) collect (cons (cdr remover) n))
                            (lambda (a b) (> (cdr a) (cdr b)))))
                  (sum (apply #'+ (mapcar #'cdr by))) ((>= sum 200)))
        (add "yours-removed" (+ 20 (* 8 (log (/ sum 200.0) 2)))
             (format "Agents removed %s characters you had written" (+strata-analytics--n sum))
             nil nil
             (concat (mapconcat (lambda (b) (format "%s: %s" (car b) (+strata-analytics--n (cdr b)))) by ", ")
                     ".  The timeline of a document (SPC v v) shows each such turn and takes it back.")))
      ;; The largest turn of an agent.
      (pcase (car (plist-get data :largest))
        ((and `(,chars ,key ,time ,place) (guard (>= chars 4000)))
         (add (format "largest:%s:%s" (cdr key) time) (+ 22 (* 5 (log (/ chars 4000.0) 2)))
              (format "Look at the largest turn of an agent: %s characters in %s" (+strata-analytics--n chars) (or (car place) "a document"))
              "its timeline" (open place t)
              (format "By %s, %s." (cdr key) (+strata-analytics--when time)))))
      ;; Documents that only agents wrote.
      (pcase-dolist (`(,place . ,plist) (plist-get data :documents))
        (when (and (>= (plist-get plist :agent) 2000) (zerop (plist-get plist :user)))
          (add (format "agents-only:%s" (or (cdr place) (car place))) (min 45 (+ 25 (/ (plist-get plist :agent) 2000.0)))
               (format "%s: agents wrote %s characters, you changed none" (car place) (+strata-analytics--n (plist-get plist :agent)))
               "the document" (open place)
               (format "In %s edit%s, the last %s.  Nothing says that you read it."
                       (+strata-analytics--n (plist-get plist :edits)) (if (= 1 (plist-get plist :edits)) "" "s")
                       (+strata-analytics--when (plist-get plist :last))))))
      ;; The record itself.
      (when-let* ((since (plist-get data :since)) (bytes (plist-get data :bytes))
                  (a-day (/ bytes (max 1.0 (/ (- (* 1000 (float-time)) since) 86400000.0))))
                  ((> a-day (plist-get +strata-analytics-limits :bytes-a-day))))
        (add "record-size" 70
             (format "The record grows by %.1f MB a day" (/ a-day 1e6)) nil nil
             (format "It is %.1f MB now; %.0f MB a day is what it was meant to stay under."
                     (/ bytes 1e6) (/ (plist-get +strata-analytics-limits :bytes-a-day) 1e6))))
      (when-let* ((worst (plist-get data :worst)) ((> worst (plist-get +strata-analytics-limits :write))))
        (add "slow-write" (+ 35 (* 20 (log (/ worst (plist-get +strata-analytics-limits :write)) 10)))
             (format "Recording one edit took %.2f s" worst) nil nil
             (format "None should take more than %.2f s: you wait that long.  The stores in all: %s."
                     (plist-get +strata-analytics-limits :write)
                     (mapconcat (pcase-lambda (`(,name ,writes ,seconds)) (format "%s %s writes in %.2f s" name (+strata-analytics--n writes) seconds))
                                (plist-get data :stores) ", ")))))
    out))

(defvar +strata-analytics-request nil "What the batch Emacs is to read: (FILE DAYS UNDER).")

(defun +strata-analytics-batch ()
  "Print the figures `+strata-analytics-request' asks for."
  (let ((print-length nil) (print-level nil) (print-escape-newlines t) (print-circle nil))
    (prin1 (condition-case err (apply #'+strata-analytics-read +strata-analytics-request)
             (error (list :error (error-message-string err)))))
    (terpri)))

(provide '+strata-analytics-data)
;;; +strata-analytics-data.el ends here
