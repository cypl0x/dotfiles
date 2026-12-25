;;; strata-line.el --- Who wrote a line, and what it was before -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; The story of one line, read out of the record.  From the text as it is the
;; steps are gone back one by one.  Each says where it changed how much, so
;; most of them only move the line up or down: that is arithmetic, and the
;; text of a step is fetched only when it touched the line.  Nothing has to be
;; kept up to date for this while one types.
;;
;; A line that was put in as a whole may have been taken out elsewhere just
;; before (moved, refiled, killed and yanked, undone): then its story goes on
;; there, in another document as well.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'strata-store)
(require 'strata-record)
(require 'strata-turn)

(defcustom strata-line-most 40000
  "How many steps are gone back at most to find who wrote a line."
  :type 'natnum :group 'strata)

(defcustom strata-line-move-seconds 900
  "Text put in this long after it was taken out elsewhere counts as moved."
  :type 'natnum :group 'strata)

(defconst strata-line--piece 4000 "How many steps are fetched at once.")

;;;; The steps, without their text

(cl-defstruct (strata-line--steps (:constructor strata-line--steps-make) (:copier nil))
  "The steps of a document, newest first."
  rows last                             ; the list and its last cons
  (newest 0) whole)                     ; WHOLE: nothing older is left to fetch

(defvar strata-line--known (make-hash-table) "Document to its `strata-line--steps'.")

(defun strata-line--fetch (store doc where &rest values)
  "The steps of DOC in STORE for which WHERE holds with VALUES, newest first.
Each is (SEQ TIME KIND POS DELETED INSERTED WHO FIRST LAST REF): two
lengths, and whether what was deleted begins and ends with a newline."
  (sqlite-select
   (strata-store-handle store)
   (format "SELECT seq, time, kind, pos, length(del), length(ins), who, substr(del, 1, 1) = char(10), substr(del, -1) = char(10), ref, typeof(del) = 'blob' OR typeof(ins) = 'blob' FROM step WHERE doc = ? AND kind NOT IN ('mark', 'close') AND %s ORDER BY seq DESC LIMIT %d"
           where strata-line--piece)
   (cons doc values)))

(defun strata-line--mend (store doc rows)
  "ROWS of DOC in STORE, with the lengths right where the text is an odd one.
The database counts bytes there."
  (dolist (row rows rows)
    (when (eql 1 (nth 10 row))
      (let ((step (car (strata-store-steps store doc (car row) (car row)))))
        (setf (nth 4 row) (length (plist-get step :del))
              (nth 5 row) (length (plist-get step :ins))
              (nth 7 row) (if (string-prefix-p "\n" (plist-get step :del)) 1 0)
              (nth 8 row) (if (string-suffix-p "\n" (plist-get step :del)) 1 0))))))

(defun strata-line--steps (store doc)
  "The steps of DOC in STORE, with those that were added since the last time."
  (let ((known (gethash doc strata-line--known)))
    (unless known
      (setq known (strata-line--steps-make))
      (puthash doc known strata-line--known))
    (let* ((new (strata-line--mend store doc (strata-line--fetch store doc "seq > ?" (strata-line--steps-newest known))))
           (full (= (length new) strata-line--piece)))
      (when new
        (if (or full (null (strata-line--steps-rows known)))
            ;; There may be more between these and those known: begin anew.
            (setf (strata-line--steps-rows known) new
                  (strata-line--steps-last known) (last new)
                  (strata-line--steps-whole known) (not full))
          (setcdr (last new) (strata-line--steps-rows known))
          (setf (strata-line--steps-rows known) new))
        (setf (strata-line--steps-newest known) (caar new))))
    known))

(defun strata-line--older (store doc known)
  "Fetch older steps of DOC in STORE into KNOWN; the first of them, or nil."
  (unless (strata-line--steps-whole known)
    (let* ((last (strata-line--steps-last known))
           (rows (strata-line--mend store doc (strata-line--fetch store doc "seq < ?" (caar last)))))
      (when (< (length rows) strata-line--piece) (setf (strata-line--steps-whole known) t))
      (when rows
        (setcdr last rows)
        (setf (strata-line--steps-last known) (last rows))
        rows))))

;;;; Back through the steps

(defun strata-line--alike (a b)
  "How much of the lines A and B is the same at their ends, 0 to 1."
  (let* ((most (max (length a) (length b))) (least (min (length a) (length b)))
         (same (compare-strings a nil nil b nil nil))
         (start (if (eq same t) least (1- (abs same)))) (end 0))
    (while (and (< (+ start end) least)
                (eq (aref a (- (length a) end 1)) (aref b (- (length b) end 1))))
      (cl-incf end))
    (if (zerop most) 1.0 (/ (+ start end) (float most)))))

(defun strata-line--counterpart (line ins at del)
  "Which line of DEL became LINE, that stands at offset AT in INS: (FROM . TO).
Nil if none did."
  (let* ((lines (split-string del "\n")) (n (cl-count ?\n ins :end at))
         (same-count (= (length lines) (1+ (cl-count ?\n ins))))
         (offset 0) (best 0.0) found)
    (cl-loop for old in lines for i from 0 below 400 do
             (let ((alike (if (string-blank-p old) 0.0
                            (+ (strata-line--alike old line) (if (and same-count (= i n)) 0.2 0.0)))))
               (when (and (>= alike 0.5) (> alike best))
                 (setq best alike found (cons offset (+ offset (length old)))))
               (cl-incf offset (1+ (length old)))))
    found))

(defun strata-line--origin (store doc row line)
  "Where LINE was taken out before step ROW of DOC put it in, as STORE has it.
\(DOC SEQ POS), the place within the text before that step; or nil."
  (when (>= (length (replace-regexp-in-string "[^[:alnum:]]" "" line)) 6)
    (pcase-let* ((`(,seq ,time ,kind . ,_) row)
                 (`(,from ,back ,pos ,del)
                  (car (sqlite-select
                        (strata-store-handle store)
                        (concat "SELECT doc, seq, pos, del FROM step WHERE time BETWEEN ? AND ? AND instr(del, ?) > 0 "
                                "AND NOT (doc = ? AND seq >= ?) "
                                (if (equal kind "undo") (format "AND doc = %d " doc) "")
                                "ORDER BY time DESC, seq DESC LIMIT 1")
                        (list (- time (* 1000 strata-line-move-seconds)) time line doc seq)))))
      (when-let* ((del (and from (strata-store--text del)))
                  ;; The whole line, not a part of a longer one.
                  ((string-match (concat "\\(?:\\`\\|\n\\)\\(" (regexp-quote line) "\\)\\(?:\n\\|\\'\\)") del)))
        (list from back (+ pos (match-beginning 1)))))))

(defvar strata-line--texts nil "Texts before the record began anew: ((DOC . SEQ) . TEXT), newest first.")

(defun strata-line--across (store doc seq line beg)
  "Where LINE, at BEG after step SEQ of DOC, stood before that step, or nil.
The step put the whole text of STORE in place anew.  The same line that is
nearest counts."
  (let* ((key (cons doc seq)) (known (assoc key strata-line--texts)))
    (unless known
      (setq known (cons key (concat "\n" (strata-text-at store doc (1- seq)) "\n"))
            strata-line--texts (cons known (seq-take strata-line--texts 3))))
    (let ((wanted (concat "\n" line "\n")) (at 0) (tries 0) best)
      (while (and (< (cl-incf tries) 200) (setq at (string-search wanted (cdr known) at)))
        ;; The newline put before the text makes an offset a position.
        (cl-incf at)
        (when (or (null best) (< (abs (- at beg)) (abs (- best beg)))) (setq best at)))
      best)))

(defun strata-line-story (store doc seq line beg &optional first)
  "The story of LINE, that begins at BEG in DOC after step SEQ, out of STORE.
Return (END . TOUCHES).  TOUCHES are the steps that changed the line,
newest first, each a plist:
  :doc :seq :time :kind :number  the step and the number of its author
  :after :before                 the line after it and before; no :before
                                 where the step made the line
  :moved                         it only moved the line; from which document
END is `born' where the first of them made the line, `base' where the line
is older than the record, `more' where the search was given up.
FIRST non-nil: stop at the first step that did more than move the line."
  (let* ((known (strata-line--steps store doc)) (rows (strata-line--steps-rows known))
         (b beg) (e (+ beg (length line))) (left strata-line-most) (hops 0)
         touches end)
    (cl-flet ((next () (setq rows (or (cdr rows) (strata-line--older store doc known))))
              (touch (row before &rest more)
                ;; Where an undo made the line what it was before this step, all
                ;; between the two came to nothing.
                (if-let* ((undo (and before (cl-find-if (lambda (touch) (and (eq 'undo (plist-get touch :kind))
                                                                             (equal before (plist-get touch :after))))
                                                        touches :from-end t))))
                    (setq touches (cdr (memq undo touches)))
                  (push (append (list :doc doc :seq (car row) :time (nth 1 row) :kind (intern (nth 2 row))
                                      :number (nth 6 row) :after line :before before)
                                more)
                        touches))))
      (while (and rows (> (caar rows) seq)) (next))
      (while (not end)
        (pcase (car rows)
          ('nil (setq end 'base))
          ((guard (< (cl-decf left) 0)) (setq end 'more))
          (`(,_ ,_ "goto" . ,rest)
           (let ((ref (nth 6 rest)))
             (if (null ref) (setq end 'base)
               (while (and rows (> (caar rows) ref)) (next)))))
          (`(,at ,_ ,_ ,_ nil . ,_)      ; the whole text begins here
           (let ((row (car rows)) place)
             (cond ((not (next)) (setq end 'base))
                   ((setq place (strata-line--across store doc at line b))
                    (setq b place e (+ place (length line))))
                   (t (touch row nil) (setq end 'base)))))
          ((and row `(,at ,_ ,kind ,pos ,gone ,new ,_ ,first-newline ,last-newline . ,_))
           (let* ((stop (+ pos new)) (over (< (max b pos) (min e stop)))
                  (hit (or over
                           (and (> gone 0)
                                (or (and (< b pos) (< stop e))
                                    (and (= stop b) (not (eql 1 last-newline)))
                                    (and (= pos e) (not (eql 1 first-newline))))))))
             (if (not hit)
                 (progn
                   (cond ((>= b stop) (cl-incf b (- gone new)) (cl-incf e (- gone new))))
                   (next))
               (let* ((step (car (strata-store-steps store doc at at)))
                      (del (plist-get step :del)) (ins (plist-get step :ins)))
                 (if (and over (<= pos b) (<= e stop))
                     ;; The whole line was put in.
                     (if-let* ((part (and (> gone 0) (strata-line--counterpart line ins (- b pos) del))))
                         (let ((before (substring del (car part) (cdr part))))
                           ;; An undo that brings back what was there is no edit of the line.
                           (unless (equal before line) (touch row before))
                           (setq b (+ pos (car part)) e (+ pos (cdr part)) line before)
                           (next))
                       (if-let* ((origin (and (< (cl-incf hops) 6) (strata-line--origin store doc row line))))
                           (pcase-let ((`(,from ,back ,place) origin))
                             (unless (equal kind "undo")
                               (touch row line :moved (if (eql from doc) t from)))
                             (setq doc from known (strata-line--steps store doc)
                                   rows (strata-line--steps-rows known)
                                   b place e (+ place (length line)))
                             (while (and rows (>= (caar rows) back)) (next)))
                         (touch row nil)
                         (setq end 'born)))
                   ;; A part of it was changed.
                   (let* ((tail (let ((n (cl-position ?\n del :from-end t))) (if n (1+ n) 0)))
                          (head (or (cl-position ?\n del) gone))
                          (from (cond ((and (= b stop) (> gone 0)) (+ pos tail))
                                      ((>= b stop) (+ b (- gone new)))
                                      ((<= b pos) b)
                                      (t (+ pos tail))))
                          (to (cond ((> e stop) (+ e (- gone new)))
                                    ((< e pos) e)
                                    (t (+ pos head))))
                          (before (concat (if (< b pos) (substring line 0 (- pos b)) "")
                                          (substring del (max 0 (min gone (- from pos)))
                                                     (max 0 (min gone (max (- from pos) (- to pos)))))
                                          (if (> e stop) (substring line (max 0 (- stop b))) ""))))
                     (touch row before)
                     (setq b from e (+ from (length before)) line before)
                     (if (string-blank-p before) (setq end 'born) (next))))
                 (when (and first touches (not (plist-get (car touches) :moved))
                            ;; What was undone may still turn out to have come to nothing.
                            (cl-notany (lambda (touch) (eq 'undo (plist-get touch :kind))) touches))
                   (setq end (or end 'more)))))))))
      (cons end (nreverse touches)))))

;;;; Turns of a line

(defun strata-line-turns (store story)
  "The touches of STORY as turns, newest first: what one author did in one go.
Each is a plist: :who (the author's plist, from STORE) :begin :end :count
:before :after :moved :doc :seqs."
  (let ((authors (strata-store-who store)) turns)
    (dolist (touch (cdr story))
      (let* ((who (gethash (plist-get touch :number) authors))
             (key (strata-turn--key who (plist-get touch :number)))
             (turn (car turns)) (time (plist-get touch :time)))
        (if (and turn (equal key (plist-get turn :key))
                 (eql (plist-get touch :doc) (plist-get turn :doc))
                 (eq (not (plist-get touch :moved)) (not (plist-get turn :moved)))
                 (<= (- (plist-get turn :begin) time)
                     (* 1000 (alist-get (plist-get who :author) strata-turn-pauses
                                        (alist-get nil strata-turn-pauses)))))
            (progn (plist-put turn :begin time)
                   (plist-put turn :before (plist-get touch :before))
                   (plist-put turn :count (1+ (plist-get turn :count)))
                   (plist-put turn :seqs (cons (plist-get touch :seq) (plist-get turn :seqs))))
          (push (list :who who :key key :begin time :end time :count 1
                      :before (plist-get touch :before) :after (plist-get touch :after)
                      :moved (plist-get touch :moved) :doc (plist-get touch :doc)
                      :seqs (list (plist-get touch :seq)))
                turns))))
    (nreverse turns)))

(defvar-local strata-line--place nil "(TICK DOC . SEQ): where this text is in the record.")

(defun strata-line-place ()
  "Where in the record the current buffer's text is: (DOC . SEQ), or nil.
Nothing is entered in the record for this: a file only looked at has a
place if it was recorded before and is as it was then."
  (let ((buffer (or (buffer-base-buffer) (current-buffer))) (tick (buffer-chars-modified-tick)))
    (with-current-buffer buffer
      (let ((doc (gethash buffer strata--docs)))
        (cond
         ((strata-doc-p doc)
          (and (eql tick (strata-doc-tick doc)) (cons (strata-doc-id doc) (strata-doc-seq doc))))
         ((not buffer-file-name) nil)
         ((eql tick (car strata-line--place)) (cdr strata-line--place))
         (t (let ((found (strata-store-find (strata--store)
                                            (expand-file-name (or buffer-file-truename buffer-file-name))
                                            (buffer-hash))))
              (cdr (setq strata-line--place
                         (cons tick (and (cddr found) (cons (car found) (cddr found)))))))))))))

(defun strata-line-at (&optional first)
  "The story of the line at point, see `strata-line-story', or nil.
Nil for an empty line and where nothing is recorded.  FIRST as there."
  (when-let* ((place (strata-line-place)))
    (save-excursion
      (save-restriction
        (widen)
        (let ((line (buffer-substring-no-properties (pos-bol) (pos-eol))))
          (unless (string-blank-p line)
            (strata-line-story (strata--store) (car place) (cdr place) line (pos-bol) first)))))))

(provide 'strata-line)
;;; strata-line.el ends here
