;;; strata-turn.el --- The record as turns, and one taken back -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; A turn is what one author did in one go: the calls of an agent with no
;; long pause between them, or what one typed until one stopped.  Turns of
;; several authors may overlap in time; each has its own steps.
;;
;; Taking a turn back is an edit like any other, with one more thing noted:
;; which steps it took back.  So it can be taken back itself, and when an
;; older turn is taken back later, the pair counts as never having happened.

;;; Code:

(require 'cl-lib)
(require 'strata-store)
(require 'strata-record)
(require 'strata-weave)

(defcustom strata-turn-pauses '((user . 60) (agent . 240) (nil . 60))
  "After how many seconds without a step an author's turn has ended."
  :type '(alist :key-type symbol :value-type number)
  :group 'strata)

(cl-defstruct (strata-turn (:constructor strata-turn--make) (:copier nil))
  "What one author did in one go."
  who                                   ; the author's plist
  number                                ; and the number in the store
  begin end                             ; milliseconds since 1970
  (count 0) (gone 0) (new 0)            ; steps, characters taken away and put in
  sample                                ; text of the largest step
  (largest -1)
  commands                              ; names, most used first once done
  parts)                                ; list of (DOC . SEQS), the numbers descending

(defun strata--store ()
  "The store to read from."
  (or (cl-find 'sqlite strata--open :key #'strata-store-type)
      (user-error "Strata is not recording (M-x strata-record-mode)")))

(defun strata-turn--key (who number)
  "What the steps of one turn have in common, from the author WHO, NUMBER."
  (cond ((or (plist-get who :takes) (and number (plist-get who :rest))) number)
        ((eq (plist-get who :author) 'agent)
         ;; One may change the model within a conversation.
         (list (or (plist-get who :id) (plist-get who :name)) (plist-get who :model)))
        ((eq (plist-get who :author) 'program) (list 'program (plist-get who :name)))
        (t (plist-get who :author))))

(defvar strata-turns-before nil
  "Where the steps begin that `strata-turns' did not read, nil if none are left.
To be given to it as BEFORE for the next part.")

(defun strata-turn--outline (store doc most before)
  "The newest MOST steps of DOC in STORE before BEFORE, oldest first.
Sets `strata-turns-before'."
  (let* ((steps (strata-store-outline store doc most before)) (full (= (length steps) most)))
    (if doc (setq strata-turns-before (and full (nth 1 (car steps))))
      ;; Of all documents: several steps may be of the same moment, and the
      ;; part must not end among them.
      (let* ((time (nth 2 (car steps))) (rest (and full (seq-drop-while (lambda (step) (= (nth 2 step) time)) steps))))
        (setq strata-turns-before (and full (if rest (1+ time) time)))
        (when rest (setq steps rest))))
    steps))

(defun strata-turns-join (newer older)
  "The turns NEWER and OLDER as one list; both are newest first.
OLDER ends where NEWER begins, so a turn may be in both by a part: those are
made one, in the turn of NEWER.  Return (TURNS . CHANGED): those made longer."
  (let ((first (make-hash-table :test 'equal)) (seen (make-hash-table :test 'equal)) changed rest)
    (cl-flet ((key (turn) (strata-turn--key (strata-turn-who turn) (strata-turn-number turn))))
      (dolist (turn newer) (puthash (key turn) turn first))
      (dolist (turn older)
        (let* ((key (key turn)) (into (and (not (gethash key seen)) (gethash key first))))
          (puthash key t seen)
          (if (not (and into (<= (- (strata-turn-begin into) (strata-turn-end turn)) (strata-turn--pause (strata-turn-who turn)))))
              (push turn rest)
            (push into changed)
            (setf (strata-turn-begin into) (strata-turn-begin turn))
            (cl-incf (strata-turn-count into) (strata-turn-count turn))
            (cl-incf (strata-turn-gone into) (strata-turn-gone turn))
            (cl-incf (strata-turn-new into) (strata-turn-new turn))
            (when (> (strata-turn-largest turn) (strata-turn-largest into))
              (setf (strata-turn-largest into) (strata-turn-largest turn) (strata-turn-sample into) (strata-turn-sample turn)))
            (setf (strata-turn-commands into) (cl-union (strata-turn-commands into) (strata-turn-commands turn) :test #'equal))
            (pcase-dolist (`(,doc . ,seqs) (strata-turn-parts turn))
              (setf (alist-get doc (strata-turn-parts into)) (append (alist-get doc (strata-turn-parts into)) seqs)))))))
    (cons (append newer (nreverse rest)) changed)))

(defun strata-turn--pause (who)
  "How long the author WHO may pause within a turn, in milliseconds."
  (* 1000 (alist-get (plist-get who :author) strata-turn-pauses (alist-get nil strata-turn-pauses))))

(defun strata-turns (store doc &optional most before)
  "The turns in the newest MOST steps of DOC (nil: of all) in STORE, newest first.
With BEFORE those before it, see `strata-turns-before'."
  (let ((authors (strata-store-who store)) (open (make-hash-table :test 'equal)) turns)
    (pcase-dolist (`(,doc ,seq ,time ,kind ,number ,gone ,new ,text)
                   (strata-turn--outline store doc (or most 5000) before))
      (unless (or (memq kind '(mark close goto)) (and (eq kind 'base) (= seq 1)))
        (let* ((who (gethash number authors)) (key (strata-turn--key who number))
               (turn (gethash key open)))
          (when (or (null turn)
                    (> (- time (strata-turn-end turn)) (strata-turn--pause who)))
            (setq turn (strata-turn--make :who who :number number :begin time))
            (puthash key turn open)
            (push turn turns))
          (setf (strata-turn-end turn) time)
          (cl-incf (strata-turn-count turn))
          (cl-incf (strata-turn-gone turn) gone)
          (cl-incf (strata-turn-new turn) new)
          (when (> (max gone new) (strata-turn-largest turn))
            (setf (strata-turn-largest turn) (max gone new) (strata-turn-sample turn) text))
          (when-let* ((command (or (plist-get who :command) (plist-get who :from))))
            (cl-incf (alist-get command (strata-turn-commands turn) 0 nil #'equal)))
          (push seq (alist-get doc (strata-turn-parts turn))))))
    (dolist (turn turns)
      (setf (strata-turn-commands turn)
            (mapcar #'car (sort (strata-turn-commands turn) (lambda (a b) (> (cdr a) (cdr b)))))))
    ;; Within one moment the step written last is the newest.
    (cl-flet ((last-step (turn) (cl-reduce #'max (cdar (strata-turn-parts turn)))))
      (sort turns (lambda (a b)
                    (if (= (strata-turn-end a) (strata-turn-end b)) (> (last-step a) (last-step b))
                      (> (strata-turn-end a) (strata-turn-end b))))))))

(defun strata-turn-steps (store doc turn)
  "The steps of TURN in DOC, as STORE has them.
A turn that took back a part of another also did the rest of that again."
  (let* ((who (strata-turn-who turn)) (at (plist-get who :at)) numbers)
    (when (and at (plist-get who :part))
      (maphash (lambda (number other) (when (eql at (plist-get other :rest)) (push number numbers)))
               (strata-store-who store)))
    (append (alist-get doc (strata-turn-parts turn))
            (and numbers (mapcar #'car (strata-store-by store doc numbers))))))

;;;; Ranges of numbers

(defun strata--ranges (seqs)
  "SEQS as a sorted list of (FIRST . LAST)."
  (let (ranges)
    (dolist (seq (sort (copy-sequence seqs) #'<) (nreverse ranges))
      (if (and ranges (<= seq (1+ (cdar ranges))))
          (setcdr (car ranges) seq)
        (push (cons seq seq) ranges)))))

(defun strata--in-ranges-p (seq ranges)
  "Non-nil if SEQ is in one of RANGES."
  (cl-loop for (first . last) in ranges thereis (<= first seq last)))

;;;; The text at some time

(defun strata--play-on (steps)
  "Do STEPS to the current buffer, which has the text before them."
  (dolist (step steps)
    (when-let* ((ins (plist-get step :ins)))
      (goto-char (plist-get step :pos))
      (delete-region (point) (+ (point) (length (plist-get step :del))))
      (insert ins))))

(defun strata-text-at (store doc seq)
  "The text of DOC in STORE after step SEQ, 0 for before the first."
  (let ((barrier (strata-store-barrier store doc seq)))
    (if (not barrier) ""
      (with-temp-buffer
        (buffer-disable-undo)
        (insert (or (if-let* ((back (plist-get barrier :ref))) (strata-text-at store doc back)
                      (strata-store-body store (plist-get barrier :hash)))
                    (error "The record of this text is not complete")))
        (strata--play-on (strata-store-steps store doc (1+ (plist-get barrier :seq)) seq))
        (buffer-string)))))

(defun strata--edits (store doc from now)
  "How DOC came from step FROM on to the text NOW: (TEXT . STEPS).
TEXT is the one before step FROM.  Only edits are in STEPS."
  (let ((steps (cl-remove-if (lambda (step) (memq (plist-get step :kind) '(mark close)))
                             (strata-store-steps store doc from)))
        text)
    (with-temp-buffer
      (buffer-disable-undo)
      (if (cl-find-if-not (lambda (step) (plist-get step :ins)) steps)
          ;; The whole text was put in place somewhere: from the start on.
          (progn
            (insert (setq text (strata-text-at store doc (1- from))))
            (dolist (step steps)
              (if (plist-get step :ins) (strata--play-on (list step))
                (let ((new (strata-text-at store doc (plist-get step :seq))))
                  (plist-put step :pos 1)
                  (plist-put step :del (buffer-string))
                  (plist-put step :ins new)
                  (erase-buffer) (insert new)))))
        ;; Else back from the end, however long ago the start was.
        (insert now)
        (dolist (step (reverse steps))
          (goto-char (plist-get step :pos))
          (delete-region (point) (+ (point) (length (plist-get step :ins))))
          (insert (plist-get step :del)))
        (setq text (buffer-string))))
    (cons text steps)))

;;;; Without a turn

(defun strata--pairs (store doc)
  "What was taken back in DOC as a whole: a list of (RANGES . TAKEN), newest first.
RANGES are the steps that did it, TAKEN those that it took back."
  (let ((takes (make-hash-table)) (seqs (make-hash-table)) pairs)
    (maphash (lambda (number who)
               (when (plist-get who :takes)
                 (puthash number (plist-get who :takes) takes)))
             (strata-store-who store))
    (unless (zerop (hash-table-count takes))
      (pcase-dolist (`(,seq ,number) (strata-store-by store doc (hash-table-keys takes)))
        (push seq (gethash number seqs))))
    (maphash (lambda (number list)
               (push (cons (strata--ranges list) (gethash number takes)) pairs))
             seqs)
    (sort pairs (lambda (a b) (> (caar (car a)) (caar (car b)))))))

(defun strata--settle (ranges pairs)
  "RANGES of steps to take back, with the PAIRS that count as not having been.
Return a list of ranges; what is taken back in RANGES is there again."
  (let (void (changed t) (all ranges))
    ;; The newest first: taking back a taking back revives what that took.
    (dolist (pair pairs)
      (let ((first (caar (car pair))))
        (unless (or (strata--in-ranges-p first ranges) (strata--in-ranges-p first void))
          (setq void (append (car pair) (cdr pair) void)))))
    ;; Only those that reach into what has to be played anyway.
    (while changed
      (setq changed nil)
      (let ((from (cl-reduce #'min all :key #'car)))
        (dolist (pair pairs)
          (let ((mine (append (car pair) (cdr pair))))
            (when (and (strata--in-ranges-p (caar (car pair)) void)
                       (> (cl-reduce #'max mine :key #'cdr) from)
                       (not (strata--in-ranges-p (caar (car pair)) all)))
              (setq all (append mine all) changed t))))))
    all))

(defun strata-without (store doc now seqs)
  "The text of DOC, which is NOW, without the steps SEQS.
A plist as `strata-weave' gives it."
  (let* ((ranges (strata--settle (strata--ranges seqs) (strata--pairs store doc)))
         (edits (strata--edits store doc (cl-reduce #'min ranges :key #'car) now))
         (authors (strata-store-who store)) (groups (make-hash-table :test 'equal))
         (last (make-hash-table :test 'equal)) back lists)
    (cl-loop for step in (cdr edits) for n from 0
             for number = (plist-get step :who) for who = (gethash number authors)
             for key = (strata-turn--key who number) do
             (when (strata--in-ranges-p (plist-get step :seq) ranges) (push n back))
             ;; What one author did within some minutes may be a move.
             (when (> (- (plist-get step :time) (gethash key last 0)) 300000)
               (when (gethash key groups) (push (nreverse (gethash key groups)) lists))
               (puthash key nil groups))
             (puthash key (plist-get step :time) last)
             (push n (gethash key groups)))
    (maphash (lambda (_ group) (when group (push (nreverse group) lists))) groups)
    (let ((result (strata-weave (car edits) (cdr edits) back
                                :groups (sort lists (lambda (a b) (< (car a) (car b)))))))
      (unless (equal now (plist-get result :now))
        (error "The record does not lead to the text as it is"))
      result)))

(defun strata--sections (text)
  "TEXT cut before each Org heading in it."
  (let ((from 0) (at 0) pieces)
    (while (setq at (string-match "^\\*+ " text at))
      (push (substring text from at) pieces)
      (setq from at at (match-end 0)))
    (nreverse (cons (substring text from) pieces))))

(defun strata--by-section (part)
  "PART, a change (POS DEL INS), as a list of one for each section it covers."
  (pcase-let* ((`(,at ,del ,ins) part)
               (old (strata--sections del)) (new (strata--sections ins)))
    (if (or (null (cdr old)) (/= (length old) (length new))) (list part)
      (cl-loop for gone in old for back in new
               unless (equal gone back) collect (list at gone back)
               ;; Positions count what the pieces before have become.
               do (cl-incf at (length back))))))

(defun strata-differences (now text)
  "What to change in NOW to get TEXT: a list of (POS DEL INS), in order.
Positions are in NOW."
  (let* ((same (compare-strings now nil nil text nil nil)))
    (unless (eq same t)
      (let* ((start (1- (abs same))) (old (length now)) (new (length text))
             (end (strata--same-end
                   (- (min old new) start)
                   (lambda (from to)
                     (eq t (compare-strings now (- old to) (- old from)
                                            text (- new to) (- new from))))))
             (shift 0))
        ;; Whole lines, so that what is the same between is found.
        (while (and (> start 0) (/= ?\n (aref now (1- start)))) (cl-decf start))
        (while (and (> end 0) (or (= old end) (/= ?\n (aref now (- old end 1)))))
          (cl-decf end))
        (mapcar (pcase-lambda (`(,at ,del ,ins))
                  (prog1 (list (+ 1 start (- at shift)) del ins)
                    (cl-incf shift (- (length ins) (length del)))))
                (cl-mapcan #'strata--by-section
                           (strata-weave--parts (substring now start (- old end))
                                                (substring text start (- new end)))))))))

(defvar strata-turn--last-at 0)

(defun strata-apply (differences takes &optional all author)
  "Make DIFFERENCES in the current buffer; note that it TAKES back these steps.
TAKES is a list of ranges.  If DIFFERENCES are only a part, ALL are those
that taking TAKES back needs, and AUTHOR is who did it.  What is recorded
then is that all was taken back and AUTHOR did the rest again: so what
is gone and what is left can each be told, and taken back, later on."
  (let* ((part (and all (< (length differences) (length all))))
         ;; Two takings of the same are still two.
         (at (setq strata-turn--last-at (max (1+ strata-turn--last-at) (strata--now))))
         (strata-note (append (list :takes takes) (and part '(:part t)) (list :at at))))
    (when part
      (strata--redone (cl-remove-if (lambda (difference) (memq difference differences)) all)
                      all (append (strata-turn--plain author) (list :rest at))))
    ;; Recorded already, if it is a part.
    (let ((strata--busy (or part strata--busy)))
      (save-restriction
        (widen)
        (undo-boundary)
        (with-undo-amalgamate
          (save-excursion
            (pcase-dolist (`(,pos ,del ,ins) (reverse differences))
              (goto-char pos)
              (insert ins)
              (delete-region (point) (+ (point) (length del))))))
        (undo-boundary)))
    (when part (strata-record-compare))))

(defun strata-turn--plain (who)
  "The author WHO without what is said of one of its turns."
  (cl-loop for (key value) on who by #'cddr
           unless (memq key '(:takes :part :at :rest)) append (list key value)))

(defun strata--redone (rest all author)
  "Record for the current buffer that ALL was changed and REST undone by AUTHOR.
Both are differences, as `strata-differences' gives them."
  (strata--safely 'redone
    (let ((doc (gethash (current-buffer) strata--docs)) (shift 0) places)
      (pcase-dolist (`(,pos ,del ,ins) (reverse all))
        (strata--replace doc 'edit (strata--signed) pos del ins))
      (dolist (difference all)
        (pcase-let ((`(,pos ,del ,ins) difference))
          (when (memq difference rest) (push (list (+ pos shift) ins del) places))
          (cl-incf shift (- (length ins) (length del)))))
      ;; The last first, so that the places before stay where they are.
      (pcase-dolist (`(,pos ,del ,ins) places)
        (strata--replace doc 'edit author pos del ins)))))

(provide 'strata-turn)
;;; strata-turn.el ends here
