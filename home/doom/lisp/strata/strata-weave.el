;;; strata-weave.el --- Take back some steps and keep the others -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; Given a text, the steps that were made to it, and which of them are to be
;; taken back, `strata-weave' makes the text as if only the others had
;; happened.
;;
;; How: every character has a number of its own for life.  The steps are
;; played into a list of pieces, in which deleted text stays where it was,
;; marked dead.  So the place text came from is never lost, nor is what was
;; written next to what.  Text that one turn deletes here and inserts there
;; was moved: it keeps its numbers, and is known in both places.  Then, for
;; each character:
;;
;;   - inserted by a step taken back: it goes;
;;   - deleted by one: it is there again, where it was;
;;   - moved by one: it goes back, and what others wrote in it goes along.
;;
;; Nothing here knows headings or languages: moved is moved.
;;
;; Where others rewrote the very text that is to go, neither answer is right.
;; Such a place is left as it is now and reported (:kept).

;;; Code:

(require 'cl-lib)

(defcustom strata-weave-least 12
  "Text shorter than this, blanks aside, is not taken for moved by itself.
A shorter line is if it is there only once."
  :type 'natnum
  :group 'strata)

(cl-defstruct (strata-piece (:constructor strata-piece--make) (:copier strata-piece--copy))
  "Characters numbered from ID on, LEN of them, in one place."
  id len
  by                                    ; the step that put them here, -1: none
  dead                                  ; the step that took them away, or nil
  left right                            ; numbers of the neighbours at that time
  near                                  ; the last character these replaced
  prev next)

(cl-defstruct (strata-weave (:constructor strata-weave--make) (:copier nil))
  "A text with everything that happened to it."
  pool                                  ; list of (ID . TEXT), newest first
  (count 0)                             ; numbers given so far
  head                                  ; an empty piece before the first
  cursor (at 0)                         ; a piece and how much is alive before it
  last                                  ; (STEP . PIECE) deleted last
  goes                                  ; vector: the group of each step, or nil
  deleted                               ; step to the (ID . LEN) it deleted
  inserted)                             ; step to the (ID . LEN) it inserted

;;;; Playing the steps in

(defun strata-weave--number (weave text)
  "Give the characters of TEXT their numbers; return the first."
  (let ((id (strata-weave-count weave)))
    (push (cons id text) (strata-weave-pool weave))
    (cl-incf (strata-weave-count weave) (length text))
    id))

(defun strata-weave--split (piece at)
  "Cut PIECE before its character AT; return the second part."
  (let ((rest (strata-piece--copy piece)) (next (strata-piece-next piece)))
    (cl-incf (strata-piece-id rest) at)
    (cl-decf (strata-piece-len rest) at)
    (setf (strata-piece-len piece) at
          (strata-piece-next piece) rest
          (strata-piece-prev rest) piece)
    (when next (setf (strata-piece-prev next) rest))
    rest))

(defsubst strata-weave--alive (piece)
  "How many characters of PIECE are in the text."
  (if (strata-piece-dead piece) 0 (strata-piece-len piece)))

(defun strata-weave--seek (weave offset)
  "The last living piece that ends at OFFSET in WEAVE, cut there.
For offset 0 the head."
  (let ((piece (strata-weave-cursor weave)) (at (strata-weave-at weave)))
    ;; Back until everything before PIECE ends before OFFSET, then forward.
    (while (and (strata-piece-prev piece) (>= at offset))
      (setq piece (strata-piece-prev piece))
      (cl-decf at (strata-weave--alive piece)))
    (while (< (+ at (strata-weave--alive piece)) offset)
      (cl-incf at (strata-weave--alive piece))
      (setq piece (or (strata-piece-next piece) (error "Step outside the text"))))
    (setf (strata-weave-cursor weave) piece (strata-weave-at weave) at)
    (when (< offset (+ at (strata-weave--alive piece)))
      (strata-weave--split piece (- offset at)))
    piece))

(defun strata-weave--parts (del ins)
  "What replacing DEL by INS really changes: a list of (OFFSET DEL INS).
What is the same in both, in the same order, is no change.  Offsets count
in the text as it is once the parts before are done."
  (if (or (equal del "") (equal ins "")) (list (list 0 del ins))
    (let* ((runs (let ((strata-weave-least 1)) ; in place, any line counts
                   (vconcat (sort (strata-weave--match del ins t)
                                  (lambda (a b) (< (cadr a) (cadr b)))))))
           (n (length runs)) (best (make-vector n 0)) (from (make-vector n nil))
           (last nil) keep parts (x 0) (y 0))
      ;; The heaviest runs that are in order.
      (dotimes (i n)
        (pcase-let ((`(,a ,_ ,len) (aref runs i)))
          (cl-loop for j from (max 0 (- i 200)) below i
                   for (c _ size) = (aref runs j)
                   when (and (<= (+ c size) a) (> (aref best j) (aref best i)))
                   do (aset best i (aref best j)) (aset from i j))
          (cl-incf (aref best i) len)
          (when (or (null last) (> (aref best i) (aref best last))) (setq last i))))
      (while last (push (aref runs last) keep) (setq last (aref from last)))
      (pcase-dolist (`(,a ,b ,len) (append keep (list (list (length del) (length ins) 0))))
        (unless (and (= a x) (= b y))
          (push (list y (substring del x a) (substring ins y b)) parts))
        (setq x (+ a len) y (+ b len)))
      (nreverse parts))))

(defun strata-weave--around (weave offset size)
  "The SIZE characters before OFFSET in WEAVE and those behind it, a cons.
Fewer at the ends of the text."
  (let* ((piece (strata-weave--seek weave offset)) (next (strata-piece-next piece))
         (before "") (behind ""))
    (while (and piece (< (length before) size))
      (let ((n (min (- size (length before)) (strata-weave--alive piece))))
        (when (> n 0)
          (setq before (concat (strata-weave--string
                                weave (+ (strata-piece-id piece) (strata-piece-len piece) (- n)) n)
                               before))))
      (setq piece (strata-piece-prev piece)))
    (while (and next (< (length behind) size))
      (let ((n (min (- size (length behind)) (strata-weave--alive next))))
        (when (> n 0)
          (setq behind (concat behind (strata-weave--string weave (strata-piece-id next) n)))))
      (setq next (strata-piece-next next)))
    (cons before behind)))

(defun strata-weave--at-line (weave offset del ins)
  "The change of DEL to INS at OFFSET in WEAVE, moved to whole lines.
\"\\nnew\" put behind a line is the same as \"new\\n\" put in front of the next
one, and \"* new\\n*\" put behind the first star of \"** old\" the same as
\"** new\\n\" put in front of it; so with lines taken out.  Which of the
equal characters is meant can't be seen, but as whole lines the text can be
told apart line by line.  Return (OFFSET DEL INS)."
  (let* ((text (cond ((equal del "") ins) ((equal ins "") del) (t "")))
         (size (length text))
         (first (string-search "\n" text))
         ;; As far to the right as its first line goes, or to the left as
         ;; what is behind its last line break.
         (right (if first (1+ first) 0))
         (left (if first (- size 1 (cl-position ?\n text :from-end t)) 0))
         (by 0))
    (when (and first (> left 0))
      (let ((there (strata-weave--around weave offset (1+ left))))
        (setq by (cond
                  ((and (string-suffix-p (substring text (- left)) (car there))
                        (or (= left (length (car there))) (eq ?\n (aref (car there) 0))))
                   (- left))
                  ((string-prefix-p
                    (substring text 0 right)
                    (cdr (strata-weave--around weave (+ offset (length del)) right)))
                   right)
                  (t 0)))))
    ;; A line break alone is an empty line behind the one it ends.
    (when (and (equal text "\n")
               (equal "\n" (cdr (strata-weave--around weave (+ offset (length del)) 1))))
      (setq by 1))
    (if (= by 0) (list offset del ins)
      (let* ((cut (mod by size))
             (text (concat (substring text cut) (substring text 0 cut))))
        (if (equal del "") (list (+ offset by) "" text) (list (+ offset by) text ""))))))

(defun strata-weave--whole-lines (weave offset del ins)
  "The change of DEL to INS at OFFSET in WEAVE with the rest of its lines.
Steps are cut to what differs, also within a line; moved lines are found as
whole ones only.  Return (OFFSET DEL INS)."
  (if (not (and (string-search "\n" del) (string-search "\n" ins))) (list offset del ins)
    (let ((size 200) before behind)
      (while (let ((there (strata-weave--around weave offset size)))
               (setq before (car there))
               (and (= size (length before)) (not (string-search "\n" before))))
        (setq size (* 4 size)))
      (setq size 200)
      (while (let ((there (strata-weave--around weave (+ offset (length del)) size)))
               (setq behind (cdr there))
               (and (= size (length behind)) (not (string-search "\n" behind))))
        (setq size (* 4 size)))
      (let* ((from (cl-position ?\n before :from-end t))
             (before (substring before (if from (1+ from) 0)))
             (to (string-search "\n" behind))
             (behind (if (and (string-suffix-p "\n" del) (string-suffix-p "\n" ins)) ""
                       (substring behind 0 (if to (1+ to) (length behind))))))
        (list (- offset (length before)) (concat before del behind) (concat before ins behind))))))

(defun strata-weave--play (weave step number)
  "Play STEP, the one with NUMBER, into WEAVE."
  (pcase-let ((`(,from ,del ,ins)
               (strata-weave--whole-lines weave (1- (plist-get step :pos))
                                          (plist-get step :del) (plist-get step :ins))))
    (pcase-dolist (`(,offset ,del ,ins) (strata-weave--parts del ins))
      (pcase-let ((`(,offset ,del ,ins) (strata-weave--at-line weave (+ offset from) del ins)))
        (strata-weave--edit weave offset del ins number)))))

(defun strata-weave--edit (weave offset del ins number)
  "Replace DEL at OFFSET in WEAVE by INS, as a part of step NUMBER."
  (let* ((del (length del))
         (piece (strata-weave--seek weave offset))
         (left (and (> (strata-weave--alive piece) 0)
                    (+ (strata-piece-id piece) (strata-piece-len piece) -1)))
         (before piece) deleted near)
    (while (> del 0)
      (setq piece (or (strata-piece-next piece) (error "Step outside the text")))
      (unless (strata-piece-dead piece)
        (when (< del (strata-piece-len piece)) (strata-weave--split piece del))
        (cl-decf del (strata-piece-len piece))
        (push (cons (strata-piece-id piece) (strata-piece-len piece)) deleted)
        (setf (strata-piece-dead piece) number)
        (setq before piece)))
    (when deleted
      (setf (strata-weave-last weave) (cons number before))
      (setf (gethash number (strata-weave-deleted weave))
            (append (gethash number (strata-weave-deleted weave)) (reverse deleted))))
    (unless (equal ins "")
      ;; Among text already gone the place is open.  Whole lines belong to
      ;; the line below them, anything else to what is on its left.
      (let ((after before))
        (while (and (strata-piece-next after) (strata-piece-dead (strata-piece-next after)))
          (setq after (strata-piece-next after)))
        ;; Text put where other text was taken away just before replaces it.
        (let ((last (strata-weave-last weave)) (piece before))
          (when (and last
                     (or (= number (car last))
                         (and (= number (1+ (car last))) (strata-weave-goes weave)
                              (aref (strata-weave-goes weave) number)
                              (eql (aref (strata-weave-goes weave) number)
                                   (aref (strata-weave-goes weave) (car last))))))
            (while (and piece (not (eq piece (cdr last))) (not (eq piece after)))
              (setq piece (strata-piece-next piece)))
            (when (and (eq piece (cdr last)) (strata-piece-dead piece))
              (setq before piece
                    near (+ (strata-piece-id piece) (strata-piece-len piece) -1)))))
        (when (and (not near) (eq ?\n (aref ins (1- (length ins)))))
          (setq before after))
        (let* ((id (strata-weave--number weave ins))
               (right (strata-piece-next after)) (next (strata-piece-next before))
               (new (strata-piece--make :id id :len (length ins) :by number :left left :near near
                                        :right (and right (strata-piece-id right))
                                        :prev before :next next)))
          (setf (strata-piece-next before) new)
          (when next (setf (strata-piece-prev next) new))
          (setf (gethash number (strata-weave-inserted weave))
                (append (gethash number (strata-weave-inserted weave))
                        (list (cons id (length ins))))))))))

;;;; What was moved

(defun strata-weave--lines (text)
  "The lines of TEXT with their line breaks, as a vector of (START . LINE)."
  (let ((start 0) lines)
    (while (< start (length text))
      (let ((end (1+ (or (cl-position ?\n text :start start) (1- (length text))))))
        (push (cons start (substring text start end)) lines)
        (setq start end)))
    (vconcat (nreverse lines))))

(defun strata-weave--weight (text)
  "How many characters of TEXT are not blank."
  (cl-count-if-not (lambda (char) (memq char '(?\s ?\t ?\n))) text))

(defun strata-weave--match (old new &optional in-place)
  "What of NEW was in OLD: a list of (OLD-START NEW-START LENGTH).
Runs of whole lines first, the longest there is for each line; then the
equal ends of lines rewritten between or beside such runs.  IN-PLACE
non-nil means NEW was put where OLD was; else pieces of words both have
in common are chance."
  (let* ((a (strata-weave--lines old)) (b (strata-weave--lines new))
         (n (length a)) (m (length b))
         (where (make-hash-table :test 'equal)) (often (make-hash-table :test 'equal))
         (used (make-vector n nil)) (mate (make-vector m nil)) found)
    (cl-loop for i from (1- n) downto 0 do (push i (gethash (cdr (aref a i)) where)))
    (cl-loop for (_ . line) across b do (cl-incf (gethash line often 0)))
    ;; Longest runs first, so that a common line can't break one up.
    (let (runs)
      (dotimes (j m)
        (dolist (i (take 40 (gethash (cdr (aref b j)) where)))
          ;; Only where a run begins: the rest of it is found with it.
          (unless (or (and (> i 0) (> j 0)
                           (equal (cdr (aref a (1- i))) (cdr (aref b (1- j)))))
                      ;; A text that begins with a line break begins at the
                      ;; end of a line; that is no empty line.
                      (and (/= i j) (or (= i 0) (= j 0))
                           (equal "\n" (cdr (aref b j)))))
            (let ((k 0) (weight 0))
              (while (and (< (+ i k) n) (< (+ j k) m)
                          (equal (cdr (aref a (+ i k))) (cdr (aref b (+ j k)))))
                (cl-incf weight (strata-weave--weight (cdr (aref a (+ i k)))))
                (cl-incf k))
              (push (list weight i j k) runs)))))
      (dolist (run (sort runs (lambda (x y) (or (> (car x) (car y))
                                                (and (= (car x) (car y))
                                                     (< (abs (- (nth 1 x) (nth 2 x)))
                                                        (abs (- (nth 1 y) (nth 2 y)))))))))
        (pcase-let ((`(,_ ,i ,j ,k) run) (start nil))
          (dotimes (x (1+ k))
            (if (and (< x k) (not (aref used (+ i x))) (not (aref mate (+ j x))))
                (unless start (setq start x))
              (when start
                (when (or (>= (cl-loop for y from start below x
                                       sum (strata-weave--weight (cdr (aref a (+ i y)))))
                              strata-weave-least)
                          ;; A short line there is only once in both.
                          (cl-loop for y from start below x
                                   for line = (cdr (aref a (+ i y)))
                                   thereis (and (> (strata-weave--weight line) 3)
                                                (string-suffix-p "\n" line)
                                                (null (cdr (gethash line where)))
                                                (eql 1 (gethash line often)))))
                  (cl-loop for y from start below x
                           do (aset used (+ i y) t) (aset mate (+ j y) (+ i y))))
                (setq start nil)))))))
    ;; A line left over whose neighbour was found: compare with the line that
    ;; stood in its place, from both ends.
    (cl-flet ((pair (i j)
                (when (and (<= 0 i) (< i n) (<= 0 j) (< j m)
                           (not (aref used i)) (not (aref mate j)))
                  (let* ((x (cdr (aref a i))) (y (cdr (aref b j)))
                         (same (compare-strings x nil nil y nil nil)))
                    (if (eq same t)
                        (progn (aset used i t) (aset mate j i) t)
                      (let* ((front (1- (abs same)))
                             (most (- (min (length x) (length y)) front)) (back 0))
                        (while (and (< back most)
                                    (eq (aref x (- (length x) back 1))
                                        (aref y (- (length y) back 1))))
                          (cl-incf back))
                        (when (> (* 2 (+ front back)) (min (length x) (length y)))
                          (aset used i t) (aset mate j (list i front back)) t)))))))
      (dotimes (j m)
        (let ((before (and (> j 0) (aref mate (1- j)))))
          (when (consp before) (setq before (car before)))
          (when before (pair (1+ before) j))))
      (cl-loop for j from (1- m) downto 0 do
               (let ((after (and (< (1+ j) m) (aref mate (1+ j)))))
                 (when (consp after) (setq after (car after)))
                 (when after (pair (1- after) j))))
      (when in-place (pair 0 0) (pair (1- n) (1- m))))
    (dotimes (j m)
      (let ((i (aref mate j)) (start (car (aref b j))) (size (length (cdr (aref b j)))))
        (pcase i
          ('nil)
          (`(,i ,front ,back)
           (let ((from (car (aref a i))) (length (length (cdr (aref a i)))))
             (when (> front 0) (push (list from start front) found))
             (when (> back 0)
               (push (list (+ from (- length back)) (+ start (- size back)) back) found))))
          (_ (push (list (car (aref a i)) start size) found)))))
    (nreverse found)))

(defun strata-weave--text (weave spans)
  "The text of SPANS, a list of (ID . LEN), and nothing else, from WEAVE."
  (mapconcat (lambda (span) (strata-weave--string weave (car span) (cdr span))) spans ""))

(defvar strata-weave--texts nil "Vector of (ID . TEXT) of the weave at work, in order.")

(defun strata-weave--string (weave id len)
  "The LEN characters numbered from ID on in WEAVE."
  (let* ((texts (or strata-weave--texts (vconcat (reverse (strata-weave-pool weave)))))
         (low 0) (high (1- (length texts))))
    (while (< low high)
      (let ((middle (/ (+ low high 1) 2)))
        (if (<= (car (aref texts middle)) id) (setq low middle) (setq high (1- middle)))))
    (let* ((entry (aref texts low)) (from (- id (car entry))))
      (substring (cdr entry) from (+ from len)))))

(defun strata-weave--locate (spans offset len)
  "The numbers of LEN characters from OFFSET on in the text of SPANS."
  (let (found)
    (while (and spans (> len 0))
      (pcase-let ((`(,id . ,size) (pop spans)))
        (if (>= offset size) (cl-decf offset size)
          (let ((part (min len (- size offset))))
            (push (cons (+ id offset) part) found)
            (cl-decf len part)
            (setq offset 0)))))
    (nreverse found)))

(defun strata-weave--moves (weave groups)
  "Find the text that was moved within each of GROUPS, lists of step numbers.
Return a vector: for each character's number the one it had before."
  (let ((same (make-vector (strata-weave-count weave) nil)))
    (cl-flet ((first-name (id) (while (aref same id) (setq id (aref same id))) id))
      (dolist (group groups)
        (let* ((old (mapcan (lambda (n) (copy-sequence (gethash n (strata-weave-deleted weave)))) group))
               (new (mapcan (lambda (n) (copy-sequence (gethash n (strata-weave-inserted weave)))) group)))
          (when (and old new)
            (pcase-dolist (`(,from ,to ,len) (strata-weave--match (strata-weave--text weave old)
                                                                  (strata-weave--text weave new)))
              (let ((sources (strata-weave--locate old from len))
                    (targets (strata-weave--locate new to len)))
                ;; Character by character: moves are short beside the text.
                (let ((source (car sources)) (target (car targets)) (i 0) (j 0))
                  (dotimes (_ len)
                    (when (= i (cdr source)) (pop sources) (setq source (car sources) i 0))
                    (when (= j (cdr target)) (pop targets) (setq target (car targets) j 0))
                    (let ((a (first-name (+ (car source) i))) (b (+ (car target) j)))
                      (unless (or (= a b) (aref same b)) (aset same b a)))
                    (cl-incf i) (cl-incf j)))))))))
    same))

;;;; Taking back

(defun strata-weave--untouched (text steps)
  "How much of TEXT at its beginning and end no step of STEPS comes near.
Return (BEGINNING . END), in characters; some lines beside are left."
  (let* ((size (length text)) (front size) (back size))
    (dolist (step steps)
      (let ((at (1- (plist-get step :pos))) (del (length (plist-get step :del))))
        (setq front (min front at) back (min back (- size at del)))
        (cl-incf size (- (length (plist-get step :ins)) del))))
    (setq front (max 0 (- front 500)) back (max 0 (- back 500)))
    (while (and (> front 0) (/= ?\n (aref text (1- front)))) (cl-decf front))
    (while (and (> back 0) (/= ?\n (aref text (- (length text) back 1)))) (cl-decf back))
    (cons front back)))

(cl-defun strata-weave (text steps back &key groups)
  "TEXT after STEPS (a list), but without those numbers in the list BACK.
Steps are numbered from 0.  GROUPS are lists of numbers: what was done in
one go, by one author; text deleted and inserted in one was moved.

Return a plist:
:text    the text without them
:now     the text with all steps, to be compared with the buffer
:kept    a list of (POS . LENGTH) in :text, the places that were left as
         they are because others had rewritten them
:unsure  the same, text of others whose place had to be chosen: what it
         was written between does not stand together any more"
  (pcase-let ((`(,front . ,end) (strata-weave--untouched text steps)))
    ;; What nobody touched is long and makes everything slow: not woven.
    (if (< (+ front end) 5000) (strata-weave--all text steps back groups)
      (let* ((result (strata-weave--all
                      (substring text front (- (length text) end))
                      (mapcar (lambda (step)
                                (list :pos (- (plist-get step :pos) front)
                                      :del (plist-get step :del) :ins (plist-get step :ins)))
                              steps)
                      back groups))
             (before (substring text 0 front)) (after (substring text (- (length text) end))))
        (cl-flet ((moved (spots) (mapcar (lambda (spot) (cons (+ front (car spot)) (cdr spot))) spots)))
          (list :text (concat before (plist-get result :text) after)
                :now (concat before (plist-get result :now) after)
                :kept (moved (plist-get result :kept))
                :unsure (moved (plist-get result :unsure))))))))

(defun strata-weave--all (text steps back groups)
  "Do what `strata-weave' says for TEXT, STEPS, BACK and GROUPS."
  (let* ((weave (strata-weave--make :deleted (make-hash-table) :inserted (make-hash-table)))
         (total (length steps)) (gone (make-bool-vector (1+ total) nil))
         (head (strata-piece--make :id -1 :len 0 :by -1)) (strata-weave--texts nil))
    (dolist (n back) (aset gone n t))
    (setf (strata-weave-goes weave) (make-vector (1+ total) nil))
    (cl-loop for group in groups for i from 0 do
             (dolist (n group) (aset (strata-weave-goes weave) n i)))
    (unless (equal text "")
      (setf (strata-piece-next head)
            (strata-piece--make :id (strata-weave--number weave text) :len (length text)
                                :by -1 :prev head)))
    (setf (strata-weave-head weave) head (strata-weave-cursor weave) head)
    (cl-loop for step in steps for n from 0 do (strata-weave--play weave step n))
    (setq strata-weave--texts (vconcat (reverse (strata-weave-pool weave))))
    (strata-weave--without weave gone (strata-weave--moves weave groups))))

(defun strata-weave--pieces (weave same gone)
  "The pieces of WEAVE in order, cut so that each has one first name.
What the steps in the bool vector GONE wrote is cut at its line breaks too.
SAME is what `strata-weave--moves' found.  Each is a vector: ID NAME LEN
BY DEAD LEFT RIGHT NEAR."
  (let ((cuts (make-bool-vector (1+ (strata-weave-count weave)) nil)) pieces)
    (cl-flet ((first-name (id) (while (aref same id) (setq id (aref same id))) id))
      ;; Everywhere a piece or a moved run begins or ends, under each name.
      (let ((piece (strata-weave-head weave)))
        (while (setq piece (strata-piece-next piece))
          (let* ((id (strata-piece-id piece)) (end (+ id (strata-piece-len piece))) last)
            (cl-loop for i from id below end
                     for name = (first-name i) do
                     (unless (eql name (and last (1+ last)))
                       (aset cuts name t)
                       (when last (aset cuts (1+ last) t)))
                     (setq last name))
            (when last (aset cuts (1+ last) t))
            (when (and (>= (strata-piece-by piece) 0) (aref gone (strata-piece-by piece)))
              (let ((string (strata-weave--string weave id (- end id))) (from 0))
                (while (setq from (string-search "\n" string from))
                  (when (= (+ id from) (first-name (+ id from)))
                    (aset cuts (+ id from) t)
                    (aset cuts (+ id from 1) t))
                  (cl-incf from)))))))
      (let ((piece (strata-weave-head weave)))
        (while (setq piece (strata-piece-next piece))
          (let* ((id (strata-piece-id piece)) (end (+ id (strata-piece-len piece)))
                 (start id) (from (first-name id)))
            (cl-loop for i from (1+ id) to end
                     for name = (and (< i end) (first-name i)) do
                     (when (or (null name) (/= name (+ from (- i start))) (aref cuts name))
                       (push (vector start from (- i start) (strata-piece-by piece)
                                     (strata-piece-dead piece)
                                     (if (= start id) (strata-piece-left piece) (1- start))
                                     (if (= i end) (strata-piece-right piece) i)
                                     (and (= start id) (strata-piece-near piece)))
                             pieces)
                       (setq start i from name)))))))
    (nreverse pieces)))

(defun strata-weave--stay (weave pieces from end fate clash)
  "The lines in which others wrote, of a text that is to go as a whole.
The text is the PIECES of WEAVE between the indices FROM and END; FATE says
which are to go, CLASH where others wrote or deleted in them.  Return a list
of indices, or `all' if the text is not made of whole lines."
  (cl-flet* ((live (i) (null (aref (aref pieces i) 4)))
             (new (i) (eq 'new (aref fate i)))
             (ends (i) (let ((piece (aref pieces i)))
                         (eq ?\n (aref (strata-weave--string
                                        weave (+ (aref piece 0) (aref piece 2) -1) 1)
                                       0))))
             (lines-p (first last)      ; whether these are whole lines
               (and (ends last)
                    (let ((before (cl-loop for i from (1- first) downto 0 when (live i) return i)))
                      (or (null before) (ends before))))))
    (let* ((news (cl-loop for i from from below end when (and (live i) (new i)) collect i))
           (first (car news)) (last (car (last news))) line stay whole)
      (cond
       ((cl-loop for i from from below end thereis (eq 'killed (aref fate i))) 'all)
       ((null news) nil)
       ((not (lines-p first last)) 'all)
       (t
        ;; Whole lines others took out or put in don't touch the ones beside.
        (dolist (kind (list (lambda (i) (and (new i) (not (live i))))
                            (lambda (i) (and (live i) (not (new i))))))
          (let (run)
            (cl-flet ((finish ()
                        (when (and run (lines-p (car (last run)) (car run)))
                          (setq whole (append run whole)))
                        (setq run nil)))
              (cl-loop for i from first to last do
                       (cond ((funcall kind i) (push i run))
                             ((live i) (finish))))
              (finish))))
        (cl-loop for i from first to last do
                 (unless (memq i whole) (push i line))
                 (when (or (= i last) (and (live i) (new i) (ends i)))
                   (when (cl-some (lambda (i) (memq i clash)) line)
                     (setq stay (append line stay)))
                   (setq line nil)))
        stay)))))

(defun strata-weave--without (weave gone same)
  "The text of WEAVE without the steps in the bool vector GONE.
SAME is what `strata-weave--moves' found."
  (let* ((pieces (vconcat (strata-weave--pieces weave same gone)))
         (count (length pieces))
         (places (make-hash-table))     ; name to the indices of its pieces
         (home (make-vector count nil)) ; whether this is where it belongs
         (alive (make-vector count nil))
         (fate (make-vector count nil)) ; new, killed: by a step taken back
         (kept (make-vector count nil))
         (after (make-hash-table)) (before (make-hash-table))
         (moved (make-vector count nil)))
    (cl-flet* ((gone-p (n) (and n (>= n 0) (aref gone n)))
               (by (i) (aref (aref pieces i) 3)) (dead (i) (aref (aref pieces i) 4)))
      (dotimes (i count) (push i (gethash (aref (aref pieces i) 1) places)))
      ;; Where each character belongs and whether it is there.
      (maphash
       (lambda (_name list)
         (let* ((list (sort list (lambda (a b) (< (by a) (by b)))))
                (first (car list)) (last (car (last list)))
                (stay (cl-remove-if (lambda (i) (gone-p (by i))) list))
                (place (if (gone-p (by first)) last (car (last stay)))))
           (aset home place t)
           (cond
            ((gone-p (by first))
             (dolist (i list) (aset fate i 'new)))
            (t
             (aset alive place (or (null (dead last)) (gone-p (dead last))))
             (when (gone-p (dead last)) (aset fate place 'killed))))))
       places)
      ;; Where others deleted or wrote inside text that is to go, both stay.
      (let ((name-at (make-hash-table)) (i 0))
        (dotimes (i count)
          (let ((piece (aref pieces i)))
            (puthash (aref piece 0) i name-at)
            (puthash (+ (aref piece 0) (aref piece 2) -1) i name-at)))
        (cl-flet* ((at (id) (and id (gethash id name-at)))
                   (goes (id) (let ((i (at id))) (and i (eq 'new (aref fate i))))))
          (while (< i count)
            (if (not (aref fate i)) (cl-incf i)
              ;; A place: what was taken back or written side by side.
              (let ((end i) (clash nil))
                (while (and (< end count)
                            (or (aref fate end)
                                (and (>= (by end) 0) (not (gone-p (by end))))
                                (and (dead end) (not (aref alive end)))))
                  (let ((piece (aref pieces end)))
                    (when (or (and (eq 'new (aref fate end)) (dead end) (not (gone-p (dead end)))
                                   (null (cdr (gethash (aref piece 1) places))))
                              (and (>= (by end) 0) (not (gone-p (by end))) (aref alive end)
                                   (goes (aref piece 5)) (goes (aref piece 6))))
                      (push end clash)))
                  (cl-incf end))
                (when clash
                  ;; New lines go one by one: only those others wrote in stay.
                  ;; Where lines were replaced, all stay as they are now: some
                  ;; old and some new ones would be neither text.
                  (let ((stay (strata-weave--stay weave pieces i end fate clash)))
                    (when (eq stay 'all) (setq stay (number-sequence i (1- end))))
                    (dolist (j stay)
                      (when (eq 'new (aref fate j))
                        (when (and (aref home j) (null (dead j))) (aset alive j t))
                        (aset kept j t))
                      (when (eq 'killed (aref fate j))
                        (aset alive j nil) (aset kept j t)))))
                (setq i (max end (1+ i))))))
          ;; What others wrote in text that goes back goes along with it.
          ;; Each piece says beside what it wants to be: (SIDE NAME OWNER).
          (cl-flet ((away (id)          ; (NAME OWNER), if it belongs elsewhere
                      (let ((i (at id)))
                        (when (and i (not (aref home i)))
                          (let ((piece (aref pieces i)))
                            (list (+ (aref piece 1) (- id (aref piece 0)))
                                  (cl-find-if (lambda (j) (aref home j))
                                              (gethash (aref piece 1) places))))))))
            (dotimes (i count)
              (let* ((piece (aref pieces i)) (left (aref piece 5)) (right (aref piece 6)))
                ;; Text that comes back goes where the text around it went.
                (when (and (eq 'killed (aref fate i)) (aref alive i))
                  (let* ((a (cl-loop for j from (1- i) downto 0
                                     unless (gone-p (by j)) return j))
                         (b (cl-loop for j from (1+ i) below count
                                     unless (gone-p (by j)) return j))
                         (last (and a (let ((piece (aref pieces a)))
                                        (+ (aref piece 0) (aref piece 2) -1))))
                         (next (and b (aref (aref pieces b) 0)))
                         (from (away last)) (to (away next)))
                    (cond
                     ((and (>= (by i) 0) (not (gone-p (by i))))) ; as one's own, below
                     ((and from (or to (/= ?\n (aref (strata-weave--string weave last 1) 0))))
                      (aset moved i (cons 'after from)))
                     ((and to (/= ?\n (aref (strata-weave--string
                                             weave (+ (aref piece 0) (aref piece 2) -1) 1)
                                            0)))
                      (aset moved i (cons 'before to))))))
                (when (and (>= (by i) 0) (not (gone-p (by i))) (aref home i))
                  (let* ((near (away (aref piece 7))) (to (away right))
                         ;; What was taken away here and put here again is
                         ;; no neighbour: it is this text.
                         (from (if (and near (/= (by (cadr near)) (by i))) near (away left))))
                    (cond
                     ;; Its left part goes along with an earlier one by itself.
                     ((and left (at left) (aref moved (at left)))
                      (aset moved i (aref moved (at left))))
                     (from (aset moved i (cons 'after from)))
                     ((and to left
                           (eq ?\n (aref (strata-weave--string weave left 1) 0))
                           (not (eq ?\n (aref (strata-weave--string
                                               weave (+ (aref piece 0) (aref piece 2) -1) 1) 0))))
                      (aset moved i (cons 'before to)))))))))))
      ;; Two that want to be beside each other: one of them stays.
      (dotimes (i count)
        (let ((j i) (left count))
          (while (and (setq j (nth 2 (aref moved j))) (/= j i) (> left 0) (aref moved j))
            (cl-decf left))
          (when (or (eq j i) (= left 0)) (aset moved i nil))))
      (dotimes (i count)
        (pcase (aref moved i)
          (`(after ,name ,_) (push i (gethash name after)))
          (`(before ,name ,_) (push i (gethash name before)))))
      ;; Write it down.
      (let ((marks (make-bool-vector (1+ (strata-weave-count weave)) nil)) parts spots trail (size 0)
            (written (make-vector count 0)))
        (maphash (lambda (name _) (aset marks name t)) after)
        (maphash (lambda (name _) (aset marks name t)) before)
        (cl-labels ((add (id len i)
                      (push (vector (1+ size) id len i) trail)
                      (push (strata-weave--string weave id len) parts) (cl-incf size len))
                    (put (i)
                      (let* ((piece (aref pieces i)) (id (aref piece 0)) (name (aref piece 1))
                             (len (aref piece 2)) (start 0))
                        (cl-incf (aref written i))
                        (when (aref kept i)
                          (let ((len (if (aref alive i) len 0)))
                            (if (and spots (= (1+ size) (+ (caar spots) (cdar spots))))
                                (cl-incf (cdar spots) len)
                              (push (cons (1+ size) len) spots))))
                        (dotimes (k len)
                          (when (aref marks (+ name k))
                            (when (and (aref alive i) (> k start)) (add (+ id start) (- k start) i))
                            (setq start k)
                            (mapc #'put (reverse (gethash (+ name k) before)))
                            (when (aref alive i) (add (+ id k) 1 i))
                            (setq start (1+ k))
                            (mapc #'put (reverse (gethash (+ name k) after)))))
                        (when (and (aref alive i) (> len start)) (add (+ id start) (- len start) i)))))
          (dotimes (i count)
            (when (and (aref home i) (not (aref moved i))) (put i))))
        ;; Rather nothing than a text with something missing or twice.
        (dotimes (i count)
          (unless (= (aref written i) (if (aref home i) 1 0))
            (error "This can't be taken back: a place was not found")))
        (list :text (apply #'concat (nreverse parts))
              :now (mapconcat (lambda (piece)
                                (if (aref piece 4) "" (strata-weave--string weave (aref piece 0) (aref piece 2))))
                              pieces "")
              :kept (nreverse spots)
              :unsure (strata-weave--unsure (vconcat (nreverse trail)) pieces kept gone same))))))

(defun strata-weave--unsure (trail pieces kept gone same)
  "Where the text of others stands beside something else than it was written by.
TRAIL is what was written down, in order: vectors of POS ID LEN and the
index in PIECES.  KEPT, GONE and SAME as in `strata-weave--without'."
  (let ((there (make-hash-table)) (count (length trail)) (ends (make-hash-table)) found)
    (cl-loop for piece across pieces for i from 0 do
             (puthash (aref piece 0) i ends)
             (puthash (+ (aref piece 0) (aref piece 2) -1) i ends))
    (cl-labels ((name (id) (while (aref same id) (setq id (aref same id))) id)
                (piece (k) (aref pieces (aref (aref trail k) 3)))
                ;; The neighbour of a piece, unless it is the same insertion's.
                (outside (piece which)
                  (let* ((id (aref piece which)) (k (and id (gethash id ends))))
                    (unless (and k (= (aref (aref pieces k) 3) (aref piece 3))) id)))
                (back (k)               ; text that a step taken back had deleted
                  (and (<= 0 k) (< k count)
                       (let ((dead (aref (piece k) 4))) (and dead (aref gone dead)))))
                (own (k) (let ((by (aref (piece k) 3))) (and (>= by 0) (not (aref gone by))))))
      ;; Where the ends of all that is there are, and whose.
      (cl-loop for entry across trail for k from 0 do
               (cl-loop for id from (aref entry 1) below (+ (aref entry 1) (aref entry 2))
                        do (puthash (name id) k there)))
      (let ((k 0))
        (while (< k count)
          (if (not (own k)) (cl-incf k)
            ;; Others' text in one go, whatever it consists of.
            (let ((end k))
              (while (and (< (1+ end) count) (own (1+ end))) (cl-incf end))
              (let* ((left (outside (piece k) 5)) (right (outside (piece end) 6))
                     (a (and left (gethash (name left) there)))
                     (b (and right (gethash (name right) there)))
                     (beside-a (or (null a) (<= k a end)
                                   (and (> k 0)
                                        (let ((entry (aref trail (1- k))))
                                          (= (name (+ (aref entry 1) (aref entry 2) -1))
                                             (name left))))))
                     (beside-b (or (null b) (<= k b end)
                                   (and (< (1+ end) count)
                                        (= (name (aref (aref trail (1+ end)) 1)) (name right))))))
                (when (and (not (cl-loop for i from k to end
                                         thereis (aref kept (aref (aref trail i) 3))))
                           (or (not (and beside-a beside-b))
                               ;; The same for each part of it.
                               (cl-loop
                                for i from k to end
                                for l = (outside (piece i) 5) for r = (outside (piece i) 6)
                                for at-l = (and l (gethash (name l) there))
                                for at-r = (and r (gethash (name r) there))
                                thereis (or (and at-l (not (<= k at-l end)) (/= at-l (1- k)))
                                            (and at-r (not (<= k at-r end)) (/= at-r (1+ end)))))
                               ;; What it was written beside is gone, and what
                               ;; stood there before is back: which is first?
                               (and (or (and left (null a)) (and right (null b)))
                                    (or (back (1- k)) (back (1+ end))))))
                  (let ((last (aref trail end)) (pos (aref (aref trail k) 0)))
                    (push (cons pos (- (+ (aref last 0) (aref last 2)) pos)) found))))
              (setq k (1+ end)))))))
    (nreverse found)))

(provide 'strata-weave)
;;; strata-weave.el ends here
