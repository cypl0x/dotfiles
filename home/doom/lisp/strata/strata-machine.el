;;; strata-machine.el --- Travel through a document's past -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; M-x strata-time-machine: the window of a document shows it as it was at
;; some moment, and you move that moment.
;;
;;   - Its text is the document's, in its own mode, read-only.  What the
;;     moment shown changed is marked: what came in, and what went.
;;   - A rail at the right edge has the days of the record, the day shown by
;;     its hours, each with how much you and how much agents changed.  A click
;;     goes there.
;;   - You go by turn, by edit, by day, to a time you name, or to the edit by
;;     which a text you name came in or went.
;;   - What is shown can be made the present again: all of it, a region, or
;;     the section at point.  That is an edit like any other, so it can be
;;     taken back, and nothing that was there is lost.
;;
;; The steps of the record say what went and what came where, so one step is
;; as cheap forward as back, however large the document is.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'strata)
(require 'strata-timeline)

(declare-function org-read-date "org" (&optional with-time to-time from-string prompt default-time default-input inactive))
(declare-function diff-no-select "diff" (old new &optional switches no-async buf))
(declare-function outline-back-to-heading "outline" (&optional invisible-ok))
(declare-function outline-end-of-subtree "outline" ())
(declare-function strata-versions "strata" (&optional all))
(declare-function project-root "project" (project))

(defgroup strata-machine nil
  "Travel through a document's past."
  :group 'strata)

(defcustom strata-machine-rail-width 30
  "Columns of the rail with the days, at the right edge; nil for no rail."
  :type '(choice (const :tag "No rail" nil) integer)
  :group 'strata-machine)

(defcustom strata-machine-play-interval 0.15
  "Seconds between two edits while the past is played."
  :type 'number
  :group 'strata-machine)

(defface strata-machine-came '((t :inherit diff-added))
  "What the moment shown put into the text." :group 'strata-machine)
(defface strata-machine-went '((t :inherit diff-removed :strike-through t))
  "What the moment shown took out of the text." :group 'strata-machine)
(defface strata-machine-here '((t :inherit (bold hl-line) :extend t))
  "The line of the rail the moment shown is in." :group 'strata-machine)

(defvar-local strata-machine--target nil "The buffer whose past this is.")
(defvar-local strata-machine--doc nil "Its number in the record.")
(defvar-local strata-machine--seq 0 "The step after which the text is shown.")
(defvar-local strata-machine--last 0 "The newest step: the present.")
(defvar-local strata-machine--first 1 "The oldest step there is a text of.")
(defvar-local strata-machine--stops nil "Where turns end: ((SEQ . TURN) …), oldest first.")
(defvar-local strata-machine--stops-before nil "Where to read older turns from; nil: all are read.")
(defvar-local strata-machine--who nil "The authors: a table of number to plist.")
(defvar-local strata-machine--step nil "The step shown, as the record has it.")
(defvar-local strata-machine--changed nil "Where the moment shown changed the text: positions.")
(defvar-local strata-machine--marked nil "The step of the moment marked, or nil.")
(defvar-local strata-machine--buckets nil "The hours with edits: ((HOUR USER AGENT OTHER LAST) …), newest first.")
(defvar-local strata-machine--rail nil "The buffer of the rail.")
(defvar-local strata-machine--of nil "In the rail: the buffer it belongs to.")
(defvar-local strata-machine--timer nil "Plays the past.")

(defvar strata-machine-mode)

(defconst strata-machine--at-once 150
  "So many steps are made in the buffer itself; more in a copy of the text.")
(defconst strata-machine--marks 2000
  "Up to so many steps it is marked what they changed.")

;;;; The text at a step

(defun strata-machine--store () "The store read from." (strata--store))

(defun strata-machine--whole-p (step)
  "Non-nil if STEP put a whole text in place."
  (and (not (memq (plist-get step :kind) '(mark close))) (not (plist-get step :ins))))

(defun strata-machine--apply (steps forward track)
  "Do STEPS to the current buffer, or undo them if FORWARD is nil.
They are in order of time.  With TRACK return what they changed, as a list
of (BEGIN . END) for text that came and (POSITION . TEXT) for text that
went, the first two being markers."
  (let (marks)
    (dolist (step (if forward steps (reverse steps)))
      (when (plist-get step :ins)
        (let ((gone (plist-get step (if forward :del :ins))) (new (plist-get step (if forward :ins :del))))
          (goto-char (plist-get step :pos))
          (delete-region (point) (+ (point) (length gone)))
          (insert new)
          (when track
            (unless (string-empty-p new)
              (push (cons (copy-marker (plist-get step :pos)) (copy-marker (point))) marks))
            (unless (string-empty-p gone)
              (push (cons (copy-marker (plist-get step :pos)) gone) marks))))))
    marks))

(defun strata-machine--settle (marks)
  "MARKS as `strata-machine--apply' gives them, as positions; the markers go.
What came and went again is left out, and so is what went where text that
came is gone again."
  (let (out)
    (pcase-dolist (`(,begin . ,what) marks)
      (let ((from (marker-position begin)))
        (cond ((stringp what) (push (cons from what) out))
              ((< from (marker-position what)) (push (cons from (marker-position what)) out))))
      (set-marker begin nil)
      (when (markerp what) (set-marker what nil)))
    out))

(defun strata-machine--text-at (seq)
  "The document's text after step SEQ."
  (strata-text-at (strata-machine--store) strata-machine--doc seq))

(defun strata-machine--travel (from to track)
  "Make the current buffer, which has the text after step FROM, that after TO.
With TRACK return what the steps changed, see `strata-machine--settle'; they
are to be later ones.  The value is `whole' if the text was put in anew."
  (let* ((doc strata-machine--doc) (store (strata-machine--store))
         (steps (strata-store-steps store doc (1+ (min from to)) (max from to))))
    (cond ((= from to) nil)
          ((cl-some #'strata-machine--whole-p steps)
           (let ((text (strata-text-at store doc to)))
             (erase-buffer) (insert text) 'whole))
          (t (strata-machine--apply steps (> to from) track)))))

(defun strata-machine--show (seq &optional since)
  "Show the text after step SEQ.  Mark what the steps after SINCE changed."
  (let* ((seq (max strata-machine--first (min strata-machine--last seq)))
         (since (and since (< since seq) (<= (- seq since) strata-machine--marks) (max since (1- strata-machine--first))))
         (far (> (+ (abs (- (or since seq) strata-machine--seq)) (- seq (or since seq))) strata-machine--at-once))
         (window (get-buffer-window (current-buffer) t))
         (point (point)) (start (and window (window-start window)))
         (doc strata-machine--doc) (from strata-machine--seq)
         (inhibit-read-only t) (strata--busy t) marks)
    (remove-overlays (point-min) (point-max) 'strata-machine t)
    (cl-flet ((go ()
                ;; To where the marks begin, then on to the moment.
                (let ((first (let ((strata-machine--doc doc)) (strata-machine--travel from (or since seq) nil))))
                  (if (not since) first
                    (let ((marks (let ((strata-machine--doc doc)) (strata-machine--travel since seq t))))
                      (if (or (eq first 'whole) (eq marks 'whole)) 'whole
                        (strata-machine--settle marks)))))))
      (if (not far)
          (let ((here (copy-marker point)) (top (and start (copy-marker start))))
            (save-excursion (setq marks (go)))
            (setq point (marker-position here) start (and top (marker-position top)))
            (set-marker here nil) (when top (set-marker top nil)))
        ;; Many steps: in a copy without a mode, then the text at once.
        (let ((text (buffer-substring-no-properties (point-min) (point-max))) result)
          (with-temp-buffer
            (buffer-disable-undo)
            (insert text)
            (let ((here (copy-marker point)) (top (and start (copy-marker start))))
              (setq marks (go) result (buffer-string)
                    point (marker-position here) start (and top (marker-position top)))))
          (erase-buffer) (insert result))))
    (when (eq marks 'whole) (setq marks nil point (min point (point-max)) start nil))
    (setq strata-machine--seq seq
          strata-machine--changed (sort (mapcar #'car marks) #'<)
          strata-machine--step (car (strata-store-steps (strata-machine--store) doc seq seq)))
    (pcase-dolist (`(,begin . ,what) marks)
      (let ((overlay (if (stringp what) (make-overlay begin begin) (make-overlay begin what))))
        (overlay-put overlay 'strata-machine t)
        (if (stringp what)
            (overlay-put overlay 'before-string
                         (propertize (truncate-string-to-width (string-replace "\n" "⏎" what) 300 nil nil "…")
                                     'face 'strata-machine-went))
          (overlay-put overlay 'face 'strata-machine-came))))
    (goto-char (min point (point-max)))
    (when window
      (set-window-point window (point))
      (when start (set-window-start window (min start (point-max)) t)))
    (set-buffer-modified-p nil)
    (strata-machine--tell)))

;;;; Turns

(defun strata-machine--show-turn (seq)
  "Show the text after step SEQ, and mark what its turn changed up to there."
  (strata-machine--show seq (car (strata-machine--stop seq t))))

(defun strata-machine--read-stops ()
  "Read the ends of turns, or of older ones if some are read already."
  (let* ((turns (strata-turns (strata-machine--store) strata-machine--doc 5000 strata-machine--stops-before))
         (before strata-turns-before)
         (stops (cl-loop for turn in turns
                         for seqs = (cdr (assoc strata-machine--doc (strata-turn-parts turn)))
                         when seqs collect (cons (car seqs) turn))))
    (setq strata-machine--stops-before before
          strata-machine--stops (sort (append stops strata-machine--stops) (lambda (a b) (< (car a) (car b)))))))

(defun strata-machine--stop (seq older &optional same)
  "The end of the turn before step SEQ if OLDER, else after it: (SEQ . TURN).
With SAME only of the author of the turn that ends at SEQ, or of the step
shown.  Nil if there is none."
  (let* ((key (and same
                   (if-let* ((turn (cdr (assq strata-machine--seq strata-machine--stops))))
                       (strata-timeline--key turn)
                     (let ((who (gethash (plist-get strata-machine--step :who) strata-machine--who)))
                       (strata-timeline--key (strata-turn--make :who who))))))
         (fits (lambda (stop) (or (null key) (equal key (strata-timeline--key (cdr stop))))))
         found)
    (if older
        (progn
          (while (and (not (setq found (cl-find-if (lambda (stop) (and (< (car stop) seq) (funcall fits stop)))
                                                   strata-machine--stops :from-end t)))
                      strata-machine--stops-before)
            (strata-machine--read-stops))
          found)
      (cl-find-if (lambda (stop) (and (> (car stop) seq) (funcall fits stop))) strata-machine--stops))))

;;;; Saying where one is

(defun strata-machine--ago (ms)
  "How long ago the time MS was, in a few words."
  (let ((seconds (max 0 (- (float-time) (/ ms 1000.0)))))
    (cond ((< seconds 90) "just now") ((< seconds 5400) (format "%.0f min ago" (/ seconds 60)))
          ((< seconds 129600) (format "%.0f h ago" (/ seconds 3600))) (t (format "%.0f days ago" (/ seconds 86400))))))

(defun strata-machine--colour (who)
  "The colour of the author WHO, a plist: yours, or an agent's by its number."
  (pcase (plist-get who :author)
    ('user (face-foreground 'strata-timeline-user nil t))
    ('agent (let* ((key (lambda (who) (list (or (plist-get who :session) (plist-get who :id) (plist-get who :name)) (plist-get who :model))))
                   (keys (let (numbers) (maphash (lambda (number plist) (when (eq 'agent (plist-get plist :author)) (push (cons number plist) numbers)))
                                                 strata-machine--who)
                              (delete-dups (mapcar (lambda (entry) (funcall key (cdr entry)))
                                                   (sort numbers (lambda (a b) (< (car a) (car b)))))))))
              (strata-timeline--colour (or (seq-position keys (funcall key who)) 0))))
    (_ (face-foreground 'shadow nil t))))

(defun strata-machine--header ()
  "The line at the top: the moment shown, and the keys."
  (let* ((step strata-machine--step) (time (plist-get step :time))
         (who (gethash (plist-get step :who) strata-machine--who))
         (system-time-locale "C"))
    (concat
     " "
     (if (= strata-machine--seq strata-machine--last) (propertize "Now" 'face 'bold)
       (concat (propertize (format-time-string "%a %-d %b %Y %H:%M:%S" (/ (or time 0) 1000)) 'face 'bold)
               (propertize (format " · %s" (strata-machine--ago (or time 0))) 'face 'shadow)))
     (if who (concat (propertize " · " 'face 'shadow)
                     (propertize (strata--name who) 'face (list :foreground (strata-machine--colour who) :weight 'bold)))
       "")
     (propertize (format " · step %d of %d%s%s"
                         strata-machine--seq strata-machine--last
                         (if (plist-get step :ins)
                             (format " · +%d −%d" (length (plist-get step :ins)) (length (plist-get step :del)))
                           "")
                         (if strata-machine--marked (format " · marked: step %d" strata-machine--marked) ""))
                 'face 'shadow)
     (propertize "   │  " 'face 'shadow)
     (substitute-command-keys
      "\\[strata-machine-older] \\[strata-machine-newer] turn · \\[strata-machine-older-edit] \\[strata-machine-newer-edit] edit · \\[strata-machine-restore] restore · \\[strata-machine-menu] all keys · \\[strata-machine-quit] close"))))

(defun strata-machine--tell ()
  "Bring the line at the top and the rail up to date."
  (setq header-line-format (strata-machine--header))
  (force-mode-line-update)
  (strata-machine--rail-draw))

;;;; The rail

(defun strata-machine--read-buckets ()
  "Read how much was changed in each hour, and by what kind of author."
  (let ((hours (make-hash-table)) out)
    (pcase-dolist (`(,hour ,number ,count ,last)
                   (sqlite-select (strata-store-handle (strata-machine--store))
                                  "SELECT time / 3600000, who, count(*), max(seq) FROM step WHERE doc = ? AND ins IS NOT NULL GROUP BY 1, 2"
                                  (list strata-machine--doc)))
      (let ((cell (or (gethash hour hours) (puthash hour (list 0 0 0 0) hours))))
        (cl-incf (nth (pcase (plist-get (gethash number strata-machine--who) :author) ('user 0) ('agent 1) (_ 2)) cell) count)
        (setf (nth 3 cell) (max last (nth 3 cell)))))
    (maphash (lambda (hour cell) (push (cons hour cell) out)) hours)
    (setq strata-machine--buckets (sort out (lambda (a b) (> (car a) (car b)))))))

(defun strata-machine--bar (user agent other most)
  "A bar for USER, AGENT and OTHER edits, of twelve columns for MOST."
  (let* ((sum (+ user agent other)) (columns (if (zerop sum) 0 (max 1 (round (* 12 (sqrt (/ (float sum) (max 1 most))))))))
         (agents (if (zerop agent) 0 (max 1 (round (* columns (/ (float agent) sum))))))
         (others (if (zerop other) 0 (max 1 (round (* columns (/ (float other) sum))))))
         (yours (max 0 (- columns agents others))))
    (concat (propertize (make-string yours ?█) 'face (list :foreground (face-foreground 'strata-timeline-user nil t)))
            (propertize (make-string agents ?█) 'face (list :foreground (strata-timeline--colour 0)))
            (propertize (make-string others ?█) 'face 'shadow))))

(defun strata-machine--rail-row (label cell most here seq indent)
  "Insert a row of the rail: LABEL, a bar for CELL scaled to MOST.
HERE says the moment shown is in it; a click goes to step SEQ.  INDENT is
put before it."
  (pcase-let ((`(,user ,agent ,other ,_) cell) (start (point)))
    (insert (if here "▶" " ") indent (format (if (string-empty-p indent) "%-11s" "%-9s") label)
            (strata-machine--bar user agent other most) "\n")
    (add-text-properties
     start (point)
     (list 'strata-machine-seq seq 'mouse-face 'highlight 'pointer 'hand
           'help-echo (format "%s: %d edit%s (you %d, agents %d%s).  Click: the text as it was after them"
                              (string-trim label) (+ user agent other) (if (= 1 (+ user agent other)) "" "s") user agent
                              (if (zerop other) "" (format ", others %d" other)))))
    (when here (add-face-text-property start (point) 'strata-machine-here t))))

(defun strata-machine--rail-draw ()
  "Draw the rail of the current buffer anew."
  (when (buffer-live-p strata-machine--rail)
    (let* ((buckets strata-machine--buckets) (seq strata-machine--seq) (machine (current-buffer))
           (system-time-locale "C")
           (day-of (lambda (hour) (format-time-string "%F" (* 3600 hour))))
           ;; The hour the moment shown is in: the oldest one that reaches it.
           (hour-here (car (cl-find-if (lambda (bucket) (>= (nth 4 bucket) seq)) buckets :from-end t)))
           (day-here (and hour-here (funcall day-of hour-here)))
           (days (seq-group-by (lambda (bucket) (funcall day-of (car bucket))) buckets))
           (sums (mapcar (lambda (day) (cons (car day)
                                             (list (apply #'+ (mapcar #'cadr (cdr day))) (apply #'+ (mapcar #'caddr (cdr day)))
                                                   (apply #'+ (mapcar #'cadddr (cdr day))) (apply #'max (mapcar (lambda (b) (nth 4 b)) (cdr day))))))
                         days))
           (most-day (apply #'max 1 (mapcar (lambda (sum) (+ (nth 1 sum) (nth 2 sum) (nth 3 sum))) sums)))
           (today (format-time-string "%F")) (yesterday (format-time-string "%F" (- (float-time) 86400))))
      (with-current-buffer strata-machine--rail
        (let ((inhibit-read-only t) here)
          (erase-buffer)
          (setq strata-machine--of machine)
          (pcase-dolist (`(,day . ,cell) sums)
            (let ((open (equal day day-here)))
              (when open (setq here (point)))
              (strata-machine--rail-row
               (cond ((equal day today) "Today") ((equal day yesterday) "Yesterday")
                     (t (format-time-string "%a %-d %b" (date-to-time (concat day " 12:00")))))
               cell most-day nil (nth 3 cell) "")
              (when open
                (let* ((hours (cdr (assoc day days)))
                       (most (apply #'max 1 (mapcar (lambda (b) (+ (nth 1 b) (nth 2 b) (nth 3 b))) hours))))
                  (dolist (bucket hours)
                    (when (eql (car bucket) hour-here) (setq here (point)))
                    (strata-machine--rail-row (format-time-string "%H:00" (* 3600 (car bucket))) (cdr bucket) most
                                              (eql (car bucket) hour-here) (nth 4 bucket) "  "))))))
          (when (bobp) (insert (propertize " No edit is recorded yet.\n" 'face 'shadow)))
          (goto-char (or here (point-min)))
          (when-let* ((window (get-buffer-window (current-buffer) t)))
            (set-window-point window (point))
            (with-selected-window window (recenter))))))))

(defun strata-machine-rail-go (&optional event)
  "Show the text as it was after the edits of the row clicked or at point.
EVENT is the click."
  (interactive (list last-nonmenu-event))
  (let* ((position (and (mouse-event-p event) (event-start event)))
         (seq (if position (with-current-buffer (window-buffer (posn-window position))
                             (get-text-property (posn-point position) 'strata-machine-seq))
                (get-text-property (point) 'strata-machine-seq)))
         (machine strata-machine--of))
    (when (and position (not (buffer-live-p machine)))
      (setq machine (buffer-local-value 'strata-machine--of (window-buffer (posn-window position)))))
    (unless (and seq (buffer-live-p machine)) (user-error "No day or hour here"))
    (when-let* ((window (get-buffer-window machine t))) (select-window window))
    (with-current-buffer machine (strata-machine--show-turn seq))))

(defvar strata-machine-rail-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'strata-machine-rail-go)
    (define-key map (kbd "RET") #'strata-machine-rail-go)
    (define-key map "q" #'strata-machine-quit)
    map)
  "Keys in the rail of the days.")

(define-derived-mode strata-machine-rail-mode special-mode "Days"
  "The days of a document's record; a click goes there."
  :interactive nil
  (setq truncate-lines t cursor-type nil mode-line-format nil
        header-line-format (propertize " Days, newest first" 'face 'shadow)))

(defun strata-machine--rail-open ()
  "Show the rail beside the current buffer."
  (when strata-machine-rail-width
    (let ((machine (current-buffer)))
      (unless (buffer-live-p strata-machine--rail)
        (setq strata-machine--rail (generate-new-buffer (format " *days of %s*" (buffer-name strata-machine--target))))
        (with-current-buffer strata-machine--rail
          (strata-machine-rail-mode)
          (setq strata-machine--of machine)))
      (display-buffer strata-machine--rail
                      `((display-buffer-in-side-window) (side . right) (slot . 0)
                        (window-width . ,strata-machine-rail-width)
                        (window-parameters (no-other-window . t) (no-delete-other-windows . t)))))))

(defvar strata-machine--tidying nil "Non-nil while the rails are put right.")

(defun strata-machine--tidy (&rest _)
  "Take the rail of a time machine that is not shown away, and back with it."
  (unless strata-machine--tidying
    (let ((strata-machine--tidying t))
      (dolist (window (window-list nil 'no-minibuffer))
        (when (window-live-p window)
          (let* ((buffer (window-buffer window)) (machine (buffer-local-value 'strata-machine--of buffer)))
            (cond
             ;; A rail whose machine is gone from the frame.
             ((and machine (not (buffer-local-value 'strata-machine-mode buffer)))
              (unless (and (buffer-live-p machine) (get-buffer-window machine))
                (ignore-errors (delete-window window))))
             ;; A machine that is shown again without its rail.
             ((and (buffer-local-value 'strata-machine-mode buffer) strata-machine-rail-width
                   (buffer-live-p (buffer-local-value 'strata-machine--rail buffer))
                   (not (get-buffer-window (buffer-local-value 'strata-machine--rail buffer))))
              (ignore-errors
                (with-current-buffer buffer (strata-machine--rail-open) (strata-machine--rail-draw)))))))))))

;;;; Moving

(defun strata-machine--check ()
  "Signal an error unless this is a buffer of the time machine."
  (unless strata-machine-mode
    (if (buffer-live-p strata-machine--of) (set-buffer strata-machine--of)
      (user-error "This is not the time machine (M-x strata-time-machine)"))))

(defun strata-machine-older (&optional same)
  "Show the text as it was after the turn before.  SAME: of the same author."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((stop (or (strata-machine--stop strata-machine--seq t same)
                  (user-error (if same "No older turn of this author" "The record begins here")))))
    (strata-machine--show (car stop) (car (strata-machine--stop (car stop) t)))))

(defun strata-machine-newer (&optional same)
  "Show the text as it was after the next turn.  SAME: of the same author."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((stop (strata-machine--stop strata-machine--seq nil same)))
    (cond (stop (strata-machine--show (car stop) strata-machine--seq))
          ((and (not same) (< strata-machine--seq strata-machine--last))
           (strata-machine--show strata-machine--last strata-machine--seq))
          (t (user-error (if same "No newer turn of this author" "This is the present"))))))

(defun strata-machine-older-same ()
  "Show the text as it was after the turn before of the same author."
  (interactive nil strata-machine-mode)
  (strata-machine-older t))

(defun strata-machine-newer-same ()
  "Show the text as it was after the next turn of the same author."
  (interactive nil strata-machine-mode)
  (strata-machine-newer t))

(defun strata-machine--edit (seq step)
  "The number of the edit next to step SEQ in the direction STEP, or nil."
  (caar (sqlite-select (strata-store-handle (strata-machine--store))
                       (if (> step 0)
                           "SELECT min(seq) FROM step WHERE doc = ? AND seq > ? AND kind NOT IN ('mark', 'close')"
                         "SELECT max(seq) FROM step WHERE doc = ? AND seq < ? AND kind NOT IN ('mark', 'close')")
                       (list strata-machine--doc seq))))

(defun strata-machine-older-edit ()
  "Show the text as it was one edit earlier, and the place of that edit."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((seq (strata-machine--edit strata-machine--seq -1)))
    (unless (and seq (>= seq strata-machine--first)) (user-error "The record begins here"))
    (strata-machine--show seq (strata-machine--edit seq -1))
    (strata-machine-place t)))

(defun strata-machine-newer-edit ()
  "Show the text as it was one edit later, and the place of that edit."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((seq (or (strata-machine--edit strata-machine--seq 1) (user-error "This is the present"))))
    (strata-machine--show seq strata-machine--seq)
    (strata-machine-place t)))

(defun strata-machine-place (&optional quiet)
  "Go to the next place the moment shown changed; QUIET: only if none is seen."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((places strata-machine--changed))
    (cond ((null places) (unless quiet (user-error "Nothing is marked for this moment")))
          ((and quiet (cl-some (lambda (place) (pos-visible-in-window-p (min place (point-max)))) places)))
          (t (goto-char (min (point-max) (or (cl-find-if (lambda (place) (> place (point))) places) (car places))))
             (when (get-buffer-window) (recenter))))))

(defun strata-machine--go-to-time (ms)
  "Show the text as it was at the time MS, in milliseconds."
  (let ((seq (strata-store-step-before (strata-machine--store) strata-machine--doc (1+ ms))))
    (strata-machine--show-turn (max seq strata-machine--first))))

(defun strata-machine-day-back (&optional days)
  "Show the text as it was a day before the moment shown, or DAYS days."
  (interactive "p" strata-machine-mode)
  (strata-machine--check)
  (strata-machine--go-to-time (- (or (plist-get strata-machine--step :time) (strata--now))
                                 (* 86400000 (or days 1)))))

(defun strata-machine-day-forward (&optional days)
  "Show the text as it was a day after the moment shown, or DAYS days."
  (interactive "p" strata-machine-mode)
  (strata-machine-day-back (- (or days 1))))

(defun strata-machine-beginning ()
  "Show the oldest text the record has."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (strata-machine--show strata-machine--first))

(defun strata-machine-now ()
  "Show the present."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (strata-machine--show-turn strata-machine--last))

(defun strata-machine-read-time (input &optional now)
  "The time INPUT names, in seconds: a time of day, a date, or how long ago.
Such as 14:30, yesterday 9:00, -2h, -3d, 2026-12-24 10:00.  NOW is the
present, in seconds."
  (let ((now (or now (float-time))) (input (string-trim input)))
    (cond
     ((string-match "\\`-\\([0-9.]+\\) *\\(m\\|min\\|h\\|d\\|w\\)\\'" input)
      (- now (* (string-to-number (match-string 1 input))
                (pcase (match-string 2 input) ((or "m" "min") 60) ("h" 3600) ("d" 86400) (_ 604800)))))
     (t
      (require 'org)
      (let ((input (replace-regexp-in-string "\\`yesterday" "-1d" (replace-regexp-in-string "\\`today *" "" input))))
        (float-time (org-read-date t t (if (string-empty-p input) "+0" input) nil (seconds-to-time now))))))))

(defun strata-machine-to-time (input)
  "Show the text as it was at the time INPUT names.
See `strata-machine-read-time'."
  (interactive (list (read-string "As it was at (14:30, yesterday 9:00, -2h, 2026-12-24 10:00): ")) strata-machine-mode)
  (strata-machine--check)
  (strata-machine--go-to-time (truncate (* 1000 (strata-machine-read-time input)))))

;;;; When a text came or went

(defun strata-machine--count (needle from to)
  "How often NEEDLE begins between FROM and TO in the current buffer."
  (let ((count 0) (case-fold-search nil) (from (max (point-min) from)) (to (min (point-max) to)))
    (save-excursion
      (goto-char from)
      (while (and (<= (point) to) (search-forward needle (min (point-max) (+ to (length needle))) t))
        (when (<= (match-beginning 0) to) (cl-incf count))
        (goto-char (1+ (match-beginning 0)))))
    count))

(defun strata-machine-find-change (needle text seq first steps before &optional most)
  "The newest step up to SEQ that made the text NEEDLE come or go.
TEXT is the document after SEQ.  If NEEDLE is in it, that is the step that
brought it; if not, the step that took it away.  Steps before FIRST are not
looked at, nor more than MOST in all.  STEPS is called with two numbers and
returns the steps from the one to the other, in order; BEFORE with a number
and returns the text before that step, for one that put a whole text in
place.  Nil if no such step was found."
  (with-temp-buffer
    (buffer-disable-undo)
    (insert text)
    (let* ((n (length needle)) (count (strata-machine--count needle (point-min) (point-max)))
           (there (> count 0)) (left (or most 20000)) found)
      (while (and (not found) (>= seq first) (> left 0))
        ;; In parts, so that a long record is not read at once.
        (let ((from (max first (- seq (min 1999 (1- left))))))
          (cl-loop
           for step in (reverse (funcall steps from seq)) until found
           do (cond
               ((strata-machine--whole-p step)
                (erase-buffer) (insert (funcall before (plist-get step :seq)))
                (setq count (strata-machine--count needle (point-min) (point-max))))
               ((plist-get step :ins)
                (let* ((pos (plist-get step :pos)) (ins (plist-get step :ins)) (del (plist-get step :del)))
                  ;; Only what begins near the edit can have changed.
                  (cl-decf count (strata-machine--count needle (- pos n -1) (+ pos (length ins) -1)))
                  (goto-char pos) (delete-region pos (+ pos (length ins))) (insert del)
                  (cl-incf count (strata-machine--count needle (- pos n -1) (+ pos (length del) -1))))))
           (unless (eq there (> count 0)) (setq found (plist-get step :seq))))
          (setq left (- left (- seq from -1)) seq (1- from))))
      found)))

(defun strata-machine-search (needle)
  "Go to the edit by which the text NEEDLE came in, or by which it went.
If it is in the text shown, the edit that brought it; if not, the moment
before it went."
  (interactive
   (list (read-string "When did this text come or go: "
                      (and (use-region-p) (buffer-substring-no-properties (region-beginning) (region-end)))))
   strata-machine-mode)
  (strata-machine--check)
  (when (string-empty-p needle) (user-error "No text given"))
  (let* ((there (save-excursion (goto-char (point-min)) (let ((case-fold-search nil)) (search-forward needle nil t))))
         (doc strata-machine--doc) (store (strata-machine--store))
         ;; The oldest text is where the record begins: nothing brought it.
         (found (strata-machine-find-change
                 needle (buffer-substring-no-properties (point-min) (point-max))
                 strata-machine--seq (1+ strata-machine--first)
                 (lambda (from to) (strata-store-steps store doc from to))
                 (lambda (seq) (strata-text-at store doc (1- seq))))))
    (cond ((and (not found) (not there))
           ;; Not yet there at this moment: it may have come later.
           (let* ((last strata-machine--last)
                  (now (strata-machine--text-at last))
                  (stays (let ((case-fold-search nil)) (string-match-p (regexp-quote needle) now)))
                  (later (and (< strata-machine--seq last)
                              (strata-machine-find-change
                               needle now last (1+ strata-machine--seq)
                               (lambda (from to) (strata-store-steps store doc from to))
                               (lambda (seq) (strata-text-at store doc (1- seq)))))))
             (if (not later) (message "It was not there as far back as was looked, nor since")
               ;; If it went again, the last moment it was there.
               (let ((seq (if stays later (1- later))))
                 (strata-machine--show seq (strata-machine--edit seq -1)))
               (goto-char (point-min))
               (when (let ((case-fold-search nil)) (search-forward needle nil t)) (goto-char (match-beginning 0)))
               (message (if stays "It came later, with this edit" "It came later and went again; here it was there last")))))
          ((not found) (message "It was there as far back as was looked"))
          (there (strata-machine--show found (strata-machine--edit found -1))
                 (goto-char (point-min)) (let ((case-fold-search nil)) (search-forward needle nil t))
                 (goto-char (or (match-beginning 0) (point)))
                 (message "It came with this edit"))
          (t (strata-machine--show (max strata-machine--first (1- found)))
             (goto-char (point-min)) (let ((case-fold-search nil)) (search-forward needle nil t))
             (goto-char (or (match-beginning 0) (point)))
             (message "It was there until the next edit (%s)"
                      (substitute-command-keys "\\[strata-machine-newer-edit]"))))))

;;;; Playing

(defun strata-machine-play ()
  "Play the edits from the moment shown on, or stop that."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (if (timerp strata-machine--timer)
      (progn (cancel-timer strata-machine--timer) (setq strata-machine--timer nil) (message "Stopped"))
    (let ((buffer (current-buffer)))
      (setq strata-machine--timer
            (run-with-timer
             0 strata-machine-play-interval
             (lambda ()
               (if (not (and (buffer-live-p buffer) (get-buffer-window buffer t)))
                   (when (buffer-live-p buffer) (with-current-buffer buffer (strata-machine--stop-playing)))
                 (with-current-buffer buffer
                   (condition-case nil
                       (with-selected-window (get-buffer-window buffer t) (strata-machine-newer-edit))
                     (error (strata-machine--stop-playing)))))))))))

(defun strata-machine--stop-playing ()
  "Stop playing the past in the current buffer."
  (when (timerp strata-machine--timer) (cancel-timer strata-machine--timer))
  (setq strata-machine--timer nil))

;;;; Comparing

(defun strata-machine-mark ()
  "Mark the moment shown, to compare another with it; again: no mark."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (setq strata-machine--marked (and (not (eql strata-machine--marked strata-machine--seq)) strata-machine--seq))
  (strata-machine--tell)
  (message (if strata-machine--marked "Marked; = at another moment shows what differs" "No moment is marked")))

(defun strata-machine-diff ()
  "Show what differs between the moment shown and the present.
If a moment is marked, between the marked one and the one shown."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let* ((shown (buffer-substring-no-properties (point-min) (point-max)))
         (other (if strata-machine--marked (strata-machine--text-at strata-machine--marked)
                  (with-current-buffer strata-machine--target
                    (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))))
         (earlier (or (null strata-machine--marked) (< strata-machine--seq strata-machine--marked)))
         (old (generate-new-buffer (format " *step %d*" (if earlier strata-machine--seq strata-machine--marked))))
         (new (generate-new-buffer (if strata-machine--marked (format " *step %d*" (if earlier strata-machine--marked strata-machine--seq))
                                     " *now*"))))
    (when (equal shown other) (kill-buffer old) (kill-buffer new) (user-error "The two are the same"))
    (unwind-protect
        (progn
          (with-current-buffer old (insert (if earlier shown other)))
          (with-current-buffer new (insert (if earlier other shown)))
          (require 'diff)
          (pop-to-buffer (diff-no-select old new "-u" t (get-buffer-create "*strata diff*"))
                         '((display-buffer-use-some-window) (inhibit-same-window . t)))
          ;; Say which moments these are, not how diff was called.
          (let ((inhibit-read-only t))
            (save-excursion
              (goto-char (point-min))
              (when (looking-at-p "diff ") (delete-region (point) (line-beginning-position 2)))
              (while (re-search-forward "^\\(---\\|\\+\\+\\+\\) #<buffer +\\*\\(.*\\)\\*>$" nil t)
                (replace-match "\\1 \\2")))
            (set-buffer-modified-p nil)))
      (kill-buffer old) (kill-buffer new))))

;;;; Making it the present again

(defun strata-machine--apart-p (del ins)
  "Whether INS is other text than DEL, and not DEL in a changed form."
  (and (not (string-empty-p del)) (not (string-empty-p ins))
       (if (> (* (length del) (length ins)) 4000000)
           (not (seq-intersection (split-string del "\n" t) (split-string ins "\n" t)))
         (> (string-distance del ins) (* 0.4 (max (length del) (length ins)))))))

(defun strata-machine--lines (text)
  "TEXT as a list of its lines, each with its end."
  (let ((start 0) lines)
    (while (string-match "\n" text start)
      (push (substring text start (match-end 0)) lines)
      (setq start (match-end 0)))
    (when (< start (length text)) (push (substring text start) lines))
    (nreverse lines)))

(defun strata-machine--refine (pos del ins)
  "The change at POS of the text DEL into INS as changes of single lines.
A line is taken to be changed into another if the two are alike; other lines
went or came.  The value is a list of (POS DEL INS) in the order of the text."
  (let* ((old (vconcat (strata-machine--lines del))) (new (vconcat (strata-machine--lines ins)))
         (n (length old)) (m (length new)))
    (cond
     ((or (= n 0) (= m 0)) (list (list pos del ins)))
     ;; Too much to lay line beside line.
     ((> (* n m) 4000)
      (if (strata-machine--apart-p del ins) (list (list pos del "") (list (+ pos (length del)) "" ins))
        (list (list pos del ins))))
     (t
      (let ((alike (make-bool-vector (* n m) nil)) (most (make-vector (* (1+ n) (1+ m)) 0)) (i 0) (j 0) hunks)
        ;; The most pairs of like lines that keep their order.
        (cl-loop for a downfrom (1- n) to 0
                 do (cl-loop for b downfrom (1- m) to 0
                             do (let ((like (not (strata-machine--apart-p (aref old a) (aref new b)))))
                                  (aset alike (+ (* a m) b) like)
                                  (aset most (+ (* a (1+ m)) b)
                                        (max (aref most (+ (* (1+ a) (1+ m)) b))
                                             (aref most (+ (* a (1+ m)) b 1))
                                             (if like (1+ (aref most (+ (* (1+ a) (1+ m)) b 1))) 0))))))
        (while (or (< i n) (< j m))
          (cond ((and (< i n) (< j m) (aref alike (+ (* i m) j))
                      (= (aref most (+ (* i (1+ m)) j)) (1+ (aref most (+ (* (1+ i) (1+ m)) j 1)))))
                 (unless (equal (aref old i) (aref new j)) (push (list pos (aref old i) (aref new j)) hunks))
                 (cl-incf pos (length (aref old i))) (cl-incf i) (cl-incf j))
                ;; What went before what came.
                ((and (< i n) (or (= j m) (>= (aref most (+ (* (1+ i) (1+ m)) j)) (aref most (+ (* i (1+ m)) j 1)))))
                 (push (list pos (aref old i) "") hunks)
                 (cl-incf pos (length (aref old i))) (cl-incf i))
                (t (push (list pos "" (aref new j)) hunks) (cl-incf j))))
        (nreverse hunks))))))

(defun strata-machine-piece (shown now begin end)
  "The text NOW with what is between BEGIN and END in SHOWN as it is there.
Outside of that it stays as it is now.  Text that came in at an end of the
piece is outside of it.  Where lines went and others came in their place,
the two are taken apart: the ones come back, the others stay."
  (let (hunks)
    (pcase-dolist (`(,pos ,del ,ins) (strata-differences shown now))
      (dolist (hunk (strata-machine--refine pos del ins)) (push hunk hunks)))
    (with-temp-buffer
      (insert shown)
      ;; From the end, so that the places before are still right.
      (pcase-dolist (`(,pos ,del ,ins) hunks)
        ;; What differs within the piece stays as shown.
        (unless (if (string-empty-p del) (< begin pos end) (and (< pos end) (> (+ pos (length del)) begin)))
          (goto-char pos) (delete-region pos (+ pos (length del))) (insert ins)))
      (buffer-string))))

(defun strata-machine-place-now (shown now pos)
  "The place in the text NOW of what is at POS in the text SHOWN."
  (let ((move 0))
    (cl-loop for (at del ins) in (strata-differences shown now)
             while (<= at pos)
             do (if (<= (+ at (length del)) pos) (cl-incf move (- (length ins) (length del)))
                  ;; Within text that is gone: where that was.
                  (cl-decf move (- pos at))))
    (+ pos move)))

(defun strata-machine--texts ()
  "The text shown and the document's text of now: (SHOWN . NOW)."
  (cons (buffer-substring-no-properties (point-min) (point-max))
        (with-current-buffer strata-machine--target
          (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max))))))

(defun strata-machine--restore (text what)
  "Make the document's text TEXT, as an edit; WHAT names what came back."
  (let ((target strata-machine--target))
    (when (equal text (cdr (strata-machine--texts))) (user-error "%s is like this now" what))
    (with-current-buffer target (strata--make-text text))
    (strata-machine-refresh)
    (message "%s is as it was then again; undo in %s, or strata's list, takes that back" what (buffer-name target))))

(defun strata-machine-restore (begin end)
  "Make the region BEGIN to END in the document what is shown here.
Without a region the whole document, after a question.  It is an edit like
any other: what was there before is in the record."
  (interactive (if (use-region-p) (list (region-beginning) (region-end)) (list nil nil)) strata-machine-mode)
  (strata-machine--check)
  (cond (begin
         (let ((texts (strata-machine--texts)))
           (strata-machine--restore (strata-machine-piece (car texts) (cdr texts) begin end) "The region"))
         (deactivate-mark))
        ((= strata-machine--seq strata-machine--last) (user-error "This is the present"))
        ((y-or-n-p (format "Make all of %s as it was then? " (buffer-name strata-machine--target)))
         (strata-machine--restore (car (strata-machine--texts)) (buffer-name strata-machine--target)))))

(defun strata-machine--section ()
  "The bounds of the section, function or paragraph at point: (BEGIN . END)."
  (or (and (derived-mode-p 'outline-mode)
           (save-excursion
             (ignore-errors
               (outline-back-to-heading t)
               (cons (point) (progn (outline-end-of-subtree) (min (point-max) (1+ (point))))))))
      (and (derived-mode-p 'prog-mode) (bounds-of-thing-at-point 'defun))
      (bounds-of-thing-at-point 'paragraph)
      (user-error "No section here")))

(defun strata-machine-restore-section ()
  "Make the section at point in the document what is shown here.
A section is a heading with all below it, a function, or else a paragraph.
If the document still has a section that begins with the same line, all of
that one is replaced, also what came to its end since."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let* ((bounds (strata-machine--section)) (texts (strata-machine--texts))
         (line (save-excursion (goto-char (car bounds)) (buffer-substring-no-properties (point) (line-end-position))))
         (there (strata-machine-place-now (car texts) (cdr texts) (car bounds)))
         ;; The same section as it is now, if it is still there.
         (now (with-current-buffer strata-machine--target
                (save-excursion
                  (save-restriction
                    (widen)
                    (goto-char (min there (point-max)))
                    (and (bolp) (equal line (buffer-substring-no-properties (point) (line-end-position)))
                         (ignore-errors (strata-machine--section))))))))
    (strata-machine--restore
     (if (and now (= (car now) there))
         (concat (substring (cdr texts) 0 (1- (car now)))
                 (buffer-substring-no-properties (car bounds) (cdr bounds))
                 (substring (cdr texts) (1- (cdr now))))
       (strata-machine-piece (car texts) (cdr texts) (car bounds) (cdr bounds)))
     "The section")))

(defun strata-machine-copy (begin end)
  "Copy the region BEGIN to END as it was, or without one the whole text."
  (interactive (if (use-region-p) (list (region-beginning) (region-end)) (list (point-min) (point-max))) strata-machine-mode)
  (kill-new (buffer-substring-no-properties begin end))
  (deactivate-mark)
  (message "Copied %d characters as they were" (- end begin)))

;;;; Around it

(defun strata-machine-here-now ()
  "Go to the place in the present document that is at point here."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let* ((point (point)) (seq strata-machine--seq) (last strata-machine--last) (doc strata-machine--doc)
         (text (buffer-substring-no-properties (point-min) (point-max)))
         (place (if (> (- last seq) 20000) nil
                  (with-temp-buffer
                    (insert text)
                    (let ((here (copy-marker point)) (strata-machine--doc doc))
                      (unless (eq 'whole (strata-machine--travel seq last nil)) (marker-position here)))))))
    (pop-to-buffer strata-machine--target '((display-buffer-use-some-window) (inhibit-same-window . t)))
    (when place (goto-char (min place (point-max))) (recenter))))

(defun strata-machine-timeline ()
  "Show the timeline of the document: who changed what."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((target strata-machine--target))
    (strata-machine-quit)
    (with-current-buffer target (call-interactively #'strata-timeline))))

(defun strata-machine-versions ()
  "Look at a version of the file that a backend keeps: older ones, too."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (with-current-buffer strata-machine--target (call-interactively #'strata-versions)))

(defun strata-machine-refresh ()
  "Read the record again: what was done since is there to go to."
  (interactive nil strata-machine-mode)
  (strata-machine--check)
  (let ((document (with-current-buffer strata-machine--target (strata-document))))
    (ignore document)
    (dolist (store strata--open) (strata-store-flush store t))
    (setq strata-machine--last (or (caar (sqlite-select (strata-store-handle (strata-machine--store))
                                                        "SELECT max(seq) FROM step WHERE doc = ?" (list strata-machine--doc)))
                                   0)
          strata-machine--who (strata-store-who (strata-machine--store))
          strata-machine--stops nil strata-machine--stops-before nil)
    (strata-machine--read-stops)
    (strata-machine--read-buckets)
    (setq strata-machine--step (car (strata-store-steps (strata-machine--store) strata-machine--doc
                                                       strata-machine--seq strata-machine--seq)))
    (strata-machine--tell)))

(defun strata-machine-quit ()
  "Leave the time machine: back to the document as it is."
  (interactive)
  (strata-machine--check)
  (let ((target strata-machine--target) (rail strata-machine--rail) (buffer (current-buffer))
        (window (get-buffer-window (current-buffer) t)))
    (strata-machine--stop-playing)
    (when (buffer-live-p rail)
      (when-let* ((side (get-buffer-window rail t))) (delete-window side))
      (kill-buffer rail))
    (when (and window (buffer-live-p target))
      (select-window window)
      (set-window-buffer window target))
    (kill-buffer buffer)
    (unless (cl-some (lambda (other) (buffer-local-value 'strata-machine-mode other)) (buffer-list))
      (remove-hook 'window-buffer-change-functions #'strata-machine--tidy))))

;;;; The mode

(defvar strata-machine-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "p" #'strata-machine-older)
    (define-key map "n" #'strata-machine-newer)
    (define-key map (kbd "M-p") #'strata-machine-older-same)
    (define-key map (kbd "M-n") #'strata-machine-newer-same)
    (define-key map "," #'strata-machine-older-edit)
    (define-key map "." #'strata-machine-newer-edit)
    (define-key map "(" #'strata-machine-day-back)
    (define-key map ")" #'strata-machine-day-forward)
    (define-key map "<" #'strata-machine-beginning)
    (define-key map ">" #'strata-machine-now)
    (define-key map "t" #'strata-machine-to-time)
    (define-key map "/" #'strata-machine-search)
    (define-key map (kbd "TAB") #'strata-machine-place)
    (define-key map "x" #'strata-machine-play)
    (define-key map "m" #'strata-machine-mark)
    (define-key map "=" #'strata-machine-diff)
    (define-key map "r" #'strata-machine-restore)
    (define-key map "s" #'strata-machine-restore-section)
    (define-key map "w" #'strata-machine-copy)
    (define-key map (kbd "RET") #'strata-machine-here-now)
    (define-key map "T" #'strata-machine-timeline)
    (define-key map "v" #'strata-machine-versions)
    (define-key map "d" #'strata-machine-folder)
    (define-key map "g" #'strata-machine-refresh)
    (define-key map "?" #'strata-machine-menu)
    (define-key map "q" #'strata-machine-quit)
    map)
  "Keys in the time machine.")

(define-minor-mode strata-machine-mode
  "A document as it was at a moment that you move.
\\{strata-machine-mode-map}"
  :lighter " in time"
  (unless strata-machine-mode
    (strata-machine--stop-playing)))

(autoload 'strata-machine-menu "strata-menu" nil t)

;;;###autoload
(defun strata-time-machine ()
  "Show this document as it was, and move through its past.
From the list of turns or the timeline: beginning after the turn at point."
  (interactive)
  (let* ((listed (derived-mode-p 'strata-list-mode))
         (target (if listed strata--target (or (buffer-base-buffer) (current-buffer))))
         (document (or (with-current-buffer target (strata-document))
                       (user-error "Strata keeps no record of %s" (buffer-name target))))
         (doc (strata-doc-id document))
         (begin (and listed (not strata--everywhere)
                     (ignore-errors (cl-reduce #'max (strata--seqs (list (strata--turn)) doc)))))
         (text (with-current-buffer target (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
         (mode (buffer-local-value 'major-mode target))
         (point (with-current-buffer target (point)))
         (start (and (get-buffer-window target) (window-start (get-buffer-window target))))
         (buffer (get-buffer-create (format "*%s in time*" (buffer-name target))))
         (store (strata--store)))
    (dolist (open strata--open) (strata-store-flush open t))
    (when listed (strata-quit))
    (with-current-buffer buffer
      (when strata-machine-mode (strata-machine--stop-playing))
      (when (buffer-live-p strata-machine--rail) (kill-buffer strata-machine--rail))
      ;; It is in the record already.
      (let ((inhibit-read-only t) (strata--busy t)) (erase-buffer) (insert text))
      (delay-mode-hooks (funcall mode))
      ;; The mode's hooks are not run, so its colours are asked for here.
      (font-lock-mode 1)
      (setq buffer-read-only t truncate-lines (buffer-local-value 'truncate-lines target)
            strata-machine--target target strata-machine--doc doc
            strata-machine--last (or (caar (sqlite-select (strata-store-handle store) "SELECT max(seq) FROM step WHERE doc = ?" (list doc))) 0)
            strata-machine--first (or (caar (sqlite-select (strata-store-handle store)
                                                           "SELECT min(seq) FROM step WHERE doc = ? AND kind IN ('base', 'goto')" (list doc)))
                                      1)
            strata-machine--seq strata-machine--last
            strata-machine--who (strata-store-who store)
            strata-machine--stops nil strata-machine--stops-before nil strata-machine--marked nil)
      (set-buffer-modified-p nil)
      (strata-machine-mode 1)
      (strata-machine--read-stops)
      (strata-machine--read-buckets)
      (setq strata-machine--step (car (strata-store-steps store doc strata-machine--seq strata-machine--seq)))
      (goto-char (min point (point-max))))
    (pop-to-buffer-same-window buffer)
    (when start (set-window-start (selected-window) (min start (point-max)) t))
    (add-hook 'window-buffer-change-functions #'strata-machine--tidy)
    (strata-machine--rail-open)
    ;; What the turn that led here changed is marked, as at any moment.
    (let ((seq (or begin strata-machine--seq)))
      (strata-machine--show-turn seq))
    (message "%s" (substitute-command-keys
                   "The time machine: \\[strata-machine-older] the turn before, \\[strata-machine-menu] all keys, \\[strata-machine-quit] back to the present"))))

;;;; A folder in time

(defface strata-machine-gone '((t :inherit error))
  "A file that was there at the moment shown and is not there now." :group 'strata-machine)

(defvar-local strata-machine-folder--directory nil "The folder shown.")
(defvar-local strata-machine-folder--time nil "The moment shown, in milliseconds; nil for now.")

(defun strata-machine-folder-rows (store directory ms)
  "What STORE knows of the files under DIRECTORY at the time MS, in milliseconds.
A list of plists in the order of the names, one for each file: :file, :doc,
:seq its last step up to then (nil if the file came later), :time and :who
of that step, :since the edits made after it, and :gone if the file is not
there now."
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (handle (strata-store-handle store)) (files (make-hash-table :test #'equal)) rows)
    (pcase-dolist (`(,doc ,file) (sqlite-select handle "SELECT id, file FROM doc WHERE file IS NOT NULL ORDER BY id"))
      (let ((file (expand-file-name (strata-store--text file))))
        (when (string-prefix-p directory file)
          (pcase-let* ((`(,seq ,time ,who)
                        (car (sqlite-select handle "SELECT seq, time, who FROM step WHERE doc = ? AND time <= ? ORDER BY seq DESC LIMIT 1"
                                            (list doc ms))))
                       (since (caar (sqlite-select handle "SELECT count(*) FROM step WHERE doc = ? AND time > ? AND ins IS NOT NULL"
                                                   (list doc ms))))
                       (old (gethash file files)))
            ;; A file begun more than once: what was changed last counts.
            (when (or (null old) (> (or time 0) (or (plist-get old :time) 0)))
              (puthash file (list :file file :doc doc :seq seq :time time :who who
                                  :since (+ (or since 0) (if old (plist-get old :since) 0))
                                  :gone (not (file-exists-p file)))
                       files))))))
    (maphash (lambda (_ row) (push row rows)) files)
    (sort rows (lambda (a b) (string< (plist-get a :file) (plist-get b :file))))))

(defun strata-machine-folder--moment ()
  "The moment shown, in milliseconds."
  (or strata-machine-folder--time (strata--now)))

(defun strata-machine-folder--draw ()
  "Draw the folder as it was at the moment shown."
  (dolist (store strata--open) (strata-store-flush store t))
  (let* ((store (strata--store)) (who (strata-store-who store)) (directory strata-machine-folder--directory)
         (ms (strata-machine-folder--moment))
         (rows (strata-machine-folder-rows store directory ms))
         (there (cl-remove-if-not (lambda (row) (plist-get row :seq)) rows))
         (later (cl-remove-if (lambda (row) (plist-get row :seq)) rows))
         (width (min 48 (max 12 (cl-loop for row in rows maximize (string-width (file-relative-name (plist-get row :file) directory))))))
         (line (line-number-at-pos)) (inhibit-read-only t) (system-time-locale "C"))
    (erase-buffer)
    (dolist (row there)
      (let* ((author (gethash (plist-get row :who) who)) (gone (plist-get row :gone)) (since (plist-get row :since)))
        (insert (propertize
                 (concat (if gone (propertize " ✗ " 'face 'strata-machine-gone) (if (> since 0) (propertize " ● " 'face 'warning) "   "))
                         (propertize (truncate-string-to-width (file-relative-name (plist-get row :file) directory) width nil ?\s "…")
                                     'face (if gone 'strata-machine-gone 'default))
                         "  "
                         (propertize (format "%-22s" (cond (gone "gone since")
                                                           ((> since 0) (format "%d edit%s since" since (if (= since 1) "" "s")))
                                                           (t "as it is now")))
                                     'face (cond (gone 'strata-machine-gone) ((> since 0) 'warning) (t 'shadow)))
                         (propertize (format-time-string "%a %-d %b %H:%M  " (/ (plist-get row :time) 1000)) 'face 'shadow)
                         (if author (propertize (strata--name author)
                                                'face (list :foreground (let ((strata-machine--who who)) (strata-machine--colour author))))
                           ""))
                 'strata-machine-row row)
                "\n")))
    (when later
      (insert "\n" (propertize (format "Not there yet (%d)\n" (length later)) 'face 'shadow))
      (dolist (row later)
        (insert (propertize (concat "   " (file-relative-name (plist-get row :file) directory)) 'face 'shadow 'strata-machine-row row) "\n")))
    (when (null rows) (insert (propertize "\n  The record has no file of this folder.\n" 'face 'shadow)))
    (goto-char (point-min)) (forward-line (1- line))
    (unless (get-text-property (line-beginning-position) 'strata-machine-row) (goto-char (point-min)))
    (set-buffer-modified-p nil)
    (setq header-line-format
          (concat " " (propertize (abbreviate-file-name directory) 'face 'bold)
                  (propertize " · " 'face 'shadow)
                  (if strata-machine-folder--time
                      (concat (propertize (format-time-string "%a %-d %b %Y %H:%M" (/ ms 1000)) 'face 'bold)
                              (propertize (format " · %s" (strata-machine--ago ms)) 'face 'shadow))
                    (propertize "Now" 'face 'bold))
                  (propertize (format " · %d file%s, %d gone since, %d changed since   │  "
                                      (length there) (if (= 1 (length there)) "" "s")
                                      (cl-count-if (lambda (row) (plist-get row :gone)) there)
                                      (cl-count-if (lambda (row) (and (not (plist-get row :gone)) (> (plist-get row :since) 0))) there))
                              'face 'shadow)
                  (substitute-command-keys
                   "\\[strata-machine-folder-open] open · \\[strata-machine-folder-restore] bring back · \\[strata-machine-folder-diff] diff · \\[strata-machine-folder-day-back] \\[strata-machine-folder-day-forward] day · \\[strata-machine-folder-to-time] time · \\[quit-window] close")))))

(defun strata-machine-folder--row ()
  "The file of the line at point, as `strata-machine-folder-rows' gives it."
  (or (get-text-property (line-beginning-position) 'strata-machine-row) (user-error "No file on this line")))

(defun strata-machine-folder--text (row)
  "The text of the file of ROW at the moment shown."
  (unless (plist-get row :seq) (user-error "This file was not there yet"))
  (strata-text-at (strata--store) (plist-get row :doc) (plist-get row :seq)))

(defun strata-machine-folder-open ()
  "Show the file at point as it was at the moment shown.
A file that is still there in the time machine, one that is gone as a text
to read."
  (interactive nil strata-machine-folder-mode)
  (let* ((row (strata-machine-folder--row)) (file (plist-get row :file)) (time strata-machine-folder--time)
         (text (strata-machine-folder--text row)))
    (if (plist-get row :gone)
        (let ((buffer (get-buffer-create (format "*%s as it was*" (file-name-nondirectory file))))
              (mode (nth 2 (strata-store-doc (strata--store) (plist-get row :doc))))
              (key (substitute-command-keys "\\[strata-machine-folder-restore]")))
          (with-current-buffer buffer
            (let ((inhibit-read-only t) (strata--busy t)) (erase-buffer) (insert text))
            (let ((mode (if (stringp mode) (intern mode) mode)))
              (when (and mode (symbolp mode) (fboundp mode)) (delay-mode-hooks (funcall mode)) (font-lock-mode 1)))
            (setq buffer-read-only t)
            (set-buffer-modified-p nil)
            (goto-char (point-min)))
          (pop-to-buffer buffer)
          (message "%s is gone; this is its text of then.  In the folder, %s writes the file again"
                   (file-name-nondirectory file) key))
      (pop-to-buffer-same-window (find-file-noselect file))
      (strata-time-machine)
      (when time (strata-machine--go-to-time time)))))

(defun strata-machine-folder-restore ()
  "Make the file at point what it was at the moment shown.
A file that is gone is written again.  One that is there is changed in its
buffer, by an edit that can be undone, and not saved."
  (interactive nil strata-machine-folder-mode)
  (let* ((row (strata-machine-folder--row)) (file (plist-get row :file)) (name (file-name-nondirectory file))
         (text (strata-machine-folder--text row)))
    (cond ((file-exists-p file)
           (let ((buffer (find-file-noselect file)))
             (when (equal text (with-current-buffer buffer (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
               (user-error "%s is like this now" name))
             (when (y-or-n-p (format "Make all of %s as it was then? " name))
               (with-current-buffer buffer (strata--make-text text))
               (strata-machine-folder--draw)
               (message "%s is as it was then; it is not saved, and undo there takes that back" name))))
          ((y-or-n-p (format "Write %s again, as it was then? " name))
           (make-directory (file-name-directory file) t)
           ;; Never over a file that has come to be there meanwhile.
           (let ((coding-system-for-write 'utf-8-emacs-unix)) (write-region text nil file nil 'silent nil 'excl))
           (strata-machine-folder--draw)
           (message "%s is there again" name)))))

(defun strata-machine-folder-diff ()
  "Show what differs between the file at point then and now."
  (interactive nil strata-machine-folder-mode)
  (let* ((row (strata-machine-folder--row)) (file (plist-get row :file)) (text (strata-machine-folder--text row))
         (now (cond ((get-file-buffer file)
                     (with-current-buffer (get-file-buffer file)
                       (save-restriction (widen) (buffer-substring-no-properties (point-min) (point-max)))))
                    ((file-exists-p file) (with-temp-buffer (insert-file-contents file) (buffer-string)))
                    (t "")))
         (old (generate-new-buffer " *then*")) (new (generate-new-buffer " *now*")))
    (unwind-protect
        (progn
          (when (equal text now) (user-error "The two are the same"))
          (with-current-buffer old (insert text))
          (with-current-buffer new (insert now))
          (require 'diff)
          (pop-to-buffer (diff-no-select old new "-u" t (get-buffer-create "*strata diff*")))
          (let ((inhibit-read-only t))
            (save-excursion
              (goto-char (point-min))
              (when (looking-at-p "diff ") (delete-region (point) (line-beginning-position 2)))
              (while (re-search-forward "^\\(---\\|\\+\\+\\+\\) #<buffer +\\*\\(.*\\)\\*>$" nil t)
                (replace-match (concat "\\1 " (file-name-nondirectory file) ", \\2"))))
            (set-buffer-modified-p nil)))
      (kill-buffer old) (kill-buffer new))))

(defun strata-machine-folder--go (ms)
  "Show the folder as it was at the time MS; the present if that is not past."
  (setq strata-machine-folder--time (and ms (< ms (strata--now)) ms))
  (strata-machine-folder--draw))

(defun strata-machine-folder-day-back (&optional days)
  "Show the folder as it was a day before the moment shown, or DAYS days."
  (interactive "p" strata-machine-folder-mode)
  (strata-machine-folder--go (- (strata-machine-folder--moment) (* 86400000 (or days 1)))))

(defun strata-machine-folder-day-forward (&optional days)
  "Show the folder as it was a day after the moment shown, or DAYS days."
  (interactive "p" strata-machine-folder-mode)
  (strata-machine-folder-day-back (- (or days 1))))

(defun strata-machine-folder-to-time (input)
  "Show the folder as it was at the time INPUT names.
See `strata-machine-read-time'."
  (interactive (list (read-string "As it was at (14:30, yesterday 9:00, -2h, 2026-12-24 10:00): ")) strata-machine-folder-mode)
  (strata-machine-folder--go (truncate (* 1000 (strata-machine-read-time input)))))

(defun strata-machine-folder-now ()
  "Show the folder as it is in the record now."
  (interactive nil strata-machine-folder-mode)
  (strata-machine-folder--go nil))

(defun strata-machine-folder-refresh ()
  "Read the record again."
  (interactive nil strata-machine-folder-mode)
  (strata-machine-folder--draw))

(defvar strata-machine-folder-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'strata-machine-folder-open)
    (define-key map "r" #'strata-machine-folder-restore)
    (define-key map "=" #'strata-machine-folder-diff)
    (define-key map "(" #'strata-machine-folder-day-back)
    (define-key map ")" #'strata-machine-folder-day-forward)
    (define-key map "t" #'strata-machine-folder-to-time)
    (define-key map ">" #'strata-machine-folder-now)
    (define-key map "g" #'strata-machine-folder-refresh)
    map)
  "Keys in a folder shown as it was.")

(define-derived-mode strata-machine-folder-mode special-mode "Strata-Folder"
  "The files of a folder as the record had them at a moment that you move.
\\{strata-machine-folder-mode-map}"
  (setq truncate-lines t)
  (buffer-disable-undo))

;;;###autoload
(defun strata-machine-folder (directory &optional ms)
  "Show the files of DIRECTORY as the record had them at the time MS.
MS is in milliseconds; nil is now.  Called from a key: the project of the
current file, or with a prefix argument a folder that is asked for; in the
time machine at the moment shown there.  Files that are gone since are
there to be read and to be written again."
  (interactive
   (let* ((machine (and (bound-and-true-p strata-machine-mode) (buffer-live-p strata-machine--target)))
          (default-directory (if machine (buffer-local-value 'default-directory strata-machine--target) default-directory)))
     (list (if current-prefix-arg (read-directory-name "Folder as it was: ")
             (or (when-let* ((project (project-current nil))) (project-root project)) default-directory))
           (and machine (< strata-machine--seq strata-machine--last) (plist-get strata-machine--step :time)))))
  (let* ((directory (file-name-as-directory (expand-file-name directory)))
         (buffer (get-buffer-create (format "*%s in time*" (file-name-nondirectory (directory-file-name directory))))))
    (strata--store)
    (with-current-buffer buffer
      (unless (derived-mode-p 'strata-machine-folder-mode) (strata-machine-folder-mode))
      (setq strata-machine-folder--directory directory default-directory directory
            strata-machine-folder--time (and ms (< ms (strata--now)) ms))
      (strata-machine-folder--draw)
      (goto-char (point-min)))
    (pop-to-buffer-same-window buffer)))

(provide 'strata-machine)
;;; strata-machine.el ends here
