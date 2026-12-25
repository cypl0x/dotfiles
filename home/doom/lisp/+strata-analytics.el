;;; lisp/+strata-analytics.el --- Who wrote what: strata's record in figures -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The analytics page about strata's record of every edit (M-x
;; +strata/analytics, SPC v s, the key - on the other pages):
;;
;;   figures      edits, characters written, how much of them is still there,
;;                the share of agents, turns, documents, the record's size
;;   suggestions  what should be looked at, the most worth it first
;;   who wrote when   you above the line, agents and the others below it
;;   when         weekday × hour, for you and for the agents
;;   authors      what each wrote, and what became of it: still there, removed
;;                by the author, written over by someone else
;;   who removed whose   a table of authors by authors
;;   documents    the most changed, with the share of each kind of author
;;   turns        how large they are, yours beside the agents'
;;   by what      the commands and tools the edits came from
;;   the record   its size, what it grows by, how long a write takes
;;
;; s is the scope (every document, those of the project, the one you came
;; from), r the range (a day, 7, 30 days, all).  RET on a suggestion or a
;; document goes there.  The mouse on a chart says what a mark stands for.
;;
;; The figures are worked out in an Emacs of its own (+strata-analytics-data.el),
;; which reads the record and never writes it: this one only draws them.  They
;; are lengths and places, no text.  An agent is its model, since one
;; conversation says little about the next.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'color)
(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+analytics-suggest (expand-file-name "+analytics-suggest" directory))
    (require '+strata-analytics-data (expand-file-name "+strata-analytics-data" directory))))

(defvar strata-directory)
(defvar strata-turn-pauses)
(defvar strata-timeline-colours)
(declare-function project-root "project" (project))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))

(defconst +strata-analytics--directory
  (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file) buffer-file-name default-directory))
  "Where this file is: the one that reads the record is beside it.")

(defvar +strata-analytics-dismissed-file
  (expand-file-name "strata-suggestions.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the ids of dismissed suggestions are kept.")

(defvar +strata-analytics-days 7 "The range a new page has, in days; nil is all.")

(defvar-local +strata-analytics--days nil "The page's range in days; nil is all.")
(defvar-local +strata-analytics--scope 'all "The page's scope: `all', `project' or `document'.")
(defvar-local +strata-analytics--file nil "The file of the document you came from.")
(defvar-local +strata-analytics--root nil "The directory of the project you came from.")
(defvar-local +strata-analytics--data nil "The figures shown, a plist; nil before they came.")
(defvar-local +strata-analytics--process nil "The Emacs that reads the record.")
(defvar-local +strata-analytics--state nil "What to say in place of figures.")

;;;; Reading

(defun +strata-analytics--database ()
  "The file of strata's record."
  (expand-file-name "strata.sqlite" (if (boundp 'strata-directory) strata-directory "~/.local/state/strata/")))

(defun +strata-analytics--under ()
  "What the scope limits the record to: a file, a directory, or nil."
  (pcase +strata-analytics--scope
    ('document +strata-analytics--file)
    ('project (and +strata-analytics--root (file-name-as-directory +strata-analytics--root)))))

(defun +strata-analytics--took (page output)
  "Show in PAGE what the reading Emacs printed, OUTPUT."
  (when (buffer-live-p page)
    (with-current-buffer page
      (let ((data (and (string-match "^(:.*)$" output) (ignore-errors (car (read-from-string (match-string 0 output)))))))
        (setq +strata-analytics--data (and data (not (plist-get data :error)) data)
              +strata-analytics--state
              (cond ((null data) (format "The record could not be read: %s"
                                         (truncate-string-to-width (string-clean-whitespace output) 200 nil nil "…")))
                    ((plist-get data :error) (format "The record could not be read: %s" (plist-get data :error)))))
        (+strata-analytics-redraw)))))

(defun +strata-analytics--read ()
  "Have the record read in another Emacs; the page is drawn when it is done."
  (when (process-live-p +strata-analytics--process) (delete-process +strata-analytics--process))
  (let ((file (+strata-analytics--database)) (page (current-buffer)) (output ""))
    (if (not (file-readable-p file))
        (setq +strata-analytics--data nil
              +strata-analytics--state (format "There is no record yet at %s (SPC v R starts recording)." (abbreviate-file-name file)))
      (setq +strata-analytics--state "Reading the record…"
            +strata-analytics--process
            (let ((default-directory (file-name-as-directory (expand-file-name "~")))
                  (print-length nil) (print-level nil))
              (make-process
               :name "strata-analytics" :noquery t :connection-type 'pipe :buffer nil
               :command (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                              "-l" (expand-file-name "+strata-analytics-data.el" +strata-analytics--directory)
                              "--eval" (prin1-to-string
                                        `(setq +strata-analytics-request ',(list file +strata-analytics--days (+strata-analytics--under))
                                               ,@(and (boundp 'strata-turn-pauses)
                                                      `(+strata-analytics-pauses ',strata-turn-pauses))))
                              "-f" "+strata-analytics-batch")
               :filter (lambda (_process text) (setq output (concat output text)))
               :sentinel (lambda (process _event)
                           (unless (process-live-p process)
                             ;; One that was stopped for a newer one says nothing.
                             (when (and (buffer-live-p page) (eq process (buffer-local-value '+strata-analytics--process page)))
                               (+strata-analytics--took page output))))))))
    (+strata-analytics-redraw)))

;;;; Colours and numbers

(defun +strata-analytics--theme (face attribute fallback)
  "ATTRIBUTE of FACE as a colour, or FALLBACK."
  (let ((colour (face-attribute face attribute nil t)))
    (if (and (stringp colour) (not (string-prefix-p "unspecified" colour))) colour fallback)))

(defun +strata-analytics--palette ()
  "The colours of a chart, from the theme: a plist :fg :bg :dim :line :warn."
  (list :fg (+strata-analytics--theme 'default :foreground "#bbc2cf")
        :bg (+strata-analytics--theme 'default :background "#242730")
        :dim (+strata-analytics--theme 'shadow :foreground "#5b6268")
        :warn (+strata-analytics--theme 'warning :foreground "#ecbe7b")))

(defun +strata-analytics--colours (data)
  "The colour of each author of DATA: an alist of key and colour.
You have the colour of the timeline, the agents its colours in the order of
their names, so that one keeps its colour whatever the range; the others are
grey.  An agent beyond the last colour is grey too."
  (let* ((light (eq (frame-parameter nil 'background-mode) 'light))
         (colours (if (boundp 'strata-timeline-colours) strata-timeline-colours
                    '("#61afef" "#e5a04b" "#c678dd" "#56b6c2" "#e06c75" "#98c379")))
         (agents (sort (cl-loop for (key . _) in (plist-get data :authors) when (eq (car key) 'agent) collect (cdr key)) #'string<)))
    (cl-loop for (key . _) in (plist-get data :authors)
             collect (cons key
                           (pcase (car key)
                             ('user (if light "#4a5a70" "#b8c4d6"))
                             ('agent (let ((colour (nth (seq-position agents (cdr key)) colours)))
                                       (cond ((null colour) "#7f8793") (light (color-darken-name colour 25)) (t colour))))
                             ('program "#8a8f98")
                             (_ "#676c75"))))))

(defun +strata-analytics--svg-p ()
  "Whether charts can be drawn."
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun +strata-analytics--width ()
  "The width of a chart, in pixels."
  (max 420 (min 1040 (- (window-body-width (get-buffer-window nil t) t) 40))))

(defalias '+strata-analytics--number #'+strata-analytics--n)

(defun +strata-analytics--short (n)
  "N as short as it can be told: 950, 3.2k, 41k, 1.2M."
  (cond ((< n 1000) (format "%d" n)) ((< n 10000) (format "%.1fk" (/ n 1000.0)))
        ((< n 1000000) (format "%.0fk" (/ n 1000.0))) (t (format "%.1fM" (/ n 1e6)))))

(defun +strata-analytics--name (key)
  "The author KEY as one says it."
  (cdr key))

(defun +strata-analytics--insert-svg (svg alt &optional map)
  "Insert the chart SVG; ALT stands for it as text.
A chart has no ground of its own: the page's shows through, whatever a
theme or a mode made of it.
MAP says what the mouse is told on which part: ((X0 Y0 X1 Y1 TEXT) …)."
  (insert "  ")
  (insert-image (apply #'svg-image svg :ascent 'center
                       (and map (list :map (cl-loop for (x0 y0 x1 y1 text) in map for i from 0
                                                    collect (list (cons 'rect (cons (cons (round x0) (round y0)) (cons (round x1) (round y1))))
                                                                  (intern (format "area-%d" i))
                                                                  (list 'help-echo text))))))
                alt)
  (insert "\n"))

(defun +strata-analytics--legend (items)
  "Insert a line that names ITEMS, a list of (COLOUR . NAME)."
  (insert "  ")
  (pcase-dolist (`(,colour . ,name) items)
    (insert (propertize "■ " 'face (list :foreground colour)) (propertize name 'face 'shadow) "   "))
  (insert "\n"))

;;;; The charts

(defun +strata-analytics--slots (data)
  "The hours or days of DATA without a gap: ((TIME (KEY . N) …) …)."
  (let* ((stream (plist-get data :stream)) (hourly (plist-get data :hourly)) (step (if hourly 3600 86400)) out)
    (when stream
      (let ((at (caar stream)) (end (caar (last stream))))
        (while (and (<= at end) (< (length out) 400))
          (push (or (assoc at stream) (list at)) out)
          ;; Past the next one by half a step, and back to where it begins: a
          ;; day of 23 or 25 hours is a day too.
          (setq at (+strata-analytics--bucket (+ at (* 1.5 step)) hourly)))))
    (nreverse out)))

(defun +strata-analytics--side (cells side)
  "Of CELLS, ((KEY . N) …), those above the line (SIDE `up') or below it."
  (seq-filter (lambda (cell) (eq (eq (caar cell) 'user) (eq side 'up))) cells))

(defun +strata-analytics--stream (data colours)
  "Draw who changed how much when in DATA: you above the line, the rest below.
COLOURS is the alist of `+strata-analytics--colours'."
  (let* ((slots (+strata-analytics--slots data)) (hourly (plist-get data :hourly))
         (sum (lambda (cells) (apply #'+ (mapcar #'cdr cells))))
         (up (mapcar (lambda (slot) (funcall sum (+strata-analytics--side (cdr slot) 'up))) slots))
         (down (mapcar (lambda (slot) (funcall sum (+strata-analytics--side (cdr slot) 'down))) slots))
         (high (max 1 (apply #'max (append up down))))
         (label (lambda (at) (let ((system-time-locale "C")) (format-time-string (if hourly "%a %H:00" "%a %-d %b") at)))))
    (if (not (+strata-analytics--svg-p))
        (insert (format "  you      %s  most %s\n  others   %s  most %s\n  %s – %s, %s\n"
                        (+analytics-suggest-spark up 0 high) (+strata-analytics--short (apply #'max up))
                        (+analytics-suggest-spark down 0 high) (+strata-analytics--short (apply #'max down))
                        (funcall label (caar slots)) (funcall label (caar (last slots)))
                        (if hourly "by the hour" "by the day")))
      (let* ((p (+strata-analytics--palette)) (w (+strata-analytics--width)) (h 236) (left 46) (top 14) (bottom (- h 22))
             ;; The line lies where the two sides need it: one scale, and no half left empty.
             (most-up (max 1 (apply #'max up))) (most-down (max 1 (apply #'max down)))
             (room (- bottom top 8.0))
             (above (max 30.0 (min (- room 30) (* room (/ (float most-up) (+ most-up most-down))))))
             (middle (+ top 4 above)) (scale (min (/ above most-up) (/ (- room above) most-down)))
             (n (length slots))
             (step (/ (float (- w left 8)) (max 1 n))) (bar (max 1.5 (min 34 (- step 2))))
             (svg (svg-create w h)) map (every (max 1 (ceiling (/ 74.0 step)))))
        ;; Half and all of the most, on the sides that reach it.
        (dolist (share '(0.5 1.0))
          (pcase-dolist (`(,sign . ,most) (list (cons -1 most-up) (cons 1 most-down)))
            (when (and (>= most (* share high)) (> (* share high scale) 12))
              (let ((y (+ middle (* sign share high scale))))
                (svg-line svg left y (- w 8) y :stroke (plist-get p :dim) :stroke-width 0.5 :opacity 0.35)
                (svg-text svg (+strata-analytics--short (* share high)) :x (- left 6) :y (+ y 4)
                          :font-size 10 :fill (plist-get p :dim) :text-anchor "end")))))
        (cl-loop
         for (at . cells) in slots for i from 0
         for x = (+ left (* i step) (/ (- step bar) 2))
         do (dolist (side '(up down))
              (let ((y middle))
                (dolist (cell (sort (copy-sequence (+strata-analytics--side cells side))
                                    ;; In one order everywhere: agents next to the line, by name.
                                    (lambda (a b) (string< (format "%s%s" (if (eq (caar a) 'agent) 0 1) (cdar a))
                                                           (format "%s%s" (if (eq (caar b) 'agent) 0 1) (cdar b))))))
                  (let ((height (max 1.5 (* scale (cdr cell)))))
                    (svg-rectangle svg x (if (eq side 'up) (- y height) y) bar (max 0.5 (- height 1)) :rx (min 2 (/ bar 3))
                                   :fill (alist-get (car cell) colours "#676c75" nil #'equal))
                    (setq y (if (eq side 'up) (- y height) (+ y height)))))))
         (when cells
           (push (list (+ left (* i step)) top (+ left (* (1+ i) step)) bottom
                       (format "%s: %s" (funcall label at)
                               (mapconcat (lambda (cell) (format "%s %s" (+strata-analytics--name (car cell)) (+strata-analytics--number (cdr cell))))
                                          (sort (copy-sequence cells) (lambda (a b) (> (cdr a) (cdr b)))) ", ")))
                 map))
         (when (zerop (mod i every))
           (svg-text svg (funcall label at) :x (+ left (* i step) (/ step 2)) :y (- h 6)
                     :font-size 10 :fill (plist-get p :dim) :text-anchor "middle")))
        (svg-line svg left middle (- w 8) middle :stroke (plist-get p :dim) :stroke-width 1)
        (+strata-analytics--insert-svg svg "[who changed how much when]" map)))
    (insert (propertize (format "  characters written and removed %s: you above the line, agents and the others below, on one scale\n"
                                (if hourly "an hour" "a day"))
                        'face 'shadow))))

(defun +strata-analytics--rhythm (data colours)
  "Draw when DATA's edits were made, weekday by hour, for you and the agents.
COLOURS is the alist of `+strata-analytics--colours'."
  (let* ((grids (plist-get data :rhythm)) (names '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun"))
         (titles '("you" "agents"))
         (hues (list (alist-get '(user . "you") colours "#b8c4d6" nil #'equal)
                     (or (cdr (seq-find (lambda (c) (eq (caar c) 'agent)) colours)) "#61afef"))))
    (if (not (+strata-analytics--svg-p))
        (cl-loop for grid in grids for title in titles
                 do (insert (format "  %s, most in an hour: %d edits\n" title (seq-max grid)))
                 (dotimes (d 7)
                   (insert (format "  %s  " (nth d names)))
                   (dotimes (hour 24)
                     (let ((v (aref grid (+ (* 24 d) hour))))
                       (insert (if (zerop v) "·" (string (aref "░▒▓█" (min 3 (floor (* 3.99 (/ (float v) (max 1 (seq-max grid))))))))))))
                   (insert "\n")))
      (let* ((p (+strata-analytics--palette)) (cell (if (< (+strata-analytics--width) 860) 13 17)) (left 36) (top 30) (gap 34)
             (panel (+ left (* 24 cell))) (w (+ (* 2 panel) gap)) (h (+ top (* 7 cell) 4)) (svg (svg-create w h)) map)
        (cl-loop
         for grid in grids for title in titles for hue in hues for x0 in (list 0 (+ panel gap))
         for most = (max 1 (seq-max grid))
         do (svg-text svg (format "%s · most in an hour: %s edits" title (+strata-analytics--number (seq-max grid)))
                      :x (+ x0 left) :y 11 :font-size 11 :fill (plist-get p :fg))
         (dotimes (hour 24)
           (when (zerop (mod hour 6))
             (svg-text svg (format "%02d" hour) :x (+ x0 left (* hour cell)) :y 25 :font-size 9 :fill (plist-get p :dim))))
         (dotimes (d 7)
           (svg-text svg (nth d names) :x x0 :y (+ top (* d cell) (- cell 4)) :font-size 10 :fill (plist-get p :dim))
           (dotimes (hour 24)
             (let ((v (aref grid (+ (* 24 d) hour))) (x (+ x0 left (* hour cell))) (y (+ top (* d cell))))
               (svg-rectangle svg x y (- cell 2) (- cell 2) :rx 2
                              :fill (if (zerop v) (plist-get p :dim) hue)
                              ;; The root, so that a quiet hour beside a loud one still shows.
                              :opacity (if (zerop v) 0.12 (+ 0.22 (* 0.78 (sqrt (/ (float v) most))))))
               (unless (zerop v)
                 (push (list x y (+ x cell) (+ y cell) (format "%s, %s %02d:00: %s edits" title (nth d names) hour (+strata-analytics--number v))) map))))))
        (+strata-analytics--insert-svg svg "[when, by weekday and hour]" map)))
    (insert (propertize "  edits by weekday and hour; each side is as dark as its own busiest hour\n" 'face 'shadow))))

(defun +strata-analytics--fate (plist)
  "What became of the text PLIST's author wrote: (KEPT OWN REWORKED REST)."
  (let* ((written (plist-get plist :written)) (kept (plist-get plist :kept)) (own (plist-get plist :own))
         (reworked (plist-get plist :reworked)))
    (list kept own reworked (max 0 (- written kept own reworked)))))

(defun +strata-analytics--authors (data colours)
  "Draw what each author of DATA wrote and what became of it.
COLOURS is the alist of `+strata-analytics--colours'."
  (let* ((authors (seq-filter (lambda (a) (> (+ (plist-get (cdr a) :written) (plist-get (cdr a) :removed)) 0)) (plist-get data :authors)))
         (most (max 1 (apply #'max (mapcar (lambda (a) (plist-get (cdr a) :written)) authors)))))
    (if (not (+strata-analytics--svg-p))
        (progn
          (insert (propertize (format "  %-24s %9s %9s %9s %9s %7s %6s\n" "" "written" "there" "by self" "by others" "edits" "turns") 'face 'shadow))
          (pcase-dolist (`(,key . ,plist) authors)
            (pcase-let ((`(,kept ,own ,reworked ,_) (+strata-analytics--fate plist)))
              (insert (format "  %-24s %9s %9s %9s %9s %7s %6s\n" (truncate-string-to-width (+strata-analytics--name key) 24 nil nil "…")
                              (+strata-analytics--number (plist-get plist :written)) (+strata-analytics--number kept)
                              (+strata-analytics--number own) (+strata-analytics--number reworked)
                              (+strata-analytics--number (plist-get plist :edits)) (plist-get plist :turns))))))
      (let* ((p (+strata-analytics--palette)) (w (+strata-analytics--width)) (row 26) (label 190) (note 330)
             (h (+ 6 (* row (length authors)))) (room (- w label note 10)) (svg (svg-create w h)) map)
        (cl-loop
         for (key . plist) in authors for i from 0 for y = (+ 3 (* i row))
         for colour = (alist-get key colours "#676c75" nil #'equal)
         for written = (plist-get plist :written)
         for fate = (+strata-analytics--fate plist)
         do (svg-rectangle svg 4 (+ y 6) 10 10 :rx 2 :fill colour)
         (svg-text svg (truncate-string-to-width (+strata-analytics--name key) 22 nil nil "…")
                   :x 20 :y (+ y 16) :font-size 12 :fill (plist-get p :fg))
         (let ((x label))
           (cl-loop for part in fate
                    for look in `((,colour 1.0) (,colour 0.4) (,(plist-get p :warn) 0.95) (,(plist-get p :dim) 0.3))
                    for what in '("still there" "removed by the author" "written over by someone else" "no longer followed")
                    for width = (* room (/ (float part) most))
                    when (> part 0)
                    do (svg-rectangle svg x (+ y 4) (max 1 (- width 2)) (- row 10) :rx 2 :fill (car look) :opacity (cadr look))
                    (push (list x y (+ x (max 3 width)) (+ y row)
                                (format "%s: %s characters %s (%.0f %% of what was written)" (+strata-analytics--name key)
                                        (+strata-analytics--number part) what (/ (* 100.0 part) (max 1 written))))
                          map)
                    (setq x (+ x width))))
         (svg-text svg (format "%s written · %s there · %s edit%s · %d turn%s"
                               (+strata-analytics--short written)
                               (if (zerop written) "–" (format "%.0f %%" (/ (* 100.0 (car fate)) written)))
                               (+strata-analytics--short (plist-get plist :edits)) (if (= 1 (plist-get plist :edits)) "" "s")
                               (plist-get plist :turns) (if (= 1 (plist-get plist :turns)) "" "s"))
                   :x (- w 4) :y (+ y 16) :font-size 11 :fill (plist-get p :dim) :text-anchor "end"))
        (+strata-analytics--insert-svg svg "[what each author wrote, and what became of it]" map)
        (let ((p (+strata-analytics--palette)))
          (insert "  " (propertize "■ " 'face (list :foreground (plist-get p :fg))) (propertize "still there   " 'face 'shadow)
                  (propertize "■ " 'face (list :foreground (color-darken-name (plist-get p :fg) 45))) (propertize "removed by the author   " 'face 'shadow)
                  (propertize "■ " 'face (list :foreground (plist-get p :warn))) (propertize "written over by someone else   " 'face 'shadow)
                  (propertize "■ " 'face (list :foreground (plist-get p :dim))) (propertize "no longer followed (the record began anew)\n" 'face 'shadow)))))
    (insert (propertize "  characters of the range; an author's own colour, paler for what the author removed again\n" 'face 'shadow))))

(defun +strata-analytics--matrix (data)
  "Draw who removed whose text in DATA, authors by authors."
  (let* ((matrix (plist-get data :matrix))
         (order (mapcar #'car (plist-get data :authors)))
         (rows (seq-filter (lambda (key) (seq-some (lambda (m) (equal (car m) key)) matrix)) order))
         (columns (seq-filter (lambda (key) (seq-some (lambda (m) (equal (nth 1 m) key)) matrix)) order))
         (value (lambda (row column) (or (nth 2 (seq-find (lambda (m) (and (equal (car m) row) (equal (nth 1 m) column))) matrix)) 0)))
         (most (max 1 (apply #'max 1 (mapcar (lambda (m) (nth 2 m)) matrix)))))
    (cond
     ((null matrix) (insert (propertize "  Nothing written in the range was removed in it.\n" 'face 'shadow)))
     ((not (+strata-analytics--svg-p))
      (insert (format "  %-22s" "removed ↓  whose →"))
      (dolist (column columns) (insert (format "%12s" (truncate-string-to-width (+strata-analytics--name column) 11 nil nil "…"))))
      (insert "\n")
      (dolist (row rows)
        (insert (format "  %-22s" (truncate-string-to-width (+strata-analytics--name row) 22 nil nil "…")))
        (dolist (column columns)
          (let ((v (funcall value row column))) (insert (format "%12s" (if (zerop v) "·" (+strata-analytics--number v))))))
        (insert "\n")))
     (t
      (let* ((p (+strata-analytics--palette)) (label 190) (cell-w 118) (cell-h 26) (top 22)
             (w (+ label (* cell-w (length columns)) 4)) (h (+ top (* cell-h (length rows)) 4))
             (hue (+strata-analytics--theme 'font-lock-function-name-face :foreground "#51afef"))
             (svg (svg-create w h)) map)
        (svg-text svg "removed by ↓   text of →" :x 4 :y 13 :font-size 10 :fill (plist-get p :dim))
        (cl-loop for column in columns for j from 0
                 do (svg-text svg (truncate-string-to-width (+strata-analytics--name column) 17 nil nil "…")
                              :x (+ label (* j cell-w) (/ cell-w 2)) :y 13 :font-size 10 :fill (plist-get p :dim) :text-anchor "middle"))
        (cl-loop
         for row in rows for i from 0 for y = (+ top (* i cell-h))
         do (svg-text svg (truncate-string-to-width (+strata-analytics--name row) 24 nil nil "…")
                      :x 4 :y (+ y 17) :font-size 12 :fill (plist-get p :fg))
         (cl-loop
          for column in columns for j from 0 for x = (+ label (* j cell-w))
          for v = (funcall value row column)
          do (svg-rectangle svg (+ x 1) (+ y 1) (- cell-w 3) (- cell-h 3) :rx 3
                            :fill (if (zerop v) (plist-get p :dim) hue)
                            :opacity (if (zerop v) 0.1 (+ 0.18 (* 0.6 (sqrt (/ (float v) most))))))
          (unless (zerop v)
            (svg-text svg (+strata-analytics--number v) :x (+ x (/ cell-w 2)) :y (+ y 17) :font-size 11
                      :fill (plist-get p :fg) :text-anchor "middle")
            (push (list x y (+ x cell-w) (+ y cell-h)
                        (if (equal row column)
                            (format "%s removed %s characters of its own" (+strata-analytics--name row) (+strata-analytics--number v))
                          (format "%s removed %s characters that %s had written" (+strata-analytics--name row)
                                  (+strata-analytics--number v) (+strata-analytics--name column))))
                  map))))
        (+strata-analytics--insert-svg svg "[who removed whose text]" map))))
    (insert (propertize "  characters written in the range and removed in it\n" 'face 'shadow))))

(defun +strata-analytics--sizes (data colours)
  "Draw how large the turns of DATA were, yours beside the agents'.
COLOURS is the alist of `+strata-analytics--colours'."
  (let* ((sizes (plist-get data :sizes)) (titles '("your turns" "agents' turns"))
         (labels '("1" "4" "16" "64" "256" "1k" "4k" "16k" "65k"))
         (hues (list (alist-get '(user . "you") colours "#b8c4d6" nil #'equal)
                     (or (cdr (seq-find (lambda (c) (eq (caar c) 'agent)) colours)) "#61afef"))))
    (if (not (+strata-analytics--svg-p))
        (cl-loop for counts in sizes for title in titles
                 do (insert (format "  %-14s %s   %d in all, from 1 character (left) to 65k and more\n" title
                                    (+analytics-suggest-spark (append counts nil) 0) (apply #'+ (append counts nil)))))
      (let* ((p (+strata-analytics--palette)) (bar 34) (left 8) (gap 40) (top 22) (tall 74)
             (panel (+ left (* 9 bar))) (w (+ (* 2 panel) gap)) (h (+ top tall 20)) (svg (svg-create w h)) map)
        (cl-loop
         for counts in sizes for title in titles for hue in hues for x0 in (list 0 (+ panel gap))
         for most = (max 1 (seq-max counts))
         do (svg-text svg (format "%s · %d" title (apply #'+ (append counts nil))) :x (+ x0 left) :y 12 :font-size 11 :fill (plist-get p :fg))
         (svg-line svg (+ x0 left) (+ top tall) (+ x0 panel) (+ top tall) :stroke (plist-get p :dim) :stroke-width 1)
         (dotimes (i 9)
           (let* ((v (aref counts i)) (x (+ x0 left (* i bar))) (height (* (- tall 12) (/ (float v) most))))
             (unless (zerop v)
               (svg-rectangle svg (+ x 1) (- (+ top tall) (max 2 height)) (- bar 3) (max 2 height) :rx 2 :fill hue)
               (svg-text svg (number-to-string v) :x (+ x (/ bar 2)) :y (- (+ top tall) (max 2 height) 3)
                         :font-size 9 :fill (plist-get p :dim) :text-anchor "middle")
               (push (list x top (+ x bar) (+ top tall)
                           (format "%s: %d of %s to %s characters" title v (nth i labels) (if (= i 8) "more" (nth (1+ i) labels))))
                     map))
             (svg-text svg (nth i labels) :x (+ x 1) :y (+ top tall 13) :font-size 9 :fill (plist-get p :dim)))))
        (+strata-analytics--insert-svg svg "[how large the turns were]" map)))
    (insert (propertize "  turns by the characters they wrote and removed, from so many on (each step is four times the last)\n" 'face 'shadow))))

;;;; The rows of text

(defun +strata-analytics--strip (parts width)
  "PARTS, ((COLOUR . N) …), as a strip of WIDTH columns cut by share."
  (let* ((total (float (max 1 (apply #'+ (mapcar #'cdr parts))))) (left width) (out ""))
    (cl-loop for ((colour . n) . rest) on parts
             for columns = (if rest (min left (round (* width (/ n total)))) left)
             ;; What is there at all is seen.
             do (when (and (> n 0) (zerop columns) (> left 0)) (setq columns 1))
             (setq out (concat out (propertize (make-string columns ?█) 'face (list :foreground colour))) left (- left columns)))
    out))

(defun +strata-analytics--open (place)
  "Show the document PLACE, (NAME . FILE)."
  (cond ((and (cdr place) (file-exists-p (cdr place))) (find-file-other-window (cdr place)))
        ((get-buffer (car place)) (pop-to-buffer (car place)))
        (t (user-error "%s is neither a file nor a buffer any more" (car place)))))

(defun +strata-analytics--documents (data colours)
  "List the most changed documents of DATA, with who wrote in them.
COLOURS is the alist of `+strata-analytics--colours'."
  (let ((you (alist-get '(user . "you") colours "#b8c4d6" nil #'equal))
        (agent (or (cdr (seq-find (lambda (c) (eq (caar c) 'agent)) colours)) "#61afef"))
        (system-time-locale "C"))
    (pcase-dolist (`(,place . ,plist) (plist-get data :documents))
      (let ((user (plist-get plist :user)) (agents (plist-get plist :agent)) (other (plist-get plist :other)) (start (point)))
        (insert "  ")
        (insert-text-button (truncate-string-to-width (or (car place) "?") 34 nil ?\s "…")
                            'face 'default 'follow-link t 'help-echo (or (cdr place) "a buffer without a file")
                            'action (lambda (_) (+strata-analytics--open place)))
        (insert " " (if (zerop (+ user agents other)) (propertize (make-string 24 ?·) 'face 'shadow)
                      (+strata-analytics--strip (list (cons you user) (cons agent agents) (cons "#676c75" other)) 24))
                (propertize (format " %7s written %7s removed %6s edits   %s\n"
                                    (+strata-analytics--short (+ user agents other)) (+strata-analytics--short (plist-get plist :removed))
                                    (+strata-analytics--short (plist-get plist :edits))
                                    (format-time-string "%a %-d %b %H:%M" (/ (plist-get plist :last) 1000)))
                            'face 'shadow))
        ;; RET anywhere on the line.
        (put-text-property start (point) '+strata-analytics-place place)))
    (when (> (plist-get data :count) (length (plist-get data :documents)))
      (insert (propertize (format "  and %d more\n" (- (plist-get data :count) (length (plist-get data :documents)))) 'face 'shadow)))
    (+strata-analytics--legend (list (cons you "you") (cons agent "agents") (cons "#676c75" "programs, unknown")))))

(defun +strata-analytics--commands (data colours)
  "List the commands and tools the edits of DATA came from.
COLOURS is the alist of `+strata-analytics--colours'."
  (let* ((commands (plist-get data :commands)) (most (max 1 (apply #'max 1 (mapcar (lambda (c) (nth 2 c)) commands)))))
    (pcase-dolist (`(,name ,kind ,n) commands)
      (insert (format "  %-36s " (truncate-string-to-width name 36 nil nil "…"))
              (propertize (make-string (max 1 (round (* 30 (/ (float n) most)))) ?█)
                          'face (list :foreground (or (cdr (seq-find (lambda (c) (eq (caar c) kind)) colours)) "#676c75")))
              (propertize (format " %s  %s\n" (+strata-analytics--number n) (pcase kind ('user "you") ('agent "an agent") (_ (symbol-name kind))))
                          'face 'shadow)))
    (unless commands (insert (propertize "  No edit of the range names a command.\n" 'face 'shadow)))))

(defun +strata-analytics--record (data)
  "Say how the record of DATA itself is doing."
  (let* ((bytes (or (plist-get data :bytes) 0)) (since (plist-get data :since))
         (days (and since (max 1.0 (/ (- (* 1000 (float-time)) since) 86400000.0))))
         (limit (plist-get +strata-analytics-limits :bytes-a-day)) (worst (plist-get data :worst)))
    (+analytics-suggest-figure (format "%.1f MB" (/ bytes 1e6))
                               (if since (format "the record, begun %s" (let ((system-time-locale "C")) (format-time-string "%-d %b %Y" (/ since 1000))))
                                 "the record"))
    (when days
      (+analytics-suggest-figure (format "%.1f MB" (/ bytes days 1e6))
                                 (format "a day; it should stay under %.0f, and under 1,000 a year (at this pace: %.0f)"
                                         (/ limit 1e6) (/ (* 365 (/ bytes days)) 1e6))))
    (when worst
      (+analytics-suggest-figure (format "%.2f s" worst)
                                 (format "the longest it took to record one edit; none should take more than %.2f" (plist-get +strata-analytics-limits :write))))
    (pcase-dolist (`(,name ,writes ,seconds) (plist-get data :stores))
      (+analytics-suggest-figure (format "%.2f ms" (/ (* 1000 seconds) (max 1 writes)))
                                 (format "a write to %s on average, of %s" name (+strata-analytics--number writes))))))

;;;; The page

(defun +strata-analytics--title ()
  "What the page is about, in a line."
  (format "%s · %s · local only, no text is read"
          (pcase +strata-analytics--scope
            ('document (format "the document %s" (abbreviate-file-name (or +strata-analytics--file "?"))))
            ('project (format "the project %s" (abbreviate-file-name (or +strata-analytics--root "?"))))
            (_ "every document"))
          (pcase +strata-analytics--days ('nil "all of the record") (1 "the last day") (n (format "the last %d days" n)))))

(defun +strata-analytics--figures (data)
  "Insert the figures of DATA."
  (let* ((authors (plist-get data :authors)) (written (plist-get data :written))
         (by (lambda (kind field) (cl-loop for (key . plist) in authors when (eq (car key) kind) sum (plist-get plist field))))
         (kept (cl-loop for (_ . plist) in authors sum (plist-get plist :kept)))
         (unknown (funcall by 'unknown :edits)))
    (+analytics-suggest-figure (+strata-analytics--number (plist-get data :edits))
                               (format "edits in %s turn%s, in %s document%s"
                                       (+strata-analytics--number (plist-get data :turns)) (if (= 1 (plist-get data :turns)) "" "s")
                                       (+strata-analytics--number (plist-get data :count)) (if (= 1 (plist-get data :count)) "" "s")))
    (+analytics-suggest-figure (+strata-analytics--number written)
                               (format "characters written, %s removed" (+strata-analytics--number (plist-get data :removed))))
    (when (> written 0)
      (+analytics-suggest-figure (format "%.0f %%" (/ (* 100.0 kept) written)) "of what was written is still there")
      (+analytics-suggest-figure (format "%.0f %%" (/ (* 100.0 (funcall by 'agent :written)) written))
                                 (format "of it was written by agents, %.0f %% by you" (/ (* 100.0 (funcall by 'user :written)) written))))
    (when (> (plist-get data :edits) 0)
      (+analytics-suggest-figure (format "%.1f %%" (/ (* 100.0 unknown) (plist-get data :edits)))
                                 (format "of the edits have no known author (the aim: %.0f %% at most)" (plist-get +strata-analytics-limits :unknown))))
    (when (> (plist-get data :taken) 0)
      (+analytics-suggest-figure (+strata-analytics--number (plist-get data :taken)) "edits took an earlier turn back"))))

(defun +strata-analytics--render ()
  "Fill the page with what is known."
  (let ((inhibit-read-only t) (data +strata-analytics--data))
    (erase-buffer)
    (insert (propertize "Strata analytics" 'face '(:inherit bold :height 1.5)) "\n"
            (propertize (concat (+strata-analytics--title)
                                (if (process-live-p +strata-analytics--process) " · reading…" "") "\n")
                        'face 'shadow))
    (cond
     ((null data) (insert "\n  " (or +strata-analytics--state "Nothing read yet (g r).") "\n"))
     ((zerop (plist-get data :edits))
      (insert "\n  No edit is recorded for this scope and range.  r: another range, s: another scope.\n"))
     (t
      (let ((colours (+strata-analytics--colours data)))
        (insert "\n")
        (+strata-analytics--figures data)
        (+analytics-suggest-heading "Suggestions")
        (+analytics-suggest-insert (plist-get data :suggestions))
        (+analytics-suggest-heading "Who wrote when")
        (+strata-analytics--stream data colours)
        (+strata-analytics--legend (cl-loop for (key . colour) in colours collect (cons colour (+strata-analytics--name key))))
        (+analytics-suggest-heading "When")
        (+strata-analytics--rhythm data colours)
        (+analytics-suggest-heading "Authors, and what became of their text")
        (+strata-analytics--authors data colours)
        (+analytics-suggest-heading "Who removed whose")
        (+strata-analytics--matrix data)
        (+analytics-suggest-heading "Documents")
        (+strata-analytics--documents data colours)
        (+analytics-suggest-heading "Turns")
        (+strata-analytics--sizes data colours)
        (+analytics-suggest-heading "By what")
        (+strata-analytics--commands data colours)
        (+analytics-suggest-heading "The record")
        (+strata-analytics--record data))))
    (goto-char (point-min))))

(defun +strata-analytics-redraw ()
  "Draw the page again from the figures it has, staying on the line."
  (let ((line (line-number-at-pos)) (window (get-buffer-window nil t)))
    (when-let* ((data +strata-analytics--data) ((not (plist-member data :suggestions))))
      (setq +strata-analytics--data (plist-put data :suggestions (+strata-analytics-suggestions data))))
    (+strata-analytics--render)
    (forward-line (1- line))
    (when window (set-window-point window (point)))))

(defvar-keymap +strata-analytics-mode-map
  :parent special-mode-map)

(define-derived-mode +strata-analytics-mode special-mode "Strata Analytics"
  "Figures and suggestions from strata's record of every edit."
  :interactive nil
  (setq truncate-lines t
        +analytics-suggest-file +strata-analytics-dismissed-file
        +analytics-suggest-refresh #'+strata-analytics-redraw))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+strata-analytics-mode 'normal)))

;;;; Commands

(defun +strata-analytics-open ()
  "Do what the suggestion at point says, or show the document on this line."
  (interactive)
  (if-let* ((place (get-text-property (point) '+strata-analytics-place)))
      (+strata-analytics--open place)
    (+analytics-suggest/open)))

(defun +strata-analytics-refresh ()
  "Read the record again and draw the page."
  (interactive)
  (+strata-analytics--read))

(defun +strata-analytics-range (days)
  "Show the last DAYS days of the record; nil is all of it."
  (interactive
   (let ((ranges '(("the last day" . 1) ("7 days" . 7) ("30 days" . 30) ("all"))))
     (list (cdr (assoc (completing-read "Range: " ranges nil t) ranges)))))
  (setq +strata-analytics--days days)
  (+strata-analytics--read))

(defun +strata-analytics-scope (scope)
  "Show SCOPE: `all' documents, those of the `project', or the `document'."
  (interactive
   (let* ((scopes `(("every document" . all)
                    ,@(and +strata-analytics--root
                           `((,(format "the project %s" (abbreviate-file-name +strata-analytics--root)) . project)))
                    ,@(and +strata-analytics--file
                           `((,(format "the document %s" (file-name-nondirectory +strata-analytics--file)) . document)))))
          (completion-extra-properties (list :display-sort-function #'identity)))
     (unless (cdr scopes) (user-error "Open the page from a file to see that file or its project alone"))
     (list (cdr (assoc (completing-read "Scope: " scopes nil t) scopes)))))
  (setq +strata-analytics--scope scope)
  (+strata-analytics--read))

(defun +strata-analytics-tables ()
  "The page's data for the export."
  (let ((data (or +strata-analytics--data (user-error "The figures are not there yet"))))
    (list (list "authors" '("kind" "author" "edits" "turns" "written" "removed" "still_there" "removed_by_self" "removed_by_others")
                (cl-loop for (key . plist) in (plist-get data :authors)
                         collect (list (symbol-name (car key)) (cdr key) (plist-get plist :edits) (plist-get plist :turns)
                                       (plist-get plist :written) (plist-get plist :removed) (plist-get plist :kept)
                                       (plist-get plist :own) (plist-get plist :reworked))))
          (list "removed" '("removed_by" "text_of" "characters")
                (mapcar (pcase-lambda (`(,remover ,owner ,n)) (list (cdr remover) (cdr owner) n)) (plist-get data :matrix)))
          (list "course" (list (if (plist-get data :hourly) "hour" "day") "author" "characters")
                (cl-loop for (at . cells) in (plist-get data :stream)
                         append (cl-loop for (key . n) in cells
                                         collect (list (format-time-string (if (plist-get data :hourly) "%F %H:00" "%F") at) (cdr key) n))))
          (list "documents" '("document" "file" "by_you" "by_agents" "by_others" "removed" "edits" "last")
                (cl-loop for (place . plist) in (plist-get data :documents)
                         collect (list (car place) (or (cdr place) "") (plist-get plist :user) (plist-get plist :agent) (plist-get plist :other)
                                       (plist-get plist :removed) (plist-get plist :edits)
                                       (format-time-string "%F %R" (/ (plist-get plist :last) 1000)))))
          (list "commands" '("command" "kind" "edits")
                (mapcar (pcase-lambda (`(,name ,kind ,n)) (list name (symbol-name kind) n)) (plist-get data :commands)))
          (list "suggestions" '("worth" "suggestion" "evidence")
                (mapcar (lambda (s) (list (plist-get s :impact) (plist-get s :title) (string-join (plist-get s :why) " ")))
                        (plist-get data :suggestions))))))

;;;###autoload
(defun +strata/analytics ()
  "Show strata's record in figures: who wrote what, and what became of it."
  (interactive)
  (let* ((source (current-buffer))
         (file (and (not (derived-mode-p 'special-mode)) (buffer-file-name source)))
         (root (and file (when-let* ((project (project-current nil (file-name-directory file))))
                           (expand-file-name (project-root project)))))
         (buffer (get-buffer-create "*strata analytics*")))
    (with-current-buffer buffer
      (unless (derived-mode-p '+strata-analytics-mode)
        (+strata-analytics-mode)
        (setq +strata-analytics--days +strata-analytics-days))
      ;; Coming from a file: that one and its project can be the scope.
      (when file (setq +strata-analytics--file (expand-file-name file) +strata-analytics--root root)))
    ;; A page of its own, as the overview is: not a strip at the bottom.
    (pop-to-buffer-same-window buffer)
    (+strata-analytics--read)))

(provide '+strata-analytics)
;;; +strata-analytics.el ends here
