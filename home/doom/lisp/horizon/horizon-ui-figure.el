;;; horizon-ui-figure.el --- The parts that are pictures -*- lexical-binding: t; -*-

;; Author: Wolfhard Prell
;; Keywords: education, tools
;; Package-Requires: ((emacs "29.1"))

;;; Commentary:

;; Charts, plots of functions, graphs, flows, timelines and heat maps.
;; Drawn as SVG where the frame can show it; every bar, point, node and cell
;; is a place of its own: the pointer becomes a hand over it, it lights up,
;; the echo area says what it is, a click and a right click act on it, and
;; TAB reaches it from the keyboard.  In a terminal the same parts are drawn
;; as text, with the same places.
;;
;; Colours come from the theme's faces when a picture is drawn, so a picture
;; fits the theme it is seen in.  Series take their colours in a fixed order
;; and keep them; a mark is thin, the grid stays in the background, text is
;; in the colour of text.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'color)
(require 'horizon-ui-draw)
(require 'horizon-ui-parts)

(declare-function horizon-ui-web-draw "horizon-ui-web" (node context))
(declare-function horizon-ui-web-p "horizon-ui-web" (node))
(declare-function horizon-ui-web-menu "horizon-ui-web" (node))

;;;; Colours and sizes

(defun horizon-ui-colour (face &optional attribute fallback)
  "The colour of FACE (its foreground, or ATTRIBUTE) as #rrggbb."
  (let* ((value (face-attribute face (or attribute :foreground) nil t))
         (rgb (and (stringp value) (not (string-prefix-p "unspecified" value))
                   (ignore-errors (color-name-to-rgb value)))))
    (if rgb (apply #'format "#%02x%02x%02x" (mapcar (lambda (c) (round (* 255 (min 1.0 (max 0.0 c))))) rgb))
      (or fallback "#808080"))))

(defun horizon-ui-mix (a b share)
  "The colour between A and B, SHARE of the way to B; both #rrggbb."
  (cl-flet ((channel (colour n) (string-to-number (substring colour (1+ (* 2 n)) (+ 3 (* 2 n))) 16)))
    (apply #'format "#%02x%02x%02x"
           (cl-loop for n below 3
                    collect (round (+ (* (- 1 share) (channel a n)) (* share (channel b n))))))))

(defun horizon-ui--front () (horizon-ui-colour 'default :foreground "#303030"))
(defun horizon-ui--back () (horizon-ui-colour 'default :background "#fafafa"))
(defun horizon-ui--faint () (horizon-ui-mix (horizon-ui--back) (horizon-ui--front) 0.16))
(defun horizon-ui--muted () (horizon-ui-mix (horizon-ui--back) (horizon-ui--front) 0.6))

(defconst horizon-ui-series-faces
  '(font-lock-keyword-face font-lock-string-face font-lock-function-name-face
    font-lock-constant-face font-lock-type-face warning)
  "The faces series take their colours from, in this order, always.")

(defconst horizon-ui-series-spare-faces
  '(error font-lock-builtin-face font-lock-variable-name-face success font-lock-doc-face)
  "Faces a series takes its colour from when a theme gives two of
`horizon-ui-series-faces' the same colour.")

(defun horizon-ui-series-colour (n)
  "The colour of series N, #rrggbb: six that differ, from the theme."
  (let* ((fallback '("#3b6ea5" "#4f8a4f" "#a5673b" "#7a5fa5" "#3b9a9a" "#b8860b"))
         (spare horizon-ui-series-spare-faces)
         (colours nil))
    (cl-loop for face in horizon-ui-series-faces for standby in fallback
             do (let ((colour (horizon-ui-colour face :foreground standby)))
                  ;; A theme may paint two of the faces alike: then another
                  ;; face stands in, so two series never look the same.
                  (while (and (member colour colours) spare)
                    (setq colour (horizon-ui-colour (pop spare) :foreground standby)))
                  (push colour colours)))
    (nth (mod n 6) (nreverse colours))))

(defun horizon-ui--tone-colour (tone)
  (if-let* ((face (horizon-ui-tone-face tone))) (horizon-ui-colour face)
    (horizon-ui-series-colour 0)))

(defun horizon-ui--cell ()
  "The width and height of a character in pixels, as a cons."
  (if (display-graphic-p) (cons (frame-char-width) (frame-char-height)) (cons 9 18)))

(defun horizon-ui--escape (text)
  (replace-regexp-in-string
   "[&<>\"]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (">" "&gt;") (_ "&quot;")))
   (format "%s" text) t t))

(defun horizon-ui--text (x y text &optional colour anchor size weight)
  (format "<text x=\"%.1f\" y=\"%.1f\" fill=\"%s\" text-anchor=\"%s\" font-size=\"%.1f\"%s>%s</text>"
          x y (or colour (horizon-ui--front)) (or anchor "start")
          (or size (* 0.72 (cdr (horizon-ui--cell))))
          (if weight (format " font-weight=\"%s\"" weight) "")
          (horizon-ui--escape text)))

(defun horizon-ui--label-places (points size width height)
  "Where the labels of POINTS go so that none lies on another or on a point.
POINTS is a list of (X Y LABEL) in pixels, SIZE the height of the letters,
WIDTH and HEIGHT those of the picture.  One (X Y ANCHOR) for each point, in
their order; nil for a point without a label.  A label is tried to the
right above its point first, then higher and on the other sides, below
last; one that finds no free place stays right above."
  (let* ((char (* 0.6 size))
         (dots (mapcar (lambda (point) (list (- (car point) 7) (- (cadr point) 7)
                                             (+ (car point) 7) (+ (cadr point) 7)))
                       points))
         boxes)
    (mapcar
     (lambda (point)
       (pcase-let ((`(,cx ,cy ,label) point))
         (when label
           (let* ((w (* char (string-width label)))
                  (box (lambda (place)
                         (pcase-let ((`(,x ,y ,anchor) place))
                           (let ((x0 (pcase anchor ("start" x) ("end" (- x w)) (_ (- x (/ w 2.0))))))
                             (list x0 (- y size) (+ x0 w) (+ y 2))))))
                  (free (lambda (place)
                          (let ((b (funcall box place)))
                            (and (>= (nth 0 b) 0) (<= (nth 2 b) width)
                                 (>= (nth 1 b) 0) (<= (nth 3 b) height)
                                 (not (cl-some (lambda (other)
                                                 (and (< (nth 0 b) (nth 2 other)) (> (nth 2 b) (nth 0 other))
                                                      (< (nth 1 b) (nth 3 other)) (> (nth 3 b) (nth 1 other))))
                                               (append boxes dots)))))))
                  (places (list (list (+ cx 10) (- cy 8) "start")
                                (list (- cx 10) (- cy 8) "end")
                                (list (+ cx 10) (- cy 12 size) "start")
                                (list (- cx 10) (- cy 12 size) "end")
                                (list cx (- cy 12) "middle")
                                (list (+ cx 10) (+ cy 8 size) "start")
                                (list (- cx 10) (+ cy 8 size) "end")
                                (list cx (+ cy 12 size) "middle")))
                  (place (or (cl-find-if free places) (car places))))
             (push (funcall box place) boxes)
             place))))
     points)))

(defun horizon-ui--area (x0 y0 x1 y1 area)
  "The entry of a picture's map for the rectangle and AREA, in a list.
Nil without AREA."
  (and area (list (list (cons 'rect (cons (cons (round x0) (round y0)) (cons (round x1) (round y1))))
                        area '(pointer hand)))))

(defun horizon-ui-picture (body width height areas context)
  "The line that shows the SVG BODY, WIDTH by HEIGHT pixels, with AREAS."
  (ignore context)
  (let ((image (append
                (list 'image :type 'svg :scale 1 :ascent 'center
                      :data (encode-coding-string
                             (format "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"%d\" height=\"%d\" font-family=\"%s, monospace\">%s</svg>"
                                     width height
                                     (horizon-ui--escape (let ((family (face-attribute 'default :family nil t)))
                                                           (if (stringp family) family "monospace")))
                                     body)
                             'utf-8))
                (and areas (list :map areas)))))
    (propertize "*" 'display image
                'horizon-ui-areas (sort (mapcar #'cadr areas)
                                        (lambda (a b)
                                          (< (string-to-number (substring (symbol-name a) 16))
                                             (string-to-number (substring (symbol-name b) 16)))))
                'horizon-ui-pixels width
                'horizon-ui-columns (ceiling width (float (car (horizon-ui--cell)))))))

(defun horizon-ui--graphical-p (context) (eq (plist-get context :frontend) 'graphical))

(defun horizon-ui--pixels (context &optional most)
  "How many pixels wide a picture may be by CONTEXT, at most MOST."
  (min (or most 760) (* (plist-get context :width) (car (horizon-ui--cell)))))

(defun horizon-ui--ticks (low high &optional about)
  "Round numbers from LOW to HIGH, ABOUT so many of them."
  (let* ((span (max 1e-9 (- high low)))
         (raw (/ span (float (or about 4))))
         (power (expt 10.0 (floor (log raw 10))))
         (step (* power (cl-find-if (lambda (m) (>= (* m power) raw)) '(1 2 2.5 5 10))))
         (first (* step (ceiling (/ low step)))))
    (cl-loop for value = first then (+ value step)
             while (<= value (+ high (* 1e-9 span)))
             collect (if (< (abs value) (* 1e-9 step)) 0.0 value))))

(defun horizon-ui--title-lines (node context)
  (when-let* ((title (horizon-ui-value node :title context)))
    (list (propertize (format "%s" title) 'face 'horizon-ui-subheading))))

(defun horizon-ui--numbers (value)
  "VALUE as a list of numbers; what is no number counts as 0."
  (mapcar (lambda (v) (if (numberp v) v 0)) (and (listp value) value)))

;;;; chart

(defun horizon-ui--chart-series (node context)
  "The series of the chart NODE: a list of (NAME . NUMBERS)."
  (mapcar (lambda (series)
            (cons (or (plist-get series :name) "")
                  (horizon-ui--numbers (horizon-ui-compute (plist-get series :values) context))))
          (horizon-ui-prop node :series)))

(defun horizon-ui--chart-text (node context)
  (let* ((labels (horizon-ui-prop node :labels))
         (series (horizon-ui--chart-series node context))
         (most (max 1e-9 (apply #'max 0 (apply #'append (mapcar #'cdr series)))))
         (name-width (apply #'max 1 (mapcar #'string-width labels)))
         (room (max 8 (- (plist-get context :width) name-width 14)))
         block)
    (cl-loop for label in labels for n from 0
             do (cl-loop for (name . values) in series for s from 0
                         do (let* ((value (or (nth n values) 0))
                                   (bar (make-string (max 0 (round (* room (/ value most)))) ?█)))
                              (push (concat (horizon-ui-pad (if (= s 0) label "") name-width) " "
                                            (horizon-ui-live
                                             (concat bar " " (horizon-ui-number value)) node
                                             :sub (format "%d-%d" s n) :plain t
                                             :face (nth (mod s (length horizon-ui-series-faces))
                                                        horizon-ui-series-faces)
                                             :title label
                                             :info (format "%s%s" (if (string-empty-p name) "" (concat name ": "))
                                                           (horizon-ui-number value))))
                                    block))))
    (nreverse block)))

(defun horizon-ui--chart-svg (node context)
  (let* ((kind (horizon-ui-prop node :kind 'bar))
         (labels (horizon-ui-prop node :labels))
         (series (horizon-ui--chart-series node context))
         (several (> (length series) 1))
         (width (horizon-ui--pixels context)) (height (round (min 300 (* width 0.42))))
         (left 52) (right 14) (top (if several 30 12)) (bottom 30)
         (inner-w (- width left right)) (inner-h (- height top bottom))
         (all (apply #'append (mapcar #'cdr series)))
         (low (min 0 (apply #'min 0 all)))
         (ticks (horizon-ui--ticks low (max 1e-9 (apply #'max 0 all))))
         (high (max (apply #'max 0 all) (or (car (last ticks)) 1)))
         (count (max 1 (length labels)))
         (slot (/ inner-w (float count)))
         (front (horizon-ui--front)) (muted (horizon-ui--muted)) (faint (horizon-ui--faint))
         (y (lambda (value) (+ top (* inner-h (- 1 (/ (- value low) (float (max 1e-9 (- high low)))))))))
         parts areas over)
    (cl-flet ((add (&rest strings) (dolist (s strings) (push s parts))))
      ;; The grid, in the background.
      (dolist (tick ticks)
        (add (format "<line x1=\"%d\" y1=\"%.1f\" x2=\"%d\" y2=\"%.1f\" stroke=\"%s\" stroke-width=\"1\"/>"
                     left (funcall y tick) (- width right) (funcall y tick) faint)
             (horizon-ui--text (- left 8) (+ (funcall y tick) 4) (horizon-ui-number tick) muted "end")))
      (cl-loop for label in labels for n from 0
               when (or (<= count 12) (= 0 (mod n (ceiling count 12.0))))
               do (add (horizon-ui--text (+ left (* slot (+ n 0.5))) (- height 9) label muted "middle")))
      (when several
        (let ((x left))
          (cl-loop for (name . _) in series for s from 0
                   do (add (format "<rect x=\"%d\" y=\"8\" width=\"12\" height=\"12\" rx=\"3\" fill=\"%s\"/>"
                                   x (horizon-ui-series-colour s))
                           (horizon-ui--text (+ x 18) 19 name front))
                   (cl-incf x (+ 34 (* (car (horizon-ui--cell)) (string-width name)))))))
      (cl-loop
       for (name . values) in series for s from 0
       do (let ((colour (horizon-ui-series-colour s)) points)
            (cl-loop
             for value in values for n from 0 below count
             do (let* ((sub (format "%d-%d" s n))
                       (lit (horizon-ui-lit-p node context sub))
                       (area (horizon-ui-spot
                              context node :sub sub :title (or (nth n labels) "")
                              :info (format "%s%s" (if (string-empty-p name) "" (concat name ": "))
                                            (horizon-ui-number value))))
                       (cx (+ left (* slot (+ n 0.5)))) (cy (funcall y value)))
                  (if (eq kind 'bar)
                      (let* ((group (* slot 0.72)) (bar (/ group (length series)))
                             (x0 (+ left (* slot n) (/ (- slot group) 2) (* s bar)))
                             (y0 (min cy (funcall y 0))) (h (max 1 (abs (- (funcall y 0) cy)))))
                        (add (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" rx=\"3\" fill=\"%s\"%s/>"
                                     (+ x0 1) y0 (max 1 (- bar 2)) h
                                     (if lit colour (horizon-ui-mix (horizon-ui--back) colour 0.82))
                                     (if lit (format " stroke=\"%s\" stroke-width=\"1.5\"" front) "")))
                        (setq areas (nconc (horizon-ui--area x0 top (+ x0 bar) (+ top inner-h) area) areas))
                        (when lit (setq over (list (+ x0 (/ bar 2)) (- y0 6) value))))
                    (push (cons cx cy) points)
                    (setq areas (nconc (horizon-ui--area (- cx (/ slot 2)) (- cy 14) (+ cx (/ slot 2)) (+ cy 14) area)
                                       areas))
                    (when lit (setq over (list cx (- cy 10) value colour))))))
            (when points
              (let ((path (mapconcat (lambda (p) (format "%.1f,%.1f" (car p) (cdr p))) (reverse points) " ")))
                (when (eq kind 'area)
                  (add (format "<polygon points=\"%.1f,%.1f %s %.1f,%.1f\" fill=\"%s\" fill-opacity=\"0.18\"/>"
                               (car (car (last points))) (funcall y 0) path (car (car points)) (funcall y 0)
                               colour)))
                (add (format "<polyline points=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"2\" stroke-linejoin=\"round\"/>"
                             path colour))
                (dolist (p points)
                  (add (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"3.5\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2\"/>"
                               (car p) (cdr p) colour (horizon-ui--back))))))))
      (add (format "<line x1=\"%d\" y1=\"%.1f\" x2=\"%d\" y2=\"%.1f\" stroke=\"%s\" stroke-width=\"1\"/>"
                   left (funcall y 0) (- width right) (funcall y 0) muted))
      (when over
        (when (nth 3 over)
          (add (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"6\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2\"/>"
                       (nth 0 over) (+ (nth 1 over) 10) (nth 3 over) front)))
        (add (horizon-ui--text (nth 0 over) (max 12 (nth 1 over)) (horizon-ui-number (nth 2 over))
                               front "middle" nil "bold"))))
    (list (horizon-ui-picture (string-join (nreverse parts)) width height areas context))))

(horizon-ui-define chart
    "A chart of numbers: bars to compare amounts, a line or an area for a
course over something ordered.  Every bar and point says its value when the
mouse is over it.  One axis only; at most six series."
  :group figure
  :props ((title string "Words above it." :live t)
          (kind (enum bar line area) "bar, line or area." :default bar)
          (labels (list string) "What stands along the bottom, one per value." :required t)
          (series (list (object (name string "What the series is; shown when there are several.")
                                (values (list number) "One number per label." :required t :live t)))
                  "The series." :required t))
  :example (:type chart :props (:title "Lines of code" :kind bar :labels ("Mon" "Tue" "Wed")
                                :series ((:name "written" :values (120 80 150)))))
  :draw (lambda (node context)
          (append (horizon-ui--title-lines node context)
                  (if (horizon-ui--graphical-p context) (horizon-ui--chart-svg node context)
                    (horizon-ui--chart-text node context)))))

;;;; plot

(defun horizon-ui--curve-function (y context)
  "A function of x for Y, an expression in the variable x or Emacs Lisp in `x'."
  (let ((state (or (plist-get context :state) #'ignore)))
    (cond ((horizon-ui-lisp-p y)
           (let ((function (eval `(lambda (x state) (ignore x state) ,(cadr y)) t)))
             (lambda (x) (condition-case nil (funcall function x state) (error nil)))))
          (t (let ((expr (if (horizon-ui-expr-p y) (cadr y) y)))
               (lambda (x) (horizon-expr-value expr state (list (cons "x" x)))))))))

(defun horizon-ui--plot-data (node context samples)
  "The curves of the plot NODE: a list of (NAME . POINTS), a point (X . Y) or nil."
  (let* ((from (float (horizon-ui-value node :from context 0)))
         (to (float (horizon-ui-value node :to context 10)))
         (to (if (> to from) to (+ from 1))))
    (mapcar (lambda (curve)
              (let ((function (horizon-ui--curve-function (plist-get curve :y) context)))
                (cons (or (plist-get curve :name) "")
                      (cl-loop for n from 0 to samples
                               collect (let* ((x (+ from (* (- to from) (/ n (float samples)))))
                                              (y (funcall function x)))
                                         (and (numberp y) (not (isnan (float y)))
                                              (< (abs y) 1e12) (cons x (float y))))))))
            (horizon-ui-prop node :curves))))

(defun horizon-ui--plot-text (node context)
  (let ((bars "▁▂▃▄▅▆▇█"))
    (cl-loop for (name . points) in (horizon-ui--plot-data node context (min 60 (- (plist-get context :width) 20)))
             collect (let* ((ys (mapcar #'cdr (delq nil (copy-sequence points))))
                            (low (if ys (apply #'min ys) 0)) (high (if ys (apply #'max ys) 1))
                            (span (max 1e-9 (- high low))))
                       (concat (mapconcat
                                (lambda (point)
                                  (if (null point) " "
                                    (horizon-ui-live
                                     (string (aref bars (min 7 (floor (* 8 (/ (- (cdr point) low) span))))))
                                     node :sub (format "%s-%s" name (car point)) :skip t :plain t
                                     :title name
                                     :info (format "x = %s: %s" (horizon-ui-number (car point))
                                                   (horizon-ui-number (cdr point))))))
                                points "")
                               "  " name
                               (propertize (format "  %s … %s" (horizon-ui-number low) (horizon-ui-number high))
                                           'face 'horizon-ui-dim))))))

(defun horizon-ui--plot-svg (node context)
  (let* ((samples 120) (slices 30)
         (curves (horizon-ui--plot-data node context samples))
         (marks (mapcar (lambda (mark)
                          (list (horizon-ui-compute (plist-get mark :x) context)
                                (horizon-ui-compute (plist-get mark :y) context)
                                (plist-get mark :label)))
                        (horizon-ui-prop node :points)))
         (marks (cl-remove-if-not (lambda (m) (and (numberp (nth 0 m)) (numberp (nth 1 m)))) marks))
         (several (> (length curves) 1))
         (width (horizon-ui--pixels context)) (height (round (min 320 (* width 0.46))))
         (left 52) (right 16) (top (if several 30 12))
         (bottom (if (horizon-ui-prop node :x-label) 46 30))
         (inner-w (- width left right)) (inner-h (- height top bottom))
         (points (delq nil (apply #'append (mapcar (lambda (c) (copy-sequence (cdr c))) curves))))
         (xs (mapcar #'car points))
         (ys (append (mapcar #'cdr points) (mapcar #'cadr marks)))
         (x-low (if xs (apply #'min xs) 0.0)) (x-high (if xs (apply #'max xs) 1.0))
         (set-low (horizon-ui-value node :low context)) (set-high (horizon-ui-value node :high context))
         (y-low (if (numberp set-low) set-low (if ys (apply #'min ys) 0.0)))
         (y-high (if (numberp set-high) set-high (if ys (apply #'max ys) 1.0)))
         (y-high (if (> y-high y-low) y-high (+ y-low 1.0)))
         (px (lambda (x) (+ left (* inner-w (/ (- x x-low) (max 1e-9 (- x-high x-low)))))))
         ;; As a fraction: with whole numbers all round, 4 of 10 would be 0.
         (py (lambda (y) (+ top (* inner-h (- 1 (/ (- (min y-high (max y-low y)) y-low)
                                                    (float (- y-high y-low))))))))
         (front (horizon-ui--front)) (muted (horizon-ui--muted)) (faint (horizon-ui--faint))
         parts areas)
    (cl-flet ((add (&rest strings) (dolist (s strings) (push s parts))))
      (dolist (tick (horizon-ui--ticks y-low y-high))
        (add (format "<line x1=\"%d\" y1=\"%.1f\" x2=\"%d\" y2=\"%.1f\" stroke=\"%s\"/>"
                     left (funcall py tick) (- width right) (funcall py tick)
                     (if (= tick 0) muted faint))
             (horizon-ui--text (- left 8) (+ (funcall py tick) 4) (horizon-ui-number tick) muted "end")))
      (dolist (tick (horizon-ui--ticks x-low x-high 6))
        (add (format "<line x1=\"%.1f\" y1=\"%d\" x2=\"%.1f\" y2=\"%d\" stroke=\"%s\"/>"
                     (funcall px tick) top (funcall px tick) (+ top inner-h) (if (= tick 0) muted faint))
             (horizon-ui--text (funcall px tick) (+ top inner-h 18) (horizon-ui-number tick) muted "middle")))
      (when-let* ((label (horizon-ui-prop node :x-label)))
        (add (horizon-ui--text (+ left (/ inner-w 2.0)) (- height 8) label muted "middle")))
      (when several
        (let ((x left))
          (cl-loop for (name . _) in curves for s from 0
                   do (add (format "<rect x=\"%d\" y=\"12\" width=\"14\" height=\"3\" fill=\"%s\"/>"
                                   x (horizon-ui-series-colour s))
                           (horizon-ui--text (+ x 20) 19 name front))
                   (cl-incf x (+ 36 (* (car (horizon-ui--cell)) (string-width name)))))))
      ;; The curves; a gap where there is no value.
      (cl-loop for (_name . curve) in curves for s from 0
               do (let (run)
                    (dolist (point (append curve '(nil)))
                      (if point (push (format "%.1f,%.1f" (funcall px (car point)) (funcall py (cdr point))) run)
                        (when (cdr run)
                          (add (format "<polyline points=\"%s\" fill=\"none\" stroke=\"%s\" stroke-width=\"2\" stroke-linejoin=\"round\"/>"
                                       (string-join (nreverse run) " ") (horizon-ui-series-colour s))))
                        (setq run nil)))))
      ;; Slices across: the mouse over one reads the curves off there.
      (dotimes (slice slices)
        (let* ((n (round (* samples (/ (+ slice 0.5) slices))))
               (sub (format "x-%d" slice))
               (x (+ x-low (* (- x-high x-low) (/ n (float samples)))))
               (values (cl-loop for (name . curve) in curves
                                collect (cons name (cdr (nth n curve)))))
               (area (horizon-ui-spot
                      context node :sub sub :skip t :title (format "x = %s" (horizon-ui-number x))
                      :info (mapconcat (lambda (v) (format "%s%s" (if (string-empty-p (car v)) "" (concat (car v) " = "))
                                                           (if (cdr v) (horizon-ui-number (cdr v)) "no value")))
                                       values ",  "))))
          (setq areas (nconc (horizon-ui--area (+ left (* inner-w (/ slice (float slices)))) top
                                               (+ left (* inner-w (/ (1+ slice) (float slices)))) (+ top inner-h)
                                               area)
                             areas))
          (when (horizon-ui-lit-p node context sub)
            (add (format "<line x1=\"%.1f\" y1=\"%d\" x2=\"%.1f\" y2=\"%d\" stroke=\"%s\" stroke-dasharray=\"3 3\"/>"
                         (funcall px x) top (funcall px x) (+ top inner-h) muted))
            (cl-loop for (_name . value) in values for s from 0
                     when value
                     do (add (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"5\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2\"/>"
                                     (funcall px x) (funcall py value) (horizon-ui-series-colour s)
                                     (horizon-ui--back))
                             (horizon-ui--text (+ (funcall px x) 9) (- (funcall py value) 8)
                                               (horizon-ui-number value) front "start" nil "bold"))))))
      ;; The points, and their labels where none lies on another.
      (let* ((dots (cl-loop for (x y label) in marks
                            collect (list (funcall px x) (funcall py y) label)))
             (size (* 0.72 (cdr (horizon-ui--cell))))
             ;; Not down among the numbers of the axis while there is room above.
             (places (horizon-ui--label-places dots size width (+ top inner-h 4))))
        (cl-loop for (cx cy label) in dots for place in places
                 do (add (format "<circle cx=\"%.1f\" cy=\"%.1f\" r=\"6\" fill=\"%s\" stroke=\"%s\" stroke-width=\"2\"/>"
                                 cx cy (horizon-ui-colour 'warning) (horizon-ui--back)))
                 (when place
                   (add (horizon-ui--text (nth 0 place) (nth 1 place) label front (nth 2 place)))))))
    (list (horizon-ui-picture (string-join (nreverse parts)) width height areas context))))

(horizon-ui-define plot
    "The curve of a function of x, or several.  A curve's `y' is an
expression in [\"var\", \"x\"] that may also use [\"state\", ID]: with a slider
beside it, the learner bends the curve and sees what a parameter does.
Points can be marked, and may follow the state as well."
  :group figure
  :props ((title string "Words above it." :live t)
          (curves (list (object (name string "What the curve is; shown when there are several.")
                                (y expr "The value at x: an expression in [\"var\", \"x\"]." :required t)))
                  "The curves." :required t)
          (from number "Where x starts." :default 0 :live t)
          (to number "Where x ends." :default 10 :live t)
          (low number "The bottom of the picture; else what the curves need." :live t)
          (high number "The top of the picture; else what the curves need." :live t)
          (x-label string "What x is.")
          (points (list (object (x number "Its x." :required t :live t)
                                (y number "Its y." :required t :live t)
                                (label string "Words beside it.")))
                  "Points to mark."))
  :example (:type plot :props (:title "Growth" :from 0 :to 20 :x-label "years"
                               :curves ((:name "balance" :y (* 100 (pow (+ 1 (/ (state "rate") 100)) (var "x")))))))
  :draw (lambda (node context)
          (append (horizon-ui--title-lines node context)
                  (if (horizon-ui--graphical-p context) (horizon-ui--plot-svg node context)
                    (horizon-ui--plot-text node context)))))

;;;; graph

(defun horizon-ui--layers (ids edges)
  "IDS in layers: each id after all it follows by EDGES.
A circle among them is cut somewhere."
  (let ((layer (make-hash-table :test #'equal)))
    (dolist (id ids) (puthash id 0 layer))
    (dotimes (_ (length ids))
      (pcase-dolist (`(,from . ,to) edges)
        (when (and (gethash from layer) (gethash to layer)
                   (<= (gethash to layer) (gethash from layer))
                   (< (gethash from layer) (1- (length ids))))
          (puthash to (1+ (gethash from layer)) layer))))
    ;; What nothing leads to sits right before what it leads to.
    (dolist (id ids)
      (unless (cl-find id edges :key #'cdr :test #'equal)
        (when-let* ((after (cl-loop for (from . to) in edges
                                    when (and (equal from id) (gethash to layer))
                                    collect (gethash to layer))))
          (puthash id (max 0 (1- (apply #'min after))) layer))))
    (let ((most (apply #'max 0 (hash-table-values layer))))
      (cl-loop for n from 0 to most
               collect (cl-remove-if-not (lambda (id) (= n (gethash id layer))) ids)))))

(defun horizon-ui--clip (cx cy w h tx ty)
  "Where the line from the middle of a box (CX CY, W by H) towards TX TY leaves it."
  (let* ((dx (- tx cx)) (dy (- ty cy)))
    (if (and (< (abs dx) 1e-6) (< (abs dy) 1e-6)) (cons cx cy)
      (let ((scale (min (if (< (abs dx) 1e-6) 1e9 (/ (/ w 2.0) (abs dx)))
                        (if (< (abs dy) 1e-6) 1e9 (/ (/ h 2.0) (abs dy))))))
        (cons (+ cx (* dx scale)) (+ cy (* dy scale)))))))

(defun horizon-ui--graph-text (node context)
  (let* ((id (horizon-ui-id node)) (chosen (horizon-ui-state context id))
         (nodes (horizon-ui-prop node :nodes)) (edges (horizon-ui-prop node :edges))
         (label (lambda (name) (or (plist-get (cl-find name nodes :key (lambda (n) (plist-get n :id)) :test #'equal)
                                              :label)
                                   name))))
    (cl-loop for item in nodes
             append (let* ((name (plist-get item :id))
                           (out (cl-remove-if-not (lambda (e) (equal (plist-get e :from) name)) edges))
                           (head (horizon-ui-live (format " %s " (or (plist-get item :label) name)) node
                                                  :sub name :act (list 'set id name)
                                                  :face (if (equal chosen name) 'horizon-ui-chosen 'horizon-ui-live)
                                                  :title (or (plist-get item :label) name)
                                                  :info (plist-get item :info) :does "choose it"))
                           (width (or (plist-get context :width) 78))
                           ;; Where it leads goes on as many lines as it needs.
                           (indent (min (+ 3 (string-width head)) (/ width 2)))
                           (line (concat head (and out (propertize " → " 'face 'horizon-ui-dim))))
                           (fresh t) lines)
                      (cl-loop for (e . more) on out
                               for words = (concat (funcall label (plist-get e :to))
                                                   (when-let* ((said (plist-get e :label)))
                                                     (propertize (format " (%s)" said) 'face 'horizon-ui-dim))
                                                   (and more ","))
                               do (when (and (not fresh) (> (+ (string-width line) 1 (string-width words)) width))
                                    (push line lines)
                                    (setq line (make-string indent ?\s) fresh t))
                               (setq line (concat line (if fresh "" " ") words) fresh nil))
                      (nreverse (cons line lines))))))

(defun horizon-ui--graph-svg (node context)
  (let* ((id (horizon-ui-id node)) (chosen (horizon-ui-state context id))
         (nodes (horizon-ui-prop node :nodes)) (edges (horizon-ui-prop node :edges))
         (names (mapcar (lambda (n) (plist-get n :id)) nodes))
         (pairs (mapcar (lambda (e) (cons (plist-get e :from) (plist-get e :to))) edges))
         (cell (horizon-ui--cell)) (cw (car cell)) (ch (cdr cell))
         (width (horizon-ui--pixels context))
         (circle (eq (horizon-ui-prop node :layout 'layers) 'circle))
         (layers (unless circle (horizon-ui--layers names pairs)))
         ;; A label takes as many lines as its column leaves it room for, so
         ;; that boxes neither run into each other nor out of the picture.
         (room (if circle 22 (max 8 (- (floor (/ width (float (max 1 (length layers))) cw)) 5))))
         (lines (lambda (item) (or (horizon-ui-wrap (or (plist-get item :label) (plist-get item :id) "") room)
                                   (list ""))))
         (box-w (lambda (item) (+ (* cw (apply #'max 1 (mapcar #'string-width (funcall lines item)))) (* 2 cw))))
         (box-h (lambda (item) (round (* ch (+ 0.85 (* 1.05 (length (funcall lines item))))))))
         (tall (apply #'max (round (* 1.9 ch)) (mapcar box-h nodes)))
         (place (make-hash-table :test #'equal))
         height parts areas
         (front (horizon-ui--front)) (back (horizon-ui--back)) (muted (horizon-ui--muted))
         ;; Only the mouse sets a node and its neighbours apart from the rest.
         (lit (cl-find-if (lambda (name) (equal (plist-get context :hover) (cons id name))) names))
         (near (and lit (cons lit (cl-loop for (from . to) in pairs
                                           when (equal from lit) collect to
                                           when (equal to lit) collect from)))))
    (if circle
        (let* ((count (max 1 (length nodes)))
               (radius (min (* 0.36 width) (max 90 (* count 0.42 (apply #'max (mapcar box-w nodes)))))))
          (setq height (round (+ (* 2 radius) tall 30)))
          (cl-loop for item in nodes for n from 0
                   do (let ((angle (- (* 2 float-pi (/ n (float count))) (/ float-pi 2))))
                        (puthash (plist-get item :id)
                                 (cons (+ (/ width 2.0) (* radius (cos angle)))
                                       (+ (/ height 2.0) (* radius (sin angle))))
                                 place))))
      (let* ((most (apply #'max 1 (mapcar #'length layers)))
             (step-x (/ width (float (max 1 (length layers)))))
             (step-y (+ tall (* 0.7 ch))))
        (setq height (round (+ (* most step-y) 16)))
        (cl-loop for layer in layers for column from 0
                 do (cl-loop for name in layer for row from 0
                             do (puthash name
                                         (cons (* step-x (+ column 0.5))
                                               (+ 8 (* step-y (+ row 0.5 (/ (- most (length layer)) 2.0)))))
                                         place)))))
    (cl-flet ((add (&rest strings) (dolist (s strings) (push s parts)))
              (item (name) (cl-find name nodes :key (lambda (n) (plist-get n :id)) :test #'equal)))
      (add (format "<defs><marker id=\"tip\" viewBox=\"0 0 10 10\" refX=\"9\" refY=\"5\" markerWidth=\"7\" markerHeight=\"7\" orient=\"auto-start-reverse\"><path d=\"M0,0 L10,5 L0,10 z\" fill=\"%s\"/></marker></defs>"
                   muted))
      (dolist (edge edges)
        (when-let* ((from (gethash (plist-get edge :from) place))
                    (to (gethash (plist-get edge :to) place)))
          (let* ((a (horizon-ui--clip (car from) (cdr from) (funcall box-w (item (plist-get edge :from)))
                                      (funcall box-h (item (plist-get edge :from)))
                                      (car to) (cdr to)))
                 (b (horizon-ui--clip (car to) (cdr to) (+ 6 (funcall box-w (item (plist-get edge :to))))
                                      (+ 6 (funcall box-h (item (plist-get edge :to))))
                                      (car from) (cdr from)))
                 (strong (and lit (or (equal lit (plist-get edge :from)) (equal lit (plist-get edge :to))))))
            (add (format "<line x1=\"%.1f\" y1=\"%.1f\" x2=\"%.1f\" y2=\"%.1f\" stroke=\"%s\" stroke-width=\"%s\" opacity=\"%s\"%s/>"
                         (car a) (cdr a) (car b) (cdr b) (if strong front muted) (if strong "2" "1.5")
                         (if (and lit (not strong)) "0.35" "1")
                         (if (horizon-ui-prop node :directed t) " marker-end=\"url(#tip)\"" "")))
            (when-let* ((words (plist-get edge :label)))
              (let ((mx (/ (+ (car a) (car b)) 2.0)) (my (/ (+ (cdr a) (cdr b)) 2.0)))
                (add (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%.1f\" height=\"%.1f\" fill=\"%s\"/>"
                             (- mx (* 0.5 cw (+ 1 (string-width words)))) (- my (* 0.5 ch))
                             (* cw (+ 1 (string-width words))) (* 0.95 ch) back)
                     (horizon-ui--text mx (+ my (* 0.25 ch)) words muted "middle" (* 0.62 ch))))))))
      (dolist (entry nodes)
        (let* ((name (plist-get entry :id)) (at (gethash name place))
               (w (funcall box-w entry)) (h (funcall box-h entry)) (words (funcall lines entry))
               ;; Plain, said outright, is the quiet one among coloured nodes.
               (colour (if (eq (plist-get entry :tone) 'plain) muted
                         (horizon-ui--tone-colour (plist-get entry :tone))))
               (is-lit (horizon-ui-lit-p node context name)) (is-chosen (equal chosen name))
               (dim (and lit (not (member name near))))
               (area (horizon-ui-spot context node :sub name :act (list 'set id name)
                                      :title (or (plist-get entry :label) name)
                                      :info (plist-get entry :info)
                                      :text (format "%s: %s" (or (plist-get entry :label) name)
                                                    (or (plist-get entry :info) ""))
                                      :does "choose it")))
          (add (format "<rect x=\"%.1f\" y=\"%.1f\" width=\"%d\" height=\"%d\" rx=\"7\" fill=\"%s\" stroke=\"%s\" stroke-width=\"%s\" opacity=\"%s\"/>"
                       (- (car at) (/ w 2.0)) (- (cdr at) (/ h 2.0)) w h
                       (horizon-ui-mix back colour (cond (is-chosen 0.5) (is-lit 0.38) (t 0.18)))
                       (if (or is-lit is-chosen) front colour) (if (or is-lit is-chosen) "2.5" "1.5")
                       (if dim "0.4" "1"))
               (format "<g opacity=\"%s\">%s</g>" (if dim "0.5" "1")
                       (cl-loop for line in words for n from 0
                                concat (horizon-ui--text
                                        (car at)
                                        (+ (cdr at) (* ch (+ 0.26 (* 1.05 (- n (/ (1- (length words)) 2.0))))))
                                        line front "middle" nil (and is-chosen "bold")))))
          (setq areas (nconc (horizon-ui--area (- (car at) (/ w 2.0)) (- (cdr at) (/ h 2.0))
                                               (+ (car at) (/ w 2.0)) (+ (cdr at) (/ h 2.0)) area)
                             areas)))))
    (list (horizon-ui-picture (string-join (nreverse parts)) width height areas context))))

(horizon-ui-define graph
    "Things and what connects them: a map of concepts, what depends on what,
the states of a machine, a tree.  Every node says more about itself under
the mouse and can be chosen; the graph holds the id of the chosen node, so
a text beside it can follow with [\"=\", [\"state\", ID], \"that-node\"]."
  :group figure
  :props ((title string "Words above it." :live t)
          (nodes (list (object (id string "Its name in the edges." :required t)
                               (label string "The words in its box.")
                               (info text "A sentence about it, shown under the mouse.")
                               (tone (enum plain note tip warning good bad example insight question)
                                     "Its colour.")
                               (group string "What it belongs to; in the layout web that name stands over the nodes that share it.")))
                 "The nodes." :required t :live t)
          (edges (list (object (from string "The id it starts at." :required t)
                               (to string "The id it ends at." :required t)
                               (label string "Words on it.")))
                 "The connections.")
          (layout (enum layers circle web)
                  "layers: boxes left to right in order, for up to a dozen nodes; circle: around a ring, good for cycles; web: discs held together by their connections, for many nodes: one comes nearer with the wheel, moves it and pulls at nodes."
                  :default layers)
          (directed boolean "Whether the connections have arrows." :default t)
          (spotlight (list (object (part string "The id of another part, a badge with an action say." :required t)
                                   (nodes (list string) "The ids of the nodes that stand out." :required t)))
                     "In the layout web: while the mouse or the keyboard is on that part, those nodes stand out and the others fade.")
          (value string "The id of the node chosen from the start."))
  :menu (lambda (node) (and (fboundp 'horizon-ui-web-menu) (horizon-ui-web-menu node)))
  :example (:type graph :props (:nodes ((:id "a" :label "source" :info "What you write.")
                                        (:id "b" :label "bytecode" :info "What the compiler makes of it."))
                                :edges ((:from "a" :to "b" :label "compile"))))
  :draw (lambda (node context)
          (let ((node (let ((nodes (horizon-ui-value node :nodes context)))
                        (if (eq nodes (horizon-ui-prop node :nodes)) node
                          (list :type 'graph :id (horizon-ui-id node)
                                :props (plist-put (copy-sequence (horizon-ui-props node)) :nodes nodes))))))
            (append (horizon-ui--title-lines node context)
                    (cond ((not (horizon-ui--graphical-p context)) (horizon-ui--graph-text node context))
                          ((and (fboundp 'horizon-ui-web-draw) (horizon-ui-web-p node))
                           (horizon-ui-web-draw node context))
                          (t (horizon-ui--graph-svg node context)))))))

;;;; flow

(horizon-ui-define flow
    "Steps one after the other, as boxes with arrows: a pipeline, a
procedure, the stages of something.  It holds the number of the step
chosen (from 0), so texts beside it can explain the chosen step."
  :group figure
  :props ((title string "Words above it." :live t)
          (steps (list (object (label string "The words in the box." :required t)
                               (info text "A sentence about the step, shown under the mouse.")))
                 "The steps in order." :required t)
          (value integer "The step chosen from the start, from 0." :default 0))
  :draw (lambda (node context)
          (let* ((id (horizon-ui-id node))
                 (steps (horizon-ui-prop node :steps))
                 (now (or (horizon-ui-state context id) 0))
                 (keys (list (cons 'left (list 'add id -1 0 (1- (length steps))))
                             (cons 'right (list 'add id 1 0 (1- (length steps))))))
                 (width (plist-get context :width))
                 lines (line ""))
            (cl-loop for step in steps for n from 0
                     do (let* ((box (horizon-ui-live
                                     (format " %s " (plist-get step :label)) node
                                     :sub n :act (list 'set id n) :keys keys
                                     :face (if (= n now) 'horizon-ui-chosen
                                             (list :box (list :line-width -1 :color (horizon-ui--muted))))
                                     :title (plist-get step :label) :info (plist-get step :info)
                                     :text (format "%s: %s" (plist-get step :label) (or (plist-get step :info) ""))
                                     :does "choose it"))
                               (arrow (propertize " → " 'face 'horizon-ui-dim)))
                          (when (> (+ (string-width line) (string-width box) 3) width)
                            (push line lines) (setq line "   "))
                          (setq line (concat line (if (or (= n 0) (string-blank-p line)) "" arrow) box))))
            (push line lines)
            (append (horizon-ui--title-lines node context)
                    (nreverse lines)
                    (when-let* ((info (plist-get (nth now steps) :info)))
                      (cons "" (horizon-ui-prose info width)))))))

;;;; timeline

(horizon-ui-define timeline
    "Things that happened one after the other, each with when and what."
  :group figure
  :props ((title string "Words above it." :live t)
          (events (list (object (when string "When: a year, a date, a step." :required t)
                                (label string "What happened, in a few words." :required t)
                                (info text "A sentence more, shown under the mouse.")))
                  "The events in order." :required t))
  :draw (lambda (node context)
          (let* ((events (horizon-ui-prop node :events))
                 (when-width (apply #'max 1 (mapcar (lambda (e) (string-width (plist-get e :when))) events))))
            (append
             (horizon-ui--title-lines node context)
             (cl-loop for event in events for n from 0
                      append (list
                              (concat (propertize (horizon-ui-pad (plist-get event :when) when-width 'right)
                                                  'face 'horizon-ui-accent)
                                      (propertize (if (= n 0) " ┬ " " ┼ ") 'face 'horizon-ui-border)
                                      (horizon-ui-live (plist-get event :label) node :sub n :plain t
                                                       :title (plist-get event :when)
                                                       :info (or (plist-get event :info) (plist-get event :label))
                                                       :text (format "%s: %s. %s" (plist-get event :when)
                                                                     (plist-get event :label)
                                                                     (or (plist-get event :info) ""))))))))))

;;;; heat

(horizon-ui-define heat
    "A grid of numbers as shades: the darker, the more.  For how two things
together decide a third, or for a pattern over rows and columns."
  :group figure
  :props ((title string "Words above it." :live t)
          (columns (list string) "The words above the columns." :required t)
          (rows (list string) "The words before the rows." :required t)
          (values (list (list number)) "One list of numbers per row." :required t :live t))
  :draw (lambda (node context)
          (let* ((columns (horizon-ui-prop node :columns)) (rows (horizon-ui-prop node :rows))
                 (values (mapcar #'horizon-ui--numbers (horizon-ui-value node :values context)))
                 (all (apply #'append values))
                 (low (if all (apply #'min all) 0)) (high (if all (apply #'max all) 1))
                 (span (max 1e-9 (- high low)))
                 (row-width (apply #'max 1 (mapcar #'string-width rows)))
                 (cell (max 5 (apply #'max 1 (mapcar #'string-width columns))))
                 (back (horizon-ui--back)) (ink (horizon-ui-series-colour 0)))
            (append
             (horizon-ui--title-lines node context)
             (list (concat (make-string (1+ row-width) ?\s)
                           (mapconcat (lambda (c) (propertize (horizon-ui-pad c cell 'center) 'face 'horizon-ui-dim))
                                      columns " ")))
             (cl-loop for row in rows for r from 0
                      collect (concat
                               (horizon-ui-pad row row-width 'right) " "
                               (mapconcat
                                (lambda (c)
                                  (let* ((value (or (nth c (nth r values)) 0))
                                         (share (/ (- value low) span))
                                         (fill (horizon-ui-mix back ink (+ 0.12 (* 0.78 share)))))
                                    (horizon-ui-live
                                     (horizon-ui-pad (horizon-ui-number value) cell 'center) node
                                     :sub (format "%d-%d" r c) :skip t
                                     :face (list :background fill
                                                 :foreground (if (> share 0.55) back (horizon-ui--front)))
                                     :title (format "%s, %s" row (nth c columns))
                                     :info (horizon-ui-number value))))
                                (number-sequence 0 (1- (length columns))) " ")))))))

;;;; progress, stat

(horizon-ui-define progress
    "How far something is, as a bar."
  :group figure
  :props ((label string "What it measures." :live t)
          (value number "How far." :required t :live t)
          (max number "What counts as all of it." :default 100 :live t)
          (info string "Words for the echo area under the mouse: how far, in detail." :live t)
          (action action "What a click on the bar does, if anything.")
          (does string "Words for what a click does.")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :draw (lambda (node context)
          (let* ((most (max 1e-9 (float (let ((m (horizon-ui-value node :max context 100))) (if (numberp m) m 100)))))
                 (value (let ((v (horizon-ui-value node :value context 0))) (if (numberp v) v 0)))
                 (share (min 1.0 (max 0.0 (/ value most))))
                 (label (format "%s" (or (horizon-ui-value node :label context) "")))
                 (cells (max 8 (min 40 (- (plist-get context :width) (string-width label) 12))))
                 (full (round (* cells share)))
                 (info (horizon-ui-value node :info context))
                 (action (horizon-ui-prop node :action))
                 (line (concat (if (string-empty-p label) "" (concat label "  "))
                               (propertize (make-string full ?━) 'face 'horizon-ui-good)
                               (propertize (make-string (- cells full) ?─) 'face 'horizon-ui-dim)
                               (format "  %d %%" (round (* 100 share))))))
            ;; With something to say or do it is a place: the mouse on it
            ;; says how far in detail, a click goes where that is shown.
            (list (if (or info action)
                      (horizon-ui-live line node :act action :plain t
                                       :title (if (string-empty-p label) "Progress" label)
                                       :info (and info (format "%s" info))
                                       :does (horizon-ui-prop node :does)
                                       :menu (horizon-ui-prop node :menu))
                    line)))))

(horizon-ui-define stat
    "One number that matters, large, with what it is."
  :group figure
  :props ((label string "What the number is." :required t)
          (value any "The number or word." :required t :live t)
          (note string "A few words under it." :live t)
          (info string "Words for the echo area under the mouse: what is behind the number." :live t)
          (action action "What a click on the number does, if anything.")
          (does string "Words for what a click does.")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :draw (lambda (node context)
          (let* ((value (horizon-ui-value node :value context ""))
                 (label (horizon-ui-prop node :label ""))
                 (info (horizon-ui-value node :info context))
                 (action (horizon-ui-prop node :action))
                 (number (propertize (if (numberp value) (horizon-ui-number value) (format "%s" value))
                                     'face 'horizon-ui-heading))
                 (lines (delq nil
                              (list (propertize label 'face 'horizon-ui-dim)
                                    number
                                    (when-let* ((note (horizon-ui-value node :note context)))
                                      (propertize (format "%s" note) 'face 'horizon-ui-dim)))))
                 (wide (apply #'max (mapcar #'string-width lines))))
            ;; With something to say or do all three lines are one place, and
            ;; each as wide as the widest: a single digit alone would be too
            ;; small to point at.
            (mapcar (lambda (line)
                      (if (or info action)
                          (horizon-ui-live (concat line (make-string (max 0 (- wide (string-width line))) ?\s))
                                           node :act action :plain t
                                           :title label :info (and info (format "%s" info))
                                           :does (horizon-ui-prop node :does)
                                           :menu (horizon-ui-prop node :menu))
                        line))
                    lines))))

;;;; activity: something that is being made right now

(defun horizon-ui-span (seconds)
  "SECONDS as one says them while watching: 41 s, 2 min 5 s, 14 min."
  (let ((seconds (max 0 (round seconds))))
    (cond ((< seconds 60) (format "%d s" seconds))
          ((< seconds 600) (format "%d min %d s" (/ seconds 60) (mod seconds 60)))
          (t (format "%d min" (round seconds 60.0))))))

(defun horizon-ui-activity-line (label since usual width now)
  "One line that says LABEL is being made since SINCE, as it stands at NOW.
A sign that turns, a bar, and the time.  With USUAL, the seconds such a
thing takes, the bar fills up to there (never quite: only the thing itself
ends it); without, a piece of it walks to and fro.
The line is WIDTH columns wide, whatever it says."
  (let* ((beat (floor (* 5 now)))
         (elapsed (max 0 (- now since)))
         (about (and (numberp usual) (> usual 0)
                     (if (< usual 90) (format "%d s" (round usual)) (format "%d min" (round usual 60.0)))))
         (cells (max 8 (min 30 (- width (string-width label) 34))))
         (bar (if (and (numberp usual) (> usual 0))
                  (let ((full (round (* cells (min 0.95 (/ elapsed (float usual)))))))
                    (concat (propertize (make-string full ?━) 'face 'horizon-ui-good)
                            (propertize (make-string (- cells full) ?─) 'face 'horizon-ui-dim)))
                (let* ((piece 4) (room (max 1 (- cells piece)))
                       (step (mod beat (* 2 room)))
                       (at (if (< step room) step (- (* 2 room) step))))
                  (concat (propertize (make-string at ?─) 'face 'horizon-ui-dim)
                          (propertize (make-string piece ?━) 'face 'horizon-ui-accent)
                          (propertize (make-string (- cells piece at) ?─) 'face 'horizon-ui-dim)))))
         (time (cond ((not about) (horizon-ui-span elapsed))
                     ((<= elapsed usual) (format "%s of about %s" (horizon-ui-span elapsed) about))
                     (t (format "%s, usually %s" (horizon-ui-span elapsed) about))))
         (line (concat (propertize (string (aref "⠋⠙⠹⠸⠼⠴⠦⠧⠇⠏" (mod beat 10))) 'face 'horizon-ui-accent)
                       " " label "  " bar "  "
                       (propertize time 'face 'horizon-ui-dim))))
    (truncate-string-to-width line width nil ?\s "…")))

(horizon-ui-define activity
    "Something that is being made right now: a sign that turns, a bar and
the time since it began, all moving while it is in sight.  For a wait, so
that nothing looks as if it stood still."
  :group figure
  :props ((label string "What is being made, in a few words." :required t)
          (since number "When it began, in seconds since 1970; without it, when this was drawn.")
          (usual number "How many seconds such a thing usually takes, if that is known.")
          (tell any "For views that know more: a function of no arguments returning words to add now.")
          (info string "Words for the echo area under the mouse: more about it.")
          (action action "What a click on it does, if anything.")
          (does string "Words for what a click does.")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :draw (lambda (node context)
          (let* ((label (format "%s" (horizon-ui-prop node :label "")))
                 (since (let ((s (horizon-ui-prop node :since))) (if (numberp s) s (float-time))))
                 (usual (horizon-ui-prop node :usual))
                 (tell (horizon-ui-prop node :tell))
                 (width (max 30 (plist-get context :width)))
                 (info (horizon-ui-prop node :info))
                 (action (horizon-ui-prop node :action))
                 (now (lambda () (horizon-ui-activity-line label since usual width (float-time))))
                 ;; A line of its own for what a view knows beside: it comes and changes.
                 (more (and (functionp tell)
                            (lambda ()
                              (truncate-string-to-width
                               (propertize (concat "  " (or (ignore-errors (funcall tell)) "")) 'face 'horizon-ui-dim)
                               width nil ?\s "…"))))
                 (line (funcall now)))
            (horizon-ui-animate)
            ;; What stands in the buffer is the line as it was drawn; the
            ;; timer shows the line of the moment in its place.
            (delq nil
                  (list (propertize (if (or info action)
                                        (horizon-ui-live line node :act action :plain t :title label
                                                         :info (and info (format "%s" info))
                                                         :does (horizon-ui-prop node :does)
                                                         :menu (horizon-ui-prop node :menu))
                                      line)
                                    'horizon-ui-moving now)
                        (and more (propertize (funcall more) 'horizon-ui-moving more)))))))

;;;; drawing: a picture drawn freely, still or moving

(defvar horizon-ui--animation nil "The timer that moves the drawings, while one is in sight.")

;; Loaded anew while drawings move: the timers of the file as it was would
;; go on beside the new one, each waking Emacs for nothing.
(dolist (timer (copy-sequence timer-list))
  (when (eq (timer--function timer) 'horizon-ui--animate) (cancel-timer timer)))
(setq horizon-ui--animation nil)

(defvar horizon-ui--tick 0 "How often the timer of the drawings ran.")

(defvar horizon-ui--words-due 0.0
  "When the lines that say themselves anew are asked next, as a float time.")

(defun horizon-ui-animate ()
  "Let what has frames move from now on, while it is in sight.
A line with the property `horizon-ui-frames', a list of images, shows one
after the other, each for `horizon-ui-every' seconds (0.6 without).  A line
with the property `horizon-ui-moving', a function, shows what that returns,
asked five times a second.  The timer wakes when the next frame in sight
is due and not before, at most twenty-five times a second: every waking
costs, whatever it then draws."
  (unless (or horizon-ui--animation noninteractive)
    (setq horizon-ui--animation (run-with-timer 0.1 nil #'horizon-ui--animate))))

(defun horizon-ui--animate ()
  "Show the next frame of every moving drawing in sight; rest when there is none."
  ;; One timer at a time, whoever called.
  (when (timerp horizon-ui--animation) (cancel-timer horizon-ui--animation))
  (setq horizon-ui--animation nil)
  (cl-incf horizon-ui--tick)
  ;; Where a window ends is taken as the last redisplay left it, which costs
  ;; nothing.  Right after a view was drawn that is the end of the view
  ;; before, and what moves would be taken for out of sight and the timer
  ;; rest: so before it rests, the ends are reckoned anew, once.
  (when-let* ((wait (or (horizon-ui--move nil) (horizon-ui--move t)))
              ((not noninteractive)))
    (setq horizon-ui--animation
          (run-with-timer (max 0.04 (min 1.0 wait)) nil #'horizon-ui--animate))))

(defun horizon-ui--move (sure)
  "Show the next frame of what moves in sight, where its time has come.
The seconds until the next frame in sight is due, or nil when nothing in
sight moves.  SURE: where the windows end is reckoned anew instead of
taken from the last redisplay."
  (let* ((now (float-time)) wait
         (words (<= horizon-ui--words-due (+ now 0.01))))
    (dolist (window (window-list-1 nil 'never 'visible))
      (with-current-buffer (window-buffer window)
        (when (derived-mode-p 'horizon-ui-view-mode)
          (let ((at (window-start window)) (end (or (window-end window sure) (point-max)))
                (inhibit-read-only t) (modified (buffer-modified-p)))
            (while (and at (< at end)
                        (setq at (text-property-not-all at end 'horizon-ui-frames nil)))
              (let* ((frames (get-text-property at 'horizon-ui-frames))
                     (stop (or (next-single-property-change at 'horizon-ui-frames nil end) end))
                     (every (max 0.04 (or (get-text-property at 'horizon-ui-every) 0.6)))
                     (due (get-text-property at 'horizon-ui-due)))
                (cond
                 ;; Seen for the first time: the frame it shows stays its time.
                 ((null due) (setq due (+ now every))
                  (with-silent-modifications (put-text-property at stop 'horizon-ui-due due)))
                 ((<= due (+ now 0.01))
                  (let ((n (mod (1+ (or (get-text-property at 'horizon-ui-frame) 0)) (length frames))))
                    ;; From when it was due, so that it keeps its time on the
                    ;; whole; from now when it was long out of sight.
                    (setq due (if (> (+ due every) now) (+ due every) (+ now every)))
                    (with-silent-modifications
                      (put-text-property at stop 'horizon-ui-frame n)
                      (put-text-property at stop 'horizon-ui-due due)
                      (put-text-property at stop 'display (nth n frames))))))
                (setq wait (min (or wait 1000) (- due now)))
                (setq at stop)))
            ;; What says itself anew: the words of the moment in place of the line.
            (setq at (window-start window))
            (while (and at (< at end)
                        (setq at (text-property-not-all at end 'horizon-ui-moving nil)))
              (let ((stop (or (next-single-property-change at 'horizon-ui-moving nil end) end)))
                (setq wait (min (or wait 1000) 0.2))
                (when words
                  (when-let* ((said (ignore-errors (funcall (get-text-property at 'horizon-ui-moving))))
                              ;; The same words again change nothing, and
                              ;; nothing is drawn anew for them.
                              ((not (equal-including-properties said (get-text-property at 'display)))))
                    (with-silent-modifications (put-text-property at stop 'display said))))
                (setq at stop)))
            ;; Not `set-buffer-modified-p': that has the mode line drawn
            ;; anew at every run.
            (restore-buffer-modified-p modified)))))
    (when words (setq horizon-ui--words-due (+ now 0.2)))
    wait))

(defun horizon-ui--drawing-problem (frame)
  "What is wrong with FRAME, the inside of an SVG picture, or nil."
  (cond ((not (stringp frame)) "is no text")
        ((> (length frame) 12000) "is longer than 12000 characters")
        ((string-match-p "<script\\|<foreignObject\\|href=[\"']\\(?:https?\\|file\\|data\\):\\|<!ENTITY" frame)
         "reaches outside the picture or brings a script")
        ((with-temp-buffer
           (insert "<svg xmlns=\"http://www.w3.org/2000/svg\">" frame "</svg>")
           (and (fboundp 'libxml-parse-xml-region)
                (not (ignore-errors (libxml-parse-xml-region (point-min) (point-max))))))
         "is not well-formed SVG")))

(horizon-ui-define drawing
    "A picture drawn freely, where no other figure fits: a sketch of a
thing, a scene, a small character.  Each frame is the inside of an SVG
picture `width' by `height' units large (shapes, paths, text; no <svg>
around it, nothing from outside, no script).  With several frames it
moves, one after the other.  Use flat colours that read on a dark and on a
light background, and no background rectangle; say in `text' what it shows, for who has no pictures.
It can answer the mouse: other frames while the mouse is on it (`hover'),
something a click does (`action')."
  :group figure
  :props ((frames (list string) "The frames, each the inside of an SVG picture." :required t)
          (text string "What it shows, in words." :required t)
          (width integer "How many units, and pixels, wide." :default 160)
          (height integer "How many units, and pixels, high." :default 120)
          (every number "Seconds a frame stays; 0 for the first frame only." :default 0.6)
          (hover (list string) "Frames shown instead while the mouse or the keyboard is on it.")
          (hover-every number "Seconds a frame of `hover' stays; without it as `every', a fifth of a second at most.")
          (action action "What a click on it does, if anything.")
          (info string "Words for the echo area: more about what it shows.")
          (does string "What a click does, in two or three words." :default "do it")
          (menu any "More to do with it, for the menu of the right click: a list of (LABEL . ACTION)."))
  :problems (lambda (node)
           (append
            (cl-loop for frame in (horizon-ui-prop node :frames) for n from 1
                     for problem = (horizon-ui--drawing-problem frame)
                     when problem collect (format "frame %d %s" n problem))
            (cl-loop for frame in (horizon-ui-prop node :hover) for n from 1
                     for problem = (horizon-ui--drawing-problem frame)
                     when problem collect (format "frame %d of hover %s" n problem))))
  :draw (lambda (node context)
          (let* ((width (max 16 (min 480 (horizon-ui-prop node :width 160))))
                 (height (max 16 (min 360 (horizon-ui-prop node :height 120))))
                 (over (cl-remove-if #'horizon-ui--drawing-problem (horizon-ui-prop node :hover)))
                 (action (horizon-ui-prop node :action))
                 (menu (horizon-ui-prop node :menu))
                 ;; One place, the whole picture, when it answers the mouse.
                 (area (and (or over action menu) (horizon-ui--graphical-p context)
                            (horizon-ui-spot context node :sub "all" :skip (not action) :act action
                                             :title (horizon-ui-prop node :text "A picture")
                                             :info (horizon-ui-prop node :info)
                                             :does (and action (horizon-ui-prop node :does "do it"))
                                             :menu menu)))
                 (lit (and over (horizon-ui-lit-p node context "all")))
                 (frames (if lit over
                           (cl-remove-if #'horizon-ui--drawing-problem (horizon-ui-prop node :frames))))
                 ;; Under the mouse it is lively.
                 (every (if lit (or (horizon-ui-prop node :hover-every)
                                    (min 0.2 (max 0.05 (horizon-ui-prop node :every 0.6))))
                          (horizon-ui-prop node :every 0.6))))
            (if (not (and frames (horizon-ui--graphical-p context)))
                (list (propertize (format "[%s]" (horizon-ui-prop node :text "a picture")) 'face 'horizon-ui-dim))
              (let* ((areas (horizon-ui--area 0 0 width height area))
                     (lines (mapcar (lambda (frame) (horizon-ui-picture frame width height areas context)) frames))
                     (images (mapcar (lambda (line) (get-text-property 0 'display line)) lines))
                     (line (car lines)))
                (when (and (cdr images) (numberp every) (> every 0))
                  (setq line (propertize line 'horizon-ui-frames images 'horizon-ui-frame 0
                                         'horizon-ui-every every))
                  (horizon-ui-animate))
                (list line))))))

(provide 'horizon-ui-figure)
;;; horizon-ui-figure.el ends here
