;;; lisp/+usage-analytics.el --- How you use Emacs, in charts and figures -*- lexical-binding: t; -*-
;;
;; The illustrated view of what `+usage-mode' records (the plain table is
;; `+usage/report'):
;;
;;   figures      commands, active hours, commands per hour, keys vs M-x
;;   per day      active hours per day, commands as a line
;;   when         weekday × hour heatmap of active time
;;   commands     the most used, with the key that ran them most
;;   invoked by   direct keys, leader (SPC), M-x, mouse, other
;;   time         where the active time went, per mode and per project
;;   edits        how much of the work changed text
;;   keys to learn  bound commands still run with M-x; unbound ones run often
;;   abandoned    key prefixes started and given up
;;
;; Sources, all local: the flows (one event per command run, with time,
;; keys, mode, project), the counts (all time) and the time per buffer kind.
;;
;;   C-ß % or M-x +usage/analytics
;;   r  range of the flows (7, 30 days, all)    g r  refresh    q  close
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)

(declare-function +usage--merged "+usage" ())
(declare-function +usage--events-merged "+usage" ())
(declare-function +usage-flows-events "+usage-flows" (&optional days))
(defvar +usage-flows-directory)
(defvar +usage-idle-gap)
(declare-function evil-define-key "ext:evil-core" (state keymap key def &rest bindings))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))

(defvar +usage-analytics-days 30 "Days of flows read, nil for all.")

(defface +usage-analytics-heading '((t :inherit bold :height 1.2))
  "Section headings in `+usage/analytics'."
  :group 'convenience)

;;;; Data

(defun +usage-analytics--events ()
  "Flow events in range, oldest first.
Each is (START END COMMAND COUNT KEYS MODE PROJECT EDITED)."
  (+usage-flows-events
   (or +usage-analytics-days
       (let ((files (and (file-directory-p +usage-flows-directory)
                         (directory-files +usage-flows-directory nil "\\`[0-9-]+\\.eld\\'"))))
         (if files
             (1+ (floor (/ (float-time (time-subtract nil (date-to-time (concat (substring (car files) 0 10) " 00:00"))))
                           86400)))
           1)))))

(defun +usage-analytics-typing-p (command)
  "Non-nil if COMMAND types a character (not counted as a command)."
  (and (symbolp command) (string-match-p "self-insert" (symbol-name command))))

(defun +usage-analytics-invoked-by (keys)
  "The kind of KEYS (a key description): leader, M-x, mouse, keys or other."
  (cond ((null keys) "other")
        ((equal keys "M-x") "M-x")
        ((string-match-p "mouse\\|wheel\\|<down-\\|<drag-" keys) "mouse")
        ((string-match-p "\\`SPC\\b\\|\\`M-SPC\\b" keys) "leader (SPC)")
        (t "keys")))

(defun +usage-analytics-active (events)
  "Active seconds of EVENTS, attributed per event: a list of (EVENT . SECONDS).
The pause before an event counts when shorter than `+usage-idle-gap'."
  (let (last out)
    (dolist (e events)
      (let ((gap (if last (- (nth 0 e) last) 0)))
        (push (cons e (+ (if (< 0 gap (or (bound-and-true-p +usage-idle-gap) 300)) gap 0)
                         (max 0 (- (nth 1 e) (nth 0 e)))))
              out))
      (setq last (nth 1 e)))
    (nreverse out)))

(defun +usage-analytics-sum-by (key active)
  "ACTIVE ((EVENT . SECONDS) …) summed per (KEY EVENT), most first."
  (let ((table (make-hash-table :test #'equal)) out)
    (dolist (a active)
      (cl-incf (gethash (funcall key (car a)) table 0) (cdr a)))
    (maphash (lambda (k v) (push (cons k v) out)) table)
    (sort out (lambda (a b) (> (cdr a) (cdr b))))))

(defun +usage-analytics-days (active)
  "Per day of ACTIVE: list of (DAY HOURS COMMANDS), oldest first, gaps filled."
  (let ((table (make-hash-table :test #'equal)) days)
    (dolist (a active)
      (let* ((day (format-time-string "%F" (nth 0 (car a))))
             (cell (or (gethash day table) (puthash day (list 0 0) table))))
        (cl-incf (car cell) (/ (cdr a) 3600.0))
        (unless (+usage-analytics-typing-p (nth 2 (car a)))
          (cl-incf (cadr cell) (nth 3 (car a))))))
    (when (> (hash-table-count table) 0)
      (let* ((keys (sort (hash-table-keys table) #'string<))
             (time (date-to-time (concat (car keys) " 12:00")))
             (end (car (last keys))))
        (while (let ((day (format-time-string "%F" time)))
                 (push (cons day (or (gethash day table) (list 0 0))) days)
                 (string< day end))
          (setq time (time-add time 86400)))))
    (nreverse days)))

(defun +usage-analytics-grid (active)
  "ACTIVE as a vector of 168 seconds, by weekday (Monday first) and hour."
  (let ((grid (make-vector 168 0)))
    (dolist (a active grid)
      (let ((d (decode-time (nth 0 (car a)))))
        (cl-incf (aref grid (+ (* 24 (mod (+ 6 (decoded-time-weekday d)) 7)) (decoded-time-hour d)))
                 (cdr a))))))

(defun +usage-analytics-keys-to-learn (events)
  "Commands of EVENTS run with M-x: (BOUND UNBOUND), lists of (COMMAND N KEY).
BOUND have a key; UNBOUND are run with M-x three times or more and have none."
  (let ((table (make-hash-table :test #'eq)) bound unbound)
    (dolist (e events)
      ;; M-x itself as the command: an M-x left with C-g.
      (when (and (equal (nth 4 e) "M-x")
                 (not (memq (nth 2 e) (quote (execute-extended-command execute-extended-command-for-buffer)))))
        (cl-incf (gethash (nth 2 e) table 0))))
    (maphash (lambda (cmd n)
               (let ((key (ignore-errors (where-is-internal cmd nil t))))
                 (cond (key (push (list cmd n (key-description key)) bound))
                       ((>= n 3) (push (list cmd n nil) unbound)))))
             table)
    (list (sort bound (lambda (a b) (> (cadr a) (cadr b))))
          (sort unbound (lambda (a b) (> (cadr a) (cadr b)))))))

(defun +usage-analytics--top-commands (n)
  "The N most used commands of all time: list of (COMMAND COUNT (KEY . N))."
  (seq-take
   (sort (mapcar (lambda (e)
                   (let ((top (car (sort (copy-sequence (cdr e)) (lambda (a b) (> (cdr a) (cdr b)))))))
                     (list (car e) (apply #'+ (mapcar #'cdr (cdr e))) top)))
                 (+usage--merged))
         (lambda (a b) (> (cadr a) (cadr b))))
   n))

;;;; Drawing

(defun +usage-analytics--svg-p ()
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun +usage-analytics--color (face attr fallback)
  (let ((c (face-attribute face attr nil t)))
    (if (and (stringp c) (not (string-prefix-p "unspecified" c))) c fallback)))

(defun +usage-analytics--palette ()
  "Chart colors from the theme: plist :fg :bg :dim and :a to :f."
  (list :fg (+usage-analytics--color 'default :foreground "#bbc2cf")
        :bg (+usage-analytics--color 'default :background "#242730")
        :dim (+usage-analytics--color 'shadow :foreground "#5b6268")
        :a (+usage-analytics--color 'font-lock-function-name-face :foreground "#51afef")
        :b (+usage-analytics--color 'font-lock-string-face :foreground "#7bc275")
        :c (+usage-analytics--color 'font-lock-warning-face :foreground "#ecbe7b")
        :d (+usage-analytics--color 'error :foreground "#ff665c")
        :e (+usage-analytics--color 'font-lock-keyword-face :foreground "#c678dd")
        :f (+usage-analytics--color 'font-lock-constant-face :foreground "#46d9ff")))

(defun +usage-analytics--colors ()
  (let ((p (+usage-analytics--palette)))
    (mapcar (lambda (k) (plist-get p k)) '(:a :b :c :e :f :d))))

(defun +usage-analytics--width ()
  (max 360 (min 1100 (- (window-body-width nil t) 40))))

(defun +usage-analytics--insert-svg (svg alt)
  (insert-image (svg-image svg :ascent 'center) alt)
  (insert "\n"))

(defun +usage-analytics--spark (values)
  (let ((max (apply #'max 1e-9 values)))
    (mapconcat (lambda (v) (string (aref "▁▂▃▄▅▆▇█" (min 7 (floor (* 7.99 (/ (float v) max)))))))
               values "")))

(defun +usage-analytics--n (n)
  "N with a space between thousands."
  (let ((s (number-to-string n)))
    (while (string-match "\\([0-9]\\)\\([0-9]\\{3\\}\\)\\(?: \\|$\\)" s)
      (setq s (replace-match "\\1 \\2" t nil s)))
    s))

(defun +usage-analytics--hours (secs)
  (cond ((< secs 60) (format "%ds" (round secs)))
        ((< secs 3600) (format "%dm" (round secs 60)))
        (t (format "%.1fh" (/ secs 3600.0)))))

(defun +usage-analytics--heading (title)
  (insert "\n" (propertize title 'face '+usage-analytics-heading) "\n\n"))

(defun +usage-analytics--day-chart (days)
  "DAYS ((DAY HOURS COMMANDS) …): bars of hours, a line of commands."
  (let ((hours (mapcar #'cadr days)) (cmds (mapcar #'caddr days)))
    (if (not (+usage-analytics--svg-p))
        (insert (format "  hours     %s  max %.1f\n  commands  %s  max %d\n"
                        (+usage-analytics--spark hours) (apply #'max 0 hours)
                        (+usage-analytics--spark cmds) (apply #'max 0 cmds)))
      (let* ((p (+usage-analytics--palette))
             (w (+usage-analytics--width)) (h 170) (pad 30) (bottom (- h 22))
             (n (max 1 (length days)))
             (step (/ (float (- w pad pad)) n))
             (hmax (max 0.5 (apply #'max hours)))
             (cmax (max 1 (apply #'max cmds)))
             (svg (svg-create w h))
             (points nil))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        (cl-loop for d in days for i from 0
                 for x = (+ pad (* i step))
                 for bh = (* (- bottom 10) (/ (cadr d) hmax))
                 do (svg-rectangle svg (+ x 1) (- bottom bh) (max 1 (- step 2)) bh
                                   :fill (plist-get p :a) :opacity 0.85)
                 (push (cons (+ x (/ step 2)) (- bottom (* (- bottom 10) (/ (float (caddr d)) cmax)))) points)
                 (when (or (= i 0) (= i (1- n)) (and (> n 14) (zerop (mod i 7))) (<= n 14))
                   (svg-text svg (substring (car d) 5) :x (+ x (/ step 2)) :y (- h 6)
                             :font-size 10 :fill (plist-get p :dim) :text-anchor "middle")))
        (when (cdr points)
          (svg-polyline svg (nreverse points) :fill "none" :stroke (plist-get p :c) :stroke-width 2))
        (svg-text svg (format "%.1f h" hmax) :x 2 :y 12 :font-size 10 :fill (plist-get p :a))
        (svg-text svg (format "%d commands" cmax) :x (- w 2) :y 12 :font-size 10
                  :fill (plist-get p :c) :text-anchor "end")
        (svg-line svg pad bottom (- w pad) bottom :stroke (plist-get p :dim))
        (+usage-analytics--insert-svg svg "[active hours per day]")
        (insert (propertize "  ▇ active hours   ─ commands run\n" 'face 'shadow))))))

(defun +usage-analytics--heatmap (grid)
  "GRID (168 seconds, Monday first): a weekday × hour heatmap."
  (let ((mx (max 1 (seq-max grid))) (names '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")))
    (if (not (+usage-analytics--svg-p))
        (progn
          (insert "       " (mapconcat (lambda (h) (format "%-2d" h)) (number-sequence 0 23 3) "    ") "\n")
          (dotimes (d 7)
            (insert (format "  %s  " (nth d names)))
            (dotimes (h 24)
              (let ((v (aref grid (+ (* 24 d) h))))
                (insert (if (zerop v) "· " (string (aref "░▒▓█" (min 3 (floor (* 3.99 (/ (float v) mx))))) ?\s)))))
            (insert "\n")))
      (let* ((p (+usage-analytics--palette)) (cell 22) (left 40) (top 18)
             (svg (svg-create (+ left (* 24 cell) 10) (+ top (* 7 cell) 6))))
        (svg-rectangle svg 0 0 (+ left (* 24 cell) 10) (+ top (* 7 cell) 6) :fill (plist-get p :bg))
        (dotimes (h 24)
          (when (zerop (mod h 3))
            (svg-text svg (number-to-string h) :x (+ left (* h cell) (/ cell 2)) :y 12
                      :font-size 10 :fill (plist-get p :dim) :text-anchor "middle")))
        (dotimes (d 7)
          (svg-text svg (nth d names) :x 4 :y (+ top (* d cell) 15) :font-size 11 :fill (plist-get p :dim))
          (dotimes (h 24)
            (let ((v (aref grid (+ (* 24 d) h))))
              (svg-rectangle svg (+ left (* h cell) 1) (+ top (* d cell) 1) (- cell 3) (- cell 3) :rx 3
                             :fill (if (zerop v) (plist-get p :dim) (plist-get p :b))
                             :opacity (if (zerop v) 0.15 (+ 0.2 (* 0.8 (/ (float v) mx))))))))
        (+usage-analytics--insert-svg svg "[active time by weekday and hour]")))))

(defun +usage-analytics--hbars (rows &optional fmt)
  "ROWS ((LABEL VALUE NOTE) …) as horizontal bars; FMT formats VALUE."
  (let ((fmt (or fmt #'number-to-string))
        (mx (float (max 1e-9 (apply #'max (mapcar #'cadr rows))))))
    (if (not (+usage-analytics--svg-p))
        (let ((width (max 10 (- (window-body-width) 62))))
          (dolist (r rows)
            (insert (format "  %-32s %s %8s  %s\n"
                            (truncate-string-to-width (format "%s" (car r)) 32 nil nil "…")
                            (string-pad (make-string (round (* width (/ (cadr r) mx))) ?█) width)
                            (funcall fmt (cadr r))
                            (or (caddr r) "")))))
      (let* ((p (+usage-analytics--palette)) (w (+usage-analytics--width))
             (row 20) (label 230) (note 150) (h (+ 4 (* row (length rows))))
             (barw (- w label note 70))
             (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        (cl-loop for r in rows for i from 0 for y = (+ 2 (* i row))
                 do (svg-text svg (truncate-string-to-width (format "%s" (car r)) 30 nil nil "…")
                              :x 4 :y (+ y 14) :font-size 12 :fill (plist-get p :fg))
                 (svg-rectangle svg label (+ y 3) (max 2 (* barw (/ (cadr r) mx))) (- row 6) :rx 3
                                :fill (plist-get p :a) :opacity (- 1 (* 0.03 i)))
                 (svg-text svg (funcall fmt (cadr r)) :x (+ label (* barw (/ (cadr r) mx)) 6) :y (+ y 14)
                           :font-size 11 :fill (plist-get p :dim))
                 (when (caddr r)
                   (svg-text svg (caddr r) :x (- w 4) :y (+ y 14) :font-size 11
                             :fill (plist-get p :dim) :text-anchor "end")))
        (+usage-analytics--insert-svg svg "[bars]")))))

(defun +usage-analytics--strip (groups)
  "GROUPS ((LABEL . VALUE) …) as one bar cut by share, with a legend."
  (let ((total (apply #'+ (mapcar #'cdr groups))) (colors (+usage-analytics--colors)))
    (when (> total 0)
      (if (+usage-analytics--svg-p)
          (let* ((w (+usage-analytics--width)) (svg (svg-create w 26)) (x 0))
            (cl-loop for g in groups for c in colors
                     for gw = (* w (/ (float (cdr g)) total))
                     do (svg-rectangle svg x 0 gw 26 :fill c)
                     (when (> gw 40)
                       (svg-text svg (format "%d%%" (round (* 100.0 (/ (float (cdr g)) total))))
                                 :x (+ x (/ gw 2)) :y 17 :font-size 11 :fill "#1c1f24" :text-anchor "middle"))
                     (setq x (+ x gw)))
            (+usage-analytics--insert-svg svg "[share]"))
        (insert "  " (mapconcat (lambda (g) (make-string (max 1 (round (* 60 (/ (float (cdr g)) total)))) ?█))
                                groups "│")
                "\n"))
      (insert "  ")
      (cl-loop for g in groups for c in colors
               do (insert (propertize "■ " 'face `(:foreground ,c))
                          (format "%s %d%%   " (car g) (round (* 100.0 (/ (float (cdr g)) total))))))
      (insert "\n"))))

;;;; The buffer

(defun +usage-analytics--render ()
  "Fill the analytics buffer."
  (let* ((inhibit-read-only t)
         (events (+usage-analytics--events))
         (active (+usage-analytics-active events))
         (active-total (apply #'+ 0 (mapcar #'cdr active)))
         (typed (apply #'+ 0 (mapcar (lambda (e) (if (+usage-analytics-typing-p (nth 2 e)) (nth 3 e) 0)) events)))
         (run (- (apply #'+ 0 (mapcar (lambda (e) (nth 3 e)) events)) typed))
         (top (+usage-analytics--top-commands 15))
         (all-time (apply #'+ 0 (mapcar (lambda (e) (apply #'+ (mapcar #'cdr (cdr e)))) (+usage--merged))))
         (by (+usage-analytics-sum-by (lambda (e) (+usage-analytics-invoked-by (nth 4 e)))
                                      (mapcar (lambda (e) (cons e (nth 3 e)))
                                              (seq-remove (lambda (e) (+usage-analytics-typing-p (nth 2 e))) events))))
         (edited (apply #'+ 0 (mapcar (lambda (e) (if (and (nth 7 e) (not (+usage-analytics-typing-p (nth 2 e)))) (nth 3 e) 0)) events)))
         (days (+usage-analytics-days active))
         (learn (+usage-analytics-keys-to-learn events))
         (cancelled (plist-get (+usage--events-merged) :cancelled)))
    (erase-buffer)
    (insert (propertize "Usage analytics" 'face '(:inherit bold :height 1.5)) "\n"
            (propertize (format "%s of flows · counts all time · local only · r range · g r refresh · q close\n"
                                (if +usage-analytics-days (format "last %d days" +usage-analytics-days) "all days"))
                        'face 'shadow))
    (if (null events)
        (insert "\nNo flows recorded in this range: is `+usage-mode' on?\n")
      (+usage-analytics--heading "Figures")
      (let ((figure (lambda (value label)
                      (insert (propertize (format "%10s" value) 'face '(:inherit bold :height 1.3))
                              "  " (propertize label 'face 'shadow) "\n"))))
        (funcall figure (+usage-analytics--hours active-total) "active (pauses under 5 min)")
        (funcall figure (+usage-analytics--n run) "commands run in range (typing aside)")
        (funcall figure (+usage-analytics--n typed) "characters typed")
        (funcall figure (+usage-analytics--n (round (/ run (max 0.1 (/ active-total 3600.0))))) "commands per active hour")
        (funcall figure (format "%d" (length (seq-filter (lambda (d) (> (cadr d) 0)) days))) "days with activity")
        (funcall figure (+usage-analytics--n all-time) "commands counted, all time")
        (funcall figure (format "%d%%" (round (* 100.0 (/ (float edited) (max 1 run))))) "of commands changed text (typing aside)"))
      (+usage-analytics--heading "Per day")
      (+usage-analytics--day-chart days)
      (+usage-analytics--heading "When (active time, weekday × hour)")
      (+usage-analytics--heatmap (+usage-analytics-grid active))
      (+usage-analytics--heading "Invoked by")
      (+usage-analytics--strip by)
      (+usage-analytics--heading "Most used commands (all time)")
      (+usage-analytics--hbars (mapcar (lambda (c) (list (car c) (cadr c)
                                                         (and (car (caddr c))
                                                              (format "%s ×%d" (car (caddr c)) (cdr (caddr c))))))
                                       top))
      (+usage-analytics--heading "Where the time went: modes")
      (+usage-analytics--hbars (mapcar (lambda (m) (list (car m) (cdr m)))
                                       (seq-take (+usage-analytics-sum-by (lambda (e) (nth 5 e)) active) 12))
                               #'+usage-analytics--hours)
      (+usage-analytics--heading "Where the time went: projects")
      (+usage-analytics--hbars (mapcar (lambda (m) (list (or (car m) "no project") (cdr m)))
                                       (seq-take (+usage-analytics-sum-by (lambda (e) (nth 6 e)) active) 10))
                               #'+usage-analytics--hours)
      (+usage-analytics--heading "Keys to learn")
      (if (car learn)
          (progn
            (insert (propertize "  Bound, but run with M-x:\n" 'face 'shadow))
            (dolist (b (seq-take (car learn) 10))
              (insert (format "  %4d×  %-40s → %s\n" (nth 1 b) (nth 0 b) (nth 2 b)))))
        (insert "  Every bound command was run by its key.\n"))
      (when (cadr learn)
        (insert (propertize "\n  Unbound, run with M-x 3 times or more (worth a key):\n" 'face 'shadow))
        (dolist (u (seq-take (cadr learn) 10))
          (insert (format "  %4d×  %s\n" (nth 1 u) (nth 0 u)))))
      (let ((prefixes (seq-take (sort (seq-filter (lambda (c) (eq (caar c) 'prefix)) (copy-sequence cancelled))
                                      (lambda (a b) (> (cdr a) (cdr b))))
                                8)))
        (when prefixes
          (+usage-analytics--heading "Key prefixes started and given up (all time)")
          (+usage-analytics--hbars (mapcar (lambda (c) (list (cdar c) (cdr c))) prefixes)))))
    (goto-char (point-min))))

(defvar-keymap +usage-analytics-mode-map
  :parent special-mode-map
  "r" #'+usage-analytics-range
  "g" #'+usage-analytics-refresh)

(define-derived-mode +usage-analytics-mode special-mode "Usage Analytics"
  "Charts and figures of how you use Emacs."
  :interactive nil)

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+usage-analytics-mode 'normal)
    (evil-define-key 'normal +usage-analytics-mode-map
      "r" #'+usage-analytics-range
      "gr" #'+usage-analytics-refresh
      "q" #'quit-window)))

(defun +usage-analytics-refresh ()
  "Read the data again and redraw."
  (interactive)
  (+usage-analytics--render))

(defun +usage-analytics-range ()
  "Choose how many days of flows to read."
  (interactive)
  (setq +usage-analytics-days
        (pcase (completing-read "Range: " '("last 7 days" "last 30 days" "all days") nil t)
          ("last 7 days" 7) ("last 30 days" 30) (_ nil)))
  (+usage-analytics--render))

;;;###autoload
(defun +usage/analytics ()
  "How you use Emacs: charts and figures from `+usage-mode's records."
  (interactive)
  (with-current-buffer (get-buffer-create "*usage analytics*")
    (+usage-analytics-mode)
    (pop-to-buffer (current-buffer))
    (+usage-analytics--render)))

(provide '+usage-analytics)
;;; +usage-analytics.el ends here
