;;; lisp/+usage-analytics.el --- How you use Emacs, in charts and figures -*- lexical-binding: t; -*-
;;
;; The illustrated view of what `+usage-mode' records (the plain table is
;; `+usage/report'):
;;
;;   figures      commands, active hours, commands per hour, keys vs M-x
;;   suggestions  what the records say could be done faster, the most
;;                worth it first (x dismiss, U bring back, RET the command)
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
;;   b  outside Emacs instead: shell, desktop, browser, agents
;;      (+usage-beyond-view.el)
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

(defvar-local +usage-analytics--view nil
  "What the page shows: nil how you use Emacs, `outside' what you do around it.")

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
  "Non-nil if COMMAND types a character (not counted as a command).
Asked for every event of a range, so the answer is kept on the symbol."
  (and command (symbolp command)
       (eq 'yes (or (get command '+usage-analytics-typing)
                    (put command '+usage-analytics-typing
                         (if (string-match-p "self-insert" (symbol-name command)) 'yes 'no))))))

(defun +usage-analytics-m-x-p (keys)
  "Non-nil if KEYS (a key description) say the command was run with M-x.
Records made before 2026-12-24 hold the name as it was typed, key by key
(\"M-x f o o RET\", or \"SPC : f o o RET\" from the leader)."
  (and keys
       (or (equal keys "M-x")
           (string-match-p "\\`\\(?:M-x\\|\\(?:M-\\)?SPC :\\) .*RET\\'" keys))))

(defun +usage-analytics-invoked-by (keys)
  "The kind of KEYS (a key description): leader, M-x, mouse, keys or other."
  (cond ((null keys) "other")
        ((+usage-analytics-m-x-p keys) "M-x")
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
  (let ((table (make-hash-table :test #'equal)) days
        ;; The day of an event is worked out once per day, not per event:
        ;; FROM to UNTIL is the day DAY names.
        day (from 0) (until 0))
    (dolist (a active)
      (let* ((time (nth 0 (car a)))
             (_ (unless (and (<= from time) (< time until))
                  (let ((decoded (decode-time time)))
                    (setq day (format-time-string "%F" time)
                          from (float-time (encode-time (list 0 0 0 (nth 3 decoded) (nth 4 decoded)
                                                              (nth 5 decoded) nil -1 nil)))
                          until (float-time (encode-time (list 0 0 0 (1+ (nth 3 decoded)) (nth 4 decoded)
                                                               (nth 5 decoded) nil -1 nil)))))))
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

(defvar +usage-analytics--learn-memo nil
  "(EVENTS . RESULT) of the last `+usage-analytics-keys-to-learn'.
The page asks twice for the same list of events, for a section and for
the suggestions.")

(defun +usage-analytics-keys-to-learn (events)
  "Commands of EVENTS run with M-x: (BOUND UNBOUND), lists of (COMMAND N KEY).
BOUND have a key; UNBOUND are run with M-x three times or more and have none."
  (if (and events (eq events (car +usage-analytics--learn-memo)))
      (cdr +usage-analytics--learn-memo)
    (let ((result (+usage-analytics--keys-to-learn events)))
      (setq +usage-analytics--learn-memo (cons events result))
      result)))

(defun +usage-analytics--keys-to-learn (events)
  "What `+usage-analytics-keys-to-learn' returns for EVENTS, worked out."
  (let ((table (make-hash-table :test #'eq)) bound unbound)
    (dolist (e events)
      ;; M-x itself as the command: an M-x left with C-g.
      (when (and (+usage-analytics-m-x-p (nth 4 e))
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

(defun +usage-analytics--day-chart (days &optional bars line)
  "DAYS ((DAY HOURS COMMANDS) …): bars of hours, a line of commands.
BARS and LINE say what those are, when not active hours and commands run."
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
        (insert (propertize (format "  ▇ %s   ─ %s\n" (or bars "active hours") (or line "commands run"))
                            'face 'shadow))))))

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

;;;; Suggestions

;; What the records themselves show could be done with less effort, as a
;; list like the one of the CLAUDE.md page: each with a title, the
;; evidence, and a bar for what it is worth.  The worth is an estimate of
;; the seconds it cost in the range read (an M-x in place of a key about
;; 2 s, an undo right after a command 2 s, a walk of 15 moves 3 s, a chain
;; that could be one command 1.5 s each time), so a habit kept up all day
;; stands above a rare one.
;; Nothing here asks a model; `a' and `S' on the page do.

(declare-function +usage-flows-split "+usage-flows" (events))
(declare-function +usage-flows-chains "+usage-flows" (flows &optional min-count))
(declare-function +usage-flows-detours "+usage-flows" (events))
(declare-function +usage-flows-retries "+usage-flows" (events))
(declare-function +usage-flows-walks "+usage-flows" (flows))
(declare-function describe-function "help-fns" (function))

(defvar +usage-analytics-suggestions-file
  (expand-file-name "usage-suggestions.eld"
                    (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the ids of dismissed suggestions are kept.")

(defvar +usage-analytics-suggestions-shown 12
  "How many suggestions the page lists.")

(defun +usage-analytics--dismissed ()
  "The ids of the suggestions dismissed."
  (and (file-readable-p +usage-analytics-suggestions-file)
       (ignore-errors (with-temp-buffer
                        (insert-file-contents +usage-analytics-suggestions-file)
                        (read (current-buffer))))))

(defun +usage-analytics--dismissed-put (ids)
  "Keep IDS as the dismissed suggestions."
  (let ((print-length nil) (print-level nil))
    (make-directory (file-name-directory +usage-analytics-suggestions-file) t)
    (with-temp-file +usage-analytics-suggestions-file (prin1 ids (current-buffer)))))

(defvar +usage-analytics-chain-noise
  "delete\\|kill-word\\|kill-line\\|evil-append\\|evil-insert\\|evil-open\\|evil-change\\|evil-substitute\\|newline\\|/return\\|self-insert\\|-escape\\|evil-force-normal-state\\|keyboard-quit\\|scroll\\|end-of-line\\|beginning-of-line\\|undo\\|redo\\|mouse\\|minibuffer\\|vertico\\|corfu\\|yas-\\|execute-extended-command\\|recursive-edit\\|quit-window"
  "Commands of writing, correcting, moving about and of the minibuffer.
They are how text gets typed and how commands get run: a chain needs two
other commands to be worth one of its own, and none of them is suggested
a key.")

(defun +usage-analytics--chains-worth-a-command (chains)
  "CHAINS (CHAIN COUNT SECONDS) without those of typing and moving (see
`+usage-analytics-chain-noise'), and with one, the most frequent, of those
that are the same commands in another order or with more typing between."
  (let ((seen (make-hash-table :test #'equal))
        ;; Command → whether it is noise: a few hundred commands make up
        ;; the thousands of chains.
        (noise (make-hash-table :test #'eq))
        out)
    (pcase-dolist (`(,chain ,n ,secs) chains)
      ;; What makes a chain: its commands other than the noise, in any order.
      (let ((set (sort (mapcar #'symbol-name
                               (seq-remove
                                (lambda (step)
                                  (eq 'yes (or (gethash step noise)
                                               (puthash step
                                                        (if (string-match-p +usage-analytics-chain-noise
                                                                            (symbol-name step))
                                                            'yes 'no)
                                                        noise))))
                                (delete-dups (copy-sequence chain))))
                       #'string<)))
        (unless (or (gethash set seen) (< (length set) 2))
          (puthash set t seen)
          (push (list chain n secs) out))))
    (nreverse out)))

(defun +usage-analytics-impact (seconds)
  "SECONDS of estimated cost as a worth from 0 to 100: 60 s is 50."
  (round (* 100 (/ (float seconds) (+ seconds 60.0)))))

(defun +usage-analytics-suggestions (events &optional cancelled)
  "What EVENTS suggest, the most worth it first.
CANCELLED: the all-time counts of things given up, as `+usage--events-merged'
has them under :cancelled.  Each suggestion is a plist: :id (a string that
stays the same from day to day), :impact (0 to 100), :seconds (the estimate
behind it), :title, :why (lines of evidence) and :command (a symbol, or nil)."
  (let* ((flows (+usage-flows-split events))
         (learn (+usage-analytics-keys-to-learn events))
         (walks (length (+usage-flows-walks flows)))
         out)
    (cl-flet ((noise-p (command)
                (string-match-p +usage-analytics-chain-noise (symbol-name command)))
              (add (id seconds title command &rest why)
                (push (list :id id :seconds seconds :impact (+usage-analytics-impact seconds)
                            :title title :command command :why why)
                      out)))
      (pcase-dolist (`(,command ,n ,key) (car learn))
        (when (and (>= n 2) (not (noise-p command)))
          (add (format "key:%s" command) (* 2.0 n)
               (format "Press %s for %s" key command) command
               (format "Run with M-x %d times in this range; it has a key." n))))
      (pcase-dolist (`(,command ,n ,_) (seq-remove (lambda (u) (noise-p (car u))) (cadr learn)))
        (add (format "bind:%s" command) (* 2.0 n)
             (format "Give %s a key" command) command
             (format "Run with M-x %d times in this range and bound to no key." n)
             (format "In config.el: (map! :leader :desc \"…\" \"KEYS\" #'%s)" command)))
      (pcase-dolist (`(,chain ,n ,secs)
                     (seq-take (+usage-analytics--chains-worth-a-command (+usage-flows-chains flows)) 5))
        (when (>= n 6)
          (add (format "chain:%s" (mapconcat #'symbol-name chain ">")) (* 1.5 n)
               (format "One command for %s" (mapconcat #'symbol-name chain " → ")) nil
               (format "This chain ran %d times, %.0f s in all." n secs)
               "A keyboard macro (C-x ( … C-x ), then name-last-kbd-macro) or a small command of its own.")))
      (pcase-dolist (`(,command . ,n)
                     (seq-take (seq-remove (lambda (d) (+usage-analytics-typing-p (car d)))
                                           (+usage-flows-detours events))
                               5))
        (when (>= n 5)
          (add (format "detour:%s" command) (* 2.0 n)
               (format "%s is undone right after" command) command
               (format "%d times an undo followed it at once." n)
               "Its key may sit next to the one you meant, or it does more than you expect.")))
      (pcase-dolist (`(,command . ,n) (seq-take (+usage-flows-retries events) 5))
        (when (>= n 5)
          (add (format "retry:%s" command) (* 2.0 n)
               (format "%s is cancelled, then run again" command) command
               (format "%d times it was run again within 10 s of a C-g." n)
               "Its prompt may start with the wrong thing, or its first answer is slow to come.")))
      (when (>= walks 10)
        (add "walks" (* 3.0 walks) "Jump to the edit instead of walking there" nil
             (format "%d flows moved 15 times or more before their first edit." walks)
             "A search (/, SPC s s) or avy gets there in one."))
      (pcase-dolist (`(,what . ,n) cancelled)
        (when (and (eq (car-safe what) 'prefix) (>= n 5))
          (add (format "prefix:%s" (cdr what)) (* 1.5 n)
               (format "The prefix %s is started and given up" (cdr what)) nil
               (format "%d times, all time." n)
               "C-h after a prefix lists what follows it; which-key shows the same after a moment."))))
    (sort out (lambda (a b) (> (plist-get a :seconds) (plist-get b :seconds))))))

(defun +usage-analytics--bar (fraction width face)
  "A bar of WIDTH characters filled to FRACTION, in FACE."
  (let* ((eighths (round (* 8 width (max 0.0 (min 1.0 fraction)))))
         (full (/ eighths 8)) (part (% eighths 8)))
    (propertize (concat (make-string full ?█)
                        (if (> part 0) (string (aref " ▏▎▍▌▋▊▉" part)) "")
                        (make-string (max 0 (- width full (if (> part 0) 1 0))) ?\s))
                'face face)))

(defun +usage-analytics--insert-suggestions (suggestions)
  "Insert SUGGESTIONS, without the dismissed ones, as a numbered list."
  (let* ((dismissed (+usage-analytics--dismissed))
         (shown (seq-remove (lambda (s) (member (plist-get s :id) dismissed)) suggestions))
         (hidden (- (length suggestions) (length shown)))
         (n 0))
    (if (null shown)
        (insert "  Nothing the records can show.  a asks a model about the figures.\n")
      (dolist (s (seq-take shown +usage-analytics-suggestions-shown))
        (cl-incf n)
        (let ((start (point))
              (impact (plist-get s :impact)))
          (insert (format " %2d " n)
                  (+usage-analytics--bar (/ impact 100.0) 6
                                         (cond ((>= impact 60) 'error) ((>= impact 35) 'warning) (t 'shadow)))
                  " "
                  (propertize (plist-get s :title) 'face 'bold)
                  "\n")
          (dolist (why (plist-get s :why))
            (insert "            " (propertize why 'face 'shadow) "\n"))
          (put-text-property start (point) '+usage-analytics-suggestion s)))
      (when (> (length shown) n)
        (insert (propertize (format "\n  %d more of less worth are not listed.\n" (- (length shown) n))
                            'face 'shadow))))
    (when (> hidden 0)
      (insert (propertize (format "\n  %d dismissed are not shown (U: show them again).\n" hidden)
                          'face 'shadow)))))

(defun +usage-analytics--suggestion-at-point ()
  (or (get-text-property (point) '+usage-analytics-suggestion)
      (user-error "No suggestion on this line")))

(defun +usage-analytics/open ()
  "On a suggestion about a command: describe the command.
On one about something outside Emacs: what its last line says."
  (interactive)
  (let* ((suggestion (+usage-analytics--suggestion-at-point)) (command (plist-get suggestion :command)))
    (cond ((plist-get suggestion :do) (funcall (plist-get suggestion :do)))
          ((and command (fboundp command)) (describe-function command))
          (t (user-error "This suggestion is about no single command")))))

(defun +usage-analytics/dismiss ()
  "Hide the suggestion at point, for good (U brings all back)."
  (interactive)
  (let ((id (plist-get (+usage-analytics--suggestion-at-point) :id))
        (line (line-number-at-pos)))
    (+usage-analytics--dismissed-put (cons id (delete id (+usage-analytics--dismissed))))
    (+usage-analytics--render)
    (goto-char (point-min))
    (forward-line (1- line))))

(defun +usage-analytics/undismiss ()
  "Show every dismissed suggestion again."
  (interactive)
  (+usage-analytics--dismissed-put nil)
  (+usage-analytics--render))

(defun +usage-analytics--move (direction)
  "Go to the next (DIRECTION 1) or previous (-1) suggestion."
  (let ((pos (point)) found)
    (while (and (not found)
                (setq pos (if (> direction 0)
                              (next-single-property-change pos '+usage-analytics-suggestion)
                            (previous-single-property-change pos '+usage-analytics-suggestion))))
      (when (and (get-text-property pos '+usage-analytics-suggestion)
                 (or (= pos (point-min))
                     (not (eq (get-text-property (1- pos) '+usage-analytics-suggestion)
                              (get-text-property pos '+usage-analytics-suggestion)))))
        (setq found pos)))
    (if found (goto-char found) (message "No more suggestions"))))

(defun +usage-analytics/next-suggestion ()
  "Go to the next suggestion."
  (interactive)
  (+usage-analytics--move 1))

(defun +usage-analytics/previous-suggestion ()
  "Go to the previous suggestion."
  (interactive)
  (+usage-analytics--move -1))

;;;; The buffer

(declare-function +usage-beyond-view-insert "+usage-beyond-view" ())
(declare-function +usage-beyond-view--read "+usage-beyond-view" ())
(defconst +usage-analytics--directory
  (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file) buffer-file-name default-directory))
  "Where this file is.")

(defun +usage-analytics--title (what)
  "Insert the page's title; WHAT says what it is about."
  (insert (propertize "Usage analytics" 'face '(:inherit bold :height 1.5)) "\n"
          (propertize (format "%s · local only · b: %s\n" what
                              (if (eq +usage-analytics--view 'outside) "in Emacs" "outside Emacs"))
                      'face 'shadow)))

(defun +usage-analytics-switch ()
  "Change between how you use Emacs and what you do outside it."
  (interactive)
  (setq +usage-analytics--view (unless (eq +usage-analytics--view 'outside) 'outside))
  (+usage-analytics--render))

(defun +usage-analytics--render ()
  "Fill the page with what it shows."
  (if (not (eq +usage-analytics--view 'outside)) (+usage-analytics--render-emacs)
    (require '+usage-beyond-view (expand-file-name "+usage-beyond-view" +usage-analytics--directory))
    (let ((inhibit-read-only t))
      (erase-buffer)
      (+usage-analytics--title (format "outside Emacs · %s" (if +usage-analytics-days
                                                                (format "last %d days" +usage-analytics-days) "all days")))
      (+usage-beyond-view-insert)
      (goto-char (point-min)))))

(defun +usage-analytics--render-emacs ()
  "Fill the page with how you use Emacs."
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
    (+usage-analytics--title (format "in Emacs · %s of flows · counts all time"
                                     (if +usage-analytics-days (format "last %d days" +usage-analytics-days) "all days")))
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
      (+usage-analytics--heading "Suggestions")
      (+usage-analytics--insert-suggestions (+usage-analytics-suggestions events cancelled))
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
  (when (eq +usage-analytics--view 'outside) (+usage-beyond-view--read))
  (+usage-analytics--render))

(defun +usage-analytics-range ()
  "Choose how many days of flows to read."
  (interactive)
  (setq +usage-analytics-days
        (pcase (completing-read "Range: " '("last 7 days" "last 30 days" "all days") nil t)
          ("last 7 days" 7) ("last 30 days" 30) (_ nil)))
  (+usage-analytics--render))

;;;###autoload
(defun +usage/analytics (&optional view)
  "How you use Emacs: charts and figures from `+usage-mode's records.
From Lisp, VIEW `outside' shows what you do outside it (`b' on the page)."
  (interactive)
  (with-current-buffer (get-buffer-create "*usage analytics*")
    (+usage-analytics-mode)
    (setq +usage-analytics--view view)
    (pop-to-buffer (current-buffer))
    (+usage-analytics--render)))

(provide '+usage-analytics)
;;; +usage-analytics.el ends here
