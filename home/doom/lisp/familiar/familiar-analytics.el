;;; familiar-analytics.el --- What familiar costs, does and could do better -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; M-x familiar-analytics (Doom: SPC o $): one buffer about every request
;; familiar made, from its ledger (each request priced) and its history
;; (each prompt):
;;
;;   Figures          spend, requests, tokens, cache hits, budget left and
;;                    when it runs out at the recent pace; against the period
;;                    before (▲▼), and what the cache saved in dollars
;;   Illustration     where the money goes, as one strip cut by task
;;   Plots            spend per day (bars) with the cumulative line against
;;                    the budget; tokens in/out per day; when you ask, as a
;;                    weekday × hour heatmap; cost per task, model and
;;                    project; the model mix week by week (stacked bars)
;;   Statistics       per task and per model: requests, share of spend,
;;                    mean / median / p95 cost, tokens, output per input;
;;                    speed (median, p95 seconds, output tokens a second) and
;;                    failures, from the seconds and status each request now
;;                    records
;;   Data             the most expensive requests, linked to their prompts
;;   Insights and     rules over all of the above, each with the numbers
;;   recommendations  behind it: a task on a dearer tier than its answers
;;                    need, prompts that would cache, bursts, the forecast,
;;                    a failing model, a slow task, one project taking most,
;;                    spend growing against the period before
;;
;; Who answers decides what matters.  On a subscription nothing is billed, so
;; the page counts what the answers would have been worth over the API, as a
;; measure of use, and starts with the plan's limits: how much of each window
;; is used against how much of it has passed, where that leads by the reset,
;; and how it went before.  Over the API it counts dollars and the budget.
;; `s' chooses: subscription, API, or both; it opens on the one that answered
;; most of the last requests.
;;
;; Graphics are SVG where Emacs can show them, text (▁▂▃▅▇) otherwise.
;; Keys: s who answered · r range (all, 30, 7 days, today) · g refresh · RET the request's
;; prompt in the history · e the data as CSV · q quit.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'svg)
(require 'iso8601)

(defvar familiar-budget)
(defvar familiar-models)
(defvar familiar-task-tiers)
(defvar familiar-history-directory)
(declare-function familiar--ledger "familiar" ())
(declare-function familiar-cost "familiar" (model tokens))
(declare-function org-back-to-heading "org" (&optional invisible-ok))
(declare-function org-fold-show-entry "org-fold" (&optional hide-drawers))

(defgroup familiar-analytics nil
  "Analytics of familiar's requests."
  :group 'familiar)

(defcustom familiar-analytics-top 12
  "How many of the most expensive requests to list."
  :type 'integer)

(defcustom familiar-analytics-conversation-tasks (quote (ask acp a2a openai atuin))
  "Tasks that are conversations.
Each tool-call round is its own request, so short answers and bursts
are how they work, not a waste."
  :type (quote (repeat symbol)))

(defun familiar-analytics--automatic (groups)
  "GROUPS without the conversation tasks."
  (seq-remove (lambda (g) (memq (car g) familiar-analytics-conversation-tasks)) groups))

(defface familiar-analytics-heading '((t :inherit (outline-1 bold) :height 1.15))
  "Section headings in `familiar-analytics'.")

;;;; Data

(cl-defstruct (familiar-analytics--req (:constructor familiar-analytics--req-make)
                                       (:copier nil))
  time model task in out cached cost seconds project status
  ;; Who answered: `api' (gptel), `agent' (the coding agent, on the
  ;; subscription: cost 0) or `agent-api' (the agent, billed to an API key).
  ;; EQUIVALENT: what an agent's answer would have cost over the API.
  backend equivalent)

(defun familiar-analytics--requests (&optional since)
  "Ledger entries as structs, oldest first; only from SINCE (a time) on."
  (let (out)
    (dolist (e (familiar--ledger))
      (let ((time (ignore-errors (encode-time (iso8601-parse (nth 0 e))))))
        (when (and time (or (null since) (not (time-less-p time since))))
          (push (familiar-analytics--req-make
                 :time time :model (nth 1 e) :task (nth 2 e) :in (or (nth 3 e) 0)
                 :out (or (nth 4 e) 0) :cached (or (nth 5 e) 0) :cost (or (nth 6 e) 0.0)
                 ;; Newer entries only (older ones end at the cost).
                 :seconds (nth 7 e) :project (nth 8 e) :status (nth 9 e)
                 :backend (or (nth 10 e) 'api) :equivalent (nth 11 e))
                out))))
    (nreverse out)))

(defun familiar-analytics--subscription-p (r)
  "Non-nil if request R was answered on the subscription."
  (eq (familiar-analytics--req-backend r) 'agent))

(defun familiar-analytics--worth (r)
  "USD request R would have cost over the API.
What it did cost, or for an answer on the subscription what the agent
reported (else the price list)."
  (if (familiar-analytics--subscription-p r)
      (or (familiar-analytics--req-equivalent r)
          (ignore-errors
            (familiar-cost (familiar-analytics--req-model r)
                           (list :input (familiar-analytics--req-in r)
                                 :output (familiar-analytics--req-out r)
                                 :cached (familiar-analytics--req-cached r))))
          0.0)
    (familiar-analytics--req-cost r)))

(defvar-local familiar-analytics--view nil
  "Whose answers are shown: `subscription', `api' or `all'; nil: decide.")

(defun familiar-analytics--view (requests)
  "The view in force, REQUESTS being all of them."
  (or familiar-analytics--view
      (let ((recent (last requests 50)))
        (if (> (* 2 (cl-count-if #'familiar-analytics--subscription-p recent)) (length recent))
            'subscription
          'all))))

(defun familiar-analytics--viewed (reqs view)
  "Those of REQS that belong to VIEW.
On the subscription their cost becomes what they would have cost over the
API: it is the measure of use, and all charts and tables go by the cost."
  (pcase view
    ('subscription
     (mapcar (lambda (r)
               (let ((worth (familiar-analytics--worth r)) (r (copy-sequence r)))
                 (setf (familiar-analytics--req-cost r) worth)
                 r))
             (seq-filter #'familiar-analytics--subscription-p reqs)))
    ('api (seq-remove #'familiar-analytics--subscription-p reqs))
    (_ reqs)))

(defun familiar-analytics--backends (reqs)
  "Who answered REQS: alist (BACKEND :requests N :spent USD :worth USD).
In the order api, agent, agent-api; only those that answered."
  (let (out)
    (dolist (backend '(api agent agent-api))
      (when-let* ((mine (seq-filter (lambda (r) (eq (familiar-analytics--req-backend r) backend))
                                    reqs)))
        (push (list backend :requests (length mine)
                    :spent (familiar-analytics--sum #'familiar-analytics--req-cost mine)
                    :worth (familiar-analytics--sum #'familiar-analytics--worth mine))
              out)))
    (nreverse out)))

(defun familiar-analytics--sum (fn reqs)
  "The sum of FN over REQS."
  (apply #'+ 0 (mapcar fn reqs)))

(defun familiar-analytics--quantile (values q)
  "The Q quantile (0–1) of VALUES (numbers), nearest rank."
  (when values
    (let ((sorted (sort (copy-sequence values) #'<)))
      (nth (min (1- (length sorted)) (max 0 (1- (ceiling (* q (length sorted)))))) sorted))))

(defun familiar-analytics--day (time)
  "TIME's day as YYYY-MM-DD."
  (format-time-string "%Y-%m-%d" time))

(defun familiar-analytics--failed-p (r)
  "Non-nil if request R got no answer."
  (eq (familiar-analytics--req-status r) 'error))

(defun familiar-analytics--group (key reqs)
  "REQS grouped by KEY (a function): alist (VALUE . REQS), biggest spend first."
  (let ((table (make-hash-table :test #'equal)) groups)
    (dolist (r reqs) (push r (gethash (funcall key r) table)))
    (maphash (lambda (k v) (push (cons k (nreverse v)) groups)) table)
    (sort groups (lambda (a b) (> (familiar-analytics--sum #'familiar-analytics--req-cost (cdr a))
                                  (familiar-analytics--sum #'familiar-analytics--req-cost (cdr b)))))))

(defun familiar-analytics--days (reqs)
  "Every day from the first request in REQS to today: alist (DAY . REQS), in order."
  (when reqs
    (let* ((by-day (familiar-analytics--group (lambda (r) (familiar-analytics--day (familiar-analytics--req-time r))) reqs))
           ;; From noon: a day of 23 or 25 hours (summer time) still steps to
           ;; the next date, never twice onto one day and never over one.
           (day (date-to-time (concat (familiar-analytics--day (familiar-analytics--req-time (car reqs)))
                                      " 12:00")))
           (today (familiar-analytics--day nil))
           days)
      (while (progn (let ((d (familiar-analytics--day day)))
                      (push (cons d (cdr (assoc d by-day))) days)
                      (setq day (time-add day 86400))
                      (string< d today))))
      (nreverse days))))

;;;; Numbers

(defun familiar-analytics--usd (x)
  "X dollars as a string, with more decimals the smaller it is."
  (cond ((>= x 1) (format "$%.2f" x)) ((>= x 0.01) (format "$%.3f" x)) (t (format "$%.5f" x))))

(defun familiar-analytics--tokens (n)
  "N tokens as a short string: 812, 4.2k, 1.3M."
  (cond ((>= n 1e6) (format "%.1fM" (/ n 1e6))) ((>= n 1e3) (format "%.1fk" (/ n 1e3))) (t (format "%d" n))))

(defun familiar-analytics--pct (part whole)
  "PART as a percentage of WHOLE, 0 when WHOLE is 0."
  (if (zerop whole) 0 (* 100.0 (/ (float part) whole))))

(defun familiar-analytics--figures (reqs all)
  "Headline numbers for REQS (the range) and ALL (for the budget): a plist."
  (let* ((spent-all (familiar-analytics--sum #'familiar-analytics--req-cost all))
         (week (seq-filter (lambda (r) (time-less-p (time-subtract nil (* 7 86400)) (familiar-analytics--req-time r))) all))
         (week-days (max 1.0 (min 7.0 (/ (float-time (time-subtract nil (familiar-analytics--req-time (or (car all) (familiar-analytics--req-make :time nil))))) 86400))))
         (rate (/ (familiar-analytics--sum #'familiar-analytics--req-cost week) week-days))
         (left (and familiar-budget (- familiar-budget spent-all))))
    (list :requests (length reqs)
          :spent (familiar-analytics--sum #'familiar-analytics--req-cost reqs)
          :in (familiar-analytics--sum #'familiar-analytics--req-in reqs)
          :out (familiar-analytics--sum #'familiar-analytics--req-out reqs)
          :cached (familiar-analytics--sum #'familiar-analytics--req-cached reqs)
          :spent-all spent-all :rate rate :left left
          :runs-out (and left (> rate 0) (time-add nil (* 86400 (/ left rate)))))))

;;;; Charts

(defun familiar-analytics--svg-p ()
  "Non-nil if charts can be shown as SVG here."
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun familiar-analytics--color (face attr fallback)
  "FACE's color attribute ATTR, or FALLBACK when it has none."
  (let ((c (face-attribute face attr nil t))) (if (and (stringp c) (not (string-prefix-p "unspecified" c))) c fallback)))

(defun familiar-analytics--palette ()
  "The chart colors, from the theme: plist of :fg :bg :dim and :a to :d."
  (list :fg (familiar-analytics--color 'default :foreground "#bbc2cf")
        :bg (familiar-analytics--color 'default :background "#242730")
        :dim (familiar-analytics--color 'shadow :foreground "#5b6268")
        :a (familiar-analytics--color 'font-lock-function-name-face :foreground "#51afef")
        :b (familiar-analytics--color 'font-lock-string-face :foreground "#7bc275")
        :c (familiar-analytics--color 'warning :foreground "#FCCE7B")
        :d (familiar-analytics--color 'error :foreground "#ff665c")))

(defun familiar-analytics--chart-width ()
  "Chart width in pixels: the window's, within 360 to 1100."
  (max 360 (min 1100 (- (window-body-width nil t) 40))))

(defun familiar-analytics--insert-svg (svg alt)
  "Insert SVG as an image on its own line, ALT as its text."
  (insert-image (svg-image svg :ascent 'center) alt)
  (insert "\n"))

(defun familiar-analytics--spark (values)
  "VALUES as a text sparkline of block characters."
  (let ((max (apply #'max 1e-9 values)))
    (mapconcat (lambda (v) (string (aref "▁▂▃▄▅▆▇█" (min 7 (floor (* 7.99 (/ (float v) max))))))) values "")))

(defun familiar-analytics--daily-chart (days budget)
  "Bars of spend per day of DAYS, the cumulative line, BUDGET as a rule.
DAYS is an alist (DAY . REQS)."
  (let* ((costs (mapcar (lambda (d) (familiar-analytics--sum #'familiar-analytics--req-cost (cdr d))) days))
         (cum (let ((s 0)) (mapcar (lambda (c) (setq s (+ s c))) costs))))
    (if (not (familiar-analytics--svg-p))
        (insert (format "  per day  %s  max %s\n  in total %s  %s\n"
                        (familiar-analytics--spark costs) (familiar-analytics--usd (apply #'max 0 costs))
                        (familiar-analytics--spark cum) (familiar-analytics--usd (car (last cum)))))
      (let* ((p (familiar-analytics--palette))
             (w (familiar-analytics--chart-width)) (h 200) (left 56) (bottom 22) (top 26)
             (n (length days)) (bw (/ (float (- w left 10)) (max 1 n)))
             (max-day (apply #'max 1e-9 costs))
             (max-cum (max (car (last cum)) (if (and budget (< (car (last cum)) budget)
                                                    (> (car (last cum)) (* 0.25 budget)))
                                                budget 0)))
             (plot-h (- h top bottom))
             (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        ;; Bars (left axis: per day).
        (cl-loop for c in costs for i from 0
                 do (let ((bh (* plot-h (/ c max-day))))
                      (svg-rectangle svg (+ left (* i bw) 1) (- h bottom bh) (max 1 (- bw 2)) bh
                                     :fill (plist-get p :a) :fill-opacity 0.75)))
        ;; Cumulative line (right scale).
        (svg-polyline svg (cl-loop for c in cum for i from 0
                                   collect (cons (+ left (* (+ i 0.5) bw)) (- h bottom (* plot-h (/ c (max max-cum 1e-9))))))
                      :fill "none" :stroke (plist-get p :c) :stroke-width 2)
        (when (and budget (<= budget max-cum))
          (let ((y (- h bottom (* plot-h (/ budget max-cum)))))
            (svg-line svg left y w y :stroke (plist-get p :d) :stroke-dasharray "4,4")
            (svg-text svg (format "budget %s" (familiar-analytics--usd budget)) :x (- w 110) :y (- y 4)
                      :fill (plist-get p :d) :font-size 11)))
        (svg-text svg (familiar-analytics--usd max-day) :x 2 :y (+ top 10) :fill (plist-get p :dim) :font-size 11)
        (svg-text svg "$0" :x 2 :y (- h bottom) :fill (plist-get p :dim) :font-size 11)
        ;; Legend above the plot, so it never sits on the line.
        (svg-rectangle svg left 6 10 10 :fill (plist-get p :a) :fill-opacity 0.75)
        (svg-text svg "per day (left scale)" :x (+ left 14) :y 15 :fill (plist-get p :dim) :font-size 11)
        (svg-line svg (+ left 150) 11 (+ left 166) 11 :stroke (plist-get p :c) :stroke-width 2)
        (svg-text svg (format "in total: %s (top = %s)" (familiar-analytics--usd (car (last cum))) (familiar-analytics--usd max-cum))
                  :x (+ left 170) :y 15 :fill (plist-get p :c) :font-size 11)
        (svg-text svg (car (car days)) :x left :y (- h 6) :fill (plist-get p :dim) :font-size 11)
        (svg-text svg (car (car (last days))) :x (- w 80) :y (- h 6) :fill (plist-get p :dim) :font-size 11)
        (familiar-analytics--insert-svg svg (format "[spend per day, total %s]" (familiar-analytics--usd (car (last cum)))))))))

(defun familiar-analytics--tokens-chart (days)
  "Tokens in (up) and out (down) per day of DAYS, mirrored."
  (let ((ins (mapcar (lambda (d) (familiar-analytics--sum #'familiar-analytics--req-in (cdr d))) days))
        (outs (mapcar (lambda (d) (familiar-analytics--sum #'familiar-analytics--req-out (cdr d))) days)))
    (if (not (familiar-analytics--svg-p))
        (insert (format "  in   %s\n  out  %s\n" (familiar-analytics--spark ins) (familiar-analytics--spark outs)))
      (let* ((p (familiar-analytics--palette)) (w (familiar-analytics--chart-width)) (h 130) (left 56)
             (mid (/ h 2)) (n (length days)) (bw (/ (float (- w left 10)) (max 1 n)))
             (mx (apply #'max 1 (append ins outs))) (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        (cl-loop for i from 0 for in in ins for out in outs
                 do (let ((x (+ left (* i bw) 1)) (ih (* (- mid 8) (/ (float in) mx))) (oh (* (- mid 8) (/ (float out) mx))))
                      (svg-rectangle svg x (- mid ih) (max 1 (- bw 2)) ih :fill (plist-get p :a) :fill-opacity 0.7)
                      (svg-rectangle svg x mid (max 1 (- bw 2)) oh :fill (plist-get p :b) :fill-opacity 0.7)))
        (svg-line svg left mid w mid :stroke (plist-get p :dim))
        (svg-text svg "in" :x 2 :y 16 :fill (plist-get p :a) :font-size 11)
        (svg-text svg "out" :x 2 :y (- h 6) :fill (plist-get p :b) :font-size 11)
        (svg-text svg (familiar-analytics--tokens mx) :x 24 :y 16 :fill (plist-get p :dim) :font-size 11)
        (familiar-analytics--insert-svg svg "[tokens per day]")))))

(defun familiar-analytics--heatmap (reqs)
  "REQS by weekday and hour."
  (let ((grid (make-vector 168 0)))
    (dolist (r reqs)
      (let ((d (decode-time (familiar-analytics--req-time r))))
        (cl-incf (aref grid (+ (* 24 (mod (+ 6 (decoded-time-weekday d)) 7)) (decoded-time-hour d))))))
    (let ((mx (max 1 (seq-max grid))) (names '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")))
      (if (not (familiar-analytics--svg-p))
          (cl-loop for day below 7
                   do (insert (format "  %s %s\n" (nth day names)
                                      (mapconcat (lambda (h) (let ((v (aref grid (+ (* 24 day) h))))
                                                               (if (zerop v) "·" (string (aref "░▒▓█" (min 3 (floor (* 3.99 (/ (float v) mx)))))))))
                                                 (number-sequence 0 23) ""))))
        (let* ((p (familiar-analytics--palette)) (cell 18) (left 40) (top 16)
               (svg (svg-create (+ left (* 24 cell) 10) (+ top (* 7 cell) 6))))
          (svg-rectangle svg 0 0 (+ left (* 24 cell) 10) (+ top (* 7 cell) 6) :fill (plist-get p :bg))
          (dotimes (h 24)
            (when (zerop (mod h 3))
              (svg-text svg (format "%02d" h) :x (+ left (* h cell) 2) :y 12 :fill (plist-get p :dim) :font-size 10)))
          (dotimes (day 7)
            (svg-text svg (nth day names) :x 4 :y (+ top (* day cell) 13) :fill (plist-get p :dim) :font-size 11)
            (dotimes (h 24)
              (let ((v (aref grid (+ (* 24 day) h))))
                (svg-rectangle svg (+ left (* h cell)) (+ top (* day cell)) (- cell 2) (- cell 2)
                               :fill (if (zerop v) (plist-get p :dim) (plist-get p :b))
                               :fill-opacity (if (zerop v) 0.15 (+ 0.25 (* 0.75 (/ (float v) mx))))
                               :rx 3))))
          (familiar-analytics--insert-svg svg "[requests by weekday and hour]"))))))

(defun familiar-analytics--bars (groups total)
  "Horizontal bars: share of TOTAL spend per group of GROUPS."
  (let ((width (max 10 (- (window-body-width) 60))))
    (dolist (g groups)
      (let* ((cost (familiar-analytics--sum #'familiar-analytics--req-cost (cdr g)))
             (share (if (zerop total) 0 (/ cost total)))
             (n (round (* width share))))
        (insert (format "  %-20s " (truncate-string-to-width (format "%s" (car g)) 20))
                (propertize (make-string (max (if (> cost 0) 1 0) n) ?█) 'face 'font-lock-function-name-face)
                (format " %s  %4.1f%%  (%d)\n" (familiar-analytics--usd cost) (* 100 share) (length (cdr g))))))))

;;;; Tables

(defun familiar-analytics--stats-table (groups label total)
  "A table of GROUPS (first column LABEL), shares of TOTAL spend."
  (let* ((rows
          (cons (list label "requests" "cost" "share" "mean" "median" "p95" "in" "out" "out/in" "cached")
                (mapcar
                 (lambda (g)
                   (let* ((rs (cdr g)) (costs (mapcar #'familiar-analytics--req-cost rs))
                          (in (familiar-analytics--sum #'familiar-analytics--req-in rs))
                          (out (familiar-analytics--sum #'familiar-analytics--req-out rs))
                          (cached (familiar-analytics--sum #'familiar-analytics--req-cached rs))
                          (spend (apply #'+ costs)))
                     (list (format "%s" (car g)) (number-to-string (length rs)) (familiar-analytics--usd spend)
                           (format "%.1f%%" (familiar-analytics--pct spend total))
                           (familiar-analytics--usd (/ spend (length rs)))
                           (familiar-analytics--usd (familiar-analytics--quantile costs 0.5))
                           (familiar-analytics--usd (familiar-analytics--quantile costs 0.95))
                           (familiar-analytics--tokens in) (familiar-analytics--tokens out)
                           (format "%.2f" (if (zerop in) 0 (/ (float out) in)))
                           (format "%.0f%%" (familiar-analytics--pct cached (+ in cached))))))
                 groups)))
         (widths (apply #'cl-mapcar (lambda (&rest col) (apply #'max (mapcar #'string-width col))) rows)))
    (cl-loop for row in rows for first = t then nil
             do (insert "  "
                        (mapconcat #'identity
                                   (cl-loop for cell in row for w in widths for i from 0
                                            collect (if (zerop i) (string-pad cell w) (string-pad cell w nil t)))
                                   "  ")
                        "\n")
             (when first
               (insert "  " (propertize (make-string (+ (apply #'+ widths) (* 2 (1- (length widths)))) ?─) 'face 'shadow) "\n")))))

;;;; The plan's limits

(defvar familiar-agent-limits-file)
(defvar familiar-agent-rate-limit)
(defvar familiar-task-via)
(defvar familiar-request-via)

(defcustom familiar-analytics-other-work-function nil
  "Function of a time that returns what your agents' other work is worth.
In USD at API prices since that time, or nil.  It shares the plan's limits
with familiar, which knows only its own requests."
  :type '(choice (const :tag "None" nil) function))

(defconst familiar-analytics--windows '(("five_hour" "5 hours" 18000) ("seven_day" "week" 604800))
  "The plan's windows: (NAME LABEL SECONDS).")

(defun familiar-analytics--window (name)
  "(LABEL SECONDS) of the window NAME; variants of the week are a week long."
  (or (cdr (assoc name familiar-analytics--windows))
      (list (string-replace "_" " " name) (if (string-prefix-p "seven_day" name) 604800 18000))))

(defun familiar-analytics--limit-notes ()
  "The notes of the limits, oldest first: a list of (TIME WINDOW USED RESET)."
  (when-let* ((file (bound-and-true-p familiar-agent-limits-file)) ((file-readable-p file)))
    (with-temp-buffer
      (insert-file-contents file)
      (let (notes)
        (condition-case nil (while t (push (read (current-buffer)) notes)) (error nil))
        (nreverse notes)))))

(defun familiar-analytics-limits (&optional now)
  "The plan's windows at NOW as last reported, each a plist:
:window :label :used (0 to 1) :resets :heard :passed :forecast :full.
Passed is the share of the window gone by, forecast the use at the reset if it
goes on as so far, or nil, and full when that reaches 1, if before the reset."
  (let ((now (or now (float-time))) latest)
    (pcase-dolist (`(,time ,window ,used ,resets) (familiar-analytics--limit-notes))
      (setf (alist-get window latest nil nil #'equal) (list time used resets)))
    (let ((event (bound-and-true-p familiar-agent-rate-limit)))
      (pcase-dolist (`(,window ,used ,resets) (plist-get event :windows))
        (when (numberp used)
          (setf (alist-get window latest nil nil #'equal) (list (plist-get event :heard) used resets)))))
    (cl-loop
     for (window heard used resets) in (sort latest (lambda (a b) (string< (car a) (car b))))
     ;; A window that has begun anew since says nothing any more.
     when (and (numberp resets) (> resets now)) collect
     (pcase-let* ((`(,label ,seconds) (familiar-analytics--window window))
                  (began (- resets seconds))
                  (passed (max 0.0 (min 1.0 (/ (- now began) (float seconds)))))
                  ;; Too early in a window, a forecast is noise.
                  (forecast (and (> passed 0.1) (/ used passed))))
       (list :window window :label label :used used :resets resets :heard heard :passed passed
             :forecast forecast
             :full (and forecast (> forecast 1) (< used 1) (+ began (* seconds (/ passed used)))))))))

(defun familiar-analytics--gauge (used passed width)
  "USED (0 to 1) as a bar of WIDTH, with a mark where PASSED of the time is."
  (let ((full (round (* width (min 1 used)))) (mark (min (1- width) (floor (* width passed)))))
    (mapconcat (lambda (i)
                 (cond ((= i mark) (propertize "┃" 'face 'bold))
                       ((< i full) (propertize "█" 'face (cond ((>= used 0.9) 'error) ((> used (+ passed 0.1)) 'warning)
                                                               (t 'success))))
                       (t (propertize "░" 'face 'shadow))))
               (number-sequence 0 (1- width)) "")))

(defun familiar-analytics--when (time)
  "TIME as day and hour, short."
  (format-time-string (if (< (- time (float-time)) 72000) "%R" "%a %R") time))

(defun familiar-analytics--insert-limits (requests)
  "Insert the plan's limits, and what of REQUESTS fell into each window."
  (let ((limits (familiar-analytics-limits)) (notes (familiar-analytics--limit-notes)))
    (if (null limits)
        (insert "  Not known yet: an agent tells them with its answers.\n")
      (dolist (l limits)
        (let* ((seconds (cadr (familiar-analytics--window (plist-get l :window))))
               (began (- (plist-get l :resets) seconds))
               (own (familiar-analytics--sum
                     #'familiar-analytics--worth
                     (seq-filter (lambda (r) (and (familiar-analytics--subscription-p r)
                                                  (>= (float-time (familiar-analytics--req-time r)) began)))
                                 requests)))
               (other (and familiar-analytics-other-work-function
                           (ignore-errors (funcall familiar-analytics-other-work-function began))))
               (history (cl-loop for (_ window used) in notes when (equal window (plist-get l :window)) collect used)))
          (insert (format "  %-14s " (plist-get l :label))
                  (familiar-analytics--gauge (plist-get l :used) (plist-get l :passed) 40)
                  (propertize (format " %3.0f%%" (* 100 (plist-get l :used))) 'face 'bold)
                  (format " used, %.0f%% of the time gone; anew %s\n" (* 100 (plist-get l :passed))
                          (familiar-analytics--when (plist-get l :resets))))
          (when-let* ((forecast (plist-get l :forecast)))
            (insert (make-string 17 ?\s)
                    (if-let* ((full (plist-get l :full)))
                        (propertize (format "at this pace used up %s" (familiar-analytics--when full)) 'face 'warning)
                      (format "at this pace %.0f%% at the end" (* 100 (min 1 forecast))))
                    "\n"))
          (insert (make-string 17 ?\s)
                  (propertize (format "familiar in it: %s at API prices%s\n" (familiar-analytics--usd own)
                                      (if (and other (> other 0))
                                          (format "; your agent sessions: %s, so familiar is %.1f%%" (familiar-analytics--usd other)
                                                  (familiar-analytics--pct own (+ own other)))
                                        ""))
                              'face 'shadow))
          (when (nthcdr 2 history)
            (insert (make-string 17 ?\s) (familiar-analytics--spark (last history 60))
                    (propertize "  as it was reported\n" 'face 'shadow))))))))

(defun familiar-analytics-plan-insights (requests reqs)
  "What to do about the plan: like `familiar-analytics-insights', with a worth.
REQUESTS is every request, REQS the subscription's in the range."
  (let (out)
    (dolist (l (familiar-analytics-limits))
      (let ((used (plist-get l :used)) (left (- (plist-get l :resets) (float-time))))
        (cond
         ((or (plist-get l :full) (>= used 0.9))
          (push (list 'warning (format "The %s is used up before it begins anew" (plist-get l :label))
                      (format "%.0f%% used with %.0f%% of the time gone; it begins anew %s%s.  Leave long sessions until then, or run them on a smaller model: the limits count by what a model costs."
                              (* 100 used) (* 100 (plist-get l :passed)) (familiar-analytics--when (plist-get l :resets))
                              (if-let* ((full (plist-get l :full))) (format ", at this pace nothing is left from %s" (familiar-analytics--when full)) ""))
                      95)
                out))
         ((and (equal (plist-get l :window) "seven_day") (< left 172800) (< used 0.8))
          (push (list 'recommend (format "%.0f%% of the week is still free, and goes %s" (* 100 (- 1 used))
                                         (familiar-analytics--when (plist-get l :resets)))
                      "What is not used by then is lost: a good time for the large task, the thorough review or the bigger model."
                      (round (* 70 (- 1 used))))
                out)))))
    ;; Paid for, though the agent could have answered.
    (let* ((week (time-subtract nil (* 7 86400)))
           (paid (seq-filter (lambda (r) (and (eq (familiar-analytics--req-backend r) 'api)
                                              (> (familiar-analytics--req-cost r) 0)
                                              (time-less-p week (familiar-analytics--req-time r))
                                              ;; A task sent to the API by name is meant.
                                              (not (eq (alist-get (familiar-analytics--req-task r) (bound-and-true-p familiar-task-via)) 'api))))
                             requests))
           (cost (familiar-analytics--sum #'familiar-analytics--req-cost paid)))
      (when (> cost 0.01)
        (push (list 'recommend (format "%s was still billed over the API this week" (familiar-analytics--usd cost))
                    (format "%d requests: %s.  %s" (length paid)
                            (mapconcat (lambda (g) (format "%s %d" (car g) (length (cdr g))))
                                       (seq-take (familiar-analytics--group #'familiar-analytics--req-task paid) 4) ", ")
                            (if (eq (bound-and-true-p familiar-request-via) 'agent)
                                "The agent answers by default now; a request that names a gptel backend or tools of its own still goes over the API."
                              "(setq familiar-request-via 'agent) gives them to the subscription."))
                    (min 90 (round (+ 30 (* 20 cost)))))
              out)))
    ;; Requests nobody typed.
    (when-let* ((top (car (sort (familiar-analytics--automatic (familiar-analytics--group #'familiar-analytics--req-task reqs))
                                (lambda (a b) (> (length a) (length b))))))
                (share (familiar-analytics--pct (length (cdr top)) (length reqs)))
                ((and (>= (length (cdr top)) 50) (> share 50))))
      (let ((worth (familiar-analytics--pct (familiar-analytics--sum #'familiar-analytics--req-cost (cdr top))
                                            (familiar-analytics--sum #'familiar-analytics--req-cost reqs))))
        (push (list 'info (format "%s is %.0f%% of the requests and %.0f%% of the use" (or (car top) "unnamed") share worth)
                    (format "%d requests.  %s" (length (cdr top))
                            (if (< worth 25) "Many but small: the limits hardly notice them."
                              "A longer pause before it runs, or the fast tier, would spare the limits."))
                    (round (+ 5 (* 0.6 worth))))
              out)))
    out))

;;;; Insights

(defun familiar-analytics--impact (insight)
  "How much INSIGHT, (LEVEL TITLE TEXT [IMPACT]), is worth acting on, 0 to 100."
  (or (nth 3 insight) (pcase (car insight) ('warning 60) ('recommend 40) (_ 10))))

(defun familiar-analytics--tier-of (model)
  "The tier in `familiar-models' that MODEL serves, if any."
  (car (rassoc model (bound-and-true-p familiar-models))))

(defun familiar-analytics-insights (reqs all figures)
  "Insights over REQS (the range), ALL and FIGURES: list of (LEVEL TITLE TEXT)."
  (let (out
        (total (plist-get figures :spent))
        (fast (alist-get 'fast (bound-and-true-p familiar-models))))
    ;; The budget at this pace.
    (when-let* ((left (plist-get figures :left)) (rate (plist-get figures :rate)))
      (push (if (plist-get figures :runs-out)
                (let ((days (/ left (max rate 1e-9))))
                  (list (if (< days 14) 'warning 'info) "Budget forecast"
                        (format "%s of %s left; at the last week's %s a day it lasts %s (until %s)."
                                (familiar-analytics--usd left) (familiar-analytics--usd familiar-budget)
                                (familiar-analytics--usd rate)
                                (if (> days 365) "over a year" (format "%d days" (round days)))
                                (format-time-string "%Y-%m-%d" (plist-get figures :runs-out)))))
              (list 'info "Budget forecast" "Nothing spent in the last week."))
            out))
    ;; A task on a dearer tier whose answers are short: the fast tier would do.
    (when fast
      (dolist (g (familiar-analytics--automatic (familiar-analytics--group #'familiar-analytics--req-task reqs)))
        (let* ((rs (cdr g))
               (dear (seq-remove (lambda (r) (equal (familiar-analytics--req-model r) fast)) rs))
               (median-out (familiar-analytics--quantile (mapcar #'familiar-analytics--req-out dear) 0.5)))
          (when (and (>= (length dear) 5) median-out (< median-out 300))
            (let* ((now (familiar-analytics--sum #'familiar-analytics--req-cost dear))
                   (then (familiar-analytics--sum
                          (lambda (r) (or (ignore-errors
                                            (familiar-cost fast (list :input (familiar-analytics--req-in r)
                                                                      :output (familiar-analytics--req-out r)
                                                                      :cached (familiar-analytics--req-cached r))))
                                          (familiar-analytics--req-cost r)))
                          dear)))
              (when (> (- now then) 0.005)
                (push (list 'recommend (format "Task %s could run on the fast tier" (car g))
                            (format "%d requests on %s, answers %d tokens at the median: short enough for %s. That would have cost %s instead of %s. Set (setf (alist-get '%s familiar-task-tiers) 'fast)."
                                    (length dear) (mapconcat #'symbol-name (delete-dups (mapcar #'familiar-analytics--req-model dear)) ", ")
                                    median-out fast (familiar-analytics--usd then) (familiar-analytics--usd now) (car g))
                            (round (+ 20 (* 0.7 (familiar-analytics--pct (- now then) total)))))
                      out)))))))
    ;; Big prompts that never hit the cache.
    (let* ((big (seq-filter (lambda (r) (> (familiar-analytics--req-in r) 4000)) reqs))
           (uncached (seq-filter (lambda (r) (zerop (familiar-analytics--req-cached r))) big)))
      (when (and (>= (length uncached) 3) (> (length uncached) (* 0.8 (length big))))
        (push (list 'recommend "Large prompts aren't cached"
                    (format "%d of %d requests over 4k input tokens had no cache hits (%s input). Prompt caching bills repeated input at a tenth; it pays where the same context (a buffer, a diff) is sent again within minutes."
                            (length uncached) (length big)
                            (familiar-analytics--tokens (familiar-analytics--sum #'familiar-analytics--req-in uncached))))
              out)))
    ;; Where the money goes.
    (when-let* ((top (car (familiar-analytics--group #'familiar-analytics--req-task reqs)))
                ((> total 0)))
      (let ((share (familiar-analytics--pct (familiar-analytics--sum #'familiar-analytics--req-cost (cdr top)) total)))
        (when (> share 40)
          (push (list 'info (format "%s is %.0f%% of the cost" (car top) share)
                      (format "%d requests, %s. Its p95 request costs %s."
                              (length (cdr top)) (familiar-analytics--usd (familiar-analytics--sum #'familiar-analytics--req-cost (cdr top)))
                              (familiar-analytics--usd (familiar-analytics--quantile (mapcar #'familiar-analytics--req-cost (cdr top)) 0.95)))
                      ;; What is done about this task counts most.
                      (round (* 0.38 share)))
                out))))
    ;; Conversations: rounds within a minute re-send the growing context.
    (let* ((conv (seq-filter (lambda (r) (memq (familiar-analytics--req-task r) familiar-analytics-conversation-tasks)) reqs))
           (rounds (cl-loop for (a b) on conv
                            when (and b (< (float-time (time-subtract (familiar-analytics--req-time b) (familiar-analytics--req-time a))) 60))
                            collect b))
           (in (familiar-analytics--sum #'familiar-analytics--req-in rounds))
           (cached (familiar-analytics--sum #'familiar-analytics--req-cached rounds)))
      (when (>= (length rounds) 5)
        (push (list (if (< (familiar-analytics--pct cached (+ in cached)) 50) 'recommend 'info)
                    "Follow-up rounds re-send the conversation"
                    (format "%d of %d conversation requests came within a minute of the one before (tool calls, follow-ups): %s input, %s of it (%.0f%%) from the cache, %s spent. %s"
                            (length rounds) (length conv) (familiar-analytics--tokens (+ in cached))
                            (familiar-analytics--tokens cached) (familiar-analytics--pct cached (+ in cached))
                            (familiar-analytics--usd (familiar-analytics--sum #'familiar-analytics--req-cost rounds))
                            (if (< (familiar-analytics--pct cached (+ in cached)) 50)
                                "Caching the system prompt, tools and earlier turns would bill most of that input at a tenth."
                              "Caching already covers most of it.")))
              out)))
    ;; Bursts: many requests of one task within a minute.
    (dolist (g (familiar-analytics--automatic (familiar-analytics--group #'familiar-analytics--req-task reqs)))
      (let ((times (mapcar (lambda (r) (float-time (familiar-analytics--req-time r))) (cdr g))) (worst 0))
        (cl-loop for (a . rest) on times
                 do (setq worst (max worst (1+ (cl-count-if (lambda (b) (< (- b a) 60)) rest)))))
        (when (>= worst 8)
          (push (list 'recommend (format "Bursts of %s" (car g))
                      (format "Up to %d %s requests within one minute: the trigger fires more often than you can read the answers; a longer idle delay or a per-minute cap would save them."
                              worst (car g))
                      ;; Cheap ones in a burst are hardly worth a change.
                      (round (+ 15 (* 0.6 (familiar-analytics--pct (familiar-analytics--sum #'familiar-analytics--req-cost (cdr g))
                                                                   (max total 1e-9))))))
                out))))
    ;; Outliers: single requests far above their task's usual cost.
    (let ((outliers (cl-loop for g in (familiar-analytics--automatic (familiar-analytics--group #'familiar-analytics--req-task reqs))
                             for med = (familiar-analytics--quantile (mapcar #'familiar-analytics--req-cost (cdr g)) 0.5)
                             append (seq-filter (lambda (r) (and (> (length (cdr g)) 4)
                                                                 (> (familiar-analytics--req-cost r) (* 20 (max med 1e-6)))
                                                                 (> (familiar-analytics--req-cost r) 0.01)))
                                                (cdr g)))))
      (when outliers
        (push (list 'info (format "%d outlier request%s" (length outliers) (if (cdr outliers) "s" ""))
                    (mapconcat (lambda (r) (format "%s %s %s (%s in)" (format-time-string "%m-%d %H:%M" (familiar-analytics--req-time r))
                                                   (familiar-analytics--req-task r) (familiar-analytics--usd (familiar-analytics--req-cost r))
                                                   (familiar-analytics--tokens (familiar-analytics--req-in r))))
                               (seq-take outliers 5) "; "))
              out)))
    (ignore all)
    (nreverse out)))

;;;; More figures: against the period before, what the cache saved

(defun familiar-analytics--saved (reqs)
  "USD the cache saved on REQS.
That is their cost with cached input billed in full, less what they cost."
  (familiar-analytics--sum
   (lambda (r)
     ;; Not the subscription's answers: they cost nothing either way.
     (if (or (zerop (familiar-analytics--req-cached r))
             (familiar-analytics--subscription-p r))
         0
       (or (ignore-errors
             (- (familiar-cost (familiar-analytics--req-model r)
                               (list :input (+ (familiar-analytics--req-in r) (familiar-analytics--req-cached r))
                                     :output (familiar-analytics--req-out r)))
                (familiar-analytics--req-cost r)))
           0)))
   reqs))

(defun familiar-analytics--change (now before &optional lower-is-better)
  "NOW against BEFORE as \"▲ 12%\" or \"▼ 30%\".
Colored by whether it's good (spending less is, unless LOWER-IS-BETTER
is nil and more means more work)."
  (cond ((or (null before) (zerop before)) "")
        (t (let* ((pct (* 100.0 (/ (- now before) before)))
                  (up (> pct 0))
                  (good (if lower-is-better (not up) up)))
             (propertize (format " %s%.0f%%" (if up "▲" "▼") (abs pct))
                         'face (cond ((< (abs pct) 5) 'shadow) (good 'success) (t 'warning)))))))

;;;; Illustration: where the money goes, as one strip

(defun familiar-analytics--strip (groups total)
  "One bar the width of the window, cut into GROUPS by their share of TOTAL."
  (when (and groups (> total 0))
    (let* ((p (familiar-analytics--palette))
           (colors (list (plist-get p :a) (plist-get p :b) (plist-get p :c) (plist-get p :d)
                         (familiar-analytics--color 'font-lock-keyword-face :foreground "#c678dd")
                         (familiar-analytics--color 'font-lock-constant-face :foreground "#46d9ff")
                         (plist-get p :dim)))
           ;; The biggest six, the rest as one.
           (shown (seq-take groups 6))
           (rest (nthcdr 6 groups))
           (parts (append (mapcar (lambda (g) (cons (format "%s" (car g))
                                                    (familiar-analytics--sum #'familiar-analytics--req-cost (cdr g))))
                                  shown)
                          (and rest (list (cons (format "%d more" (length rest))
                                                (familiar-analytics--sum #'familiar-analytics--req-cost (apply #'append (mapcar #'cdr rest)))))))))
      (if (not (familiar-analytics--svg-p))
          (let ((w (max 20 (- (window-body-width) 4))))
            (insert "  ")
            (cl-loop for (name . cost) in parts for i from 0
                     do (insert (propertize (make-string (max 1 (round (* w (/ cost total)))) (aref "█▓▒░█▓▒" i))
                                            'help-echo name)))
            (insert "\n  " (mapconcat (lambda (pt) (format "%s %.0f%%" (car pt) (* 100 (/ (cdr pt) total)))) parts " · ") "\n"))
        (let* ((w (familiar-analytics--chart-width)) (h 64) (x 0.0)
               (svg (svg-create w h)))
          (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
          (cl-loop for (name . cost) in parts for color in colors
                   do (let ((bw (* (- w 2) (/ cost total))))
                        (svg-rectangle svg (+ 1 x) 4 (max 1 (- bw 1)) 30 :fill color :fill-opacity 0.85 :rx 3)
                        ;; The name inside when it fits, else nothing (the legend has it).
                        (when (> bw (* 7 (+ 5 (length name))))
                          (svg-text svg (format "%s %.0f%%" name (* 100 (/ cost total)))
                                    :x (+ x 6) :y 24 :fill (plist-get p :bg) :font-size 12 :font-weight "bold"))
                        (setq x (+ x bw))))
          ;; Legend underneath.
          (let ((lx 2))
            (cl-loop for (name . cost) in parts for color in colors
                     do (let ((label (format "%s %s" name (familiar-analytics--usd cost))))
                          (when (< (+ lx 40) w)
                            (svg-rectangle svg lx 44 10 10 :fill color :rx 2)
                            (svg-text svg label :x (+ lx 14) :y 53 :fill (plist-get p :dim) :font-size 11)
                            (setq lx (+ lx 24 (* 6.5 (length label))))))))
          (familiar-analytics--insert-svg svg (format "[spend by %s]" (mapconcat #'car parts ", "))))))))

;;;; Graph: the model mix, week by week

(defun familiar-analytics--weeks (reqs)
  "REQS by ISO week, in order: alist (\"2026-W45\" . REQS)."
  (let (weeks)
    (dolist (r reqs)
      (let ((k (format-time-string "%G-W%V" (familiar-analytics--req-time r))))
        (if (equal (caar weeks) k) (push r (cdar weeks)) (push (list k r) weeks))))
    (nreverse (mapcar (lambda (w) (cons (car w) (nreverse (cdr w)))) weeks))))

(defun familiar-analytics--mix-chart (reqs)
  "Stacked bars: each week's spend on REQS split by model."
  (let* ((weeks (familiar-analytics--weeks reqs))
         (models (mapcar #'car (familiar-analytics--group #'familiar-analytics--req-model reqs)))
         (cost-of (lambda (rs m) (familiar-analytics--sum #'familiar-analytics--req-cost
                                                          (seq-filter (lambda (r) (equal (familiar-analytics--req-model r) m)) rs)))))
    (if (not (familiar-analytics--svg-p))
        (dolist (w weeks)
          (insert (format "  %s  %s\n" (car w)
                          (mapconcat (lambda (m) (format "%s %s" m (familiar-analytics--usd (funcall cost-of (cdr w) m))))
                                     models ", "))))
      (let* ((p (familiar-analytics--palette))
             (colors (list (plist-get p :a) (plist-get p :b) (plist-get p :c) (plist-get p :d)
                           (familiar-analytics--color 'font-lock-keyword-face :foreground "#c678dd")
                           (plist-get p :dim)))
             (w (familiar-analytics--chart-width)) (h 160) (left 56) (bottom 22) (top 24)
             (n (length weeks)) (bw (min 80 (/ (float (- w left 10)) (max 1 n))))
             (totals (mapcar (lambda (wk) (familiar-analytics--sum #'familiar-analytics--req-cost (cdr wk))) weeks))
             (mx (apply #'max 1e-9 totals)) (plot-h (- h top bottom))
             (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        (cl-loop for wk in weeks for i from 0
                 do (let ((y (- h bottom)))
                      (cl-loop for m in models for color in colors
                               do (let ((bh (* plot-h (/ (funcall cost-of (cdr wk) m) mx))))
                                    (when (> bh 0)
                                      (svg-rectangle svg (+ left (* i bw) 2) (- y bh) (max 1 (- bw 4)) bh
                                                     :fill color :fill-opacity 0.85)
                                      (setq y (- y bh)))))
                      (svg-text svg (substring (car wk) 5) :x (+ left (* i bw) 2) :y (- h 6)
                                :fill (plist-get p :dim) :font-size 10)))
        (svg-text svg (familiar-analytics--usd mx) :x 2 :y (+ top 10) :fill (plist-get p :dim) :font-size 11)
        (let ((lx left))
          (cl-loop for m in models for color in colors
                   do (let ((label (format "%s" m)))
                        (svg-rectangle svg lx 6 10 10 :fill color)
                        (svg-text svg label :x (+ lx 14) :y 15 :fill (plist-get p :dim) :font-size 11)
                        (setq lx (+ lx 24 (* 6.5 (length label)))))))
        (familiar-analytics--insert-svg svg "[spend per week by model]")))))

;;;; Statistics: speed and reliability (newer ledger entries)

(defun familiar-analytics--speed-table (groups label)
  "A table of speed per group of GROUPS (first column LABEL).
Answered, failed, median and p95 seconds, output tokens a second.
Only requests that recorded their time count."
  (let* ((rows
          (cons (list label "timed" "failed" "median s" "p95 s" "out tok/s")
                (delq nil
                      (mapcar
                       (lambda (g)
                         (let* ((timed (seq-filter #'familiar-analytics--req-seconds (cdr g)))
                                (ok (seq-remove (lambda (r) (eq (familiar-analytics--req-status r) 'error)) timed))
                                (failed (- (length timed) (length ok)))
                                (secs (mapcar #'familiar-analytics--req-seconds ok))
                                (rate (let ((s (apply #'+ 0 secs)))
                                        (if (> s 0) (/ (familiar-analytics--sum #'familiar-analytics--req-out ok) s) 0))))
                           (when timed
                             (list (format "%s" (car g)) (number-to-string (length timed))
                                   (if (zerop failed) "0" (format "%d (%.0f%%)" failed (familiar-analytics--pct failed (length timed))))
                                   (if secs (format "%.1f" (familiar-analytics--quantile secs 0.5)) "–")
                                   (if secs (format "%.1f" (familiar-analytics--quantile secs 0.95)) "–")
                                   (format "%.0f" rate)))))
                       groups))))
         (widths (apply #'cl-mapcar (lambda (&rest col) (apply #'max (mapcar #'string-width col))) rows)))
    (if (null (cdr rows))
        (insert (propertize "  Requests record their time from now on; nothing timed in this range yet.\n" 'face 'shadow))
      (cl-loop for row in rows for first = t then nil
               do (insert "  " (mapconcat #'identity
                                          (cl-loop for cell in row for w in widths for i from 0
                                                   collect (if (zerop i) (string-pad cell w) (string-pad cell w nil t)))
                                          "  ")
                          "\n")
               (when first
                 (insert "  " (propertize (make-string (+ (apply #'+ widths) (* 2 (1- (length widths)))) ?─) 'face 'shadow) "\n"))))))

(defun familiar-analytics-more-insights (reqs before)
  "Insights from speed, failures, projects and the period BEFORE REQS."
  (let (out)
    ;; A model that fails often.
    (dolist (g (familiar-analytics--group #'familiar-analytics--req-model reqs))
      (let* ((timed (seq-filter #'familiar-analytics--req-seconds (cdr g)))
             (failed (cl-count 'error timed :key #'familiar-analytics--req-status)))
        (when (and (>= (length timed) 10) (> (familiar-analytics--pct failed (length timed)) 10))
          (push (list 'warning (format "%s fails %.0f%% of the time" (car g) (familiar-analytics--pct failed (length timed)))
                      (format "%d of %d timed requests got no answer. Check its backend (key, quota, network) or move its tasks to another model in familiar-models."
                              failed (length timed)))
                out))))
    ;; A slow task: the user waits on it.
    (dolist (g (familiar-analytics--group #'familiar-analytics--req-task reqs))
      (let* ((secs (delq nil (mapcar (lambda (r) (and (not (eq (familiar-analytics--req-status r) 'error))
                                                       (familiar-analytics--req-seconds r)))
                                     (cdr g))))
             (median (familiar-analytics--quantile secs 0.5)))
        (when (and (>= (length secs) 5) (> median 8)
                   (not (eq (alist-get (car g) (bound-and-true-p familiar-task-tiers)) 'fast)))
          (push (list 'recommend (format "%s takes %.0f s at the median" (car g) median)
                      (format "%d answers, p95 %.0f s. If you wait on them, the fast tier answers in a fraction: (setf (alist-get '%s familiar-task-tiers) 'fast)."
                              (length secs) (familiar-analytics--quantile secs 0.95) (car g)))
                out))))
    ;; One project takes most of it.
    (let* ((with (seq-filter #'familiar-analytics--req-project reqs))
           (spend (familiar-analytics--sum #'familiar-analytics--req-cost with))
           (top (car (familiar-analytics--group #'familiar-analytics--req-project with))))
      (when (and top (>= (length with) 10) (> spend 0))
        (let ((share (familiar-analytics--pct (familiar-analytics--sum #'familiar-analytics--req-cost (cdr top)) spend)))
          (when (> share 60)
            (push (list 'info (format "%s is %.0f%% of the cost with a known project" (car top) share)
                        (format "%d requests there, %s." (length (cdr top))
                                (familiar-analytics--usd (familiar-analytics--sum #'familiar-analytics--req-cost (cdr top)))))
                  out)))))
    ;; Against the period before.
    (when before
      (let ((now (familiar-analytics--sum #'familiar-analytics--req-cost reqs))
            (then (familiar-analytics--sum #'familiar-analytics--req-cost before)))
        (when (and (> then 0) (> now (* 2 then)) (> (- now then) 0.05))
          (let ((grew (car (sort (mapcar (lambda (g)
                                           (cons (car g) (- (familiar-analytics--sum #'familiar-analytics--req-cost (cdr g))
                                                            (familiar-analytics--sum #'familiar-analytics--req-cost
                                                                                     (seq-filter (lambda (r) (eq (familiar-analytics--req-task r) (car g))) before)))))
                                         (familiar-analytics--group #'familiar-analytics--req-task reqs))
                                 (lambda (a b) (> (cdr a) (cdr b)))))))
            (push (list 'warning (format "Spend is %.1f× the period before" (/ now then))
                        (format "%s against %s; most of the growth is %s (+%s)."
                                (familiar-analytics--usd now) (familiar-analytics--usd then)
                                (car grew) (familiar-analytics--usd (cdr grew))))
                  out)))))
    (nreverse out)))

;;;; The buffer

(defvar-local familiar-analytics--days nil "The range shown: nil (all) or a number of days.")

(defun familiar-analytics--heading (title)
  "Insert TITLE as a section heading."
  (insert "\n" (propertize title 'face 'familiar-analytics-heading) "\n\n"))

(defun familiar-analytics--render ()
  "Fill the analytics buffer for the range in `familiar-analytics--days'."
  (let* ((inhibit-read-only t)
         (all (familiar-analytics--requests))
         (view (familiar-analytics--view all)) (plan (eq view 'subscription))
         ;; Nothing is billed there: no budget, and the worth is the measure.
         (familiar-budget (and (not plan) familiar-budget))
         (since (and familiar-analytics--days
                     (if (zerop familiar-analytics--days)
                         (date-to-time (format-time-string "%F 00:00"))
                       (time-subtract nil (* 86400 familiar-analytics--days)))))
         (every (familiar-analytics--viewed (if since (familiar-analytics--requests since) all) view))
         ;; Failed requests (no tokens, $0) are counted apart: among the
         ;; answered they would pull every mean and median down.
         (reqs (seq-remove #'familiar-analytics--failed-p every))
         (failed (- (length every) (length reqs)))
         ;; The period of the same length just before, to compare with.
         (before (and since
                      (let ((from (time-subtract since (if (zerop familiar-analytics--days) 86400
                                                         (* 86400 familiar-analytics--days)))))
                        (seq-filter (lambda (r) (and (time-less-p (familiar-analytics--req-time r) since)
                                                     (not (familiar-analytics--failed-p r))))
                                    (familiar-analytics--viewed (familiar-analytics--requests from) view)))))
         (figs (familiar-analytics--figures reqs (familiar-analytics--viewed all view)))
         (total (plist-get figs :spent))
         (days (familiar-analytics--days reqs)))
    (erase-buffer)
    (insert (propertize "familiar: analytics" 'face '(:inherit familiar-analytics-heading :height 1.3))
            (propertize (format "   %s · %s · s who answered · r range · g refresh · RET prompt · e CSV\n"
                                (pcase view ('subscription "on the subscription") ('api "over the API") (_ "subscription and API"))
                                (pcase familiar-analytics--days ('nil "all time") (0 "today") (n (format "last %d days" n))))
                        'face 'shadow))
    (if (null reqs)
        (insert (if (> failed 0)
                    (format "\nNo answered requests in this range (%d failed).\n" failed)
                  "\nNo requests in this range.\n"))
      (when plan
        (familiar-analytics--heading "The plan's limits")
        (familiar-analytics--insert-limits all))
      ;; Figures
      (familiar-analytics--heading "Figures")
      (let ((in (plist-get figs :in)) (cached (plist-get figs :cached))
            (saved (familiar-analytics--saved reqs)))
        (insert (format (concat "  %s%s " (if plan "worth at API prices, not billed: %d%s requests" "spent on %d%s requests")
                                "  ·  %s a request  ·  %s in, %s out  ·  %.0f%% of input from cache\n")
                        (propertize (familiar-analytics--usd total) 'face 'bold)
                        (if before (familiar-analytics--change total (familiar-analytics--sum #'familiar-analytics--req-cost before) t) "")
                        (plist-get figs :requests)
                        (if before (familiar-analytics--change (plist-get figs :requests) (length before)) "")
                        (familiar-analytics--usd (/ total (max 1 (plist-get figs :requests))))
                        (familiar-analytics--tokens in) (familiar-analytics--tokens (plist-get figs :out))
                        (familiar-analytics--pct cached (+ in cached))))
        (when (> failed 0)
          (insert (format "  %d more failed (no answer, nothing billed); they count only under speed and reliability\n"
                          failed)))
        (when (> saved 0)
          (insert (format "  The cache saved %s (%s of input billed at a tenth)%s\n"
                          (propertize (familiar-analytics--usd saved) 'face 'success)
                          (familiar-analytics--tokens cached)
                          (if before (propertize "  ·  ▲▼ against the period before" 'face 'shadow) ""))))
        (let* ((backends (familiar-analytics--backends reqs))
               (agent (cdr (assq 'agent backends)))
               (keyed (cdr (assq 'agent-api backends))))
          (when plan
            (let ((others (seq-remove (lambda (r) (or (familiar-analytics--subscription-p r) (familiar-analytics--failed-p r)
                                                      (and since (time-less-p (familiar-analytics--req-time r) since))))
                                      all)))
              (when others
                (insert (format "  Over the API in the same time: %d requests for %s (s shows them)\n" (length others)
                                (familiar-analytics--usd (familiar-analytics--sum #'familiar-analytics--req-cost others)))))))
          (when (and agent (not plan))
            (insert (format "  The subscription answered %d of %d requests (%.0f%%): %s at API prices, not billed\n"
                            (plist-get agent :requests) (plist-get figs :requests)
                            (familiar-analytics--pct (plist-get agent :requests) (plist-get figs :requests))
                            (propertize (familiar-analytics--usd (plist-get agent :worth)) 'face 'success))))
          (when keyed
            (insert (format "  %s: %d of the agent's answers were billed to an API key (%s)\n"
                            (propertize "Not on the subscription" 'face 'warning)
                            (plist-get keyed :requests)
                            (familiar-analytics--usd (plist-get keyed :spent))))))
        (when (plist-get figs :left)
          (insert (format "  Budget: %s of %s used (%.1f%%), %s left; last week %s a day%s\n"
                          (familiar-analytics--usd (plist-get figs :spent-all)) (familiar-analytics--usd familiar-budget)
                          (familiar-analytics--pct (plist-get figs :spent-all) familiar-budget)
                          (familiar-analytics--usd (plist-get figs :left)) (familiar-analytics--usd (plist-get figs :rate))
                          (if (plist-get figs :runs-out)
                              (format-time-string ", runs out around %Y-%m-%d" (plist-get figs :runs-out)) "")))))
      ;; Insights
      (familiar-analytics--heading "Suggestions, the most worth it first")
      (dolist (i (sort (append (and plan (familiar-analytics-plan-insights all reqs))
                               (familiar-analytics-insights reqs all figs)
                               (familiar-analytics-more-insights every before))
                       (lambda (a b) (> (familiar-analytics--impact a) (familiar-analytics--impact b)))))
        (pcase-let ((`(,level ,title ,text . ,_) i))
          (insert "  " (pcase level ('warning (propertize "⚠" 'face 'warning))
                         ('recommend (propertize "➜" 'face 'success))
                         (_ (propertize "•" 'face 'font-lock-function-name-face)))
                  " " (propertize title 'face 'bold) "\n")
          (let ((start (point)))
            (insert "    " text "\n")
            (let ((fill-column (min 100 (- (window-body-width) 4))) (fill-prefix "    "))
              (fill-region start (point))))))
      ;; Illustration
      (familiar-analytics--heading (if plan "What uses the plan most" "Where the money goes"))
      (familiar-analytics--strip (familiar-analytics--group #'familiar-analytics--req-task reqs) total)
      ;; Plots
      (familiar-analytics--heading (if plan "Use per day, and in total (at API prices)" "Spend per day, and in total"))
      (familiar-analytics--daily-chart days (and (null since) familiar-budget))
      (familiar-analytics--heading "Tokens per day")
      (familiar-analytics--tokens-chart days)
      (familiar-analytics--heading "When you ask")
      (familiar-analytics--heatmap reqs)
      (familiar-analytics--heading "Where it goes: tasks")
      (familiar-analytics--bars (familiar-analytics--group #'familiar-analytics--req-task reqs) total)
      (familiar-analytics--heading "Where it goes: models")
      (familiar-analytics--bars (familiar-analytics--group #'familiar-analytics--req-model reqs) total)
      (when (cdr (familiar-analytics--weeks reqs))
        (familiar-analytics--heading "The model mix, week by week")
        (familiar-analytics--mix-chart reqs))
      (when-let* ((with (seq-filter #'familiar-analytics--req-project reqs)))
        (familiar-analytics--heading "Where it goes: projects")
        (familiar-analytics--bars (familiar-analytics--group #'familiar-analytics--req-project with)
                                  (familiar-analytics--sum #'familiar-analytics--req-cost with)))
      ;; Statistics
      (familiar-analytics--heading "Statistics per task")
      (familiar-analytics--stats-table (familiar-analytics--group #'familiar-analytics--req-task reqs) "task" total)
      (familiar-analytics--heading "Statistics per model")
      (familiar-analytics--stats-table (familiar-analytics--group #'familiar-analytics--req-model reqs) "model" total)
      (familiar-analytics--heading "Speed and reliability per model")
      (familiar-analytics--speed-table (familiar-analytics--group #'familiar-analytics--req-model every) "model")
      (familiar-analytics--heading "Speed and reliability per task")
      (familiar-analytics--speed-table (familiar-analytics--group #'familiar-analytics--req-task every) "task")
      ;; Data
      (familiar-analytics--heading (format (if plan "The %d largest requests" "The %d most expensive requests") familiar-analytics-top))
      (dolist (r (seq-take (sort (copy-sequence reqs) (lambda (a b) (> (familiar-analytics--req-cost a) (familiar-analytics--req-cost b))))
                           familiar-analytics-top))
        (insert (propertize (format "  %s  %-16s %-20s %8s  %7s in  %6s out\n"
                                    (format-time-string "%Y-%m-%d %H:%M" (familiar-analytics--req-time r))
                                    (familiar-analytics--req-task r) (familiar-analytics--req-model r)
                                    (familiar-analytics--usd (familiar-analytics--req-cost r))
                                    (familiar-analytics--tokens (familiar-analytics--req-in r))
                                    (familiar-analytics--tokens (familiar-analytics--req-out r)))
                            'familiar-analytics-req r))))
    (goto-char (point-min))))

(defun familiar-analytics-visit ()
  "The prompt of the request at point, in familiar's history."
  (interactive)
  (let* ((r (or (get-text-property (point) 'familiar-analytics-req) (user-error "No request on this line")))
         (time (familiar-analytics--req-time r))
         (file (expand-file-name (format-time-string "%Y-%m.org" time) familiar-history-directory))
         (stamp (format-time-string "%Y-%m-%d %a %H:%M" time)))
    (unless (file-exists-p file) (user-error "No history for %s (history keeps asks, not background tasks)" (format-time-string "%Y-%m" time)))
    (find-file-other-window file)
    (goto-char (point-min))
    (if (search-forward (substring stamp 0 10) nil t)
        (progn (search-forward (substring stamp -5) nil t) (org-back-to-heading t) (org-fold-show-entry))
      (message "Not in the history (background requests aren't kept there)"))))

(defun familiar-analytics-scope (view)
  "Show the answers of VIEW: `subscription', `api' or `all'."
  (interactive
   (list (cdr (assoc (completing-read "Answered by: " '("the subscription" "the API" "both") nil t)
                     '(("the subscription" . subscription) ("the API" . api) ("both" . all))))))
  (setq familiar-analytics--view view)
  (familiar-analytics--render))

(defun familiar-analytics-range ()
  "Choose the range: all time, 30 or 7 days, today."
  (interactive)
  (setq familiar-analytics--days
        (pcase (completing-read "Range: " '("all time" "last 30 days" "last 7 days" "today") nil t)
          ("all time" nil) ("last 30 days" 30) ("last 7 days" 7) ("today" 0)))
  (familiar-analytics--render))

(defun familiar-analytics-refresh ()
  "Read the ledger again and redraw."
  (interactive)
  (familiar-analytics--render))

(defun familiar-analytics-table ()
  "Return every request in the ledger as a table: (COLUMNS . ROWS).
COLUMNS are names, each of ROWS a list of strings and numbers in their
order (nil where a request has no value).  For programs that write the
figures somewhere else; `familiar-analytics-csv' writes the same."
  (cons '("time" "model" "task" "input" "output" "cached" "usd" "seconds"
          "project" "status" "backend" "api_equivalent_usd")
        (mapcar (lambda (r)
                  (list (format-time-string "%FT%T%z" (familiar-analytics--req-time r))
                        (format "%s" (familiar-analytics--req-model r))
                        (format "%s" (familiar-analytics--req-task r))
                        (familiar-analytics--req-in r) (familiar-analytics--req-out r)
                        (familiar-analytics--req-cached r) (familiar-analytics--req-cost r)
                        (familiar-analytics--req-seconds r) (familiar-analytics--req-project r)
                        (if (eq (familiar-analytics--req-status r) 'error) "error" "ok")
                        (format "%s" (familiar-analytics--req-backend r))
                        (familiar-analytics--worth r)))
                (familiar-analytics--requests))))

(defun familiar-analytics-csv (file)
  "Write every request in the ledger to FILE as CSV."
  (interactive (list (read-file-name "CSV file: " nil nil nil "familiar-requests.csv")))
  (pcase-let ((`(,columns . ,rows) (familiar-analytics-table)))
    (with-temp-file file
      (insert (string-join columns ",") "\n")
      (dolist (row rows)
        (insert (string-join
                 (cl-mapcar (lambda (column value)
                              (cond ((null value) "")
                                    ;; Money to the ten-millionth of a dollar.
                                    ((string-suffix-p "usd" column) (format "%.7f" value))
                                    (t (format "%s" value))))
                            columns row)
                 ",")
                "\n"))))
  (message "Wrote %s" (abbreviate-file-name file)))

(defvar-keymap familiar-analytics-mode-map
  :parent special-mode-map
  "RET" #'familiar-analytics-visit  "r" #'familiar-analytics-range
  "s" #'familiar-analytics-scope
  "g" #'familiar-analytics-refresh  "e" #'familiar-analytics-csv)

(define-derived-mode familiar-analytics-mode special-mode "familiar analytics"
  "Analytics of familiar's requests (see `familiar-analytics')."
  (setq-local truncate-lines t))

;;;###autoload
(defun familiar-analytics ()
  "Figures, plots, statistics and recommendations about familiar's requests."
  (interactive)
  (require 'familiar)
  (let ((buf (get-buffer-create "*familiar analytics*")))
    (pop-to-buffer buf)
    (unless (derived-mode-p 'familiar-analytics-mode) (familiar-analytics-mode))
    (familiar-analytics--render)))

(provide 'familiar-analytics)
;;; familiar-analytics.el ends here
