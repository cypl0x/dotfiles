;;; lisp/+datapass-analytics.el --- Full datapass analytics dashboard -*- lexical-binding: t; -*-
;;
;; Modeled after familiar-analytics: SVG charts, heatmaps, strips,
;; statistics tables, insights, projections, AI analysis.
;;
;; Data sources:
;;   - datapass (mobile plan from datapass.de, JSON)
;;   - +datapass-traffic.el (sent and received over the phone's network only,
;;     by the hour; it reads /sys/class/net/)
;;   - /proc/net/dev (all interfaces, packets, errors)
;;   - /proc/net/wireless (wifi signal strength)
;;   - ss (active TCP/UDP connections)
;;   - nmcli (NetworkManager: SSIDs, signal, connection history)
;;   - datapass-history.eld (our own append-only readings log)
;;
;; Sections (matching familiar-analytics 1:1):
;;   1.  Title + range + keyhints
;;   2.  Figures (one-line summary)
;;   3.  Plan usage (SVG strip)
;;   4.  GB consumed per day (SVG bar + cumulative line)
;;   5.  RX/TX per day (mirrored bars)
;;   6.  When you consume (weekday×hour heatmap)
;;   7.  Where it goes: interfaces (SVG bars)
;;   8.  Where it goes: connections (SVG bars by process)
;;   9.  Signal and speed (wifi)
;;   10. Statistics per day (table)
;;   11. Projections and forecast
;;   12. Insights and recommendations
;;   13. Active connections (live ss snapshot)
;;   14. AI analysis (familiar/gptel)
;;
;; Keys: g refresh, r range, e export CSV, q close
;;
;;; Code:

(require 'cl-lib)
(require 'svg)

(declare-function +datapass--cache "ext:+desktop" ())
(declare-function +datapass--history "ext:+desktop" ())
(declare-function +datapass--net-bytes "ext:+desktop" ())
(declare-function +datapass--human-bytes "ext:+desktop" (bytes))
(declare-function +datapass--chart-width "ext:+desktop" ())
(declare-function +datapass--palette "ext:+desktop" ())
(declare-function +datapass--insert-svg "ext:+desktop" (svg alt))
(declare-function +datapass--spark "ext:+desktop" (values))
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +analytics-ask-read "+analytics-ask" (prompt))
(unless (fboundp '+analytics-ask)
  (autoload '+analytics-ask
    (expand-file-name "+analytics-ask"
                      (file-name-directory (or load-file-name buffer-file-name default-directory)))))
(declare-function +datapass--svg-check "+desktop" ())
(declare-function +datapass--forecast "+desktop" (history))
(declare-function +datapass--forecast-text "+desktop" (forecast))
(declare-function +datapass--bar "ext:+desktop" (fraction width &optional face))
(declare-function +datapass--usage-strip "ext:+desktop" (data))
(declare-function +datapass--net-strip "ext:+desktop" (net baseline))
(declare-function +datapass--usage-chart "ext:+desktop" (history))
(declare-function +datapass--consumption-chart "ext:+desktop" (history))
(declare-function +datapass/dashboard "ext:+desktop" ())

(defvar +datapass--cache)
(defvar +datapass--fetched)
(declare-function +datapass-traffic-days "+datapass-traffic" (&optional days))
(declare-function +datapass-traffic-hours "+datapass-traffic" (&optional days))
(declare-function +datapass-traffic-total "+datapass-traffic" (&optional days))
(declare-function +datapass-traffic-note "+datapass-traffic" ())
(declare-function +datapass--refresh "+desktop" (&optional then))
(defvar +datapass-net-interface)
(defvar +datapass-history-file)
(defvar +datapass-svg-p)

(defvar-local +datapass-analytics--days nil
  "Range: nil (all), 0 (today), or N days.")

;;;; Data collection ──────────────────────────────────────────────────────────

(defun +datapass-analytics--proc-net-dev ()
  "All interfaces from /proc/net/dev → alist (NAME . (RX-BYTES TX-BYTES PACKETS-RX PACKETS-TX))."
  (let (result)
    (with-temp-buffer
      (insert-file-contents "/proc/net/dev")
      (goto-char (point-min))
      (forward-line 2)
      (while (re-search-forward "^\\s-*\\(\\S-+\\):\\s-*\\([0-9]+\\)\\s-+\\([0-9]+\\)" nil t)
        (let ((name (match-string 1))
              (rx (string-to-number (match-string 2)))
              (pkts-rx (string-to-number (match-string 3))))
          (when (re-search-forward "\\([0-9]+\\)\\s-+\\([0-9]+\\)" (line-end-position) t)
            ;; Fields after rx: packets errors drop fifo frame compressed multicast | tx-bytes tx-packets
            ;; We're at rx-packets already. Skip to tx-bytes (field 9 from start = after 8 fields)
            )
          ;; Re-parse more carefully
          (beginning-of-line)
          (when (re-search-forward ":\\s-*\\([0-9]+\\)\\(?:\\s-+[0-9]+\\)\\{7\\}\\s-+\\([0-9]+\\)\\s-+\\([0-9]+\\)" (line-end-position) t)
            (push (list name rx (string-to-number (match-string 2))
                        pkts-rx (string-to-number (match-string 3)))
                  result)))))
    (nreverse result)))

(defun +datapass-analytics--wifi-info ()
  "Wifi info: (SSID SIGNAL-DBM LINK-QUALITY FREQ RATE), or nil."
  (let ((ssid (string-trim (shell-command-to-string
                            (format "nmcli -t -f active,ssid dev wifi | grep '^yes' | cut -d: -f2"))))
        (signal (when (file-readable-p "/proc/net/wireless")
                  (with-temp-buffer
                    (insert-file-contents "/proc/net/wireless")
                    (when (re-search-forward (regexp-quote +datapass-net-interface) nil t)
                      (when (re-search-forward "\\([0-9]+\\)\\.\\s-+\\(-?[0-9]+\\)\\." (line-end-position) t)
                        (cons (string-to-number (match-string 1))
                              (string-to-number (match-string 2)))))))))
    (when (and ssid (not (string-empty-p ssid)) signal)
      (list ssid (cdr signal) (car signal)
            (string-trim (shell-command-to-string
                          (format "nmcli -t -f freq dev wifi list | head -1")))
            (string-trim (shell-command-to-string
                          (format "nmcli -t -f rate dev wifi list | head -1")))))))

(defun +datapass-analytics--connections ()
  "Active TCP connections → list of (STATE LOCAL REMOTE PROCESS)."
  (let (result)
    (dolist (line (cdr (split-string (shell-command-to-string "ss -tpn") "\n" t)))
      (when (string-match "\\(\\S-+\\)\\s-+\\S-+\\s-+\\S-+\\s-+\\(\\S-+\\)\\s-+\\(\\S-+\\)\\s-+users:((\"\\([^\"]+\\)\"" line)
        (push (list (match-string 1 line) (match-string 2 line)
                    (match-string 3 line) (match-string 4 line))
              result)))
    (nreverse result)))

;;;; Charts ───────────────────────────────────────────────────────────────────

(defun +datapass-analytics--daily-chart (days)
  "SVG chart: RX+TX per day from DAYS, with cumulative line."
  (when (and +datapass-svg-p (>= (length days) 2))
    (let* ((p (+datapass--palette))
           (w (+datapass--chart-width)) (h 200) (left 56) (bottom 22) (top 26)
           (days (reverse days))        ; they come newest first
           (totals (mapcar (lambda (d) (+ (nth 1 d) (nth 2 d))) days))
           (cum (let ((s 0)) (mapcar (lambda (c) (setq s (+ s c))) totals)))
           (n (length days))
           (bw (/ (float (- w left 10)) (max 1 n)))
           (mx-day (apply #'max 1 totals))
           (mx-cum (car (last cum)))
           (plot-h (- h top bottom))
           (svg (svg-create w h)))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      ;; Bars
      (cl-loop for total in totals for i from 0
               do (let ((bh (* plot-h (/ (float total) mx-day))))
                    (svg-rectangle svg (+ left (* i bw) 1) (- h bottom bh) (max 1 (- bw 2)) bh
                                   :fill (plist-get p :a) :fill-opacity 0.75)))
      ;; Cumulative line
      (svg-polyline svg (cl-loop for c in cum for i from 0
                                 collect (cons (+ left (* (+ i 0.5) bw))
                                               (- h bottom (* plot-h (/ (float c) (max mx-cum 1))))))
                    :fill "none" :stroke (plist-get p :c) :stroke-width 2)
      ;; Labels
      (svg-rectangle svg left 6 10 10 :fill (plist-get p :a) :fill-opacity 0.75)
      (svg-text svg (format "per day (max %s)" (+datapass--human-bytes mx-day))
                :x (+ left 14) :y 15 :fill (plist-get p :dim) :font-size 11)
      (svg-line svg (+ left 200) 11 (+ left 216) 11 :stroke (plist-get p :c) :stroke-width 2)
      (svg-text svg (format "cumulative: %s" (+datapass--human-bytes mx-cum))
                :x (+ left 220) :y 15 :fill (plist-get p :c) :font-size 11)
      (svg-text svg (+datapass--human-bytes mx-day) :x 2 :y (+ top 10) :fill (plist-get p :dim) :font-size 11)
      (svg-text svg "0" :x 2 :y (- h bottom) :fill (plist-get p :dim) :font-size 11)
      (when (car days) (svg-text svg (car (car days)) :x left :y (- h 4) :fill (plist-get p :dim) :font-size 10))
      (when (car (last days)) (svg-text svg (car (car (last days))) :x (- w 80) :y (- h 4) :fill (plist-get p :dim) :font-size 10))
      (+datapass--insert-svg svg "[traffic per day + cumulative]"))))

(defun +datapass-analytics--rxtx-chart (days)
  "SVG chart: RX (up) and TX (down) per day, mirrored."
  (when (and +datapass-svg-p (>= (length days) 2))
    (let* ((p (+datapass--palette))
           (w (+datapass--chart-width)) (h 160) (left 56) (mid (/ h 2)) (margin 16)
           (days (reverse days))        ; they come newest first
           (rxs (mapcar #'cadr days))
           (txs (mapcar #'caddr days))
           (mx (max 1 (apply #'max (append rxs txs))))
           (n (length days))
           (bw (/ (float (- w left 10)) (max 1 n)))
           (half (- mid margin))
           (svg (svg-create w h)))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      (svg-line svg left mid (- w 5) mid :stroke (plist-get p :grid))
      ;; RX bars (up from mid)
      (cl-loop for rx in rxs for i from 0
               do (let ((bh (* half (/ (float rx) mx))))
                    (svg-rectangle svg (+ left (* i bw) 1) (- mid bh) (max 1 (- bw 2)) bh
                                   :fill (plist-get p :b) :fill-opacity 0.8)))
      ;; TX bars (down from mid)
      (cl-loop for tx in txs for i from 0
               do (let ((bh (* half (/ (float tx) mx))))
                    (svg-rectangle svg (+ left (* i bw) 1) mid (max 1 (- bw 2)) bh
                                   :fill (plist-get p :d) :fill-opacity 0.8)))
      ;; Labels
      (svg-text svg (format "↓ RX %s" (+datapass--human-bytes (car (last rxs)))) :x 2 :y 12 :fill (plist-get p :b) :font-size 11)
      (svg-text svg (format "↑ TX" ) :x 2 :y (- h 4) :fill (plist-get p :d) :font-size 11)
      (svg-text svg (+datapass--human-bytes mx) :x 2 :y (- mid half -4) :fill (plist-get p :dim) :font-size 10)
      (+datapass--insert-svg svg "[RX up / TX down per day]"))))

(defun +datapass-analytics--heatmap (hours)
  "Weekday × hour heatmap from HOURS data."
  (when +datapass-svg-p
    (let ((grid (make-vector 168 0))
          (names '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")))
      ;; Fill grid: 7 days × 24 hours
      (dolist (h hours)
        (let* ((date-str (car h))
               (hour (nth 1 h))
               (total (+ (nth 2 h) (nth 3 h)))
               (time (date-to-time (concat date-str "T00:00+00:00")))
               (dow (mod (+ 6 (decoded-time-weekday (decode-time time))) 7)))
          (cl-incf (aref grid (+ (* 24 dow) hour)) total)))
      (let ((mx (max 1 (seq-max grid))))
        (if (not +datapass-svg-p)
            (cl-loop for day below 7
                     do (insert (format "  %s %s\n" (nth day names)
                                        (mapconcat (lambda (hr)
                                                     (let ((v (aref grid (+ (* 24 day) hr))))
                                                       (if (zerop v) "·" (string (aref "░▒▓█" (min 3 (floor (* 3.99 (/ (float v) mx)))))))))
                                                   (number-sequence 0 23) ""))))
          (let* ((p (+datapass--palette)) (cell 18) (lft 40) (tp 16)
                 (svg (svg-create (+ lft (* 24 cell) 10) (+ tp (* 7 cell) 6))))
            (svg-rectangle svg 0 0 (+ lft (* 24 cell) 10) (+ tp (* 7 cell) 6) :fill (plist-get p :bg))
            (dotimes (hr 24)
              (when (zerop (mod hr 3))
                (svg-text svg (format "%02d" hr) :x (+ lft (* hr cell) 2) :y 12 :fill (plist-get p :dim) :font-size 10)))
            (dotimes (day 7)
              (svg-text svg (nth day names) :x 4 :y (+ tp (* day cell) 13) :fill (plist-get p :dim) :font-size 11)
              (dotimes (hr 24)
                (let ((v (aref grid (+ (* 24 day) hr))))
                  (svg-rectangle svg (+ lft (* hr cell)) (+ tp (* day cell)) (- cell 2) (- cell 2)
                                 :fill (if (zerop v) (plist-get p :dim) (plist-get p :a))
                                 :fill-opacity (if (zerop v) 0.15 (+ 0.25 (* 0.75 (/ (float v) mx))))
                                 :rx 3))))
            (+datapass--insert-svg svg "[traffic by weekday and hour]")))))))

(defun +datapass-analytics--interface-bars ()
  "SVG bars: traffic per interface from /proc/net/dev."
  (let* ((devs (+datapass-analytics--proc-net-dev))
         (devs (seq-remove (lambda (d) (equal (car d) "lo")) devs))
         (totals (mapcar (lambda (d) (cons (car d) (+ (nth 1 d) (nth 2 d)))) devs))
         (grand (max 1 (apply #'+ (mapcar #'cdr totals)))))
    (when (and +datapass-svg-p (> (length totals) 0))
      (let* ((p (+datapass--palette))
             (colors (list (plist-get p :a) (plist-get p :b) (plist-get p :d) (plist-get p :c) (plist-get p :dim)))
             (w (+datapass--chart-width)) (h (+ 44 (* 24 (length totals))))
             (left 100) (bar-h 18)
             (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        (cl-loop for (name . total) in totals for i from 0
                 do (let ((bw (* (- w left 10) (/ (float total) (apply #'max 1 (mapcar #'cdr totals))))))
                      (svg-text svg name :x 4 :y (+ 16 (* i (+ bar-h 6))) :fill (plist-get p :fg) :font-size 12)
                      (svg-rectangle svg left (+ 4 (* i (+ bar-h 6))) (max 1 bw) bar-h
                                     :fill (nth (mod i 5) colors) :fill-opacity 0.8 :rx 3)
                      (svg-text svg (+datapass--human-bytes total)
                                :x (+ left bw 6) :y (+ 18 (* i (+ bar-h 6)))
                                :fill (plist-get p :dim) :font-size 11)))
        (+datapass--insert-svg svg "[traffic per interface]")))))

;;;; Insights ─────────────────────────────────────────────────────────────────

(defun +datapass-analytics--insights (data history days-data)
  "Insights from DATA (current), HISTORY (readings), DAYS-DATA (traffic by day)."
  (let (out)
    ;; Depletion forecast
    (when-let* (((and data (not (eq (alist-get 'is_unlimited data) t))))
                (forecast (+datapass--forecast history)))
      (let ((days (plist-get forecast :days)))
        (push (list (cond ((null days) 'info) ((< days 7) 'warning) ((< days 14) 'recommend) (t 'info))
                    "Depletion forecast"
                    (concat (string-trim (+datapass--forecast-text forecast))
                            (format ".  Plan renews %s." (or (alist-get 'valid_until data) "?"))))
              out)))
    ;; TX >> RX anomaly (upload-heavy, possible backup/sync)
    (when-let* ((net (+datapass-traffic-total 7)))
      (let ((rx (car net)) (tx (cdr net)))
        (when (> tx (* 2 rx))
          (push (list 'recommend "Upload exceeds download 2:1"
                      (format "TX %s vs RX %s in the last 7 days. Heavy upload — a sync, backup, or upload in progress? This consumes mobile data fast."
                              (+datapass--human-bytes tx) (+datapass--human-bytes rx)))
                out))))
    ;; High consumption day
    (when (and days-data (>= (length days-data) 3))
      (let* ((totals (mapcar (lambda (d) (+ (nth 1 d) (nth 2 d))) days-data))
             (avg (/ (float (apply #'+ totals)) (length totals)))
             (worst (apply #'max totals))
             (worst-day (car (nth (cl-position worst totals) days-data))))
        (when (> worst (* 3 avg))
          (push (list 'warning (format "Spike on %s" worst-day)
                      (format "%s consumed, %.1f× the daily average of %s. Check what ran that day."
                              (+datapass--human-bytes worst) (/ worst avg) (+datapass--human-bytes (round avg))))
                out))))
    ;; Wifi signal quality
    (when-let* ((wifi (+datapass-analytics--wifi-info)))
      (let ((dbm (nth 1 wifi)) (link (nth 2 wifi)))
        (when (< link 40)
          (push (list 'warning (format "Weak wifi signal: %d/70 (%d dBm)" link dbm)
                      (format "Connected to %s. Weak signal causes retransmissions → more data used. Move closer to AP or switch to ethernet."
                              (car wifi)))
                out))))
    ;; Many active connections
    (let ((conns (+datapass-analytics--connections)))
      (when (> (length conns) 50)
        (push (list 'info (format "%d active TCP connections" (length conns))
                    (format "Top processes: %s. Many connections = many keep-alives = background data."
                            (mapconcat #'car
                                       (seq-take (sort (seq-group-by #'cadddr conns)
                                                       (lambda (a b) (> (length (cdr a)) (length (cdr b)))))
                                                 3)
                                       ", ")))
              out)))
    (nreverse out)))

;;;; AI analysis ──────────────────────────────────────────────────────────────

(defun +datapass-analytics--ai-analyze ()
  "Ask an agent to assess the mobile data figures; it may read the data behind them."
  (interactive)
  (let* ((data +datapass--cache)
         (question (progn (autoload-do-load (symbol-function '+analytics-ask))
                          (+analytics-ask-read "Ask about your mobile data (empty: assess it): ")))
         (history (+datapass--history))
         (days-data (+datapass-traffic-days))
         (prompt (format "Plan: %s, %s used of %s (%.1f%%), %s remaining, valid until %s.\n\n%s\n\n%s"
                         (alist-get 'plan_name data)
                         (+datapass--human-bytes (round (* (alist-get 'used_gb data) 1024 1024 1024)))
                         (+datapass--human-bytes (round (* (alist-get 'total_gb data) 1024 1024 1024)))
                         (alist-get 'percentage data)
                         (+datapass--human-bytes (round (* (alist-get 'remaining_gb data) 1024 1024 1024)))
                         (alist-get 'valid_until data)
                         (if days-data
                             (format "Daily traffic (last %d days):\n%s"
                                     (length days-data)
                                     (mapconcat (lambda (d) (format "  %s: RX %s  TX %s" (car d)
                                                                    (+datapass--human-bytes (nth 1 d))
                                                                    (+datapass--human-bytes (nth 2 d))))
                                                (seq-take days-data 14) "\n"))
                           "No traffic counted yet.")
                         (format "%d datapass readings in history." (length history)))))
    (+analytics-ask
     :title "my mobile data plan and what the machine sent and received"
     :question (if (string-blank-p question)
                   (concat "Assess the trend, name anomalies, say what would save data, and whether "
                           "the forecast in the buffer holds.  Be concise.")
                 question)
     :buffer (get-buffer "*datapass analytics*")
     :digest prompt
     :sources
     (delq nil (list (and (bound-and-true-p +datapass-history-file)
                          (cons "every reading of the plan, one Lisp form a line" +datapass-history-file))))
     :elisp
     '(("(+datapass-traffic-days)" . "traffic by day over the mobile connection only: (DAY RX TX) in bytes")
       ("(+datapass-traffic-hours 7)" . "the same by hour, the last 7 days: (DAY HOUR RX TX)")
       ("(+datapass--history)" . "the plan's readings over time")
       ("(+datapass-analytics--connections)" . "the TCP connections open now, with their processes")))))

;;;; Export ────────────────────────────────────────────────────────────────────

(defun +datapass-analytics--export-csv (file)
  "Export datapass history + traffic by day to CSV FILE."
  (interactive (list (read-file-name "CSV file: " nil nil nil "datapass-analytics.csv")))
  (let ((history (+datapass--history))
        (days (+datapass-traffic-days)))
    (with-temp-file file
      (insert "source,timestamp,used_gb,remaining_gb,percentage,rx_bytes,tx_bytes\n")
      (dolist (entry history)
        (let-alist (cdr entry)
          (insert (format "datapass,%s,%.2f,%.2f,%.1f,,\n"
                          (car entry) (or .used_gb 0) (or .remaining_gb 0) (or .percentage 0)))))
      (dolist (d days)
        (insert (format "traffic,%s,,,,%d,%d\n" (car d) (nth 1 d) (nth 2 d)))))
    (message "Exported to %s (%d datapass readings, %d days of traffic)"
             file (length history) (length days))))

;;;; The analytics buffer ─────────────────────────────────────────────────────

(defun +datapass-analytics--heading (title)
  "Insert TITLE as a section heading."
  (insert "\n" (propertize title 'face '(:weight bold :height 1.2)) "\n\n"))

(defun +datapass-analytics--render ()
  "Full datapass analytics."
  (+datapass--svg-check)
  (let* ((inhibit-read-only t)
         (data +datapass--cache)
         (history (+datapass--history))
         (net (+datapass-traffic-total +datapass-analytics--days))
         (today (+datapass-traffic-total 0))
         (days-data (+datapass-traffic-days +datapass-analytics--days))
         (hours-data (+datapass-traffic-hours +datapass-analytics--days))
         (wifi (+datapass-analytics--wifi-info))
         (conns (+datapass-analytics--connections)))
    (erase-buffer)

    ;; 1. Title
    (insert (propertize "datapass: analytics" 'face '(:weight bold :height 1.4 :foreground "#89b4fa"))
            (propertize (format "   %s\n"
                                (pcase +datapass-analytics--days ('nil "all time") (0 "today") (n (format "last %d days" n))))
                        'face 'shadow))

    (if (null data)
        (insert "\nNo reading of the plan yet; it is fetched over the mobile connection.\n")

      ;; 2. Figures
      (+datapass-analytics--heading "Figures")
      (let-alist data
        (insert (format "  %s  ·  %.1f of %.0f GB used  ·  "
                        (or .plan_name "?") .used_gb .total_gb)
                (propertize (format "%.1f GB remaining (%.1f%%)" .remaining_gb (- 100 .percentage))
                            'face (cond ((> .percentage 90) 'error)
                                        ((> .percentage 75) 'warning)
                                        (t 'success)))
                (format "  ·  valid until %s\n" (or .valid_until "?")))
        (when +datapass--fetched
          (insert (propertize (format-time-string "  Read from datapass.de: %F %H:%M\n" +datapass--fetched)
                              'face 'shadow)))
        (insert (format "  Traffic: %s (%s ↓  %s ↑)  ·  today %s\n"
                        (+datapass--human-bytes (+ (car net) (cdr net)))
                        (+datapass--human-bytes (car net))
                        (+datapass--human-bytes (cdr net))
                        (+datapass--human-bytes (+ (car today) (cdr today))))
                (propertize (format "  Counted: %s\n" (+datapass-traffic-note)) 'face 'shadow))
        (when wifi
          (insert (format "  Wifi: %s  signal %d dBm (link %d/70)  %s  %s\n"
                          (nth 0 wifi) (nth 1 wifi) (nth 2 wifi) (nth 3 wifi) (nth 4 wifi)))))

      ;; 3. Plan usage strip
      (+datapass-analytics--heading "Plan usage")
      (+datapass--usage-strip data)

      ;; 4. Traffic per day + cumulative
      (when (and days-data (>= (length days-data) 2))
        (+datapass-analytics--heading "Traffic per day, and in total")
        (+datapass-analytics--daily-chart days-data))

      ;; 5. RX/TX per day mirrored
      (when (and days-data (>= (length days-data) 2))
        (+datapass-analytics--heading "Download and upload per day")
        (+datapass-analytics--rxtx-chart days-data))

      ;; 6. Heatmap
      (when (and hours-data (>= (length hours-data) 24))
        (+datapass-analytics--heading "When you consume data")
        (+datapass-analytics--heatmap hours-data))

      ;; 7. Interface breakdown
      (+datapass-analytics--heading "Traffic per interface since boot, every network")
      (+datapass-analytics--interface-bars)

      ;; 8. Network strip
      (when net
        (+datapass-analytics--heading "Download vs upload")
        (+datapass--net-strip net nil))

      ;; 9. Wifi signal
      (when wifi
        (+datapass-analytics--heading "Connection")
        (insert (format "  SSID:     %s\n" (nth 0 wifi)))
        (insert (format "  Signal:   %d dBm  (link quality %d/70)\n" (nth 1 wifi) (nth 2 wifi)))
        (insert "  Quality:  " (+datapass--bar (/ (nth 2 wifi) 70.0) 30
                                                (cond ((< (nth 2 wifi) 25) 'error)
                                                      ((< (nth 2 wifi) 45) 'warning)
                                                      (t 'success)))
                (format " %d%%\n" (round (* 100 (/ (nth 2 wifi) 70.0)))))
        (insert (format "  Freq:     %s\n" (nth 3 wifi)))
        (insert (format "  Rate:     %s\n" (nth 4 wifi))))

      ;; 10. Daily stats table
      (when (and days-data (>= (length days-data) 1))
        (+datapass-analytics--heading "Daily statistics")
        (insert "  Date         Download      Upload        Total\n")
        (insert "  ──────────   ──────────    ──────────    ──────────\n")
        (let ((totals (mapcar (lambda (d) (+ (nth 1 d) (nth 2 d))) (seq-take days-data 14))))
          (cl-loop for d in (seq-take days-data 14) for total in totals
                   do (insert (format "  %-10s   %10s    %10s    %10s\n"
                                      (car d)
                                      (+datapass--human-bytes (nth 1 d))
                                      (+datapass--human-bytes (nth 2 d))
                                      (+datapass--human-bytes total))))))

      ;; 11. Projections
      (when-let* ((forecast (+datapass--forecast history)))
        (+datapass-analytics--heading "Projections")
        (insert (+datapass--forecast-text forecast)
                (format "  Plan renews: %s\n" (or (alist-get 'valid_until data) "?")))
        (let ((vals (mapcar (lambda (e) (or (alist-get 'remaining_gb (cdr e)) 0))
                            (reverse (seq-take history (min 40 (plist-get forecast :readings)))))))
          (insert "  Trend: " (+datapass--spark vals)
                  (format "  (%.1f → %.1f GB)\n" (car vals) (car (last vals))))))

      ;; 12. Insights
      (let ((insights (+datapass-analytics--insights data history days-data)))
        (when insights
          (+datapass-analytics--heading "Insights and recommendations")
          (dolist (i insights)
            (pcase-let ((`(,level ,title ,text) i))
              (insert "  " (pcase level ('warning (propertize "⚠" 'face 'warning))
                             ('recommend (propertize "➜" 'face 'success))
                             (_ (propertize "•" 'face 'font-lock-function-name-face)))
                      " " (propertize title 'face 'bold) "\n")
              (let ((start (point)))
                (insert "    " text "\n")
                (let ((fill-column (min 100 (- (window-body-width) 4))) (fill-prefix "    "))
                  (fill-region start (point))))))))

      ;; 13. Active connections
      (when conns
        (+datapass-analytics--heading "Active connections")
        (let ((by-proc (seq-group-by #'cadddr conns)))
          (insert (format "  %d TCP connections across %d processes\n\n" (length conns) (length by-proc)))
          (insert "  Process              Count   Remote addresses\n")
          (insert "  ──────────────────   ─────   ───────────────────────\n")
          (dolist (g (sort by-proc (lambda (a b) (> (length (cdr a)) (length (cdr b))))))
            (insert (format "  %-20s   %3d     %s\n"
                            (car g) (length (cdr g))
                            (string-join (seq-take (delete-dups (mapcar #'caddr (cdr g))) 3) ", "))))))

      ;; 14. Datapass readings table
      (when history
        (+datapass-analytics--heading "Datapass readings")
        (insert "  Timestamp            Used GB   Rem. GB   %Used\n")
        (insert "  ───────────────────  ────────  ────────  ─────\n")
        (dolist (entry (seq-take history 15))
          (let-alist (cdr entry)
            (insert (format "  %-19s  %7.2f   %7.2f   %5.1f%%\n"
                            (car entry) (or .used_gb 0) (or .remaining_gb 0) (or .percentage 0)))))))

    (goto-char (point-min))))

(defvar +datapass-analytics-mode-map (make-sparse-keymap))

(define-derived-mode +datapass-analytics-mode special-mode "Datapass Analytics"
  "Mode for datapass analytics."
  :interactive nil
  (setq buffer-read-only t))

(defun +datapass-analytics--redraw ()
  "Draw the page anew where it is shown, the reader's place kept."
  (when-let* ((buffer (get-buffer "*datapass analytics*")))
    (with-current-buffer buffer
      (let ((line (line-number-at-pos))
            (window (get-buffer-window buffer t)))
        (if window (with-selected-window window (+datapass-analytics--render))
          (+datapass-analytics--render))
        (goto-char (point-min))
        (forward-line (1- line))
        (when window (set-window-point window (point)))))))

(defun +datapass-analytics-refresh ()
  "Draw the page anew: with what is known, and again when datapass.de has answered."
  (interactive)
  (+datapass-analytics--redraw)
  (+datapass--refresh #'+datapass-analytics--redraw))

(when (fboundp 'evil-set-initial-state)
  (evil-set-initial-state '+datapass-analytics-mode 'normal)
  (evil-define-key 'normal +datapass-analytics-mode-map
    "gr" #'+datapass-analytics-refresh
    "r" #'+datapass-analytics--range
    "e" #'+datapass-analytics--export-csv
    "a" #'+datapass-analytics--ai-analyze
    "q" #'quit-window))

;;;###autoload
(defun +datapass/analytics ()
  "Datapass analytics: charts, heatmap, figures (like familiar-analytics)."
  (interactive)
  (require '+desktop)
  ;; At once, with the last figures: waiting for the fetch, the page came
  ;; two seconds later and in another window than the key was pressed in.
  (let ((buffer (get-buffer-create "*datapass analytics*")))
    (with-current-buffer buffer
      (unless (derived-mode-p '+datapass-analytics-mode) (+datapass-analytics-mode)))
    (pop-to-buffer buffer)
    (+datapass-analytics--render)
    (+datapass--refresh #'+datapass-analytics--redraw)))

(defun +datapass-analytics--range ()
  "Choose the time range."
  (interactive)
  (setq +datapass-analytics--days
        (pcase (completing-read "Range: " '("all time" "last 30 days" "last 7 days" "today") nil t)
          ("all time" nil) ("last 30 days" 30) ("last 7 days" 7) ("today" 0)))
  (+datapass-analytics--render))

(provide '+datapass-analytics)
;;; +datapass-analytics.el ends here
