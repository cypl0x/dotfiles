;;; lisp/+prompt-analytics-agents.el --- Agent sessions in prompt analytics -*- lexical-binding: t; -*-
;;
;; The agent's side of `+prompt/analytics': Claude Code sessions, from
;; agent-shell and from the terminal.  Tokens come from Claude Code's own
;; session logs (~/.claude/projects/*/SESSION.jsonl, `message.usage' of
;; every answer); the prompts you typed into agent-shell from its
;; transcripts (PROJECT/.agent-shell/transcripts/*.md).
;;
;; Reading all logs takes about 20 s (700 MB), so it runs in the background
;; (jq) and keeps what it read in `+prompt-analytics-agents-cache-file', per
;; file by size and date: later only the logs that grew are read again.
;; One answer is logged once per streamed part and again in every session
;; resumed from it, so answers count once, by message id.
;;
;; What it would have cost: API prices per model, cache writes at 1.25 times
;; the input price (5 minutes) or 2 times (1 hour), cache reads at the
;; model's read price.  On the subscription nothing of that is billed; with
;; `+prompt-analytics-subscription-monthly' set, the fee is subtracted.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)

(defvar +prompt-analytics-agents-log-directory (expand-file-name "~/.claude/projects/")
  "Claude Code's session logs.")

(defvar +prompt-analytics-agents-transcript-roots
  (list "~" "~/dev" "~/Nextcloud/Books")
  "Directories whose children may have .agent-shell/transcripts (the home too).")

(defvar +prompt-analytics-agents-cache-file (locate-user-emacs-file "agent-usage-cache.eld")
  "What was read from the session logs: (FILE SIZE MTIME ROWS) per log.")

(defvar +prompt-analytics-subscription-monthly nil
  "What the Claude subscription costs per month in USD, or nil if not set.
With it, the agent section shows what the subscription saved.")

(defvar +prompt-analytics-agents-prices
  ;; (MODEL-PREFIX INPUT OUTPUT CACHE-READ), USD per million tokens, from
  ;; the Claude API reference (2026-11).  The longest matching prefix wins.
  '(("claude-fable-5-2" 8.0 40.0 0.20)
    ("claude-fable-5-1" 10.0 50.0 0.25)
    ("claude-fable-5" 10.0 50.0 1.0)
    ("claude-opus-5-6" 4.0 20.0 0.20)
    ("claude-opus-5-5" 4.0 20.0 0.20)
    ("claude-opus-5" 5.0 25.0 0.50)
    ("claude-opus-4" 5.0 25.0 0.50)
    ("claude-sonnet-5-6" 2.0 10.0 0.10)
    ("claude-sonnet-5-5" 2.0 10.0 0.10)
    ("claude-sonnet-5" 2.0 10.0 0.20)
    ("claude-sonnet-4" 3.0 15.0 0.30)
    ("claude-haiku-5-5" 0.10 0.50 0.01)
    ("claude-haiku-4" 1.0 5.0 0.10))
  "API prices per model family.")

(defconst +prompt-analytics-agents--sources
  '(("sdk-ts" . "agent-shell") ("cli" . "terminal") ("sdk-cli" . "claude -p"))
  "Claude Code's entrypoint, and what it means here.")

;;;; Prices

(defvar +prompt-analytics-agents--price-memo nil
  "(PRICES . HASH): for the price table PRICES, model → its prices or `none'.
A page asks for the price of each of tens of thousands of answers, which
name a handful of models.")

(defun +prompt-analytics-agents-prices-for (model)
  "(INPUT OUTPUT CACHE-READ) for MODEL (a string), or nil."
  (unless (eq (car +prompt-analytics-agents--price-memo) +prompt-analytics-agents-prices)
    (setq +prompt-analytics-agents--price-memo
          (cons +prompt-analytics-agents-prices (make-hash-table :test #'equal))))
  (let* ((memo (cdr +prompt-analytics-agents--price-memo))
         (known (gethash model memo)))
    (cond ((eq known 'none) nil)
          (known)
          (t (let (best)
               (dolist (p +prompt-analytics-agents-prices)
                 (when (and (string-prefix-p (car p) model)
                            (or (null best) (> (length (car p)) (length (car best)))))
                   (setq best p)))
               (puthash model (or (cdr best) 'none) memo)
               (cdr best))))))

(defun +prompt-analytics-agents-cost (row)
  "What ROW (one answer) would have cost at API prices, in USD."
  (pcase-let ((`(,_id ,_time ,model ,_src ,in ,out ,w5 ,w1 ,read . ,_) row))
    (if-let* ((p (+prompt-analytics-agents-prices-for model)))
        (/ (+ (* (nth 0 p) (+ in (* 1.25 w5) (* 2 w1)))
              (* (nth 1 p) out)
              (* (nth 2 p) read))
           1e6)
      0)))

;;;; Reading the logs

(defvar +prompt-analytics-agents--cache nil "Hash FILE → (SIZE MTIME ROWS), once read.")
(defvar +prompt-analytics-agents--scan nil "The jq process while one runs.")

(defconst +prompt-analytics-agents--jq
  (concat "select(.type==\"assistant\" and .message.usage and .message.model != \"<synthetic>\")"
          " | [input_filename, .message.id, .timestamp, .message.model, (.entrypoint // \"\"),"
          " (.message.usage.input_tokens // 0), (.message.usage.output_tokens // 0),"
          " (.message.usage.cache_creation.ephemeral_5m_input_tokens"
          "  // .message.usage.cache_creation_input_tokens // 0),"
          " (.message.usage.cache_creation.ephemeral_1h_input_tokens // 0),"
          " (.message.usage.cache_read_input_tokens // 0)] | @tsv")
  "One tab-separated line per logged answer.")

(defun +prompt-analytics-agents--load-cache ()
  (or +prompt-analytics-agents--cache
      (let ((table (make-hash-table :test #'equal)))
        (when (file-readable-p +prompt-analytics-agents-cache-file)
          (dolist (e (ignore-errors
                       (with-temp-buffer
                         (insert-file-contents +prompt-analytics-agents-cache-file)
                         (read (current-buffer)))))
            (puthash (car e) (cdr e) table)))
        (setq +prompt-analytics-agents--cache table))))

(defun +prompt-analytics-agents--save-cache ()
  (let ((print-length nil) (print-level nil) out)
    (maphash (lambda (k v) (push (cons k v) out)) (+prompt-analytics-agents--load-cache))
    (make-directory (file-name-directory +prompt-analytics-agents-cache-file) t)
    (with-temp-file +prompt-analytics-agents-cache-file
      (prin1 out (current-buffer)))))

(defun +prompt-analytics-agents--logs ()
  "Every session log: list of (FILE SIZE MTIME)."
  (when (file-directory-p +prompt-analytics-agents-log-directory)
    (mapcar (lambda (f)
              (let ((a (file-attributes f)))
                (list f (file-attribute-size a)
                      (float-time (file-attribute-modification-time a)))))
            (directory-files-recursively +prompt-analytics-agents-log-directory "\\.jsonl\\'"))))

(defun +prompt-analytics-agents-stale ()
  "Logs not read yet or changed since: list of (FILE SIZE MTIME)."
  (let ((cache (+prompt-analytics-agents--load-cache)))
    (seq-remove (lambda (l)
                  (let ((c (gethash (car l) cache)))
                    (and c (eql (nth 0 c) (nth 1 l)) (= (nth 1 c) (nth 2 l)))))
                (+prompt-analytics-agents--logs))))

(defun +prompt-analytics-agents-parse (text)
  "TEXT (the jq lines) as a hash FILE → ROWS.
A row is (ID TIME MODEL SOURCE IN OUT WRITE-5M WRITE-1H READ)."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (line (split-string text "\n" t))
      (let ((f (split-string line "\t")))
        (when (= (length f) 10)
          (push (append (list (nth 1 f)
                              (float-time (date-to-time (nth 2 f)))
                              (nth 3 f)
                              (or (cdr (assoc (nth 4 f) +prompt-analytics-agents--sources)) (nth 4 f)))
                        (mapcar #'string-to-number (nthcdr 5 f)))
                (gethash (car f) table)))))
    table))

(defun +prompt-analytics-agents-refresh (&optional done)
  "Read the logs that changed, in the background; then call DONE.
Returns the number of logs being read (0: nothing to do, DONE called now)."
  (let ((stale (+prompt-analytics-agents-stale)))
    (cond
     ((process-live-p +prompt-analytics-agents--scan) (length stale))
     ((or (null stale) (not (executable-find "jq")))
      (when done (funcall done))
      0)
     (t
      (let ((buf (generate-new-buffer " *agent-usage-scan*")))
        (setq +prompt-analytics-agents--scan
              (make-process
               :name "agent-usage-scan" :buffer buf :noquery t
               :command (append (list "jq" "-r" +prompt-analytics-agents--jq) (mapcar #'car stale))
               :stderr (get-buffer-create " *agent-usage-scan-errors*")
               :sentinel
               (lambda (proc _event)
                 (unless (process-live-p proc)
                   (let ((rows (with-current-buffer buf
                                 (+prompt-analytics-agents-parse (buffer-string))))
                         (cache (+prompt-analytics-agents--load-cache)))
                     (kill-buffer buf)
                     (dolist (l stale)
                       (puthash (car l) (list (nth 1 l) (nth 2 l) (nreverse (gethash (car l) rows)))
                                cache))
                     (+prompt-analytics-agents--save-cache)
                     (when done (funcall done))))))))
      (length stale)))))

(defun +prompt-analytics-agents-rows (&optional since)
  "Every answer read so far, once each, at or after SINCE (a time): list of rows.
Each row ends with SESSION (the log's name) and PROJECT."
  (let ((seen (make-hash-table :test #'equal)) out
        (since (and since (float-time since))))
    (maphash (lambda (file v)
               ;; PROJECT/SESSION.jsonl, or PROJECT/SESSION/subagents/AGENT.jsonl:
               ;; a subagent belongs to its session.
               (let* ((parts (split-string (file-relative-name file +prompt-analytics-agents-log-directory) "/"))
                      (session (file-name-sans-extension (or (cadr parts) "")))
                      (project (replace-regexp-in-string "\\`-home-[^-]+-?" "" (car parts))))
                 (dolist (r (nth 2 v))
                   (unless (or (gethash (car r) seen) (and since (< (nth 1 r) since)))
                     (puthash (car r) t seen)
                     (push (append r (list session (if (string-empty-p project) "~" project))) out)))))
             (+prompt-analytics-agents--load-cache))
    out))

;;;; agent-shell transcripts

(defun +prompt-analytics-agents-worth-since (time)
  "What your agent sessions since TIME are worth at API prices, in USD.
From what was read of the logs last; without `claude -p', which is how
familiar asks and which it counts itself."
  (cl-loop for row in (+prompt-analytics-agents-rows (seconds-to-time time))
           unless (equal (nth 3 row) "sdk-cli") sum (+prompt-analytics-agents-cost row)))

;; familiar's page sets its own use of the plan beside this.
(defvar familiar-analytics-other-work-function)
(setq familiar-analytics-other-work-function #'+prompt-analytics-agents-worth-since)

(defun +prompt-analytics-agents-transcripts ()
  "agent-shell transcripts: list of files."
  (let (out)
    (dolist (root +prompt-analytics-agents-transcript-roots)
      (let ((root (expand-file-name root)))
        (dolist (dir (cons root (and (file-directory-p root)
                                     (directory-files root t "\\`[^.]" t))))
          (let ((tdir (expand-file-name ".agent-shell/transcripts" dir)))
            (when (file-directory-p tdir)
              (setq out (append (directory-files tdir t "\\.md\\'") out)))))))
    (delete-dups out)))

(defvar +prompt-analytics-agents--prompt-times (make-hash-table :test #'equal)
  "Transcript FILE → (SIZE MTIME TIMES): the prompts in it, once read.
A transcript that has not changed is not read again for every drawing.")

(defun +prompt-analytics-agents--file-prompt-times (file)
  "Times of the prompts typed in the agent-shell transcript FILE."
  (let* ((attributes (file-attributes file))
         (size (file-attribute-size attributes))
         (mtime (file-attribute-modification-time attributes))
         (known (gethash file +prompt-analytics-agents--prompt-times)))
    (if (and known (equal (nth 0 known) size) (equal (nth 1 known) mtime))
        (nth 2 known)
      (let (times)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (re-search-forward "^## User (\\([0-9-]+ [0-9:]+\\))" nil t)
            (push (float-time (date-to-time (match-string 1))) times)))
        (puthash file (list size mtime times) +prompt-analytics-agents--prompt-times)
        times))))

(defun +prompt-analytics-agents-prompt-times (files &optional since)
  "Times of the prompts typed in agent-shell FILES, at or after SINCE."
  (let ((since (and since (float-time since))) out)
    (dolist (file files)
      (dolist (time (+prompt-analytics-agents--file-prompt-times file))
        (unless (and since (< time since)) (push time out))))
    out))

;;;; Drawing

(defun +prompt-analytics-agents-calendar (days &optional weeks end)
  "DAYS (hash DAY-STRING → value) as WEEKS columns of 7 days ending with END.
Returns (WEEKS-LIST . MONTH-LABELS): weeks oldest first, each 7 cells
\(DAY . VALUE) Monday first, nil after END; labels (COLUMN . \"Mon\")."
  (let* ((weeks (or weeks 26))
         (end (or end (current-time)))
         (dow (mod (+ 6 (decoded-time-weekday (decode-time end))) 7))
         (start (time-subtract end (* 86400 (+ dow (* 7 (1- weeks))))))
         cols labels last-month)
    (dotimes (w weeks)
      (let (col)
        (dotimes (d 7)
          (let* ((time (time-add start (* 86400 (+ d (* 7 w)))))
                 (day (format-time-string "%F" time)))
            (when (and (= d 0) (not (equal (substring day 5 7) last-month)))
              (setq last-month (substring day 5 7))
              (push (cons w (format-time-string "%b" time)) labels))
            (push (and (not (time-less-p end time)) (cons day (gethash day days 0))) col)))
        (push (nreverse col) cols)))
    (cons (nreverse cols) (nreverse labels))))

(defun +prompt-analytics-agents--insert-calendar (days)
  "A GitHub-style year of DAYS (hash DAY → USD)."
  (let* ((cal (+prompt-analytics-agents-calendar days 26))
         (cells (delq nil (apply #'append (car cal))))
         (mx (max 1e-9 (apply #'max 0 (mapcar #'cdr cells)))))
    (if (not (and (display-graphic-p) (image-type-available-p 'svg)))
        (let ((names '("Mon" "Tue" "Wed" "Thu" "Fri" "Sat" "Sun")))
          (dotimes (d 7)
            (insert (format "  %s " (nth d names)))
            (dolist (w (car cal))
              (let ((c (nth d w)))
                (insert (cond ((null c) " ")
                              ((zerop (cdr c)) "·")
                              (t (string (aref "░▒▓█" (min 3 (floor (* 3.99 (/ (cdr c) mx)))))))))))
            (insert "\n")))
      (let* ((fg (face-attribute 'default :foreground nil t))
             (dim (face-attribute 'shadow :foreground nil t))
             (green (face-attribute 'font-lock-string-face :foreground nil t))
             (cell 16) (left 34) (top 16)
             (w (+ left (* 26 cell) 8)) (h (+ top (* 7 cell) 4))
             (svg (svg-create w h)))
        (dolist (l (cdr cal))
          (svg-text svg (cdr l) :x (+ left (* (car l) cell)) :y 11 :font-size 10 :fill dim))
        (cl-loop for name in '("Mon" "" "Wed" "" "Fri" "" "Sun") for d from 0
                 do (svg-text svg name :x 2 :y (+ top (* d cell) 11) :font-size 10 :fill dim))
        (cl-loop for col in (car cal) for wi from 0
                 do (cl-loop for c in col for d from 0
                             when c
                             do (svg-rectangle svg (+ left (* wi cell)) (+ top (* d cell)) (- cell 3) (- cell 3)
                                               :rx 2 :fill (if (zerop (cdr c)) dim green)
                                               :opacity (if (zerop (cdr c)) 0.2 (+ 0.3 (* 0.7 (/ (cdr c) mx))))
                                               :title (format "%s  $%.2f" (car c) (cdr c)))))
        (ignore fg)
        (insert-image (svg-image svg :ascent 'center) "[agent days]")
        (insert "\n")))
    (insert (propertize "  each square a day, darker: more worth at API prices\n" 'face 'shadow))))

(defun +prompt-analytics-agents--k (n)
  (cond ((>= n 1e9) (format "%.1fB" (/ n 1e9)))
        ((>= n 1e6) (format "%.1fM" (/ n 1e6)))
        ((>= n 1e3) (format "%.0fk" (/ n 1e3)))
        (t (format "%d" n))))

;;;; The section

(defun +prompt-analytics-agents-transcript-project (file)
  "The project the agent-shell transcript FILE belongs to, by name.
The folder that holds its .agent-shell; the home folder is \"~\", as
in the session logs."
  (let ((dir (directory-file-name
              (file-name-directory
               (directory-file-name
                (file-name-directory (directory-file-name (file-name-directory file))))))))
    (if (file-equal-p dir "~") "~" (file-name-nondirectory dir))))

(defun +prompt-analytics-agents-insert (heading-fn &optional since projects)
  "Insert the agent section, its title by HEADING-FN, for answers after SINCE.
With PROJECTS (names), only what was asked and answered in those."
  (funcall heading-fn "Agent sessions (Claude Code: agent-shell and terminal)")
  (let* ((rows (seq-filter (lambda (r) (or (null projects) (member (nth 10 r) projects)))
                           (+prompt-analytics-agents-rows since)))
         (prompts (+prompt-analytics-agents-prompt-times
                   (seq-filter (lambda (file)
                                 (or (null projects)
                                     (member (+prompt-analytics-agents-transcript-project file) projects)))
                               (+prompt-analytics-agents-transcripts))
                   since))
         (scanning (process-live-p +prompt-analytics-agents--scan)))
    (when scanning
      (insert (propertize "  Reading the session logs in the background; this section fills in when done.\n"
                          'face 'warning)))
    (if (null rows)
        (unless scanning (insert "  No agent sessions in this range and these projects.\n"))
      (let* ((sum (lambda (n rs) (apply #'+ 0 (mapcar (lambda (r) (nth n r)) rs))))
             (cost (apply #'+ 0 (mapcar #'+prompt-analytics-agents-cost rows)))
             (sessions (delete-dups (mapcar (lambda (r) (nth 9 r)) rows)))
             (by-source (seq-group-by (lambda (r) (nth 3 r)) rows))
             (by-model (seq-group-by (lambda (r) (nth 2 r)) rows))
             (by-project (seq-group-by (lambda (r) (nth 10 r)) rows))
             (days (make-hash-table :test #'equal))
             (first (apply #'min (mapcar (lambda (r) (nth 1 r)) rows)))
             (months (max (/ 1.0 30) (/ (- (float-time) first) (* 30.44 86400)))))
        (dolist (r rows)
          (cl-incf (gethash (format-time-string "%F" (nth 1 r)) days 0) (+prompt-analytics-agents-cost r)))
        (insert (format "  %s sessions  ·  %s answers  ·  %s prompts typed in agent-shell\n"
                        (propertize (number-to-string (length sessions)) 'face 'bold)
                        (+prompt-analytics-agents--k (length rows))
                        (+prompt-analytics-agents--k (length prompts))))
        (insert (format "  tokens: %s in  ·  %s out  ·  %s written to the cache  ·  %s read from it\n"
                        (+prompt-analytics-agents--k (funcall sum 4 rows))
                        (+prompt-analytics-agents--k (funcall sum 5 rows))
                        (+prompt-analytics-agents--k (+ (funcall sum 6 rows) (funcall sum 7 rows)))
                        (+prompt-analytics-agents--k (funcall sum 8 rows))))
        (insert (format "  worth %s at API prices"
                        (propertize (format "$%.2f" cost) 'face '(:inherit bold :height 1.2))))
        (if +prompt-analytics-subscription-monthly
            (let ((fee (* months +prompt-analytics-subscription-monthly)))
              (insert (format "; the subscription cost $%.2f in these %s: %s %s\n"
                              fee (if (< months 2) (let ((d (max 1 (round (* months 30.44))))) (format "%d day%s" d (if (= d 1) "" "s"))) (format "%.1f months" months)) (if (> cost fee) "saved" "lost")
                              (propertize (format "$%.2f" (abs (- cost fee))) 'face 'bold))))
          (insert (propertize "  (set +prompt-analytics-subscription-monthly to see what the subscription saved)\n"
                              'face 'shadow)))
        (insert "\n" (propertize "  Most active days\n" 'face 'shadow))
        (+prompt-analytics-agents--insert-calendar days)
        (let (top)
          (maphash (lambda (k v) (push (cons k v) top)) days)
          (insert "  " (mapconcat (lambda (d) (format "%s $%.0f" (car d) (cdr d)))
                                  (seq-take (sort top (lambda (a b) (> (cdr a) (cdr b)))) 5)
                                  "  ·  ")
                  "\n"))
        (cl-flet ((table (title groups)
                    (insert "\n" (propertize (format "  %-24s %9s %8s %8s %10s\n" title "sessions" "answers" "out" "API $")
                                             'face 'shadow))
                    ;; A group's cost is added up once, not in every comparison
                    ;; of the sort: that was 760 000 additions for a page.
                    (pcase-dolist (`(,cost . ,g)
                                   (seq-take
                                    (sort (mapcar (lambda (g)
                                                    (cons (apply #'+ 0 (mapcar #'+prompt-analytics-agents-cost
                                                                               (cdr g)))
                                                          g))
                                                  groups)
                                          (lambda (a b) (> (car a) (car b))))
                                    8))
                      (insert (format "  %-24s %9d %8s %8s %10.2f\n"
                                      (truncate-string-to-width (format "%s" (car g)) 24 nil nil "…")
                                      (length (delete-dups (mapcar (lambda (r) (nth 9 r)) (cdr g))))
                                      (+prompt-analytics-agents--k (length (cdr g)))
                                      (+prompt-analytics-agents--k (funcall sum 5 (cdr g)))
                                      cost)))))
          (table "From" by-source)
          (table "Model" by-model)
          (table "Project" by-project))))))

(provide '+prompt-analytics-agents)
;;; +prompt-analytics-agents.el ends here
