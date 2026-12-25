;;; lisp/+prompt-analytics-agents.el --- Agent sessions in prompt analytics -*- lexical-binding: t; -*-
;;
;; The agent's side of `+prompt/analytics': Claude Code sessions, from
;; agent-shell and from the terminal, on this machine and the others
;; (`+agent-logs-roots').  Tokens come from Claude Code's own session logs
;; (`message.usage' of every answer); the prompts you typed into agent-shell
;; from its transcripts (PROJECT/.agent-shell/transcripts/*.md).
;;
;; A batch Emacs reads the logs that changed and keeps every answer in
;; `+prompt-analytics-agents-cache-file'.  One answer is logged once per
;; streamed part and again in every session resumed from it, so answers count
;; once, by message id.  There are hundreds of thousands; the page needs sums,
;; so the batch Emacs adds them up by hour, model and session, and only that
;; (`+prompt-analytics-agents-file') is read here.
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

(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+agent-logs (expand-file-name "+agent-logs" directory))))

(defconst +prompt-analytics-agents--library
  (expand-file-name "+prompt-analytics-agents.el"
                    (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file)
                                             buffer-file-name default-directory)))
  "This file, for the batch Emacs.")

(defvar +prompt-analytics-agents-transcript-roots
  (list "~" "~/dev" "~/Nextcloud/Books")
  "Directories whose children may have .agent-shell/transcripts (the home too).")

(defvar +prompt-analytics-agents-cache-file (locate-user-emacs-file "agent-usage-cache.eld")
  "What was read from the session logs: (FILE SIZE MTIME ROWS) per log.
Only the batch Emacs reads it.")

(defvar +prompt-analytics-agents-file (locate-user-emacs-file "agent-usage.eld")
  "The sums the page is made from: (:files ((FILE SIZE MTIME) …) :rows ROWS).")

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
  "What ROW would have cost at API prices, in USD: one answer or a sum of them."
  (pcase-let ((`(,_id ,_time ,model ,_src ,in ,out ,w5 ,w1 ,read . ,_) row))
    (if-let* ((p (+prompt-analytics-agents-prices-for model)))
        (/ (+ (* (nth 0 p) (+ in (* 1.25 w5) (* 2 w1)))
              (* (nth 1 p) out)
              (* (nth 2 p) read))
           1e6)
      0)))

;;;; Reading the logs

(defvar +prompt-analytics-agents--cache nil "(MTIME . SUMS): `+prompt-analytics-agents-file' as read last.")
(defvar +prompt-analytics-agents--scan nil "The batch Emacs that reads, while it runs.")

(defconst +prompt-analytics-agents--jq
  (concat "select(.type==\"assistant\" and .message.usage and .message.model != \"<synthetic>\")"
          " | [.message.id, .timestamp, .message.model, (.entrypoint // \"\"),"
          " (.message.usage.input_tokens // 0), (.message.usage.output_tokens // 0),"
          " (.message.usage.cache_creation.ephemeral_5m_input_tokens"
          "  // .message.usage.cache_creation_input_tokens // 0),"
          " (.message.usage.cache_creation.ephemeral_1h_input_tokens // 0),"
          " (.message.usage.cache_read_input_tokens // 0)] | @tsv")
  "One tab-separated line per logged answer.")

(defun +prompt-analytics-agents--load (file)
  "The Lisp value kept in FILE, or nil."
  (ignore-errors (with-temp-buffer (insert-file-contents file) (read (current-buffer)))))

(defun +prompt-analytics-agents--save (file value)
  "Keep VALUE in FILE; a reader sees the old one or the new one, no half."
  (let ((print-length nil) (print-level nil) (new (concat file ".new")))
    (make-directory (file-name-directory file) t)
    (with-file-modes #o600 (with-temp-file new (prin1 value (current-buffer))))
    (rename-file new file t)))

(defun +prompt-analytics-agents--sums ()
  "What `+prompt-analytics-agents-file' says, read again when it changed."
  (let ((mtime (file-attribute-modification-time (file-attributes +prompt-analytics-agents-file))))
    (unless (and mtime (equal mtime (car +prompt-analytics-agents--cache)))
      (setq +prompt-analytics-agents--cache
            (cons mtime (+prompt-analytics-agents--load +prompt-analytics-agents-file))))
    (cdr +prompt-analytics-agents--cache)))

(defun +prompt-analytics-agents--logs ()
  "Every session log: list of (FILE SIZE MTIME)."
  (mapcar (lambda (f)
            (let ((a (file-attributes f)))
              (list f (file-attribute-size a)
                    (float-time (file-attribute-modification-time a)))))
          (+agent-logs-files t)))

(defun +prompt-analytics-agents-stale ()
  "Logs not read yet or changed since: list of (FILE SIZE MTIME)."
  (let ((known (make-hash-table :test #'equal)))
    (dolist (f (plist-get (+prompt-analytics-agents--sums) :files)) (puthash (car f) (cdr f) known))
    (seq-remove (lambda (l) (equal (gethash (car l) known) (cdr l)))
                (+prompt-analytics-agents--logs))))

(defun +prompt-analytics-agents-parse (text)
  "TEXT (the jq lines) as rows, each answer once, the oldest first.
A row is (ID TIME MODEL SOURCE IN OUT WRITE-5M WRITE-1H READ)."
  (let ((seen (make-hash-table :test #'equal)) rows)
    (dolist (line (split-string text "\n" t))
      (let ((f (split-string line "\t")))
        (when (and (= (length f) 9) (not (gethash (car f) seen)))
          (puthash (car f) t seen)
          (push (append (list (nth 0 f)
                              (float-time (date-to-time (nth 1 f)))
                              (nth 2 f)
                              (or (cdr (assoc (nth 3 f) +prompt-analytics-agents--sources)) (nth 3 f)))
                        (mapcar #'string-to-number (nthcdr 4 f)))
                rows))))
    (nreverse rows)))

(defun +prompt-analytics-agents--sum (logs)
  "The answers of LOGS, a list of (FILE SIZE MTIME ROWS), once each, as sums.
A row is (ANSWERS TIME MODEL SOURCE IN OUT WRITE-5M WRITE-1H READ SESSION
PROJECT): what one session had from one model in one hour, TIME being that
of the first answer.  An answer copied into a resumed session counts for the
log that is older."
  (let ((seen (make-hash-table :test #'equal)) (sums (make-hash-table :test #'equal)) out)
    (pcase-dolist (`(,file ,_ ,_ ,rows) (sort (copy-sequence logs) (lambda (a b) (< (nth 2 a) (nth 2 b)))))
      (let ((session (+agent-logs-session file)) (project (+agent-logs-project file)))
        (pcase-dolist (`(,id ,time ,model ,source . ,tokens) rows)
          (unless (gethash id seen)
            (puthash id t seen)
            (let* ((key (list (floor time 3600) model source session project)) (sum (gethash key sums)))
              (if (null sum)
                  (puthash key (append (list 1 time model source) tokens (list session project)) sums)
                (cl-incf (car sum))
                (setf (cadr sum) (min time (cadr sum)))
                (cl-loop for n in tokens for cell on (nthcdr 4 sum) do (cl-incf (car cell) n))))))))
    (maphash (lambda (_ sum) (push sum out)) sums)
    out))

(defun +prompt-analytics-agents-batch ()
  "Read the logs that changed and add everything up; runs in a batch Emacs."
  (let ((cache (make-hash-table :test #'equal)) (logs (+prompt-analytics-agents--logs)) all)
    (dolist (e (+prompt-analytics-agents--load +prompt-analytics-agents-cache-file)) (puthash (car e) e cache))
    (dolist (log logs)
      (unless (equal (seq-take (cdr (gethash (car log) cache)) 2) (cdr log))
        (condition-case err
            (puthash (car log)
                     (append log (list (with-temp-buffer
                                         (+agent-logs-jq (car log) +prompt-analytics-agents--jq "-r")
                                         (+prompt-analytics-agents-parse (buffer-string)))))
                     cache)
          (error (message "%s: %s" (car log) (error-message-string err))))))
    ;; Claude Code deletes old logs; what they cost stays known.
    (maphash (lambda (_ e) (push e all)) cache)
    (+prompt-analytics-agents--save +prompt-analytics-agents-cache-file all)
    (+prompt-analytics-agents--save
     +prompt-analytics-agents-file
     (list :files (mapcar (lambda (e) (seq-take e 3)) all) :rows (+prompt-analytics-agents--sum all)))
    (+agent-logs-prune)))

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
      (setq +prompt-analytics-agents--scan
            (make-process
             :name "agent-usage-scan" :buffer (get-buffer-create " *agent-usage-scan*") :noquery t
             :connection-type 'pipe
             :command (+agent-logs-emacs +prompt-analytics-agents--library '+prompt-analytics-agents-batch
                                         '+prompt-analytics-agents-cache-file '+prompt-analytics-agents-file)
             :sentinel (lambda (proc _event)
                         (when (and done (not (process-live-p proc))) (funcall done)))))
      (length stale)))))

(defun +prompt-analytics-agents-rows (&optional since)
  "The answers read so far, at or after SINCE (a time), added up by hour.
See `+prompt-analytics-agents--sum' for the rows; the first element of each
is how many answers it stands for."
  (let ((since (and since (float-time since))) (rows (plist-get (+prompt-analytics-agents--sums) :rows)))
    (if since (seq-remove (lambda (r) (< (nth 1 r) since)) rows) (copy-sequence rows))))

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
             (by-machine (seq-group-by (lambda (r)
                                         (+agent-logs-machine-name
                                          (seq-find (lambda (m) (and m (string-prefix-p (concat m ":") (nth 10 r))))
                                                    (mapcar #'car +agent-logs-roots))))
                                       rows))
             (answers (lambda (rs) (apply #'+ 0 (mapcar #'car rs))))
             (days (make-hash-table :test #'equal))
             (first (apply #'min (mapcar (lambda (r) (nth 1 r)) rows)))
             (months (max (/ 1.0 30) (/ (- (float-time) first) (* 30.44 86400)))))
        (dolist (r rows)
          (cl-incf (gethash (format-time-string "%F" (nth 1 r)) days 0) (+prompt-analytics-agents-cost r)))
        (insert (format "  %s sessions  ·  %s answers  ·  %s prompts typed in agent-shell\n"
                        (propertize (number-to-string (length sessions)) 'face 'bold)
                        (+prompt-analytics-agents--k (funcall answers rows))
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
                                      (+prompt-analytics-agents--k (funcall answers (cdr g)))
                                      (+prompt-analytics-agents--k (funcall sum 5 (cdr g)))
                                      cost)))))
          (when (cdr by-machine) (table "Machine" by-machine))
          (table "From" by-source)
          (table "Model" by-model)
          (table "Project" by-project))))))

(provide '+prompt-analytics-agents)
;;; +prompt-analytics-agents.el ends here
