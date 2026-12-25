;;; lisp/+analytics-export.el --- An analytics page as a file -*- lexical-binding: t; -*-
;;
;; `e' on any analytics page (lisp/+analytics.el) asks for a format and
;; writes the page to a file:
;;
;;   org, markdown   a report: the page as it is shown, then its data as tables
;;   html, pdf       the page as it looks, colours and charts included
;;   text            the page's text
;;   csv, tsv        the data alone, every row (one file for each table)
;;   json            the data alone, every row, all tables in one file
;;
;; A page says what its data is with :tables in `+analytics-pages': a
;; function that returns ((NAME COLUMNS ROWS) …), called in the page's
;; buffer.  A page without one still exports as shown.  In a report a long
;; table is cut (`+analytics-export-report-rows'); csv, tsv and json have
;; everything.
;;
;; The PDF is the HTML printed by a Chromium kind of browser without a
;; window (`+analytics-export-browsers'): what is on the page is what is on
;; paper, charts too, and nothing has to be laid out a second time.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)

(defvar +analytics-pages)
(defvar +datapass-net-interface)
(defvar +claude-md--result)
(defvar +claude-md--mark-names)
(defvar htmlize-output-type)
(defvar htmlize-use-images)
(defvar htmlize-force-inline-images)
(declare-function +analytics--page "+analytics" (&optional mode))
(declare-function htmlize-buffer "ext:htmlize" (&optional buffer interactive))
(declare-function +usage--merged "+usage" ())
(declare-function +usage--events-merged "+usage" ())
(declare-function +usage-analytics--events "+usage-analytics" ())
(declare-function +usage-beyond-view-tables "+usage-beyond-view" ())
(declare-function +usage-analytics-suggestions "+usage-analytics" (events &optional cancelled))
(declare-function +datapass--history "+desktop" ())
(declare-function +datapass-traffic-days "+datapass-traffic" (&optional days))
(declare-function +prompt-analytics-turns-shown "+prompt-analytics" ())
(declare-function +prompt-analytics--view "+prompt-analytics" ())
(declare-function +prompt-analytics--since "+prompt-analytics" ())
(declare-function +prompt-sessions-table "+prompt-sessions" (&optional since projects))
(defvar +prompt-analytics--projects)
(declare-function +prompt-analytics--effectiveness "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-time "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-model "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-task "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-prompt-words "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-tokens-in "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-tokens-out "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-tokens-cached "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-cost "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-seconds "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-project "+prompt-analytics" (turn))
(declare-function +prompt-analytics-turn-keywords "+prompt-analytics" (turn))
(declare-function familiar-analytics-table "familiar-analytics" ())
(declare-function +claude-md--all-suggestions "+claude-md" ())
(declare-function +perf-analytics-data "+perf-analytics" ())
(declare-function +perf-analytics-suggestions "+perf-analytics" (data))
(defvar +prose-analytics--data)
(defvar +session-analytics--data)
(declare-function +claude-md--age "+claude-md" (birth now))
(declare-function +claude-md--day "+claude-md" (iso))

(defgroup +analytics-export nil
  "An analytics page as a file."
  :group 'tools
  :prefix "+analytics-export-")

(defcustom +analytics-export-directory nil
  "Where exports go by default; nil: ~/Downloads if it is there, else here."
  :type '(choice (const nil) directory))

(defcustom +analytics-export-report-rows 200
  "Rows of a table a report (org, markdown) shows before it is cut.
The formats for data (csv, tsv, json) always have every row."
  :type 'integer)

(defcustom +analytics-export-browsers '("chromium" "brave" "google-chrome-stable" "google-chrome")
  "Browsers that can print a page to PDF without a window, the first found."
  :type '(repeat string))

(defconst +analytics-export-formats
  '(("org"      "org"  report "the page, then its data as tables")
    ("markdown" "md"   report "the same in Markdown")
    ("html"     "html" page   "as it looks: colours and charts")
    ("pdf"      "pdf"  page   "as it looks, on paper")
    ("text"     "txt"  page   "the page's text")
    ("csv"      "csv"  data   "the data, every row")
    ("tsv"      "tsv"  data   "the data, tab-separated")
    ("json"     "json" data   "the data, every row, one file"))
  "(NAME EXTENSION KIND WHAT) of each format.")

;;;; The data of each page

(defun +analytics-export-usage-tables ()
  "The usage page's data, of the half it shows: in Emacs or outside."
  (if (eq (bound-and-true-p +usage-analytics--view) 'outside) (+usage-beyond-view-tables)
    (+analytics-export--usage-emacs)))

(defun +analytics-export--usage-emacs ()
  "Every command with each way it was run, and the page's suggestions
(the dismissed ones too)."
  (let (rows)
    (pcase-dolist (`(,command . ,hows) (and (fboundp '+usage--merged) (+usage--merged)))
      (pcase-dolist (`(,how . ,count) hows)
        (push (list (symbol-name command) (format "%s" how) count) rows)))
    (list (list "commands" '("command" "how" "count")
                (sort rows (lambda (a b) (> (nth 2 a) (nth 2 b)))))
          (list "suggestions" '("worth" "seconds" "suggestion" "evidence")
                (and (fboundp '+usage-analytics-suggestions)
                     (mapcar (lambda (s)
                               (list (plist-get s :impact) (round (plist-get s :seconds))
                                     (plist-get s :title)
                                     (mapconcat #'identity (plist-get s :why) " ")))
                             (+usage-analytics-suggestions
                              (+usage-analytics--events)
                              (plist-get (+usage--events-merged) :cancelled))))))))

(defun +analytics-export-datapass-tables ()
  "The data page's data: the pass's readings and the traffic by day."
  (list (list "readings" '("timestamp" "used_gb" "remaining_gb" "percentage")
              (mapcar (lambda (entry)
                        (let-alist (cdr entry)
                          (list (car entry) (or .used_gb 0) (or .remaining_gb 0) (or .percentage 0))))
                      (+datapass--history)))
        (list "traffic" '("date" "rx_bytes" "tx_bytes")
              (mapcar (lambda (day) (list (nth 0 day) (nth 1 day) (nth 2 day)))
                      (+datapass-traffic-days)))))

(defun +analytics-export-prompts-tables ()
  "The prompts page's data, in its range and of its projects.
What it shows comes first: your prompts to agents, or the requests from Emacs."
  (let ((sessions (+prompt-sessions-table (+prompt-analytics--since) +prompt-analytics--projects))
        (turns (+analytics-export--prompt-turns)))
    (if (eq (+prompt-analytics--view) 'sessions) (list sessions turns) (list turns sessions))))

(defun +analytics-export--prompt-turns ()
  "The requests from Emacs the prompts page is about."
        (list "turns"
              '("time" "model" "task" "prompt_words" "tokens_in" "tokens_out" "cached" "cost"
                "seconds" "project" "keywords" "effectiveness")
              (mapcar (lambda (turn)
                        (list (format-time-string "%FT%T" (+prompt-analytics-turn-time turn))
                              (format "%s" (+prompt-analytics-turn-model turn))
                              (format "%s" (+prompt-analytics-turn-task turn))
                              (+prompt-analytics-turn-prompt-words turn)
                              (+prompt-analytics-turn-tokens-in turn)
                              (+prompt-analytics-turn-tokens-out turn)
                              (+prompt-analytics-turn-tokens-cached turn)
                              (+prompt-analytics-turn-cost turn)
                              (+prompt-analytics-turn-seconds turn)
                              (+prompt-analytics-turn-project turn)
                              (mapconcat #'symbol-name (+prompt-analytics-turn-keywords turn) ";")
                              (+prompt-analytics--effectiveness turn)))
                      (+prompt-analytics-turns-shown))))

(defun +analytics-export-familiar-tables ()
  "The data of familiar's page: every request in its ledger."
  (pcase-let ((`(,columns . ,rows) (familiar-analytics-table)))
    (list (list "requests" columns rows))))

(defun +analytics-export-perf-tables ()
  "The Emacs page's data: suggestions, freezes, slow commands, the largest
buffers, the timers, and the notes taken while watching."
  (let ((data (+perf-analytics-data)))
    (list (list "suggestions" '("worth" "suggestion" "evidence")
                (mapcar (lambda (s)
                          (list (plist-get s :impact) (plist-get s :title)
                                (mapconcat #'identity (plist-get s :why) " ")))
                        (+perf-analytics-suggestions data)))
          (list "freezes" '("recovered" "seconds" "your_code")
                (mapcar (lambda (f)
                          (list (format-time-string "%F %T" (car f)) (cadr f) (or (nth 2 f) "")))
                        (plist-get data :freezes)))
          (list "slow_commands" '("command" "times" "seconds" "worst" "your_code")
                (mapcar (pcase-lambda (`(,command ,n ,total ,worst ,culprits))
                          (list (format "%s" command) n (format "%.2f" total) (format "%.2f" worst)
                                (mapconcat (lambda (c) (format "%s" c)) culprits " ")))
                        (plist-get data :slow)))
          (list "largest_buffers" '("buffer" "bytes")
                (mapcar (lambda (b) (list (string-trim (car b)) (cdr b)))
                        (plist-get (plist-get data :buffers) :largest)))
          (list "timers" '("function" "count")
                (mapcar (lambda (timer) (list (car timer) (cdr timer))) (plist-get data :timers)))
          (list "processes" '("process" "rss_kb" "command")
                (mapcar (pcase-lambda (`(,name ,kb ,command)) (list name (or kb "") (or command "")))
                        (plist-get data :process-list)))
          (list "watched" '("time" "rss_kb" "buffers" "buffer_bytes" "timers" "processes"
                            "collections" "gc_seconds")
                (mapcar (lambda (note)
                          (cons (format-time-string "%F %T" (car note))
                                (append (seq-subseq note 1 7) (list (format "%.2f" (nth 7 note))))))
                        (reverse (plist-get data :notes)))))))

(defun +analytics-export-prose-tables ()
  "The prose page's data: suggestions, then the findings and sections of one
text, or the files and rules of many."
  (let* ((data (or +prose-analytics--data (user-error "The figures are not there yet")))
         (suggestions (list "suggestions" '("worth" "suggestion" "evidence")
                            (mapcar (lambda (s) (list (plist-get s :impact) (plist-get s :title)
                                                      (string-join (plist-get s :why) " ")))
                                    (plist-get data :suggestions)))))
    (if (plist-get data :root)
        (list suggestions
              (list "files" '("file" "changed" "words" "sentences" "score" "reading_ease" "language")
                    (mapcar (lambda (r)
                              (list (plist-get r :file) (format-time-string "%F" (plist-get r :mtime))
                                    (plist-get r :words) (plist-get r :sentences) (plist-get r :score)
                                    (plist-get r :ease) (plist-get r :lang)))
                            (plist-get data :records)))
              (list "rules" '("rule" "count" "level" "files")
                    (mapcar (lambda (r) (mapcar (lambda (v) (if (symbolp v) (format "%s" v) v)) (seq-take r 4)))
                            (plist-get (plist-get data :sum) :rules))))
      (list suggestions
            (list "sections" '("section" "words" "score" "reading_ease" "findings")
                  (mapcar (lambda (s) (list (plist-get s :title) (plist-get s :words) (plist-get s :score)
                                            (round (plist-get s :ease)) (plist-get s :findings)))
                          (plist-get data :sections)))
            (list "findings" '("line" "rule" "level" "message" "text")
                  (with-current-buffer (plist-get data :buf)
                    (mapcar (lambda (f) (list (line-number-at-pos (nth 0 f) t) (format "%s" (nth 2 f))
                                              (format "%s" (nth 3 f)) (nth 4 f)
                                              (string-clean-whitespace (or (nth 6 f) ""))))
                            (plist-get data :findings))))))))

(defun +analytics-export-session-tables ()
  "The session page's data: suggestions, and each prompt with what it set off."
  (let ((data (or +session-analytics--data (user-error "The transcript is still being read"))))
    (list (list "suggestions" '("worth" "suggestion" "evidence")
                (mapcar (lambda (s) (list (plist-get s :impact) (plist-get s :title)
                                          (string-join (plist-get s :why) " ")))
                        (plist-get data :suggestions)))
          (list "prompts" '("number" "time" "seconds" "tool_calls" "failures" "tokens_out"
                            "worth_usd" "compactions" "interrupted" "prompt")
                (mapcar (lambda (p)
                          (list (plist-get p :n) (format-time-string "%F %T" (plist-get p :time))
                                (round (- (plist-get p :end) (plist-get p :time)))
                                (plist-get p :ncalls) (length (plist-get p :errors)) (plist-get p :out)
                                (format "%.2f" (plist-get p :cost)) (plist-get p :compactions)
                                (if (plist-get p :interrupted) "yes" "no") (plist-get p :text)))
                        (plist-get data :prompts))))))

(defun +analytics-export-claude-md-tables ()
  "The CLAUDE.md page's data: the marks, the suggestions, every rule."
  (let* ((result (or +claude-md--result (user-error "The figures are not there yet")))
         (now (plist-get result :generated))
         (score (plist-get result :score)))
    (list (list "marks" '("mark" "of_100" "what")
                (cons (list "Total" (round (or (plist-get score :total) 0)) "the mean of the five")
                      (mapcar (lambda (m) (list (nth 1 m) (round (or (plist-get score (car m)) 0)) (nth 2 m)))
                              +claude-md--mark-names)))
          (list "suggestions" '("impact" "kind" "line" "title" "why")
                (mapcar (lambda (s)
                          (list (plist-get s :impact) (format "%s" (plist-get s :kind))
                                (plist-get s :line) (plist-get s :title)
                                (mapconcat #'identity (plist-get s :why) " ")))
                        (+claude-md--all-suggestions)))
          (list "rules" '("line" "kind" "age" "sessions" "last_seen" "checks" "rule")
                (mapcar (lambda (r)
                          (list (plist-get r :line) (format "%s" (plist-get r :kind))
                                (+claude-md--age (plist-get r :birth) now)
                                (plist-get r :sessions) (+claude-md--day (plist-get r :last-seen))
                                (mapconcat (lambda (c) (format "%s %d/%d" (nth 0 c) (nth 1 c) (nth 2 c)))
                                           (plist-get r :checks) "; ")
                                (plist-get r :text)))
                        (plist-get result :rules))))))

;;;; Writing

(defun +analytics-export--cell (value)
  "VALUE of a table as text."
  (cond ((null value) "")
        ((stringp value) value)
        ((integerp value) (number-to-string value))
        ((floatp value) (let ((s (format "%.6f" value)))
                          ;; 0.250000 → 0.25, 3.000000 → 3
                          (replace-regexp-in-string "\\.?0+\\'" "" s)))
        (t (format "%s" value))))

(defun +analytics-export--separated (table separator)
  "TABLE as lines of fields with SEPARATOR between them (CSV's quoting)."
  (cl-flet ((field (value)
              (let ((s (+analytics-export--cell value)))
                (if (string-match-p (format "[\"\n\r%s]" (regexp-quote separator)) s)
                    (concat "\"" (replace-regexp-in-string "\"" "\"\"" s t t) "\"")
                  s))))
    (concat (mapconcat (lambda (row) (mapconcat #'field row separator))
                       (cons (nth 1 table) (nth 2 table)) "\n")
            "\n")))

(defun +analytics-export--json (title tables)
  "TITLE and TABLES as one JSON document."
  (let ((json-encoding-pretty-print nil))
    (json-serialize
     `((title . ,title)
       (generated . ,(format-time-string "%FT%T%z"))
       (tables . ,(mapcar (lambda (table)
                            (cons (intern (nth 0 table))
                                  (vconcat
                                   (mapcar (lambda (row)
                                             (cl-mapcar (lambda (column value)
                                                          (cons (intern column)
                                                                (cond ((null value) :null)
                                                                      ((or (stringp value) (numberp value)) value)
                                                                      (t (format "%s" value)))))
                                                        (nth 1 table) row))
                                           (nth 2 table)))))
                          tables)))
     :null-object :null)))

(defun +analytics-export--page-text ()
  "The current page's text as it is shown, without properties.
Where a chart is, the word that stands under it stays (\"[mark]\")."
  (string-trim-right
   (replace-regexp-in-string "[ \t]+$" "" (buffer-substring-no-properties (point-min) (point-max)))))

(defun +analytics-export--pipe-table (table rule)
  "TABLE as a table of vertical bars, cut to the report's rows.
RULE is the line under the header, made from the number of columns."
  (let* ((rows (nth 2 table))
         (shown (seq-take rows +analytics-export-report-rows))
         (line (lambda (row)
                 (concat "| "
                         (mapconcat (lambda (value)
                                      (replace-regexp-in-string
                                       "\n" " "
                                       (replace-regexp-in-string "|" "/" (+analytics-export--cell value))))
                                    row " | ")
                         " |\n"))))
    (concat (funcall line (nth 1 table))
            (funcall rule (length (nth 1 table)))
            (mapconcat line shown "")
            (if (> (length rows) (length shown))
                (format "\n%d of %d rows; csv, tsv and json have all of them.\n"
                        (length shown) (length rows))
              ""))))

(defun +analytics-export--report (title tables markdown)
  "TITLE, the page as shown and TABLES as an Org document, or MARKDOWN."
  (let ((text (+analytics-export--page-text))
        (date (format-time-string "%F %a %R")))
    (concat
     (if markdown
         (format "# %s\n\n%s\n\n## As shown\n\n```\n%s\n```\n" title date text)
       (format "#+title: %s\n#+date: [%s]\n\n* As shown\n#+begin_example\n%s\n#+end_example\n"
               title date
               ;; A line that starts with a star or #+ would end the block.
               (replace-regexp-in-string "^\\(\\*\\|#\\+\\)" ",\\1" text)))
     (mapconcat
      (lambda (table)
        (concat (format (if markdown "\n## Data: %s (%d rows)\n\n" "\n* Data: %s (%d rows)\n")
                        (nth 0 table) (length (nth 2 table)))
                (+analytics-export--pipe-table
                 table
                 (if markdown
                     (lambda (n) (concat "|" (mapconcat (lambda (_) " --- ") (number-sequence 1 n) "|") "|\n"))
                   (lambda (_) "|-\n")))))
      tables ""))))

(defun +analytics-export--html (title)
  "The current page as HTML: its text in its colours, its charts inline.
Returns the document as a string."
  (unless (require 'htmlize nil t)
    (user-error "HTML and PDF need the package htmlize"))
  (let* ((width (save-excursion
                  (goto-char (point-min))
                  (let ((w 80))
                    (while (not (eobp))
                      (setq w (max w (- (line-end-position) (line-beginning-position))))
                      (forward-line 1))
                    w)))
         ;; The charts are images made in memory; htmlize writes those into
         ;; the page by itself.  (Forcing images inline drops them: it then
         ;; looks for a file each has not got.)
         (html (let ((htmlize-output-type 'inline-css)
                     (htmlize-use-images t)
                     (htmlize-force-inline-images nil))
                 (htmlize-buffer (current-buffer)))))
    (unwind-protect
        (with-current-buffer html
          (goto-char (point-min))
          (when (re-search-forward "<title>[^<]*</title>" nil t)
            (replace-match (format "<title>%s</title>" (+analytics-export--escape title)) t t))
          (goto-char (point-min))
          (when (search-forward "</head>" nil t)
            (goto-char (match-beginning 0))
            ;; On paper: keep the colours, and let the longest line fit the
            ;; width of a sheet on its side (a character is 0.6 em wide).
            (insert (format "<style>
  * { -webkit-print-color-adjust: exact; print-color-adjust: exact; }
  img { max-width: 100%%; height: auto; }
  @page { size: A4 landscape; margin: 8mm; }
  @media print { pre { font-size: %.1fpx; } }
</style>\n"
                            (max 5.0 (min 12.0 (/ 1040.0 (* 0.61 width)))))))
          (buffer-string))
      (kill-buffer html))))

(defun +analytics-export--escape (text)
  "TEXT with the characters HTML reads as markup replaced."
  (replace-regexp-in-string
   "[&<>]" (lambda (c) (pcase c ("&" "&amp;") ("<" "&lt;") (_ "&gt;"))) text t t))

(defun +analytics-export--pdf (html file)
  "Print the document HTML (a string) to the PDF FILE; says when it is there."
  (let* ((browser (or (seq-find #'executable-find +analytics-export-browsers)
                      (user-error "A PDF needs one of: %s"
                                  (mapconcat #'identity +analytics-export-browsers ", "))))
         (source (make-temp-file "analytics-export-" nil ".html" html))
         (file (expand-file-name file)))
    (make-process
     :name "analytics-export-pdf"
     :command (list browser "--headless" "--disable-gpu" "--no-pdf-header-footer"
                    (concat "--print-to-pdf=" file) (concat "file://" source))
     :noquery t
     :sentinel (lambda (process _event)
                 (unless (process-live-p process)
                   (ignore-errors (delete-file source))
                   (if (and (eq (process-exit-status process) 0) (file-exists-p file))
                       (message "Wrote %s" (abbreviate-file-name file))
                     (message "%s could not print the page (exit %s)"
                              browser (process-exit-status process))))))
    (message "Printing to %s…" (abbreviate-file-name file))))

;;;; The command

(defun +analytics-export--write (file content)
  "Write CONTENT to FILE as UTF-8."
  (let ((coding-system-for-write 'utf-8-unix))
    (write-region content nil file nil 'silent)))

(defun +analytics-export-to (format file)
  "Write the current analytics page to FILE in FORMAT (a name of
`+analytics-export-formats').  Returns the files written, or for a PDF
the one that is being written."
  (let* ((page (or (+analytics--page) (user-error "Not an analytics page")))
         (kind (nth 2 (or (assoc format +analytics-export-formats)
                          (user-error "No such format: %s" format))))
         (title (format "%s analytics" (plist-get (cdr page) :name)))
         (tables-fn (plist-get (cdr page) :tables))
         (tables (and (memq kind '(data report)) tables-fn (funcall tables-fn)))
         (file (expand-file-name file)))
    (when (and (eq kind 'data) (not tables-fn))
      (user-error "%s has no data to export; org, markdown, html, pdf and text show the page"
                  (plist-get (cdr page) :name)))
    (pcase format
      ((or "csv" "tsv")
       (let ((separator (if (equal format "csv") "," "\t")) written)
         (dolist (table tables)
           (let ((target (if (cdr tables)
                             (concat (file-name-sans-extension file) "-" (nth 0 table)
                                     "." (file-name-extension file))
                           file)))
             (+analytics-export--write target (+analytics-export--separated table separator))
             (push target written)))
         (nreverse written)))
      ("json" (+analytics-export--write file (+analytics-export--json title tables)) (list file))
      ("org" (+analytics-export--write file (+analytics-export--report title tables nil)) (list file))
      ("markdown" (+analytics-export--write file (+analytics-export--report title tables t)) (list file))
      ("text" (+analytics-export--write file (concat (+analytics-export--page-text) "\n")) (list file))
      ("html" (+analytics-export--write file (+analytics-export--html title)) (list file))
      ("pdf" (+analytics-export--pdf (+analytics-export--html title) file) (list file)))))

;;;###autoload
(defun +analytics-export (format file)
  "Write the analytics page you are on to FILE in FORMAT.
Asks for the format (see `+analytics-export-formats') and the file."
  (interactive
   (let* ((page (or (+analytics--page) (user-error "Not an analytics page")))
          (has-data (plist-get (cdr page) :tables))
          (rows (cl-loop for (name _ext kind what) in +analytics-export-formats
                         when (or has-data (not (eq kind 'data)))
                         collect (cons (format "%-9s %s" name what) name)))
          (format (cdr (assoc (completing-read
                               "Export as: "
                               (lambda (string pred action)
                                 (if (eq action 'metadata)
                                     '(metadata (display-sort-function . identity)
                                                (cycle-sort-function . identity))
                                   (complete-with-action action rows string pred)))
                               nil t)
                              rows)))
          (extension (nth 1 (assoc format +analytics-export-formats)))
          (directory (or +analytics-export-directory
                         (and (file-directory-p "~/Downloads/") "~/Downloads/")
                         default-directory))
          (name (format "%s-analytics-%s.%s" (car page) (format-time-string "%F") extension)))
     (list format (read-file-name "Export to: " directory nil nil name))))
  (let ((files (+analytics-export-to format file)))
    (unless (equal format "pdf")
      (message "Wrote %s" (mapconcat #'abbreviate-file-name files ", ")))))

(provide '+analytics-export)
;;; +analytics-export.el ends here
