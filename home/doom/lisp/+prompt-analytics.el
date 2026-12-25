;;; lisp/+prompt-analytics.el --- Prompt analytics: understand your prompting -*- lexical-binding: t; -*-
;;
;; Comprehensive analytics for every prompt you send through familiar-ask,
;; gptel, and agent-shell.  Answers questions like:
;;
;;   - Where do my tokens go?  System prompt, context, question, or tools?
;;   - Which prompts are cost-effective and which waste money?
;;   - Am I using @follow-up when I should?  Am I bursting?
;;   - Are my prompts too long, too vague, or too specific?
;;   - Do exaggerations help or hurt?  Does repetition?
;;   - What patterns in my prompts lead to the best answers?
;;
;; Data sources:
;;   familiar-ledger.eld     — per-request: timestamp, model, task, tokens, cost, seconds
;;   familiar-ask/*.org      — conversation files with prompts, context blocks, responses
;;   familiar-history/*.org  — monthly history with per-turn metadata
;;   familiar-ask-history    — last N prompts as strings
;;
;; It excels familiar-analytics by analyzing the TEXT of prompts
;; (not just their cost), scoring prompt quality, and providing actionable
;; improvement suggestions backed by data.
;;
;; SPC o l p or M-x +prompt/analytics
;;
;; It opens on your sessions with Claude Code, on the subscription
;; (+prompt-sessions.el); b changes to the requests made from Emacs through
;; familiar and gptel, which is where the API's bill is.
;;
;;   b  sessions / requests from Emacs
;;   r  range (all / 30d / 7d / today)
;;   s  projects
;;   RET the prompt or suggestion at point
;;   g  refresh
;;   a  AI: ask a question about your prompts
;;   e  export
;;   q  close
;;
;;; Code:

(require 'cl-lib)
(require 'svg)
(require 'subr-x)
(declare-function +prompt-analytics-agents-insert "+prompt-analytics-agents" (heading-fn &optional since projects))
(declare-function +prompt-analytics-agents-rows "+prompt-analytics-agents" (&optional since))
(declare-function +prompt-analytics-agents-refresh "+prompt-analytics-agents" (&optional done))
(unless (featurep '+prompt-analytics-agents)
  (load (expand-file-name "+prompt-analytics-agents"
                          (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name)))
        nil t))

(unless (featurep '+prompt-sessions)
  (load (expand-file-name "+prompt-sessions"
                          (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name)))
        nil t))
(declare-function +prompt-sessions-insert "+prompt-sessions" (&optional since projects))
(declare-function +prompt-sessions-prompts "+prompt-sessions" (&optional since projects))
(declare-function +prompt-sessions-suggestions "+prompt-sessions" (prompts))
(declare-function +prompt-sessions-update "+prompt-sessions" (then))
(declare-function +analytics-suggest/open "+analytics-suggest" ())
(declare-function +analytics-suggest-at-point "+analytics-suggest" ())
(declare-function +analytics-suggest-heading "+analytics-suggest" (text))
(defvar +prompt-sessions-dismissed-file)
(defvar +prompt-sessions-file)
(defvar +prompt-analytics--projects)
(defvar +analytics-suggest-file)
(defvar +analytics-suggest-refresh)

(declare-function familiar--ledger "ext:familiar" ())
(declare-function evil-define-key* "ext:evil-core" (state keymap key def &rest bindings))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(declare-function +analytics-ask "+analytics-ask" (&rest args))
(defvar familiar-ledger-file)
(declare-function +analytics-ask-read "+analytics-ask" (prompt))
(unless (fboundp '+analytics-ask)
  (autoload '+analytics-ask
    (expand-file-name "+analytics-ask"
                      (file-name-directory (or load-file-name buffer-file-name default-directory)))))
(defvar familiar-ask-directory)
(defvar familiar-ask-history)
(defvar familiar-models)
(defvar familiar-budget)
(defvar familiar-history-directory)

;;;; Data structures ──────────────────────────────────────────────────────────

(cl-defstruct (+prompt-analytics-turn (:constructor +prompt-analytics--make-turn))
  "One turn of interaction."
  time model task prompt context-size response-size
  tokens-in tokens-out tokens-cached cost seconds
  project tool-calls keywords follow-up-p
  prompt-words prompt-sentences system-prompt-size)

;;;; Data ingestion ───────────────────────────────────────────────────────────

(defvar +prompt-analytics--cache nil "Cached list of turns.")
(defvar +prompt-analytics--cache-time nil)

(defun +prompt-analytics--ledger-entries ()
  "All ledger entries, as lists."
  (when (file-readable-p (bound-and-true-p familiar-ledger-file))
    (with-temp-buffer
      (insert-file-contents familiar-ledger-file)
      (let (out)
        (goto-char (point-min))
        (condition-case nil (while t (push (read (current-buffer)) out)) (end-of-file nil))
        (nreverse out)))))

(defun +prompt-analytics--conversation-data ()
  "Parse all conversation files → alist (FILENAME . PLIST).
Each plist has :system-size, :prompt, :context-size, :tool-calls,
:response-size and :keywords."
  (let ((dir (and (boundp 'familiar-ask-directory) familiar-ask-directory))
        result)
    (when (and dir (file-directory-p dir))
      (dolist (file (directory-files dir t "\\.org\\'"))
        (with-temp-buffer
          (insert-file-contents file nil 0 150000)
          (let ((sys-size 0) (tool-calls 0) prompts)
            ;; System prompt size
            (goto-char (point-min))
            (when (re-search-forward ":GPTEL_SYSTEM:\\s-*\\(.*\\)" nil t)
              (setq sys-size (length (match-string 1))))
            ;; Tool calls count from GPTEL_BOUNDS
            (goto-char (point-min))
            (when (re-search-forward ":GPTEL_BOUNDS:\\s-*\\((.*)\\)" nil t)
              (let ((bounds-str (match-string 1)))
                (setq tool-calls (cl-count-if (lambda (c) (eq c ?t))
                                              (split-string bounds-str "tool" t)))))
            ;; Extract prompts (** headings before #+begin_context)
            (goto-char (point-min))
            (while (re-search-forward "^\\*\\* \\(.+\\)" nil t)
              (let* ((heading (match-string 1))
                     (ctx-size 0)
                     (keywords nil))
                ;; Extract @keywords
                (let ((h heading))
                  (while (string-match "@\\([a-z-]+\\)" h)
                    (push (intern (match-string 1 h)) keywords)
                    (setq h (substring h (match-end 0)))))
                ;; Context block size
                (save-excursion
                  (when (re-search-forward "#\\+begin_context" nil t)
                    (let ((start (point)))
                      (when (re-search-forward "#\\+end_context" nil t)
                        (setq ctx-size (- (point) start))))))
                (push (list :prompt (replace-regexp-in-string "\\[.*\\]$" "" heading)
                            :context-size ctx-size
                            :keywords keywords)
                      prompts)))
            (push (cons (file-name-base file)
                        (list :system-size sys-size
                              :tool-calls tool-calls
                              :prompts (nreverse prompts)))
                  result)))))
    (nreverse result)))

(defun +prompt-analytics--history-prompts ()
  "Parse familiar-history/*.org → alist (TIME-STR . PROMPT-TEXT)."
  (let ((dir (and (boundp 'familiar-history-directory) familiar-history-directory))
        result)
    (when (and dir (file-directory-p dir))
      (dolist (file (directory-files dir t "\\.org\\'"))
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (while (re-search-forward "^:TIME:\\s-+\\[\\([^]]+\\)\\]" nil t)
            (let ((time-str (match-string 1))
                  (prompt nil))
              (when (re-search-forward "#\\+begin_quote\n\\(\\(?:.*\n\\)*?\\)#\\+end_quote" nil t)
                (setq prompt (string-trim (match-string 1))))
              (when (and time-str prompt)
                (push (cons time-str prompt) result)))))))
    (nreverse result)))

;;;; Readability and linguistic analysis ──────────────────────────────────────

(defvar +prompt-analytics--hedge-words
  '("maybe" "perhaps" "possibly" "probably" "might" "could" "would"
    "seems" "appears" "think" "believe" "guess" "suppose" "assume"
    "kind of" "sort of" "somewhat" "relatively" "fairly" "rather"
    "I'm not sure" "if possible" "if you can")
  "Hedge words that signal uncertainty in prompts.")

(defvar +prompt-analytics--filler-words
  '("just" "really" "actually" "basically" "simply" "literally"
    "obviously" "clearly" "honestly" "frankly" "essentially"
    "pretty much" "you know" "I mean" "like")
  "Filler words that add no information to prompts.")

(defvar +prompt-analytics--action-verbs
  '("create" "make" "build" "implement" "add" "remove" "delete"
    "fix" "debug" "refactor" "rename" "move" "convert" "change"
    "update" "modify" "replace" "insert" "write" "generate"
    "explain" "describe" "show" "list" "find" "search" "check"
    "verify" "test" "run" "execute" "install" "configure" "set")
  "Action verbs that make prompts directive.")

(defun +prompt-analytics--linguistic (text)
  "Linguistic analysis of prompt TEXT → plist."
  (when (and text (> (length text) 0))
    (let* ((lower (downcase text))
           (words (split-string text))
           (word-count (length words))
           (sentences (split-string text "[.!?]+" t))
           (sent-count (max 1 (length sentences)))
           ;; Hedge words
           (hedge-count (cl-count-if (lambda (h) (string-match-p (regexp-quote h) lower))
                                      +prompt-analytics--hedge-words))
           ;; Filler words
           (filler-count (cl-count-if (lambda (f) (string-match-p (concat "\\b" (regexp-quote f) "\\b") lower))
                                       +prompt-analytics--filler-words))
           ;; Action verbs
           (action-count (cl-count-if (lambda (v) (string-match-p (concat "\\b" (regexp-quote v) "\\b") lower))
                                       +prompt-analytics--action-verbs))
           ;; Avg syllables per word (simple heuristic: vowel groups)
           (syllables (cl-reduce #'+ (mapcar (lambda (w)
                                                (max 1 (length (split-string (downcase w) "[^aeiouy]+" t))))
                                              words)))
           (avg-syllables (/ (float syllables) (max 1 word-count)))
           ;; Flesch reading ease (approximate)
           (flesch (- 206.835 (* 1.015 (/ (float word-count) sent-count))
                     (* 84.6 avg-syllables)))
           ;; Unique word ratio (vocabulary diversity)
           (unique-ratio (if (> word-count 0)
                             (/ (float (length (delete-dups (mapcar #'downcase words)))) word-count)
                           0)))
      (list :hedge-count hedge-count
            :filler-count filler-count
            :action-count action-count
            :avg-syllables avg-syllables
            :flesch (max 0 (min 100 flesch))
            :unique-ratio unique-ratio
            :directiveness (if (> word-count 0) (/ (float action-count) word-count) 0)))))

(defun +prompt-analytics--build-turns ()
  "Build turn list from ledger + conversation data."
  (let* ((entries (+prompt-analytics--ledger-entries))
         (convos (+prompt-analytics--conversation-data))
         turns)
    (dolist (e entries)
      (let* ((time-str (nth 0 e))
             (model (nth 1 e))
             (task (nth 2 e))
             (in (nth 3 e))
             (out (nth 4 e))
             (cached (nth 5 e))
             (cost (nth 6 e))
             (secs (and (> (length e) 7) (nth 7 e)))
             (proj (and (> (length e) 8) (nth 8 e)))
             (prompt-text nil)
             (ctx-size 0)
             (keywords nil)
             (sys-size 0)
             (tool-calls 0))
        ;; Match ledger entry to conversation file by timestamp
        (when (eq task 'ask)
          (let ((file-prefix (and (>= (length time-str) 10)
                                  (concat (substring time-str 0 4)
                                          (substring time-str 5 7)
                                          (substring time-str 8 10)))))
            (dolist (c convos)
              (when (and file-prefix (string-prefix-p file-prefix (car c)))
                (let ((data (cdr c)))
                  (setq sys-size (plist-get data :system-size)
                        tool-calls (plist-get data :tool-calls))
                  ;; Get the first/matching prompt
                  (when-let* ((ps (plist-get data :prompts))
                              (p (car ps)))
                    (setq prompt-text (plist-get p :prompt)
                          ctx-size (plist-get p :context-size)
                          keywords (plist-get p :keywords))))))))
        (push (+prompt-analytics--make-turn
               :time (condition-case nil (date-to-time (concat time-str "+00:00"))
                       (error (current-time)))
               :model model :task task
               :prompt (or prompt-text "")
               :context-size ctx-size
               :response-size out
               :tokens-in in :tokens-out out :tokens-cached cached
               :cost cost :seconds secs :project proj
               :tool-calls tool-calls
               :keywords keywords
               :follow-up-p (memq 'follow-up keywords)
               :prompt-words (if prompt-text (length (split-string prompt-text)) 0)
               :prompt-sentences (if prompt-text
                                     (length (split-string prompt-text "[.!?]+" t))
                                   0)
               :system-prompt-size sys-size)
              turns)))
    (nreverse turns)))

(defun +prompt-analytics--turns (&optional since)
  "All turns, optionally filtered to SINCE time. Cached."
  (unless (and +prompt-analytics--cache
               (< (- (float-time) (or +prompt-analytics--cache-time 0)) 10))
    (setq +prompt-analytics--cache (+prompt-analytics--build-turns)
          +prompt-analytics--cache-time (float-time)))
  (if since
      (seq-filter (lambda (turn) (time-less-p since (+prompt-analytics-turn-time turn)))
                  +prompt-analytics--cache)
    +prompt-analytics--cache))

;;;; Metrics ──────────────────────────────────────────────────────────────────

(defun +prompt-analytics--sum (fn turns)
  (let ((s 0)) (dolist (turn turns s) (setq s (+ s (or (funcall fn turn) 0))))))

(defun +prompt-analytics--quantile (values q)
  "Q-th quantile of sorted VALUES (0–1)."
  (when values
    (let* ((sorted (sort (copy-sequence values) #'<))
           (n (length sorted))
           (idx (min (1- n) (floor (* q n)))))
      (nth idx sorted))))

(defun +prompt-analytics--pct (a b)
  (if (zerop b) 0 (* 100.0 (/ (float a) b))))

(defun +prompt-analytics--group (key-fn turns)
  "Group TURNS by KEY-FN, sort by total cost descending."
  (let ((groups (make-hash-table :test 'equal)))
    (dolist (turn turns)
      (let ((k (funcall key-fn turn)))
        (puthash k (cons turn (gethash k groups)) groups)))
    (let (result)
      (maphash (lambda (k v) (push (cons k (nreverse v)) result)) groups)
      (sort result (lambda (a b) (> (+prompt-analytics--sum #'+prompt-analytics-turn-cost (cdr a))
                                    (+prompt-analytics--sum #'+prompt-analytics-turn-cost (cdr b))))))))

;;;; Prompt text analysis (heuristic, no API) ─────────────────────────────────

(defun +prompt-analytics--classify-prompt (text)
  "Classify prompt TEXT → plist of heuristic scores."
  (when (and text (not (string-empty-p text)))
    (let* ((words (split-string text))
           (word-count (length words))
           (char-count (length text))
           (sentences (split-string text "[.!?]+" t))
           (sent-count (max 1 (length sentences)))
           ;; Specificity indicators
           (has-example (or (string-match-p "\\bfor example\\b\\|\\be\\.g\\.\\b\\|\\blike\\b.*\\bwhen\\b" text) nil))
           (has-code (string-match-p "`[^`]+`\\|=\\S-+=\\|~\\S-+~" text))
           ;; Vagueness indicators
           (vague-count (cl-count-if (lambda (w) (member (downcase w)
                                                          '("etc" "etc." "whatever" "stuff" "things"
                                                            "somehow" "something" "anything" "everything")))
                                     words))
           ;; Exaggeration markers
           (exaggeration-count (cl-count-if
                                (lambda (w) (member (downcase w)
                                                     '("every" "all" "always" "never" "absolutely"
                                                       "completely" "totally" "extremely" "incredibly"
                                                       "most" "best" "worst" "perfect" "entire"
                                                       "highly" "full" "blown" "top" "notch")))
                                words))
           ;; Question markers
           (question-p (string-match-p "\\?" text))
           ;; Instruction markers
           (instruction-p (string-match-p "\\b\\(please\\|do\\|make\\|create\\|add\\|remove\\|fix\\|change\\|update\\|implement\\|convert\\|rename\\)\\b" text))
           ;; @keyword usage
           (at-keywords (let ((count 0))
                          (with-temp-buffer
                            (insert text)
                            (goto-char (point-min))
                            (while (re-search-forward "@[a-z]+" nil t) (cl-incf count)))
                          count))
           ;; Avg word length (complexity proxy)
           (avg-word-len (if (> word-count 0) (/ (float char-count) word-count) 0))
           ;; Avg sentence length
           (avg-sent-len (/ (float word-count) sent-count)))
      (list :word-count word-count
            :char-count char-count
            :sentence-count sent-count
            :avg-word-length avg-word-len
            :avg-sentence-length avg-sent-len
            :has-example has-example
            :has-code has-code
            :vague-count vague-count
            :exaggeration-count exaggeration-count
            :question-p question-p
            :instruction-p instruction-p
            :at-keywords at-keywords
            :specificity (cond ((and has-example has-code) 'high)
                               ((or has-example has-code) 'medium)
                               ((> vague-count 2) 'low)
                               (t 'medium))
            :type (cond (question-p 'question)
                        (instruction-p 'instruction)
                        (t 'statement))))))

(defun +prompt-analytics--effectiveness (turn)
  "Heuristic effectiveness score 0–100 for TURN."
  (let* ((cost (+prompt-analytics-turn-cost turn))
         (tokens-out (+prompt-analytics-turn-tokens-out turn))
         (seconds (or (+prompt-analytics-turn-seconds turn) 10))
         (task (+prompt-analytics-turn-task turn))
         ;; Cost efficiency: tokens per dollar
         (efficiency (if (> cost 0) (/ (float tokens-out) cost) 0))
         ;; Speed: tokens per second
         (speed (if (> seconds 0) (/ (float tokens-out) seconds) 0))
         ;; Base score
         (score 50))
    ;; Efficiency bonuses
    (when (> efficiency 500000) (cl-incf score 15))
    (when (> efficiency 200000) (cl-incf score 10))
    ;; Speed bonuses
    (when (> speed 50) (cl-incf score 10))
    (when (> speed 100) (cl-incf score 5))
    ;; Cache hit bonus
    (when (> (+prompt-analytics-turn-tokens-cached turn) 0)
      (cl-incf score 10))
    ;; Short echo answers that worked
    (when (and (eq task 'ask) (< tokens-out 200) (< cost 0.001))
      (cl-incf score 10))
    (min 100 (max 0 score))))

;;;; SVG rendering ────────────────────────────────────────────────────────────

(defvar +prompt-analytics-svg-p
  (and (display-graphic-p) (image-type-available-p 'svg)))

(defun +prompt-analytics--chart-width ()
  (min 720 (max 400 (* 7 (- (window-width) 4)))))

(defun +prompt-analytics--palette ()
  (let ((dark (eq (frame-parameter nil 'background-mode) 'dark)))
    (list :bg (if dark "#1e1e2e" "#fafafa")
          :fg (if dark "#cdd6f4" "#333")
          :a (if dark "#89b4fa" "#1e66f5")
          :b (if dark "#a6e3a1" "#40a02b")
          :c (if dark "#f38ba8" "#d20f39")
          :d (if dark "#fab387" "#fe640b")
          :e (if dark "#cba6f7" "#8839ef")
          :dim (if dark "#585b70" "#9ca0b0")
          :grid (if dark "#313244" "#e6e9ef"))))

(defun +prompt-analytics--insert-svg (svg alt)
  (insert-image (svg-image svg :ascent 'center) alt)
  (insert "\n"))

(defun +prompt-analytics--spark (values)
  (let ((mx (apply #'max 1e-9 values)))
    (mapconcat (lambda (v) (string (aref "▁▂▃▄▅▆▇█" (min 7 (floor (* 7.99 (/ (float v) mx)))))))
               values "")))

(defun +prompt-analytics--bar (fraction width &optional face)
  (let* ((eighths (round (* 8 width (max 0 (min 1 fraction)))))
         (full (/ eighths 8)) (part (% eighths 8)))
    (propertize (concat (make-string full ?█)
                        (if (> part 0) (string (aref " ▏▎▍▌▋▊▉" part)) "")
                        (make-string (max 0 (- width full (if (> part 0) 1 0))) ?\s))
                'face (or face 'success))))

(defun +prompt-analytics--heading (title)
  (insert "\n" (propertize title 'face '(:weight bold :height 1.2)) "\n\n"))

;;;; Token breakdown chart ────────────────────────────────────────────────────

(defun +prompt-analytics--token-breakdown (turns)
  "SVG strip: where tokens go — detailed breakdown by component."
  (when +prompt-analytics-svg-p
    (let* ((p (+prompt-analytics--palette))
           (total-in (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-in turns))
           (total-out (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-out turns))
           (total-cached (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-cached turns))
           ;; Sub-components of input (estimated from char counts, ~4 chars/token)
           (total-sys (/ (+prompt-analytics--sum #'+prompt-analytics-turn-system-prompt-size turns) 4))
           (total-tools (* (+prompt-analytics--sum #'+prompt-analytics-turn-tool-calls turns) 500))  ; ~500 tok/call
           (total-prompt (/ (+prompt-analytics--sum #'+prompt-analytics-turn-prompt-words turns) 1))  ; ~1 tok/word
           (total-context (max 0 (- total-in total-sys total-tools total-prompt)))
           (total (+ total-in total-out))
           (w (+prompt-analytics--chart-width)) (h 74)
           (svg (svg-create w h)))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      ;; Top bar: input components
      (let ((parts (list (cons "system" total-sys) (cons "context" total-context)
                         (cons "prompt" total-prompt) (cons "tools" total-tools)))
            (colors (list (plist-get p :c) (plist-get p :d) (plist-get p :a) (plist-get p :b)))
            (x 0.0))
        (cl-loop for (name . val) in parts for color in colors
                 when (> val 0)
                 do (let ((bw (* (- w 2) (/ (float val) (max 1 total-in)))))
                      (svg-rectangle svg (+ 1 x) 4 (max 1 bw) 22 :fill color :fill-opacity 0.85 :rx 3)
                      (when (> bw 80)
                        (svg-text svg (format "%s %dk" name (/ val 1000))
                                  :x (+ x 6) :y 19 :fill (plist-get p :bg) :font-size 11 :font-weight "bold"))
                      (setq x (+ x bw))))
        ;; Bottom bar: input vs output vs cached
        (let ((parts2 (list (cons "input" total-in) (cons "output" total-out) (cons "cached" total-cached)))
              (colors2 (list (plist-get p :a) (plist-get p :b) (plist-get p :d)))
              (x2 0.0))
          (cl-loop for (name . val) in parts2 for color in colors2
                   when (> val 0)
                   do (let ((bw (* (- w 2) (/ (float val) (max 1 total)))))
                        (svg-rectangle svg (+ 1 x2) 30 (max 1 bw) 18 :fill color :fill-opacity 0.7 :rx 3)
                        (when (> bw 80)
                          (svg-text svg (format "%s %dk" name (/ val 1000))
                                    :x (+ x2 6) :y 43 :fill (plist-get p :bg) :font-size 10 :font-weight "bold"))
                        (setq x2 (+ x2 bw)))))
        ;; Legend (both rows)
        (let ((lx 2) (all-parts (append parts (list (cons "output" total-out) (cons "cached" total-cached))))
              (all-colors (append colors (list (plist-get p :b) (plist-get p :d)))))
          (cl-loop for (name . val) in all-parts for color in all-colors
                   do (let ((label (format "%s %dk" name (/ val 1000))))
                        (svg-rectangle svg lx 56 10 10 :fill color :rx 2)
                        (svg-text svg label :x (+ lx 14) :y 65 :fill (plist-get p :dim) :font-size 10)
                        (setq lx (+ lx 20 (* 6.0 (length label))))))))
      (+prompt-analytics--insert-svg svg "[token breakdown]"))))

;;;; Prompt length distribution ───────────────────────────────────────────────

(defun +prompt-analytics--length-chart (turns)
  "SVG histogram: prompt word counts."
  (let* ((ask-turns (seq-filter (lambda (turn) (> (+prompt-analytics-turn-prompt-words turn) 0)) turns)))
    (when (and +prompt-analytics-svg-p (>= (length ask-turns) 3))
      (let* ((p (+prompt-analytics--palette))
             (w (+prompt-analytics--chart-width)) (h 140) (left 50) (bottom 22) (top 20)
             ;; Bucket by word count: 1-5, 6-15, 16-30, 31-50, 51-100, 100+
             (buckets '((1 5) (6 15) (16 30) (31 50) (51 100) (101 999)))
             (counts (mapcar (lambda (b)
                               (cl-count-if (lambda (turn)
                                              (let ((w (+prompt-analytics-turn-prompt-words turn)))
                                                (and (>= w (car b)) (<= w (cadr b)))))
                                            ask-turns))
                             buckets))
             (labels (mapcar (lambda (b) (if (= (cadr b) 999) (format "%d+" (car b))
                                           (format "%d–%d" (car b) (cadr b))))
                             buckets))
             (mx (apply #'max 1 counts))
             (n (length buckets))
             (bw (/ (float (- w left 10)) n))
             (plot-h (- h top bottom))
             (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        (cl-loop for c in counts for label in labels for i from 0
                 do (let ((bh (* plot-h (/ (float c) mx))))
                      (svg-rectangle svg (+ left (* i bw) 2) (- h bottom bh)
                                     (max 1 (- bw 4)) bh
                                     :fill (plist-get p :a) :fill-opacity 0.8 :rx 2)
                      (svg-text svg label :x (+ left (* i bw) 4) :y (- h 4)
                                :fill (plist-get p :dim) :font-size 10)
                      (when (> c 0)
                        (svg-text svg (format "%d" c)
                                  :x (+ left (* i bw) (/ bw 2) -6) :y (- h bottom bh 4)
                                  :fill (plist-get p :fg) :font-size 10))))
        (svg-text svg "prompt word count distribution" :x 2 :y 14 :fill (plist-get p :dim) :font-size 11)
        (+prompt-analytics--insert-svg svg "[prompt length distribution]")))))

;;;; Task cost effectiveness chart ────────────────────────────────────────────

(defun +prompt-analytics--effectiveness-chart (turns)
  "SVG scatter-ish: cost vs response size per task."
  (when (and +prompt-analytics-svg-p (>= (length turns) 5))
    (let* ((p (+prompt-analytics--palette))
           (groups (+prompt-analytics--group #'+prompt-analytics-turn-task turns))
           (w (+prompt-analytics--chart-width)) (h (+ 44 (* 24 (min 12 (length groups)))))
           (left 100) (bar-h 18)
           (svg (svg-create w h))
           (colors (list (plist-get p :a) (plist-get p :b) (plist-get p :d)
                         (plist-get p :c) (plist-get p :e) (plist-get p :dim))))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      (cl-loop for (task . ts) in (seq-take groups 12) for i from 0
               do (let* ((avg-eff (/ (float (+prompt-analytics--sum #'+prompt-analytics--effectiveness ts))
                                     (max 1 (length ts))))
                         (bw (* (- w left 60) (/ avg-eff 100.0)))
                         (cost (+prompt-analytics--sum #'+prompt-analytics-turn-cost ts)))
                    (svg-text svg (format "%s" task) :x 4 :y (+ 16 (* i (+ bar-h 6)))
                              :fill (plist-get p :fg) :font-size 12)
                    (svg-rectangle svg left (+ 4 (* i (+ bar-h 6))) (max 1 bw) bar-h
                                   :fill (nth (mod i 6) colors) :fill-opacity 0.8 :rx 3)
                    (svg-text svg (format "%.0f%% eff · $%.3f · %d req" avg-eff cost (length ts))
                              :x (+ left bw 6) :y (+ 18 (* i (+ bar-h 6)))
                              :fill (plist-get p :dim) :font-size 11)))
      (+prompt-analytics--insert-svg svg "[effectiveness per task]"))))

;;;; Insights engine ──────────────────────────────────────────────────────────

(defun +prompt-analytics--insights (turns)
  "Generate prompt improvement insights from TURNS."
  (let (out
        (ask-turns (seq-filter (lambda (turn) (eq (+prompt-analytics-turn-task turn) 'ask)) turns)))

    ;; 1. Short prompts with expensive models
    (let ((short-expensive (seq-filter
                            (lambda (turn) (and (eq (+prompt-analytics-turn-task turn) 'ask)
                                            (< (+prompt-analytics-turn-prompt-words turn) 5)
                                            (not (memq 'fast (+prompt-analytics-turn-keywords turn)))
                                            (> (+prompt-analytics-turn-cost turn) 0.002)))
                            turns)))
      (when (>= (length short-expensive) 3)
        (push (list 'recommend "Short prompts on expensive models"
                    (format "%d prompts under 5 words ran on a non-fast model (cost $%.3f total). For quick questions, @fast gives the same answer cheaper."
                            (length short-expensive)
                            (+prompt-analytics--sum #'+prompt-analytics-turn-cost short-expensive)))
              out)))

    ;; 2. Very long prompts
    (let ((long-prompts (seq-filter (lambda (turn) (> (+prompt-analytics-turn-prompt-words turn) 100)) ask-turns)))
      (when (>= (length long-prompts) 3)
        (push (list 'info "Long prompts (>100 words)"
                    (format "%d prompts exceeded 100 words. Long prompts aren't always better — the model may lose focus. Try breaking complex requests into steps."
                            (length long-prompts)))
              out)))

    ;; 3. Vagueness patterns
    (let ((vague (seq-filter (lambda (turn)
                               (let ((text (+prompt-analytics-turn-prompt turn)))
                                 (and (> (length text) 0)
                                      (let ((cl (+prompt-analytics--classify-prompt text)))
                                        (eq (plist-get cl :specificity) 'low)))))
                             ask-turns)))
      (when (>= (length vague) 3)
        (push (list 'recommend "Vague prompts detected"
                    (format "%d prompts scored low specificity (many 'etc.', 'whatever', 'stuff'). Specific prompts with examples get better answers."
                            (length vague)))
              out)))

    ;; 4. Exaggeration analysis
    (let* ((with-exag (seq-filter (lambda (turn)
                                    (let ((cl (+prompt-analytics--classify-prompt (+prompt-analytics-turn-prompt turn))))
                                      (and cl (> (plist-get cl :exaggeration-count) 2))))
                                  ask-turns))
           (without-exag (seq-filter (lambda (turn)
                                       (let ((cl (+prompt-analytics--classify-prompt (+prompt-analytics-turn-prompt turn))))
                                         (and cl (zerop (plist-get cl :exaggeration-count)))))
                                     ask-turns)))
      (when (and (>= (length with-exag) 3) (>= (length without-exag) 3))
        (let ((eff-with (/ (+prompt-analytics--sum #'+prompt-analytics--effectiveness with-exag) (float (length with-exag))))
              (eff-without (/ (+prompt-analytics--sum #'+prompt-analytics--effectiveness without-exag) (float (length without-exag)))))
          (push (list 'info "Exaggeration impact"
                      (format "%d prompts use heavy exaggeration (every, all, most, best, etc.). Avg effectiveness: %.0f%% with vs %.0f%% without. %s"
                              (length with-exag) eff-with eff-without
                              (if (> eff-with eff-without) "Exaggeration helps slightly here."
                                "Exaggeration doesn't improve results.")))
                out))))

    ;; 5. @follow-up underuse
    (let* ((consecutive (cl-loop for (a b) on turns
                                 when (and b (eq (+prompt-analytics-turn-task a) 'ask)
                                           (eq (+prompt-analytics-turn-task b) 'ask)
                                           (< (float-time (time-subtract
                                                            (+prompt-analytics-turn-time b)
                                                            (+prompt-analytics-turn-time a)))
                                              120))
                                 collect b))
           (without-followup (seq-remove #'+prompt-analytics-turn-follow-up-p consecutive)))
      (when (>= (length without-followup) 5)
        (push (list 'recommend "@follow-up saves tokens"
                    (format "%d consecutive asks within 2 minutes without @follow-up. Each re-sends the full context. @follow-up continues the conversation and caches the prefix."
                            (length without-followup)))
              out)))

    ;; 6. Echo mode underuse for quick questions
    (let ((short-no-echo (seq-filter (lambda (turn)
                                       (and (eq (+prompt-analytics-turn-task turn) 'ask)
                                            (< (+prompt-analytics-turn-prompt-words turn) 10)
                                            (not (memq 'echo (+prompt-analytics-turn-keywords turn)))
                                            (> (+prompt-analytics-turn-tokens-out turn) 500)))
                                     turns)))
      (when (>= (length short-no-echo) 5)
        (push (list 'recommend "@echo for short questions"
                    (format "%d short questions got long answers (>500 tokens). @echo constrains to 1–3 lines in the echo area — faster and cheaper for quick lookups."
                            (length short-no-echo)))
              out)))

    ;; 7. System prompt cost share
    (let* ((with-sys (seq-filter (lambda (turn) (> (+prompt-analytics-turn-system-prompt-size turn) 0)) turns))
           (avg-sys (if with-sys (/ (+prompt-analytics--sum #'+prompt-analytics-turn-system-prompt-size with-sys)
                                   (float (length with-sys)))
                      0)))
      (when (> avg-sys 2000)
        (push (list 'info "System prompt is large"
                    (format "Average system prompt: %.0f chars (~%.0f tokens). This is sent with every request. Prompt caching mitigates the cost, but a shorter system prompt would reduce first-request latency."
                            avg-sys (/ avg-sys 4.0)))
              out)))

    ;; 8. Hedge word analysis — distinguish strategic from unintentional
    (let* ((with-hedges (seq-filter (lambda (turn)
                                      (let ((ling (+prompt-analytics--linguistic (+prompt-analytics-turn-prompt turn))))
                                        (and ling (> (plist-get ling :hedge-count) 2))))
                                    ask-turns)))
      (when (>= (length with-hedges) 3)
        ;; Strategic hedging: short prompts with hedges that also have ? or
        ;; exploratory framing ("what about", "could we", "would it be")
        ;; are intentionally open-ended, not unclear.
        (let* ((strategic (seq-filter
                           (lambda (turn)
                             (let ((text (downcase (+prompt-analytics-turn-prompt turn))))
                               (or (string-match-p "\\?" text)
                                   (string-match-p "\\bwhat about\\b\\|\\bcould we\\b\\|\\bwould it\\b\\|\\bwhat if\\b\\|\\bhow about\\b\\|\\bor\\b.*\\b\\?" text))))
                           with-hedges))
               (unintentional (- (length with-hedges) (length strategic))))
          (push (list 'info "Hedge word usage"
                      (format "%d prompts use 3+ hedge words. %d appear strategic (questions/exploration — inviting the model to expand beyond your initial idea) and %d may be unintentional uncertainty. Strategic hedging (\"maybe X?\" \"could we Y?\") is effective for creative/exploratory prompts; for execution-focused prompts, directness works better."
                              (length with-hedges) (length strategic) unintentional))
                out))))

    ;; 8b. Filler word analysis
    (let* ((with-fillers (seq-filter (lambda (turn)
                                       (let ((ling (+prompt-analytics--linguistic (+prompt-analytics-turn-prompt turn))))
                                         (and ling (> (plist-get ling :filler-count) 3))))
                                     ask-turns)))
      (when (>= (length with-fillers) 3)
        (push (list 'info "Filler words detected"
                    (format "%d prompts use 4+ filler words (just, really, basically, actually, etc.). These consume tokens without adding information."
                            (length with-fillers)))
              out)))

    ;; 9. Burst detection
    (let ((bursts 0) (burst-cost 0))
      (cl-loop for (a . rest) on turns
               when (and (eq (+prompt-analytics-turn-task a) 'ask)
                         (>= (cl-count-if
                              (lambda (b) (and (eq (+prompt-analytics-turn-task b) 'ask)
                                              (< (float-time (time-subtract
                                                               (+prompt-analytics-turn-time b)
                                                               (+prompt-analytics-turn-time a)))
                                                 60)))
                              rest)
                             4))
               do (cl-incf bursts)
                  (cl-incf burst-cost (+prompt-analytics-turn-cost a)))
      (when (>= bursts 2)
        (push (list 'warning (format "%d prompt bursts (5+ asks/minute)" bursts)
                    (format "Rapid-fire prompts re-send context each time. Batch your questions into one prompt or use @follow-up."))
              out)))

    (nreverse out)))

;;;; AI-powered Q&A ───────────────────────────────────────────────────────────

(defun +prompt-analytics--ask-sessions ()
  "Ask an agent about your prompts to Claude Code."
  (let* ((prompts (+prompt-sessions-prompts (+prompt-analytics--since) +prompt-analytics--projects))
         (question (progn (autoload-do-load (symbol-function '+analytics-ask))
                          (+analytics-ask-read "Ask about your prompts: "))))
    (+analytics-ask
     :title "how the user prompts Claude Code, over all sessions, and what came of it. Rest every claim on their prompts, quote them, and show a better wording as before and after"
     :question question :buffer (current-buffer)
     :digest (concat (buffer-substring-no-properties (point-min) (min (point-max) 9000))
                     "\n\nThe newest prompts:\n"
                     (mapconcat (lambda (p) (format "- [%s] %s" (plist-get p :project)
                                                    (truncate-string-to-width (string-clean-whitespace (plist-get p :text)) 300 nil nil "…")))
                                (last prompts 30) "\n"))
     :elisp '(("(seq-take (reverse (+prompt-sessions-prompts)) 50)"
               . "the newest prompts as plists: :time :project :file (the transcript) :text :ncalls :calls :errors :cost :busy (seconds) :interrupted; :next is the prompt after it, whole: print chosen keys only")))))

(defun +prompt-analytics--ai-ask ()
  "Ask an agent a question about what the page shows."
  (interactive)
  (if (eq (+prompt-analytics--view) 'sessions) (+prompt-analytics--ask-sessions)
    (+prompt-analytics--ask-requests)))

(defun +prompt-analytics--ask-requests ()
  "Ask a question about your requests from Emacs using AI."
  (let* ((turns (+prompt-analytics--turns))
         (ask-turns (seq-filter (lambda (turn) (eq (+prompt-analytics-turn-task turn) 'ask)) turns))
         (sample (seq-take ask-turns 20))
         (prompt-samples (mapconcat (lambda (turn) (format "- [%s] %s" (+prompt-analytics-turn-task turn) (+prompt-analytics-turn-prompt turn)))
                                    sample "\n"))
         (stats (format "Total: %d prompts, %d asks, $%.2f spent, %dk tokens in, %dk tokens out."
                        (length turns) (length ask-turns)
                        (+prompt-analytics--sum #'+prompt-analytics-turn-cost turns)
                        (/ (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-in turns) 1000)
                        (/ (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-out turns) 1000)))
         (question (progn (autoload-do-load (symbol-function '+analytics-ask))
                          (+analytics-ask-read "Ask about your prompts: "))))
    ;; The figures and twenty prompts are a start; the agent is told where
    ;; the rest is and reads it when the question needs it.
    (+analytics-ask
     :title "my prompts to models (familiar-ask, gptel, agent-shell): what they cost and how they read"
     :question question
     :buffer (get-buffer "*prompt analytics*")
     :digest (concat stats "\n\nThe newest prompts:\n" prompt-samples)
     :sources
     (delq nil
           (list (and (bound-and-true-p familiar-ledger-file)
                      (cons "every request (time, model, task, tokens, cost, seconds), one Lisp form a line"
                            familiar-ledger-file))
                 (and (bound-and-true-p familiar-ask-directory)
                      (cons "the conversations, one Org file each (prompt, context, answer)"
                            (concat (file-name-as-directory familiar-ask-directory) "*.org")))
                 (and (bound-and-true-p familiar-history-directory)
                      (cons "the history by month, Org, with what each turn cost"
                            (concat (file-name-as-directory familiar-history-directory) "*.org")))))
     :elisp
     '(("(length (+prompt-analytics--turns))" . "how many turns there are")
       ("(seq-take (+prompt-analytics--turns) 50)"
        . "the newest turns as records (see the cl-defstruct +prompt-analytics-turn: time, task, model, prompt, tokens-in, tokens-out, cost)")
       ("(+prompt-analytics--insights (+prompt-analytics--turns))" . "the findings the buffer lists")))))

;;;; Export ────────────────────────────────────────────────────────────────────

(defun +prompt-analytics--export-csv (file)
  "Export prompt analytics to CSV."
  (interactive (list (read-file-name "CSV: " nil nil nil "prompt-analytics.csv")))
  (let ((turns (+prompt-analytics--turns)))
    (with-temp-file file
      (insert "time,model,task,prompt_words,tokens_in,tokens_out,cached,cost,seconds,project,keywords,effectiveness\n")
      (dolist (turn turns)
        (insert (format "%s,%s,%s,%d,%d,%d,%d,%.6f,%s,%s,%s,%d\n"
                        (format-time-string "%FT%T" (+prompt-analytics-turn-time turn))
                        (+prompt-analytics-turn-model turn)
                        (+prompt-analytics-turn-task turn)
                        (+prompt-analytics-turn-prompt-words turn)
                        (+prompt-analytics-turn-tokens-in turn)
                        (+prompt-analytics-turn-tokens-out turn)
                        (+prompt-analytics-turn-tokens-cached turn)
                        (+prompt-analytics-turn-cost turn)
                        (or (+prompt-analytics-turn-seconds turn) "")
                        (or (+prompt-analytics-turn-project turn) "")
                        (mapconcat #'symbol-name (or (+prompt-analytics-turn-keywords turn) '()) ";")
                        (+prompt-analytics--effectiveness turn)))))
    (message "Exported %d turns to %s" (length turns) file)))

;;;; The analytics buffer ──────────────────────────────────────────────────────

(defvar-local +prompt-analytics--days nil)

(defvar +prompt-analytics-default-projects nil
  "Projects the page is limited to when it opens: names, or nil for all.
`s' on the page changes it for that page.")

(defvar-local +prompt-analytics--projects nil
  "Projects this page is limited to (names as the page lists them), or nil: all.")

(defvar-local +prompt-analytics--view nil
  "What the page shows: `sessions', `requests', or nil: where you prompt lately.")

(defun +prompt-analytics--view ()
  "What this page shows, `sessions' or `requests'."
  (or +prompt-analytics--view
      (if (or (not (file-exists-p +prompt-sessions-file)) ; being read for the first time
              (+prompt-sessions-prompts (time-subtract nil (* 30 86400))) (null (+prompt-analytics--turns)))
          'sessions 'requests)))

(defun +prompt-analytics-switch ()
  "Change between your agent sessions and the requests made from Emacs."
  (interactive)
  (setq +prompt-analytics--view (if (eq (+prompt-analytics--view) 'sessions) 'requests 'sessions))
  (+prompt-analytics--render))

(defun +prompt-analytics-act ()
  "Open the prompt or suggestion at point; elsewhere, ask about the page."
  (interactive)
  (if (or (+analytics-suggest-at-point) (button-at (point))) (+analytics-suggest/open)
    (+prompt-analytics--ai-ask)))

(defconst +prompt-analytics--no-project "(no project)"
  "What a request made outside any project is filed under.")

(defun +prompt-analytics--since ()
  "The time this page's range starts at, or nil for all time."
  (and +prompt-analytics--days
       (if (zerop +prompt-analytics--days)
           (date-to-time (format-time-string "%F 00:00"))
         (time-subtract nil (* 86400 +prompt-analytics--days)))))

(defun +prompt-analytics--in-scope-p (project)
  "Non-nil if PROJECT (a name or nil) is one this page is limited to."
  (or (null +prompt-analytics--projects)
      (member (or project +prompt-analytics--no-project) +prompt-analytics--projects)))

(defun +prompt-analytics-turns-shown ()
  "The turns this page shows: in its range and of its projects."
  (let ((since (+prompt-analytics--since)))
    (seq-filter (lambda (turn)
                  (and (or (null since) (time-less-p since (+prompt-analytics-turn-time turn)))
                       (+prompt-analytics--in-scope-p (+prompt-analytics-turn-project turn))))
                (+prompt-analytics--turns))))

(defun +prompt-analytics-project-counts ()
  "Every project known to the page with its number of requests, most first.
An alist (NAME . COUNT): the requests made from Emacs and the answers of
the agent sessions, counted together under the name both give."
  (let ((counts (make-hash-table :test #'equal)) out)
    (dolist (turn (+prompt-analytics--turns))
      (cl-incf (gethash (or (+prompt-analytics-turn-project turn) +prompt-analytics--no-project)
                        counts 0)))
    (when (fboundp '+prompt-analytics-agents-rows)
      (dolist (row (+prompt-analytics-agents-rows))
        (cl-incf (gethash (nth 10 row) counts 0) (car row))))
    (maphash (lambda (name count) (push (cons name count) out)) counts)
    (sort out (lambda (a b) (if (= (cdr a) (cdr b))
                                (string< (car a) (car b))
                              (> (cdr a) (cdr b)))))))

(defun +prompt-analytics-scope (projects)
  "Limit the page to PROJECTS (names), or with none to all projects.
Asks with completion; several are given with commas between them."
  (interactive
   (let* ((counts (+prompt-analytics-project-counts))
          (width (apply #'max 10 (mapcar (lambda (c) (min 40 (length (car c)))) counts)))
          (annotate (lambda (name)
                      (when-let* ((count (cdr (assoc name counts))))
                        (concat (make-string (max 2 (- (+ width 2) (length name))) ?\s)
                                (format "%d requests" count)))))
          (table (lambda (string pred action)
                   (if (eq action 'metadata)
                       `(metadata (annotation-function . ,annotate)
                                  (display-sort-function . identity)
                                  (cycle-sort-function . identity))
                     (complete-with-action action (mapcar #'car counts) string pred)))))
     (list (completing-read-multiple
            (format "Projects (commas between; empty: all)%s: "
                    (if +prompt-analytics--projects
                        (format " [now %s]" (string-join +prompt-analytics--projects ", "))
                      ""))
            table nil t))))
  (setq +prompt-analytics--projects (delete-dups (delete "" (copy-sequence projects))))
  (+prompt-analytics--render)
  (message (if +prompt-analytics--projects
               (format "Limited to %s" (string-join +prompt-analytics--projects ", "))
             "All projects")))

(defun +prompt-analytics--title (what)
  "Insert the page's title; WHAT says which prompts these are."
  (insert (propertize "Prompt analytics" 'face '(:inherit bold :height 1.5)) "\n"
          (propertize (format "%s · %s · %s · b: %s\n" what
                              (pcase +prompt-analytics--days ('nil "all time") (0 "today") (n (format "last %d days" n)))
                              (if +prompt-analytics--projects (string-join +prompt-analytics--projects ", ") "all projects")
                              (if (eq (+prompt-analytics--view) 'sessions) "requests from Emacs" "your sessions"))
                      'face 'shadow)))

(defun +prompt-analytics--render ()
  "Draw the page: your sessions, or the requests from Emacs."
  (if (eq (+prompt-analytics--view) 'requests) (+prompt-analytics--render-requests)
    (let ((inhibit-read-only t) (since (+prompt-analytics--since)))
      (erase-buffer)
      (+prompt-analytics--title "your sessions with Claude Code, on the subscription")
      (+prompt-sessions-insert since +prompt-analytics--projects)
      (+prompt-analytics-agents-insert #'+analytics-suggest-heading since +prompt-analytics--projects)
      (goto-char (point-min)))))

(defun +prompt-analytics--render-requests ()
  "Draw the page for the requests made from Emacs (familiar, gptel)."
  (let* ((inhibit-read-only t)
         (turns (+prompt-analytics-turns-shown))
         (ask-turns (seq-filter (lambda (turn) (eq (+prompt-analytics-turn-task turn) 'ask)) turns))
         (total-cost (+prompt-analytics--sum #'+prompt-analytics-turn-cost turns))
         (total-in (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-in turns))
         (total-out (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-out turns)))
    (erase-buffer)

    ;; 1. Title
    (+prompt-analytics--title "requests from Emacs (familiar, gptel)")

    (if (null turns)
        (insert "\nNo requests from Emacs in this range and these projects.\n")

      ;; 2. Figures
      (+prompt-analytics--heading "Figures")
      (insert (format "  %s spent on %d requests (%d asks)  ·  %dk tokens in  ·  %dk tokens out  ·  %.0f%% cached\n"
                      (propertize (format "$%.2f" total-cost) 'face 'bold)
                      (length turns) (length ask-turns)
                      (/ total-in 1000) (/ total-out 1000)
                      (+prompt-analytics--pct
                       (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-cached turns)
                       (+ total-in (+prompt-analytics--sum #'+prompt-analytics-turn-tokens-cached turns)))))
      (when ask-turns
        (let* ((words (mapcar #'+prompt-analytics-turn-prompt-words ask-turns))
               (nonzero (seq-remove #'zerop words)))
          (when nonzero
            (insert (format "  Prompts: %d total, avg %.0f words, median %.0f, range %d–%d\n"
                            (length nonzero)
                            (/ (float (apply #'+ nonzero)) (length nonzero))
                            (+prompt-analytics--quantile nonzero 0.5)
                            (apply #'min nonzero) (apply #'max nonzero))))))

      ;; 3. Token breakdown
      (+prompt-analytics--heading "Where tokens go")
      (+prompt-analytics--token-breakdown turns)

      ;; 4. Prompt length distribution
      (+prompt-analytics--heading "Prompt length distribution")
      (+prompt-analytics--length-chart turns)

      ;; 5. Effectiveness per task
      (+prompt-analytics--heading "Cost effectiveness per task")
      (+prompt-analytics--effectiveness-chart turns)

      ;; 6. Task breakdown bars
      (+prompt-analytics--heading "Spend per task")
      (let ((groups (+prompt-analytics--group #'+prompt-analytics-turn-task turns)))
        (dolist (g (seq-take groups 10))
          (let* ((cost (+prompt-analytics--sum #'+prompt-analytics-turn-cost (cdr g)))
                 (share (+prompt-analytics--pct cost total-cost)))
            (insert (format "  %-16s " (car g))
                    (+prompt-analytics--bar (/ share 100.0) 25 (cond ((> share 40) 'error)
                                                                      ((> share 20) 'warning)
                                                                      (t 'success)))
                    (format " $%.3f (%.0f%%, %d req)\n" cost share (length (cdr g)))))))

      ;; 7. Model usage
      (+prompt-analytics--heading "Spend per model")
      (let ((groups (+prompt-analytics--group #'+prompt-analytics-turn-model turns)))
        (dolist (g (seq-take groups 8))
          (let* ((cost (+prompt-analytics--sum #'+prompt-analytics-turn-cost (cdr g)))
                 (share (+prompt-analytics--pct cost total-cost)))
            (insert (format "  %-24s " (car g))
                    (+prompt-analytics--bar (/ share 100.0) 20)
                    (format " $%.3f (%.0f%%, %d req)\n" cost share (length (cdr g)))))))

      ;; 8. @keyword usage analysis
      (when ask-turns
        (+prompt-analytics--heading "@keyword usage")
        (let ((kw-counts (make-hash-table :test 'eq)))
          (dolist (turn ask-turns)
            (dolist (k (+prompt-analytics-turn-keywords turn))
              (cl-incf (gethash k kw-counts 0))))
          (let (rows)
            (maphash (lambda (k v) (push (cons k v) rows)) kw-counts)
            (setq rows (sort rows (lambda (a b) (> (cdr a) (cdr b)))))
            (if rows
                (dolist (r rows)
                  (insert (format "  @%-14s  %3d times  (%.0f%% of asks)\n"
                                  (car r) (cdr r) (+prompt-analytics--pct (cdr r) (length ask-turns)))))
              (insert "  No @keywords used in asks\n")))))

      ;; 9. Prompt patterns
      (when (>= (length ask-turns) 5)
        (+prompt-analytics--heading "Prompt patterns")
        (let* ((classified (seq-filter #'identity
                                        (mapcar (lambda (turn)
                                                  (let ((cl (+prompt-analytics--classify-prompt (+prompt-analytics-turn-prompt turn))))
                                                    (when cl (cons turn cl))))
                                                ask-turns)))
               (questions (cl-count-if (lambda (c) (eq (plist-get (cdr c) :type) 'question)) classified))
               (instructions (cl-count-if (lambda (c) (eq (plist-get (cdr c) :type) 'instruction)) classified))
               (with-examples (cl-count-if (lambda (c) (plist-get (cdr c) :has-example)) classified))
               (with-code (cl-count-if (lambda (c) (plist-get (cdr c) :has-code)) classified))
               (high-spec (cl-count-if (lambda (c) (eq (plist-get (cdr c) :specificity) 'high)) classified))
               (low-spec (cl-count-if (lambda (c) (eq (plist-get (cdr c) :specificity) 'low)) classified)))
          (insert (format "  Questions:     %3d (%.0f%%)\n" questions (+prompt-analytics--pct questions (length classified))))
          (insert (format "  Instructions:  %3d (%.0f%%)\n" instructions (+prompt-analytics--pct instructions (length classified))))
          (insert (format "  With examples: %3d (%.0f%%)\n" with-examples (+prompt-analytics--pct with-examples (length classified))))
          (insert (format "  With code:     %3d (%.0f%%)\n" with-code (+prompt-analytics--pct with-code (length classified))))
          (insert (format "  High specific: %3d   Low specific: %3d\n" high-spec low-spec))))

      ;; 9b. Linguistic analysis
      (when (>= (length ask-turns) 5)
        (let* ((analyzed (seq-filter #'identity
                                      (mapcar (lambda (turn)
                                                (let ((ling (+prompt-analytics--linguistic
                                                             (+prompt-analytics-turn-prompt turn))))
                                                  (when ling (cons turn ling))))
                                              ask-turns)))
               (hedges (mapcar (lambda (a) (plist-get (cdr a) :hedge-count)) analyzed))
               (fillers (mapcar (lambda (a) (plist-get (cdr a) :filler-count)) analyzed))
               (fleschs (mapcar (lambda (a) (plist-get (cdr a) :flesch)) analyzed))
               (actions (mapcar (lambda (a) (plist-get (cdr a) :action-count)) analyzed))
               (uniq-ratios (mapcar (lambda (a) (plist-get (cdr a) :unique-ratio)) analyzed)))
          (when analyzed
            (+prompt-analytics--heading "Linguistic profile")
            (insert (format "  Readability:      Flesch %.0f (avg), %.0f (median)  — %s\n"
                            (/ (apply #'+ fleschs) (float (length fleschs)))
                            (+prompt-analytics--quantile fleschs 0.5)
                            (let ((f (+prompt-analytics--quantile fleschs 0.5)))
                              (cond ((> f 80) "very easy") ((> f 60) "standard")
                                    ((> f 40) "fairly difficult") (t "difficult")))))
            (insert (format "  Hedge words:      %.1f per prompt (total %d)  — %s\n"
                            (/ (apply #'+ hedges) (float (length hedges)))
                            (apply #'+ hedges)
                            (if (> (/ (apply #'+ hedges) (float (length hedges))) 1.5)
                                "high — strategic if exploratory, noisy if directive"
                              "normal")))
            (insert (format "  Filler words:     %.1f per prompt (total %d)  — %s\n"
                            (/ (apply #'+ fillers) (float (length fillers)))
                            (apply #'+ fillers)
                            (if (> (/ (apply #'+ fillers) (float (length fillers))) 2)
                                "high — these add noise, not information"
                              "normal")))
            (insert (format "  Action verbs:     %.1f per prompt  — %s\n"
                            (/ (apply #'+ actions) (float (length actions)))
                            (if (> (/ (apply #'+ actions) (float (length actions))) 1)
                                "good — directive prompts get better results"
                              "low — more action verbs = clearer instructions")))
            (insert (format "  Vocabulary diversity: %.0f%%  — %s\n"
                            (* 100 (/ (apply #'+ uniq-ratios) (float (length uniq-ratios))))
                            "higher = more varied word choice")))))

      ;; 10. Statistics table
      (+prompt-analytics--heading "Statistics per task")
      (let ((groups (+prompt-analytics--group #'+prompt-analytics-turn-task turns)))
        (insert "  Task              Reqs   Cost      Avg$    Med Out  P95 Out  Eff%\n")
        (insert "  ────────────────  ─────  ────────  ──────  ───────  ───────  ────\n")
        (dolist (g (seq-take groups 12))
          (let* ((ts (cdr g))
                 (costs (mapcar #'+prompt-analytics-turn-cost ts))
                 (outs (mapcar #'+prompt-analytics-turn-tokens-out ts))
                 (effs (mapcar #'+prompt-analytics--effectiveness ts)))
            (insert (format "  %-16s  %5d  $%6.3f  $%5.4f  %7d  %7d  %3.0f%%\n"
                            (car g) (length ts)
                            (apply #'+ costs)
                            (/ (apply #'+ costs) (float (length ts)))
                            (or (+prompt-analytics--quantile outs 0.5) 0)
                            (or (+prompt-analytics--quantile outs 0.95) 0)
                            (/ (float (apply #'+ effs)) (max 1 (length effs))))))))

      ;; 11. Insights
      (let ((insights (+prompt-analytics--insights turns)))
        (when insights
          (+prompt-analytics--heading "Insights and recommendations")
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

      ;; 12. Most expensive prompts
      (+prompt-analytics--heading "Most expensive prompts")
      (dolist (turn (seq-take (sort (copy-sequence ask-turns)
                                    (lambda (a b) (> (+prompt-analytics-turn-cost a)
                                                     (+prompt-analytics-turn-cost b))))
                             10))
        (insert (format "  %s  %-12s  $%6.4f  %5dk in  %s\n"
                        (format-time-string "%m-%d %H:%M" (+prompt-analytics-turn-time turn))
                        (+prompt-analytics-turn-model turn)
                        (+prompt-analytics-turn-cost turn)
                        (/ (+prompt-analytics-turn-tokens-in turn) 1000)
                        (truncate-string-to-width (+prompt-analytics-turn-prompt turn) 50 nil nil "…")))))
    (goto-char (point-min))))

(defvar +prompt-analytics-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'+prompt-analytics-act)
    map))

(define-derived-mode +prompt-analytics-mode special-mode "Prompt Analytics"
  "Mode for prompt analytics.
Evil normal state for j/k/C-d/C-u/v/y navigation + visual mode.
Its keys are bound in evil normal state to avoid conflicts."
  :interactive nil
  (setq buffer-read-only t
        truncate-lines t
        +analytics-suggest-file +prompt-sessions-dismissed-file
        +analytics-suggest-refresh #'+prompt-analytics--redraw))

(defun +prompt-analytics--redraw ()
  "Draw the page again on the same line."
  (let ((line (line-number-at-pos)))
    (+prompt-analytics--render)
    (forward-line (1- line))))

(defun +prompt-analytics-refresh ()
  "Read the prompts anew and draw the page."
  (interactive)
  (setq +prompt-analytics--cache nil)
  (+prompt-analytics--render)
  (+prompt-analytics--agents-refresh))

(when (fboundp 'evil-set-initial-state)
  (evil-set-initial-state '+prompt-analytics-mode 'normal)
  (evil-define-key* 'normal +prompt-analytics-mode-map
    "gr" #'+prompt-analytics-refresh
    "r" #'+prompt-analytics--range
    "a" #'+prompt-analytics--ai-ask
    "e" #'+prompt-analytics--export-csv
    "q" #'quit-window))

;;;###autoload
(defun +prompt/analytics ()
  "Prompt analytics: what you ask, what it costs, charts and figures."
  (interactive)
  (setq +prompt-analytics--cache nil)
  (with-current-buffer (get-buffer-create "*prompt analytics*")
    ;; A page that is open keeps its range and its projects.
    (unless (derived-mode-p '+prompt-analytics-mode)
      (+prompt-analytics-mode)
      (setq +prompt-analytics--projects (copy-sequence +prompt-analytics-default-projects)))
    (+prompt-analytics--render)
    (pop-to-buffer (current-buffer))
    (+prompt-analytics--agents-refresh)))

(defun +prompt-analytics--agents-refresh ()
  "Read the agent logs that changed; then draw again, where you were."
  (let ((buf (current-buffer)))
    (when (+prompt-sessions-update
           (lambda ()
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (+prompt-analytics--redraw)
                 (when-let* ((window (get-buffer-window buf t))) (set-window-point window (point)))))))
      (+prompt-analytics--render))
    (when (> (+prompt-analytics-agents-refresh
              (lambda ()
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (let ((pt (point)) (start (window-start (get-buffer-window buf))))
                      (+prompt-analytics--render)
                      (goto-char (min pt (point-max)))
                      (when (get-buffer-window buf)
                        (set-window-start (get-buffer-window buf) (min start (point-max)))))))))
             0)
      (+prompt-analytics--render))))

(defun +prompt-analytics--range ()
  "Choose time range."
  (interactive)
  (setq +prompt-analytics--days
        (pcase (completing-read "Range: " '("all time" "last 30 days" "last 7 days" "today") nil t)
          ("all time" nil) ("last 30 days" 30) ("last 7 days" 7) ("today" 0)))
  (setq +prompt-analytics--cache nil)
  (+prompt-analytics--render))

(provide '+prompt-analytics)
;;; +prompt-analytics.el ends here
