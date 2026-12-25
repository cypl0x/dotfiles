;;; lisp/+session-analytics.el --- One agent session: your prompts and what they set off -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; The analytics page about a single Claude Code session (M-x
;; +session/analytics, from its agent-shell buffer SPC A P, key 8 on the
;; other pages).  Everything on it is counted from the session's own
;; transcript, ~/.claude/projects/DIRECTORY/SESSION.jsonl, or the copy of
;; another machine's (+agent-logs.el):
;;
;;   figures      prompts, work, tool calls, failures, what it was worth
;;   suggestions  how to phrase or cut the next prompts, the most worth it
;;                first, each with your own words from this session
;;   prompts      each with what it set off; RET shows it whole, with the
;;                first and the last answer; w asks how to word it better
;;   context      how full it was over time, and where it was summarized
;;   tools        which were called, how often each failed, the commonest
;;                failures; the files edited most
;;
;; "Looks like a correction" and the like are told from words; the page
;; quotes the prompt, so you can see whether that is right.  What takes
;; judgement is left to a model: a asks an agent, which gets these figures
;; and the paths of the transcript and may search it itself; T asks for the
;; one tip.
;;
;; A batch Emacs reads the transcript's extract and works out what the page
;; shows; only that is read here, however large the transcript is.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+analytics-suggest (expand-file-name "+analytics-suggest" directory))
    (require '+agent-logs (expand-file-name "+agent-logs" directory))
    (require '+prompt-analytics-agents (expand-file-name "+prompt-analytics-agents" directory))))

(declare-function +analytics-ask "+analytics-ask" (&rest args))
(declare-function +analytics-ask-read "+analytics-ask" (prompt))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(declare-function map-nested-elt "map" (map keys &optional default))
(defvar agent-shell--state)

(defun +session-analytics--cache (name)
  "The path of the file NAME in the cache directory."
  (expand-file-name name (or (bound-and-true-p doom-cache-dir) user-emacs-directory)))

(defvar +session-analytics-dismissed-file (+session-analytics--cache "session-suggestions.eld")
  "Where the ids of dismissed suggestions are kept.")
(defvar +session-tips-file (+session-analytics--cache "session-tips.eld")
  "Where the tips given so far are kept, so that none comes twice.")

(defvar-local +session-analytics--file nil "The transcript the page is about.")
(defvar-local +session-analytics--data nil "What the page shows, as a plist.")

;;;; Reading a transcript

(defconst +session-analytics--jq
  "def txt: if type==\"string\" then . else (map(select(.type==\"text\").text)|join(\"\\n\")) end;
.timestamp as $t |
if .isSidechain then empty
elif .type==\"user\" then
  if .isMeta or .isCompactSummary then empty
  elif (.message.content|type)==\"array\" and (.message.content[0].type?)==\"tool_result\" then
    .message.content[] | select(.type==\"tool_result\") |
    [\"R\",$t,.tool_use_id,(.is_error//false),
     (if .is_error then (.content|if type==\"string\" then . else tostring end|.[0:300]) else \"\" end)]
  else [\"P\",$t,(.message.content|txt),(.origin.kind//\"\"),.cwd] end
elif .type==\"attachment\" and .attachment.type?==\"queued_command\" and (.attachment.commandMode//\"prompt\")==\"prompt\" then
  [\"P\",$t,(.attachment.prompt|txt),(.attachment.origin.kind//\"queued\")]
elif .type==\"assistant\" and .message.model!=\"<synthetic>\" then
  .message as $m |
  (if $m.usage then [\"A\",$t,$m.id,$m.model,($m.usage.input_tokens//0),($m.usage.output_tokens//0),
    ($m.usage.cache_creation.ephemeral_5m_input_tokens//$m.usage.cache_creation_input_tokens//0),
    ($m.usage.cache_creation.ephemeral_1h_input_tokens//0),($m.usage.cache_read_input_tokens//0)] else empty end),
  ($m.content[]? |
   if .type==\"tool_use\" then [\"T\",$t,.id,.name,
      ((.input.file_path//.input.description//.input.command//.input.pattern//.input.query//.input.file//\"\")|tostring|.[0:160])]
   elif .type==\"text\" then [\"X\",$t,.text[0:3000]] else empty end)
elif .type==\"system\" and .subtype==\"compact_boundary\" then
  [\"C\",$t,(.compactMetadata.trigger//\"\"),(.compactMetadata.preTokens//0)]
elif .type==\"ai-title\" then [\"N\",$t,.aiTitle]
else empty end"
  "What jq takes out of a transcript: one JSON array a line.
P a prompt, A an answer's usage, T a tool call, R its result, X text of the
answer, C a compaction, N the session's title.")

(defun +session-analytics--rows (buffer)
  "The rows jq wrote into BUFFER, as lists."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let (rows)
      (while (not (eobp))
        (when-let* ((row (ignore-errors (json-parse-buffer :array-type 'list :null-object nil :false-object nil))))
          (push row rows))
        (forward-line 1))
      (nreverse rows))))

(defun +session-analytics--time (stamp)
  "STAMP, as transcripts have it, in seconds."
  (and stamp (float-time (date-to-time stamp))))

(defun +session-analytics--human-p (text kind)
  "Whether TEXT, of KIND, was written by the user."
  (and (member kind '("human" "queued" ""))
       (not (string-match-p
             "\\`[ \n\t]*\\(?:<\\|\\[Request interrupted\\|\\[SYSTEM NOTIFICATION\\|This session is being continued\\|Tool loaded\\.\\'\\|\\'\\)"
             text))))

(defun +session-analytics--own-text (text)
  "TEXT without what was attached to it: a file's text is not your wording."
  (string-trim
   (with-temp-buffer
     (insert text)
     (goto-char (point-min))
     (while (re-search-forward "<context ref=\"\\([^\"\n]*\\)\">" nil t)
       (let ((from (match-beginning 0)) (name (file-name-nondirectory (match-string 1))))
         (delete-region from (if (search-forward "</context>" nil t) (point) (point-max)))
         (goto-char from)
         (insert (format "[%s]" name))))
     ;; What another agent puts before a message it passes on.
     (goto-char (point-min))
     (when (looking-at "[ \n\t]*Message relayed by [^:\n]*:[ \t\n]*") (replace-match ""))
     (buffer-string))))

(defun +session-analytics-digest-rows (rows)
  "ROWS (see `+session-analytics--jq') as the page's data, a plist.
:prompts is a list of plists, each what one prompt was and set off."
  (let ((answers (make-hash-table :test #'equal)) (names (make-hash-table :test #'equal))
        title directory prompts now context compactions last-time)
    (dolist (row rows)
      (let* ((time (or (+session-analytics--time (nth 1 row)) last-time))
             (gap (if (and time last-time) (- time last-time) 0)))
        (setq last-time time)
        ;; A longer pause is a session left alone, not work.
        ;; Before a prompt it is you who is at work.
        (when (and now (< 0 gap 900) (not (equal (car row) "P"))) (cl-incf (plist-get now :busy) gap))
        (pcase (car row)
          ("N" (setq title (nth 2 row)))
          ("P"
           (cond
            ((string-prefix-p "[Request interrupted" (nth 2 row))
             (when now (setf (plist-get now :interrupted) t)))
            ;; Without its attachments: they start with a tag, as a machine's text does.
            ((+session-analytics--human-p (+session-analytics--own-text (nth 2 row)) (nth 3 row))
             (setq directory (or (nth 4 row) directory)
                   now (list :n (1+ (length prompts)) :time time :end time
                             :text (+session-analytics--own-text (nth 2 row))
                             :calls nil :ncalls 0 :errors nil :out 0 :cost 0.0 :files nil :busy 0
                             :compactions 0 :interrupted nil :first nil :last nil :before-edit nil))
             (push now prompts))))
          (_
           (when now
             (setf (plist-get now :end) time)
             (pcase (car row)
               ("A"
                ;; An answer is logged once a block, always with its usage.
                (pcase-let* ((`(,_ ,_ ,id ,model ,in ,out ,w5 ,w1 ,read) row)
                             (cost (+prompt-analytics-agents-cost (list id time model "" in out w5 w1 read)))
                             (known (gethash id answers)))
                  (cl-incf (plist-get now :cost) (- cost (or (car known) 0)))
                  (cl-incf (plist-get now :out) (- out (or (cdr known) 0)))
                  (unless known (push (list time (+ in w5 w1 read) model read) context))
                  (puthash id (cons cost out) answers)))
               ("X" (unless (plist-get now :first) (setf (plist-get now :first) (nth 2 row)))
                (setf (plist-get now :last) (nth 2 row)))
               ("T"
                (let ((name (nth 3 row)))
                  (puthash (nth 2 row) name names)
                  (cl-incf (plist-get now :ncalls))
                  (cl-incf (alist-get name (plist-get now :calls) 0 nil #'equal))
                  (when (string-match-p "\\`\\(?:Edit\\|Write\\|NotebookEdit\\|.*edit_file\\)\\'" name)
                    (unless (plist-get now :before-edit)
                      (setf (plist-get now :before-edit) (1- (plist-get now :ncalls))))
                    (cl-incf (alist-get (nth 4 row) (plist-get now :files) 0 nil #'equal)))))
               ("R" (when (nth 3 row)
                      (push (list (gethash (nth 2 row) names "?") (nth 4 row)) (plist-get now :errors))))
               ("C" (cl-incf (plist-get now :compactions))
                (push (list time (nth 2 row) (nth 3 row)) compactions))))))))
    (list :title title :directory directory :prompts (nreverse prompts) :context (nreverse context)
          :compactions (nreverse compactions))))

(defvar +session-analytics--read nil "(FILE SIZE . DATA): the transcript read last.")

(defconst +session-analytics--library
  (expand-file-name "+session-analytics.el"
                    (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file)
                                             buffer-file-name default-directory)))
  "This file, for the batch Emacs.")

(defun +session-analytics-batch ()
  "Print the data of the transcript named on the command line."
  (let ((data (with-temp-buffer
                (+agent-logs-jq (pop command-line-args-left) +session-analytics--jq)
                (+session-analytics-digest-rows (+session-analytics--rows (current-buffer)))))
        ;; Plain ASCII: the locale has no say in it.
        (print-escape-nonascii t) (print-escape-newlines t) (print-length nil) (print-level nil))
    (prin1 data)))

(defun +session-analytics--read (file then)
  "Read the transcript FILE in the background, call THEN with its data."
  (let ((size (file-attribute-size (file-attributes file))))
    (if (and (equal (car +session-analytics--read) file) (eql (cadr +session-analytics--read) size))
        (funcall then (cddr +session-analytics--read))
      (unless (executable-find "jq") (user-error "The transcript is read with jq, which is not installed"))
      (let ((buffer (generate-new-buffer " *session data*" t)))
        (make-process
         :name "session-analytics" :buffer buffer :noquery t :connection-type 'pipe
         :stderr (get-buffer-create " *session data errors*")
         :command (append (+agent-logs-emacs +session-analytics--library '+session-analytics-batch)
                          (list (expand-file-name file)))
         :sentinel
         (lambda (process _)
           (unless (process-live-p process)
             (unwind-protect
                 (let ((data (if (eq 0 (process-exit-status process))
                                 (with-current-buffer buffer (goto-char (point-min)) (read buffer))
                               (error "The transcript could not be read; see the buffer  *session data errors*"))))
                   (setq data (plist-put data :file file)
                         +session-analytics--read (cons file (cons size data)))
                   (funcall then data))
               (kill-buffer buffer)))))))))

;;;; What to say about it

(defconst +session-analytics--correction-re
  (concat "\\b\\(?:no,\\|not what\\|wrong\\|still \\(?:not\\|just\\|shows?\\|fails?\\|does\\|broken\\)\\|does\\(?:n't\\| not\\) work"
          "\\|failed\\|i meant\\|i mean\\|revert\\|undo\\|that's not\\|did ?n[o']t\\|didn't\\|why did you\\|instead of"
          "\\|falsch\\|immer noch\\|stimmt nicht\\|geht nicht\\|ich meinte\\)")
  "Words of a prompt that corrects what came before.")

(defconst +session-analytics--push-re
  (concat "\\b\\(?:keep \\(?:going\\|working\\)\\|keep stopping\\|continue\\b\\|go on\\b\\|carry on\\|are you \\(?:waiting\\|done\\|still\\|there\\)"
          "\\|do\\(?:n't\\| not\\) stop\\|until every\\|mach weiter\\|weiter so\\)")
  "Words of a prompt that only sets the agent going again.")

(defconst +session-analytics--common
  '("that" "this" "with" "have" "from" "they" "will" "would" "there" "their" "what" "which" "when" "your"
    "please" "could" "should" "about" "into" "also" "just" "like" "them" "then" "than" "some" "more" "been"
    "nicht" "eine" "einen" "auch" "dass" "noch" "oder" "aber" "wird" "sind" "kann" "bitte")
  "Words that say nothing about what a prompt is about.")

(defun +session-analytics--words (text)
  "The telling words of TEXT, each once."
  (let ((case-fold-search t))
    (delete-dups
     (seq-remove (lambda (w) (or (< (length w) 4) (member w +session-analytics--common)))
                 (split-string (downcase text) "[^[:alpha:]]+" t)))))

(defun +session-analytics--sentences (text)
  "The sentences of TEXT with four telling words or more: ((SENTENCE . WORDS) …)."
  (cl-loop for s in (split-string text "[.!?]+[ \t\n]+\\|\n[ \t]*\n\\|\n[ \t]*[-+*] " t "[ \t\n]+")
           for words = (+session-analytics--words s)
           when (nthcdr 3 words) collect (cons s words)))

(defun +session-analytics--alike-p (a b)
  "Whether the word lists A and B say the same: two thirds of each in the other."
  (>= (length (seq-intersection a b)) (* 0.66 (max 4 (min (length a) (length b))))))

(defun +session-analytics--repeated (prompts)
  "What PROMPTS ask for again and again: (((PROMPT . SENTENCE) …) …).
Each group is one sentence and those that say the same in other prompts, the
largest group first; a sentence is in one group only.  Which are alike (see
`+session-analytics--alike-p') is counted once, by word, and not anew for
every pair and group: a long session has hundreds of sentences."
  (let* ((all (vconcat (cl-loop for p in prompts append
                                (mapcar (lambda (s) (cons p s)) (+session-analytics--sentences (plist-get p :text))))))
         (by-word (make-hash-table :test #'equal)) (alike (make-vector (length all) nil))
         (taken (make-bool-vector (length all) nil)) (going t) groups)
    (dotimes (i (length all))
      (dolist (word (cddr (aref all i))) (push i (gethash word by-word))))
    (dotimes (i (length all))
      (let ((shared (make-hash-table)) (mine (length (cddr (aref all i)))))
        (dolist (word (cddr (aref all i)))
          (dolist (j (gethash word by-word)) (cl-incf (gethash j shared 0))))
        (maphash (lambda (j n)
                   (when (>= n (* 0.66 (max 4 (min mine (length (cddr (aref all j))))))) (push j (aref alike i))))
                 shared)
        (cl-callf sort (aref alike i) #'<)))
    (while going
      (let (best)
        (dotimes (i (length all))
          (unless (aref taken i)
            (let (group)
              (dolist (j (aref alike i))
                (unless (or (aref taken j) (cl-find (car (aref all j)) group :key (lambda (g) (car (aref all g))) :test #'eq))
                  (push j group)))
              (when (> (length group) (max 1 (length best))) (setq best (nreverse group))))))
        (if (not best) (setq going nil)
          (push (mapcar (lambda (j) (cons (car (aref all j)) (cadr (aref all j)))) best) groups)
          (dolist (j best) (aset taken j t))
          (setq going (not (nthcdr 3 groups))))))
    (nreverse groups)))

(defun +session-analytics--requests (text)
  "How many things TEXT asks for: its list items, or its asking sentences."
  (let ((case-fold-search t) (items 0) (asks 0))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "^[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\)[ \t]" nil t) (cl-incf items))
      (goto-char (point-min))
      (while (re-search-forward "\\(?:\\`\\|[.!?\n][ \t\n]*\\)\\(?:please\\|can you\\|could you\\|then\\|also\\|furthermore\\|after\\|add\\|fix\\|make\\|remove\\|file\\|keep\\|include\\|update\\|send\\|check\\|do \\|bitte\\|kannst du\\)" nil t)
        (cl-incf asks)))
    (if (> items 1) (cons items t) (cons asks nil))))

(defun +session-analytics--quote (text &optional width)
  "TEXT as a quotation of at most WIDTH characters, on one line."
  (format "“%s”" (truncate-string-to-width (string-clean-whitespace text) (or width 150) nil nil "…")))

(defun +session-analytics--at (prompt)
  "Which PROMPT, in words."
  (format "no. %d, %s" (plist-get prompt :n) (format-time-string "%m-%d %R" (plist-get prompt :time))))

(defun +session-analytics--sequel (prompt)
  "What PROMPT set off, in words."
  (let ((n (plist-get prompt :ncalls)) (failed (length (plist-get prompt :errors))))
    (concat (format "%d tool call%s in %s" n (if (= n 1) "" "s")
                    (+session-analytics--duration (- (plist-get prompt :end) (plist-get prompt :time))))
            (if (> failed 0) (format ", %d failed" failed) "")
            (if (> (plist-get prompt :compactions) 0) (format ", summarized %d×" (plist-get prompt :compactions)) ""))))

(defun +session-analytics--duration (seconds)
  "SECONDS in short."
  (cond ((< seconds 90) (format "%d s" seconds)) ((< seconds 5400) (format "%d min" (round seconds 60)))
        (t (format "%.1f h" (/ seconds 3600.0)))))

(defun +session-analytics--errors (prompts)
  "The failures in PROMPTS by tool: ((TOOL COUNT CALLS TEXT TEXT-COUNT) …).
TEXT is the start of the failure that came most often."
  (let ((calls (make-hash-table :test #'equal)) (found (make-hash-table :test #'equal)) out)
    (dolist (p prompts)
      (pcase-dolist (`(,name . ,n) (plist-get p :calls)) (cl-incf (gethash name calls 0) n))
      (pcase-dolist (`(,name ,text) (plist-get p :errors)) (push text (gethash name found))))
    (maphash
     (lambda (name texts)
       (let ((top (car (sort (seq-group-by
                              (lambda (text)
                                (let ((line (or (car (split-string (replace-regexp-in-string "</?tool_use_error>" "" text) "\n" t "[ \t]+")) "")))
                                  (replace-regexp-in-string "[0-9]+" "N" (substring line 0 (min 70 (length line))))))
                              texts)
                             (lambda (a b) (> (length a) (length b)))))))
         (push (list name (length texts) (gethash name calls 0) (car top) (length (cdr top))) out)))
     found)
    (sort out (lambda (a b) (> (nth 1 a) (nth 1 b))))))

(defun +session-analytics--instructions (directory)
  "The sentences of the CLAUDE.md files a session in DIRECTORY reads:
((FILE SENTENCE . WORDS) …)."
  (cl-loop for file in (list "~/.claude/CLAUDE.md" (and directory (expand-file-name "CLAUDE.md" directory)))
           when (and file (file-readable-p file)) append
           (mapcar (lambda (s) (cons file s))
                   (+session-analytics--sentences
                    (with-temp-buffer (insert-file-contents file) (buffer-string))))))

(defun +session-analytics-suggestions (data)
  "How to prompt better, from DATA, the most worth it first."
  (let* ((prompts (plist-get data :prompts)) (case-fold-search t)
         (id (file-name-base (or (plist-get data :file) "session")))
         (instructions (+session-analytics--instructions (plist-get data :directory)))
         (compactions (plist-get data :compactions)) (context (plist-get data :context))
         out)
    (cl-labels
        ((add (key impact title prompt &rest why)
           (push (list :id (format "%s:%s" key id) :impact (min 95 (round impact)) :title title
                       :does (and prompt "show the prompt") :why (delq nil why)
                       :do (and prompt (lambda () (+session-analytics-show-prompt prompt))))
                 out))
         (quoted (prompt &optional width)
           (format "%s: %s" (+session-analytics--at prompt)
                   (+session-analytics--quote (plist-get prompt :text) width))))
      ;; The same said again: it belongs where every session reads it.
      (cl-loop
       for group in (+session-analytics--repeated prompts) for first = t then nil
       for shortest = (car (sort (mapcar #'cdr group) (lambda (a b) (< (length a) (length b)))))
       for words = (+session-analytics--words shortest)
       for there = (seq-find (lambda (i) (+session-analytics--alike-p words (cddr i))) instructions) do
       (apply #'add (format "again-%d" (plist-get (caar group) :n))
              (- (+ 20 (* 13 (length group))) (if there 35 0))
              (format "Say it once, in CLAUDE.md or as a command: %s, %d times"
                      (+session-analytics--quote shortest 60) (length group))
              (caar group)
              (append (mapcar (pcase-lambda (`(,p . ,sentence))
                                (format "%s: %s" (+session-analytics--at p) (+session-analytics--quote sentence)))
                              (seq-take group 3))
                      (and there (list (format "%s has it by now: %s.  See whether that is enough."
                                               (abbreviate-file-name (car there))
                                               (+session-analytics--quote (cadr there) 110))))
                      (and first '("CLAUDE.md is read by every session and after every compaction; a prompt is not.")))))
      ;; Corrections, with the prompt they correct.
      (let ((pairs (cl-loop for (before after) on prompts
                            when (and after (string-match-p +session-analytics--correction-re (plist-get after :text)))
                            collect (cons before after))))
        (when pairs
          (let ((pair (car (sort (copy-sequence pairs)
                                 ;; The shortest says most clearly what was wrong.
                                 (lambda (a b) (< (length (plist-get (cdr a) :text))
                                                  (length (plist-get (cdr b) :text))))))))
            (add "corrections" (+ 20 (* 10 (length pairs)))
                 (format "Say up front how you will check it: %d prompt%s like a correction" (length pairs)
                         (if (cdr pairs) "s look" " looks"))
                 (cdr pair)
                 (format "You asked %s" (quoted (car pair) 110))
                 (format "It took %s; then you wrote %s" (+session-analytics--sequel (car pair)) (quoted (cdr pair) 130))
                 "A line such as “it is done when I see … after pressing …” gives the agent the check you make."))))
      (let ((pushes (seq-filter (lambda (p) (string-match-p +session-analytics--push-re (plist-get p :text))) prompts)))
        (when (cdr pushes)
          (add "push" (+ 15 (* 10 (length pushes)))
               (format "Give an end instead of a push: %d prompts set it going again" (length pushes))
               (car (last pushes))
               (quoted (car pushes) 110) (quoted (car (last pushes)) 110)
               "Name the condition once: “go on until the list is empty; look at it again after each task”, or /goal, which checks it for you.")))
      (let ((stopped (seq-filter (lambda (p) (plist-get p :interrupted)) prompts)))
        (when stopped
          (add "interrupted" (+ 15 (* 12 (length stopped)))
               (format "You interrupted %d time%s: ask for the plan first where that happened" (length stopped)
                       (if (cdr stopped) "s" ""))
               (car stopped)
               (format "%s; %s until then." (quoted (car stopped)) (+session-analytics--sequel (car stopped))))))
      ;; Many things in one paragraph.
      (when-let* ((packed (cl-loop for p in prompts
                                   for (n . listed) = (+session-analytics--requests (plist-get p :text))
                                   when (and (not listed) (>= n 4)) collect (cons n p)))
                  (most (car (sort (copy-sequence packed) (lambda (a b) (> (car a) (car b)))))))
        (add "packed" (+ 15 (* 5 (car most)) (* 4 (length packed)))
             (format "Number the requests: one prompt holds about %d in running text" (car most))
             (cdr most) (quoted (cdr most) 220)
             (format "It set off %s." (+session-analytics--sequel (cdr most)))
             "A list can be ticked off, by the agent and by you, and it comes through a summary whole."))
      ;; Prompts that name a place, against those that do not.
      (let* ((edited (seq-filter (lambda (p) (plist-get p :before-edit)) prompts))
             (named (lambda (p) (string-match-p "[~/][[:alnum:]._-]+/\\|\\.[a-z]\\{2,4\\}\\b\\|[~=`][^ ]+[~=`]\\|https?:" (plist-get p :text))))
             (with (seq-filter named edited)) (without (seq-remove named edited))
             (mean (lambda (ps) (/ (cl-loop for p in ps sum (plist-get p :before-edit)) (float (max 1 (length ps)))))))
        (when (and (nthcdr 2 with) (nthcdr 2 without) (> (funcall mean without) (* 1.5 (max 1 (funcall mean with)))))
          (let ((worst (car (sort (copy-sequence without) (lambda (a b) (> (plist-get a :before-edit) (plist-get b :before-edit)))))))
            (add "place" 40 "Name the file, command or key you mean" worst
                 (format "Prompts that named one: %.0f calls before the first edit; those that did not: %.0f (%d and %d prompts)."
                         (funcall mean with) (funcall mean without) (length with) (length without))
                 (format "%s: %d calls of looking around first." (quoted worst) (plist-get worst :before-edit))))))
      (when (nthcdr 2 compactions)
        (let* ((total (cl-loop for c in context sum (nth 1 c)))
               (read (cl-loop for c in context sum (nth 3 c))))
          (add "long" (+ 15 (* 3 (length compactions)))
               (format "Start a new session for a new subject: this one was summarized %d times" (length compactions)) nil
               (format "Each answer reads the whole context again: %s tokens on average, %s in all (%.0f%% from the cache)."
                       (+analytics-suggest-number (/ total (max 1 (length context)))) (+analytics-suggest-number total)
                       (/ (* 100.0 read) (max 1 total)))
               "After a summary the agent knows your earlier words only as far as the summary has them.")))
      (pcase-dolist (`(,tool ,failed ,calls ,text ,often) (seq-take (+session-analytics--errors prompts) 3))
        (when (and (>= failed 5) (> (/ (float failed) (max 1 calls)) 0.03))
          (add (format "tool-%s" tool) (+ 10 (* 0.4 failed) (* 60 (/ (float failed) calls)))
               (format "%s failed %d of %d times: a line in CLAUDE.md may prevent it" tool failed calls) nil
               (and (> often 1) (format "%d× %s" often (+session-analytics--quote text)))))))
    (+analytics-suggest-sort out)))

;;;; Drawing

(defun +session-analytics--insert-prompt (prompt most)
  "Insert the line of PROMPT; MOST tool calls make a full bar."
  (let ((start (point)) (failed (length (plist-get prompt :errors))))
    (insert (format " %3d  " (plist-get prompt :n))
            (propertize (format-time-string "%m-%d %R  " (plist-get prompt :time)) 'face 'shadow)
            (string-pad (propertize (make-string (ceiling (* 12 (/ (float (plist-get prompt :ncalls)) (max 1 most)))) ?█)
                                    'face 'success)
                        13)
            (format "%5d calls " (plist-get prompt :ncalls))
            (if (> failed 0) (propertize (format "%3d✗ " failed) 'face 'error) "     ")
            (format "%7s  " (+session-analytics--duration (- (plist-get prompt :end) (plist-get prompt :time))))
            (truncate-string-to-width (string-clean-whitespace (plist-get prompt :text)) 90 nil nil "…")
            "\n")
    (put-text-property start (point) '+analytics-suggestion
                       (list :do (lambda () (+session-analytics-show-prompt prompt)) :prompt prompt))))

(defun +session-analytics--bars (rows)
  "Insert ROWS, (NAME COUNT NOTE), as bars."
  (let ((top (apply #'max 1 (mapcar #'cadr rows))))
    (pcase-dolist (`(,name ,count ,note) rows)
      (insert "  " (string-pad (truncate-string-to-width name 46 nil nil "…") 48)
              (format "%6s " (+analytics-suggest-number count))
              (string-pad (propertize (make-string (ceiling (* 24 (/ (float count) top))) ?█) 'face 'success) 25)
              (propertize (or note "") 'face 'shadow) "\n"))))

(defun +session-analytics--tally (prompts key)
  "What the alists under KEY of PROMPTS hold together, the most first."
  (let ((table (make-hash-table :test #'equal)) out)
    (dolist (p prompts) (pcase-dolist (`(,name . ,n) (plist-get p key)) (cl-incf (gethash name table 0) n)))
    (maphash (lambda (name n) (push (cons name n) out)) table)
    (sort out (lambda (a b) (> (cdr a) (cdr b))))))

(defun +session-analytics--thin (list n)
  "At most N of LIST, evenly taken."
  (let ((step (max 1 (ceiling (/ (length list) (float n))))))
    (cl-loop for x in list for i from 0 when (zerop (% i step)) collect x)))

(defun +session-analytics--render (data)
  "Fill the page with DATA."
  (let* ((inhibit-read-only t) (prompts (plist-get data :prompts)) (context (plist-get data :context))
         (calls (apply #'+ (mapcar (lambda (p) (plist-get p :ncalls)) prompts)))
         (failed (apply #'+ (mapcar (lambda (p) (length (plist-get p :errors))) prompts)))
         (work (apply #'+ (mapcar (lambda (p) (- (plist-get p :end) (plist-get p :time))) prompts)))
         (words (apply #'+ (mapcar (lambda (p) (length (split-string (plist-get p :text)))) prompts))))
    (setq +session-analytics--data data)
    (erase-buffer)
    (insert (propertize "Session analytics" 'face '(:inherit bold :height 1.5)) "\n"
            (propertize (format "%s · on %s · %s · local only\n" (or (plist-get data :title) "no title")
                                (+agent-logs-machine-name (+agent-logs-machine (plist-get data :file)))
                                (abbreviate-file-name (plist-get data :file)))
                        'face 'shadow))
    (if (null prompts) (insert "\n  No prompt of yours in this transcript.\n")
      (+analytics-suggest-heading "Figures")
      (+analytics-suggest-figure (number-to-string (length prompts))
                                 (format "prompts of yours, %d words each on average" (/ words (length prompts))))
      (+analytics-suggest-figure (+session-analytics--duration work)
                                 (format "from a prompt to the last thing it set off, since %s"
                                         (format-time-string "%F" (plist-get (car prompts) :time))))
      (+analytics-suggest-figure (+analytics-suggest-number calls)
                                 (format "tool calls, %d a prompt; %d failed (%.1f%%)" (/ calls (length prompts)) failed
                                         (/ (* 100.0 failed) (max 1 calls))))
      (+analytics-suggest-figure (+analytics-suggest-number (apply #'+ (mapcar (lambda (p) (plist-get p :out)) prompts)))
                                 (format "tokens written, in %s answers" (+analytics-suggest-number (length context))))
      (+analytics-suggest-figure (format "$%.0f" (apply #'+ (mapcar (lambda (p) (plist-get p :cost)) prompts)))
                                 "worth at API prices; on a subscription nothing is billed")
      (+analytics-suggest-heading "Suggestions")
      (+analytics-suggest-insert (plist-get data :suggestions))
      (+analytics-suggest-heading "Your prompts and what they set off (RET: whole, w: word it better)")
      (let ((most (apply #'max (mapcar (lambda (p) (plist-get p :ncalls)) prompts))))
        (dolist (p prompts) (+session-analytics--insert-prompt p most)))
      (when (nthcdr 5 context)
        (+analytics-suggest-heading "How full the context was")
        (let ((values (mapcar #'cadr (+session-analytics--thin context 100))))
          (insert "  " (propertize (+analytics-suggest-spark values 0) 'face 'success) "\n"
                  (propertize (format "  most %s tokens; summarized %d times%s\n"
                                      (+analytics-suggest-number (apply #'max (mapcar #'cadr context)))
                                      (length (plist-get data :compactions))
                                      (if-let* ((times (plist-get data :compactions)))
                                          (concat ", last " (format-time-string "%m-%d %R" (caar (last times)))) ""))
                              'face 'shadow))))
      (let ((errors (+session-analytics--errors prompts)))
        (+analytics-suggest-heading "Tools")
        (+session-analytics--bars
         (mapcar (lambda (tool) (list (car tool) (cdr tool)
                                      (when-let* ((e (assoc (car tool) errors))) (format "%d failed" (nth 1 e)))))
                 (seq-take (+session-analytics--tally prompts :calls) 14)))
        (when errors
          (+analytics-suggest-heading "The commonest failure of each")
          (pcase-dolist (`(,tool ,_ ,_ ,text ,often) (seq-take errors 8))
            (insert (format "  %-24s %3d× " (truncate-string-to-width tool 24 nil nil "…") often)
                    (propertize (truncate-string-to-width text 90 nil nil "…") 'face 'shadow) "\n"))))
      (when-let* ((files (seq-take (+session-analytics--tally prompts :files) 12)))
        (+analytics-suggest-heading "Files edited most (with the editing tools)")
        (+session-analytics--bars (mapcar (lambda (f) (list (abbreviate-file-name (car f)) (cdr f) nil)) files)))
      (let ((models (seq-group-by (lambda (c) (nth 2 c)) context)))
        (when (cdr models)
          (+analytics-suggest-heading "Answers by model")
          (+session-analytics--bars (mapcar (lambda (m) (list (car m) (length (cdr m)) nil)) models)))))
    (goto-char (point-min))))

(defvar-keymap +session-analytics-mode-map
  :parent special-mode-map)

(define-derived-mode +session-analytics-mode special-mode "Session Analytics"
  "Figures and suggestions about one agent session."
  :interactive nil
  (setq truncate-lines t
        +analytics-suggest-file +session-analytics-dismissed-file
        +analytics-suggest-refresh #'+session-analytics-refresh))

(with-eval-after-load 'evil
  (when (fboundp 'evil-set-initial-state)
    (evil-set-initial-state '+session-analytics-mode 'normal)))

(defun +session-analytics-refresh ()
  "Read the transcript again if it has grown, and redraw on the same line."
  (interactive)
  (let ((page (current-buffer)) (line (line-number-at-pos)) (file +session-analytics--file))
    (unless +session-analytics--data
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Reading the transcript (%s)…" (file-size-human-readable (file-attribute-size (file-attributes file)))))))
    (+session-analytics--read
     file
     (lambda (data)
       (when (buffer-live-p page)
         (with-current-buffer page
           (when (equal file +session-analytics--file)
             (setq data (plist-put data :suggestions (+session-analytics-suggestions data)))
             (+session-analytics--render data)
             (forward-line (1- line))
             (when-let* ((window (get-buffer-window page t))) (set-window-point window (point))))))))))

(defun +session-analytics-show-prompt (prompt)
  "Show PROMPT whole, with its first and last answer and its tools."
  (with-current-buffer (get-buffer-create "*session prompt*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (insert (propertize (format "Prompt %s\n" (+session-analytics--at prompt)) 'face '(:inherit bold :height 1.2))
              (propertize (format "%s; $%.2f at API prices%s\n\n" (+session-analytics--sequel prompt)
                                  (plist-get prompt :cost) (if (plist-get prompt :interrupted) "; interrupted" ""))
                          'face 'shadow)
              (plist-get prompt :text) "\n")
      (pcase-dolist (`(,key . ,title) '((:first . "The first answer") (:last . "The last answer")))
        (when-let* ((text (plist-get prompt key)))
          (insert "\n" (propertize title 'face 'bold) "\n\n" text "\n")))
      (when-let* ((calls (+session-analytics--tally (list prompt) :calls)))
        (insert "\n" (propertize "Tools" 'face 'bold) "\n\n"
                (mapconcat (lambda (c) (format "%s %d" (car c) (cdr c))) calls ", ") "\n"))
      (when-let* ((errors (plist-get prompt :errors)))
        (insert "\n" (propertize "Failures" 'face 'bold) "\n\n")
        (pcase-dolist (`(,tool ,text) (seq-take (reverse errors) 10))
          (insert "- " tool ": " (truncate-string-to-width (string-clean-whitespace text) 200 nil nil "…") "\n"))))
    (special-mode)
    (visual-line-mode 1)
    (goto-char (point-min))
    (display-buffer (current-buffer) '(display-buffer-pop-up-window))))

;;;; Which session

(defun +session-analytics--file-of (id)
  "The transcript of the session ID, or nil."
  (and id (seq-find (lambda (file) (equal (file-name-base file) id)) (+agent-logs-files))))

(defun +session-analytics--shell-file (buffer)
  "The transcript of the session in the agent-shell BUFFER, or nil."
  (with-current-buffer buffer
    (and (derived-mode-p 'agent-shell-mode)
         (+session-analytics--file-of (map-nested-elt (bound-and-true-p agent-shell--state) '(:session :id))))))

(defun +session-analytics--title (file)
  "The title of the transcript FILE, or nil.
Looked for in the last 200 KB, of its extract when there is one."
  (with-temp-buffer
    (let* ((slim (+agent-logs-slim-file file)) (file (if (file-exists-p slim) slim file))
           (size (file-attribute-size (file-attributes file))))
      (insert-file-contents file nil (max 0 (- size 200000)) size))
    (goto-char (point-max))
    (when (re-search-backward "\"aiTitle\":\\(\"\\(?:[^\"\\]\\|\\\\.\\)*\"\\)" nil t)
      (ignore-errors (json-parse-string (match-string 1))))))

(defun +session-analytics--recent ()
  "The 40 transcripts changed last."
  (seq-take (sort (+agent-logs-files) #'file-newer-than-file-p) 40))

(defun +session-analytics-scope (file)
  "Show another session, by its transcript FILE."
  (interactive
   (list (let* ((rows (mapcar (lambda (f)
                                (cons (format "%s  %-22s %s  %s" (format-time-string "%F %R" (file-attribute-modification-time (file-attributes f)))
                                              (truncate-string-to-width (+agent-logs-project f) 22 nil nil "…")
                                              (or (+session-analytics--title f) "(no title)")
                                              (propertize (file-name-base f) 'face 'shadow))
                                      f))
                              (+session-analytics--recent)))
                (completion-extra-properties '(:display-sort-function identity)))
           (cdr (assoc (completing-read "Session: " rows nil t) rows)))))
  (setq +session-analytics--file file +session-analytics--data nil)
  (+session-analytics-refresh))

;;;; Asking

(defun +session-analytics--digest (&optional data)
  "DATA, by default the page's, as text for a question."
  (let* ((data (or data +session-analytics--data (user-error "The transcript is still being read")))
         (prompts (plist-get data :prompts)))
    (concat (format "Session “%s”: %d prompts, %d tool calls, %d failed, %d compactions.\n\nSuggestions counted from it:\n"
                    (plist-get data :title) (length prompts)
                    (apply #'+ (mapcar (lambda (p) (plist-get p :ncalls)) prompts))
                    (apply #'+ (mapcar (lambda (p) (length (plist-get p :errors))) prompts))
                    (length (plist-get data :compactions)))
            (mapconcat (lambda (s) (format "- (%d) %s  %s" (plist-get s :impact) (plist-get s :title)
                                           (string-join (plist-get s :why) " ")))
                       (seq-take (plist-get data :suggestions) 10) "\n")
            "\n\nThe prompts (the newest 40), what each set off, how the last answer began:\n"
            (mapconcat (lambda (p)
                         (format "- %s: %s → %s; %s" (+session-analytics--at p)
                                 (+session-analytics--quote (plist-get p :text) 400) (+session-analytics--sequel p)
                                 (+session-analytics--quote (or (plist-get p :last) "no answer") 160)))
                       (last prompts 40) "\n"))))

(defun +session-analytics--ask (question)
  "Ask an agent QUESTION about the session."
  (let ((data +session-analytics--data))
    (+analytics-ask
     :title "one session of the user with a coding agent: how they prompted and what came of it. Rest every claim on the transcript, quote it, and show a better wording as before and after"
     :question question :buffer (current-buffer) :digest (+session-analytics--digest data)
     :sources (list (cons "the whole transcript, one JSON object a line (type user/assistant; very long lines: search it, do not read it whole)"
                          (plist-get data :file)))
     :elisp (list (cons (format "(with-current-buffer %S (plist-get +session-analytics--data :prompts))" (buffer-name))
                        "each prompt as a plist: :n :time :text :calls :errors :first and :last (answers) :files :compactions :interrupted")))))

(defun +session-analytics-ask (question)
  "Ask an agent QUESTION about this session; it can search the transcript."
  (interactive (list (progn (autoload-do-load (symbol-function '+analytics-ask))
                            (+analytics-ask-read "Ask about this session: "))))
  (+session-analytics--ask question))

(defun +session-analytics-reword ()
  "Ask an agent how the prompt at point could have been worded better."
  (interactive)
  (let ((prompt (or (plist-get (+analytics-suggest-at-point) :prompt)
                    (user-error "Not on one of the prompts"))))
    (+session-analytics--ask
     (format "How should prompt no. %d have been worded to get there sooner? Look at what followed it in the transcript (%s): where did the agent guess, go wrong or ask? Give the better prompt in full, ready to copy, in my language and voice, then in at most three points what the change prevents, each with its evidence. If the prompt was good, say so.\n\nThe prompt:\n%s"
             (plist-get prompt :n) (+session-analytics--sequel prompt) (plist-get prompt :text)))))

(defun +session-tip-prompt (data)
  "What a model is asked for the one tip about DATA."
  (concat "You coach somebody in working with a coding agent.  Below is what one session of theirs shows: "
          "figures, their prompts, what each set off.\n"
          "Give the ONE change to how they prompt that would have saved the most.  Name the prompt it comes "
          "from and give a better wording of it.  At most 70 words, plain text on one line, no preamble, no "
          "praise.  Claim nothing the data does not show.\n"
          (when-let* ((tips (seq-take (+analytics-suggest-tips +session-tips-file) 8)))
            (concat "Not again what these said:\n" (mapconcat (lambda (tip) (concat "- " (cdr tip))) tips "\n") "\n"))
          "\n<session>\n" (+session-analytics--digest data) "\n</session>\n"))

;;;###autoload
(defun +session/tip (&optional list)
  "One tip on prompting, from the session you are in or whose page this is.
With prefix arg LIST, the tips given so far instead.  Your prompts of the
session go to the model."
  (interactive "P")
  (if list (+analytics-suggest-show-tips +session-tips-file "*session tips*")
    (if +session-analytics--data
        (+analytics-suggest-tip +session-tips-file (+session-tip-prompt +session-analytics--data))
      (+session-analytics--read
       (or +session-analytics--file (+session-analytics--shell-file (current-buffer))
           (user-error "No Claude Code session here"))
       (lambda (data)
         (setq data (plist-put data :suggestions (+session-analytics-suggestions data)))
         (+analytics-suggest-tip +session-tips-file (+session-tip-prompt data)))))))

;;;###autoload
(defun +session/analytics (&optional file)
  "Your prompts in this agent session and what they set off, with how to
prompt better, the most worth it first.  Outside a session: the session of
the agent-shell buffer used last, or the newest transcript.  From Lisp, FILE
names the transcript."
  (interactive)
  (let* ((page (get-buffer-create "*session analytics*"))
         (file (or file
                   (seq-some #'+session-analytics--shell-file
                             (if (derived-mode-p '+session-analytics-mode) nil (cons (current-buffer) (buffer-list))))
                   (buffer-local-value '+session-analytics--file page)
                   (car (+session-analytics--recent))
                   (user-error "No transcript under %s" (mapconcat #'cdr +agent-logs-roots ", ")))))
    (with-current-buffer page
      (unless (derived-mode-p '+session-analytics-mode) (+session-analytics-mode))
      (unless (equal file +session-analytics--file)
        (setq +session-analytics--file file +session-analytics--data nil))
      (pop-to-buffer page)
      (+session-analytics-refresh))))

(provide '+session-analytics)
;;; +session-analytics.el ends here
