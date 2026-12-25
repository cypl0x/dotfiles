;;; lisp/+claude-md-data.el --- What the transcripts say about a CLAUDE.md -*- lexical-binding: t; -*-
;;
;; The figures behind `+claude-md/analytics' (+claude-md.el).  Everything
;; here is computed, nothing is asked of a model:
;;
;;   - the instruction file, taken apart into sections and rules;
;;   - the files Claude Code loads with it (the chain) and what they weigh;
;;   - Claude Code's session logs (~/.claude/projects/*/*.jsonl): what you
;;     typed, what the model ran, where you stopped or refused it;
;;   - for every rule: since when it stands (git blame), how often its
;;     subject came up, and, where the rule names a command, how often that
;;     command ran before the rule and since;
;;   - what you keep telling the model that no file says yet.
;;
;; agent-shell's sessions are Claude Code sessions (entrypoint sdk-ts), so
;; they are in the same logs; its Markdown transcripts would count them twice.
;;
;; Reading the logs is slow (hundreds of MB), so this file runs in a batch
;; Emacs of its own (`+claude-md-data-batch'), never in the Emacs you work in.
;; jq takes what is needed out of each log once; the result is kept per log
;; in `+claude-md-cache-directory' and reused while the log does not change.
;;
;; Loads without Doom.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'json)

;;;; Options

(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+agent-logs (expand-file-name "+agent-logs" directory))))

(defvar +claude-md-cache-directory
  (expand-file-name "emacs-claude-md/" (or (getenv "XDG_CACHE_HOME") "~/.cache"))
  "Where what jq took out of each session log is kept.")

(defvar +claude-md-global-file (expand-file-name "~/.claude/CLAUDE.md")
  "The instruction file Claude Code loads in every project.")

(defvar +claude-md-sources
  `((,(expand-file-name "~/.claude/CLAUDE.md")
     ,(expand-file-name "~/dotfiles/home/claude/CLAUDE.common.md")
     ,(expand-file-name (format "~/dotfiles/home/claude/CLAUDE.%s.md" (system-name)))))
  "Instruction files that are built from other files: (FILE SOURCE...).
A file deployed by home-manager is a link into the store; its age (git
blame) and every change to it belong to the sources.")

(defvar +claude-md-line-budget 200
  "Lines an instruction file may have before it counts as heavy.
The whole file is sent with every request of every session.  The figure
is Claude Code's own (https://code.claude.com/docs/en/memory, read on
2026-12-24): \"target under 200 lines per CLAUDE.md file\", and \"Files
over 200 lines consume more context and may reduce adherence.\"  It is
the same for every project: a larger project gets rule files for its
parts (.claude/rules, loaded with the files they are about), not a longer
file.")

(defvar +claude-md-char-limit 40000
  "Characters at which Claude Code itself warns about an instruction file.
From the same page: \"With a 200K context window, the warning starts at
40,000 characters per file.\"  It catches the file that stays under
`+claude-md-line-budget' with very long lines.")

(defvar +claude-md-chars-per-token 3.7
  "Characters per token, for the estimates (English prose with code).")

(defvar +claude-md-quiet-days 45
  "A rule whose subject did not come up for this many days is \"quiet\".")

(defvar +claude-md-checks
  '(("\\.org\\b.*\\(through\\|via\\) Emacs\\|never written on disk"
     :tool "\\`\\(Edit\\|Write\\)\\'" :match "/vault/.*\\.org\\'"
     :what "Edit or Write on an Org file of the vault")
    ("credentials or tokens"
     :tool "\\`Bash\\'"
     :match "\\_<\\(cat\\|head\\|tail\\|less\\|bat\\|sed\\|jq\\)\\_>[^|;&]*\\(\\.credentials\\.json\\|/auth\\.json\\)"
     :what "a credential file printed"))
  "Checks a rule cannot state as a command: (RULE-REGEXP . PLIST).
A rule whose text matches RULE-REGEXP is checked against every tool call
whose name matches :tool and whose command or file matches :match; :what
says what a match is.")

(defconst +claude-md--prohibition
  "\\_<\\(never\\|do not\\|don't\\|dont\\|must not\\|mustn't\\|may not\\|avoid\\|not even\\|no longer\\|instead of\\|nothing\\)\\_>"
  "Words that make a sentence a prohibition.")

(defconst +claude-md--obligation
  "\\_<\\(always\\|must\\|before\\|after every\\|after each\\|every\\|each\\|first\\|only\\|prefer\\|make sure\\|ensure\\|then\\)\\_>"
  "Words that make a sentence an obligation.")

(defconst +claude-md--emphasis
  "\\_<\\(NEVER\\|ALWAYS\\|MUST\\|IMPORTANT\\|CRITICAL\\|WARNING\\|MANDATORY\\|ABSOLUTELY\\|STRICTLY\\|DO NOT\\|ONLY\\|EVERY\\|ANY\\|ALL\\|STOP\\|NOT\\)\\_>\\|!!+"
  "Shouting.  Recent models follow a calm sentence at least as well.")

(defconst +claude-md--vague
  "\\_<\\(properly\\|appropriately\\|appropriate\\|correctly\\|as needed\\|if necessary\\|when necessary\\|where possible\\|if possible\\|best practices?\\|clean code\\|good quality\\|high quality\\|reasonable\\|sensible\\|carefully\\|be careful\\|etc\\.?\\|and so on\\|nice\\)\\_>"
  "Words a model cannot act on: they name no behaviour.")

(defconst +claude-md--stopwords
  (let ((table (make-hash-table :test #'equal)))
    (dolist (w (split-string
                "about above after again against also although always another because been before
being below between both cannot could does doing done down during each either else every from
further have having here himself however into itself just like made make many might more most much
must need never next once only other ought over same shall should since some such than that their
theirs them then there these they this those through thus under until upon very want were what when
where whether which while will with within without would your yours yourself please should thing
things something anything nothing everything someone using used uses really still already well
even ever also them then into onto than that's it's don't can't won't isn't doesn't file files
line lines code work works working task tasks time times name names says said tell told know
please thanks thank okay sure maybe think look looks take takes"))
      (puthash w t table))
    table)
  "Words that say nothing about a rule's subject.")

;;;; Small tools

(defun +claude-md-tokens (text-or-chars)
  "About how many tokens TEXT-OR-CHARS (a string or a length) is."
  (ceiling (/ (if (stringp text-or-chars) (length text-or-chars) text-or-chars)
              +claude-md-chars-per-token)))

(defun +claude-md-line-count (text)
  "Lines of TEXT as `wc -l' counts them, a last one without a newline too."
  (let ((n 0) (start 0))
    (while (string-match "\n" text start)
      (setq n (1+ n) start (match-end 0)))
    (if (< start (length text)) (1+ n) n)))

(defun +claude-md-load (result)
  "How full RESULT's file is: 1.0 is at the limit, 2.0 twice over it.
The larger of its lines against `+claude-md-line-budget' and its
characters against `+claude-md-char-limit'."
  (max (/ (float (or (plist-get result :lines) 0)) +claude-md-line-budget)
       (/ (float (or (plist-get result :chars)
                     (* (or (plist-get result :tokens) 0) +claude-md-chars-per-token)))
          +claude-md-char-limit)))

(defun +claude-md--iso (time)
  "TIME as the logs write it: UTC, so that strings compare like times."
  (format-time-string "%FT%T.000Z" time t))

(defun +claude-md--time (iso)
  "ISO (a log timestamp) as a float, or nil."
  (and (stringp iso) (> (length iso) 18)
       (ignore-errors (float-time (date-to-time iso)))))

(defun +claude-md--stem (word)
  "WORD cut down so that its forms meet: notification, notifications, notify."
  (let ((w (downcase word)))
    (setq w (replace-regexp-in-string "\\(ations?\\|ing\\|ies\\|ied\\|es\\|ed\\|s\\)\\'" "" w))
    (if (> (length w) 7) (substring w 0 7) w)))

(defun +claude-md-keywords (text)
  "The words of TEXT that carry its subject, as stems, each once.
Words in backticks count whatever their length."
  (let ((seen (make-hash-table :test #'equal)) out (start 0)
        (case-fold-search t))
    (while (string-match "[[:alpha:]][[:alnum:]_+-]*" text start)
      (let* ((word (downcase (match-string 0 text))))
        (setq start (match-end 0))
        (when (and (>= (length word) 4)
                   (not (gethash word +claude-md--stopwords)))
          (let ((stem (+claude-md--stem word)))
            (unless (or (< (length stem) 3) (gethash stem seen))
              (puthash stem t seen)
              (push stem out))))))
    (nreverse out)))

(defun +claude-md--strip-quoted (command)
  "COMMAND without what it only quotes: strings and here-documents.
What a commit message or a search pattern mentions was not run."
  (let ((c command))
    (setq c (replace-regexp-in-string "<<-?[ \t]*['\"]?\\([A-Za-z_]+\\)['\"]?\\(.\\|\n\\)*?\n[ \t]*\\1\\_>" " " c))
    (setq c (replace-regexp-in-string "<<-?[ \t]*['\"]?[A-Za-z_]+['\"]?\\(.\\|\n\\)*\\'" " " c))
    (setq c (replace-regexp-in-string "'[^']*'" "''" c))
    (setq c (replace-regexp-in-string "\"\\(?:[^\"\\\\]\\|\\\\.\\)*\"" "\"\"" c))
    c))

(defun +claude-md--command-regexp (span)
  "A regexp for the command SPAN as it would stand in a shell command."
  (let* ((words (split-string (string-trim span) "[ \t]+" t))
         ;; `notify-send -t 0 -a Claude "TITLE" "BODY"': up to the placeholders.
         (words (or (seq-take-while (lambda (w) (not (string-match-p "\\`[\"'<]?[A-Z][A-Z_]+[\"'>]?\\'" w)))
                                    words)
                    words))
         (span (mapconcat #'identity words " "))
         (re (mapconcat #'regexp-quote words "[ \t]+")))
    (concat (if (string-match-p "\\`[[:alnum:]]" span) "\\(?:\\`\\|[^[:alnum:]_./-]\\)" "")
            "\\(?:" re "\\)"
            (if (string-match-p "[[:alnum:]]\\'" span) "\\(?:\\'\\|[^[:alnum:]_-]\\)" ""))))

;;;; The instruction file, taken apart

(defun +claude-md--sentences (text)
  "TEXT as sentences; a full stop inside backticks ends none."
  (let ((masked (replace-regexp-in-string
                 "`[^`\n]*`" (lambda (m) (replace-regexp-in-string "[.:;!?]" "\0" m t t)) text t t))
        out (start 0))
    (while (string-match "[.!?;]\\(?:[ \n]+\\|\\'\\)\\|:\\(?:[ \n]+\\)" masked start)
      (push (substring text start (match-end 0)) out)
      (setq start (match-end 0)))
    (when (< start (length text)) (push (substring text start) out))
    (nreverse (seq-remove #'string-blank-p out))))

(defun +claude-md--spans (text)
  "The backticked spans of TEXT with their offsets: list of (START . SPAN)."
  (let (out (start 0))
    (while (string-match "`\\([^`\n]+\\)`" text start)
      (push (cons (match-beginning 0) (match-string 1 text)) out)
      (setq start (match-end 0)))
    (nreverse out)))

(defun +claude-md--command-like-p (span)
  "Non-nil when SPAN reads as something a shell runs, not as a name or path."
  (and (not (string-match-p "\\`[~./]?[[:alnum:]_./@+-]*/[[:alnum:]_./@+*<>-]*\\'" span)) ; a path
       (not (string-match-p "\\`[[:alpha:]_.*-]+\\.[a-z]\\{1,4\\}\\'" span))        ; a file name
       (not (string-match-p "[(){}=]\\|:\\( \\|\\'\\)" span))                        ; code, a pattern
       (or (string-match-p "\\`--?[[:alnum:]]" span)                              ; a flag
           ;; A program's name, with or without arguments.
           (string-match-p "\\`[a-z][a-z0-9_.+-]\\{1,\\}\\(?:[ \t]\\|\\'\\)" span))))

(defun +claude-md--runnable-p (span)
  "Non-nil when SPAN starts with a program found on this machine."
  (and (string-match "\\`[a-z][a-z0-9_.+-]+" span)
       (executable-find (match-string 0 span))
       t))

(defun +claude-md--rule-commands (text)
  "What TEXT (a rule) forbids and what it asks for, as commands.
Returns (FORBIDDEN . ASKED), lists of spans.  In a sentence that forbids,
the spans after the forbidding word are forbidden, up to a turn (\"use\",
\"instead\", \"but\"); every other command span is asked for."
  (let (forbidden asked (case-fold-search t))
    (dolist (sentence (+claude-md--sentences text))
      (let* ((no (and (string-match +claude-md--prohibition sentence) (match-beginning 0)))
             (turn (and no (string-match "\\_<\\(use\\|but\\|rather\\|run\\|goes to\\|go to\\)\\_>\\|:[ \n]"
                                         sentence (1+ no))
                        (match-beginning 0))))
        (dolist (s (+claude-md--spans sentence))
          (when (+claude-md--command-like-p (cdr s))
            (if (and no (> (car s) no) (or (null turn) (< (car s) turn)))
                (cl-pushnew (cdr s) forbidden :test #'equal)
              (cl-pushnew (cdr s) asked :test #'equal))))))
    (cons (nreverse forbidden)
          (seq-remove (lambda (s) (member s forbidden)) (nreverse asked)))))

(defun +claude-md--kind (text)
  "What TEXT (a rule) is: `prohibition', `obligation' or `fact'."
  (let ((case-fold-search t))
    (cond ((string-match-p +claude-md--prohibition text) 'prohibition)
          ((or (string-match-p +claude-md--obligation text)
               ;; An order: it starts with a bare verb.
               (string-match-p "\\`\\(?:[-*+] +\\)?\\(Use\\|Run\\|Read\\|Write\\|Check\\|Keep\\|Report\\|Say\\|State\\|Stage\\|Load\\|Send\\|Ask\\|Edit\\|Prefer\\|Name\\|Put\\|Add\\|Test\\|Commit\\|Bring\\|Give\\|Stop\\)\\_>"
                               text))
           'obligation)
          (t 'fact))))

(defun +claude-md--count (regexp text &optional fold)
  "How often REGEXP matches in TEXT; FOLD: whatever the case."
  (let ((n 0) (start 0) (case-fold-search fold))
    (while (and (< start (length text)) (string-match regexp text start))
      (cl-incf n)
      (setq start (max (1+ start) (match-end 0))))
    n))

(defun +claude-md-parse (text)
  "TEXT (a Markdown instruction file) as its rules, in order.
A rule is a list item or a paragraph: a plist with :line, :end-line,
:section (the headings above it, joined by \" › \"), :text (on one line),
:raw (as it stands in the file), :kind, :words,
:tokens, :forbidden and :asked (command spans), :spans (all backticked
spans), :emphasis and :vague (counts).  Code blocks and comments are passed
over; a heading is no rule."
  (let ((lines (split-string text "\n"))
        (n 0) headings rules current in-code in-comment)
    (cl-flet ((flush ()
                (when current
                  (let* ((raw (mapconcat #'identity (nreverse (plist-get current :lines)) "\n"))
                         ;; On one line: a span in backticks may run over a line's end.
                         (body (string-trim (replace-regexp-in-string "[ \t]*\n[ \t]*" " " raw)))
                         (commands (+claude-md--rule-commands body)))
                    (unless (string-blank-p body)
                      (push (list :line (plist-get current :line)
                                  :end-line (plist-get current :end)
                                  :section (mapconcat #'cdr (reverse headings) " › ")
                                  :text body
                                  :raw raw
                                  :kind (+claude-md--kind body)
                                  :words (length (split-string body "[ \n\t]+" t))
                                  :tokens (+claude-md-tokens body)
                                  :forbidden (car commands)
                                  :asked (cdr commands)
                                  :spans (mapcar #'cdr (+claude-md--spans body))
                                  :emphasis (+claude-md--count +claude-md--emphasis body)
                                  :vague (+claude-md--count +claude-md--vague body t))
                            rules)))
                  (setq current nil))))
      (dolist (line lines)
        (cl-incf n)
        (cond
         ((string-match-p "\\`[ \t]*\\(```\\|~~~\\)" line)
          (flush) (setq in-code (not in-code)))
         (in-code nil)
         ((and (not in-comment) (string-match-p "\\`[ \t]*<!--" line))
          (flush) (unless (string-match-p "-->" line) (setq in-comment t)))
         (in-comment (when (string-match-p "-->" line) (setq in-comment nil)))
         ((string-match "\\`\\(#+\\)[ \t]+\\(.*?\\)[ \t#]*\\'" line)
          (flush)
          (let ((level (length (match-string 1 line))) (title (match-string 2 line)))
            (setq headings (seq-drop-while (lambda (h) (>= (car h) level)) headings))
            (push (cons level title) headings)))
         ((string-blank-p line) (flush))
         ((string-match-p "\\`[ \t]*\\(?:[-*+]\\|[0-9]+[.)]\\)[ \t]+" line)
          (flush)
          (setq current (list :line n :end n :lines (list line))))
         ((string-match-p "\\`[ \t]*|" line) (flush))   ; a table row
         (current
          (plist-put current :end n)
          (plist-put current :lines (cons line (plist-get current :lines))))
         (t (setq current (list :line n :end n :lines (list line))))))
      (flush))
    (nreverse rules)))

(defun +claude-md-sections (rules)
  "RULES by section: list of (SECTION TOKENS COUNT), in the file's order."
  (let (out)
    (dolist (r rules)
      (let* ((name (if (string-empty-p (plist-get r :section)) "(before the first heading)"
                     (plist-get r :section)))
             (cell (assoc name out)))
        (unless cell (setq cell (list name 0 0)) (setq out (append out (list cell))))
        (cl-incf (nth 1 cell) (plist-get r :tokens))
        (cl-incf (nth 2 cell))))
    out))

;;;; The chain: every file loaded with it

(defun +claude-md--slug (directory)
  "DIRECTORY as Claude Code names its log folder."
  (replace-regexp-in-string "[^[:alnum:]]" "-" (directory-file-name (expand-file-name directory))))

(defun +claude-md--imports (file)
  "The files FILE pulls in with @path, existing ones only."
  (let (out)
    (with-temp-buffer
      (insert-file-contents file)
      (goto-char (point-min))
      (while (re-search-forward "\\(?:^\\|[ \t]\\)@\\([~./][^ \t\n`)]+\\)" nil t)
        (let ((path (expand-file-name (match-string 1) (file-name-directory file))))
          (when (and (file-regular-p path) (not (member path out)))
            (push path out)))))
    (nreverse out)))

(defun +claude-md-chain (root)
  "The instruction files Claude Code loads for a session in ROOT.
A list of (LABEL FILE TOKENS LINES), widest first: the global file, the
CLAUDE.md of every directory from the home down to ROOT, ROOT's local file
and rules, what they import, and the index of the project's memory."
  (let* ((root (file-name-as-directory (expand-file-name root)))
         (home (file-name-as-directory (expand-file-name "~")))
         files)
    (cl-flet ((add (label file)
                (when (and (file-regular-p file) (not (assoc file files)))
                  (push (cons file label) files)
                  (dolist (i (+claude-md--imports file))
                    (unless (assoc i files)
                      (push (cons i (format "imported by %s" (file-name-nondirectory file))) files))))))
      (add "global" +claude-md-global-file)
      (let ((dirs nil) (dir root))
        (while (and dir (string-prefix-p home dir) (not (equal dir home)))
          (push dir dirs)
          (setq dir (file-name-directory (directory-file-name dir))))
        (dolist (d dirs)
          (let ((label (if (equal d root) "project" (format "above (%s)" (abbreviate-file-name d)))))
            (add label (expand-file-name "CLAUDE.md" d))
            (add label (expand-file-name ".claude/CLAUDE.md" d)))))
      (add "local" (expand-file-name "CLAUDE.local.md" root))
      (dolist (f (and (file-directory-p (expand-file-name ".claude/rules" root))
                      (directory-files (expand-file-name ".claude/rules" root) t "\\.md\\'")))
        (add "rule file" f))
      (add "memory index" (expand-file-name (concat (+claude-md--slug root) "/memory/MEMORY.md")
                                            (cdr (assq nil +agent-logs-roots)))))
    (mapcar (lambda (f)
              (with-temp-buffer
                (insert-file-contents (car f))
                (list (cdr f) (car f) (+claude-md-tokens (buffer-size))
                      (count-lines (point-min) (point-max)))))
            (nreverse files))))

;;;; Since when a line stands

(defun +claude-md--git (dir &rest args)
  "Output of git ARGS in DIR, or nil when it fails."
  (with-temp-buffer
    (let ((default-directory (file-name-as-directory dir)))
      (and (file-directory-p dir)
           (eq 0 (ignore-errors (apply #'process-file "git" nil '(t nil) nil args)))
           (buffer-string)))))

(defun +claude-md-sources-of (file)
  "The files FILE is built from, or FILE itself in a list."
  (let ((file (expand-file-name file)))
    (or (seq-filter #'file-regular-p (cdr (assoc file +claude-md-sources)))
        (list file))))

(defun +claude-md-births (file)
  "Hash of FILE's lines (trimmed) to when each was last written (a float).
From git blame of the files FILE is built from; lines of an untracked file
are not in it."
  (let ((table (make-hash-table :test #'equal)))
    (dolist (source (+claude-md-sources-of file))
      (when-let* ((dir (file-name-directory source))
                  (out (+claude-md--git dir "blame" "--line-porcelain" "--" (file-name-nondirectory source))))
        (let (time)
          (dolist (line (split-string out "\n"))
            (cond ((string-match "\\`author-time \\([0-9]+\\)" line)
                   (setq time (string-to-number (match-string 1 line))))
                  ((string-prefix-p "\t" line)
                   (let ((text (string-trim (substring line 1))))
                     (unless (string-empty-p text)
                       (puthash text (float time) table)))))))))
    table))

(defun +claude-md-growth (file)
  "How FILE grew: list of (TIME . LINES), oldest first, from git's history
of the files it is built from."
  (let (events)
    (dolist (source (+claude-md-sources-of file))
      (when-let* ((dir (file-name-directory source))
                  (out (+claude-md--git dir "log" "--follow" "--format=@%at" "--numstat" "--"
                                        (file-name-nondirectory source))))
        (let (time)
          (dolist (line (split-string out "\n" t))
            (cond ((string-match "\\`@\\([0-9]+\\)" line)
                   (setq time (string-to-number (match-string 1 line))))
                  ((string-match "\\`\\([0-9]+\\)\t\\([0-9]+\\)\t" line)
                   (push (cons time (- (string-to-number (match-string 1 line))
                                       (string-to-number (match-string 2 line))))
                         events)))))))
    (let ((total 0))
      (mapcar (lambda (e) (cons (float (car e)) (cl-incf total (cdr e))))
              (sort events (lambda (a b) (< (car a) (car b))))))))

;;;; The session logs

(defconst +claude-md--jq
  (concat
   "def text: if type==\"string\" then . elif type==\"array\" then"
   " ([.[] | select(type==\"object\" and .type==\"text\") | .text] | join(\"\\n\")) else \"\" end;"
   " select(.type==\"user\" or .type==\"assistant\") | . as $e"
   " | if .type==\"user\" then"
   "   (select($e.isSidechain|not) | ($e.message.content|text) as $t | select(($t|length)>0)"
   "    | [\"P\", $e.timestamp, $e.sessionId, ($e.cwd//\"\"),"
   "       (if $e.isMeta then \"meta\" elif $e.isCompactSummary then \"summary\" else \"\" end), $t[0:6000],"
   "       \"\", ($e.entrypoint//\"\")]),"
   "   ($e.message.content | arrays | .[]"
   "    | select(type==\"object\" and .type==\"tool_result\" and .is_error==true)"
   "    | [\"E\", $e.timestamp, $e.sessionId, ($e.cwd//\"\"), \"\","
   "       ((.content | if type==\"string\" then . else tostring end)[0:200]),"
   "       \"\", ($e.entrypoint//\"\")])"
   "  else"
   "   ($e.message.content | arrays | .[] | select(type==\"object\" and .type==\"tool_use\")"
   "    | [\"T\", $e.timestamp, $e.sessionId, ($e.cwd//\"\"), .name,"
   "       ((.input.command // .input.file_path // .input.file // .input.skill // \"\") | tostring | .[0:600]),"
   "       ($e.message.model//\"\"), ($e.entrypoint//\"\")])"
   "  end | @json")
  "One JSON array per line: what was typed (P), what was run (T), what failed (E).
Each is (KIND TIME SESSION DIRECTORY FLAG-OR-TOOL TEXT MODEL ENTRYPOINT).")

(defvar +claude-md-ignored-directories '("/tmp/")
  "Sessions that ran below one of these are left out: tests and probes.")

(defconst +claude-md--cache-version "2"
  "Changed with `+claude-md--jq': caches of another version are made again.")

(defvar +claude-md-ignored-entrypoints '("sdk-cli")
  "Sessions started this way are left out.
\"sdk-cli\" is `claude -p' and what drives it: familiar's asks, which run
with no setting sources and so never load a CLAUDE.md, and the prompts
programs write.  agent-shell is \"sdk-ts\", the terminal \"cli\".")

(defun +claude-md--logs (&optional root)
  "The session logs, of the project in ROOT only when given: list of files.
A project's logs are in the folder of its directory and of those below it.
On another machine that is the directory at the same place below the home
there, whatever the user is called."
  (let ((slug (and root (+claude-md--slug root))) (home (+claude-md--slug "~")) out)
    (pcase-dolist (`(,machine . ,logs) +agent-logs-roots)
      (when (file-directory-p logs)
        (dolist (dir (directory-files (expand-file-name logs) t "\\`[^.]"))
          (let ((name (file-name-nondirectory dir)))
            (when machine (setq name (replace-regexp-in-string "\\`-home-[^-]+" home name t t)))
            (when (and (file-directory-p dir)
                       (or (null slug) (equal name slug) (string-prefix-p (concat slug "-") name)))
              (setq out (nconc (directory-files-recursively dir "\\.jsonl\\'") out)))))))
    out))

(defun +claude-md--cache-file (log)
  (expand-file-name (concat (secure-hash 'sha1 log) ".jsonl") +claude-md-cache-directory))

(defun +claude-md--extract (log)
  "The cache of LOG, made or made again when LOG changed.  Returns its name,
or nil when jq failed."
  (let* ((cache (+claude-md--cache-file log))
         (stamp (concat cache ".stamp"))
         (attrs (file-attributes log))
         (key (format "%s %d %s" +claude-md--cache-version (file-attribute-size attrs)
                      (format-time-string "%s" (file-attribute-modification-time attrs)))))
    (if (and (file-exists-p cache) (file-exists-p stamp)
             (equal key (with-temp-buffer (insert-file-contents stamp) (buffer-string))))
        cache
      (make-directory +claude-md-cache-directory t)
      (set-file-modes +claude-md-cache-directory #o700)
      (let ((tmp (concat cache ".tmp")))
        (if (eq 0 (call-process "jq" nil (list :file tmp) nil "-r" +claude-md--jq (+agent-logs-slim log)))
            (progn (rename-file tmp cache t)
                   (set-file-modes cache #o600)
                   (with-temp-file stamp (insert key))
                   cache)
          (ignore-errors (delete-file tmp))
          nil)))))

(defun +claude-md-read-events (files)
  "The events of the cache FILES: list of lists, as `+claude-md--jq' writes them."
  (let (out)
    (with-temp-buffer
      (dolist (f files)
        (erase-buffer)
        (let ((coding-system-for-read 'utf-8))
          (insert-file-contents f))
        (goto-char (point-min))
        (while (not (eobp))
          (when-let* ((e (ignore-errors
                           (json-parse-buffer :array-type 'list :null-object nil :false-object nil))))
            (unless (or (member (nth 7 e) +claude-md-ignored-entrypoints)
                        (seq-some (lambda (d) (string-prefix-p d (or (nth 3 e) "")))
                                  +claude-md-ignored-directories))
              ;; What a tool hung on the prompt is not what was typed.
              (when (and (equal (car e) "P") (string-match "\n*#\\+begin_context" (nth 5 e)))
                (setf (nth 5 e) (substring (nth 5 e) 0 (match-beginning 0))))
              (push e out)))
          (forward-line 1))))
    out))

(defun +claude-md-events (&optional root progress)
  "Every event of the logs, of the project in ROOT only when given.
PROGRESS is called with the number of logs read and their total."
  (let* ((logs (+claude-md--logs root)) (n 0) caches)
    (dolist (log logs)
      (when-let* ((c (+claude-md--extract log))) (push c caches))
      (when progress (funcall progress (cl-incf n) (length logs))))
    (+claude-md-read-events caches)))

;;;; What was typed

(defconst +claude-md--not-typed
  "\\`[ \t\n]*\\(<\\(command-\\|local-command\\|task-notification\\|system-reminder\\|bash-\\|user-prompt-submit\\)\\|Caveat: \\|This session is being continued\\|\\[SYSTEM NOTIFICATION\\|Base directory for this skill\\|You are an? \\)"
  "How a user entry begins that nobody typed.")

(defconst +claude-md--standing
  "\\_<\\(always\\|never\\|from now on\\|in \\(?:the \\)?future\\|every ?time\\|each time\\|whenever\\|remember \\(?:that\\|to\\|this\\)\\|\\(?:write\\|add\\|save\\|put\\) \\(?:that\\|this\\|it\\) \\(?:in\\|to\\|into\\) \\(?:your \\)?memory\\|as a rule\\|going forward\\|don't ever\\|do not ever\\|stop \\(?:doing\\|asking\\|using\\)\\|regularly\\|keep \\(?:the\\|your\\|all\\) [a-z ]\\{0,24\\}\\(?:updated\\|up to date\\|in sync\\)\\)\\_>"
  "How a sentence reads that states a rule for good.")

(defconst +claude-md--correction
  (concat "\\`[ \t\n\"']*\\(no\\|nope\\|wrong\\|stop\\|wait\\|hmm+\\)\\_>[,.! ]"
          "\\|\\_<\\(i \\(?:said\\|told you\\|asked\\|meant\\|already\\)\\|as i said\\|like i said"
          "\\|why \\(?:did\\|do\\|are\\|is\\|have\\|would\\) \\(?:you\\|it\\|this\\|that\\)"
          "\\|you \\(?:forgot\\|missed\\|ignored\\|didn't\\|did not\\|haven't\\|have not\\|should\\(?:n't\\| not\\)? have\\|were supposed\\|keep [a-z]+ing\\|still \\(?:keep\\|don't\\|do not\\|didn't\\|did not\\|haven't\\|have not\\)\\)"
          "\\|still \\(?:not\\|doesn't\\|does not\\|won't\\|isn't\\|is not\\|just\\|shows?\\|the same\\|broken\\|fails?\\|wrong\\)"
          "\\|not what i\\|that'?s not\\|this is not\\|this isn't\\|isn't working\\|is not working\\|not working"
          "\\|doesn't work\\|does not work\\|won't \\(?:work\\|let\\|switch\\|open\\|show\\)"
          "\\|did you \\(?:really\\|actually\\|even\\)\\|are you \\(?:sure\\|waiting\\|kidding\\)"
          "\\|can't you\\|couldn't you\\|why not\\|again and again\\|all the time\\|once again\\|yet again\\)\\_>")
  "How a prompt reads that corrects what the model did.")

(defun +claude-md-typed-p (event)
  "Non-nil when EVENT is a prompt somebody typed."
  (and (equal (nth 0 event) "P")
       (string-empty-p (or (nth 4 event) ""))
       (not (string-match-p +claude-md--not-typed (nth 5 event)))
       (not (string-match-p "\\`\\[Request interrupted" (nth 5 event)))))

(defun +claude-md-prompt-tags (text)
  "What TEXT (a prompt) is: a list of `correction' and `standing', or nil."
  (let ((case-fold-search t)
        (head (substring text 0 (min 1500 (length text)))))
    (delq nil (list (and (string-match-p +claude-md--correction head) 'correction)
                    (and (string-match-p +claude-md--standing head) 'standing)))))

(defconst +claude-md--addressed
  (concat "\\_<\\(you\\|your\\|please\\)\\_>"
          "\\|\\`[ \"'(-]*\\(always\\|never\\|keep\\|send\\|write\\|use\\|run\\|don't\\|do not\\|make sure"
          "\\|remember\\|stop\\|file\\|include\\|update\\|check\\|verify\\|add\\|put\\|ask\\|live\\|recheck"
          "\\|prioriti[sz]e\\|aim\\|commit\\|test\\|report\\|read\\|avoid\\|prefer\\)\\_>")
  "How a sentence reads that is said to the model: \"you\", or an order.")

(defconst +claude-md--said-of-something
  (concat "\\_<\\(almost\\|nearly\\|not\\|as\\|hardly\\|likely\\|is\\|are\\|was\\|were\\|has\\|have\\|had\\|will\\|would\\|which\\|that\\|it\\|they\\|we\\|i\\|you\\)"
          " \\(always\\|never\\|ever\\)\\_>")
  "\"Always\" and \"never\" where they describe (\"it is always in the way\",
\"as you always do\", \"most likely never used\") and order nothing.")

(defun +claude-md-standing-sentences (text)
  "The sentences of TEXT (a prompt) that state a rule for good.
A rule for the model: said to it (\"you\", \"please\", an order), with a
subject of its own (\"always do that\" has none), not a wish for a feature."
  (let ((case-fold-search t) out)
    (dolist (s (+claude-md--sentences (substring text 0 (min 2500 (length text)))))
      (let ((s (string-trim (replace-regexp-in-string "[ \t\n]+" " " s))))
        (when (and (string-match-p +claude-md--standing
                                   (replace-regexp-in-string
                                    +claude-md--said-of-something "" s))
                   ;; "Write that to your memory": the rule is in another sentence.
                   (not (string-match-p "\\_<\\(that\\|this\\|it\\) \\(in\\|to\\|into\\) \\(your \\)?memory\\_>" s))
                   (string-match-p +claude-md--addressed s)
                   (<= 5 (length (split-string s " " t)) 60)
                   (>= (length (+claude-md-keywords s)) 2))
          (push s out))))
    (nreverse out)))

;;;; Does a rule say it already?

(defun +claude-md-covers-p (keywords rule-keywords)
  "Non-nil when RULE-KEYWORDS hold enough of KEYWORDS to be about the same."
  (let ((n (length keywords)))
    (and (>= n 2)
         (>= (cl-count-if (lambda (k) (member k rule-keywords)) keywords)
             (max 2 (ceiling (* 0.5 (min n 8))))))))

(defun +claude-md-covering (text rules)
  "The rule of RULES that says what TEXT says, or nil.
RULES carry :keywords."
  (let ((keys (seq-take (+claude-md-keywords text) 8)))
    (seq-find (lambda (r) (+claude-md-covers-p keys (plist-get r :keywords))) rules)))

;;;; Phrases typed again and again

(defun +claude-md-phrases (prompts &optional min-sessions)
  "Phrases of five words or more in MIN-SESSIONS sessions (default 3).
PROMPTS is a list of (SESSION ISO TEXT).  Returns a list of
\(PHRASE SESSIONS LAST-ISO), most sessions first; a phrase inside a longer
one of the same sessions is left out."
  (let ((min (or min-sessions 3))
        (grams (make-hash-table :test #'equal))
        (tokenised nil))
    ;; Which five-word runs are in several sessions?
    (dolist (p prompts)
      (let* ((text (downcase (substring (nth 2 p) 0 (min 2000 (length (nth 2 p))))))
             ;; A line of code comment was pasted, not said.
             (text (replace-regexp-in-string "^[ \t]*\\(;;\\|//\\|#\\) .*$" "" text))
             (words (vconcat (split-string text "[^[:alnum:]'_+./=-]+" t)))
             (n (length words)))
        (push (list (nth 0 p) (nth 1 p) words) tokenised)
        (dotimes (i (max 0 (- n 4)))
          (let* ((gram (mapconcat #'identity (cl-subseq words i (+ i 5)) " "))
                 (cell (gethash gram grams)))
            (unless (member (nth 0 p) cell)
              (puthash gram (cons (nth 0 p) cell) grams))))))
    ;; Runs of such five-word runs are the phrases.
    (let ((phrases (make-hash-table :test #'equal)))
      (dolist (p tokenised)
        (let* ((words (nth 2 p)) (n (length words)) (i 0))
          (while (< i (- n 4))
            (if (< (length (gethash (mapconcat #'identity (cl-subseq words i (+ i 5)) " ") grams)) min)
                (cl-incf i)
              (let ((j i))
                (while (and (< (1+ j) (- n 4))
                            (>= (length (gethash (mapconcat #'identity (cl-subseq words (1+ j) (+ j 6)) " ")
                                                 grams))
                                min))
                  (cl-incf j))
                (let* ((phrase (mapconcat #'identity (cl-subseq words i (+ j 5)) " "))
                       (cell (gethash phrase phrases)))
                  (puthash phrase
                           (list (cl-adjoin (nth 0 p) (car cell) :test #'equal)
                                 (if (and (cadr cell) (string> (cadr cell) (nth 1 p))) (cadr cell) (nth 1 p)))
                           phrases))
                (setq i (+ j 5)))))))
      (let (out)
        (maphash (lambda (phrase cell)
                   (when (and (>= (length (car cell)) min)
                              ;; Not only small words.
                              (>= (length (+claude-md-keywords phrase)) 2))
                     (push (list phrase (length (car cell)) (cadr cell)) out)))
                 phrases)
        (setq out (sort out (lambda (a b) (or (> (nth 1 a) (nth 1 b))
                                              (and (= (nth 1 a) (nth 1 b))
                                                   (> (length (nth 0 a)) (length (nth 0 b))))))))
        ;; A phrase inside a longer one that is as frequent says nothing new.
        (seq-remove (lambda (p)
                      (seq-some (lambda (q)
                                  (and (not (eq p q))
                                       (>= (nth 1 q) (nth 1 p))
                                       (> (length (nth 0 q)) (length (nth 0 p)))
                                       (string-search (nth 0 p) (nth 0 q))))
                                out))
                    out)))))

;;;; The analysis

(defun +claude-md--week (iso)
  "The Monday of ISO's week, as \"YYYY-MM-DD\"."
  (let* ((time (date-to-time (concat (substring iso 0 10) "T12:00:00Z")))
         (dow (mod (+ 6 (decoded-time-weekday (decode-time time t))) 7)))
    (format-time-string "%F" (time-subtract time (* 86400 dow)) t)))

(defun +claude-md-trend (values)
  "The straight line through VALUES (a list of numbers): (SLOPE . INTERCEPT),
least squares over their positions 0, 1, 2 …; nil for fewer than three."
  (let ((n (length values)))
    (when (>= n 3)
      (let* ((xs (number-sequence 0 (1- n)))
             (mx (/ (apply #'+ xs) (float n)))
             (my (/ (apply #'+ values) (float n)))
             (sxx (apply #'+ (mapcar (lambda (x) (expt (- x mx) 2)) xs)))
             (sxy (apply #'+ (cl-mapcar (lambda (x y) (* (- x mx) (- y my))) xs values)))
             (slope (if (zerop sxx) 0.0 (/ sxy sxx))))
        (cons slope (- my (* slope mx)))))))

(defun +claude-md--rule-evidence (rules events now)
  "Fill RULES (plists, changed in place) with what EVENTS say about each.
Adds :sessions (in how many sessions the subject came up), :last-seen (ISO),
:checks, a list of (WHAT BEFORE SINCE LAST-ISO EXAMPLE DAYS) per forbidden
command or custom check (DAYS: an alist of day and count), and :used, a
list of (SPAN COUNT LAST-ISO RUNNABLE) per command asked for (RUNNABLE: its
program is on this machine).  NOW is the time of the analysis."
  (ignore now)
  ;; One pass over the sessions for the subjects: which stems does each hold?
  (let* ((stems (make-hash-table :test #'equal))
         (session-stems (make-hash-table :test #'equal))
         (session-last (make-hash-table :test #'equal)))
    (dolist (r rules)
      (dolist (k (plist-get r :keywords)) (puthash k t stems)))
    (dolist (e events)
      (when (or (+claude-md-typed-p e) (equal (nth 0 e) "T"))
        (let* ((session (nth 2 e))
               (set (or (gethash session session-stems)
                        (puthash session (make-hash-table :test #'equal) session-stems)))
               (text (nth 5 e)) (start 0))
          (when (string> (nth 1 e) (gethash session session-last ""))
            (puthash session (nth 1 e) session-last))
          (while (string-match "[[:alpha:]][[:alnum:]_+-]\\{3,\\}" text start)
            (setq start (match-end 0))
            (let ((stem (+claude-md--stem (match-string 0 text))))
              (when (gethash stem stems) (puthash stem t set)))))))
    (let ((total (max 1 (hash-table-count session-stems)))
          (frequency (make-hash-table :test #'equal)))
      ;; A stem in most sessions says nothing about any rule.
      (maphash (lambda (_s set) (maphash (lambda (k _) (cl-incf (gethash k frequency 0))) set))
               session-stems)
      (dolist (r rules)
        (let* ((keys (seq-filter (lambda (k) (< (gethash k frequency 0) (* 0.6 total)))
                                 (plist-get r :keywords)))
               (keys (seq-take (sort (copy-sequence keys)
                                     (lambda (a b) (< (gethash a frequency 0) (gethash b frequency 0))))
                               6))
               ;; Two of its words in a session, three when it has many.
               (need (if (>= (length keys) 5) 3 (min 2 (length keys))))
               (count 0) (last ""))
          (when keys
            (maphash (lambda (session set)
                       (when (>= (cl-count-if (lambda (k) (gethash k set)) keys) need)
                         (cl-incf count)
                         (when (string> (gethash session session-last "") last)
                           (setq last (gethash session session-last "")))))
                     session-stems))
          (plist-put r :sessions count)
          (plist-put r :last-seen (and (not (string-empty-p last)) last))))))
  ;; Commands: one pass over what was run.
  (let (checks)
    (dolist (r rules)
      (let ((birth (and (plist-get r :birth) (+claude-md--iso (plist-get r :birth)))))
        (dolist (span (plist-get r :forbidden))
          (push (list r 'forbidden span "\\`Bash\\'" (+claude-md--command-regexp span) birth 0 0 nil nil nil) checks))
        (dolist (span (plist-get r :asked))
          (push (list r 'asked span "\\`\\(Bash\\|mcp__.*\\)\\'" (+claude-md--command-regexp span) birth 0 0 nil nil nil) checks))
        (dolist (c +claude-md-checks)
          (when (let ((case-fold-search t)) (string-match-p (car c) (plist-get r :text)))
            (push (list r 'forbidden (plist-get (cdr c) :what) (plist-get (cdr c) :tool)
                        (plist-get (cdr c) :match) birth 0 0 nil nil nil)
                  checks)))))
    (when checks
      (dolist (e events)
        (when (equal (nth 0 e) "T")
          (let* ((name (nth 4 e))
                 (raw (nth 5 e))
                 (bare (and (equal name "Bash") (+claude-md--strip-quoted raw)))
                 (case-fold-search nil))
            (dolist (c checks)
              (when (and (string-match-p (nth 3 c) name)
                         (or (string-match-p (nth 4 c) (or bare raw))
                             ;; An MCP tool asked for by its short name.
                             (and (eq (nth 1 c) 'asked) (not bare)
                                  (string-suffix-p (concat "__" (nth 2 c)) name))))
                (if (and (nth 5 c) (string< (nth 1 e) (nth 5 c)))
                    (cl-incf (nth 6 c))
                  (cl-incf (nth 7 c)))
                (when (eq (nth 1 c) 'forbidden)
                  (let ((cell (assoc (substring (nth 1 e) 0 10) (nth 10 c))))
                    (if cell (cl-incf (cdr cell))
                      (setf (nth 10 c) (cons (cons (substring (nth 1 e) 0 10) 1) (nth 10 c))))))
                (when (or (null (nth 8 c)) (string> (nth 1 e) (nth 8 c)))
                  (setf (nth 8 c) (nth 1 e))
                  (setf (nth 9 c) (truncate-string-to-width
                                   (replace-regexp-in-string "[ \t\n]+" " " raw) 100 nil nil "…")))))))))
    (dolist (c checks)
      (let ((r (car c)))
        (if (eq (nth 1 c) 'forbidden)
            (plist-put r :checks (cons (list (nth 2 c) (nth 6 c) (nth 7 c) (nth 8 c) (nth 9 c)
                                             (sort (nth 10 c) (lambda (a b) (string< (car a) (car b)))))
                                       (plist-get r :checks)))
          (plist-put r :used (cons (list (nth 2 c) (+ (nth 6 c) (nth 7 c)) (nth 8 c)
                                         (+claude-md--runnable-p (nth 2 c)))
                                   (plist-get r :used)))))))
  rules)

(defun +claude-md--stale-spans (rule root)
  "The spans of RULE that name a file which is not there (ROOT: the project)."
  (let (out)
    (dolist (span (plist-get rule :spans))
      (when (and (string-match-p "\\`\\(~\\|\\.\\.?\\)?/?[[:alnum:]_.+@-]+/[[:alnum:]_./+@-]*\\'" span)
                 (not (string-match-p "[<>*{}$]\\|\\`[a-z]+://\\|\\`[A-Z]" span))
                 (not (string-match-p "\\`[0-9]+/[0-9]+" span)))
        (let ((path (if (string-match-p "\\`[~/]" span)
                        (expand-file-name span)
                      (expand-file-name span root))))
          (unless (or (file-exists-p path)
                      ;; Relative to the home, as the global file writes them.
                      (file-exists-p (expand-file-name span "~"))
                      (file-exists-p (expand-file-name span (expand-file-name "home/doom" root))))
            (push span out)))))
    (nreverse out)))

(defun +claude-md--duplicates (rules others)
  "Pairs of rules that say the same: list of (RULE OTHER FILE).
Among RULES themselves (FILE nil) and against OTHERS, a list of (FILE . RULES)."
  (let (out)
    (cl-flet ((same (a b)
                (let ((ka (plist-get a :keywords)) (kb (plist-get b :keywords)))
                  (and (>= (length ka) 4) (>= (length kb) 4)
                       (>= (/ (float (length (seq-intersection ka kb)))
                              (length (seq-union ka kb)))
                           0.6)))))
      (cl-loop for (a . rest) on rules
               do (dolist (b rest) (when (same a b) (push (list a b nil) out))))
      (dolist (other others)
        (dolist (a rules)
          (when-let* ((b (seq-find (lambda (b) (same a b)) (cdr other))))
            (push (list a b (car other)) out)))))
    (nreverse out)))

(defun +claude-md--group-standing (standing)
  "STANDING (plists with :text, :time, :session) with repeats made one.
Each gets :count and :sessions; said most often first, then newest."
  (let ((table (make-hash-table :test #'equal)) out)
    (dolist (s standing)
      (let* ((key (downcase (replace-regexp-in-string "[^[:alnum:]]+" " " (plist-get s :text))))
             (cell (gethash key table)))
        (if (null cell)
            (puthash key (list s 1 (list (plist-get s :session))) table)
          (cl-incf (nth 1 cell))
          (cl-pushnew (plist-get s :session) (nth 2 cell) :test #'equal)
          (when (string> (plist-get s :time) (plist-get (car cell) :time))
            (setcar cell s)))))
    (maphash (lambda (_k cell)
               (push (append (car cell) (list :count (nth 1 cell) :sessions (length (nth 2 cell)))) out))
             table)
    (sort out (lambda (a b)
                (or (> (plist-get a :sessions) (plist-get b :sessions))
                    (and (= (plist-get a :sessions) (plist-get b :sessions))
                         (string> (plist-get a :time) (plist-get b :time))))))))

(defun +claude-md-score (result)
  "RESULT's five marks and their mean: a plist of numbers from 0 to 100.
:adherence (rules with a check that were not broken in 30 days), :coverage
\(what you told the model for good that a rule says), :relevance (rules
whose subject came up), :clarity (no vague words, no shouting, short
enough), :economy (the file's size against the recommended one, see
`+claude-md-load': full marks up to the limit, none at twice the limit)."
  (let* ((rules (plist-get result :rules))
         (now (plist-get result :generated))
         (month-ago (+claude-md--iso (- now (* 30 86400))))
         (checked (seq-filter (lambda (r) (plist-get r :checks)) rules))
         (broken (seq-filter (lambda (r)
                               (seq-some (lambda (c) (and (> (nth 2 c) 0) (nth 3 c) (string> (nth 3 c) month-ago)))
                                         (plist-get r :checks)))
                             checked))
         (standing (plist-get result :standing))
         (covered (seq-filter (lambda (s) (plist-get s :covered)) standing))
         (quiet-since (+claude-md--iso (- now (* +claude-md-quiet-days 86400))))
         (acting (seq-remove (lambda (r) (eq (plist-get r :kind) 'fact)) rules))
         (alive (seq-filter (lambda (r) (and (plist-get r :last-seen)
                                             (string> (plist-get r :last-seen) quiet-since)))
                            acting))
         (unclear (seq-filter (lambda (r) (or (> (plist-get r :vague) 0) (> (plist-get r :emphasis) 0)
                                              (> (plist-get r :words) 70)))
                              rules))
         (marks (list :adherence (if checked (* 100.0 (- 1 (/ (float (length broken)) (length checked)))) 100.0)
                      :coverage (if standing (* 100.0 (/ (float (length covered)) (length standing))) 100.0)
                      :relevance (if acting (* 100.0 (/ (float (length alive)) (length acting))) 100.0)
                      :clarity (if rules (* 100.0 (- 1 (/ (float (length unclear)) (length rules)))) 100.0)
                      :economy (max 0.0 (min 100.0 (* 100.0 (- 2 (+claude-md-load result))))))))
    (append marks
            (list :total (/ (+ (plist-get marks :adherence) (plist-get marks :coverage)
                               (plist-get marks :relevance) (plist-get marks :clarity)
                               (plist-get marks :economy))
                            5.0)))))

(defun +claude-md-analyse (file text root events &optional now)
  "What EVENTS say about the instruction file FILE with the content TEXT.
ROOT is the project the sessions ran in, or nil for all of them; NOW the
time of the analysis.  Returns the plist `+claude-md/analytics' draws."
  (let* ((now (or now (float-time)))
         (rules (+claude-md-parse text))
         (births (+claude-md-births file))
         (chain (and root (+claude-md-chain root)))
         (typed (seq-filter #'+claude-md-typed-p events))
         (sessions (make-hash-table :test #'equal))
         (weeks (make-hash-table :test #'equal))
         (tools (make-hash-table :test #'equal))
         (models (make-hash-table :test #'equal))
         (first nil) (last nil) (calls 0)
         corrections standing)
    (dolist (r rules)
      (plist-put r :keywords (+claude-md-keywords (plist-get r :text)))
      (plist-put r :birth (gethash (string-trim (car (split-string (plist-get r :raw) "\n"))) births))
      (plist-put r :stale (+claude-md--stale-spans r (or root default-directory))))
    (+claude-md--rule-evidence rules events now)
    ;; The other files of the chain, for "is it said anywhere?".
    (let* ((others (delq nil
                         (mapcar (lambda (c)
                                   (unless (or (equal (expand-file-name (nth 1 c)) (expand-file-name file))
                                               (equal (nth 0 c) "memory index"))
                                     (cons (nth 1 c)
                                           (mapcar (lambda (r)
                                                     (plist-put r :keywords (+claude-md-keywords (plist-get r :text))))
                                                   (+claude-md-parse
                                                    (with-temp-buffer (insert-file-contents (nth 1 c))
                                                                      (buffer-string)))))))
                                 chain)))
           (all-rules (append rules (apply #'append (mapcar #'cdr others)))))
      (cl-flet ((week (iso) (let ((day (substring iso 0 10)))
                              (or (gethash day weeks) (puthash day (list 0 0 0 0 0) weeks)))))
        (dolist (e events)
          (let ((iso (nth 1 e)))
            (when (stringp iso)
              (when (or (null first) (string< iso first)) (setq first iso))
              (when (or (null last) (string> iso last)) (setq last iso))
              (pcase (nth 0 e)
                ("T" (cl-incf calls)
                 (cl-incf (gethash (nth 4 e) tools 0))
                 (unless (string-empty-p (or (nth 6 e) "")) (cl-incf (gethash (nth 6 e) models 0))))
                ("E" (when (string-match-p "doesn't want to proceed\\|was rejected\\|user denied\\|declined"
                                           (nth 5 e))
                       (cl-incf (nth 4 (week iso)))))
                ("P" (cond
                      ((string-match-p "\\`\\[Request interrupted" (nth 5 e))
                       (cl-incf (nth 3 (week iso))))
                      ((+claude-md-typed-p e)
                       (puthash (nth 2 e) t sessions)
                       (cl-incf (nth 0 (week iso)))
                       (let ((tags (+claude-md-prompt-tags (nth 5 e))))
                         (when (memq 'correction tags)
                           (cl-incf (nth 1 (week iso)))
                           (let ((rule (+claude-md-covering (nth 5 e) all-rules)))
                             (push (list :time iso :session (nth 2 e)
                                         :text (truncate-string-to-width
                                                (replace-regexp-in-string "[ \t\n]+" " " (nth 5 e)) 400 nil nil "…")
                                         :covered (and rule (plist-get rule :line)))
                                   corrections)))
                         (when (memq 'standing tags)
                           (cl-incf (nth 2 (week iso)))
                           (dolist (s (+claude-md-standing-sentences (nth 5 e)))
                             (let ((rule (+claude-md-covering s all-rules)))
                               (push (list :time iso :session (nth 2 e) :text s
                                           :covered (and rule (plist-get rule :line))
                                           :covered-text (and rule (plist-get rule :text)))
                                     standing))))))))))))
        (let* ((phrases (+claude-md-phrases
                         (mapcar (lambda (e) (list (nth 2 e) (nth 1 e) (nth 5 e))) typed)))
               (phrases (mapcar (lambda (p)
                                  (let ((rule (+claude-md-covering (nth 0 p) all-rules)))
                                    (list :phrase (nth 0 p) :sessions (nth 1 p) :last (nth 2 p)
                                          :covered (and rule (plist-get rule :line)))))
                                (seq-take phrases 40)))
               (week-list (let (out)
                            (maphash (lambda (k v) (when (= (length k) 10) (push (cons k v) out))) weeks)
                            (sort out (lambda (a b) (string< (car a) (car b))))))
               (alist (lambda (table)
                        (let (out) (maphash (lambda (k v) (push (cons k v) out)) table)
                             (sort out (lambda (a b) (> (cdr a) (cdr b)))))))
               (result
                (list :file file :root root :generated now
                      :tokens (+claude-md-tokens text)
                      :chars (length text)
                      :lines (+claude-md-line-count text)
                      :rules rules
                      :sections (+claude-md-sections rules)
                      :chain chain
                      :growth (+claude-md-growth file)
                      :duplicates (mapcar (lambda (d) (list (plist-get (nth 0 d) :line)
                                                            (plist-get (nth 1 d) :line) (nth 2 d)))
                                          (+claude-md--duplicates rules others))
                      :prompts (length typed)
                      :sessions (hash-table-count sessions)
                      :calls calls
                      :first first :last last
                      :days week-list
                      :tools (seq-take (funcall alist tools) 12)
                      :models (funcall alist models)
                      :corrections (seq-take (sort corrections
                                                   (lambda (a b) (string> (plist-get a :time) (plist-get b :time))))
                                             80)
                      :corrections-total (length corrections)
                      :standing (seq-take (+claude-md--group-standing standing) 80)
                      :phrases phrases)))
          (plist-put result :score (+claude-md-score result))
          result)))))

;;;; What to change, most worth it first

(defun +claude-md--calm (text)
  "TEXT without its shouting: NEVER as never, no rows of exclamation marks."
  (let ((case-fold-search nil))
    (replace-regexp-in-string
     "!!+" "."
     (replace-regexp-in-string
      "\\_<\\(NEVER\\|ALWAYS\\|MUST\\|IMPORTANT\\|CRITICAL\\|WARNING\\|MANDATORY\\|ABSOLUTELY\\|STRICTLY\\|DO NOT\\|ONLY\\|EVERY\\|ANY\\|ALL\\|STOP\\|NOT\\)\\_>"
      (lambda (m) (downcase m)) text t t)
     t t)))

(defun +claude-md--best-section (text rules)
  "The rule of RULES after which TEXT fits best, or nil for the end.
The last rule of the section whose rules share most words with TEXT."
  (let ((keys (+claude-md-keywords text)) (scores nil))
    (dolist (r rules)
      (let ((n (length (seq-intersection keys (plist-get r :keywords))))
            (cell (assoc (plist-get r :section) scores)))
        (if cell (progn (cl-incf (cadr cell) n) (setf (nth 2 cell) r))
          (push (list (plist-get r :section) n r) scores))))
    (let ((best (car (sort scores (lambda (a b) (> (cadr a) (cadr b)))))))
      (and best (>= (cadr best) 2) (nth 2 best)))))

(defun +claude-md-suggestions (result)
  "What RESULT's figures say should change, most worth it first.
Each a plist: :id (stays the same from run to run), :impact (0 to 100),
:title, :why (lines of evidence), :line (the rule's, if about one), :op
\(`add', `replace', `delete' or nil: yours to word), :old (the text as it
stands in the file) and :new, :after (for `add': the text it goes after,
nil: the end)."
  (let* ((rules (plist-get result :rules))
         (now (plist-get result :generated))
         (recent (+claude-md--iso (- now (* 14 86400))))
         (quiet (+claude-md--iso (- now (* +claude-md-quiet-days 86400))))
         out)
    (cl-flet ((add (kind key impact title why &rest more)
                (push (append (list :id (substring (secure-hash 'sha1 (format "%s %s" kind key)) 0 12)
                                    :kind kind :impact (max 1 (min 100 (round impact)))
                                    :title title :why why :source 'computed)
                              more)
                      out))
              (day (iso) (if iso (substring iso 0 10) "never")))
      ;; What you keep saying and no file says.
      (dolist (s (plist-get result :standing))
        (let ((text (plist-get s :text)))
          (if (not (plist-get s :covered))
              (let ((after (+claude-md--best-section text rules)))
                (add 'say text
                     (+ 38 (* 14 (plist-get s :sessions)) (* 4 (plist-get s :count))
                        (if (string> (plist-get s :time) recent) 8 0))
                     (format "Add what you told the model in %d session%s"
                             (plist-get s :sessions) (if (= 1 (plist-get s :sessions)) "" "s"))
                     (list (format "“%s”" text)
                           (format "said %d time%s, last on %s; no file of the chain says it"
                                   (plist-get s :count) (if (= 1 (plist-get s :count)) "" "s")
                                   (day (plist-get s :time))))
                     :op 'add
                     :new (concat "- " (replace-regexp-in-string
                                        "\\`[Pp]lease,? +\\([a-z]\\)" (lambda (m) (upcase (match-string 1 m)))
                                        text))
                     :after (and after (plist-get after :raw))))
            ;; Said again although a rule says it: the rule does not work.
            (when-let* ((rule (seq-find (lambda (r) (eql (plist-get r :line) (plist-get s :covered))) rules))
                        (birth (plist-get rule :birth))
                        ((string> (plist-get s :time) (+claude-md--iso (+ birth 3600)))))
              (add 'again text 62
                   (format "Line %d did not hold: you said it again after it was written"
                           (plist-get rule :line))
                   (list (format "“%s” (%s)" text (day (plist-get s :time)))
                         (format "the rule: %s" (truncate-string-to-width (plist-get rule :text) 110 nil nil "…"))
                         "sharpen its wording, move it up, or make it a hook")
                   :line (plist-get rule :line))))))
      (dolist (p (plist-get result :phrases))
        (when (and (not (plist-get p :covered))
                   ;; Only what reads like an order; the rest is in the table.
                   (let ((case-fold-search t))
                     (or (string-match-p +claude-md--standing (plist-get p :phrase))
                         (string-match-p +claude-md--addressed (plist-get p :phrase)))))
          (add 'phrase (plist-get p :phrase) (+ 24 (* 9 (plist-get p :sessions)))
               (format "A phrase you typed in %d sessions is in no file" (plist-get p :sessions))
               (list (format "“%s”" (plist-get p :phrase))
                     (format "last on %s; if it is an instruction, it wants a rule" (day (plist-get p :last)))))))
      (dolist (r rules)
        (let ((line (plist-get r :line)))
          ;; A rule the model broke.
          (dolist (c (plist-get r :checks))
            (when (> (nth 2 c) 0)
              (add 'broken (format "%d %s" line (nth 0 c)) (+ 68 (min 30 (* 4 (nth 2 c))))
                   (format "Line %d was broken %d time%s since it was written" line (nth 2 c)
                           (if (= 1 (nth 2 c)) "" "s"))
                   (list (format "%s: %d before the rule, %d since, last on %s"
                                 (nth 0 c) (nth 1 c) (nth 2 c) (day (nth 3 c)))
                         (format "last: %s" (or (nth 4 c) ""))
                         "a rule that keeps being broken wants a hook that refuses the call")
                   :line line)))
          (dolist (u (plist-get r :used))
            (when (and (zerop (nth 1 u)) (not (nth 3 u))
                       (string-match-p "\\`[a-z][a-z0-9_.+-]+ " (nth 0 u)))
              (add 'missing (format "%d %s" line (nth 0 u)) 42
                   (format "Line %d names a program that is not on this machine" line)
                   (list (format "`%s`: never run in the logs, and not found" (nth 0 u)))
                   :line line)))
          (when (plist-get r :stale)
            (add 'stale (format "%d %s" line (plist-get r :stale)) 46
                 (format "Line %d names %s that %s not there" line
                         (if (cdr (plist-get r :stale)) "files" "a file")
                         (if (cdr (plist-get r :stale)) "are" "is"))
                 (list (mapconcat (lambda (s) (format "`%s`" s)) (plist-get r :stale) ", "))
                 :line line))
          (when (> (plist-get r :emphasis) 0)
            (let ((calm (+claude-md--calm (plist-get r :raw))))
              (unless (equal calm (plist-get r :raw))
                (add 'loud (format "%d" line) (+ 16 (* 3 (plist-get r :emphasis)))
                     (format "Line %d shouts" line)
                     (list "capitals and exclamation marks make recent models overdo a rule; a calm sentence is followed as well")
                     :line line :op 'replace :old (plist-get r :raw) :new calm))))
          (when (> (plist-get r :vague) 0)
            (add 'vague (format "%d" line) 15
                 (format "Line %d uses words that name no behaviour" line)
                 (list (let ((case-fold-search t) (start 0) words (text (plist-get r :text)))
                         (while (string-match +claude-md--vague text start)
                           (cl-pushnew (downcase (match-string 0 text)) words :test #'equal)
                           (setq start (match-end 0)))
                         (format "%s: say what to do instead" (mapconcat #'identity (nreverse words) ", "))))
                 :line line))
          (when (> (plist-get r :words) 70)
            (add 'long (format "%d" line) 14
                 (format "Line %d is %d words long" line (plist-get r :words))
                 (list "one rule, one sentence or two: split it or cut it")
                 :line line))
          ;; A rule about something that never comes up.
          (when (and (not (eq (plist-get r :kind) 'fact))
                     (plist-get r :birth)
                     (string< (+claude-md--iso (plist-get r :birth)) quiet)
                     (or (null (plist-get r :last-seen)) (string< (plist-get r :last-seen) quiet))
                     (not (plist-get r :checks)))
            (add 'quiet (format "%d" line) (+ 22 (min 20 (/ (plist-get r :tokens) 10)))
                 (format "Line %d: its subject did not come up in %d days" line +claude-md-quiet-days)
                 (list (format "last seen %s; %d tokens in every request" (day (plist-get r :last-seen))
                               (plist-get r :tokens))
                       "cut it, or move it to a rule file that loads only where it applies")
                 :line line :op 'delete :old (plist-get r :raw)))))
      (dolist (d (plist-get result :duplicates))
        (when-let* ((rule (seq-find (lambda (r) (eql (plist-get r :line) (nth 0 d))) rules)))
          (add 'double (format "%d %d %s" (nth 0 d) (nth 1 d) (nth 2 d)) 34
               (format "Line %d says what %s says" (nth 0 d)
                       (if (nth 2 d) (format "%s, line %d," (abbreviate-file-name (nth 2 d)) (nth 1 d))
                         (format "line %d" (nth 1 d))))
               (list "said twice is sent twice with every request; the two will drift apart")
               :line (nth 0 d) :op 'delete :old (plist-get rule :raw))))
      (let ((load (+claude-md-load result))
            (lines (or (plist-get result :lines) 0)))
        (when (> load 1.0)
          (add 'heavy "budget" (+ 30 (min 40 (round (* 40 (- load 1.0)))))
               (if (> lines +claude-md-line-budget)
                   (format "The file has %d lines, over the %d Claude Code recommends"
                           lines +claude-md-line-budget)
                 (format "The file is past the %d characters at which Claude Code warns"
                         +claude-md-char-limit))
               (list "it is sent with every request of every session, and a long file is followed less well"
                     "the quiet lines above are the first to go; what is about one part of the project can move to a rule file for that part (.claude/rules)")))))
    (sort out (lambda (a b) (> (plist-get a :impact) (plist-get b :impact))))))

;;;; The batch entry

(defun +claude-md-data-batch ()
  "Analyse as the command line says and print the result to a file.
Called as: emacs --batch -l +claude-md-data.el -f +claude-md-data-batch
FILE TEXT-FILE ROOT-OR-EMPTY OUT.  TEXT-FILE holds the content to analyse
\(the buffer's, which may differ from FILE's on disk)."
  (pcase-let ((`(,file ,text-file ,root ,out) command-line-args-left))
    (setq command-line-args-left nil)
    (let* ((root (and (not (string-empty-p root)) root))
           (text (with-temp-buffer (insert-file-contents text-file) (buffer-string)))
           (events (+claude-md-events
                    root (lambda (n total)
                           (when (zerop (% n 10)) (message "logs %d/%d" n total)))))
           (result (+claude-md-analyse file text root events))
           (print-length nil) (print-level nil))
      (with-temp-file out
        (set-buffer-file-coding-system 'utf-8)
        (prin1 result (current-buffer)))
      (set-file-modes out #o600))))

(provide '+claude-md-data)
;;; +claude-md-data.el ends here
