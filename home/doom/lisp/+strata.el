;;; lisp/+strata.el --- Doom integration for strata (lisp/strata/) -*- lexical-binding: t; -*-
;;
;; strata writes down every edit of every document with its author and time
;; (lisp/strata/strata-record.el), shows who changed what, and takes back what
;; one doesn't want while the rest stays (lisp/strata/strata.el).
;;
;; The record holds the text of notes and code.  It stays on this machine,
;; outside every repository, readable by its owner: ~/.local/state/strata.
;;
;;   SPC U                      who changed what here; u takes it back
;;                              (C-u: in all documents)
;;                              T there: the same as a timeline, drawn
;;   M-x strata-timeline        you and the agents side by side along the time
;;   the end of a line          who wrote it, when and why, where the cursor
;;                              rests; a click or SPC g A: its whole story
;;   SPC g a                    that off and on; SPC u SPC g a: beside every line
;;   M-x strata-record-mode     off and on again
;;   M-x strata-record-status   what is recorded, and what it costs
;;   M-x +strata/check          is the record right?  plays all of it back
;;   M-x strata-forget          remove a text (the region, a password) from
;;                              the record and from every version
;;   M-x strata-info            the manual (strata/doc/strata.org)
;;
;;; Code:

(add-to-list 'load-path
             (expand-file-name "strata" (file-name-directory (or load-file-name buffer-file-name))))

(autoload 'strata "strata" nil t)
(autoload 'strata-info "strata" nil t)
(autoload 'strata-commit "strata-commit" nil t)
(autoload 'strata-versions "strata" nil t)
(autoload 'strata-forget "strata-forget" nil t)
(autoload 'strata-watch-mode "strata-forget" nil t)
(autoload 'strata-backend-save "strata-backend" nil t)
(autoload 'strata-backend-status "strata-backend" nil t)
(autoload 'strata-record-mode "strata-record" nil t)
(autoload 'strata-record-status "strata-record" nil t)

(defvar byte-compile-warnings)
(defvar strata-author-functions)
(defvar strata-program-authors)
(defvar strata-file-authors)
(defvar strata-directory)
(defvar strata-record-mode)
(defvar strata-forget-announce-function)
(declare-function strata-watch-mode "strata-forget")
(declare-function nerd-icons-mdicon "ext:nerd-icons")
(defvar familiar-footprint--actor)
(defvar familiar-mcp-rpc--call)
(declare-function strata-record-mode "strata-record")
(declare-function strata-refresh "strata")
(declare-function familiar-mcp-rpc-call-conn "familiar-mcp-rpc")
(declare-function familiar-mcp-rpc-conn-hello "familiar-mcp-rpc")
(declare-function familiar-mcp-rpc-call-tool "familiar-mcp-rpc")
(declare-function familiar-mcp-rpc-call-started "familiar-mcp-rpc")
(declare-function familiar-mcp-rpc-agent-id "familiar-mcp-rpc")

(defvar +strata--transcripts (make-hash-table :test 'equal) "Session to its transcript.")
(defvar +strata--claude nil "The last call asked about: (CALL . PLIST).")

(defun +strata--last-model (transcript)
  "The model that answered last in TRANSCRIPT, Claude Code's file of a session.
Only its end is read: such a file may have hundreds of megabytes."
  (when-let* ((size (file-attribute-size (file-attributes transcript))))
    (cl-loop for length in '(65536 1048576) thereis
             (with-temp-buffer
               (set-buffer-multibyte nil)
               (insert-file-contents-literally transcript nil (max 0 (- size length)) size)
               (goto-char (point-max))
               ;; Quoted in a text the quotation marks have backslashes.
               (and (re-search-backward "\"model\":\"\\([a-z][^\"\\]*\\)\"" nil t)
                    (match-string 1))))))

(defun +strata--claude-of (pid)
  "What Claude Code notes about its process PID: a plist, or nil.
:model is exact, as it stands in the transcript: the names one chooses by
(\"opus\", \"default\") mean something else after an upgrade."
  (let* ((home (or (getenv "CLAUDE_CONFIG_DIR") "~/.claude"))
         (file (expand-file-name (format "sessions/%s.json" pid) home)))
    (when (file-readable-p file)
      (let* ((data (with-temp-buffer (insert-file-contents file)
                                     (json-parse-buffer :object-type 'alist)))
             (session (alist-get 'sessionId data))
             (transcript (or (gethash session +strata--transcripts)
                             (when-let* ((file (car (file-expand-wildcards
                                                     (expand-file-name (format "projects/*/%s.jsonl" session) home)))))
                               (puthash session file +strata--transcripts))))
             (model (and transcript (+strata--last-model transcript))))
        (append (and model (list :model model))
                (and (alist-get 'version data) (list :version (alist-get 'version data)))
                (and session (list :session session)))))))

(defun +strata--claude (call)
  "What is known of the Claude Code that made CALL; asked once for each."
  (unless (eq call (car +strata--claude))
    (setq +strata--claude
          (cons call (when-let* ((pid (alist-get 'pid (familiar-mcp-rpc-conn-hello
                                                       (familiar-mcp-rpc-call-conn call)))))
                       (ignore-errors (+strata--claude-of pid))))))
  (cdr +strata--claude))

(defun +strata--conversation ()
  "Who writes the answers in a conversation with familiar."
  (let ((model (or (bound-and-true-p familiar-ask--last-model) (bound-and-true-p gptel-model))))
    (append '(:author agent :name "familiar") (and model (list :model (format "%s" model))))))

(defun +strata-agent ()
  "Who of familiar's agents is changing the buffer, for `strata-author-functions'."
  (when-let* ((name (bound-and-true-p familiar-footprint--actor)))
    (let ((call (bound-and-true-p familiar-mcp-rpc--call)))
      (append (list :author 'agent :name (format "%s" name))
              (if call (+strata--claude call) (cddddr (+strata--conversation)))
              (when call
                (list :id (familiar-mcp-rpc-agent-id (familiar-mcp-rpc-call-conn call))
                      ;; When the call began tells one call from the next.
                      :call (truncate (* 1000 (familiar-mcp-rpc-call-started call)))
                      :command (let ((tool (familiar-mcp-rpc-call-tool call)))
                                 (format "%s" (if (consp tool) (plist-get tool :name) tool)))))))))

(defun +strata-compile ()
  "Compile strata in memory: it runs at every key typed.
Doom loads these files as source, which is three times as slow here."
  (require 'bytecomp)                   ; else its variable is a lexical one here
  (let ((byte-compile-warnings nil) (inhibit-message t))
    (mapatoms
     (lambda (symbol)
       (when (and (string-prefix-p "strata-" (symbol-name symbol))
                  (interpreted-function-p (symbol-function symbol)))
         (byte-compile symbol))))))

(defvar +strata--dropped-times nil "When lists of functions were put back lately.")

(defun +strata-put-back (variable buffer functions)
  "Put FUNCTIONS back into VARIABLE, BUFFER's own or everybody's.
Emacs drops all of them when one fails; font-lock, the footprint of agents
and others then stand still.  The one that failed is back as well: after
three times within a minute the rest stays out, and you are told."
  (let ((now (float-time)))
    (setq +strata--dropped-times
          (cons now (seq-filter (lambda (time) (< (- now time) 60)) +strata--dropped-times)))
    (if (length> +strata--dropped-times 3)
        (when (length= +strata--dropped-times 4)
          (message "A function in `%s' keeps failing; see `strata-hooks-dropped'" variable))
      (if (null buffer)
          (let ((now-in (default-toplevel-value variable)))
            (set-default-toplevel-value
             variable (append functions (seq-difference now-in functions))))
        (with-current-buffer buffer
          (set (make-local-variable variable) functions))))))

(defun +strata-start ()
  "Record, in the Emacs that is used: the daemon, not one started for a test."
  (require 'strata-record)
  (add-hook 'strata-author-functions #'+strata-agent)
  (add-hook 'strata-hooks-dropped-functions #'+strata-put-back)
  ;; Answers stream into a conversation from timers and process output.
  (setq strata-program-authors
        '(("\\`familiar-\\(ask\\|document\\|acp\\|agent\\)-" . +strata--conversation)
          ;; A word looked up is entered once the dictionary has answered.
          ("\\`\\+vocab-" :author program :name "vocabulary"))
        strata-file-authors '(("/familiar-ask/[^/]*\\.org\\'" . +strata--conversation)))
  (+strata-compile)
  (strata-record-mode 1)
  (require 'strata-backend)
  (add-hook 'strata-backend-roots-functions #'+strata-agent-directories)
  (strata-backend-mode 1)
  (strata-blame-mode 1)
  (setq strata-forget-announce-function #'+strata-secret-found)
  (strata-watch-mode 1))

(defun +strata-secret-found (where)
  "Tell that something like a password was written; WHERE says in which file."
  (start-process "strata-notify" nil "notify-send" "-t" "0" "-a" "strata" "A password or key?"
                 (format "%s\nM-x strata-forget takes it out of the\nrecord and all versions." where)))

(defvar strata-commit-projects)
(defvar strata-commit-announce-function)
(defvar evil-snipe-disabled-modes)
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(declare-function evil-make-overriding-map "ext:evil-core" (keymap &optional state copy))
(declare-function strata "strata")
(declare-function strata-evil-setup "strata-evil")

(defun +strata-commits-proposed (root _buffer)
  "Tell that commits for ROOT are proposed."
  (start-process "strata-notify" nil "notify-send" "-t" "0" "-a" "strata" "Commits are proposed"
                 (format "For %s\nSPC g c s there shows them;\nnothing is committed until you say so."
                         (abbreviate-file-name root))))

(setq strata-commit-projects '("~/vault/")
      strata-commit-announce-function #'+strata-commits-proposed)

(map! :leader :desc "Sort all changes into commits" "g c s" #'strata-commit)

;;;; Keys

;; Evil's, as the package proposes them.
(autoload 'strata-evil-setup "strata-evil")
(autoload 'strata-menu-take-back "strata-menu" nil t)
(with-eval-after-load 'evil (strata-evil-setup))

(defun +strata/timeline-of-all ()
  "Show the turns in all documents."
  (interactive)
  (strata t))

;; From any buffer; V for versions.  SPC U is the short way to the list.
(map! :leader
      (:prefix ("v" . "versions, authors (strata)")
       :desc "Timeline: who changed what"     "v" #'strata-timeline
       :desc "Time machine: as it was"        "t" #'strata-time-machine
       :desc "The folder as it was"           "d" #'strata-machine-folder
       :desc "Undo by turn, as a list"        "u" #'strata
       :desc "Turns in all documents"         "a" #'+strata/timeline-of-all
       :desc "Who wrote this line, on/off"    "l" #'+strata/toggle-blame
       :desc "The story of this line"         "L" #'strata-blame
       :desc "Versions of the project"        "p" #'strata-versions
       :desc "Sort all changes into commits"  "c" #'strata-commit
       :desc "Is the record right?"           "C" #'+strata/check
       :desc "Figures: who wrote what"        "s" #'+strata/analytics
       :desc "Recording on/off"               "R" #'strata-record-mode
       :desc "Manual"                         "?" #'strata-info))

;; In strata's own views SPC m has the same as their letters, named.
(map! :map (strata-list-mode-map strata-timeline-mode-map) :localleader
        :desc "Menu" "m" #'strata-help
        (:prefix ("u" . "take back")
         :desc "This turn, or the marked" "u" #'strata-menu-take-back
         :desc "Only this place"          "p" #'strata-take-back-place
         :desc "Only this section"        "s" #'strata-take-back-section
         :desc "This author's since then" "a" #'strata-take-back-since)
        (:prefix ("s" . "show")
         :desc "All documents, or this"   "a" #'strata-everywhere
         :desc "Look further back"        "m" #'strata-more
         :desc "List, or timeline"        "l" #'strata-list-timeline)
        :desc "Diff"                      "d" #'strata-diff
        :desc "As it was then"            "t" #'strata-as-it-was
        :desc "Copy what it wrote"        "y" #'strata-mouse-copy
        :desc "Versions of the project"   "v" #'strata-versions
        :desc "Sort into commits"         "c" #'strata-list-commit
        :desc "Manual"                    "i" #'strata-info)

(map! :map strata-timeline-mode-map :localleader
      :desc "Conversation"            "o" #'strata-timeline-session
      :desc "Play from here to now"   "P" #'strata-timeline-play
      :desc "Make it like this again" "r" #'strata-timeline-restore
      :desc "Whose turns"             "f" #'strata-timeline-filter
      :desc "With these words"        "/" #'strata-timeline-search
      :desc "Cards, or one line each" "z" #'strata-timeline-zoom)

(defun +strata-agent-directories ()
  "Where agents are at work: they also write with tools of their own."
  (cl-loop for buffer in (buffer-list)
           when (eq 'agent-shell-mode (buffer-local-value 'major-mode buffer))
           collect (buffer-local-value 'default-directory buffer)))

;; The user's own daemon has no name; one with a name is the lab's.
(when (eq t (daemonp))
  (add-hook 'doom-after-init-hook #'+strata-start))

(map! :leader :desc "Undo by turn: who changed what" "U" #'strata)

(autoload 'strata-timeline "strata-timeline" nil t)
(autoload 'strata-list-timeline "strata-timeline" nil t)
(defvar strata-timeline-mode-map)
(defvar evil-normal-state-cursor)
(defvar strata-timeline-session-function)
(defvar strata-list-mode-map)
(declare-function strata-backend-mode "strata-backend")

(defun +strata--no-cursor-p (&rest _)
  "Non-nil in the timeline, which has no cursor to hide or to bring back."
  (derived-mode-p 'strata-timeline-mode))

;; After scrolling evil-collection drops the buffer's own cursor for the
;; common one.
(with-eval-after-load 'evil-collection-ultra-scroll
  (dolist (f '(evil-collection-ultra-scroll--hide-cursor evil-collection-ultra-scroll--set-cursor-visible))
    (when (fboundp f) (advice-add f :before-until #'+strata--no-cursor-p))))

(with-eval-after-load 'strata
  (+strata-compile))

(defun +strata--session-directory (session)
  "Where the conversation SESSION of Claude Code was held, or nil."
  (when-let* ((file (car (file-expand-wildcards
                          (expand-file-name (format "~/.claude/projects/*/%s.jsonl" session))))))
    (with-temp-buffer
      (insert-file-contents file nil 0 50000)
      (when (re-search-forward "\"cwd\":\\(\"[^\"]*\"\\)" nil t)
        (let ((directory (json-parse-string (match-string 1))))
          (and (file-directory-p directory) (file-name-as-directory directory)))))))

(defun +strata-session (who time)
  "Show the conversation of WHO, an author, or what it said at TIME."
  (let* ((session (plist-get who :session))
         (buffer (cl-find-if (lambda (buffer)
                               (and session (eq 'agent-shell-mode (buffer-local-value 'major-mode buffer))
                                    (equal session (alist-get :id (alist-get :session (buffer-local-value 'agent-shell--state buffer))))))
                             (buffer-list))))
    (cond (buffer (pop-to-buffer buffer)
                  (message "The turn was at %s" (format-time-string "%F %H:%M" time)))
          ((not session) (user-error "No conversation is known for this turn"))
          ((and (fboundp 'agent-shell-resume-session)
                (y-or-n-p "That conversation is closed.  Open it again (a long one takes a while)? "))
           ;; Claude Code finds a conversation only from where it was held.
           (let ((default-directory (or (+strata--session-directory session) default-directory)))
             (agent-shell-resume-session session)))
          (t (user-error "That conversation is not open; its session is %s" session)))))

(with-eval-after-load 'strata-timeline
  (+strata-compile)
  (setq strata-timeline-session-function #'+strata-session)
  ;; The chosen card is shown as such; a cursor would frame the picture.
  (add-hook 'strata-timeline-mode-hook
            (lambda () (setq-local evil-normal-state-cursor (list nil)))))

;;;; Who wrote this line (strata-blame.el)

(autoload 'strata-blame "strata-blame" nil t)
(autoload 'strata-blame-mode "strata-blame" nil t)
(autoload 'strata-blame-all-mode "strata-blame" nil t)
(defvar strata-blame-mode)
(defvar strata-blame-story-mode-map)
(defvar strata-blame-all-mode)
(defvar strata-blame-icons)
(defvar strata-blame-colour-function)
(defvar strata-blame-reason-function)
(defvar strata-blame-other-function)
(defvar strata-blame-aside-properties)
(defvar familiar-trace-blame)
(declare-function familiar-trace--face "familiar-trace" (id))
(declare-function familiar-trace--stamp-here "familiar-trace" ())
(declare-function strata-blame-mode "strata-blame")
(declare-function strata-blame-all-mode "strata-blame")

(defun +strata-blame-colour (who)
  "The colour of the agent WHO: the one of its bar in the fringe and its cursor."
  (when (and (eq 'agent (plist-get who :author)) (fboundp 'familiar-trace--face))
    (face-foreground (familiar-trace--face (or (plist-get who :id) "familiar")) nil t)))

(defun +strata-blame-other ()
  "Who wrote the line at point by familiar's marks, older than strata's record."
  (when-let* ((stamp (and (fboundp 'familiar-trace--stamp-here) (familiar-trace--stamp-here))))
    (cons (list :author 'agent :name (plist-get stamp :name) :id (plist-get stamp :id))
          (truncate (* 1000 (plist-get stamp :time))))))

(defconst +strata--reason-script
  "tac \"$1\" | rg --line-buffered '\"type\":\"user\"' | jq -rn --arg t \"$2\" 'first(inputs
     | select(.type == \"user\" and .timestamp <= $t and (.isMeta or .isSidechain or .isCompactSummary | not))
     | .message.content | if type == \"string\" then . else ([.[] | select(.type == \"text\") | .text] | join(\"\\n\")) end
     | gsub(\"(?s)<system-reminder>.*?</system-reminder>\"; \"\") | sub(\"^\\\\s+\"; \"\")
     | select(length > 0 and (startswith(\"<\") | not)) | .[0:600])'"
  "Print what the user wrote last before time $2 in the transcript $1.
It reads from the end, and no further than it has to.")

(defun +strata-blame-reason (who time callback)
  "Find what the agent WHO had been asked at TIME; give it to CALLBACK, or nil.
Another process looks: a transcript may have hundreds of megabytes."
  (let* ((session (plist-get who :session))
         (file (or (gethash session +strata--transcripts)
                   (car (file-expand-wildcards (expand-file-name (format "~/.claude/projects/*/%s.jsonl" session)))))))
    (if (not file) (funcall callback nil)
      (let ((output (generate-new-buffer " *strata reason*" t)))
        (make-process
         :name "strata-reason" :buffer output :noquery t :connection-type 'pipe :coding 'utf-8-unix
         :command (list "sh" "-c" +strata--reason-script "sh" file
                        (format-time-string "%FT%T.%3NZ" (/ time 1000.0) t))
         :sentinel (lambda (process _event)
                     (unless (process-live-p process)
                       (let ((text (with-current-buffer output (string-trim (buffer-string)))))
                         (kill-buffer output)
                         (funcall callback (and (not (string-empty-p text)) text))))))))))

(defun +strata/toggle-blame (everywhere)
  "Say who wrote the cursor's line, or no more.
With a prefix, EVERYWHERE: beside all lines of this buffer."
  (interactive "P")
  (if everywhere (strata-blame-all-mode 'toggle)
    (strata-blame-mode 'toggle)
    (message "Who wrote this line: %s" (if strata-blame-mode "shown where the cursor rests" "off"))))

(with-eval-after-load 'strata-blame
  (setq strata-blame-colour-function #'+strata-blame-colour
        strata-blame-reason-function #'+strata-blame-reason
        strata-blame-other-function #'+strata-blame-other
        ;; The name beside an agent's cursor: these words name it as well.
        strata-blame-aside-properties '(familiar-trace-until)
        ;; They say what familiar's own words say, and more.
        familiar-trace-blame nil)
  (when (fboundp 'evil-make-overriding-map)
    ;; The window with a line's story: its letters are its own, the rest of
    ;; moving, choosing and searching is Evil's.
    (evil-set-initial-state 'strata-blame-story-mode 'normal)
    (evil-make-overriding-map strata-blame-story-mode-map 'normal)
    (with-eval-after-load 'evil-snipe
      (add-to-list 'evil-snipe-disabled-modes 'strata-blame-story-mode)))
  (when (require 'nerd-icons nil t)
    (setq strata-blame-icons
          (cl-loop for (kind . name) in '((agent . "nf-md-robot_outline") (user . "nf-md-account") (program . "nf-md-cog_outline")
                                          (disk . "nf-md-file_outline") (commit . "nf-md-source_commit")
                                          (unknown . "nf-md-help_circle_outline"))
                   collect (cons kind (substring-no-properties (nerd-icons-mdicon name))))))
  (+strata-compile))

(map! :leader
      :desc "Who wrote this line, on/off" "g a" #'+strata/toggle-blame
      :desc "The story of this line" "g A" #'strata-blame)

(defun +strata/check ()
  "Play the whole record back in another Emacs and show whether it is right.
It shows numbers, no text."
  (interactive)
  (require 'strata-record)
  (let ((buffer (get-buffer-create "*strata check*"))
        (here (file-name-directory (locate-library "strata-check"))))
    (with-current-buffer buffer
      (special-mode)
      (let ((inhibit-read-only t)) (erase-buffer) (insert "Playing the record back …\n\n")))
    (make-process :name "strata-check" :buffer buffer :noquery t
                  :sentinel #'ignore
                  :command (list (expand-file-name invocation-name invocation-directory)
                                 "-Q" "--batch" "-L" here "-l" "strata-check"
                                 "-f" "strata-check-batch" (expand-file-name strata-directory)))
    (pop-to-buffer buffer)))

(provide '+strata)
;;; +strata.el ends here
