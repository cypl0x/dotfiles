;;; familiar-ask.el --- Ask anything, from anywhere in Emacs -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; One key (M-ß by default) from any buffer, including the minibuffer and
;; buffers that visit no file, asks a long-lived conversation.  What you were
;; looking at goes along as context, so you never restate it; tools let the
;; model look around Emacs itself and act in it, the way you would (edits are
;; undoable, nothing is written to disk unless you ask for it).
;;
;;   M-ß              ask, in a fresh conversation (in the minibuffer too:
;;                    "exclude tests" in M-x)
;;   @follow-up        in the prompt: continue the last conversation instead
;;                    (also SPC u M-ß; `familiar-ask-follow-up' flips the default)
;;   @echo             in the prompt: a short answer in the echo area, no window
;;   C-SPC  (prompt)  complete @keywords, @presets and words
;;   C-M-ß            write the prompt in a buffer right away (multi-line)
;;   C-c '  (prompt)  edit the prompt in a buffer; C-c C-c sends, C-c C-k keeps it
;;   @fast/@smart/@deep in the prompt picks the model (gptel presets)
;;   @model[:NAME]    who answers this turn: any gptel model, or a running agent
;;                    (agent-shell, claude-code) that gets the prompt and context
;;   @FILE             the file goes along; @FILE:10-20 lines of it,
;;                    @FILE::*Heading a subtree, @"A name", @*Buffer*, Org links
;;                    (familiar-mention.el).  The selection stands at the prompt's
;;                    start like that; DEL after it takes it out
;;   @inline          write the answer into the buffer: at point, after the region,
;;                    or on a new line (evil normal state); one undo takes it back
;;   @replace         write it in place of the region
;;   @transient       after RET, a transient: where the answer goes, which
;;                    conversation, who answers; then send or edit
;;   M-1 M-2 M-3 M-ß  ask the fast, smart, deep model; C-u C-u M-ß: pick one
;;                    (C-u M-ß: follow-up, see above)
;;   @modifiers stay   the next prompt starts with the last one's @echo, @fast…
;;                    (`familiar-ask-remember-modifiers'); known @words are
;;                    highlighted as you type
;;   C-r  (prompt)    pick an earlier prompt
;;   C-c C-c          in the conversation: send the follow-up (from anywhere)
;;   RET / S-RET      at its end: send a follow-up / newline
;;   C-c C-e          copy the conversation as Markdown or Org
;;   C-c C-w          raise the conversation to a regular window (Doom: SPC m m)
;;   C-c ! / C-c $    apply a suggestion from the latest answer (command, keys,
;;                    elisp block, shell command at the prompt) / the first one
;;   familiar-ask-sessions   reopen an earlier conversation
;;
;; Built on gptel's chat buffers: streaming, tool calls shown as folded
;; #+begin_tool blocks, prompt caching, saved and restorable conversations.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(require 'familiar)
(require 'familiar-mention)
(require 'org)

(declare-function evil-visual-state-p "ext:evil-states" (&optional state))
(declare-function evil-visual-type "ext:evil-states" ())
(declare-function familiar-agent-attachment-text "familiar-agent" (attachment &optional bare))
(declare-function familiar-agent-images "familiar-agent" (attachments))
(declare-function familiar-history-record "familiar-history" (&rest args))
(declare-function vertico--exhibit "ext:vertico" ())
(declare-function evil-insert-state "ext:evil-states" (&optional arg))
(declare-function evil-local-set-key "ext:evil-core" (state key def))
(defvar diff-command)
(defvar familiar-agent-tools-preview-functions)
(defvar vertico--candidates)
(defvar vertico-mode)
(defvar evil-state)
(defvar evil-visual-beginning)
(defvar evil-visual-end)
(defvar savehist-additional-variables)

;;;; Customization

(defcustom familiar-ask-tier 'smart
  "Tier from `familiar-models' answering `familiar-ask'."
  :type 'symbol :group 'familiar)

(defcustom familiar-ask-directory (locate-user-emacs-file "familiar-ask/")
  "Where conversations are saved, one Org file each."
  :type 'directory :group 'familiar)

(defcustom familiar-ask-auto-scroll 'tail
  "Whether the conversation's windows follow the answer as it is written.
`tail': a window follows while its cursor is in the last line written or
below, like `tail -f'.  Move up to read and it stays where you are; go
back to the end and it follows again.  t: always, wherever the cursor is.
nil: never."
  :type '(choice (const :tag "While the cursor is at the end" tail)
                 (const :tag "Always" t)
                 (const :tag "Never" nil))
  :group 'familiar)

(defcustom familiar-ask-select t
  "Whether asking moves to the conversation's window.
Non-nil: once the prompt is sent, the window with the answer is selected,
so it can be read, scrolled and followed up at once (and left with the
window's own quit key).  nil: the answer opens beside you and you stay
where you asked.  An @echo answer has no window either way."
  :type 'boolean :group 'familiar)

(defcustom familiar-ask-follow-up nil
  "Whether `familiar-ask' continues the running conversation.
nil: each ask starts a fresh one, so earlier turns and the context they
carried aren't sent (and paid for) again; @follow-up in the prompt, or
the prefix arg, continues it.  t: continue, unless @new or the prefix
arg.  RET at the end of an answer always follows up."
  :type 'boolean :group 'familiar)

(defcustom familiar-ask-backend 'api
  "Who answers `familiar-ask' unless the prompt says otherwise.
`api': gptel, billed per token.  `agent': a coding agent on your
subscription (familiar-agent.el).  @agent and @api in a prompt pick one
for that conversation; a follow-up stays with whoever answered last."
  :type '(choice (const :tag "The API, through gptel" api)
                 (const :tag "A coding agent, on the subscription" agent))
  :group 'familiar)

(defcustom familiar-ask-agent-tools t
  "Whether the agent of a conversation gets Emacs' tools, as the API's model does.
`familiar-ask-tools' and a turn's own (an @server's), served to it over MCP
\(familiar-agent-tools.el); `familiar-ask-confirm-tools' says which calls
wait for you.  nil: it answers from the context alone."
  :type 'boolean :group 'familiar)

(defcustom familiar-ask-agent-builtin-tools nil
  "Tools of the agent's own it may use in a conversation, run unasked.
Names as Claude Code has them: (\"WebSearch\" \"WebFetch\") lets it look
things up, (\"Read\" \"Grep\" \"Glob\") read the project it runs in.
nil: none; what it does, it does through Emacs' tools."
  :type '(repeat string) :group 'familiar)

(defcustom familiar-ask-agent-models '("fable" "opus" "sonnet" "haiku")
  "Model names the agent knows besides `familiar-models', for @model:NAME."
  :type '(repeat string) :group 'familiar)

(defcustom familiar-ask-agent-effort nil
  "How hard the agent thinks, unless a prompt says @effort:LEVEL.
nil: as the agent does by default."
  :type '(choice (const :tag "The agent's default" nil)
                 (const low) (const medium) (const high) (const xhigh) (const max))
  :group 'familiar)

(defconst familiar-ask--efforts '("low" "medium" "high" "xhigh" "max")
  "The LEVELs of @effort:LEVEL.")

(defvar familiar-ask--turn-effort nil
  "The @effort of the turn being sent (a string), or nil.")

(defvar familiar-ask-keywords
  '(("follow-up" . "continue the running conversation")
    ("new" . "start a fresh conversation")
    ("echo" . "short answer in the echo area, no window")
    ("model" . "pick who answers: any gptel model, or a running agent (@model:NAME)")
    ("agent" . "answered by the coding agent, on your subscription")
    ("api" . "answered over the API (gptel), billed per token")
    ("effort" . "how hard the agent thinks (@effort:low … @effort:max)")
    ("inline" . "write the answer into the buffer, at point or after the region")
    ("replace" . "write the answer in place of the region")
    ("transient" . "choose where, which conversation and who answers before sending"))
  "Words a prompt may contain as @WORD; taken out before it is sent.
Next to gptel's presets (@fast, @smart, @deep), which gptel applies.")

(defconst familiar-ask--opening-words '("follow-up" "new" "echo" "inline" "replace" "transient")
  "Keywords that say where a prompt goes: not offered in a conversation.")

(defvar familiar-ask-keyword-functions nil
  "Functions returning more keywords, as `familiar-ask-keywords' does.
Called in the buffer asked from (e.g. MCP servers known for its project).")

(defvar familiar-ask-turn-tools-functions nil
  "Functions returning gptel tools for a turn, besides `familiar-ask-tools'.
Each is called with the turn's keywords (symbols) and its origin plist.")

(defvar familiar-ask-answer-functions nil
  "Functions called on each complete answer, in its conversation.
With its beginning and end, before it is saved.  Text they insert has to
keep the properties of the text around it, by which the answer is known.")

(defvar familiar-ask-prompt-capfs nil
  "Completion functions in the prompt, after @keyword completion.")

(defvar familiar-ask-prompt-setup-hook nil
  "Run in the minibuffer reading a prompt (e.g. to turn on corfu).")

(defcustom familiar-ask-confirm-tools 'auto
  "Whether tool calls wait for your approval: t, nil (never), or auto.
auto asks for eval_elisp and replace_in_buffer only.  nil lets the model run
any elisp unasked, so text it reads (a web page, a mail) could steer it."
  :type '(choice (const :tag "Tool decides" auto) (const :tag "Always" t)
                 (const :tag "Never" nil))
  :group 'familiar)

(defcustom familiar-ask-context-functions nil
  "Functions adding context, called without arguments in the buffer asked from.
Each returns nil or a plist (:title STRING :text STRING [:lang MODE] [:primary
BOOL]).  A :primary part replaces the default text around point: use it
where the buffer text isn't what the user sees (a PDF, an image, a terminal).
Say in :title what \"this\" refers to when it's a selection."
  :type 'hook :group 'familiar)

(defcustom familiar-ask-context-lines 30
  "Lines around point sent along when there is no region or defun."
  :type 'natnum :group 'familiar)

(defcustom familiar-ask-images 4
  "How many images go to the model with a question, at most; 0: none.
Images are files named in the question, or linked in the region (without
one: around point), or the image the buffer shows.  Both backends see
them; the API's model has to be one that reads images."
  :type 'natnum :group 'familiar)

(defcustom familiar-ask-image-max-bytes (* 5 1024 1024)
  "An image file larger than this is not sent along."
  :type 'natnum :group 'familiar)

(defcustom familiar-ask-system
  "You are familiar, an assistant living inside the user's Emacs (Doom Emacs \
with evil, vertico and orderless; Emacs 32).  Each user message ends with a \
#+begin_context block describing where they were when they asked: buffer, \
modes, point, region, nearby text, minibuffer.  Treat it as the subject of \
the question; the user won't restate it.  When a part is marked as what \
\"this\" refers to (a region, a selection in a PDF), the question is about \
that: explain the thing itself in general terms first, then how the \
surrounding text uses it.  Your tools inspect Emacs and act \
in it; use them instead of guessing.  Prefer the read-only ones (describe, \
buffer_text, list_buffers, apropos, diagnostics): they run at once, while \
eval_elisp and replace_in_buffer wait for the user to approve each call.  \
After you changed code, diagnostics with since=\"baseline\" tells what the \
change broke.

Decide from the wording.  A question (\"how do I\", \"what is\", \"explain\", \
\"when to use\") gets an answer: suggest commands, key bindings or elisp, \
several variants when they differ, and change nothing.  An instruction \
(\"do\", \"convert\", \"rename\", \"make this …\", \"exclude …\") gets done \
with the tools: edit buffers in place so it is undoable, never write files \
unless asked, then say in one line what you did.  When the context shows an \
active minibuffer and the user wants its input changed, use \
set_minibuffer.

In a shell or terminal buffer (eshell, shell, a terminal emulator) the text \
above point is the user's latest commands and their output, exit codes \
included when the prompt shows them: \"my last command\" means that.  When \
they want a command, put it at their prompt with insert_at_prompt (never run \
it) and explain it in a line.

Reply in Markdown (gptel converts it to Org for this buffer): `code` inline, \
``` fences with the language for blocks.  Lead with the answer; be brief."
  "System prompt for `familiar-ask'."
  :type 'string :group 'familiar)

;;;; State

(defvar familiar-ask-history nil
  "Prompts given to `familiar-ask', newest first.")

(defvar familiar-ask--origin nil
  "Plist describing where the pending prompt was asked from.")

(defvar-local familiar-ask--conversation-origin nil
  "Where this conversation's running turn was asked from (in its buffer).
`familiar-ask--origin' is one for all of Emacs and moves on with the next
ask; a tool the model calls minutes later acted on whatever buffer was
asked from last, not on its own.  gptel runs tools with the conversation's
buffer current, so they read this one.  Besides the origin's own keys it
has :marker, the place asked from, which stays with its text.")

(defun familiar-ask--origin-now ()
  "The origin for a tool running now: this conversation's, else the last."
  (or familiar-ask--conversation-origin familiar-ask--origin))

(defun familiar-ask--origin-keep (origin)
  "Make ORIGIN this conversation buffer's own; return ORIGIN."
  (when-let* ((old (plist-get familiar-ask--conversation-origin :marker)))
    (set-marker old nil))
  (setq familiar-ask--conversation-origin
        (let ((buffer (plist-get origin :buffer))
              (point (plist-get origin :point)))
          (if (and (buffer-live-p buffer) (integerp point))
              (append (list :marker (with-current-buffer buffer
                                      (copy-marker (min (max point (point-min)) (point-max)))))
                      origin)
            origin)))
  origin)

(defvar familiar-ask--draft nil
  "A prompt edited in a buffer and kept for later.
See `familiar-ask-edit-keep'.")

(defvar familiar-ask--buffer-name "*familiar-ask*")

(defvar-local familiar-ask--cost 0.0 "Spent in this conversation, in USD.")

(defvar-local familiar-ask--backend nil
  "Who answered this conversation's last turn: `agent', `api', or nil (none yet).")

(defvar-local familiar-ask--agent-session nil
  "The agent session of this conversation, while its process runs.")

(defvar-local familiar-ask--agent-seen nil
  "Marker: up to here the agent's session has seen this conversation.
Turns after it were answered by someone else (the API), and are handed to
the agent with its next prompt.")

(defvar-local familiar-ask--agent-turn nil
  "The agent turn being written here: a plist (:start :end :convert :tools).")

(defvar-local familiar-ask--agent-offer nil
  "Emacs' tools as offered to this conversation's agent (familiar-agent-tools.el).")

(defvar-local familiar-ask--agent-limit nil
  "The subscription's limits as last reported: a `rate-limit' event.")

(defvar-local familiar-ask--queue nil
  "Prompts asked while the agent was answering, oldest first.
Each is the list of arguments `familiar-ask--send' was called with.")

(defvar-local familiar-ask--last-usage nil
  "What the agent's last answer took, a plist.
:model :seconds :first-token :tokens :cost :equivalent :billing.")

(defvar-local familiar-ask--unseen nil
  "Non-nil when an answer came here while no window showed the conversation.")

(defvar familiar-ask--watched nil
  "Conversations that answer, or hold an answer not seen yet (buffers).")

(defvar-local familiar-ask--agent-billed nil
  "Non-nil once this conversation said its agent is billed to an API key.")

(defcustom familiar-ask-agent-limit-warning 0.8
  "Say so when this much of a subscription window is used (0.8: 80%).
nil: only when the subscription itself warns or refuses."
  :type '(choice (const :tag "Only the subscription's own warnings" nil) number)
  :group 'familiar)

;;;; Context

(defun familiar-ask--capture ()
  "Describe the current situation as a plist (taken before prompting)."
  (let* ((mini (minibufferp))
         ;; From the minibuffer, the buffer the user was working in.
         (buf (if mini (window-buffer (minibuffer-selected-window)) (current-buffer))))
    (list :minibuffer (and mini (current-buffer))
          :buffer buf
          ;; Answers open from here, not from the minibuffer window.
          :window (if mini (minibuffer-selected-window) (selected-window))
          :point (with-current-buffer buf (point))
          :region (with-current-buffer buf
                    (or (familiar-ask--rectangle)
                        (and (use-region-p) (cons (region-beginning) (region-end)))))
          :region-text (with-current-buffer buf
                         (when-let* ((corners (familiar-ask--rectangle)))
                           (substring-no-properties
                            (string-join (extract-rectangle (car corners) (cdr corners)) "\n")))))))

(defun familiar-ask--rectangle ()
  "The corners of a selected rectangle, (BEG . END), or nil.
Alone they would stand for all the text between them."
  (cond ((and (bound-and-true-p rectangle-mark-mode) (use-region-p))
         (cons (region-beginning) (region-end)))
        ;; Evil's has no active region.
        ((and (bound-and-true-p evil-local-mode) (fboundp 'evil-visual-type)
              (evil-visual-state-p) (eq (evil-visual-type) 'block)
              (markerp evil-visual-beginning) (markerp evil-visual-end))
         (cons (marker-position evil-visual-beginning) (marker-position evil-visual-end)))))

;; What you name with @ in a prompt (familiar-mention.el), and the selection,
;; which the prompt shows as such a name: with it deleted, the question goes
;; out as if nothing were selected.  Read when you are done typing, before
;; anything else changes the text (a prompt of the library, say); a prompt
;; from Lisp names nothing.

(defvar-local familiar-ask--names nil
  "`familiar-ask--modifier-names' when the prompt opened: not per keystroke.")

(defun familiar-ask--directory (origin)
  "The directory names in a prompt asked from ORIGIN are relative to."
  (let ((buf (plist-get origin :buffer)))
    (if (buffer-live-p buf) (buffer-local-value 'default-directory buf) default-directory)))

(defun familiar-ask--mentions (text directory &optional token)
  "What TEXT names, seen from DIRECTORY: `familiar-mention-parse's list.
TOKEN stands for the selection.  Nothing inside a block is a name."
  (let ((mentions (familiar-mention-parse
                   text directory
                   (append '("p" "model" "effort")
                           (or familiar-ask--names (familiar-ask--modifier-names)))
                   token))
        (from 0) blocks)
    (while (and mentions (string-match "^[ \t]*#\\+begin_" text from))
      (let ((beg (match-beginning 0)))
        (setq from (if (string-match "^[ \t]*#\\+end_.*" text beg) (match-end 0) (length text)))
        (push (cons beg from) blocks)))
    (seq-remove (lambda (m) (seq-some (lambda (b) (<= (car b) (plist-get m :beg) (cdr b))) blocks))
                mentions)))

(defun familiar-ask--attach (mentions)
  "Read what MENTIONS name; return the attachments, each name once."
  (mapcar
   (lambda (mention)
     (let* ((part (familiar-mention-resolve mention)) (image (plist-get part :image)))
       (cond ((not image) part)
             ((<= familiar-ask-images 0)
              (list :mention (plist-get part :mention) :title (plist-get part :title)
                    :error "images are off, see `familiar-ask-images'"))
             ((not (familiar-ask--image-file image default-directory))
              (list :mention (plist-get part :mention) :title (plist-get part :title)
                    :error "the image is too large, or can't be read"))
             (t (plist-put part :note "the image attached")))))
   (seq-uniq (seq-remove (lambda (m) (eq (plist-get m :kind) 'region)) mentions)
             (lambda (a b) (equal (plist-get a :text) (plist-get b :text))))))

(defun familiar-ask--typed-origin ()
  "`familiar-ask--capture' for a prompt you are about to type.
With :region-token, what the prompt shows for the selection."
  (let* ((origin (familiar-ask--capture)) (region (plist-get origin :region)))
    (when region
      (setq origin (plist-put origin :region-token
                              (familiar-mention-region-token (plist-get origin :buffer) region))))
    (setq familiar-ask--origin origin)))

(defun familiar-ask--settle (origin text)
  "ORIGIN once TEXT was typed there: with what TEXT names, as it is now.
:mentions are the names, :attached what they stand for.  Without the
selection if its token was deleted."
  (let* ((token (plist-get origin :region-token))
         (mentions (familiar-ask--mentions text (familiar-ask--directory origin) token))
         (origin (copy-sequence origin)))
    (when (and token (not (seq-some (lambda (m) (eq (plist-get m :kind) 'region)) mentions)))
      (setq origin (plist-put (plist-put origin :region nil) :region-text nil)))
    (plist-put (plist-put origin :mentions (mapcar (lambda (m) (plist-get m :text)) mentions))
               :attached (familiar-ask--attach mentions))))

(defun familiar-ask--mask (text names)
  "TEXT with each of NAMES as one character: @words are looked for in it.
`familiar-ask--unmask' puts them back."
  (seq-do-indexed (lambda (name i) (setq text (string-replace name (string (+ #xE000 i)) text)))
                  (familiar-ask--mask-order names))
  text)

(defun familiar-ask--unmask (text names)
  "TEXT with NAMES back in it (`familiar-ask--mask')."
  (seq-do-indexed (lambda (name i) (setq text (string-replace (string (+ #xE000 i)) name text)))
                  (familiar-ask--mask-order names))
  text)

(defun familiar-ask--mask-order (names)
  "NAMES, each once, the longest first: one may begin another."
  (sort (seq-uniq names) (lambda (a b) (> (length a) (length b)))))

(defun familiar-ask--without-token (text token)
  "TEXT without TOKEN, the selection's, at its start or after its @modifiers.
There it only says that a selection goes along; elsewhere it has a meaning."
  (if (and token (string-match (concat "\\`\\(\\(?:@[[:alnum:]-]+\\(?::[^ \t\n]*\\)?[ \t]+\\)*\\)"
                                       (regexp-quote token) "\\(?:[ \t\n]+\\|\\'\\)")
                               text))
      (concat (match-string 1 text) (substring text (match-end 0)))
    text))

(defun familiar-ask--attached-images (attached)
  "The image files among ATTACHED."
  (delq nil (mapcar (lambda (part) (plist-get part :image)) attached)))

(defun familiar-ask--attached-block (attached)
  "ATTACHED as a block for the conversation, or \"\"."
  (if (null attached) ""
    (require 'familiar-agent)
    (concat "#+begin_context\n"
            (mapconcat
             (lambda (part)
               (let ((title (familiar-agent-attachment-text part t)))
                 (if (plist-get part :text)
                     (familiar-ask--context-part
                      (list :title title :lang (plist-get part :lang) :text (plist-get part :text)))
                   (concat title "\n"))))
             attached "")
            "#+end_context\n")))

(defun familiar-ask--attached-text (origin)
  "What the prompt asked at ORIGIN names, as Markdown to put after it."
  (when-let* ((attached (plist-get origin :attached)))
    (require 'familiar-agent)
    (concat "\n\n" (mapconcat #'familiar-agent-attachment-text attached "\n\n"))))

(defun familiar-ask--say-attached (attached)
  "Tell you which of ATTACHED could not go along, or not whole."
  (when-let* ((said (delq nil
                          (mapcar (lambda (part)
                                    (let ((what (or (plist-get part :error)
                                                    (and (not (plist-get part :image)) (plist-get part :note)))))
                                      (unless (member what '(nil ""))
                                        (format "%s: %s" (plist-get part :mention) what))))
                                  attached))))
    (message "✦ familiar: %s" (string-join said " · "))))

(defun familiar-ask--minibuffer-context (mb)
  "Context lines for the active minibuffer MB."
  (with-current-buffer mb
    (concat
     (format "Active minibuffer: prompt %S, input %S, command %s\n"
             (minibuffer-prompt) (minibuffer-contents-no-properties)
             current-minibuffer-command)
     (format "Completion styles: %S\n" completion-styles)
     (when (and (bound-and-true-p vertico-mode) (boundp 'vertico--candidates)
                vertico--candidates)
       (format "First candidates: %s\n"
               (string-join (seq-take vertico--candidates 15) ", "))))))

(declare-function org-element-type "org-element-ast" (node &optional anonymous))
(declare-function org-element-context "org-element" (&optional element))
(declare-function org-in-block-p "org" (names))
(defvar familiar-agent-image-types)
(defvar gptel-track-media)

(defconst familiar-ask--image-file-regexp
  (concat "\\(?:\\[\\[\\(?:file:\\)?\\([^]\n]+?\\.\\(?:png\\|jpe?g\\|gif\\|webp\\)\\)\\]"
          "\\|\\(?:^\\|[ \t\n\"'(<]\\)\\(\\(?:~\\|\\.\\.?\\)?/[^ \t\n\"'<>]+?\\.\\(?:png\\|jpe?g\\|gif\\|webp\\)\\)"
          "\\(?:$\\|[] \t\n\"')>.,;:]\\)\\)")
  "An image file in text: an Org link's target (group 1) or a bare path (2).")

(defun familiar-ask--image-file (name directory)
  "NAME's file, relative to DIRECTORY, if it is an image to send along."
  (let ((file (ignore-errors (expand-file-name (substitute-in-file-name name) directory))))
    (and file
         (not (file-remote-p file))
         (assoc (downcase (or (file-name-extension file) "")) familiar-agent-image-types)
         (file-regular-p file) (file-readable-p file)
         (<= (file-attribute-size (file-attributes (file-truename file)))
             familiar-ask-image-max-bytes)
         file)))

(defun familiar-ask--images-in (text directory)
  "The image files named in TEXT, relative to DIRECTORY, in order."
  (let ((case-fold-search t) (from 0) files)
    (while (string-match familiar-ask--image-file-regexp text from)
      (setq from (max (1+ (match-beginning 0)) (or (match-end 1) (match-end 2))))
      (when-let* ((file (familiar-ask--image-file
                         (or (match-string 1 text) (match-string 2 text)) directory)))
        (cl-pushnew file files :test #'equal)))
    (nreverse files)))

(defun familiar-ask--images (prompt origin)
  "The image files that go with PROMPT asked from ORIGIN.
Those PROMPT names, the image ORIGIN's buffer shows, those linked in the
region or, without one, around point; at most `familiar-ask-images'."
  (require 'familiar-agent)
  (let* ((buf (plist-get origin :buffer))
         (live (buffer-live-p buf))
         (dir (if live (buffer-local-value 'default-directory buf) default-directory))
         (files (seq-uniq (append (familiar-ask--images-in prompt dir)
                                  (familiar-ask--attached-images (plist-get origin :attached))))))
    (when live
      (with-current-buffer buf
        (when-let* ((shown (and (derived-mode-p 'image-mode) buffer-file-name
                                (familiar-ask--image-file buffer-file-name dir))))
          (cl-pushnew shown files :test #'equal))
        (let* ((region (plist-get origin :region))
               (point (or (plist-get origin :point) (point)))
               (beg (if region (car region)
                      (save-excursion (goto-char point)
                                      (forward-line (- familiar-ask-context-lines)) (point))))
               (end (if region (cdr region)
                      (save-excursion (goto-char point)
                                      (forward-line familiar-ask-context-lines) (point)))))
          (dolist (file (familiar-ask--images-in
                         (buffer-substring-no-properties beg end) dir))
            (unless (member file files) (setq files (append files (list file))))))))
    (seq-take files familiar-ask-images)))

(defun familiar-ask--context (origin)
  "Org text describing ORIGIN, as captured by `familiar-ask--capture'."
  (let ((buf (plist-get origin :buffer)))
    (with-current-buffer buf
      (save-excursion
        (goto-char (plist-get origin :point))
        (let* ((region (plist-get origin :region))
               (bounds (or region
                           (ignore-errors
                             (and (derived-mode-p 'prog-mode)
                                  (bounds-of-thing-at-point 'defun)))
                           (cons (save-excursion (forward-line (- familiar-ask-context-lines)) (point))
                                 (save-excursion (forward-line familiar-ask-context-lines) (point)))))
               (lang (string-remove-suffix "-mode" (symbol-name major-mode))))
          (concat
           "#+begin_context\n"
           (format "Time: %s\n" (format-time-string "%F %a %R"))
           (format "Buffer: %s%s, %s\n" (buffer-name)
                   (if buffer-file-name (format " (file %s)" (abbreviate-file-name buffer-file-name))
                     " (visits no file)")
                   major-mode)
           (format "Minor modes: %s\n"
                   (string-join (mapcar #'symbol-name
                                        (seq-filter (lambda (m) (and (boundp m) (symbol-value m)))
                                                    (seq-take local-minor-modes 25)))
                                " "))
           (format "Point: line %d, column %d%s%s\n" (line-number-at-pos) (current-column)
                   (if (bound-and-true-p evil-state) (format ", evil %s state" evil-state) "")
                   (if-let* ((thing (thing-at-point 'symbol t))) (format ", on `%s'" thing) ""))
           (when-let* ((proj (familiar--project-name))) (format "Project: %s\n" proj))
           (when (derived-mode-p 'eshell-mode 'comint-mode 'ghostel-mode 'vterm-mode 'eat-mode)
             (format "Asked at a shell prompt (%s, directory %s): put any command at the prompt with insert_at_prompt, don't only show it\n"
                     major-mode (abbreviate-file-name default-directory)))
           (when-let* ((mb (plist-get origin :minibuffer)))
             (and (buffer-live-p mb) (familiar-ask--minibuffer-context mb)))
           (format "Other windows: %s\n"
                   (string-join (delete-dups
                                 (mapcar (lambda (w) (buffer-name (window-buffer w)))
                                         (window-list (selected-frame) 'nomini)))
                                ", "))
           (let ((parts (delq nil (mapcar #'funcall familiar-ask-context-functions))))
             (concat
              (mapconcat #'familiar-ask--context-part parts "")
              ;; A mode's own primary part (a PDF's selection, say) replaces
              ;; the buffer text, which there is only layout.
              (unless (seq-some (lambda (p) (plist-get p :primary)) parts)
                (familiar-ask--context-part
                 (list :title (format "%s, lines %d-%d"
                                      (cond ((and region (plist-get origin :region-text))
                                             "Region, a rectangle (what \"this\" refers to)")
                                            (region "Region (what \"this\" refers to)")
                                            (t "Around point"))
                                      (line-number-at-pos (car bounds))
                                      ;; Up to a line's start: not that line.
                                      (line-number-at-pos
                                       (if (and (> (cdr bounds) (car bounds))
                                                (eq (char-before (cdr bounds)) ?\n))
                                           (1- (cdr bounds))
                                         (cdr bounds))))
                       :lang lang
                       :text (or (and region (plist-get origin :region-text))
                                 (buffer-substring-no-properties (car bounds) (cdr bounds))))))))
           "#+end_context"))))))

(defun familiar-ask--context-part (part)
  "PART, a plist (:title :text [:lang]), as a titled src block."
  (format "%s:\n#+begin_src %s\n%s\n#+end_src\n"
          (plist-get part :title) (or (plist-get part :lang) "text")
          (string-trim-right (org-escape-code-in-string (plist-get part :text)))))

;;;; Tools

(defcustom familiar-ask-tool-result-max 6000
  "Longest tool result sent back to the model, in characters."
  :type 'natnum :group 'familiar)

(defun familiar-ask--cap (text)
  "TEXT, cut to `familiar-ask-tool-result-max' with a note saying so."
  (if (<= (length text) familiar-ask-tool-result-max) text
    (concat (substring text 0 familiar-ask-tool-result-max)
            (format "\n[… %d more characters cut; ask for less]"
                    (- (length text) familiar-ask-tool-result-max)))))

(defun familiar-ask--get-buffer (name)
  "Return the buffer named NAME, or signal an error."
  (or (get-buffer name) (error "No buffer named %s" name)))

(declare-function ghostel-paste-string "ext:ghostel" (string))
(declare-function comint-delete-input "comint" ())
(defvar eshell-last-output-end)

(defun familiar-ask-insert-at-prompt (text)
  "Put TEXT at the prompt (or point) of the buffer asked from; don't run it."
  (let* ((origin (familiar-ask--origin-now))
         (buf (plist-get origin :buffer)))
    (unless (buffer-live-p buf) (error "The buffer asked from is gone"))
    (with-current-buffer buf
      (cond ((derived-mode-p 'ghostel-mode)
             ;; A bracketed paste: the shell edits it like typed input.
             (ghostel-paste-string text))
            ((derived-mode-p 'eshell-mode)
             (goto-char (point-max))
             (delete-region eshell-last-output-end (point-max))
             (insert text))
            ((derived-mode-p 'comint-mode)
             (goto-char (point-max))
             (comint-delete-input)
             (insert text))
            (t (save-excursion
                 ;; The marker: text typed there while the model thought
                 ;; has moved the place a number would still point at.
                 (goto-char (let ((marker (plist-get origin :marker)))
                              (if (and (markerp marker) (eq (marker-buffer marker) buf))
                                  marker
                                (plist-get origin :point))))
                 (insert text)))))
    (format "Inserted into %s, not run" (buffer-name buf))))

;; What the checkers say (the tool `diagnostics').

(declare-function flymake-start "flymake" (&optional deferred force))
(declare-function flymake-diagnostics "flymake" (&optional beg end))
(declare-function flymake-running-backends "flymake" ())
(declare-function flymake-reporting-backends "flymake" ())
(declare-function flymake-diagnostic-beg "flymake" (diag))
(declare-function flymake-diagnostic-type "flymake" (diag))
(declare-function flymake-diagnostic-text "flymake" (diag))
(declare-function flycheck-buffer "ext:flycheck" ())
(declare-function flycheck-running-p "ext:flycheck" ())
(declare-function flycheck-error-line "ext:flycheck" (err))
(declare-function flycheck-error-level "ext:flycheck" (err))
(declare-function flycheck-error-message "ext:flycheck" (err))
(defvar flycheck-current-errors)

(defvar-local familiar-ask--diagnostics-baseline nil
  "This buffer's diagnostics as last reported in full: (SEVERITY . MESSAGE)s.")

(defun familiar-ask--diagnostics (buf)
  "BUF's diagnostics as (LINE SEVERITY MESSAGE) lists in line order.
The symbol `none' when no checker is on there."
  (with-current-buffer buf
    ;; Trimmed: flymake of Emacs 32 puts a space before a text that has
    ;; neither origin nor code.
    (let ((flat (lambda (text)
                  (string-trim (replace-regexp-in-string "[\n\t ]+" " " (format "%s" text))))))
      (cond
       ((bound-and-true-p flymake-mode)
        (sort (mapcar (lambda (d)
                        (list (line-number-at-pos (flymake-diagnostic-beg d) t)
                              (string-remove-prefix ":" (format "%s" (flymake-diagnostic-type d)))
                              (funcall flat (flymake-diagnostic-text d))))
                      (flymake-diagnostics))
              (lambda (a b) (< (car a) (car b)))))
       ((bound-and-true-p flycheck-mode)
        (sort (mapcar (lambda (e)
                        (list (or (flycheck-error-line e) 0)
                              (format "%s" (flycheck-error-level e))
                              (funcall flat (flycheck-error-message e))))
                      flycheck-current-errors)
              (lambda (a b) (< (car a) (car b)))))
       (t 'none)))))

(defun familiar-ask--diagnostics-checking-p (buf)
  "Non-nil while a checker of BUF is still running."
  (with-current-buffer buf
    (cond ((bound-and-true-p flymake-mode)
           ;; "Running" is flymake's word for on; done is having reported.
           (seq-difference (flymake-running-backends) (flymake-reporting-backends)))
          ((bound-and-true-p flycheck-mode) (flycheck-running-p)))))

(defun familiar-ask--diagnostics-report (buf since)
  "The `diagnostics' tool's answer for BUF; SINCE as the tool describes."
  (let ((all (familiar-ask--diagnostics buf))
        (line (lambda (d) (format "%d: %s: %s" (nth 0 d) (nth 1 d) (nth 2 d)))))
    (cond
     ((eq all 'none)
      (format "No checker (flymake, flycheck) is on in %s" (buffer-name buf)))
     ((and (equal since "baseline")
           (local-variable-p 'familiar-ask--diagnostics-baseline buf))
      ;; By severity and message: an edit moves the lines.
      (let* ((before (copy-sequence (buffer-local-value 'familiar-ask--diagnostics-baseline buf)))
             (new (seq-remove (lambda (d)
                                (let ((key (cons (nth 1 d) (nth 2 d))))
                                  (when (member key before)
                                    (setq before (cl-remove key before :test #'equal :count 1))
                                    t)))
                              all)))
        (format "%d new, %d resolved, %d in all%s"
                (length new) (length before) (length all)
                (if new (concat ":\n" (mapconcat line (seq-take new 200) "\n")) ""))))
     (t
      (with-current-buffer buf
        (setq familiar-ask--diagnostics-baseline
              (mapcar (lambda (d) (cons (nth 1 d) (nth 2 d))) all)))
      (if all
          (format "%d in %s%s:\n%s" (length all) (buffer-name buf)
                  (if (equal since "baseline") " (no earlier report: this is the baseline)" "")
                  (mapconcat line (seq-take all 200) "\n"))
        (format "None in %s" (buffer-name buf)))))))

(defun familiar-ask--tool-diagnostics (callback &optional buffer since)
  "Check BUFFER again and call CALLBACK with its diagnostics.
BUFFER is a name (default: the buffer asked from); SINCE as the tool
`diagnostics' describes.  Waits for the checkers, five seconds at most."
  (let ((buf (cond ((and (stringp buffer) (not (string-empty-p buffer)))
                    (familiar-ask--get-buffer buffer))
                   ((buffer-live-p (plist-get (familiar-ask--origin-now) :buffer))
                    (plist-get (familiar-ask--origin-now) :buffer))
                   (t (error "Which buffer?  Name one"))))
        (tries 0)
        timer)
    (with-current-buffer buf
      (ignore-errors
        (cond ((bound-and-true-p flymake-mode) (flymake-start))
              ((bound-and-true-p flycheck-mode) (flycheck-buffer)))))
    (setq timer
          (run-at-time
           0.1 0.2
           (lambda ()
             (setq tries (1+ tries))
             (when (or (> tries 25)
                       (not (buffer-live-p buf))
                       (not (familiar-ask--diagnostics-checking-p buf)))
               (cancel-timer timer)
               (funcall callback
                        (if (buffer-live-p buf)
                            (familiar-ask--diagnostics-report buf since)
                          "The buffer is gone"))))))))

(defvar familiar-ask-tools
  (list
   (gptel-make-tool
    :name "eval_elisp" :category "familiar"
    :description "Evaluate an Emacs Lisp expression in the user's Emacs and return the printed value. Use for introspection (variables, modes, keymaps, packages) and, when the user asks for an action, to perform it."
    :args '((:name "expression" :type string :description "One elisp form"))
    :function (lambda (expression)
                ;; `read' of anything else asks in the minibuffer.
                (unless (stringp expression)
                  (error "The argument `expression' must be a string holding one form"))
                (let ((print-length 50) (print-level 6))
                  (format "%S" (eval (read expression) t))))
    :confirm t :include t)
   (gptel-make-tool
    :name "buffer_text" :category "familiar"
    :description "Text of an Emacs buffer (any buffer, file-visiting or not), optionally only lines START to END."
    :args '((:name "buffer" :type string :description "Buffer name")
            (:name "start" :type integer :description "First line (optional)" :optional t)
            (:name "end" :type integer :description "Last line (optional)" :optional t))
    :function (lambda (buffer &optional start end)
                (with-current-buffer (familiar-ask--get-buffer buffer)
                  (save-excursion
                    (save-restriction
                      (widen)
                      (let ((beg (if start (progn (goto-char (point-min)) (forward-line (1- start)) (point))
                                   (point-min)))
                            (fin (if end (progn (goto-char (point-min)) (forward-line end) (point))
                                   (point-max))))
                        (buffer-substring-no-properties beg (min fin (+ beg 40000))))))))
    :include t)
   (gptel-make-tool
    :name "list_buffers" :category "familiar"
    :description "All buffers: name, major mode, file, size."
    :args nil
    :function (lambda ()
                (mapconcat (lambda (b)
                             (with-current-buffer b
                               (format "%s\t%s\t%s\t%d" (buffer-name) major-mode
                                       (or buffer-file-name "-") (buffer-size))))
                           (seq-remove (lambda (b) (string-prefix-p " " (buffer-name b)))
                                       (buffer-list))
                           "\n"))
    :include t)
   (gptel-make-tool
    :name "describe" :category "familiar"
    :description "Documentation of an Emacs function, command or variable, its key bindings, and for variables the current value."
    :args '((:name "symbol" :type string :description "Symbol name"))
    :function (lambda (symbol)
                (let ((sym (intern-soft symbol)))
                  (unless sym (error "Unknown symbol %s" symbol))
                  (concat
                   (when (fboundp sym)
                     (format "Function %s%s:\n%s\n" sym
                             (if-let* ((keys (where-is-internal sym)))
                                 (format " (bound to %s)" (mapconcat #'key-description keys ", "))
                               "")
                             (or (documentation sym) "Undocumented")))
                   (when (boundp sym)
                     (let ((print-length 30) (print-level 4))
                       (format "Variable %s = %S\n%s\n" sym (symbol-value sym)
                               (or (documentation-property sym 'variable-documentation) "")))))))
    :include t)
   (gptel-make-tool
    :name "apropos" :category "familiar"
    :description "Commands, functions and variables whose names match a regexp (at most 60)."
    :args '((:name "pattern" :type string :description "Regexp"))
    :function (lambda (pattern)
                (let (out)
                  (mapatoms (lambda (s) (when (and (or (fboundp s) (boundp s))
                                                   (string-match-p pattern (symbol-name s)))
                                          (push (format "%s%s" s (if (commandp s) " (command)" "")) out))))
                  (string-join (seq-take (sort out #'string<) 60) "\n")))
    :include t)
   (gptel-make-tool
    :name "replace_in_buffer" :category "familiar"
    :description "Replace the exact text OLD with NEW in a buffer, as an undoable edit (works in buffers that visit no file). OLD must occur exactly once."
    :args '((:name "buffer" :type string :description "Buffer name")
            (:name "old" :type string :description "Exact text to replace")
            (:name "new" :type string :description "Replacement text"))
    :function (lambda (buffer old new)
                (with-current-buffer (familiar-ask--get-buffer buffer)
                  (save-excursion
                    (goto-char (point-min))
                    (let ((n (how-many (regexp-quote old) (point-min) (point-max))))
                      (unless (= n 1) (error "OLD occurs %d times, need exactly once" n)))
                    (search-forward old)
                    (replace-match new t t)
                    (format "Replaced in %s (undo with u / C-/ there)" buffer))))
    :confirm t)
   (gptel-make-tool
    :name "insert_at_prompt" :category "familiar"
    :description "Put TEXT (usually a shell command) where the user asked from, without running it, like Atuin's insert: at the prompt of a shell or terminal buffer (replacing what is typed there), else at point. Undoable."
    :args '((:name "text" :type string :description "Command or text to insert"))
    :function (lambda (text) (familiar-ask-insert-at-prompt text)))
   (gptel-make-tool
    :name "set_minibuffer" :category "familiar"
    :description "Replace the input of the minibuffer the user asked from (e.g. write orderless syntax into an M-x prompt). Only when the context shows an active minibuffer."
    :args '((:name "text" :type string :description "New minibuffer input"))
    :function (lambda (text)
                (let ((mb (plist-get (familiar-ask--origin-now) :minibuffer)))
                  (unless (and mb (buffer-live-p mb) (minibufferp mb))
                    (error "No minibuffer to write into"))
                  ;; It may have closed while the model thought (C-g, or RET).
                  (unless (minibufferp mb t)
                    (error "The minibuffer asked from is closed; nothing changed"))
                  (with-current-buffer mb
                    (delete-minibuffer-contents)
                    (insert text))
                  (when-let* ((win (get-buffer-window mb t)))
                    (with-selected-window win
                      (when (bound-and-true-p vertico-mode) (vertico--exhibit))))
                  (format "Minibuffer input is now %S" text))))
   (gptel-make-tool
    :name "diagnostics" :category "familiar"
    :description "What the editor's checkers (compilers, linters, language servers, through flymake or flycheck) report for a buffer, one per line as LINE: SEVERITY: MESSAGE. The buffer is checked again first. With since=\"baseline\": only what is new since your last call without it, and how many of those were resolved: call it once before editing and with since=\"baseline\" after, to see what your edit broke or fixed."
    :args '((:name "buffer" :type string :optional t
             :description "Buffer name (default: the buffer the user asked from)")
            (:name "since" :type string :optional t
             :description "\"baseline\": only the difference to the last full report"))
    :function #'familiar-ask--tool-diagnostics
    :async t :include t)
   (gptel-make-tool
    :name "notify_user" :category "familiar"
    :description "Send the user a desktop notification: when something long is done, or you need them. One short line; the answer itself still goes in your reply."
    :args '((:name "message" :type string :description "One short line"))
    :function (lambda (message)
                (funcall familiar-notify-function "familiar"
                         (truncate-string-to-width
                          (replace-regexp-in-string "[\n\t ]+" " " message) 200 nil nil "…"))
                "Shown to the user")))
  "Tools `familiar-ask' offers the model.")

;; Every result goes through `familiar-ask--cap': `describe' on a mode once
;; returned its whole keymap, hundreds of lines of tokens.
(defvar familiar-ask--capped-tools nil
  "Tools whose results are capped already.
Loading this file again (a live reload) must not wrap them a second time.")

(dolist (tool familiar-ask-tools)
  (unless (memq tool familiar-ask--capped-tools)
    (push tool familiar-ask--capped-tools)
    (let ((fn (gptel-tool-function tool)))
      (setf (gptel-tool-function tool)
            (lambda (&rest args)
              (let ((result (apply fn args)))
                (if (stringp result) (familiar-ask--cap result) result)))))))

;;;; The conversation buffer

(defvar familiar-ask-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'familiar-ask-ret)
    (define-key map (kbd "C-c C-c") #'familiar-ask-send-follow-up)
    (define-key map (kbd "<S-return>") #'newline)
    (define-key map (kbd "C-c C-k") #'familiar-ask-abort)
    (define-key map (kbd "C-c C-e") #'familiar-ask-export)
    (define-key map (kbd "C-c !") #'familiar-ask-apply)
    (define-key map (kbd "C-c $") #'familiar-ask-apply-first)
    (define-key map (kbd "C-c C-w") #'familiar-ask-raise)
    (define-key map (kbd "C-c +") #'familiar-ask-continue)
    (define-key map (kbd "C-c ?") #'familiar-conversation-menu)
    (define-key map (kbd "C-c C-n") #'familiar-ask-next-prompt)
    (define-key map (kbd "C-c C-p") #'familiar-ask-previous-prompt)
    (define-key map (kbd "C-c M-w") #'familiar-ask-copy-answer)
    map)
  "Keymap of `familiar-ask-mode'.")

(autoload 'familiar-conversation-menu "familiar-menu" nil t)

(define-minor-mode familiar-ask-mode
  "A `familiar-ask' conversation: RET at the end sends a follow-up."
  :lighter " ✦ask")

(declare-function +popup/raise "ext:popup" (window &optional arg))
(declare-function +popup-window-p "ext:popup" (&optional window))

(defun familiar-ask-raise ()
  "Show the conversation in a regular window, selected.
In it, or with it in a side window (a Doom popup): that window becomes a
regular one.  Not on screen (after an @echo answer): it takes this window."
  (interactive)
  (let* ((buf (if familiar-ask-mode (current-buffer)
                (or (get-buffer familiar-ask--buffer-name)
                    (user-error "No conversation yet"))))
         (win (get-buffer-window buf)))
    (cond ((and win (fboundp '+popup-window-p) (+popup-window-p win))
           (+popup/raise win))
          (win (select-window win))
          (t (switch-to-buffer buf)))))

(defun familiar-ask--prompt-move (n)
  "Move point by N headings of a prompt, back with a negative N.
Say so when there is none in that direction."
  (let ((start (point)) (left (abs n)))
    (while (and (> left 0)
                (if (> n 0)
                    (progn (end-of-line) (re-search-forward "^\\*\\* ." nil t))
                  (progn (beginning-of-line) (re-search-backward "^\\*\\* ." nil t))))
      (setq left (1- left)))
    (if (= left (abs n))
        (progn (goto-char start)
               (message (if (> n 0) "No prompt after this one" "No prompt before this one")))
      (beginning-of-line))))

(defun familiar-ask-next-prompt (&optional n)
  "Go to the next prompt of this conversation, or the Nth after point."
  (interactive "p")
  (familiar-ask--prompt-move (or n 1)))

(defun familiar-ask-previous-prompt (&optional n)
  "Go to the prompt before point in this conversation, or the Nth before."
  (interactive "p")
  (familiar-ask--prompt-move (- (or n 1))))

(defun familiar-ask-copy-answer ()
  "Copy the latest answer of this conversation.
What its tools returned, folded into it, is left out."
  (interactive)
  (with-current-buffer (familiar-ask--conversation-buffer)
    (let ((bounds (or (familiar-ask--last-answer-bounds)
                      (user-error "No answer yet"))))
      (kill-new (substring-no-properties (familiar-ask--answer-text bounds)))
      (message "Answer copied (%d characters)" (length (car kill-ring))))))

(defun familiar-ask-end-agent ()
  "End the agent process of this conversation.
The conversation stays, and so does the agent's memory of it: a follow-up
starts the process again and takes the session up.  An agent process
holds some hundred megabytes for as long as it runs."
  (interactive)
  (with-current-buffer (familiar-ask--conversation-buffer)
    (cond ((not (and familiar-ask--agent-session
                     (familiar-agent-live-p familiar-ask--agent-session)))
           (message "No agent process runs for it"))
          (familiar-ask--agent-turn
           (user-error "It is answering: stop the answer first (%s)"
                       (substitute-command-keys "\\[familiar-ask-abort]")))
          (t (familiar-ask--agent-stop)
             (message "Its agent process ended; a follow-up starts it again")))))

(defun familiar-ask-cycle-auto-scroll ()
  "Change how windows follow an answer: at its end, always, never.
Sets `familiar-ask-auto-scroll' for this Emacs session; customize it to
keep the choice."
  (interactive)
  (setq familiar-ask-auto-scroll
        (pcase familiar-ask-auto-scroll ('tail t) ('t nil) (_ 'tail)))
  (message "A window follows the answer: %s"
           (pcase familiar-ask-auto-scroll
             ('tail "while its cursor is at the end") ('t "always") (_ "never"))))

(defun familiar-ask--send-with-model (model)
  "`gptel-send' here, answered by MODEL (BACKEND . MODEL) if non-nil."
  (if model
      (let ((gptel-backend (car model))
            (gptel-model (cdr model)))
        (gptel-send))
    (gptel-send)))

(defun familiar-ask--send-here ()
  "Send the follow-up typed at the end of this conversation.
An @model in it picks who answers, as in the M-ß prompt."
  ;; Under a bare "**" (a file tidied as it was saved) it is one as well.
  (save-excursion
    (goto-char (point-max))
    (when (re-search-backward "^\\*\\*\\(?: \\|$\\)" nil t)
      (forward-char 2)
      (when (eolp) (insert " "))))
  (let* ((spec (save-excursion
                 (goto-char (point-max))
                 (and (re-search-backward "^\\*\\* " nil t)
                      (re-search-forward "\\(?:^\\|[ \t]\\)@model\\(?::\\(\\S-+\\)\\)?\\(?:[ \t]\\|$\\)" nil t)
                      (prog1 (or (match-string 1) t)
                        (replace-match " ")))))
         (model (and spec (familiar-ask--resolve-model spec))))
    (goto-char (point-max))
    (let* ((start (save-excursion (re-search-backward "^\\*\\* " nil t) (+ (point) 3)))
           (typed (string-trim (buffer-substring-no-properties start (point-max))))
           (mentions (familiar-ask--mentions typed (familiar-ask--directory familiar-ask--origin)))
           (names (mapcar (lambda (m) (plist-get m :text)) mentions))
           ;; @agent / @api in the follow-up change who answers from here on.
           (effort (familiar-ask--take-effort (familiar-ask--mask typed names)))
           (familiar-ask--turn-effort (cdr effort))
           (words (familiar-ask--keywords (car effort)))
           (backend (familiar-ask--backend-for (cdr words) model familiar-ask--backend))
           (tools (mapcan (lambda (f) (copy-sequence (funcall f (cdr words) familiar-ask--origin)))
                          familiar-ask-turn-tools-functions))
           (attached (progn (when (and (eq backend 'agent) familiar-ask--agent-turn)
                              (user-error "The agent is still answering; C-c C-k stops it"))
                            (familiar-ask--attach mentions)))
           (images (familiar-ask--attached-images attached)))
      ;; An @server named here brings its tools; one named before keeps them.
      (when tools (setq-local gptel-tools (append familiar-ask-tools tools)))
      (cond ((eq (car model) 'agent)
             (familiar-ask--hand-off
              typed (cdr model)
              (plist-put (copy-sequence familiar-ask--origin) :attached attached)))
            ((eq backend 'agent)
             (pcase-let ((`(,text . ,tier) (familiar-ask--take-tier (car words))))
               (familiar-ask--insert-attached attached)
               (familiar-ask--agent-send (current-buffer) (familiar-ask--unmask text names)
                                         (familiar-ask--agent-model model tier)
                                         nil nil (append images attached))))
            (t
             ;; gptel sends the buffer: the words it doesn't know come out.
             (when (or (cdr words) (cdr effort))
               (delete-region start (point-max))
               (insert (familiar-ask--unmask (car words) names)))
             (familiar-ask--insert-attached attached)
             (when images (setq-local gptel-track-media t))
             (setq familiar-ask--backend 'api)
             (familiar-ask--send-with-model model)))
      (familiar-ask--say-attached attached))))

(defun familiar-ask--insert-attached (attached)
  "Put ATTACHED under the follow-up at the end of this conversation, folded."
  (when attached
    (goto-char (point-max))
    (skip-chars-backward " \t\n")
    (delete-region (point) (point-max))
    (insert "\n")
    (let ((beg (point)))
      (insert (mapconcat (lambda (file) (format "[[file:%s]]\n" (abbreviate-file-name file)))
                         (familiar-ask--attached-images attached) "")
              (familiar-ask--attached-block attached))
      (familiar-ask--fold-blocks beg))
    (goto-char (point-max))))

(defun familiar-ask--fold-blocks (beg)
  "Fold the blocks from BEG on: they're for the model, you know them."
  (save-excursion
    (goto-char beg)
    (while (re-search-forward "^#\\+begin_\\(\\S-+\\)" nil t)
      (let ((end (format "^#\\+end_%s" (regexp-quote (match-string 1)))))
        (org-fold-hide-block-toggle t)
        (re-search-forward end nil t)))))

(defun familiar-ask-send-follow-up ()
  "Send the follow-up typed under the last prompt heading, from anywhere.
RET only sent with point at the very end, and evil's or Org's RET may
win over this mode's map;
\\<familiar-ask-mode-map>\\[familiar-ask-send-follow-up] is free in both."
  (interactive)
  (goto-char (point-max))
  (skip-chars-backward " \t\n")
  (if (looking-back "^\\*+ *" (line-beginning-position))
      (user-error "Type the follow-up after the last ** first")
    (goto-char (point-max))
    (familiar-ask--send-here)))

(defun familiar-ask-ret ()
  "Send a follow-up when point is in the last, unanswered prompt; else newline."
  (interactive)
  (if (and (eobp) (not (looking-back "^\\*+ *\\|\\`\\s-*" (line-beginning-position))))
      (familiar-ask--send-here)
    (newline)))

(defvar-local familiar-ask--last-tokens nil "Tokens of the last answer.")
(defvar-local familiar-ask--last-cost nil "Cost of the last answer.")

(defvar-local familiar-ask--last-model nil
  "The model that answered last (an @preset may differ from `gptel-model').")

(defun familiar-ask--header-line ()
  "Model of the last answer, prompt count, cost and start of this conversation."
  (format " ✦ familiar-ask  ·  %s%s  ·  %s  ·  %s%s"
          (or familiar-ask--last-model gptel-model)
          (concat
           (cond (familiar-ask--agent-turn "  ·  agent, answering…")
                 ((eq familiar-ask--backend 'agent)
                  (if familiar-ask--agent-billed "  ·  agent, billed to an API key" "  ·  agent"))
                 (t ""))
           (if familiar-ask--queue
               (format "  ·  %d asked next" (length familiar-ask--queue))
             ""))
          (let ((n (how-many "^\\*\\* ." (point-min) (point-max))))
            (format "%d prompt%s" n (if (= n 1) "" "s")))
          ;; On the subscription nothing is spent: how much of it is used.
          (if-let* (((eq familiar-ask--backend 'agent))
                    (limit (familiar-ask--limit-text)))
              (if (> familiar-ask--cost 0) (format "$%.4f  ·  %s" familiar-ask--cost limit) limit)
            (format "$%.4f" familiar-ask--cost))
          (if buffer-file-name
              (format-time-string "  ·  since %F %R"
                                  (date-to-time (replace-regexp-in-string
                                                 "\\`\\(....\\)\\(..\\)\\(..\\)-\\(..\\)\\(..\\)\\(..\\)\\'"
                                                 "\\1-\\2-\\3 \\4:\\5:\\6"
                                                 (file-name-base buffer-file-name))))
            "")))

(defvar familiar-ask--menu-hint nil
  "(KEYMAP . STRING): the header line's pointer to the menu, for KEYMAP.
Worked out once for a state of `familiar-ask-mode-map', not on every
redisplay.")

(defvar familiar-ask--header-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [header-line mouse-1] #'familiar-conversation-menu)
    map)
  "What a click on the header line's pointer to the menu does.")

(defun familiar-ask--menu-hint ()
  "The start of the header line: the key of this conversation's menu.
A click on it opens the menu too."
  (let ((keys (copy-sequence (cdr familiar-ask-mode-map))))
    (unless (equal (car familiar-ask--menu-hint) keys)
      (setq familiar-ask--menu-hint
            (cons keys
                  (when-let* ((key (where-is-internal 'familiar-conversation-menu
                                                      familiar-ask-mode-map t)))
                    (concat " "
                            (propertize (format "%s menu" (key-description key))
                                        'face 'help-key-binding
                                        'mouse-face 'highlight
                                        'help-echo "mouse-1: what can be done in this conversation"
                                        'local-map familiar-ask--header-line-map)
                            " ")))))
    (or (cdr familiar-ask--menu-hint) "")))

(defun familiar-ask--setup (buf)
  "Make BUF a familiar-ask conversation."
  (with-current-buffer buf
    (unless (derived-mode-p 'org-mode) (org-mode))
    ;; Among minor modes the one loaded last wins RET: evil-org's, or ours.
    (when (fboundp 'evil-local-set-key)
      (evil-local-set-key 'insert (kbd "RET") #'familiar-ask-ret))
    ;; The model's prose isn't yours to spell- or style-check.
    (dolist (mode '(jinx-mode flyspell-mode writegood-mode))
      (when (and (boundp mode) (symbol-value mode)) (funcall mode -1)))
    ;; The header line is ours (model, prompts, cost); gptel's status
    ;; ("Waiting…", "Ready") goes to the mode line instead.
    (setq-local gptel-use-header-line nil)
    ;; First: turning it on restores saved state, which would undo the below.
    ;; A fresh conversation has none to restore, and gptel said so on every
    ;; ask ("Could not activate gptel backend \"nil\"!"): skip it there.
    (if (save-excursion (goto-char (point-min)) (re-search-forward "^[ \t]*:GPTEL_" nil t))
        (gptel-mode 1)
      (cl-letf (((symbol-function 'gptel--restore-state) #'ignore))
        (gptel-mode 1)))
    (familiar-adopt-models)
    (setq-local gptel-model (alist-get familiar-ask-tier familiar-models)
                gptel-backend (or familiar-backend gptel-backend)
                gptel-system-prompt familiar-ask-system
                gptel-tools familiar-ask-tools
                gptel-use-tools t
                gptel-confirm-tool-calls familiar-ask-confirm-tools
                gptel-cache t
                gptel-include-tool-results 'auto
                ;; Shown, it's mostly empty blocks; the answer is what matters.
                gptel-include-reasoning nil
                ;; Models write Markdown however asked (Haiku did); gptel
                ;; converts it.  Asking for Org *and* converting garbles both.
                gptel-org-convert-response t
                gptel-prompt-prefix-alist '((org-mode . "** "))
                gptel-response-prefix-alist '((org-mode . "")))
    (familiar-ask-mode 1)
    ;; After gptel's mode: its completion of presets would be asked first.
    (familiar-ask--follow-up-setup)
    ;; Reopened: a follow-up stays with whoever answered last.
    (unless familiar-ask--backend
      (setq familiar-ask--backend (familiar-ask--kept-backend)))
    (add-hook 'gptel-post-response-functions #'familiar-ask--after-response nil t)
    ;; Follow the answer as it streams, if wanted.
    (add-hook 'gptel-post-stream-hook #'familiar-ask--follow-stream nil t)
    ;; % doubled: a header line reads %-constructs in what :eval returns
    ;; ("56% of the week's window" showed as "56of …").
    (setq header-line-format
          ;; The pointer to the menu first: the line is long, and what is
          ;; at its end is cut off in a narrow window.
          '((:eval (familiar-ask--menu-hint))
            (:eval (string-replace "%" "%%" (familiar-ask--header-line)))))
    buf))

(defun familiar-ask--new-buffer ()
  "A fresh conversation, saved under `familiar-ask-directory'."
  (when-let* ((old (get-buffer familiar-ask--buffer-name)))
    (with-current-buffer old
      ;; Saved and idle (streaming leaves it modified): `familiar-ask-sessions'
      ;; reopens it, so with fresh asks the default they don't pile up.
      (if (and buffer-file-name (not (buffer-modified-p)))
          (kill-buffer old)
        (rename-buffer (generate-new-buffer-name "*familiar-ask (old)*")))))
  (let ((buf (get-buffer-create familiar-ask--buffer-name)))
    (with-current-buffer buf
      (make-directory familiar-ask-directory t)
      ;; Visit the file without renaming the buffer, so the popup rule holds.
      (setq buffer-file-name (expand-file-name (format-time-string "%Y%m%d-%H%M%S.org")
                                               familiar-ask-directory))
      (insert (format "#+title: familiar-ask %s\n\n" (format-time-string "%F %R"))))
    (familiar-ask--setup buf)))

(defconst familiar-ask--echo-instruction
  "(Answer in one to three short lines of plain text, no lists or code blocks: it is shown in the echo area.)"
  "Added to an @echo prompt; not part of what the user asked.")

(defvar-local familiar-ask--echo nil
  "Non-nil when the answer being written goes to the echo area (@echo).")

(defvar-local familiar-ask--stream-end nil
  "Up to where the answer over the API has been followed, a marker.")

(defvar-local familiar-ask--stream-now nil
  "Where the answer over the API ends now, a marker.")

(defvar-local familiar-ask--follow-timer nil
  "The timer that lets the windows follow the pieces inserted since.")

(defun familiar-ask--mend-heading ()
  "Leave this conversation at its empty \"** \", for the next prompt.
What tidies a file as it is saved (ws-butler, `require-final-newline')
takes the space and adds a line: a follow-up typed there was no turn of
its own, and the question before it was asked again."
  (save-excursion
    (goto-char (point-max))
    (skip-chars-backward " \t\n")
    (when (and (looking-back "^\\*\\*" (line-beginning-position))
               (not (equal (buffer-substring-no-properties (point) (point-max)) " ")))
      (let ((windows (seq-filter (lambda (w) (>= (window-point w) (point)))
                                 (get-buffer-window-list nil nil t)))
            (inhibit-read-only t))
        ;; The file is as it was saved.
        (with-silent-modifications
          (delete-region (point) (point-max))
          (insert " "))
        (dolist (window windows) (set-window-point window (point-max)))))))

(defun familiar-ask--after-response (_beg _end)
  "Save the conversation (next tick: after the converter flush below).
gptel itself leaves the next prompt heading (`gptel-prompt-prefix-alist')."
  (let ((buf (current-buffer)))
    (when (markerp familiar-ask--stream-end)
      (set-marker familiar-ask--stream-end nil)
      (setq familiar-ask--stream-end nil))
    ;; What was asked meanwhile (`familiar-ask-continue'), after the
    ;; saving below.  An answer over the API only: the end of an agent's
    ;; turn asks its own, and not after the answer was stopped.
    (unless (eq familiar-ask--backend 'agent)
      (run-at-time 0.1 nil (lambda () (familiar-ask--queue-next buf))))
    (run-at-time 0 nil (lambda ()
                         (when (buffer-live-p buf)
                           (with-current-buffer buf
                             (familiar-ask--align-tables)
                             (familiar-ask--mend-emphasis)
                             (familiar-ask--mend-links)
                             (when-let* ((bounds (familiar-ask--last-answer-bounds)))
                               ;; One that fails must not keep the answer from being saved.
                               (with-demoted-errors "familiar: %S"
                                 (run-hook-with-args 'familiar-ask-answer-functions (car bounds) (cdr bounds))))
                             ;; Who answered, for when it is reopened.
                             (when-let* ((backend familiar-ask--backend)
                                         (name (symbol-name backend))
                                         ((not (equal name (familiar-ask--agent-property
                                                            "FAMILIAR_BACKEND")))))
                               (familiar-ask--agent-property "FAMILIAR_BACKEND" name))
                             (let ((save-silently t) (inhibit-message t)) (save-buffer))
                             (familiar-ask--mend-heading)
                             (when (fboundp 'familiar-history-record)
                               (familiar-ask--history))
                             (unless (or familiar-ask--echo
                                         (get-buffer-window buf 'visible))
                               (setq familiar-ask--unseen t)
                               (cl-pushnew buf familiar-ask--watched)
                               (force-mode-line-update t))
                             (when familiar-ask--echo
                               (setq familiar-ask--echo nil)
                               (familiar-ask--echo-answer))))))))

(defun familiar-ask--answer-text (bounds)
  "The answer between BOUNDS, without its folded tool blocks."
  (string-trim
   (replace-regexp-in-string
    "^[ \t]*#\\+begin_tool\\(?:.\\|\n\\)*?#\\+end_tool[ \t]*\n?" ""
    (buffer-substring (car bounds) (cdr bounds)))))

(defun familiar-ask--history ()
  "Record the latest turn in the familiar history, linked to this conversation."
  (when-let* ((turn (familiar-ask--last-turn)))
    (let* ((heading (plist-get turn :title))
           (title (replace-regexp-in-string "  \\[[^]]*\\]\\'" "" heading))
           (body (save-excursion
                   (goto-char (plist-get turn :heading))
                   (buffer-substring-no-properties
                    (min (line-beginning-position 2) (plist-get turn :prompt-end))
                    (plist-get turn :prompt-end)))))
      (familiar-history-record
       :prompt (string-trim (string-replace familiar-ask--echo-instruction ""
                                            (concat title "\n" body)))
       :answer (substring-no-properties (familiar-ask--answer-text (plist-get turn :answer)))
       :task 'ask :model familiar-ask--last-model
       :tokens familiar-ask--last-tokens :cost familiar-ask--last-cost
       :link (and buffer-file-name
                  (format "[[file:%s::*%s][conversation]]"
                          (abbreviate-file-name buffer-file-name) heading))))))

(defun familiar-ask--align-tables ()
  "Align the Org tables of the latest answer.
Models write them unaligned (or as Markdown, which gptel converts row by
row); aligned they read as tables.  The rows stay part of the answer
\(text property `gptel'), which `familiar-ask--last-turn' finds it by."
  (when-let* ((bounds (familiar-ask--last-answer-bounds)))
    (save-excursion
      (goto-char (car bounds))
      (let ((end (copy-marker (cdr bounds) t)))
        (while (re-search-forward "^[ \t]*|" end t)
          (let ((prop (get-text-property (point) 'gptel))
                (beg (copy-marker (line-beginning-position))))
            (if (not (org-at-table-p))
                (forward-line 1)
              (ignore-errors (org-table-align))
              (goto-char (org-table-end))
              (when prop (put-text-property beg (point) 'gptel prop)))))
        (set-marker end nil)))))

(defun familiar-ask--mend-links ()
  "Make Org links of the Markdown links in the latest answer.
gptel's converter leaves them.  Web and mail addresses, and files by their
full name, with a line (FILE:12, FILE#L12) if they have one."
  (when-let* ((bounds (familiar-ask--last-answer-bounds)))
    (save-excursion
      (goto-char (car bounds))
      (let ((end (copy-marker (cdr bounds) t)))
        (while (re-search-forward
                "\\(\\[\\([^][\n]+\\)\\](\\(\\(?:https?://\\|mailto:\\|~?/\\)[^() \t\n]*\\(?:([^() \t\n]*)[^() \t\n]*\\)*\\))\\)" end t)
          (let* ((beg (match-beginning 1)) (after (match-end 1)) (text (match-string-no-properties 2))
                 (target (match-string-no-properties 3)) (properties (text-properties-at beg)))
            (unless (or (eq (char-before beg) ?!)
                        (org-in-block-p '("src" "example" "tool"))
                        (save-excursion
                          (goto-char beg)
                          (memq (org-element-type (org-element-context)) '(code verbatim inline-src-block link))))
              (when (string-match "\\`\\(~?/.+?\\)\\(?:\\(?::\\|#L\\)\\([0-9]+\\)[-:0-9L]*\\)?\\'" target)
                (setq target (concat "file:" (match-string 1 target)
                                     (if (match-string 2 target) (concat "::" (match-string 2 target)) ""))))
              (goto-char beg)
              (delete-region beg after)
              (insert (apply #'propertize (format "[[%s][%s]]" target text) properties)))))
        (set-marker end nil)))))

(defun familiar-ask--mend-emphasis ()
  "Close the italics of the latest answer that gptel's converter left open.
Its streaming converter (0.9.9, 9fdb902) takes an opening * for emphasis
only after whitespace, a closing one after anything: \"(*Prunus avium*)\"
arrived as \"(*Prunus avium/)\", which Org reads as bold from there to the
next star.  The opening star after a bracket or a quotation mark becomes
the slash it was meant to be; source blocks and code are left alone."
  (when-let* ((bounds (familiar-ask--last-answer-bounds)))
    (save-excursion
      (goto-char (car bounds))
      (let ((end (copy-marker (cdr bounds) t)))
        (while (re-search-forward
                "[([{\"'“„‘«]\\(\\*\\)[^*/ \t\n]\\(?:[^*/\n]*[^*/ \t\n]\\)?/\\(?:[^[:alnum:]/]\\|$\\)"
                end t)
          (let ((star (match-beginning 1)) (after (match-end 1)))
            (goto-char after)
            (unless (or (org-in-block-p '("src" "example"))
                        (save-match-data
                          (memq (org-element-type (org-element-context))
                                '(code verbatim inline-src-block))))
              (goto-char star)
              (let ((props (text-properties-at star)))
                (delete-char 1)
                (insert (apply #'propertize "/" props)))
              (goto-char after))))
        (set-marker end nil)))))

(defun familiar-ask--echo-label ()
  "Who wrote an @echo answer: familiar and the model, for the echo area."
  (propertize (format "✦ familiar · %s:" (or familiar-ask--last-model gptel-model))
              'face 'shadow))

(defun familiar-ask--echo-answer ()
  "Show the latest answer in the echo area, as Org displays it.
After who wrote it (familiar and the model), so it isn't taken for Emacs's own."
  (when-let* ((bounds (familiar-ask--last-answer-bounds)))
    (font-lock-ensure (car bounds) (cdr bounds))
    (let ((text (familiar-ask--answer-text bounds))
          (message-truncate-lines nil))
      ;; Faces stay; org-indent's prefixes would indent the echo area.
      (remove-list-of-text-properties 0 (length text) '(line-prefix wrap-prefix) text)
      (message "%s %s" (familiar-ask--echo-label)
               (if (string-empty-p text) "(no answer)" text)))))


;; gptel's streaming Markdown→Org converter holds back a trailing `*' (or
;; backtick) until more text shows whether it's emphasis or bold, and never
;; flushes it when the answer ends there: "*Magit*" became "/Magit".  Feed
;; it a final newline when the response is done and insert what comes out.
;; Added after the converter's own cleanup, so it runs first (add-hook
;; prepends) while the converter's buffer still exists.
(defun familiar-ask--flush-converter-a (convert start-marker)
  "Call CONVERT with START-MARKER; flush the converter when the answer ends."
  (let ((converter (funcall convert start-marker)) flush)
    (setq flush
          (lambda (beg end)
            (when (and (equal beg (marker-position start-marker))
                       (eq (current-buffer) (marker-buffer start-marker)))
              (remove-hook 'gptel-post-response-functions flush)
              (let ((tail (string-trim-right (or (ignore-errors (funcall converter "\n")) "")
                                             "\n")))
                (unless (string-empty-p tail)
                  (save-excursion (goto-char end) (insert tail)))))))
    (add-hook 'gptel-post-response-functions flush)
    converter))
(advice-add 'gptel--stream-convert-markdown->org :around #'familiar-ask--flush-converter-a)
;; Spend: every turn of an ask conversation lands in familiar's ledger.
(defun familiar-ask--record-a (tokens &optional _tokens-full)
  "Record an ask turn's TOKENS in familiar's ledger."
  (when (and tokens (bound-and-true-p familiar-ask-mode))
    ;; The request's model: an @preset in the prompt overrides `gptel-model'.
    (setq familiar-ask--last-model
          (or (and gptel--fsm-last (plist-get (gptel-fsm-info gptel--fsm-last) :model))
              gptel-model))
    (setq familiar-ask--last-tokens tokens
          familiar-ask--last-cost (familiar--record familiar-ask--last-model 'ask tokens nil
                                                    (familiar--ledger-project)))
    (cl-incf familiar-ask--cost familiar-ask--last-cost)))
(advice-add 'gptel--update-token-usage :after #'familiar-ask--record-a)

;;;; Applying a suggestion

(defun familiar-ask--last-turn ()
  "The latest answered turn, or nil.
A plist (:heading POS :title STRING :prompt-end POS :answer (BEG . END)).
The answer is what gptel wrote (text property `gptel': response, tool
calls); a follow-up typed in the conversation has no context block, so
\"after the last #+end_context\" took the turn before it.  Without the
property (an older saved conversation), the answer starts after the context."
  (save-excursion
    (goto-char (point-max))
    (let ((end (if (re-search-backward "^\\*\\* *$" nil t) (point) (point-max))))
      (goto-char end)
      (when (re-search-backward "^\\*\\* \\(.*\\)$" nil t)
        (let* ((heading (point))
               (title (match-string-no-properties 1))
               (context (save-excursion
                          (and (re-search-forward "^#\\+begin_context$" end t)
                               (match-beginning 0))))
               (answer (let ((p (next-single-property-change heading 'gptel nil end)))
                         (cond ((and (< p end) (get-text-property p 'gptel)) p)
                               ((get-text-property heading 'gptel) heading)
                               (context (save-excursion
                                          (goto-char context)
                                          (and (re-search-forward "^#\\+end_context$" end t)
                                               (line-beginning-position 2))))))))
          (when answer
            (list :heading heading :title title
                  :prompt-end (min answer (or context answer))
                  :answer (cons answer end))))))))

(defun familiar-ask--last-answer-bounds ()
  "Start and end of the latest answer (see `familiar-ask--last-turn')."
  (plist-get (familiar-ask--last-turn) :answer))

(defun familiar-ask-suggestions ()
  "What the latest answer suggests, in order: a list of (KIND VALUE LABEL).
KIND is `command', `keys', `elisp' or `shell'."
  (when-let* ((bounds (familiar-ask--last-answer-bounds)))
    (let (out)
      (save-excursion
        (goto-char (car bounds))
        (while (re-search-forward
                "^[ \t]*#\\+begin_src[ \t]+\\([^ \t\n]+\\).*\n\\(\\(?:.*\n\\)*?\\)[ \t]*#\\+end_src\\|\\([~=]\\)\\([^~=\n]+\\)\\3"
                (cdr bounds) t)
          (let ((lang (match-string-no-properties 1))
                (body (match-string-no-properties 2))
                ;; ~code~ from the model, =code= from gptel's Markdown conversion.
                (code (match-string-no-properties 4)))
            (cond
             (lang
              (cond ((member lang '("elisp" "emacs-lisp"))
                     (push (list 'elisp body (concat "eval: " (string-trim (car (split-string body "\n"))))) out))
                    ((member lang '("sh" "bash" "shell" "zsh" "eshell"))
                     (push (list 'shell (string-trim body) (concat "at prompt: " (string-trim body))) out))))
             ((and (intern-soft code) (commandp (intern-soft code)))
              (push (list 'command (intern-soft code) (concat "M-x " code)) out))
             ((and (string-match-p "\\`\\(?:\\(?:[CMSsHA]-\\)+\\S-+\\|SPC\\)\\(?: \\S-+\\)*\\'" code)
                   (ignore-errors (key-valid-p code)))
              (push (list 'keys code (concat "keys: " code)) out))))))
      (delete-dups (nreverse out)))))

(defun familiar-ask--apply (suggestion)
  "Carry out SUGGESTION, (KIND VALUE LABEL), where the question was asked."
  (let* ((origin familiar-ask--origin)
         (buf (plist-get origin :buffer))
         (win (and (buffer-live-p buf) (get-buffer-window buf t))))
    (unless (buffer-live-p buf) (user-error "The buffer asked from is gone"))
    (pcase-let ((`(,kind ,value ,label) suggestion))
      (when win (select-window win))
      (with-current-buffer buf
        (pcase kind
          ('command (call-interactively value))
          ('keys (execute-kbd-macro (kbd value)))
          ('elisp (message "%S" (eval (read (format "(progn %s)" value)) t)))
          ('shell (familiar-ask-insert-at-prompt value))))
      (message "Applied: %s" label))))

(defun familiar-ask-apply (&optional first)
  "Apply a suggestion from the latest answer, picked; with FIRST the first one."
  (interactive)
  (let* ((suggestions (or (familiar-ask-suggestions)
                          (user-error "Nothing runnable in the latest answer")))
         (pick (if (or first (null (cdr suggestions)))
                   (car suggestions)
                 (let ((labels (mapcar #'caddr suggestions)))
                   (nth (cl-position (completing-read "Apply: " labels nil t nil nil (car labels))
                                     labels :test #'equal)
                        suggestions)))))
    (familiar-ask--apply pick)))

(defun familiar-ask-apply-first ()
  "Apply the first suggestion of the latest answer."
  (interactive)
  (familiar-ask-apply t))

;;;; Prompting

;; @fast, @smart, @deep anywhere in a prompt pick the model for that turn.
(dolist (tier familiar-models)
  (gptel-make-preset (car tier)
    :description (format "familiar-ask on %s" (cdr tier))
    :model (cdr tier)))


;;;; @model: who answers this turn

(defun familiar-ask--model-choices ()
  "What @model can pick, as an alist.
\(LABEL . (BACKEND . MODEL)) for every model of every gptel backend, and
\(LABEL . (agent . TARGET)) for each coding agent running now
\(`familiar-handoff-targets', clipboard aside)."
  (append
   (cl-loop for (name . backend) in gptel--known-backends
            nconc (cl-loop for model in (gptel-backend-models backend)
                           collect (cons (format "%s:%s" name model) (cons backend model))))
   (cl-loop for (target . props) in familiar-handoff-targets
            unless (eq target 'clipboard)
            when (ignore-errors (funcall (plist-get props :available)))
            collect (cons (format "agent:%s" target) (cons 'agent target)))
   ;; The coding agent's own models (the subscription answers).
   (mapcar (lambda (name) (cons (format "subscription:%s" name) (cons 'claude name)))
           (delete-dups (append familiar-ask-agent-models
                                (mapcar (lambda (tier) (symbol-name (cdr tier)))
                                        familiar-models))))))

(defun familiar-ask--model-spec (prompt)
  "PROMPT without its @model, and what it asked for: (TEXT . SPEC).
SPEC is nil without @model, t for a bare @model (pick one), else the NAME
of @model:NAME."
  (if (string-match "\\(?:^\\|[ \t]+\\)@model\\(?::\\(\\S-+\\)\\)?\\(?:[ \t]+\\|$\\)" prompt)
      (cons (string-trim (replace-match " " t t prompt))
            (or (match-string 1 prompt) t))
    (cons prompt nil)))

(defun familiar-ask--resolve-model (spec)
  "The (BACKEND . MODEL) or (agent . TARGET) SPEC names, asking for t.
NAME may be a label of `familiar-ask--model-choices' or its part after the
colon: a model name (the current backend's first) or an agent."
  (let ((choices (familiar-ask--model-choices))
        (current (or familiar-backend gptel-backend)))
    (if (eq spec t)
        (cdr (assoc (completing-read "Answer with: " choices nil t) choices))
      (or (cdr (assoc spec choices))
          (let ((matches (seq-filter (lambda (c) (equal (cadr (split-string (car c) ":")) spec))
                                     choices)))
            (cdr (or (seq-find (lambda (c) (eq (cadr c) current)) matches)
                     (car matches))))
          (user-error "%s: no model or agent named %s" "@model" spec)))))

(defun familiar-ask--model-capf ()
  "Complete the NAME of @model:NAME in the prompt."
  (when (looking-back "@model:\\(\\S-*\\)" (line-beginning-position))
    (let ((choices (familiar-ask--model-choices)))
      (list (match-beginning 1) (point)
            (delete-dups (mapcar (lambda (c) (cadr (split-string (car c) ":"))) choices))
            :annotation-function
            (lambda (name)
              (when-let* ((c (seq-find (lambda (c) (equal (cadr (split-string (car c) ":")) name))
                                       choices)))
                (concat "  " (car (split-string (car c) ":")))))
            :company-kind
            (lambda (name)
              (if (seq-some (lambda (c) (and (eq (cadr c) 'agent)
                                             (equal (cadr (split-string (car c) ":")) name)))
                            choices)
                  'interface
                'magic))
            ;; Offered at once after the colon: who there is, is the question.
            :company-prefix-length t
            :exclusive 'no))))

(defun familiar-ask--hand-off (prompt target origin)
  "Hand PROMPT and the context at ORIGIN to the running agent TARGET."
  (let ((props (alist-get target familiar-handoff-targets))
        (buf (plist-get origin :buffer)))
    (funcall (plist-get props :send)
             (concat prompt (familiar-ask--attached-text origin)
                     (when-let* ((text (plist-get origin :region-text)))
                       (format "\n\nSelected, a rectangle:\n```\n%s\n```" text))
                     (when (buffer-live-p buf)
                       (concat "\n\n"
                               (with-current-buffer buf
                                 ;; A selection taken out of the prompt.
                                 (let ((mark-active (and mark-active
                                                         (or (plist-get origin :region)
                                                             (not (plist-get origin :region-token))))))
                                   (save-excursion
                                     (goto-char (or (plist-get origin :point) (point)))
                                     (familiar-handoff-context))))))))
    (message "familiar: asked %s" target)))

;;;; @agent: the coding agent answers, on the subscription

;; The same conversation buffer, the same turn (heading, context block), the
;; same things afterwards (saving, history, echo, apply, export): only who
;; writes the answer differs.  What the agent writes carries gptel's own
;; text property, so gptel saves it and, should a later turn go to the API,
;; sends it as what the assistant said.

(declare-function familiar-agent-start "familiar-agent" (&rest args))
(declare-function familiar-agent-prompt "familiar-agent" (session text handler &optional images))
(declare-function familiar-agent-cancel "familiar-agent" (session))
(declare-function familiar-agent-stop "familiar-agent" (session))
(declare-function familiar-agent-live-p "familiar-agent" (session))
(declare-function familiar-agent-busy-p "familiar-agent" (session))
(declare-function familiar-agent-available-p "familiar-agent" (&optional transport))
(declare-function familiar-agent-session-id "familiar-agent" (session))
(declare-function familiar-agent-session-model "familiar-agent" (session))
(declare-function familiar-agent-session-directory "familiar-agent" (session))
(declare-function familiar-agent-session-effort "familiar-agent" (session))
(declare-function familiar-agent-adopt "familiar-agent" (session owner))
(declare-function familiar-agent-busy-p "familiar-agent" (session))
(declare-function familiar-agent-tools-withdraw "familiar-agent-tools" (offer))
(declare-function gptel--stream-convert-markdown->org "gptel-org" (start-marker))
(declare-function familiar-agent-tools-offer "familiar-agent-tools" (tools &rest args))
(declare-function familiar-agent-tools-withdraw "familiar-agent-tools" (offer))
(declare-function familiar-agent-tools-options "familiar-agent-tools" (transport offer))
(defvar familiar-agent-transport)
(declare-function familiar-agent-tools-names "familiar-agent-tools" (offer))
(declare-function familiar-agent-tools-display-name "familiar-agent-tools" (name))

(defconst familiar-ask--agent-system-note
  "\n\nIn this conversation you have no tools: answer from the context given, \
and say what the user would have to show you when it isn't enough."
  "Added to `familiar-ask-system' for an agent without Emacs' tools.")

(defun familiar-ask--backend-for (keywords model &optional current)
  "Who answers a turn: `agent' or `api'.
From its KEYWORDS (@agent, @api), then the MODEL asked for (one of the
agent's own), then CURRENT (who answered the conversation last), then
`familiar-ask-backend'."
  (cond ((memq 'api keywords) 'api)
        ((memq 'agent keywords) 'agent)
        ((eq (car-safe model) 'claude) 'agent)
        ;; A model of gptel's named outright: the agent answers with it if
        ;; it is the agent's turn anyway and the model one of Claude's, else
        ;; that model's API.
        ((and model (not (eq (car-safe model) 'agent)))
         (if (and (eq (or current familiar-ask-backend) 'agent)
                  (string-prefix-p "claude" (format "%s" (cdr model))))
             'agent
           'api))
        (t (or current familiar-ask-backend))))

(defun familiar-ask--agent-model (model tier)
  "The agent's model for a turn: from MODEL as @model resolved it, else TIER.
MODEL is (claude . NAME), or (BACKEND . MODEL) of gptel's, whose name the
agent takes as it is."
  (cond ((null model) tier)
        ((eq (car-safe model) 'agent) tier)
        (t (cdr model))))

(defun familiar-ask--take-effort (prompt)
  "PROMPT without its @effort:LEVEL, and the level: (TEXT . LEVEL)."
  (if (string-match "\\(?:^\\|[ \t]+\\)@effort\\(?::\\(\\S-+\\)\\)?\\(?:[ \t]+\\|$\\)" prompt)
      (let ((level (match-string 1 prompt)))
        (unless (member level familiar-ask--efforts)
          (user-error "@effort:%s — one of %s" (or level "")
                      (string-join familiar-ask--efforts ", ")))
        (cons (string-trim (replace-match " " t t prompt)) level))
    (cons prompt nil)))

(defun familiar-ask--effort (&optional session)
  "How hard the agent thinks this turn.
Its @effort, else as SESSION does, else `familiar-ask-agent-effort'.
A string, or nil for the agent's default."
  (when-let* ((effort (or familiar-ask--turn-effort
                          (and session (familiar-agent-session-effort session))
                          (familiar-ask--agent-property "FAMILIAR_AGENT_EFFORT")
                          familiar-ask-agent-effort))
              (effort (format "%s" effort))
              ((not (string-empty-p effort))))
    effort))

(defun familiar-ask--take-tier (prompt)
  "PROMPT without its @fast, @smart or @deep, and that tier's model.
As (TEXT . MODEL).  gptel takes these words out itself (they are its
presets); an agent's prompt goes past gptel."
  (let (model)
    (dolist (tier familiar-models)
      (pcase-let ((`(,text . ,found) (familiar-ask--take-word (symbol-name (car tier)) prompt)))
        (when found (setq model (cdr tier) prompt text))))
    (cons (string-trim prompt) model)))

(defun familiar-ask--take-word (word prompt)
  "PROMPT without @WORD, and whether it was there: (TEXT . FOUND).
@WORD/x and @WORD.x are files, not the word."
  (let* (found
         (text (replace-regexp-in-string
                (format "\\(?:^\\|[ \t]+\\)@%s\\b\\([/.#][[:alnum:]_]\\)?" (regexp-quote word))
                (lambda (match) (if (match-string 1 match) match (setq found t) ""))
                prompt t t)))
    (cons text found)))

(defun familiar-ask--agent-property (name &optional value)
  "The conversation file's property NAME; with VALUE, set it.
Kept in the file's property drawer, beside gptel's own."
  (save-excursion
    (save-restriction
      (widen)
      (goto-char (point-min))
      (if value
          (let ((inhibit-read-only t))
            (org-entry-put (point-min) name value))
        (org-entry-get (point-min) name)))))

(defun familiar-ask--agent-kept-id ()
  "The agent's session id kept in this conversation's file, or nil."
  (let ((id (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION")))
    (and id (not (string-empty-p id)) id)))

(defun familiar-ask--kept-backend ()
  "Return who answered this conversation last, from its file: a symbol, or nil."
  (pcase (familiar-ask--agent-property "FAMILIAR_BACKEND")
    ("agent" 'agent)
    ("api" 'api)
    ;; A file from before that was kept: the agent, if it has seen it all.
    (_ (when-let* (((familiar-ask--agent-kept-id))
                   (seen (familiar-ask--agent-property "FAMILIAR_AGENT_SEEN")))
         (and (>= (string-to-number seen) (max 1 (1- (familiar-ask--agent-headings))))
              'agent)))))

(defun familiar-ask--agent-headings ()
  "How many prompt headings this conversation has, the empty last one too."
  (how-many "^\\*\\* " (point-min) (point-max)))

(defcustom familiar-ask-agent-prewarm t
  "Start the agent's process when the prompt opens, if the agent is to answer.
By the time the prompt is written the agent is up: its first word comes about
half a second sooner.  A process started and not asked ends after
`familiar-ask-agent-prewarm-idle' seconds; nothing is sent before you ask."
  :type 'boolean :group 'familiar)

(defcustom familiar-ask-agent-prewarm-idle 120
  "Seconds an agent process started ahead waits to be asked before it is ended."
  :type 'number :group 'familiar)

(defvar familiar-ask--agent-spare nil
  "An agent process started ahead of a fresh conversation, or nil.
A plist: :session, :offer (its tools), :cell (see
`familiar-ask--agent-offer-for'), :timer (ends it when it isn't asked).")

(defun familiar-ask--agent-directory (origin)
  "The directory for the agent of a conversation asked from ORIGIN."
  (file-name-as-directory
   (expand-file-name
    (or (when-let* ((buf (plist-get origin :buffer))
                    ((buffer-live-p buf))
                    (dir (buffer-local-value 'default-directory buf))
                    ((file-directory-p dir)))
          dir)
        "~/"))))

(defvar familiar-ask--view-image-tool nil
  "The tool an agent looks at an image file with; made at first use.")

(defun familiar-ask--view-image-tool ()
  "The tool view_image: for the agent only, which gets the picture itself.
gptel's tools answer in text, so the API's model is not offered it; it sees
the images a question names (`familiar-ask-images')."
  (or familiar-ask--view-image-tool
      (setq familiar-ask--view-image-tool
            (gptel-make-tool
             :name "view_image" :category "familiar"
             :description "Look at an image file (png, jpg, gif, webp): a screenshot, a plot, a picture linked in a buffer. Or at a page of a PDF: a figure, a table, a scan. You get the image itself."
             :args '((:name "file" :type string
                      :description "The file's name; ~ and names relative to the conversation's directory work")
                     (:name "page" :type integer :optional t :description "Of a PDF: which page, from 1"))
             :function
             (lambda (file &optional page)
               (let ((image (or (if (familiar-document-p file)
                                    (familiar-document-image (expand-file-name (substitute-in-file-name file)) (or page 1))
                                  (familiar-ask--image-file file default-directory))
                                (error "No image to show at %s (missing, not png/jpg/gif/webp, or over %d bytes)"
                                       file familiar-ask-image-max-bytes))))
                 (propertize (if (familiar-document-p file) (format "Page %d of %s" (or page 1) file)
                               (format "The image %s" (abbreviate-file-name image)))
                             'familiar-image image)))))))

(defun familiar-ask--agent-offer-for (cell)
  "Offer Emacs' tools to the agent of the conversation in (car CELL).
CELL is a list of one buffer, or of nil while the conversation isn't there
yet (a process started ahead): then `familiar-ask-tools' are named.  nil when
`familiar-ask-agent-tools' is off."
  (and familiar-ask-agent-tools
       (require 'familiar-agent-tools nil t)
       (familiar-agent-tools-offer
        ;; This turn's tools, as gptel would offer them.
        (lambda ()
          (append (if (buffer-live-p (car cell))
                      (buffer-local-value 'gptel-tools (car cell))
                    familiar-ask-tools)
                  (list (familiar-ask--view-image-tool))))
        :confirm familiar-ask-confirm-tools)))

(defun familiar-ask--agent-start (model effort dir id offer owner name &optional fork)
  "Start an agent process for a conversation and return its session.
On MODEL with EFFORT, in DIR, resuming the session ID if non-nil, with
OFFER's tools (nil: none), for OWNER, called NAME among the agent's sessions.
FORK: as a session of its own that starts as ID's."
  (let ((names (and offer (familiar-agent-tools-names offer))))
    (familiar-agent-start
     :model model :effort effort :directory dir :owner owner
     :system (if names familiar-ask-system
               (concat familiar-ask-system familiar-ask--agent-system-note))
     :options (append
               (and id (list :resume id))
               (and id fork (list :fork t))
               (and names (append (familiar-agent-tools-options familiar-agent-transport offer)
                                  (list :emacs-tools names)))
               (list :tools familiar-ask-agent-builtin-tools
                     :allowed-tools (append names familiar-ask-agent-builtin-tools)
                     :name name)))))

(defun familiar-ask--agent-spare-discard ()
  "End the agent process started ahead, if it is still waiting."
  (when-let* ((spare familiar-ask--agent-spare))
    (setq familiar-ask--agent-spare nil)
    (when (timerp (plist-get spare :timer)) (cancel-timer (plist-get spare :timer)))
    (ignore-errors (familiar-agent-stop (plist-get spare :session)))
    (when (plist-get spare :offer)
      (familiar-agent-tools-withdraw (plist-get spare :offer)))))

(defun familiar-ask--agent-spare-fits-p (model effort dir)
  "Non-nil if the process started ahead is idle, on MODEL with EFFORT in DIR."
  (when-let* ((session (plist-get familiar-ask--agent-spare :session)))
    (and (familiar-agent-live-p session)
         (not (familiar-agent-busy-p session))
         (equal (format "%s" model) (format "%s" (familiar-agent-session-model session)))
         (equal effort (familiar-agent-session-effort session))
         (equal dir (familiar-agent-session-directory session)))))

(defun familiar-ask--agent-spare-take (model effort dir)
  "Make the process started ahead this conversation's, if it fits.
It fits when it runs MODEL with EFFORT in DIR and was told of the tools this
conversation has, Emacs' and those of its own, which
`familiar-ask-agent-builtin-tools' names.  Returns its session, or nil."
  (when (familiar-ask--agent-spare-fits-p model effort dir)
    (let* ((spare familiar-ask--agent-spare)
           (session (plist-get spare :session))
           (offer (plist-get spare :offer))
           (cell (plist-get spare :cell)))
      ;; Its offer serves this conversation's tools from here on; they must
      ;; be the ones the process was started with.
      (setcar cell (current-buffer))
      (if (not (and (equal (and offer (familiar-agent-tools-names offer))
                           (plist-get (familiar-agent-session-options session) :emacs-tools))
                    ;; And the agent's own: a caller may bind
                    ;; `familiar-ask-agent-builtin-tools' for one conversation.
                    (equal familiar-ask-agent-builtin-tools
                           (plist-get (familiar-agent-session-options session) :tools))))
          (progn (setcar cell nil) nil)
        (setq familiar-ask--agent-spare nil)
        (when (timerp (plist-get spare :timer)) (cancel-timer (plist-get spare :timer)))
        (familiar-agent-adopt session (current-buffer))
        (setq familiar-ask--agent-offer offer)
        session))))

(defun familiar-ask--agent-prewarm (&optional origin)
  "Start the agent's process now if the agent will answer what is asked next.
ORIGIN is where it is asked from.  For a follow-up to a conversation the
agent answers: that conversation's process, taken up again when it is gone.
For a fresh conversation: one started ahead, which the conversation takes
when it fits (`familiar-ask--agent-spare-take')."
  (when (and familiar-ask-agent-prewarm
             (require 'familiar-agent nil t)
             (familiar-agent-available-p))
    (let* ((conversation (get-buffer familiar-ask--buffer-name))
           (follow (and familiar-ask-follow-up conversation))
           (backend (familiar-ask--backend-for
                     nil nil (and follow (buffer-local-value 'familiar-ask--backend conversation)))))
      (when (eq backend 'agent)
        (if follow
            (with-current-buffer conversation
              (unless (or familiar-ask--agent-turn
                          (and familiar-ask--agent-session
                               (familiar-agent-live-p familiar-ask--agent-session)))
                (familiar-ask--agent-ensure-session nil)))
          (let ((model (alist-get familiar-ask-tier familiar-models))
                (effort (and familiar-ask-agent-effort (format "%s" familiar-ask-agent-effort)))
                (dir (familiar-ask--agent-directory origin)))
            (unless (familiar-ask--agent-spare-fits-p model effort dir)
              (familiar-ask--agent-spare-discard)
              (let* ((cell (list nil))
                     (offer (familiar-ask--agent-offer-for cell)))
                (setq familiar-ask--agent-spare
                      (list :session (familiar-ask--agent-start model effort dir nil offer
                                                                'prewarm "familiar-ask")
                            :offer offer :cell cell
                            :timer (run-at-time familiar-ask-agent-prewarm-idle nil
                                                #'familiar-ask--agent-spare-discard)))))))))))

(defun familiar-ask--agent-prewarm-h ()
  "In the prompt's minibuffer: start the agent ahead.
See `familiar-ask-agent-prewarm'."
  (ignore-errors (familiar-ask--agent-prewarm familiar-ask--origin)))

(add-hook 'familiar-ask-prompt-setup-hook #'familiar-ask--agent-prewarm-h)

(defun familiar-ask--agent-ensure-session (model)
  "This conversation's agent session, on MODEL (nil: as before, or the tier's).
Returns (SESSION . FRESH): FRESH non-nil when the agent knows nothing of
the conversation yet (a new one, or one whose earlier process can't be
resumed), nil when it kept or resumed it."
  (require 'familiar-agent)
  (let* ((session familiar-ask--agent-session)
         (live (and session (familiar-agent-live-p session)))
         (model (or model
                    (and live (familiar-agent-session-model session))
                    (alist-get familiar-ask-tier familiar-models)))
         (effort (familiar-ask--effort (and live session)))
         (id (or (and session (familiar-agent-session-id session))
                 (familiar-ask--agent-kept-id)))
         ;; A copy of a conversation (`familiar-ask-fork'), not asked yet:
         ;; its session starts as the original's and goes its own way.
         (fork (and id
                    (not (and session (familiar-agent-session-id session)))
                    (equal (familiar-ask--agent-property "FAMILIAR_AGENT_FORK") "t")))
         (dir (or (and session (familiar-agent-session-directory session))
                  (familiar-ask--agent-property "FAMILIAR_AGENT_DIRECTORY")
                  (familiar-ask--agent-directory familiar-ask--origin)))
         (buf (current-buffer))
         (taken (and (not session) (not id)
                     (familiar-ask--agent-spare-take model effort dir))))
    (add-hook 'kill-buffer-hook #'familiar-ask--agent-stop nil t)
    (if taken
        ;; Started when the prompt opened: up already, and knows nothing yet.
        (cons (setq familiar-ask--agent-session taken) t)
      (let* ((offer (or familiar-ask--agent-offer
                        (setq familiar-ask--agent-offer
                              (familiar-ask--agent-offer-for (list buf)))))
             (names (and offer (familiar-agent-tools-names offer))))
        (if (and live
                 (equal (format "%s" model) (format "%s" (familiar-agent-session-model session)))
                 (equal effort (familiar-agent-session-effort session))
                 ;; It learned its tools when it started: other ones (an
                 ;; @server's this turn), another process.
                 (equal names (plist-get (familiar-agent-session-options session) :emacs-tools))
                 (equal familiar-ask-agent-builtin-tools
                        (plist-get (familiar-agent-session-options session) :tools)))
            (cons session nil)
          ;; Another model or effort, other tools, or no process: a new one,
          ;; taking up the session the agent kept on disk when there is one.
          (when live (familiar-agent-stop session))
          (setq familiar-ask--agent-session
                (familiar-ask--agent-start
                 model effort dir id offer buf
                 (format "familiar-ask %s"
                         (if buffer-file-name (file-name-base buffer-file-name) (buffer-name)))
                 fork))
          (cons familiar-ask--agent-session (not id)))))))

(defun familiar-ask--agent-stop ()
  "End this conversation's agent process (the session stays with the agent)."
  (when familiar-ask--agent-session
    (ignore-errors (familiar-agent-stop familiar-ask--agent-session))
    (setq familiar-ask--agent-session nil))
  (when familiar-ask--agent-offer
    (familiar-agent-tools-withdraw familiar-ask--agent-offer)
    (setq familiar-ask--agent-offer nil)))

(defun familiar-ask--agent-unseen (turn-start fresh)
  "What of this conversation before TURN-START the agent hasn't seen, or nil.
FRESH: it has seen nothing.  Else what follows `familiar-ask--agent-seen',
or, after Emacs restarted, the prompts after the count kept in the file."
  (let ((from (cond (fresh (point-min))
                    ((and familiar-ask--agent-seen (marker-position familiar-ask--agent-seen))
                     (marker-position familiar-ask--agent-seen))
                    (t (let ((seen (string-to-number
                                    (or (familiar-ask--agent-property "FAMILIAR_AGENT_SEEN") "0"))))
                         (save-excursion
                           (goto-char (point-min))
                           (if (re-search-forward "^\\*\\* " nil t (1+ seen))
                               (line-beginning-position)
                             turn-start)))))))
    (when (< from turn-start)
      (let ((text (save-restriction
                    (narrow-to-region from turn-start)
                    (familiar-ask--transcript))))
        (unless (string-blank-p text) text)))))

(defun familiar-ask--agent-insert (text &optional property)
  "Insert TEXT at the end of the turn being written, as PROPERTY wrote it.
PROPERTY is the value of the `gptel' text property: `response' (default),
or `ignore' for what a later API turn shouldn't be sent."
  (let* ((end (plist-get familiar-ask--agent-turn :end))
         (before (marker-position end))
         (inhibit-read-only t))
    (save-excursion
      (goto-char end)
      (insert (propertize text 'gptel (or property 'response) 'front-sticky '(gptel))))
    (familiar-ask--follow before (marker-position end))))

(defun familiar-ask--follow (before end)
  "Move this buffer's windows to END, where the answer now ends.
BEFORE is where it ended a moment ago.  Which windows: see
`familiar-ask-auto-scroll'.  With `tail', those whose cursor was in the
last line written or below it (in evil's normal state the cursor cannot
be after the last character, so \"at the very end\" would never hold)."
  (when familiar-ask-auto-scroll
    (let ((tail (save-excursion
                  (goto-char before)
                  (skip-chars-backward " \t\n")
                  (line-beginning-position))))
      (dolist (win (get-buffer-window-list (current-buffer) nil t))
        (when (or (eq familiar-ask-auto-scroll t)
                  (>= (window-point win) tail))
          (set-window-point win end))))))

(defun familiar-ask--follow-stream ()
  "On `gptel-post-stream-hook': follow the piece just inserted before point.
A moment later, not here: gptel inserts inside `save-excursion', which
would put the selected window's cursor back where it was."
  (let ((end (point))
        (buf (current-buffer)))
    (unless (markerp familiar-ask--stream-end)
      ;; The first piece: followed from where the answer began.
      (setq familiar-ask--stream-end
            (copy-marker (or (previous-single-property-change end 'gptel) end))))
    (if (markerp familiar-ask--stream-now)
        (set-marker familiar-ask--stream-now end)
      (setq familiar-ask--stream-now (copy-marker end)))
    (unless familiar-ask--follow-timer
      (setq familiar-ask--follow-timer
            (run-at-time
             0 nil
             (lambda ()
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (setq familiar-ask--follow-timer nil)
                   (when (and (markerp familiar-ask--stream-end)
                              (markerp familiar-ask--stream-now))
                     (familiar-ask--follow (marker-position familiar-ask--stream-end)
                                           (marker-position familiar-ask--stream-now))
                     (set-marker familiar-ask--stream-end
                                 (marker-position familiar-ask--stream-now)))))))))))

(defun familiar-ask--agent-tool (event)
  "Show the tool call EVENT in the turn being written, folded, like gptel's."
  (let* ((input (plist-get event :input))
         (args (mapconcat (lambda (pair)
                            (format ":%s %s" (car pair)
                                    (truncate-string-to-width (format "%S" (cdr pair)) 60 nil nil "…")))
                          input " "))
         (end (plist-get familiar-ask--agent-turn :end)))
    (save-excursion
      (goto-char end)
      (unless (bolp) (familiar-ask--agent-insert "\n" 'ignore)))
    (familiar-ask--agent-insert
     (format "#+begin_tool (%s%s)\n"
             (if (fboundp 'familiar-agent-tools-display-name)
                 (familiar-agent-tools-display-name (plist-get event :name))
               (plist-get event :name))
             (if (string-empty-p args) "" (concat " " args)))
     'ignore)
    ;; The result goes here when it comes.
    (let ((slot (copy-marker end)))
      (familiar-ask--agent-insert "#+end_tool\n" 'ignore)
      (plist-put familiar-ask--agent-turn :tools
                 (cons (cons (plist-get event :id) slot)
                       (plist-get familiar-ask--agent-turn :tools)))
      (save-excursion
        (goto-char slot)
        (forward-line -1)
        (ignore-errors (org-fold-hide-block-toggle t))))))

(defun familiar-ask--agent-tool-result (event)
  "Put the tool result EVENT into its call's block."
  (when-let* ((slot (alist-get (plist-get event :id) (plist-get familiar-ask--agent-turn :tools)
                               nil nil #'equal)))
    (let ((inhibit-read-only t)
          (text (org-escape-code-in-string
                 (familiar-ask--cap (string-trim-right (or (plist-get event :text) ""))))))
      (save-excursion
        (goto-char slot)
        (insert (propertize (concat (if (plist-get event :error) "(error) " "") text "\n")
                            'gptel 'ignore 'front-sticky '(gptel)))))))

(cl-defun familiar-ask--agent-finish (buf event)
  "The agent's turn in BUF ended with EVENT (`done' or `error')."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (let* ((turn familiar-ask--agent-turn)
             (start (plist-get turn :start))
             (end (plist-get turn :end))
             (failed (eq (plist-get event :type) 'error))
             (inhibit-read-only t))
        (when (and failed (plist-get turn :resumed)
                   (not (plist-get turn :retried)))
          ;; The session it should take up is gone (its file was removed):
          ;; once more, from the conversation as written here.
          (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION" "")
          (setq familiar-ask--agent-session nil
                familiar-ask--agent-seen nil
                familiar-ask--agent-turn nil)
          (set-marker start nil)
          (set-marker end nil)
          (cl-return-from familiar-ask--agent-finish
            (familiar-ask--agent-send buf (plist-get turn :prompt) (plist-get turn :model)
                                      (plist-get turn :extra) t (plist-get turn :images))))
        (cond
         (failed
          (familiar-ask--agent-insert
           (format "\n/The agent failed: %s/\n" (plist-get event :message)) 'ignore)
          (message "✦ familiar: the agent failed: %s" (plist-get event :message)))
         (t
          (let* ((model (intern (or (plist-get event :model) "agent")))
                 (tokens (plist-get event :tokens))
                 (billed (eq (plist-get event :billing) 'api)))
            (setq familiar-ask--last-model model
                  familiar-ask--last-tokens tokens
                  familiar-ask--last-cost
                  (familiar--record model 'ask tokens (plist-get event :seconds)
                                    (familiar--ledger-project) nil
                                    (if billed 'agent-api 'agent)
                                    (plist-get event :equivalent)))
            (cl-incf familiar-ask--cost familiar-ask--last-cost)
            (setq familiar-ask--last-usage
                  (list :model model :tokens tokens :billing (plist-get event :billing)
                        :seconds (plist-get event :seconds)
                        :first-token (plist-get event :first-token)
                        :cost (plist-get event :cost)
                        :equivalent (plist-get event :equivalent)))
            (familiar-ask--notify-answered buf turn event)
            (when (and billed (not familiar-ask--agent-billed))
              ;; Not what one expects of "the subscription": said once,
              ;; and kept in the header line (not in the answer: that is
              ;; the model's text, to everything that reads it).
              (setq familiar-ask--agent-billed t)
              (message "✦ familiar: this agent's answers are billed to an API key, not the subscription"))
            (when (plist-get event :cancelled)
              (familiar-ask--agent-insert "\n/(stopped)/\n" 'ignore)))))
        (setq familiar-ask--agent-turn nil)
        ;; gptel's own end of a response: its Markdown converter writes out
        ;; what it held back and goes away, and this conversation is saved,
        ;; put in the history, shown in the echo area (`familiar-ask--after-response').
        (run-hook-with-args 'gptel-post-response-functions
                            (marker-position start) (marker-position end))
        ;; What the converter wrote out last is the agent's too.
        (let ((pos (marker-position start)))
          (while (< pos (marker-position end))
            (let ((next (or (next-single-property-change pos 'gptel nil (marker-position end))
                            (marker-position end))))
              (unless (get-text-property pos 'gptel)
                (add-text-properties pos next '(gptel response front-sticky (gptel))))
              (setq pos next))))
        ;; The next prompt's heading, as gptel leaves it.
        (save-excursion
          (goto-char (point-max))
          (skip-chars-backward " \t\n")
          (delete-region (point) (point-max))
          (insert "\n\n** "))
        (when-let* ((session familiar-ask--agent-session)
                    (id (familiar-agent-session-id session)))
          (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION" id)
          ;; A copy's session is its own from its first answer on.
          (unless failed
            (save-excursion
              (save-restriction
                (widen)
                (org-entry-delete (point-min) "FAMILIAR_AGENT_FORK"))))
          (familiar-ask--agent-property "FAMILIAR_AGENT_DIRECTORY"
                                        (familiar-agent-session-directory session))
          (when-let* ((effort (familiar-agent-session-effort session)))
            (familiar-ask--agent-property "FAMILIAR_AGENT_EFFORT" effort))
          (familiar-ask--agent-property "FAMILIAR_AGENT_SEEN"
                                        ;; All but the empty heading just written.
                                        (number-to-string (1- (familiar-ask--agent-headings)))))
        (unless failed
          (setq familiar-ask--agent-seen (copy-marker (point-max))))
        (set-marker start nil)
        (set-marker end nil)
        (force-mode-line-update)
        (when familiar-ask--queue
          (if (or failed (plist-get event :cancelled))
              ;; Stopped or failed: what was asked next may not hold any
              ;; more.  It waits until you say (`familiar-ask-queue').
              (unless failed
                (message "✦ familiar: stopped; %d asked next still wait%s (M-x familiar-ask-queue)"
                         (length familiar-ask--queue)
                         (if (cdr familiar-ask--queue) "" "s")))
            ;; After this answer is saved (a timer set above).
            (run-at-time 0 nil #'familiar-ask--queue-next buf)))))))

(defun familiar-ask--stream-converter (start)
  "A function turning an answer's Markdown into Org, piece by piece.
For an answer written from START.  gptel's, begun after a line break: at
the very start of a text its converter (0.9.9) leaves the opening ** of a
bold word, so an answer beginning \"**Sum:** 8\" read \"**Sum:* 8\"."
  (require 'gptel-org)
  (let ((convert (gptel--stream-convert-markdown->org start))
        ;; t: nothing sent yet.  `sent': the line break put first hasn't
        ;; come back yet (the converter holds text back).  nil: it has.
        (opening t))
    (lambda (text)
      (let ((org (funcall convert (if (eq opening t) (concat "\n" text) text))))
        (cond ((null opening) org)
              ((string-empty-p org) (setq opening 'sent) org)
              (t (setq opening nil)
                 (string-remove-prefix "\n" org)))))))

(defun familiar-ask--agent-send (buf prompt &optional model extra retried images)
  "Have the agent answer the turn at the end of BUF.
PROMPT is what the user asked (the turn's heading and text are in BUF
already); EXTRA goes with it (the context block).  MODEL answers, nil: the
conversation's.  RETRIED: a second try, after the session to resume was gone.
IMAGES are the attachments, as `familiar-agent-prompt' takes them: files of
images, and what the question names."
  (require 'familiar-agent)
  (unless (familiar-agent-available-p)
    (user-error "No coding agent to ask (is Claude Code installed?); @api asks the API"))
  (with-current-buffer buf
    (when familiar-ask--agent-turn
      (user-error "The agent is still answering; C-c C-k stops it"))
    (pcase-let* ((turn-start (save-excursion
                               (goto-char (point-max))
                               (if (re-search-backward "^\\*\\* " nil t) (point) (point-max))))
                 (`(,session . ,fresh) (familiar-ask--agent-ensure-session model))
                 (unseen (familiar-ask--agent-unseen turn-start (or fresh retried)))
                 (text (concat
                        (when unseen
                          (format "The conversation so far, which you are continuing \
(what the assistant said may have come from another model):\n\n%s\n\n---\n\n" unseen))
                        prompt
                        (when-let* ((files (familiar-agent-images images)))
                          (format "\n\nAttached, in this order: %s"
                                  (mapconcat #'abbreviate-file-name files ", ")))
                        (when extra (concat "\n\n" extra))))
                 (inhibit-read-only t))
      (setq familiar-ask--backend 'agent
            familiar-ask--last-model (intern (format "%s" (familiar-agent-session-model session))))
      (cl-pushnew buf familiar-ask--watched)
      (goto-char (point-max))
      (skip-chars-backward " \t\n")
      (delete-region (point) (point-max))
      (insert "\n\n")
      (let ((start (copy-marker (point)))
            (end (copy-marker (point) t)))
        (setq familiar-ask--agent-turn
              (list :start start :end end :prompt prompt :model model :extra extra
                    :images images
                    :resumed (and (not fresh) (not retried)
                                  (plist-get (familiar-agent-session-options session) :resume))
                    :retried retried
                    :convert (if (and gptel-org-convert-response (derived-mode-p 'org-mode))
                                 (familiar-ask--stream-converter start)
                               #'identity)))
        (familiar-agent-prompt
         session text
         (lambda (event)
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (when familiar-ask--agent-turn
                 (pcase (plist-get event :type)
                   ('text (let ((org (funcall (plist-get familiar-ask--agent-turn :convert)
                                              (plist-get event :text))))
                            (unless (string-empty-p org)
                              (familiar-ask--agent-insert org))))
                   ('tool (familiar-ask--agent-tool event))
                   ('tool-result (familiar-ask--agent-tool-result event))
                   ('rate-limit (familiar-ask--agent-limit event))
                   ((or 'done 'error) (familiar-ask--agent-finish buf event)))))))
         images)
        (force-mode-line-update)
        buf))))

(declare-function familiar-agent-session-options "familiar-agent" (session))
(declare-function gptel-abort "gptel" (buf))

(defun familiar-ask-abort ()
  "Stop the answer being written in this conversation, whoever writes it."
  (interactive)
  (if (and familiar-ask--agent-turn familiar-ask--agent-session)
      (progn (familiar-agent-cancel familiar-ask--agent-session)
             (message "✦ familiar: stopping the agent…"))
    (gptel-abort (current-buffer))))

(defun familiar-ask--limit-pressing-p (limit)
  "Non-nil when LIMIT (a `rate-limit' event) is worth a word.
The subscription warns or refuses, or `familiar-ask-agent-limit-warning' is
reached."
  (or (not (member (plist-get limit :status) '(nil "allowed")))
      (and familiar-ask-agent-limit-warning
           (numberp (plist-get limit :utilization))
           (>= (plist-get limit :utilization) familiar-ask-agent-limit-warning))))

(defun familiar-ask--limit-resets (limit)
  "When LIMIT's window begins anew, as text, or nil."
  (when-let* ((at (plist-get limit :resets-at))
              ((numberp at)))
    (format-time-string (if (< (- at (float-time)) (* 20 3600)) "%R" "%a %R") at)))

(defun familiar-ask--limit-text (&optional limit)
  "The subscription's limits for the header line, or nil.
LIMIT's, else this conversation's last.  With the time the window starts
anew once it presses."
  (when-let* ((limit (or limit familiar-ask--agent-limit))
              (used (plist-get limit :utilization)))
    (concat
     (format "%d%% of the %s window"
             (round (* 100 used))
             (pcase (plist-get limit :window)
               ("seven_day" "week's") ("five_hour" "5-hour") (w (or w ""))))
     (pcase (plist-get limit :status)
       ((or 'nil "allowed") "")
       ("allowed_warning" ", nearly used up")
       ("rejected" ", used up")
       (status (format " (%s)" status)))
     (when-let* (((familiar-ask--limit-pressing-p limit))
                 (resets (familiar-ask--limit-resets limit)))
       (format ", anew %s" resets)))))

(defun familiar-ask--agent-limit (event)
  "The agent reported EVENT about the subscription's limits.
Keep it for the header line, and say so the first time it presses (and when
it worsens)."
  (let ((before familiar-ask--agent-limit))
    (setq familiar-ask--agent-limit event)
    (when (and (familiar-ask--limit-pressing-p event)
               (or (null before)
                   (not (familiar-ask--limit-pressing-p before))
                   (not (equal (plist-get before :status) (plist-get event :status)))))
      (message "✦ familiar: the subscription: %s%s"
               (or (familiar-ask--limit-text event) (plist-get event :status))
               (if (plist-get event :overage) " — extra usage is being billed" "")))
    (force-mode-line-update)))

;;;; What a tool call would do, shown before you allow it

(defun familiar-ask--preview-mode (mode)
  "Show the current buffer, a preview, in MODE: coloured, read-only, at its start.
Without the mode's hooks (linters, language servers); those would have
turned the colours on too."
  (delay-mode-hooks (funcall mode))
  (font-lock-mode 1)
  (font-lock-ensure)
  (goto-char (point-min))
  (setq buffer-read-only t))

(defun familiar-ask--diff-buffer (name before after)
  "A buffer showing the change of NAME's text from BEFORE to AFTER as a diff."
  (require 'diff)
  (let ((out (generate-new-buffer "*familiar change*"))
        (a (make-temp-file "familiar-before"))
        (b (make-temp-file "familiar-after"))
        (coding-system-for-write 'utf-8-unix)
        (coding-system-for-read 'utf-8-unix))
    (unwind-protect
        (with-current-buffer out
          (write-region before nil a nil 'silent)
          (write-region after nil b nil 'silent)
          (if (executable-find diff-command)
              ;; No shell: a buffer's name may hold anything.
              (call-process diff-command nil t nil "-u"
                            "--label" name
                            "--label" (concat name " (as the agent wants it)")
                            a b)
            ;; No diff program: the two texts.
            (insert "--- " name "\n" before "\n+++ as the agent wants it\n" after "\n"))
          (familiar-ask--preview-mode #'diff-mode))
      (delete-file a)
      (delete-file b))
    out))

(defun familiar-ask-tool-preview (name arguments)
  "A buffer showing what the tool NAME would do with ARGUMENTS, or nil.
For replace_in_buffer the edit as a diff, for eval_elisp the code, whole and
indented.  NAME may carry an MCP server's prefix."
  (pcase (replace-regexp-in-string "\\`mcp__[^_]+__" "" name)
    ("replace_in_buffer"
     (when-let* ((buffer (plist-get arguments :buffer))
                 (old (plist-get arguments :old))
                 (new (plist-get arguments :new))
                 (buf (get-buffer buffer)))
       (with-current-buffer buf
         (save-excursion
           (save-restriction
             (widen)
             (goto-char (point-min))
             ;; Not exactly once: the tool refuses it, nothing to show.
             (when (and (= (how-many (regexp-quote old) (point-min) (point-max)) 1)
                        (search-forward old nil t))
               (let ((before (buffer-substring-no-properties (point-min) (point-max)))
                     (after (concat (buffer-substring-no-properties (point-min) (match-beginning 0))
                                    new
                                    (buffer-substring-no-properties (match-end 0) (point-max)))))
                 (familiar-ask--diff-buffer buffer before after))))))))
    ("eval_elisp"
     (when-let* ((expression (plist-get arguments :expression)))
       (with-current-buffer (generate-new-buffer "*familiar evaluates*")
         (insert expression)
         (familiar-ask--preview-mode #'emacs-lisp-mode)
         (let ((inhibit-read-only t))
           (ignore-errors (indent-region (point-min) (point-max))))
         (goto-char (point-min))
         (current-buffer))))))

;; (The variable is familiar-agent-tools.el's; a hook may be added to before
;; its file is loaded.)
(add-hook 'familiar-agent-tools-preview-functions #'familiar-ask-tool-preview)

;;;; Asked while the agent answers: the queue

(defun familiar-ask--enqueue (buf args)
  "Keep ARGS, a call of `familiar-ask--send', until BUF's agent has answered."
  (with-current-buffer buf
    (setq familiar-ask--queue (append familiar-ask--queue (list args)))
    (force-mode-line-update)
    (message "✦ familiar: asked when the agent has answered (%d waiting; M-x familiar-ask-queue)"
             (length familiar-ask--queue)))
  buf)

(defvar gptel--request-alist)

(defun familiar-ask--answering-p (buf)
  "Non-nil while an answer is being written in BUF: by the agent, or over the API."
  (or (buffer-local-value 'familiar-ask--agent-turn buf)
      (and (boundp 'gptel--request-alist)
           (cl-some (lambda (request)
                      (eq (plist-get (gptel-fsm-info (cadr request)) :buffer) buf))
                    gptel--request-alist))))

(defun familiar-ask--queue-next (buf)
  "Ask the oldest prompt waiting in BUF, if nothing is being answered there.
Only while BUF is the running conversation: a follow-up goes to that one."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (and familiar-ask--queue
                 (not (familiar-ask--answering-p buf))
                 (eq buf (get-buffer familiar-ask--buffer-name)))
        (let ((args (pop familiar-ask--queue)))
          (force-mode-line-update)
          (apply #'familiar-ask--send-now args))))))

(defun familiar-ask--conversation-buffer ()
  "The conversation meant: this buffer if it is one, else the running one."
  (cond ((bound-and-true-p familiar-ask-mode) (current-buffer))
        ((get-buffer familiar-ask--buffer-name))
        (t (user-error "No conversation yet"))))

(defun familiar-ask-queue (&optional clear)
  "Show what waits to be asked of the agent; take one out, or ask it next.
They were asked while the agent was answering, and are asked in turn when it
is done.  After you stopped an answer they wait until you ask one from here.
With a prefix argument CLEAR, take all of them out."
  (interactive "P")
  (with-current-buffer (familiar-ask--conversation-buffer)
    (cond
     ((null familiar-ask--queue)
      (message "✦ familiar: nothing waits to be asked"))
     (clear
      (let ((n (length familiar-ask--queue)))
        (setq familiar-ask--queue nil)
        (force-mode-line-update)
        (message "✦ familiar: %d taken out" n)))
     (t
      (let* ((buf (current-buffer))
             (table (seq-map-indexed
                     (lambda (args i)
                       (cons (format "%d. %s" (1+ i)
                                     (truncate-string-to-width
                                      (car (split-string (car args) "\n")) 70 nil nil "…"))
                             args))
                     familiar-ask--queue))
             (pick (completing-read
                    "Asked next: "
                    (lambda (string pred action)
                      (if (eq action 'metadata)
                          '(metadata (category . familiar-queued-prompt)
                                     (display-sort-function . identity)
                                     (cycle-sort-function . identity))
                        (complete-with-action action table string pred)))
                    nil t))
             (args (cdr (assoc pick table)))
             (choice (car (read-multiple-choice
                           pick '((?r "remove" "Take it out: it isn't asked")
                                  (?f "first" "Ask it before the others (now, if the agent is free)")
                                  (?k "keep" "Leave it where it is"))))))
        (pcase choice
          (?r (setq familiar-ask--queue (delq args familiar-ask--queue))
              (message "✦ familiar: taken out"))
          (?f (setq familiar-ask--queue (cons args (delq args familiar-ask--queue)))
              (unless familiar-ask--agent-turn
                (familiar-ask--queue-next buf))))
        (force-mode-line-update))))))

;;;; What an answer took; what the agent is run with

(defun familiar-ask--count (n)
  "N tokens, short: 950, 12.3k."
  (cond ((not (numberp n)) "?")
        ((< n 1000) (format "%d" n))
        (t (format "%.1fk" (/ n 1000.0)))))

(defun familiar-ask--usage-text (usage)
  "USAGE (see `familiar-ask--last-usage') in a line."
  (let ((tokens (plist-get usage :tokens)))
    (string-join
     (delq nil
           (list (format "%s" (plist-get usage :model))
                 (when-let* ((first (plist-get usage :first-token)))
                   (format "first word after %.1f s" first))
                 (when-let* ((seconds (plist-get usage :seconds)))
                   (format "%.1f s" seconds))
                 (when tokens
                   (format "%s in%s, %s out"
                           (familiar-ask--count (plist-get tokens :input))
                           (if-let* ((cached (plist-get tokens :cached))
                                     ((numberp cached)) ((> cached 0)))
                               (format " + %s from the cache" (familiar-ask--count cached))
                             "")
                           (familiar-ask--count (plist-get tokens :output))))
                 (if (eq (plist-get usage :billing) 'api)
                     (when-let* ((cost (plist-get usage :cost)))
                       (format "$%.4f billed to an API key" cost))
                   (when-let* ((worth (plist-get usage :equivalent)))
                     (format "on the subscription (worth $%.4f at API prices)" worth)))))
     "  ·  ")))

(defun familiar-ask-usage ()
  "Say what the last answer of this conversation took: time, tokens, cost."
  (interactive)
  (with-current-buffer (familiar-ask--conversation-buffer)
    (message "✦ %s"
             (cond ((and (eq familiar-ask--backend 'agent) familiar-ask--last-usage)
                    (familiar-ask--usage-text familiar-ask--last-usage))
                   (familiar-ask--last-model
                    (familiar-ask--usage-text
                     (list :model familiar-ask--last-model :tokens familiar-ask--last-tokens
                           :billing 'api :cost familiar-ask--last-cost)))
                   (t "no answer yet")))))

(declare-function familiar-agent-session-command "familiar-agent" (session))
(declare-function familiar-agent-session-state "familiar-agent" (session))
(declare-function familiar-agent-session-transport "familiar-agent" (session))
(declare-function familiar-agent-session-info "familiar-agent" (session))

(defun familiar-ask--inspect-lines ()
  "The lines of `familiar-ask-inspect' for this conversation: (LABEL . TEXT)s."
  (let* ((session (and familiar-ask--agent-session
                       (familiar-agent-live-p familiar-ask--agent-session)
                       familiar-ask--agent-session))
         (id (or (and session (familiar-agent-session-id session))
                 (familiar-ask--agent-kept-id))))
    (delq
     nil
     (list
      (cons "Conversation" (if buffer-file-name (abbreviate-file-name buffer-file-name)
                             (buffer-name)))
      (cons "Answered by"
            (format "%s, %s"
                    (if (eq familiar-ask--backend 'agent) "the agent" "the API")
                    (or familiar-ask--last-model gptel-model)))
      (when session
        (cons "Agent process"
              (format "%s, %s%s" (familiar-agent-session-transport session)
                      (familiar-agent-session-state session)
                      (pcase (plist-get (familiar-agent-session-info session) :billing)
                        ('api ", billed to an API key")
                        ('subscription ", on the subscription")
                        (_ "")))))
      (when session
        (cons "Model, effort"
              (format "%s, %s" (or (familiar-agent-session-model session) "the agent's default")
                      (or (familiar-agent-session-effort session) "the agent's default"))))
      (when session
        (cons "Directory" (abbreviate-file-name
                           (or (familiar-agent-session-directory session) ""))))
      (when id
        (cons "Session" (format "%s%s" id
                                (if session "" " (no process; the next turn resumes it)"))))
      (unless (or session id)
        (cons "Agent process"
              (format "none; a turn by the agent starts one: %s, in %s"
                      (alist-get familiar-ask-tier familiar-models)
                      (abbreviate-file-name
                       (familiar-ask--agent-directory familiar-ask--origin)))))
      (when session
        (cons "Emacs' tools"
              (if-let* ((names (plist-get (familiar-agent-session-options session) :emacs-tools)))
                  (mapconcat #'familiar-agent-tools-display-name names " ")
                "none")))
      (when session
        (cons "Its own tools"
              (if-let* ((tools (plist-get (familiar-agent-session-options session) :tools)))
                  (format "%s" tools)
                "none")))
      (when session
        (cons "Run as"
              (mapconcat
               (lambda (arg)
                 ;; The system prompt is long, and known.
                 (let ((arg (replace-regexp-in-string "\n" " " arg)))
                   (shell-quote-argument
                    (if (> (length arg) 120)
                        (truncate-string-to-width arg 60 nil nil "…")
                      arg))))
               (familiar-agent-session-command session) " ")))
      (when familiar-ask--queue
        (cons "Asked next"
              (mapconcat (lambda (args) (car (split-string (car args) "\n")))
                         familiar-ask--queue " | ")))
      (when (and (eq familiar-ask--backend 'agent) familiar-ask--last-usage)
        (cons "Last answer" (familiar-ask--usage-text familiar-ask--last-usage)))
      (when-let* ((limit (familiar-ask--limit-text)))
        (cons "Subscription" limit))))))

(defun familiar-ask-inspect ()
  "Show how this conversation is answered.
Who answers, the agent's process and what it is run with, its tools, what
waits to be asked, what the last answer took."
  (interactive)
  (let ((lines (with-current-buffer (familiar-ask--conversation-buffer)
                 (familiar-ask--inspect-lines))))
    (with-help-window "*familiar inspect*"
      (pcase-dolist (`(,label . ,text) lines)
        (princ (format "%-15s %s\n" (concat label ":") text))))))

;;;; An answer that waits to be read

(defcustom familiar-ask-notify-after 30
  "Notify when the agent's answer took this many seconds and isn't in view.
Through `familiar-notify-function'.  nil: never."
  :type '(choice (const :tag "Never" nil) number) :group 'familiar)

(defun familiar-ask--notify-answered (buf turn event)
  "Notify that the agent answered TURN in BUF with EVENT, if that is wanted.
See `familiar-ask-notify-after'."
  (when (and familiar-ask-notify-after
             (not (plist-get event :cancelled))
             (numberp (plist-get event :seconds))
             (>= (plist-get event :seconds) familiar-ask-notify-after)
             (not (and (get-buffer-window buf 'visible)
                       (eq (frame-focus-state) t))))
    (funcall familiar-notify-function "familiar: the agent has answered"
             (truncate-string-to-width
              (car (split-string (or (plist-get turn :prompt) "") "\n")) 80 nil nil "…"))))

(defun familiar-ask--waiting ()
  "The conversations to look at, as (ANSWERING . UNSEEN), lists of buffers.
One seen in a window since counts as read."
  (let (answering unseen)
    (setq familiar-ask--watched
          (seq-filter
           (lambda (buf)
             (when (buffer-live-p buf)
               (with-current-buffer buf
                 (when (and familiar-ask--unseen (get-buffer-window buf 'visible))
                   (setq familiar-ask--unseen nil))
                 (when familiar-ask--agent-turn (push buf answering))
                 (when familiar-ask--unseen (push buf unseen))
                 (or familiar-ask--agent-turn familiar-ask--unseen))))
           familiar-ask--watched))
    (cons answering unseen)))

(defun familiar-ask-jump ()
  "Go to the conversation that waits for you.
One with an answer you haven't seen; else one being answered; else the
running one."
  (interactive)
  (pcase-let ((`(,answering . ,unseen) (familiar-ask--waiting)))
    (let ((buf (or (car unseen) (car answering)
                   (get-buffer familiar-ask--buffer-name)
                   (user-error "No conversation yet"))))
      (pop-to-buffer buf)
      (setq familiar-ask--unseen nil)
      (force-mode-line-update t))))

(defvar familiar-ask--mode-line-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mode-line mouse-1] #'familiar-ask-jump)
    map)
  "Keymap of the mode line's note that a conversation waits.")

(defun familiar-ask--mode-line ()
  "The mode line's note: an answer waits to be read, or is being written."
  (pcase-let ((`(,answering . ,unseen) (familiar-ask--waiting)))
    (when (or answering unseen)
      (propertize
       (concat " ✦"
               (when unseen
                 (if (cdr unseen) (format "%d answered" (length unseen)) "answered"))
               (when (and unseen answering) ", ")
               (when answering "answering…"))
       'face (if unseen 'success 'shadow)
       'help-echo "familiar: mouse-1 goes to the conversation (M-x familiar-ask-jump)"
       'local-map familiar-ask--mode-line-map))))

(defconst familiar-ask--mode-line-construct '(:eval (familiar-ask--mode-line)))

;;;###autoload
(define-minor-mode familiar-ask-attention-mode
  "Say in the mode line when a conversation is answered, or being answered.
An answer counts as read once a window showed its conversation."
  :global t :group 'familiar
  (if familiar-ask-attention-mode
      (add-to-list 'global-mode-string familiar-ask--mode-line-construct t)
    (setq global-mode-string
          (delete familiar-ask--mode-line-construct global-mode-string))))

;;;; @inline and @replace: the answer goes where you are

(defconst familiar-ask--inline-system
  "You write text that goes straight into an Emacs buffer, where the excerpt \
shows ⟦here⟧ (or, when replacing, in place of the text between ⟦selection⟧ \
and ⟦/selection⟧).  Reply with that text only: no preamble, no explanation, \
no markers, no code fences around it, nothing repeated from around it.  \
Write in the buffer's language and markup (its major mode: Org markup in \
Org, Markdown in Markdown, code in a programming mode, comments as that \
language writes them), and match the indentation, style and natural \
language of the surrounding text."
  "System prompt of @inline and @replace turns.")

(defcustom familiar-ask-inline-excerpt 4000
  "Characters before the place written to that an @inline turn sends along.
Half as many after it."
  :type 'natnum :group 'familiar)

(defun familiar-ask--inline-place (origin replace)
  "Where an answer to ORIGIN belongs: (BEG END NEWLINE).
REPLACE: in place of the region, BEG to END.  Else at one place: after the
region; at point in insert state (or without evil); in normal state at the
end of point's line, NEWLINE meaning on a new line after it (point's line
holds text)."
  (let ((region (plist-get origin :region))
        (buf (plist-get origin :buffer)))
    (with-current-buffer buf
      (save-excursion
        (goto-char (plist-get origin :point))
        (cond ((and replace (plist-get origin :region-text))
               (user-error "@replace can't write into a rectangle"))
              (replace (if region (list (car region) (cdr region) nil)
                         (user-error "@replace needs a region")))
              (region (list (cdr region) (cdr region) nil))
              ((not (memq (bound-and-true-p evil-state) '(normal motion visual)))
               (list (point) (point) nil))
              (t (let ((blank (string-blank-p (buffer-substring (line-beginning-position)
                                                                 (line-end-position)))))
                   (list (line-end-position) (line-end-position) (not blank)))))))))

(defun familiar-ask--inline-excerpt (origin place replace)
  "Text around PLACE in ORIGIN's buffer, marked where the answer belongs."
  (pcase-let ((`(,beg ,end ,newline) place)
              (region (plist-get origin :region)))
    (with-current-buffer (plist-get origin :buffer)
      (let* ((from (max (point-min) (- (if region (car region) beg) familiar-ask-inline-excerpt)))
             (to (min (point-max) (+ end (/ familiar-ask-inline-excerpt 2))))
             (text (lambda (a b) (buffer-substring-no-properties a b))))
        (format "Buffer %s (%s%s)\n\n%s"
                (buffer-name) major-mode
                (if buffer-file-name (format ", file %s" (abbreviate-file-name buffer-file-name)) "")
                (cond (replace
                       (concat (funcall text from beg) "⟦selection⟧" (funcall text beg end)
                               "⟦/selection⟧" (funcall text end to)))
                      (region
                       (concat (funcall text from (car region)) "⟦selection⟧"
                               (funcall text (car region) beg) "⟦/selection⟧⟦here⟧"
                               (funcall text beg to)))
                      (t (concat (funcall text from beg) (if newline "\n⟦here⟧\n" "⟦here⟧")
                                 (funcall text beg to)))))))))

(defun familiar-ask--inline (prompt origin replace model &optional backend)
  "Write the answer to PROMPT into ORIGIN's buffer as it streams.
Where: `familiar-ask--inline-place'; REPLACE puts it in place of the region.
MODEL (BACKEND . MODEL) answers, else `familiar-ask-tier'; BACKEND `agent':
the coding agent writes it.  One undo takes the whole of it back (and the
replaced text with it)."
  (let* ((agent (eq backend 'agent))
         (tier (and agent (familiar-ask--take-tier prompt)))
         (prompt (if agent (car tier) prompt))
         (model (if agent
                    (when-let* ((name (familiar-ask--agent-model model (cdr tier))))
                      (cons nil name))
                  model))
         (buf (plist-get origin :buffer))
         (place (familiar-ask--inline-place origin replace))
         (request (concat (familiar-ask--inline-excerpt origin place replace)
                          (familiar-ask--attached-text origin)
                          "\n\nWhat to write: " prompt))
         start end deleted)
    (with-current-buffer buf
      (barf-if-buffer-read-only)
      ;; Chunks go in without undo records; one record of the whole goes in
      ;; at the end, so a single undo removes it (and restores a replaced
      ;; region), however many chunks it came in.
      (let ((buffer-undo-list t)
            (familiar-footprint--actor (if replace "@replace" "@inline")))
        (pcase-let ((`(,beg ,end* ,newline) place))
          (when replace
            (setq deleted (buffer-substring beg end*))
            (delete-region beg end*))
          (setq start (copy-marker beg)
                end (copy-marker beg t))
          (when newline (save-excursion (goto-char end) (insert "\n"))))))
    (message "✦ Writing into %s…" (buffer-name buf))
    (let* ((actor (if replace "@replace" "@inline"))
           finished
           ;; Once, however the request ends (done, failed, aborted, or never
           ;; started): the one undo record, or the replaced text put back.
           (finish
            (lambda (ok)
              (unless finished
                (setq finished t)
                (when (buffer-live-p buf)
                  (with-current-buffer buf
                    (cond ((and (not ok) deleted (= start end))
                           ;; Nothing came for what was taken out: it was
                           ;; deleted without an undo record, so it would be
                           ;; gone for good.  Back as it was.
                           (let ((buffer-undo-list t)
                                 (familiar-footprint--actor actor))
                             (save-excursion (goto-char start) (insert deleted)))
                           (message "✦ Nothing was written; your text is back"))
                          ((not (eq buffer-undo-list t))
                           (undo-boundary)
                           (when deleted
                             (push (cons deleted (marker-position start)) buffer-undo-list))
                           (push (cons (marker-position start) (marker-position end))
                                 buffer-undo-list)
                           (undo-boundary)))
                    (when ok
                      (pulse-momentary-highlight-region (marker-position start)
                                                        (marker-position end))
                      (message "✦ Written into %s (undo takes it back)" (buffer-name buf)))))
                (set-marker start nil)
                (set-marker end nil)))))
      (condition-case err
          (familiar-request
           request :task 'ask :system familiar-ask--inline-system :stream t
           :model (or (cdr model) (alist-get familiar-ask-tier familiar-models))
           :backend (car model) :via (if agent 'agent 'api)
           :effort (and agent (or familiar-ask--turn-effort
                                  (and familiar-ask-agent-effort
                                       (format "%s" familiar-ask-agent-effort))))
           :callback
           (lambda (response _info)
             (cond ((and (stringp response) (not finished) (buffer-live-p buf))
                    (with-current-buffer buf
                      (let ((buffer-undo-list t)
                            (familiar-footprint--actor actor))
                        (save-excursion (goto-char end) (insert response)))))
                   ;; t: done.  nil: failed.  abort: `gptel-abort'.
                   ((memq response '(t nil abort))
                    (funcall finish (eq response t))))))
        ((error quit)
         (funcall finish nil)
         (signal (car err) (cdr err)))))))

;;;; @transient: decide how to ask after writing the prompt

(require 'transient)

(defun familiar-ask--transient-value (keywords spec)
  "The transient's starting arguments, from a prompt's KEYWORDS and @model SPEC."
  (delq nil
        (list (cond ((memq 'echo keywords) "--where=echo")
                    ((memq 'inline keywords) "--where=inline")
                    ((memq 'replace keywords) "--where=replace"))
              (and (or (memq 'follow-up keywords)
                       (and familiar-ask-follow-up (not (memq 'new keywords))))
                   "--follow-up")
              (and (stringp spec) (concat "--model=" spec))
              (cond ((memq 'agent keywords) "--by=agent")
                    ((memq 'api keywords) "--by=api"))
              (and familiar-ask--turn-effort (concat "--effort=" familiar-ask--turn-effort)))))

(defun familiar-ask--transient-prompt (prompt args)
  "PROMPT with the @keywords that ARGS of `familiar-ask-menu' stand for."
  (string-join
   (delq nil (list prompt
                   (when-let* ((where (transient-arg-value "--where=" args)))
                     (concat "@" where))
                   (if (member "--follow-up" args) "@follow-up" "@new")
                   (when-let* ((model (transient-arg-value "--model=" args)))
                     (concat "@model:" model))
                   (when-let* ((by (transient-arg-value "--by=" args)))
                     (concat "@" by))
                   (when-let* ((effort (transient-arg-value "--effort=" args)))
                     (concat "@effort:" effort))))
   " "))

(defun familiar-ask--read-model (prompt _initial _history)
  "Read a label of `familiar-ask--model-choices' with PROMPT."
  (completing-read prompt (familiar-ask--model-choices) nil t))

(transient-define-prefix familiar-ask-menu ()
  "How to ask the prompt written (@transient): where the answer goes,
which conversation, who answers."
  [:description
   (lambda () (format "✦ %s" (truncate-string-to-width (car (transient-scope)) 70 nil nil "…")))
   ["Answer goes"
    ("w" "into (unset: the conversation)" "--where=" :choices ("echo" "inline" "replace"))
    ("f" "follow up the running conversation" "--follow-up")]
   ["Answered by"
    ("b" "the agent or the API (unset: as the conversation, else the default)"
     "--by=" :choices ("agent" "api"))
    ("m" "model or agent" "--model=" :reader familiar-ask--read-model)
    ("h" "how hard the agent thinks" "--effort="
     :choices ("low" "medium" "high" "xhigh" "max"))]
   ["Ask"
    ("RET" "send" familiar-ask-transient-send)
    ("e" "edit the prompt first" familiar-ask-transient-edit)]])
(define-obsolete-function-alias 'familiar-ask-transient #'familiar-ask-menu "0.1.1")

(transient-define-suffix familiar-ask-transient-send (args)
  "Send the prompt as the transient says."
  (interactive (list (transient-args 'familiar-ask-menu)))
  (pcase-let ((`(,prompt ,origin) (transient-scope)))
    (familiar-ask (familiar-ask--transient-prompt prompt args) nil origin)))

(transient-define-suffix familiar-ask-transient-edit (args)
  "Edit the prompt, with the transient's choices as @keywords, in a buffer."
  (interactive (list (transient-args 'familiar-ask-menu)))
  (pcase-let ((`(,prompt ,origin) (transient-scope)))
    (setq familiar-ask--origin origin)
    (familiar-ask--open-editor (familiar-ask--transient-prompt prompt args))))

(defun familiar-ask--transient (prompt origin keywords spec)
  "Open `familiar-ask-menu' for PROMPT (keywords out) asked at ORIGIN.
The prompt's KEYWORDS and @model SPEC set its starting arguments."
  (transient-setup 'familiar-ask-menu nil nil
                   :scope (list prompt origin)
                   :value (familiar-ask--transient-value keywords spec)))

(defvar familiar-ask-minibuffer-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c '") #'familiar-ask-edit-prompt)
    (define-key map (kbd "C-r") #'familiar-ask-pick-history)
    ;; Not `set-mark-command': evil's insert-state C-SPC doesn't reach here.
    (define-key map (kbd "C-SPC") #'completion-at-point)
    map)
  "Extra keys while reading a `familiar-ask' prompt.")

(defun familiar-ask--all-keywords ()
  "`familiar-ask-keywords' and those of `familiar-ask-keyword-functions'.
From the minibuffer, for the buffer the prompt is about."
  (with-current-buffer (if (minibufferp) (window-buffer (minibuffer-selected-window))
                         (current-buffer))
    (append familiar-ask-keywords
            (mapcan (lambda (f) (copy-sequence (funcall f))) familiar-ask-keyword-functions))))

(defun familiar-ask--keywords-capf ()
  "Complete @keywords, @presets and the project's files in the prompt."
  (if (looking-back "@model:\\S-*" (line-beginning-position))
      (familiar-ask--model-capf)
    (when (looking-back "@\\([[:alnum:]_-][^] \t\n\"@:]*\\|\\)" (line-beginning-position))
      ;; The start first: collecting the keywords searches too.
      (let* ((start (match-beginning 1))
             ;; A bare @ asks what there is: offered as you type, without
             ;; the letters completion waits for elsewhere.
             (bare (and (= start (point))
                        (memq (char-before (1- start)) '(nil ?\s ?\t ?\n))
                        t))
             (words (append (if familiar-ask-mode
                                (seq-remove (lambda (kw) (member (car kw) familiar-ask--opening-words))
                                            (familiar-ask--all-keywords))
                              (familiar-ask--all-keywords))
                            (mapcar (lambda (p)
                                      (cons (symbol-name (car p))
                                            (or (plist-get (cdr p) :description) "")))
                                    gptel--known-presets)))
             (files (familiar-mention-project-files default-directory))
             (all (append (mapcar #'car words) files))
             (quote-name (familiar-mention--quote-h start)))
        (list start (point)
              (lambda (string pred action)
                (if (eq action 'metadata)
                    `(metadata (category . familiar-mention)
                               ;; The words first, then the files.
                               (display-sort-function . identity)
                               (cycle-sort-function . identity)
                               (group-function
                                . ,(lambda (name transform)
                                     (cond (transform name) ((assoc name words) "Modifiers")
                                           (t "Project files")))))
                  (complete-with-action action all string pred)))
              :annotation-function
              (lambda (c) (if-let* ((word (assoc c words))) (concat "  " (cdr word)) ""))
              :company-kind (lambda (c) (if (assoc c words) 'keyword 'file))
              :exit-function (lambda (name status)
                               (unless (assoc name words) (funcall quote-name name status)))
              :company-prefix-length bare
              :exclusive 'no)))))

(defun familiar-ask--prompt-beginning ()
  "Where the prompt in this buffer begins, or nil if there is none.
In a conversation the text under its last heading, while it is unanswered."
  (cond ((not familiar-ask-mode) (minibuffer-prompt-end))
        (familiar-ask--agent-turn nil)
        (t (save-excursion
             (goto-char (point-max))
             ;; Bare: saving takes the space of an empty heading.
             (when (re-search-backward "^\\*\\*\\(?: \\|$\\)" nil t)
               (let ((start (match-end 0)))
                 (unless (text-property-any start (point-max) 'gptel 'response) start)))))))

(defun familiar-ask--in-prompt (capf)
  "Complete with CAPF if point is in the prompt of this conversation.
Names are looked up from where they are when it is sent."
  (when-let* ((start (familiar-ask--prompt-beginning))
              ((>= (point) start)))
    (let ((default-directory (familiar-ask--directory familiar-ask--origin)))
      (pcase (funcall capf)
        (`(,beg ,end ,table . ,props)
         (let ((directory default-directory))
           `(,beg ,end
             ,(lambda (string pred action)
                (let ((default-directory directory))
                  (complete-with-action action table string pred)))
             ,@props)))))))

(defun familiar-ask--follow-up-keywords-capf ()
  "`familiar-ask--keywords-capf' in the follow-up of a conversation."
  (familiar-ask--in-prompt #'familiar-ask--keywords-capf))

(defun familiar-ask--follow-up-mention-capf ()
  "`familiar-mention-capf' in the follow-up of a conversation."
  (familiar-ask--in-prompt #'familiar-mention-capf))

(defun familiar-ask--follow-up-prompts-capf ()
  "`familiar-prompts-capf' in the follow-up of a conversation."
  (when (fboundp 'familiar-prompts-capf)
    (familiar-ask--in-prompt #'familiar-prompts-capf)))

(defun familiar-ask--follow-up-highlight (beg &rest _)
  "Show the @modifiers of the follow-up after a change at BEG in it."
  ;; What writes the turn searches too: its matches stay as they were.
  (save-match-data
    (when-let* ((start (familiar-ask--prompt-beginning))
                ((>= beg start)))
      ;; Known since the last @: looking them up reads the project's files.
      (when (or (null familiar-ask--names) (eq (char-after beg) ?@))
        (setq familiar-ask--names (familiar-ask--modifier-names)))
      (familiar-ask--highlight-modifiers))))

(defun familiar-ask--follow-up-setup ()
  "Complete and show @names in the follow-up as in the prompt of `familiar-ask'."
  (dolist (capf '(familiar-ask--follow-up-keywords-capf
                  familiar-ask--follow-up-mention-capf
                  familiar-ask--follow-up-prompts-capf))
    (add-hook 'completion-at-point-functions capf nil t))
  (add-hook 'after-change-functions #'familiar-ask--follow-up-highlight nil t))

(defun familiar-ask--keywords (prompt)
  "PROMPT without its @keywords, and the keywords: (TEXT . SYMBOLS)."
  (let (found)
    (dolist (kw (familiar-ask--all-keywords))
      (pcase-let ((`(,text . ,there) (familiar-ask--take-word (car kw) prompt)))
        (when there
          (push (intern (car kw)) found)
          (setq prompt text))))
    (cons (string-trim prompt) found)))

(defvar-local familiar-ask--prompt-p nil "Non-nil in the minibuffer reading a prompt.")

;; The selection, as the prompt shows it.

(defvar-local familiar-ask--token nil
  "What stands for the selection in this prompt, or nil.")

(defvar-local familiar-ask--token-overlay nil
  "Where `familiar-ask--token' is in this prompt, or nil when it isn't.")

(defconst familiar-ask--history-commands
  '(previous-history-element next-history-element
    previous-line-or-history-element next-line-or-history-element
    previous-matching-history-element next-matching-history-element
    previous-complete-history-element next-complete-history-element
    familiar-ask-pick-history familiar-ask-edit-previous familiar-ask-edit-next)
  "Commands that put an earlier prompt in place of this one.")

(defun familiar-ask--token-find ()
  "Note where the selection's token is in this prompt."
  (setq familiar-ask--token-overlay
        (save-excursion
          (goto-char (minibuffer-prompt-end))
          (when (search-forward familiar-ask--token nil t)
            (make-overlay (match-beginning 0) (match-end 0) nil t nil)))))

(defun familiar-ask--token-h ()
  "After a command: keep the selection's token whole, or take it out.
Deleted into from its end it goes at once, like one character.  An earlier
prompt from the history gets it if it was there before."
  (when familiar-ask--token
    (let* ((ov familiar-ask--token-overlay)
           (text (and ov (buffer-substring-no-properties (overlay-start ov) (overlay-end ov)))))
      (unless (equal text familiar-ask--token)
        (when ov
          (setq familiar-ask--token-overlay nil)
          (let ((beg (overlay-start ov)) (end (overlay-end ov)))
            (delete-overlay ov)
            (cond ((memq this-command familiar-ask--history-commands)
                   (save-excursion
                     (goto-char (minibuffer-prompt-end))
                     (unless (looking-at-p (regexp-quote familiar-ask--token))
                       (insert familiar-ask--token " ")))
                   ;; At the start of an empty prompt: after it.
                   (when (= (point) (minibuffer-prompt-end)) (goto-char (point-max))))
                  ((and (not (string-empty-p text)) (string-prefix-p text familiar-ask--token))
                   (delete-region beg (min (point-max) (+ end (if (eq (char-after end) ?\s) 1 0))))))))
        (familiar-ask--token-find)))))

(defun familiar-ask--token-setup (token)
  "Let TOKEN stand for the selection in this prompt."
  (setq familiar-ask--token token)
  (when token
    (familiar-ask--token-find)
    (add-hook 'post-command-hook #'familiar-ask--token-h nil t)))

(defun familiar-ask--with-token (token text)
  "TEXT, or nil, with TOKEN, or nil, in front."
  (if token (concat token " " (familiar-ask--without-token (or text "") token)) text))

(defun familiar-ask--keep-prompt-h ()
  "Keep the prompt in `familiar-ask-history' however its minibuffer closes.
Sent prompts were kept anyway; abandoned ones (\\[keyboard-quit]) were lost.
A prompt equal to the newest one isn't added again (`add-to-history')."
  (when familiar-ask--prompt-p
    ;; The selection's token is this prompt's own.
    (let ((text (familiar-ask--without-token
                 (string-trim (minibuffer-contents-no-properties)) familiar-ask--token)))
      (unless (string-empty-p text)
        (add-to-history 'familiar-ask-history text)))))
(add-hook 'minibuffer-exit-hook #'familiar-ask--keep-prompt-h)

(defcustom familiar-ask-remember-modifiers t
  "Non-nil: a prompt starts with the @modifiers of the one asked before.
@echo, @fast, @model:NAME, @follow-up and the like stay until you delete
them; those in `familiar-ask-modifiers-not-remembered' don't."
  :type 'boolean :group 'familiar)

(defcustom familiar-ask-modifiers-not-remembered '("p" "replace" "inline" "transient")
  "@modifiers that act once: a prompt from the library, or what changes text.
Kept, @replace with a region active would overwrite it unasked."
  :type '(repeat string) :group 'familiar)

(defvar familiar-ask-modifiers nil
  "The @modifiers of the last prompt asked, as strings (\"@echo\" …).")

(defun familiar-ask--modifier-names ()
  "Names a prompt may hold as @NAME: keywords and gptel's presets."
  (append (mapcar #'car (familiar-ask--all-keywords))
          (mapcar (lambda (p) (symbol-name (car p))) gptel--known-presets)))

(defconst familiar-ask--modifier-re
  "\\(?:^\\|[ \t]\\)\\(@\\([[:alnum:]-]+\\)\\(?::[^ \t\n]*\\)?\\)"
  "An @NAME or @NAME:ARG in a prompt; group 1 the whole, 2 the name.")

(defun familiar-ask--modifiers (prompt)
  "The @modifiers in PROMPT that stay for the next one, in order, as strings."
  (let ((names (seq-difference (familiar-ask--modifier-names) familiar-ask-modifiers-not-remembered))
        (start 0) found)
    (while (string-match familiar-ask--modifier-re prompt start)
      (setq start (match-end 0))
      (when (and (member (match-string 2 prompt) names)
                 ;; @echo/x and @echo.el are files.
                 (not (eql (string-match-p "[/.#][[:alnum:]_]" prompt start) start)))
        (push (match-string 1 prompt) found)))
    (delete-dups (nreverse found))))

;; @words the prompt understands stand out as you type them, and what it names.
(defvar-local familiar-ask--modifier-overlays nil)

(defun familiar-ask--highlight-mentions ()
  "Show what the prompt names in the faces of familiar-mention.el.
Return their places, (BEG . END)."
  (let ((from (familiar-ask--prompt-beginning)) places)
    (dolist (mention (familiar-ask--mentions (buffer-substring-no-properties from (point-max))
                                             (if familiar-ask-mode
                                                 (familiar-ask--directory familiar-ask--origin)
                                               default-directory)
                                             familiar-ask--token))
      (let ((beg (+ from (plist-get mention :beg))) (end (+ from (plist-get mention :end))))
        (push (cons beg end) places)
        ;; A name still being typed isn't wrong yet.
        (unless (and (eq (plist-get mention :kind) 'missing) (= end (point)))
          (let ((ov (make-overlay beg end)))
            (overlay-put ov 'face (familiar-mention-face mention))
            ;; Over what a spell checker thinks of a path.
            (overlay-put ov 'priority 10)
            (overlay-put ov 'help-echo (lambda (&rest _) (familiar-mention-help mention)))
            (push ov familiar-ask--modifier-overlays)))))
    places))

(defun familiar-ask--highlight-modifiers (&rest _)
  "Show the known @modifiers in the prompt in `font-lock-keyword-face'.
What it names (files, the selection) in faces of its own."
  (mapc #'delete-overlay familiar-ask--modifier-overlays)
  (setq familiar-ask--modifier-overlays nil)
  (let ((names (or familiar-ask--names (familiar-ask--modifier-names)))
        (places (save-match-data (familiar-ask--highlight-mentions))))
    (save-excursion
      (save-restriction
        ;; The prompt's text alone: its first @word is at ^.
        (narrow-to-region (familiar-ask--prompt-beginning) (point-max))
        (goto-char (point-min))
        (while (re-search-forward familiar-ask--modifier-re nil t)
          (when (and (or (member (match-string 2) names) (equal (match-string 2) "p"))
                     (not (looking-at-p "[/.#][[:alnum:]_]"))
                     (not (seq-some (lambda (p) (< (1- (car p)) (match-beginning 1) (cdr p))) places)))
            (let ((ov (make-overlay (match-beginning 1) (match-end 1))))
              (overlay-put ov 'face 'font-lock-keyword-face)
              (push ov familiar-ask--modifier-overlays))))))))

(defun familiar-ask--read-about (origin &optional model)
  "Read a prompt about ORIGIN (`familiar-ask--typed-origin'): (PROMPT . ORIGIN).
ORIGIN then has what the prompt names.  MODEL as for `familiar-ask--read'."
  (let ((prompt (familiar-ask--read model (plist-get origin :region-token))))
    (cons prompt (familiar-ask--settle origin prompt))))

(defun familiar-ask--read (&optional model token)
  "Read a prompt, with history and @keyword completion.
MODEL, a name, is shown as who answers instead of the tier's model; a
remembered @model doesn't come back then (it would win over MODEL).
TOKEN stands for the selection, at the prompt's start."
  (minibuffer-with-setup-hook
      (lambda ()
        (use-local-map (make-composed-keymap familiar-ask-minibuffer-map (current-local-map)))
        (add-hook 'completion-at-point-functions #'familiar-ask--keywords-capf nil t)
        (add-hook 'completion-at-point-functions #'familiar-mention-capf nil t)
        (dolist (capf (reverse familiar-ask-prompt-capfs))
          (add-hook 'completion-at-point-functions capf 50 t))
        (setq-local familiar-ask--prompt-p t)
        (setq-local familiar-ask--names (familiar-ask--modifier-names))
        (familiar-ask--token-setup token)
        (add-hook 'after-change-functions #'familiar-ask--highlight-modifiers nil t)
        (familiar-ask--highlight-modifiers)
        (run-hooks 'familiar-ask-prompt-setup-hook))
    (let ((prompt
           (read-string (format "Ask (%s%s): "
                                (or model (alist-get familiar-ask-tier familiar-models))
                                ;; Who answers when the prompt doesn't say.
                                (if (eq familiar-ask-backend 'agent) ", agent" ""))
                        (prog1 (if familiar-ask--draft
                                   (familiar-ask--with-token token familiar-ask--draft)
                                 (when-let* ((words (append
                                                     (and familiar-ask-remember-modifiers
                                                          (if model
                                                              (seq-remove (lambda (m) (string-prefix-p "@model" m))
                                                                          familiar-ask-modifiers)
                                                            familiar-ask-modifiers))
                                                     ;; Next to the cursor: DEL takes it out.
                                                     (and token (list token)))))
                                   (concat (string-join words " ") " ")))
                          (setq familiar-ask--draft nil))
                        'familiar-ask-history)))
      ;; `read-string' kept it with the token, `familiar-ask--keep-prompt-h'
      ;; without.
      (unless (equal prompt (familiar-ask--without-token prompt token))
        (setq familiar-ask-history (delete prompt familiar-ask-history)))
      (when (bound-and-true-p savehist-mode)
        (add-to-list 'savehist-additional-variables 'familiar-ask-history)
        (add-to-list 'savehist-additional-variables 'familiar-ask-modifiers))
      prompt)))

(defun familiar-ask--prefix-model (arg)
  "Who answers, from the prefix ARG of \\[familiar-ask]: (BACKEND . MODEL) or nil.
1, 2, 3 (M-1 …): the fast, smart, deep tier; a double prefix argument: pick
any model or agent."
  (pcase arg
    ('(16) (familiar-ask--resolve-model t))
    ((and (pred integerp) n (guard (<= 1 n 3)))
     (cons (or familiar-backend gptel-backend)
           (alist-get (nth (1- n) '(fast smart deep)) familiar-models)))))

;;;###autoload
(defun familiar-ask (prompt &optional fresh origin model)
  "Ask PROMPT about where you are.
FRESH t starts a fresh conversation, `follow-up' continues the running
one, nil does what `familiar-ask-follow-up' says; @new and @follow-up in
PROMPT win over it.  Interactively a prefix argument does the opposite of
the default, M-1, M-2, M-3 ask the fast, smart or deep model, a double
prefix argument asks which model or agent answers.  @echo answers in the
echo area, without a window.
ORIGIN is where it was asked from (`familiar-ask--capture'); from Lisp it
defaults to here and now.  It used to fall back to the last interactive
ask's, which could be another buffer minutes ago.  MODEL, (BACKEND .
MODEL) or (agent . TARGET), answers unless PROMPT has an @model.
Files, lines of them and headings that you name with @ (see
familiar-mention.el) go along; so does the selection, which the prompt
starts with, unless you delete it there."
  (interactive
   (pcase-let* ((model (familiar-ask--prefix-model current-prefix-arg))
                (`(,prompt . ,origin) (familiar-ask--read-about
                                       (familiar-ask--typed-origin)
                                       (and model (format "%s" (cdr model))))))
     (setq familiar-ask-modifiers (familiar-ask--modifiers prompt))
     (list prompt
           (and (equal current-prefix-arg '(4)) (if familiar-ask-follow-up t 'follow-up))
           origin model)))
  (pcase-let* ((names (plist-get origin :mentions))
               (`(,prompt . ,spec) (familiar-ask--model-spec (familiar-ask--mask prompt names)))
               (`(,prompt . ,effort) (familiar-ask--take-effort prompt))
               (familiar-ask--turn-effort (or effort familiar-ask--turn-effort))
               (`(,prompt . ,keywords) (familiar-ask--keywords prompt))
               (keywords (remq 'effort keywords))
               (bare (familiar-ask--without-token (familiar-ask--unmask prompt names)
                                                  (plist-get origin :region-token))))
    (when (string-blank-p bare) (user-error "Empty prompt"))
    ;; @model:NAME and a tier preset (@fast/@smart/@deep) clash: the preset
    ;; overrides the model gptel-side.  Error early instead of silently wrong.
    (when (and spec (not (eq spec t)))
      (let ((tier (seq-find (lambda (name)
                              (string-match-p (format "\\(?:^\\|[ \t]\\)@%s\\b" name) prompt))
                            '("fast" "smart" "deep"))))
        (when tier
          (user-error "@model:%s and @%s conflict — @%s would override the model; drop one"
                      spec tier tier))))
    (if (memq 'transient keywords)
        ;; With the token: it can still be deleted there.
        (familiar-ask--transient (familiar-ask--unmask prompt names)
                                 (or origin (familiar-ask--capture)) keywords spec)
      (let* ((prompt bare)
             (follow (cond ((memq 'new keywords) nil)
                           ((memq 'follow-up keywords) t)
                           ((eq fresh t) nil)
                           ((eq fresh 'follow-up) t)
                           (t familiar-ask-follow-up)))
             (echo (memq 'echo keywords))
             (origin (or origin (familiar-ask--capture)))
             (model (if spec (familiar-ask--resolve-model spec) model))
             ;; A follow-up stays with whoever answered the conversation last.
             (current (and follow (get-buffer familiar-ask--buffer-name)
                           (buffer-local-value 'familiar-ask--backend
                                               (get-buffer familiar-ask--buffer-name))))
             (backend (familiar-ask--backend-for keywords model current)))
        (when (and effort (not (eq backend 'agent)))
          (message "✦ familiar: @effort is the agent's; over the API the model thinks as set up"))
        (prog1
            (cond
             ;; @model:agent-shell and the like: handed to a running agent's own
             ;; window, which answers there.
             ((eq (car model) 'agent)
              (familiar-ask--hand-off prompt (cdr model) origin))
             ((or (memq 'inline keywords) (memq 'replace keywords))
              (familiar-ask--inline prompt origin (memq 'replace keywords) model backend))
             (t
              (familiar-ask--send
               (if echo (concat prompt "\n\n" familiar-ask--echo-instruction) prompt)
               follow echo origin keywords model backend)))
          (familiar-ask--say-attached (plist-get origin :attached)))))))

(defun familiar-ask--show (buf win)
  "Display BUF, from WIN when it's still there, unless BUF is on screen.
From WIN: asked from the minibuffer, the minibuffer window is selected.
With `familiar-ask-select' BUF's window is selected then, at the end of
the conversation.  Not while a minibuffer is open: leaving it would put
the selection back, and the caller shows BUF again after that."
  (when (buffer-live-p buf)
    (unless (get-buffer-window buf)
      (if (window-live-p win)
          (with-selected-window win (display-buffer buf))
        (display-buffer buf)))
    (when-let* ((familiar-ask-select)
                ((not (active-minibuffer-window)))
                (shown (get-buffer-window buf)))
      (select-window shown)
      (goto-char (point-max)))))

(defun familiar-ask--send (prompt follow echo origin &optional keywords model backend)
  "Put PROMPT and ORIGIN's context into the conversation and send it.
FOLLOW continues the running conversation; ECHO shows the answer in the
echo area instead of the conversation's window.  KEYWORDS (symbols) may
add tools for this turn (`familiar-ask-turn-tools-functions'); MODEL
\(BACKEND . MODEL) answers it instead of the conversation's model.
BACKEND `agent': the coding agent answers (MODEL then (claude . NAME), or a
tier named in PROMPT), else gptel."
  (if-let* ((running (and follow (get-buffer familiar-ask--buffer-name)))
            ((familiar-ask--answering-p running)))
      ;; An answer is still being written there: this is asked when it is done.
      (familiar-ask--enqueue
       running (list prompt follow echo origin keywords model backend))
    (familiar-ask--send-now prompt follow echo origin keywords model backend)))

(defun familiar-ask--send-now (prompt follow echo origin &optional keywords model backend)
  "Ask now, as `familiar-ask--send' describes.
PROMPT, FOLLOW, ECHO, ORIGIN, KEYWORDS, MODEL and BACKEND are its."
  (let* ((agent (eq backend 'agent))
         (tier (and agent (familiar-ask--take-tier prompt)))
         (prompt (if agent (car tier) prompt))
         (context (familiar-ask--context origin))
         (images (and (> familiar-ask-images 0) (familiar-ask--images prompt origin)))
         (attached (plist-get origin :attached))
         (buf (if (and follow (get-buffer familiar-ask--buffer-name))
                  (get-buffer familiar-ask--buffer-name)
                (familiar-ask--new-buffer))))
    (setq familiar-ask--origin origin)
    (with-current-buffer buf
      (familiar-ask--origin-keep origin)
      (goto-char (point-max))
      ;; gptel left an empty "** " (a bare "**" in older files): ask there.
      (skip-chars-backward " \t\n")
      (if (looking-back "^\\*\\*" (line-beginning-position))
          (progn (delete-region (point) (point-max)) (insert " "))
        (delete-region (point) (point-max))
        (insert "\n\n** "))
      (let ((lines (split-string (string-trim prompt) "\n"))
            (turn (point)))
        ;; Heading: the first line, stamped; the rest of the prompt below it.
        (insert (car lines) (format-time-string "  [%F %a %R]") "\n"
                (mapconcat (lambda (l) (concat l "\n")) (cdr lines) "")
                ;; Each on a line of its own: so gptel sends them to the
                ;; API's model (`gptel-track-media'), and you see what went.
                (mapconcat (lambda (file) (format "[[file:%s]]\n" (abbreviate-file-name file)))
                           images "")
                (familiar-ask--attached-block attached)
                context "\n")
        ;; Blocks folded: the context, what the prompt names, a library
        ;; prompt's instructions (familiar-prompts.el).
        (familiar-ask--fold-blocks turn))
      (goto-char (point-max)))
    (with-current-buffer buf (setq familiar-ask--echo echo))
    (if echo
        (message "✦ familiar: asking…")
      (familiar-ask--show buf (plist-get origin :window))
      ;; Leaving a minibuffer undoes the window changes made while it was
      ;; open (`read-minibuffer-restore-windows'): asked from M-x, the answer
      ;; vanished with C-g.  Show it again once that minibuffer is gone.
      (when (plist-get origin :minibuffer)
        (letrec ((again (lambda ()
                          (remove-hook 'minibuffer-exit-hook again)
                          (run-at-time 0 nil #'familiar-ask--show
                                       buf (plist-get origin :window)))))
          (add-hook 'minibuffer-exit-hook again))))
    ;; Doom's popup `display-buffer' can leave another buffer current, and
    ;; `gptel-send' sends whatever buffer is current: send explicitly here.
    (let ((extra (mapcan (lambda (f) (copy-sequence (funcall f keywords origin)))
                         familiar-ask-turn-tools-functions)))
      (with-current-buffer buf
        ;; Per turn: an @server's tools ride along only when asked for.
        (setq-local gptel-tools (append familiar-ask-tools extra))
        (if agent
            (familiar-ask--agent-send buf prompt
                                      (familiar-ask--agent-model model (cdr tier))
                                      context nil (append images attached))
          (setq familiar-ask--backend 'api)
          (when images (setq-local gptel-track-media t))
          (goto-char (point-max))
          (familiar-ask--send-with-model model))))
    buf))

(defun familiar-ask-pick-history ()
  "Replace the prompt with an earlier one, picked with completion."
  (interactive)
  (if (and (minibufferp) (fboundp 'consult-history))
      (consult-history familiar-ask-history)
    (let* ((enable-recursive-minibuffers t)
           (pick (completing-read
                  "Earlier prompt: "
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action familiar-ask-history string pred)))
                  nil t)))
      (delete-region (minibuffer-prompt-end) (point-max))
      (insert pick)))
  ;; The picking had commands of its own: `familiar-ask--token-h' looks.
  (setq this-command 'familiar-ask-pick-history))


;;;###autoload
(defun familiar-ask-new (prompt &optional origin)
  "Ask PROMPT in a fresh conversation.
ORIGIN is where it was asked from, as `familiar-ask--capture' describes."
  (interactive
   (pcase-let ((`(,prompt . ,origin) (familiar-ask--read-about (familiar-ask--typed-origin))))
     (list prompt origin)))
  (familiar-ask prompt t origin))

;;;###autoload
(defun familiar-ask-continue (prompt &optional origin)
  "Ask PROMPT in the running conversation (like @follow-up).
At once when nothing is being answered there; else it waits its turn and
is asked when the answer is complete (`familiar-ask-queue' shows what
waits).  ORIGIN is where it was asked from, as `familiar-ask--capture'
describes."
  (interactive
   (pcase-let ((`(,prompt . ,origin) (familiar-ask--read-about (familiar-ask--typed-origin))))
     (list prompt origin)))
  (familiar-ask prompt 'follow-up origin))

;;;; Editing a prompt in a buffer

(defvar familiar-ask-edit-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'familiar-ask-edit-send)
    (define-key map (kbd "C-c C-k") #'familiar-ask-edit-keep)
    (define-key map (kbd "C-c C-q") #'familiar-ask-edit-discard)
    (define-key map (kbd "M-p") #'familiar-ask-edit-previous)
    (define-key map (kbd "M-n") #'familiar-ask-edit-next)
    map))

(define-minor-mode familiar-ask-edit-mode
  "Minor mode for writing a `familiar-ask' prompt.
\\<familiar-ask-edit-mode-map>\\[familiar-ask-edit-send] sends,
\\[familiar-ask-edit-keep] keeps it for later, \\[familiar-ask-edit-discard]
discards it (into the history), \\[familiar-ask-edit-previous] and
\\[familiar-ask-edit-next] go through the history, and words complete as
in the minibuffer."
  :lighter " ✦prompt"
  (when familiar-ask-edit-mode
    (setq header-line-format '(:eval (familiar-ask--edit-header)))))

(defvar-local familiar-ask--edit-conversation nil
  "The conversation this prompt buffer writes a follow-up to, or nil.")

(defun familiar-ask--edit-put-back (text)
  "Put TEXT under the last heading of the conversation; return its buffer.
Close this prompt buffer.  Nil when it is no follow-up to one."
  (when-let* ((conversation familiar-ask--edit-conversation)
              ((buffer-live-p conversation)))
    (quit-window t)
    (pop-to-buffer conversation)
    (goto-char (point-max))
    (insert text)
    conversation))

(defvar-local familiar-ask--edit-header-keys nil
  "Cached key suffix for the prompt header (computed once per buffer).")

(defun familiar-ask--edit-header ()
  "Header line of the prompt buffer: where it asks from, and the keys."
  (let* ((origin familiar-ask--origin)
         (buf (plist-get origin :buffer))
         (region (plist-get origin :region))
         (keys (or familiar-ask--edit-header-keys
                   (setq familiar-ask--edit-header-keys
                         (substitute-command-keys
                          "\\[familiar-ask-edit-send] send · \\[familiar-ask-edit-keep] keep · \\[familiar-ask-edit-discard] discard · \\[familiar-ask-edit-previous]/\\[familiar-ask-edit-next] history")))))
    (format " ✦ Ask%s%s   %s"
            (if (buffer-live-p buf) (format " about %s" (buffer-name buf)) "")
            (if (and region (or familiar-ask--token-overlay (not familiar-ask--token)))
                (format " (region, %d chars)" (- (cdr region) (car region)))
              "")
            keys)))

(defun familiar-ask--open-editor (text)
  "Open the prompt buffer with TEXT, asking about `familiar-ask--origin'."
  (let ((origin-buf (plist-get familiar-ask--origin :buffer))
        (token (plist-get familiar-ask--origin :region-token)))
    (pop-to-buffer (get-buffer-create "*familiar-ask prompt*"))
    (erase-buffer)
    (org-mode)
    ;; @server keywords and words come from the place asked about.
    (when (buffer-live-p origin-buf)
      (setq default-directory (buffer-local-value 'default-directory origin-buf)))
    (insert (or text ""))
    (familiar-ask-edit-mode 1)
    (add-hook 'completion-at-point-functions #'familiar-ask--keywords-capf nil t)
    (add-hook 'completion-at-point-functions #'familiar-mention-capf nil t)
    (dolist (capf (reverse familiar-ask-prompt-capfs))
      (add-hook 'completion-at-point-functions capf 50 t))
    (setq-local familiar-ask--history-index -1)
    (setq-local familiar-ask--names (familiar-ask--modifier-names))
    (familiar-ask--token-setup token)
    (add-hook 'after-change-functions #'familiar-ask--highlight-modifiers nil t)
    (familiar-ask--highlight-modifiers)
    (when (fboundp 'evil-insert-state) (evil-insert-state))))

;;;###autoload
(defun familiar-ask-compose ()
  "Write a prompt in a buffer right away (multi-line), about where you are."
  (interactive)
  (familiar-ask--typed-origin)
  (familiar-ask--open-editor
   (familiar-ask--with-token (plist-get familiar-ask--origin :region-token)
                             (prog1 familiar-ask--draft (setq familiar-ask--draft nil)))))

(defun familiar-ask-edit-prompt ()
  "Move the prompt being typed into a buffer, like `org-edit-special'."
  (interactive)
  (let ((text (minibuffer-contents-no-properties)))
    (setq familiar-ask--draft text)
    (run-at-time 0 nil (lambda ()
                         (familiar-ask--open-editor
                          (prog1 familiar-ask--draft (setq familiar-ask--draft nil)))))
    (abort-recursive-edit)))

(defvar-local familiar-ask--history-index -1
  "Position in `familiar-ask-history' shown in the prompt buffer (-1: own text).")

(defun familiar-ask-edit-previous (n)
  "Replace the prompt with the Nth earlier one from the history."
  (interactive "p")
  (let ((i (+ familiar-ask--history-index n)))
    (cond ((>= i (length familiar-ask-history)) (user-error "No earlier prompt"))
          ((< i -1) (user-error "No later prompt"))
          (t (setq familiar-ask--history-index i)
             (erase-buffer)
             (when (>= i 0) (insert (nth i familiar-ask-history)))))))

(defun familiar-ask-edit-next (n)
  "Replace the prompt with the Nth later one from the history."
  (interactive "p")
  (familiar-ask-edit-previous (- n)))

(defun familiar-ask-edit-discard ()
  "Close the prompt buffer without sending; the text stays in the history."
  (interactive)
  (let ((text (familiar-ask--without-token (string-trim (buffer-string)) familiar-ask--token)))
    (unless (string-empty-p text) (add-to-history 'familiar-ask-history text))
    (setq familiar-ask--draft nil)
    (quit-window t)
    (message "Prompt discarded (it is in the history: M-p)")))

(defun familiar-ask-edit-send ()
  "Send the prompt in this buffer, along with its major mode."
  (interactive)
  (if familiar-ask--edit-conversation
      (let ((text (string-trim (buffer-string))))
        (when (string-empty-p text) (user-error "Empty prompt"))
        (add-to-history 'familiar-ask-history text)
        (when (familiar-ask--edit-put-back text) (familiar-ask-send-follow-up)))
    (familiar-ask--edit-send-new)))

(defun familiar-ask--edit-send-new ()
  "Ask the prompt in this buffer about where it was started."
  (let* ((text (string-trim (buffer-string)))
         (mode major-mode)
         ;; Where the prompt was started, not this prompt buffer.
         (origin (familiar-ask--settle familiar-ask--origin text)))
    (setq familiar-ask--draft nil)
    (add-to-history 'familiar-ask-history (familiar-ask--without-token text familiar-ask--token))
    (setq familiar-ask-modifiers (familiar-ask--modifiers text))
    (quit-window t)
    (familiar-ask (format "%s\n\n(Prompt written in %s.)" text mode) nil origin)))

(defun familiar-ask-edit-keep ()
  "Close the prompt buffer, keeping its text for the next `familiar-ask'.
A follow-up's goes under the last heading of its conversation, not sent."
  (interactive)
  (unless (familiar-ask--edit-put-back (string-trim (buffer-string)))
    (familiar-ask--edit-keep-draft)))

(defun familiar-ask--edit-keep-draft ()
  "Close the prompt buffer; its text is the next prompt's start."
  (setq familiar-ask--draft (familiar-ask--without-token
                             (string-trim (buffer-substring-no-properties (point-min) (point-max)))
                             familiar-ask--token))
  (quit-window t)
  (message "Prompt kept; M-ß brings it back"))

;;;; Earlier conversations

(defvar familiar-ask--conversations-cache (make-hash-table :test #'equal)
  "What `familiar-ask--conversation-info' read, by file: (MODIFIED . INFO).")

(defvar familiar-ask--conversation-candidates nil
  "The conversations last offered: alist (CANDIDATE . FILE).")

(defun familiar-ask--conversation-info (file)
  "What the conversation in FILE is: a plist.
:title its first prompt, :turns how many prompts, :agent non-nil when the
coding agent answered in it (its session id), :model the model last set,
:time when it began.  Read once per change of the file."
  (let ((modified (file-attribute-modification-time (file-attributes file)))
        (cached (gethash file familiar-ask--conversations-cache)))
    (if (and cached (equal (car cached) modified))
        (cdr cached)
      (let ((info
             (with-temp-buffer
               (insert-file-contents file)
               (let ((property (lambda (name)
                                 (goto-char (point-min))
                                 (and (re-search-forward (format "^:%s:[ \t]+\\(.+\\)$" name) nil t)
                                      (string-trim (match-string 1))))))
                 (list :agent (let ((id (funcall property "FAMILIAR_AGENT_SESSION")))
                                (and id (not (string-empty-p id)) id))
                       :model (funcall property "GPTEL_MODEL")
                       :title (progn
                                (goto-char (point-min))
                                (if (re-search-forward "^\\*\\* \\(.+?\\)\\(?:  \\[[0-9][^]]*\\]\\)?$" nil t)
                                    (match-string 1)
                                  ""))
                       :turns (how-many "^\\*\\* ." (point-min) (point-max))
                       :time (ignore-errors
                               (date-to-time
                                (replace-regexp-in-string
                                 "\\`\\(....\\)\\(..\\)\\(..\\)-\\(..\\)\\(..\\)\\(..\\)\\'"
                                 "\\1-\\2-\\3 \\4:\\5:\\6" (file-name-base file)))))))))
        (puthash file (cons modified info) familiar-ask--conversations-cache)
        info))))

(defun familiar-ask--conversation-live (file)
  "The state of the conversation in FILE right now, as text, or nil."
  (when-let* ((buf (find-buffer-visiting file)))
    (with-current-buffer buf
      (cond (familiar-ask--agent-turn "answering")
            ((and familiar-ask--agent-session
                  (fboundp 'familiar-agent-live-p)
                  (familiar-agent-live-p familiar-ask--agent-session))
             "agent running")
            (t "open")))))

(defun familiar-ask--conversation-group (time)
  "The heading a conversation begun at TIME is listed under."
  (let* ((day (lambda (time) (time-to-days time)))
         (ago (- (funcall day nil) (funcall day time))))
    (cond ((<= ago 0) "Today")
          ((= ago 1) "Yesterday")
          ((< ago 7) "This week")
          (t (format-time-string "%B %Y" time)))))

(defun familiar-ask--conversations ()
  "The saved conversations, newest first: alist (CANDIDATE . FILE).
A candidate is when it began and its first prompt; its text properties
carry what the picker says beside it."
  (setq familiar-ask--conversation-candidates
        (mapcar
         (lambda (file)
           (let* ((info (familiar-ask--conversation-info file))
                  (time (plist-get info :time))
                  (turns (plist-get info :turns))
                  (live (familiar-ask--conversation-live file)))
             (cons (propertize
                    (format "%s  %s"
                            (if time (format-time-string "%F %R" time) (file-name-base file))
                            (plist-get info :title))
                    'familiar-group (if time (familiar-ask--conversation-group time) "Earlier")
                    'familiar-annotation
                    (concat
                     (propertize
                      (format "  %d prompt%s  ·  %s%s"
                              turns (if (= turns 1) "" "s")
                              (if (plist-get info :agent) "agent" "API")
                              (if-let* ((model (plist-get info :model))) (concat "  ·  " model) ""))
                      'face 'completions-annotations)
                     (if live (propertize (concat "  ● " live) 'face 'success) "")))
                   file)))
         (sort (directory-files familiar-ask-directory t "\\.org\\'")
               (lambda (a b) (string> a b))))))

(defun familiar-ask--conversation-table (candidates)
  "A completion table of CANDIDATES (`familiar-ask--conversations').
Category `familiar-conversation' (for embark and marginalia), kept in the
order given, grouped by when, annotated with prompts, backend and model."
  (lambda (string predicate action)
    (if (eq action 'metadata)
        `(metadata
          (category . familiar-conversation)
          (display-sort-function . identity)
          (cycle-sort-function . identity)
          (annotation-function
           . ,(lambda (candidate) (get-text-property 0 'familiar-annotation candidate)))
          (group-function
           . ,(lambda (candidate transform)
                (if transform candidate
                  (get-text-property 0 'familiar-group candidate)))))
      (complete-with-action action candidates string predicate))))

(defun familiar-ask--conversation-file (candidate)
  "The file of CANDIDATE, one of the conversations last offered (or a file)."
  (or (cdr (assoc candidate familiar-ask--conversation-candidates))
      (and (file-exists-p candidate) candidate)
      (user-error "No such conversation: %s" candidate)))

(defun familiar-ask-open-conversation (candidate)
  "Reopen the conversation CANDIDATE names (see `familiar-ask-sessions')."
  (interactive (list (familiar-ask--read-conversation "Conversation: ")))
  (with-current-buffer (find-file-noselect (familiar-ask--conversation-file candidate))
    (familiar-ask--setup (current-buffer))
    ;; The one follow-ups asked from elsewhere go to.
    (familiar-ask--make-running (current-buffer))
    (pop-to-buffer (current-buffer))))

(defun familiar-ask--make-running (buf)
  "Make BUF the running conversation: the one for a follow-up.
The one that was is put away as a new conversation puts it away."
  (let ((old (get-buffer familiar-ask--buffer-name)))
    (unless (eq old buf)
      (when old
        (with-current-buffer old
          (if (and buffer-file-name (not (buffer-modified-p)) (not familiar-ask--agent-turn))
              (kill-buffer old)
            (rename-buffer (generate-new-buffer-name "*familiar-ask (old)*")))))
      (with-current-buffer buf
        (rename-buffer familiar-ask--buffer-name))))
  buf)

(declare-function familiar-agent-transport-forks-p "familiar-agent" (transport))
(defvar familiar-agent-transport)

(defun familiar-ask--fork-file (file)
  "Copy the conversation in FILE to a new one and return that one's buffer.
Its agent session, if it has one, is forked with its first turn; with an
agent that can't fork, the copy's agent is handed what was said instead."
  (let ((new (expand-file-name (format-time-string "%Y%m%d-%H%M%S.org")
                               familiar-ask-directory))
        (n 1))
    (while (or (file-exists-p new) (find-buffer-visiting new))
      (setq new (expand-file-name (format "%s-%d.org" (format-time-string "%Y%m%d-%H%M%S")
                                          (setq n (1+ n)))
                                  familiar-ask-directory)))
    (copy-file file new)
    (with-current-buffer (find-file-noselect new)
      (familiar-ask--setup (current-buffer))
      (when (familiar-ask--agent-kept-id)
        (require 'familiar-agent)
        (if (familiar-agent-transport-forks-p familiar-agent-transport)
            (familiar-ask--agent-property "FAMILIAR_AGENT_FORK" "t")
          (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION" "")
          (familiar-ask--agent-property "FAMILIAR_AGENT_SEEN" "0")))
      (familiar-ask--agent-property "FAMILIAR_FORKED_FROM" (file-name-base file))
      (let ((save-silently t) (inhibit-message t)) (save-buffer))
      (current-buffer))))

(defun familiar-ask-fork ()
  "Go on with this conversation in a copy, leaving this one as it is.
To try another direction: the copy has everything said so far, and so has
its agent (its session is forked), but what is asked there stays there.
The copy becomes the running conversation."
  (interactive)
  (let ((file (with-current-buffer (familiar-ask--conversation-buffer)
                (when familiar-ask--agent-turn
                  (user-error "The agent is still answering here; C-c C-k stops it"))
                (unless buffer-file-name
                  (user-error "This conversation has no file to copy"))
                (let ((save-silently t) (inhibit-message t)) (save-buffer))
                buffer-file-name)))
    (familiar-ask-fork-conversation file)))

(defun familiar-ask-fork-conversation (candidate)
  "Go on with the conversation CANDIDATE names in a copy of it.
See `familiar-ask-fork'."
  (interactive (list (familiar-ask--read-conversation "Fork conversation: ")))
  (let* ((file (familiar-ask--conversation-file candidate))
         (buf (familiar-ask--fork-file file)))
    (remhash file familiar-ask--conversations-cache)
    (familiar-ask--make-running buf)
    (pop-to-buffer buf)
    (goto-char (point-max))
    (message "✦ familiar: a copy of %s; ask on here" (file-name-base file))))

(defun familiar-ask-delete-conversation (candidate)
  "Delete the conversation CANDIDATE names, after asking; its agent ends."
  (interactive (list (familiar-ask--read-conversation "Delete conversation: ")))
  (let ((file (familiar-ask--conversation-file candidate)))
    (when (yes-or-no-p (format "Delete the conversation \"%s\"? "
                               (plist-get (familiar-ask--conversation-info file) :title)))
      (when-let* ((buf (find-buffer-visiting file)))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf))
      (delete-file file)
      (remhash file familiar-ask--conversations-cache)
      (message "Conversation deleted"))))

(defun familiar-ask-end-conversation-agent (candidate)
  "End the agent process of the conversation CANDIDATE names.
The conversation stays; a follow-up takes it up again."
  (interactive (list (familiar-ask--read-conversation "End the agent of: ")))
  (let ((buf (find-buffer-visiting (familiar-ask--conversation-file candidate))))
    (if (and buf (buffer-local-value 'familiar-ask--agent-session buf))
        (with-current-buffer buf
          (familiar-ask--agent-stop)
          (message "Its agent process ended"))
      (message "No agent process runs for it"))))

(defun familiar-ask-copy-conversation-file (candidate)
  "Copy the file name of the conversation CANDIDATE names."
  (interactive (list (familiar-ask--read-conversation "Copy the file of: ")))
  (kill-new (familiar-ask--conversation-file candidate))
  (message "%s" (car kill-ring)))

(defun familiar-ask--read-conversation (prompt)
  "Read one of the saved conversations with PROMPT; return its candidate."
  (let ((candidates (familiar-ask--conversations)))
    (unless candidates (user-error "No conversations saved yet"))
    (completing-read prompt (familiar-ask--conversation-table candidates) nil t)))

;;;###autoload
(defun familiar-ask-sessions ()
  "Reopen an earlier conversation, newest first.
Each is listed with when it began and its first prompt, under the day or
month it is from, with how many prompts it has, who answered (the API or
the agent), the model, and whether it is open or its agent runs.  With
embark: delete it, end its agent, copy its file's name."
  (interactive)
  (familiar-ask-open-conversation (familiar-ask--read-conversation "Conversation: ")))

;;;; Export

(defun familiar-ask--transcript ()
  "This conversation as Org, without the context blocks and the title."
  (let ((text (buffer-substring-no-properties (point-min) (point-max))))
    (with-temp-buffer
      (insert text)
      (goto-char (point-min))
      (while (re-search-forward "^#\\+begin_context\n\\(?:.*\n\\)*?#\\+end_context\n?" nil t)
        (replace-match ""))
      ;; gptel's saved state (a property drawer) and the title, at the top.
      (goto-char (point-min))
      (when (looking-at ":PROPERTIES:\n\\(?:.*\n\\)*?:END:\n+") (replace-match ""))
      (when (looking-at "#\\+title:.*\n+") (replace-match ""))
      (string-trim (buffer-string)))))

;;;###autoload
(defun familiar-ask-export (format)
  "Copy this conversation as FORMAT (org or markdown) to the kill ring."
  (interactive
   (list (intern (completing-read "Copy conversation as: " '("markdown" "org") nil t))))
  (let ((org (familiar-ask--transcript)))
    (kill-new
     (if (eq format 'org)
         org
       (require 'ox-md)
       (with-temp-buffer
         (insert org)
         (org-mode)
         (org-export-as 'md nil nil nil '(:with-toc nil :section-numbers nil)))))
    (message "Conversation copied as %s" format)))

;; Embark integration: actions on code spans, @keywords, history.  Looked
;; for next to the real file: a build directory of links may not have it yet,
;; and asking must not fail for want of it.
(load (expand-file-name "familiar-ask-embark"
                        (file-name-directory (file-truename load-file-name)))
      t t)

(provide 'familiar-ask)
;; After `provide': it needs this file.
(require 'familiar-ask-keys)
;;; familiar-ask.el ends here
