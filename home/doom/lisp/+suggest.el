;;; lisp/+suggest.el --- Copilot-like inline suggestions (minuet, Claude) -*- lexical-binding: t; -*-
;;
;; As you pause typing code, a suggestion for what comes next shows as ghost
;; text after point: the rest of the line or a whole block.  minuet-ai.el
;; does it, with Claude (the fast model, the API key gptel already uses).
;;
;;   TAB     take the whole suggestion
;;   M-RET   take its first line (C-u N M-RET: N lines)
;;   M-]  M-[   next / previous suggestion
;;   C-g     dismiss
;;   M-p     none showing: the last one that went away, back (no request);
;;           M-p again the one before, M-n newer.  M-n: ask for one
;;
;; In code buffers and in Org and Markdown (see Prose below); M-x minuet-show-suggestion
;; anywhere else.  With corfu's popup open too, TAB is corfu's (its map
;; comes first); once it's closed, TAB takes the suggestion.
;; Each pause is a request: debounce and throttle keep them few.
;;
;;; Code:

(declare-function gptel-api-key-from-auth-source "gptel" (&optional host user))

(defvar +suggest--key nil "The Anthropic API key, looked up once.")

(defun +suggest-api-key ()
  "The Anthropic key from auth-source, as gptel finds it (cached: minuet
asks before every request)."
  (or +suggest--key
      (setq +suggest--key (gptel-api-key-from-auth-source "api.anthropic.com"))))

(use-package! minuet
  :hook (prog-mode . minuet-auto-suggestion-mode)
  :config
  ;; Fast enough to see while you pause (measured 13:25: three continuations
  ;; took ~2 s and one request 15 s, past the 3 s timeout): one
  ;; continuation as you pause (M-] asks for more), half the context, 0.4 s
  ;; debounce, a 5 s timeout.
  (setq minuet-provider 'claude
        minuet-n-completions 1
        minuet-context-window 8000
        minuet-request-timeout 5
        minuet-auto-suggestion-debounce-delay 0.4
        minuet-auto-suggestion-throttle-delay 1.0)
  (plist-put minuet-claude-options :api-key #'+suggest-api-key)

  ;; Accept suggestion even when corfu popup is open: dismiss corfu first.
  ;; TAB goes to corfu (its map wins); C-l accepts the suggestion regardless.
  (defun +suggest/accept-force ()
    "Dismiss corfu if open, then accept the inline suggestion."
    (interactive)
    (when (and (fboundp 'corfu-quit) (bound-and-true-p corfu--frame))
      (corfu-quit))
    (minuet-accept-suggestion))

  (map! :map minuet-active-mode-map
        "TAB"   #'minuet-accept-suggestion
        [tab]   #'minuet-accept-suggestion
        "C-l"   #'+suggest/accept-force
        "M-RET" #'minuet-accept-suggestion-line
        "M-]"   #'minuet-next-suggestion
        "M-["   #'minuet-previous-suggestion
        "C-g"   #'minuet-dismiss-suggestion))


;;;; No thinking aloud ──────────────────────────────────────────────────────

;; Sometimes the model answers about the task instead of continuing the
;; text, despite the guidelines: "Looking at the context, the user is
;; writing…" showed as ghost text (2026-12-05).  Such a completion is
;; dropped before it is shown: one that names the prompt's markers, or
;; opens the way a remark about the task does and mentions the cursor, the
;; context or the completion.

(defconst +suggest-reasoning-opening
  (concat "\\`[ \t\n]*\\(?:Looking at\\|Based on\\|Given\\|I'll\\|I will\\|I need\\|"
          "I see\\|Let me\\|Okay\\|OK,\\|Sure\\|Here's\\|Here is\\|Note that\\|The user\\|The writer\\|The cursor\\|"
          "The heading\\|The line\\|The text\\|"
          "It looks like\\|It seems\\|This \\(?:is\\|looks\\|appears\\)\\)")
  "How a completion that talks about the task begins.")

(defun +suggest-reasoning-p (item)
  "Whether ITEM, a completion, is the model talking about the task."
  (let ((case-fold-search nil))
    (or (string-match-p "<\\(?:cursorPosition\\|contextBeforeCursor\\|contextAfterCursor\\|endCompletion\\)>" item)
        (and (string-match-p +suggest-reasoning-opening item)
             (let ((case-fold-search t))
               (string-match-p "\\<\\(?:cursor\\|context\\|completion\\|continu\\w*\\)\\>"
                               (substring item 0 (min 300 (length item)))))))))

(defvar +suggest--asked-by-key nil
  "Non-nil when a key asked for the suggestion that is coming.")

(defun +suggest-drop-reasoning-a (items)
  "Filter for minuet's parsed completion ITEMS: without remarks about the task.
Say so when a key asked and nothing is left: silence looks like a failure."
  (let ((left (seq-remove (lambda (item) (and (stringp item) (+suggest-reasoning-p item))) items)))
    (when (and +suggest--asked-by-key
               (seq-every-p (lambda (item) (or (not (stringp item)) (string-blank-p item))) left))
      (message "Nothing to add here"))
    (setq +suggest--asked-by-key nil)
    left))

(with-eval-after-load 'minuet
  (advice-add 'minuet--parse-completion-itmes-default :filter-return #'+suggest-drop-reasoning-a))


;;;; Prose: Org and Markdown ─────────────────────────────────────────────────

;; In Org and Markdown too, the way VS Code's Copilot suggests inline: the
;; rest of the sentence, the paragraph, a list item, a table row, the body
;; of a src block.  M-n / M-p in insert state cycle through the suggestions
;; (asking for some if none shows; nothing used those keys in Org's insert
;; state).  TAB takes one, C-g dismisses it.  M-RET stays Org's (a new item
;; or heading), not "take the first line".
(defvar minuet-claude-options)
(defvar minuet-active-mode-map)
(declare-function minuet-show-suggestion "ext:minuet" ())
(declare-function minuet-next-suggestion "ext:minuet" ())
(declare-function minuet-previous-suggestion "ext:minuet" ())

(defconst +suggest-org-markup-rule
  "This buffer is Org, not Markdown.  Write Org markup only: code, commands \
and keys as =verbatim= or ~code~ (never in backticks), bold as *bold* (never \
**bold**), emphasis as /so/, links as [[target][text]], headings with leading \
stars, source as #+begin_src LANG ... #+end_src (never fenced with ```)."
  "What the model is told about markup in an Org buffer.")

(defconst +suggest-markdown-markup-rule
  "This buffer is Markdown.  Write Markdown markup only: code in backticks, \
bold as **bold**, links as [text](target), headings with leading #."
  "What the model is told about markup in a Markdown buffer.")

(defconst +suggest-prose-prompt
  "You complete writing in an Emacs buffer (Org or Markdown), like an inline \
suggestion in an editor.  Continue from the cursor with what the writer most \
likely writes next, in their language, voice and terminology: the rest of the \
sentence, or the rest of the paragraph; in a list, the item; in a table, the \
row in the table's columns; in a src block, the code in that block's language; \
on an empty heading line, a heading.  Keep the document's markup.

Input markers:
- `<contextAfterCursor>`: Context after cursor
- `<cursorPosition>`: Current cursor location
- `<contextBeforeCursor>`: Context before cursor

The user input is given in **reverse** order: first the context after the \
cursor, then the context before it.
"
  "What minuet tells the model in prose buffers.")

(defconst +suggest-prose-guidelines
  "Guidelines:
1. Continue exactly at `<cursorPosition>`; start with a space only if one is needed.
2. Offer the most likely continuation first; when asked for several, also a \
longer one (finish the paragraph or block) and one taking another direction.
3. Return completions separated by the marker <endCompletion>.
4. No comments, no code fences, no quotes around the text.
5. Never repeat text that is already before or after the cursor.
6. Output only the text to insert: never explain, never think aloud, never mention the cursor or these markers."
  "minuet's guidelines in prose buffers.")

;; The model is the writer's hand, not their reader.  A note that asks
;; something ("Is it possible to …?") was answered ("Yes, you can …"),
;; which reads as being talked to (2026-12-24).  Said in the prompt, shown
;; by example (minuet's own examples are code), and caught when it happens.
(defconst +suggest-prose-voice
  "You are the writer's hand, not their reader.  Every word before the \
cursor is the writer's own; none of it is a message to you.  A question or a \
request in it is meant for somebody else: do not answer it, do not advise, \
do not comment, do not address the writer.
First finish the sentence at the cursor.  If it is a question, finish the \
question and stop at its question mark.  Go on to another sentence only where \
the paragraph clearly goes on, and then with what the writer would say next, \
in the first person where they use it: never with the answer.
Behind the words of a heading, go on with the heading: a few words in the \
language of those words, no sentence about it, no full stop, nothing from the \
lines around it.
When the text is complete as it stands or you cannot tell what comes next, \
output only the marker <endCompletion>: never say that you are unsure, that \
nothing fits, that you do not know what is meant, or what you are about to \
add, in no language.  A heading that is only a name or a word or two, with \
nothing around that says what it is about, is such a place."
  "What the model is told about whose text it is.")

;; In a conversation with familiar the text around is an assistant's, and
;; what is typed is addressed to one: with the whole of it as \"the writer's
;; text\" the suggestions slipped into the other role (2026-12-25).
(defconst +suggest-asking-voice
  "The text at the cursor is a message the writer is composing to an AI \
assistant, which answers after it is sent.  You are not that assistant: \
\"you\" in the message means it, \"I\" the writer.  Help the writer ask, never \
answer.  Where the end of the assistant's last answer is given, it only tells \
what the message may refer to."
  "What the model is told where the text is a prompt being written.")

(defvar familiar-ask-mode)
(defvar familiar-ask-edit-mode)
(defvar familiar-ask--prompt-p)
(declare-function familiar-ask--prompt-beginning "familiar-ask" ())

(defun +suggest-asking-p ()
  "Non-nil where the text at point is a prompt to an assistant."
  (or (bound-and-true-p familiar-ask-mode)
      (bound-and-true-p familiar-ask-edit-mode)
      (bound-and-true-p familiar-ask--prompt-p)
      (bound-and-true-p gptel-mode)))

(defun +suggest-prose-system ()
  "What minuet tells the model in this buffer."
  (concat +suggest-prose-prompt "\n" +suggest-prose-voice "\n"
          (and (+suggest-asking-p) (concat "\n" +suggest-asking-voice "\n"))))

;; Measured on 18 beginnings, each asked twice (2026-12-25), median and
;; slowest: as it was 1.8 s and 2.3 s, five answered the writer; with the
;; words above 1.0 s and 2.3 s, none did; without thinking 0.7 s and 0.9 s,
;; none where a suggestion comes by itself.  Thinking also used up the 256
;; tokens: some ended within a word.  Right after a question, where only a
;; key asks, two of six were answers without it: there it thinks.  So it does
;; after a whole sentence to an assistant, where it took the other role once
;; (\"I'm not sure which repo you mean\").
(defun +suggest-prose-request (request)
  "minuet's REQUEST, a plist with :body, without thinking where that is safe."
  (let ((body (plist-get request :body)))
    (plist-put request :body
               (if (or (+suggest-after-question-p)
                       (and (+suggest-asking-p)
                            (save-excursion (skip-chars-backward " \t\n")
                                            (memq (char-before) '(?. ?! ?:)))))
                   (plist-put body :max_tokens 1024)
                 (append '(:thinking (:type "disabled")) body)))))

(defvar +suggest-asking-excerpt 1500
  "How much of an assistant's last answer goes along with a prompt after it.")

(defun +suggest--asking-before (before)
  "BEFORE, the text up to point in a conversation, with the roles marked.
Only the prompt being written counts as the writer's."
  (if-let* (((bound-and-true-p familiar-ask-mode))
            (start (and (fboundp 'familiar-ask--prompt-beginning) (familiar-ask--prompt-beginning)))
            ((>= (point) start))
            (typed (buffer-substring-no-properties start (point)))
            (said (string-trim (string-remove-suffix typed before))))
      (concat "[The assistant's last answer ended so:]\n"
              (string-trim-right
               (substring said (max 0 (- (length said) +suggest-asking-excerpt))) "[* \t\n]+")
              "\n[End.  The writer's new message to the assistant:]\n"
              typed)
    before))

(defconst +suggest-prose-fewshots
  '((:role "user"
     :content "# language: org
<contextAfterCursor>

* TODO Renew the certificate
<contextBeforeCursor>
* TODO Is it possible to limit the backup to the home directory? <cursorPosition>")
    (:role "assistant"
     :content "Or does it need the system files as well?
<endCompletion>
")
    (:role "user"
     :content "# language: org
<contextAfterCursor>

<contextBeforeCursor>
How do I replace the filter in the <cursorPosition>")
    (:role "assistant"
     :content "kitchen hood?
<endCompletion>
")
    (:role "user"
     :content "# language: org
<contextAfterCursor>

<contextBeforeCursor>
- bread
- milk
- <cursorPosition>")
    (:role "assistant"
     :content "eggs
<endCompletion>
")
    ;; A heading of a name alone: nothing says what comes, so nothing comes.
    ;; ("Ich bin mir nicht sicher, was hier gemeint ist." came as ghost text
    ;; behind such a heading, 2026-12-25.)
    (:role "user"
     :content "# language: org
<contextAfterCursor>

[2026-11-02 Mo 08:40]
<contextBeforeCursor>
* TODO Call the plumber about the tap
[2026-11-01 So 17:12]

* TODO lantern relay <cursorPosition>")
    (:role "assistant"
     :content "<endCompletion>
"))
  "Examples for prose: a question is continued, not answered; where nothing
tells what comes next, nothing is offered.")

(defconst +suggest-answer-re
  (concat "\\`[ \t\n]*\\(?:Yes\\|No\\|Ja\\|Nein\\|Sure\\|Certainly\\|Absolutely\\|"
          "\\(?:Good\\|Great\\) question\\|It depends\\|That depends\\|"
          "You \\(?:can\\|could\\|should\\|might\\|may\\|need\\|would\\)\\|"
          "Du \\(?:kannst\\|könntest\\|solltest\\|musst\\)\\|Sie können\\|"
          "I\\(?: would\\|'d\\|’d\\) \\(?:recommend\\|suggest\\|say\\|start\\|go\\)\\|"
          "Ich würde\\|I think\\|In my opinion\\|The \\(?:best\\|short\\) \\(?:way\\|answer\\)\\|"
          "Consider\\|Try\\|Start \\(?:with\\|by\\)\\|To answer\\)\\b")
  "How a suggestion begins that answers the writer instead of writing on.")

(defun +suggest-after-question-p ()
  "Non-nil if the text before point ends with a question.
There a pause brings no suggestion: what follows a question is most often
its answer, which is not the writer's to write (\\[+suggest/next] still asks)."
  (and (or (derived-mode-p 'text-mode) (minibufferp))
       (save-excursion
         (skip-chars-backward " \t\n")
         (skip-chars-backward "\"'”’)*/_=~")
         (memq (char-before) '(?? ?？)))
       (not (and (derived-mode-p 'org-mode) (org-in-src-block-p)))))

(defconst +suggest-assistant-re
  (concat "\\<you\\(?:'re\\| are\\)? \\(?:mean\\|referring to\\)\\>"
          "\\|\\<\\(?:could\\|can\\) you \\(?:share\\|clarify\\|provide\\|specify\\|paste\\|tell me more\\)\\>"
          "\\|\\<I \\(?:can't\\|can’t\\|cannot\\|don't have\\|don’t have\\) \\(?:open\\|access\\|see\\|any access\\|access to\\)\\>"
          "\\|\\<\\(?:let me know\\|happy to help\\|you'd like me to\\|you’d like me to\\)\\>")
  "What an assistant says to the one who asks, not the other way round.")

(defun +suggest-answering-p (suggestion)
  "Non-nil if SUGGESTION answers the writer instead of writing on.
After a question by how it begins, in a prompt also by what only the
assistant would say."
  (or (and (+suggest-after-question-p)
           (let ((case-fold-search nil))
             (string-match-p +suggest-answer-re suggestion)))
      (and (+suggest-asking-p)
           (let ((case-fold-search t))
             (string-match-p +suggest-assistant-re suggestion)))))

(defun +suggest-only-question (suggestion)
  "SUGGESTION up to its first question mark, if it finishes a question.
\"the server? Running this should do it.\" asks and answers in one."
  (if (and (or (derived-mode-p 'text-mode) (minibufferp))
           (not (and (derived-mode-p 'org-mode) (org-in-src-block-p)))
           (string-match "\\`[^.!?\n]*[?？]+[\"'”’)*/_=~]*\\(?:[ \t\n]\\)" suggestion))
      (string-trim-right (match-string 0 suggestion))
    suggestion))

(defun +suggest-prose-h ()
  "Inline suggestions in this prose buffer, asked for prose."
  (when (and (require 'minuet nil t) (boundp 'minuet-claude-options))
    (setq-local minuet-claude-options
                (plist-put (copy-tree minuet-claude-options) :system
                           (list :template 'minuet-default-system-template
                                 ;; Asked for each time: whether this is a
                                 ;; conversation is known only later.
                                 :prompt #'+suggest-prose-system
                                 ;; Which markup: said outright, since the
                                 ;; model wrote `backticks` into Org
                                 ;; (2026-12-24) when it only read "keep the
                                 ;; document's markup".
                                 :guidelines (concat +suggest-prose-guidelines "\n7. "
                                                     (if (derived-mode-p 'org-mode)
                                                         +suggest-org-markup-rule
                                                       +suggest-markdown-markup-rule))
                                 :n-completions-template 'minuet-default-n-completion-template)))
    (setq-local minuet-claude-options
                (plist-put (plist-put minuet-claude-options :fewshots '+suggest-prose-fewshots)
                           :transform '(+suggest-prose-request)))
    (setq-local minuet-auto-suggestion-block-predicates
                (append '(+suggest-prose-mid-line-p +suggest-after-question-p)
                        (default-value 'minuet-auto-suggestion-block-predicates)))
    (minuet-auto-suggestion-mode 1)))

(add-hook! '(org-mode-hook markdown-mode-hook) #'+suggest-prose-h)

(map! :after org :map org-mode-map :i "M-n" #'+suggest/next :i "M-p" #'+suggest/previous)
;; The buffer an assistant prompt is written in is an Org buffer too, but
;; there these keys are the earlier prompts, as its top line says.
(map! :after familiar-ask :map familiar-ask-edit-mode-map
      :i "M-n" #'familiar-ask-edit-next :i "M-p" #'familiar-ask-edit-previous)
(map! :after markdown-mode :map markdown-mode-map :i "M-n" #'+suggest/next :i "M-p" #'+suggest/previous)

;; M-RET in Org is a new item or heading, also while a suggestion shows.
(declare-function minuet-dismiss-suggestion "ext:minuet" ())
(declare-function org-meta-return "org" (&optional arg))
(defun +suggest/org-meta-return (&optional arg)
  "Dismiss the suggestion, then Org's M-RET (ARG as there)."
  (interactive "P")
  (minuet-dismiss-suggestion)
  (org-meta-return arg))

(add-hook 'minuet-active-mode-hook
          (defun +suggest-org-keep-m-ret-h ()
            (when (derived-mode-p 'org-mode)
              (setq-local minor-mode-overriding-map-alist
                          (cons (cons 'minuet-active-mode
                                      (let ((map (make-sparse-keymap)))
                                        (set-keymap-parent map minuet-active-mode-map)
                                        (define-key map (kbd "M-RET") #'+suggest/org-meta-return)
                                        (define-key map (kbd "M-n") #'+suggest/next)
                                        (define-key map (kbd "M-p") #'+suggest/previous)
                                        map))
                                minor-mode-overriding-map-alist)))))

;; minuet trims every suggestion (right for code), so "I want to" got
;; "start…" glued on: "tostart".  In prose, a space comes back when the
;; cursor sits right after a word or punctuation and the suggestion starts
;; with a word.
;;
;; Not in the middle of a word, though: "Fors" got " eeable future" and
;; became "Fors eeable" (2026-12-24).  The space the model may have sent
;; is gone by then, so the spelling dictionary decides: the suggestion
;; finishes the word at point when it does not start with a word of its
;; own ("eeable", "letion", "teresting") and either the letters at point
;; are no word either ("Fors", "comp") or both together are one ("in" +
;; "teresting").  "use" + "minuet" keeps its space: "use" is a word and
;; "useminuet" is none.  Without a dictionary (jinx off) every suggestion
;; counts as starting a word, as before.

(declare-function jinx--word-valid-p "ext:jinx" (word))
(defvar jinx--dicts)

(defvar +suggest-word-p-function #'+suggest--jinx-word-p
  "Called with a string: non-nil when it is a word of the buffer's language.
nil for \"cannot tell\" is read as a word.")

(defun +suggest--jinx-word-p (word)
  "Whether WORD is spelled right here; t where no dictionary can say.
The minibuffer has none of its own: a buffer's that has one is asked."
  (cl-flet ((dict-p () (and (bound-and-true-p jinx-mode) (bound-and-true-p jinx--dicts))))
    (with-current-buffer (or (and (minibufferp) (not (dict-p))
                                  (seq-find (lambda (b) (with-current-buffer b (dict-p))) (buffer-list)))
                             (current-buffer))
      (or (not (and (dict-p) (fboundp 'jinx--word-valid-p)))
          (and (jinx--word-valid-p word) t)))))

(defun +suggest--finishes-word-p (before suggestion)
  "Whether SUGGESTION continues BEFORE, the letters right before point,
inside one word."
  (and (string-match "\\`[[:alpha:]]+" suggestion)
       (let ((first (match-string 0 suggestion))
             (case-fold-search nil))
         (and (string-match-p "\\`[[:lower:]]" first)
              (not (string-empty-p before))
              (not (funcall +suggest-word-p-function first))
              (or (not (funcall +suggest-word-p-function before))
                  (funcall +suggest-word-p-function (concat before first)))))))

(defun +suggest--letters-before-point ()
  "The run of letters right before point (\"\" after anything else)."
  (buffer-substring-no-properties
   (save-excursion (skip-chars-backward "[:alpha:]") (point)) (point)))

(defun +suggest-prose-space-a (args)
  "Filter for `minuet--display-suggestion' ARGS: spaces before prose."
  (if (and (or (derived-mode-p 'text-mode) (minibufferp))
           (memq (char-syntax (or (char-before) ?\s)) '(?w ?_ ?.))
           (not (memq (char-before) '(?\( ?\[ ?\" ?' ?/ ?- ?~ ?=))))
      (let ((before (+suggest--letters-before-point)))
        (cons (mapcar (lambda (s) (if (and (stringp s) (string-match-p "\\`[[:alnum:]([\"'“„*/=~]" s)
                                           (not (+suggest--finishes-word-p before s)))
                                      (concat " " s)
                                    s))
                      (car args))
              (cdr args)))
    args))


(defun +suggest-prose-mid-line-p ()
  "Non-nil when text follows point on this line: a suggestion there would
push it sideways, so in prose only M-n asks for one."
  (save-excursion (skip-chars-forward " \t.,;:!?)\\]}\"'”*/=~") (not (eolp))))

;; A suggestion is wrong when the model thinks aloud ("Wait, the cursor
;; sits…") or echoes the prompt's markers, and stale when the buffer changed
;; under an unmoved point while it was coming (a revert, an agent's edit):
;; minuet only checks that point is the same number.
(defconst +suggest-meta-re
  (concat "\\`[ \t\n]*\\(?:[-–—]+ *\\)?\\(?:Wait\\b\\|Hmm\\b\\|Let me\\b\\|Okay, \\|The cursor\\b\\|The user\\b\\|The heading is\\b\\)"
          "\\|\\bcursor\\(?:Position\\| position\\| sits\\| is at\\)"
          ;; Seen on bare headings, measured 2026-12-25.
          "\\|\\b[Ll]ikely continuation\\b\\|\\b[Aa] short completion\\b\\|\\boutput only the completion\\b"
          "\\|\\bthe user's \\(?:heading\\|text\\|note\\|line\\)\\b"
          "\\|</?\\(?:cursorPosition\\|contextAfterCursor\\|contextBeforeCursor\\|endCompletion\\)>")
  "Suggestions matching this are the model talking, not text to insert.")

;; Or it says that it has nothing to say: "I'm not sure what this is about
;; yet, so I'll leave the rest of the heading open." came after a heading of
;; one word (2026-12-25).  "I'm not sure" alone is something a writer writes;
;; these are not.
;; The same in the writer's other language, and as a sentence of its own:
;; "Ich bin mir nicht sicher, was hier gemeint ist." stood behind a heading
;; of two words (2026-12-25).  Only where the suggestion begins with it:
;; after "but" or mid-sentence it is the writer's own doubt.
(defconst +suggest-unsure-re
  (concat
   "\\`[ \t\n]*\\(?:"
   "I\\(?:'m\\|’m\\| am\\) not \\(?:sure\\|certain\\) what[^.\n]*\\(?:\\<is meant\\|\\<was meant\\|\\<you mean\\|\\<meant \\(?:here\\|by\\)\\|\\<this \\(?:is about\\|refers to\\)\\|\\<to make of\\)"
   "\\|I \\(?:don't\\|don’t\\|do not\\) know what \\(?:is meant\\|you mean\\|this \\(?:is about\\|refers to\\)\\|to \\(?:add\\|suggest\\)\\)"
   "\\|\\(?:It\\(?:'s\\|’s\\| is\\) \\)?\\(?:[Uu]nclear\\|[Nn]ot clear\\) what \\(?:is meant\\|this \\(?:is about\\|refers to\\|means\\)\\)"
   "\\|\\(?:Not enough\\|Without more\\|I\\(?: would\\|'d\\|’d\\)? need more\\|Need more\\) context\\>"
   "\\|Ich bin \\(?:mir \\)?\\(?:nicht \\(?:ganz \\)?sicher\\|unsicher\\), \\(?:was\\|welche[rs]?\\|worum\\|wie\\|ob\\|wohin\\)\\>"
   "\\|Ich weiß nicht\\(?: genau\\)?, \\(?:was\\|welche[rs]?\\|worum\\|wie\\) "
   "\\|\\(?:Mir ist \\|Es ist \\)?\\(?:nicht klar\\|[Uu]nklar\\), \\(?:was\\|welche[rs]?\\|worum\\) "
   "\\|Was \\(?:ist \\)?hier\\(?:mit\\)? gemeint\\>"
   "\\|\\(?:Ohne \\(?:mehr \\|weiteren \\)?Kontext\\|Zu wenig Kontext\\|Mehr Kontext\\)\\>"
   "\\)")
  "A suggestion that begins so says that the model does not know what to add.")

;; Behind the words of a heading a sentence in the first person that ends
;; with a full stop is the model speaking: a title is written on, not
;; commented.  Whatever the language, however it is worded.
(declare-function org-at-heading-p "org" (&optional invisible-not-ok))
(defun +suggest-in-heading-p ()
  "Non-nil behind the words of a heading that does not end a sentence."
  (and (derived-mode-p 'org-mode 'markdown-mode)
       (save-excursion
         (and (not (bolp))
              (progn (skip-chars-backward " \t") (not (memq (char-before) '(?. ?! ?? ?:))))
              (progn (beginning-of-line) (looking-at-p "\\(?:\\*+\\|#+\\) +[^ \n]"))))))

(defun +suggest-speaking-in-heading-p (suggestion)
  "Non-nil if SUGGESTION is no way a heading goes on, behind one.
A sentence with a full stop that says I, or more than one paragraph."
  (and (+suggest-in-heading-p)
       (let ((case-fold-search nil) (text (string-trim suggestion)))
         (or (string-search "\n\n" text)
             (and (string-match-p "[.!]\\'" text)
                  (string-match-p "\\(?:\\`\\|[ ,;(]\\)\\(?:I\\|[Ii]ch\\|[Mm]ir\\|[Mm]ich\\)\\(?:'m\\|’m\\|'ll\\|’ll\\|'d\\|’d\\|'ve\\|’ve\\)?[ ,]"
                                  text))))))

;; And a line that stands in the text already, offered once more ("Die
;; Bremse hinten schleift." from three lines above, behind a new heading).
(defun +suggest-repeats-p (suggestion)
  "Non-nil if SUGGESTION, three words or more, is a whole line near point."
  (let ((text (string-trim suggestion)))
    (and (>= (length (split-string text)) 3)
         (not (string-search "\n" text))
         (save-excursion
           (let ((from (max (point-min) (- (point) 3000)))
                 (to (min (point-max) (+ (point) 1000)))
                 (case-fold-search nil))
             (goto-char from)
             (re-search-forward (concat "^[ \t]*\\(?:[-+*] +\\)?" (regexp-quote text) "[ \t]*$") to t))))))

(defconst +suggest-shrug-re
  (concat "\\<\\(?:what\\|than\\) I can \\(?:infer\\|tell from\\|guess from\\)\\>"
          "\\|\\<I\\(?:'ll\\|’ll\\| will\\) leave \\(?:the rest\\|this\\|it\\)\\>[^.\n]*\\<\\(?:open\\|blank\\|empty\\|as is\\)\\>"
          "\\|\\<\\(?:no\\|not a\\|without a\\) \\(?:clear\\|obvious\\|natural\\|good\\) \\(?:continuation\\|completion\\)\\>"
          "\\|\\<\\(?:nothing\\|continuation\\|completion\\) to \\(?:suggest\\|complete\\|continue\\)\\>"
          "\\|\\<I \\(?:can't\\|can’t\\|cannot\\|don't\\|don’t\\) [^.\n]*\\<\\(?:continuation\\|completion\\|come next\\|comes next\\)\\>")
  "Suggestions matching this say that there is nothing to suggest.")

;; And garbled: one word or a few over and over ("the the the the …" came
;; as a suggestion on a heading line, 2026-12-24).
(defun +suggest-garbled-p (suggestion)
  "Non-nil if SUGGESTION says the same one to three words over and over.
Four times one word in a row, or three times a pair or a triple."
  (let* ((words (split-string (downcase suggestion) "[^[:alnum:]]+" t))
         (n (length words))
         (found nil))
    (dolist (size '(1 2 3))
      (let ((need (if (= size 1) 4 3))
            (i 0))
        (while (and (not found) (<= (+ i (* size need)) n))
          (let ((unit (seq-subseq words i (+ i size)))
                (k 1))
            (while (and (< k need)
                        (equal unit (seq-subseq words (+ i (* k size)) (+ i (* (1+ k) size)))))
              (setq k (1+ k)))
            (when (= k need) (setq found t)))
          (setq i (1+ i)))))
    found))

;; And Markdown in Org, whatever the prompt says: what can be put right is.
(declare-function org-in-src-block-p "org" (&optional inside element))
(defun +suggest-org-markup (suggestion)
  "SUGGESTION with Markdown's code and bold turned into Org's.
`code` becomes =code= and **bold** becomes *bold*; a suggestion with a
code fence is left as it is.  Not inside a src block, where a backtick is
the language's."
  (if (or (not (derived-mode-p 'org-mode))
          (string-match-p "```" suggestion)
          (org-in-src-block-p))
      suggestion
    (replace-regexp-in-string
     "\\*\\*\\([^*\n]+?\\)\\*\\*" "*\\1*"
     (replace-regexp-in-string "`\\([^`\n]+?\\)`" "=\\1=" suggestion))))

(defvar-local +suggest--asked nil
  "(POINT . `buffer-chars-modified-tick') when suggestions were last asked for.")

(defun +suggest-ask-a (&rest _)
  "Remember where and on what text suggestions were asked for."
  (+suggest--count :asked)
  (setq +suggest--asked (cons (point) (buffer-chars-modified-tick))))

(defvar +suggest--stats (list :asked 0 :shown 0 :empty 0 :talking 0 :stale 0)
  "Since Emacs started: suggestions asked for, shown, and dropped by reason.")

(defun +suggest--count (key &optional n)
  (setq +suggest--stats (plist-put +suggest--stats key (+ (or n 1) (plist-get +suggest--stats key)))))

(defvar +suggest--recalling nil
  "Non-nil while a suggestion that went away is shown again (`+suggest/again').")

(defun +suggest-sane-a (args)
  "Filter for `minuet--display-suggestion' ARGS: drop stale and talking ones.
One brought back (`+suggest/again') was checked when it first came."
  (if +suggest--recalling args
    (setq +suggest--recalled nil)       ; a fresh one: M-n/M-p cycle it
    (let* ((all (seq-filter #'stringp (car args)))
           (items (mapcar (lambda (s) (+suggest-org-markup (+suggest-only-question s)))
                          (seq-remove (lambda (s) (or (string-match-p +suggest-meta-re s)
                                                      (string-match-p +suggest-shrug-re s)
                                                      (let ((case-fold-search nil))
                                                        (string-match-p +suggest-unsure-re s))
                                                      (+suggest-speaking-in-heading-p s)
                                                      (+suggest-repeats-p s)
                                                      (+suggest-garbled-p s)
                                                      ;; One line is read there.
                                                      (and (minibufferp) (string-search "\n" (string-trim s)))
                                                      (+suggest-answering-p s)))
                                      all)))
           (stale (and +suggest--asked (eq (point) (car +suggest--asked))
                       (/= (buffer-chars-modified-tick) (cdr +suggest--asked)))))
      (+suggest--count :talking (- (length all) (length items)))
      (cond ((null all) (+suggest--count :empty))
            (stale (+suggest--count :stale) (setq items nil))
            (items (+suggest--count :shown)))
      (cons items (cdr args)))))

(defun +suggest/stats ()
  "How inline suggestions fared since Emacs started, in the echo area."
  (interactive)
  (message "Suggestions: %d asked, %d shown; dropped: %d empty, %d stale (text changed meanwhile), %d talking.  Not answered in %ss or answered after you moved on: the rest."
           (plist-get +suggest--stats :asked) (plist-get +suggest--stats :shown)
           (plist-get +suggest--stats :empty) (plist-get +suggest--stats :stale)
           (plist-get +suggest--stats :talking)
           (bound-and-true-p minuet-request-timeout)))
(with-eval-after-load 'minuet
  (advice-add 'minuet-show-suggestion :before #'+suggest-ask-a)
  (advice-add 'minuet--display-suggestion :filter-args #'+suggest-sane-a)
  (advice-add 'minuet--display-suggestion :filter-args #'+suggest-prose-space-a))


;;;; Bring back a suggestion that went away ───────────────────────────────

;; A suggestion goes when you move or type something it doesn't start with,
;; and asking again gives another one: the good one noticed a second too
;; late was gone.  Each one that goes (unless taken) is kept here, with
;; where it stood and the text around it.  M-p with none showing brings
;; the last back, without asking the model: where you are if you typed its
;; start (the rest shows), else where it stood, the cursor back there,
;; while the text around is unchanged.  M-p again: the one before; M-n:
;; newer.  M-n with none showing asks for a new one, as before.
(defvar +suggest-recall-size 10 "How many suggestions that went away are kept per buffer.")

(defvar-local +suggest--recall nil
  "Suggestions that went away, newest first: plists (:marker :before :after
:suggestions :index).")

(defvar-local +suggest--recalled nil
  "Index in `+suggest--recall' of the suggestion brought back now, or nil.")

(defvar +suggest--taking nil "Non-nil while a suggestion is being taken (not kept).")

(defvar minuet--current-overlay)
(defvar minuet--current-suggestions)
(defvar minuet--current-suggestion-index)
(declare-function minuet--display-suggestion "ext:minuet" (suggestions &optional index))

(defconst +suggest--recall-context 60
  "Characters before and after a suggestion that must be unchanged to bring it back.")

(defun +suggest--keep-a (&rest _)
  "Before minuet removes a suggestion: keep it, unless it is being taken."
  (when-let* (((not (or +suggest--taking +suggest--recalling)))
              (ov minuet--current-overlay)
              ((overlay-buffer ov))
              (suggestions (seq-filter #'stringp minuet--current-suggestions)))
    (with-current-buffer (overlay-buffer ov)
      (let ((pos (overlay-start ov)))
        ;; The same one again (cycled, redrawn, brought back): moved to the front.
        (setq +suggest--recall
              (cl-remove-if (lambda (e) (and (eql (marker-position (plist-get e :marker)) pos)
                                             (equal (plist-get e :suggestions) suggestions)
                                             (progn (set-marker (plist-get e :marker) nil) t)))
                            +suggest--recall))
        (push (list :marker (copy-marker pos)
                      :before (buffer-substring-no-properties
                               (max (point-min) (- pos +suggest--recall-context)) pos)
                      :after (buffer-substring-no-properties
                              pos (min (point-max) (+ pos +suggest--recall-context)))
                      :suggestions suggestions
                      :index minuet--current-suggestion-index)
              +suggest--recall)
        (when (nthcdr +suggest-recall-size +suggest--recall)
          (set-marker (plist-get (car (last +suggest--recall)) :marker) nil)
          (setq +suggest--recall (butlast +suggest--recall)))))))

(defun +suggest--taking-a (fn &rest args)
  "Around minuet's take commands (FN with ARGS): the suggestion isn't kept."
  (let ((+suggest--taking t)) (apply fn args)))

(defun +suggest--recall-fit (entry)
  "Where and what ENTRY can show now: (POS SUGGESTIONS INDEX), or nil.
Where you are, when the text since its place is what it starts with;
else at its place, when the text around that is unchanged."
  (let* ((pos (marker-position (plist-get entry :marker)))
         (before (plist-get entry :before))
         (after (plist-get entry :after))
         (suggestions (plist-get entry :suggestions))
         (index (or (plist-get entry :index) 0)))
    (when (and pos (>= (- pos (point-min)) (length before))
               (equal (buffer-substring-no-properties (- pos (length before)) pos) before))
      (let* ((typed (and (> (point) pos) (<= (- (point) pos) 200)
                         (buffer-substring-no-properties pos (point))))
             (rest (and typed
                        (delq nil (mapcar (lambda (s) (and (string-prefix-p typed s)
                                                           (length> s (length typed))
                                                           (substring s (length typed))))
                                          suggestions)))))
        (cond (rest (list (point) rest 0))
              ((and (<= (+ pos (length after)) (point-max))
                    (equal (buffer-substring-no-properties pos (+ pos (length after))) after))
               (list pos suggestions index)))))))

(defun +suggest--recall-show (from step)
  "Show the first kept suggestion that fits, from index FROM going STEP.
Non-nil when one showed."
  (cl-loop for i = from then (+ i step)
           while (and (>= i 0) (< i (length +suggest--recall)))
           for fit = (+suggest--recall-fit (nth i +suggest--recall))
           when fit
           return (pcase-let ((`(,pos ,suggestions ,index) fit))
                    (goto-char pos)
                    (let ((+suggest--recalling t))   ; not kept twice, not "stale"
                      (minuet--display-suggestion suggestions index))
                    (setq +suggest--recalled i)
                    (message "Brought back (%d of %d kept)%s" (1+ i) (length +suggest--recall)
                             (if (< (1+ i) (length +suggest--recall)) ": M-p the one before" ""))
                    t)))

(defun +suggest--recalled-showing-p ()
  "Non-nil when the suggestion showing is one brought back."
  (and +suggest--recalled (bound-and-true-p minuet-active-mode)
       (memq last-command '(+suggest/again +suggest/next +suggest/previous))))

(defun +suggest/again ()
  "Bring back the last suggestion that went away, without asking the model."
  (interactive)
  (unless (+suggest--recall-show 0 1)
    (user-error "No suggestion to bring back here (none kept, or the text around it changed)")))

(defun +suggest/next ()
  "The next inline suggestion; ask for some when none shows.
Showing one brought back (\\[+suggest/previous]): the newer kept one."
  (interactive)
  (cond ((+suggest--recalled-showing-p)
         (unless (+suggest--recall-show (1- +suggest--recalled) -1)
           (message "No newer one kept")))
        ((bound-and-true-p minuet-active-mode) (minuet-next-suggestion))
        (t (setq +suggest--asked-by-key t)
           (minuet-show-suggestion))))

(defun +suggest/previous ()
  "The previous inline suggestion.  None showing: bring back the last that
went away (no request), or ask for one when none is kept for here.
Showing one brought back: the one kept before it."
  (interactive)
  (cond ((+suggest--recalled-showing-p)
         (unless (+suggest--recall-show (1+ +suggest--recalled) 1)
           (message "No older one kept")))
        ((bound-and-true-p minuet-active-mode) (minuet-previous-suggestion))
        ((+suggest--recall-show 0 1))
        (t (minuet-show-suggestion))))

(with-eval-after-load 'minuet
  (advice-add 'minuet--cleanup-suggestion :before #'+suggest--keep-a)
  (dolist (take '(minuet-accept-suggestion minuet-accept-suggestion-line minuet-accept-suggestion-word))
    (advice-add take :around #'+suggest--taking-a)))


;;;; Inline suggestions in the minibuffer ────────────────────────────────────

;; Where free text is read in the minibuffer (rename-buffer, a question to
;; familiar), ghost text suggests the rest after a short idle.  The model
;; sees what command opened the prompt, the current buffer name and mode,
;; and the text typed so far.  Not where a list of candidates completes
;; (M-x, a file), nor at `:' and `/'; and never where a password is typed,
;; which would be sent along.

(defconst +suggest-minibuffer-prompt
  "You complete a minibuffer prompt in Emacs, like inline suggestions in an \
editor.  The user is typing a command argument; suggest the most likely \
continuation.  You are told which command opened the prompt, the buffer name \
and major mode.  Reply with only the text to insert, on one line: the rest \
of the word or name being typed, a few words at most.  Never explain, never \
say what you will do.  When you cannot tell, reply with only <endCompletion>.

Input markers:
- `<contextAfterCursor>`: Context after cursor (usually empty)
- `<cursorPosition>`: Current cursor location
- `<contextBeforeCursor>`: Context before cursor (includes the prompt text)"
  "System prompt for minibuffer inline suggestions.")

(defconst +suggest-minibuffer-fewshots
  '((:role "user"
     :content "<contextAfterCursor>

<contextBeforeCursor>
Rename buffer (to new name): garden pl<cursorPosition>")
    (:role "assistant" :content "an
<endCompletion>
")
    (:role "user"
     :content "<contextAfterCursor>

<contextBeforeCursor>
Commit summary: fix the <cursorPosition>")
    (:role "assistant" :content "typo in the README
<endCompletion>
"))
  "Examples for the minibuffer: only the rest, no word about it.")

(defvar minuet--current-overlay)
(defun +suggest-minibuffer-first-h ()
  "The suggestion before what else is shown at the end of the minibuffer.
A prompt's rating stood between the words and their continuation.  The
cursor stays at the words: of several strings that ask for it (`cursor')
the last one got it."
  (when (minibufferp)
    (when (and minuet-active-mode (overlayp minuet--current-overlay))
      (overlay-put minuet--current-overlay 'priority 1000))
    (dolist (ov (overlays-in (point-max) (point-max)))
      (when-let* (((not (overlay-get ov 'minuet)))
                  (text (overlay-get ov 'after-string))
                  ((not (string-empty-p text))))
        (setq text (copy-sequence text))
        (put-text-property 0 1 'cursor (not minuet-active-mode) text)
        (overlay-put ov 'after-string text)))))
(add-hook 'minuet-active-mode-hook #'+suggest-minibuffer-first-h)

(defvar +suggest-minibuffer-idle-delay 0.6
  "Seconds idle in the minibuffer before showing a suggestion.")

(defvar read-passwd-map)

(defun +suggest-secret-p ()
  "Non-nil if what is typed in this minibuffer may be a secret."
  (or (bound-and-true-p read-passwd-mode)
      (memq 'read-passwd--hide-password post-command-hook)
      (memq 'read-passwd--hide-password after-change-functions)
      (and (boundp 'read-passwd-map)
           (memq read-passwd-map (list (current-local-map)
                                       (and (current-local-map) (keymap-parent (current-local-map))))))
      (let ((case-fold-search t))
        (string-match-p "passw\\|passphrase\\|passcode\\|\\<pin\\>\\|secret\\|token\\|\\<key\\>\\|kennwort"
                        (or (minibuffer-prompt) "")))))

(defun +suggest-minibuffer-empty-p ()
  "Non-nil while nothing is typed: a request then only delays the next."
  (string-blank-p (minibuffer-contents-no-properties)))

(defun +suggest-minibuffer-p ()
  "Non-nil if this minibuffer reads free text to suggest the rest of."
  (and (minibufferp)
       (= (minibuffer-depth) 1)
       (not minibuffer-completion-table)
       (not (memq (bound-and-true-p evil-ex-current-buffer) (list (window-buffer (minibuffer-selected-window)))))
       (not (string-match-p "\\`[:/?]\\'" (string-trim (or (minibuffer-prompt) ""))))
       (not (+suggest-secret-p))))

(defun +suggest-minibuffer-setup-h ()
  "Enable inline suggestions in this minibuffer after a brief idle."
  (when (and (+suggest-minibuffer-p)
             (require 'minuet nil t)
             (boundp 'minuet-claude-options))
    (let ((cmd (or current-minibuffer-command this-command))
          (buf (and (minibuffer-selected-window)
                    (window-buffer (minibuffer-selected-window))))
          (mode (and (minibuffer-selected-window)
                     (buffer-local-value 'major-mode
                                         (window-buffer (minibuffer-selected-window))))))
      (setq-local minuet-claude-options
                  (plist-put
                   (plist-put (copy-tree minuet-claude-options) :system
                              (list :template 'minuet-default-system-template
                                    :prompt (format "%s\n\nContext: command=%s buffer=%s mode=%s"
                                                    ;; A question is prose, not an argument.
                                                    (if (+suggest-asking-p) (+suggest-prose-system)
                                                      +suggest-minibuffer-prompt)
                                                    cmd (and buf (buffer-name buf)) mode)
                                    :guidelines ""
                                    :n-completions-template 'minuet-default-n-completion-template))
                   :api-key #'+suggest-api-key))
      (setq-local minuet-claude-options
                  (plist-put (plist-put minuet-claude-options :transform '(+suggest-prose-request))
                             :fewshots (if (+suggest-asking-p) '+suggest-prose-fewshots
                                         '+suggest-minibuffer-fewshots)))
      (when (+suggest-asking-p)
        (setq-local minuet-auto-suggestion-block-predicates
                    (cons #'+suggest-after-question-p
                          (default-value 'minuet-auto-suggestion-block-predicates))))
      ;; Asked again each time: what is set up later may hide what is typed.
      (setq-local minuet-auto-suggestion-block-predicates
                  (append '(+suggest-secret-p +suggest-minibuffer-empty-p)
                          minuet-auto-suggestion-block-predicates))
      (setq-local minuet-context-window 2000)
      (setq-local minuet-auto-suggestion-debounce-delay +suggest-minibuffer-idle-delay)
      (minuet-auto-suggestion-mode 1))))

(add-hook 'minibuffer-setup-hook #'+suggest-minibuffer-setup-h 80)

;; Code buffers too: M-n / M-p in insert state, also while one shows.
(map! :after minuet :map minuet-active-mode-map "M-n" #'+suggest/next "M-p" #'+suggest/previous)
(map! :map prog-mode-map :i "M-n" #'+suggest/next :i "M-p" #'+suggest/previous)
;;;; Narrowed buffers (Org capture): minuet's context counted from 1

;; `minuet--get-context' (minuet 2026-10-09, still so upstream) takes the
;; characters before point as `point' itself, not (- point (point-min)).
;; In a narrowed buffer far into its file (an Org capture at the end of
;; inbox.org) it then reached before the narrowing: args-out-of-range from
;; its debounce timer at every pause, 109 times one evening.  The same
;; function, counting from `point-min'.
(defvar minuet-context-window)
(defvar minuet-context-ratio)
(declare-function minuet--add-language-comment "ext:minuet" ())
(declare-function minuet--add-tab-comment "ext:minuet" ())

(defun +suggest--get-context ()
  "`minuet--get-context', right in narrowed buffers too."
  (let* ((point (point))
         (n-chars-before (- point (point-min)))
         (point-max (point-max))
         (n-chars-after (- point-max point))
         (before-start (point-min))
         (after-end point-max)
         (is-incomplete-before nil)
         (is-incomplete-after nil))
    (when (>= (+ n-chars-before n-chars-after) minuet-context-window)
      (cond ((< n-chars-before (* minuet-context-ratio minuet-context-window))
             (setq after-end (+ point (- minuet-context-window n-chars-before))
                   is-incomplete-after t))
            ((< n-chars-after (* (- 1 minuet-context-ratio) minuet-context-window))
             (setq before-start (- point (- minuet-context-window n-chars-after))
                   is-incomplete-before t))
            (t
             (setq is-incomplete-before t
                   is-incomplete-after t
                   after-end (+ point (floor (* minuet-context-window (- 1 minuet-context-ratio))))
                   before-start (+ (point-min)
                                   (max 0 (- n-chars-before
                                             (floor (* minuet-context-window minuet-context-ratio)))))))))
    `(:before-cursor ,(+suggest--asking-before (buffer-substring-no-properties before-start point))
      :after-cursor ,(buffer-substring-no-properties point after-end)
      :language-and-tab ,(format "%s\n%s" (minuet--add-language-comment) (minuet--add-tab-comment))
      :is-incomplete-before ,is-incomplete-before
      :is-incomplete-after ,is-incomplete-after)))

(with-eval-after-load 'minuet
  (advice-add 'minuet--get-context :override #'+suggest--get-context))

(provide '+suggest)
;;; +suggest.el ends here
