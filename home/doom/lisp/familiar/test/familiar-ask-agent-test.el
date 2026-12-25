;;; familiar-ask-agent-test.el --- familiar-ask answered by the agent -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; M-ß with the coding agent answering: no network, no Claude Code.  The
;; agent is test/fixtures/fake-claude.sh (a real process writing a recorded
;; stream); `gptel-send' is replaced by a recorder, so a turn that should
;; have gone to the agent and went to the API fails the test, and the other
;; way round.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(unless (fboundp 'test-familiar--with)
  (load (expand-file-name "familiar-test" (file-name-directory (or load-file-name buffer-file-name))) nil t))
(when test-familiar-available
  (require 'familiar-ask)
  (require 'familiar-agent)
  (require 'familiar-agent-claude)
  (require 'familiar-prompts)
  (require 'familiar-history))

(defconst test-ask-agent--fixtures
  (expand-file-name "fixtures/" (file-name-directory (or load-file-name buffer-file-name))))

(defvar test-ask-agent--api nil "Buffers `gptel-send' was called in.")

(defmacro test-ask-agent--with (stream mode &rest body)
  "Run BODY asking from a buffer, the agent being the fake writing STREAM in MODE.
Bound in BODY: `args' and `stdin', files the fake writes its arguments and
what it reads to; `origin', the buffer asked from.  Ledger, history and
conversations go to temporary places."
  (declare (indent 2))
  `(progn
     (skip-unless test-familiar-available)
     (let* ((args (make-temp-file "familiar-args"))
            (stdin (make-temp-file "familiar-stdin"))
            (familiar-agent-claude-command
             (list (expand-file-name "fake-claude.sh" test-ask-agent--fixtures)))
            (familiar-agent-transport 'claude)
            (familiar-ask-directory (make-temp-file "familiar-ask" t))
            (familiar-history-directory (make-temp-file "familiar-history" t))
            (familiar-history-enabled t)
            (familiar-ledger-file (make-temp-file "familiar-ledger"))
            (familiar--spent nil)
            (familiar-budget nil)
            (familiar-ask--buffer-name "*familiar-ask-agent-test*")
            (familiar-backend test-familiar-backend)
            (familiar-ask-backend 'api)
            (familiar-ask-agent-tools nil)
            (familiar-ask-agent-builtin-tools nil)
            (familiar-ask-agent-effort nil)
            (familiar-ask-agent-prewarm t)
            (familiar-ask--agent-spare nil)
            (familiar-ask-follow-up nil)
            (familiar-notify-function #'ignore)
            (test-ask-agent--api nil)
            (inhibit-message t)
            (process-environment
             (append (list (concat "FAKE_CLAUDE_STREAM="
                                   (expand-file-name ,stream test-ask-agent--fixtures))
                           (concat "FAKE_CLAUDE_MODE=" (or ,mode ""))
                           (concat "FAKE_CLAUDE_ARGS=" args)
                           (concat "FAKE_CLAUDE_STDIN=" stdin))
                     process-environment)))
       (cl-letf (((symbol-function 'gptel-send)
                  (lambda (&rest _) (push (current-buffer) test-ask-agent--api)))
                 ((symbol-function 'display-buffer) (lambda (&rest _) nil)))
         (unwind-protect
             (with-temp-buffer
               (org-mode)
               (insert "Some text here\n")
               (let ((origin (current-buffer)))
                 (ignore origin)
                 ,@body))
           (familiar-ask--agent-spare-discard)
           (familiar-agent-stop-all)
           (dolist (b (buffer-list))
             (when (string-prefix-p "*familiar-ask-agent-test*" (buffer-name b))
               (with-current-buffer b (set-buffer-modified-p nil))
               (kill-buffer b)))
           (delete-directory familiar-ask-directory t)
           (delete-directory familiar-history-directory t)
           (mapc #'delete-file (list args stdin familiar-ledger-file)))))))

(defun test-ask-agent--conversation ()
  "The conversation buffer."
  (get-buffer "*familiar-ask-agent-test*"))

(defun test-ask-agent--wait (&optional predicate)
  "Wait until the agent's turn is over (and PREDICATE holds), timers run."
  (let ((deadline (+ (float-time) 10))
        (done (lambda ()
                (and (test-ask-agent--conversation)
                     (not (buffer-local-value 'familiar-ask--agent-turn
                                              (test-ask-agent--conversation)))
                     (or (null predicate) (funcall predicate))))))
    (while (and (not (funcall done)) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (funcall done))
    ;; What happens after an answer (saving, the history) is on a timer.
    (accept-process-output nil 0.05)))

(defun test-ask-agent--file (file)
  "FILE's contents."
  (with-temp-buffer (insert-file-contents file) (buffer-string)))

(defun test-ask-agent--prompts (stdin)
  "The prompts the fake agent read from STDIN, oldest first."
  (delq nil
        (mapcar (lambda (line)
                  (let ((object (json-parse-string line :object-type 'alist :array-type 'list)))
                    (when (equal (alist-get 'type object) "user")
                      (alist-get 'text (car (alist-get 'content (alist-get 'message object)))))))
                (split-string (test-ask-agent--file stdin) "\n" t))))

(defun test-ask-agent--ledger ()
  "The ledger's entries."
  (familiar--ledger))

;;;; Who answers

(ert-deftest familiar-ask-agent/backend-for ()
  (skip-unless test-familiar-available)
  (let ((familiar-ask-backend 'api))
    (should (eq (familiar-ask--backend-for nil nil) 'api))
    (should (eq (familiar-ask--backend-for '(agent) nil) 'agent))
    (should (eq (familiar-ask--backend-for '(echo) nil 'agent) 'agent))
    (should (eq (familiar-ask--backend-for '(api) nil 'agent) 'api))
    (should (eq (familiar-ask--backend-for nil '(claude . "opus")) 'agent))
    ;; A gptel model named outright, the API being the default: its API.
    (should (eq (familiar-ask--backend-for nil '(backend . claude-opus-5-5)) 'api))
    ;; @api wins over a model of the agent's; @agent over a gptel model.
    (should (eq (familiar-ask--backend-for '(api) '(claude . "opus")) 'api))
    (should (eq (familiar-ask--backend-for '(agent) '(backend . gpt-5)) 'agent)))
  (let ((familiar-ask-backend 'agent))
    (should (eq (familiar-ask--backend-for nil nil) 'agent))
    (should (eq (familiar-ask--backend-for nil nil 'api) 'api))
    ;; M-1 M-ß (a tier's model) stays with the agent; another vendor's can't.
    (should (eq (familiar-ask--backend-for nil '(backend . claude-haiku-5-5)) 'agent))
    (should (eq (familiar-ask--backend-for nil '(backend . gpt-5)) 'api))))

(ert-deftest familiar-ask-agent/tier-words-and-models ()
  (skip-unless test-familiar-available)
  (let ((familiar-models '((fast . claude-haiku-5-5) (smart . claude-sonnet-5-5))))
    (should (equal (familiar-ask--take-tier "@fast what is this") '("what is this" . claude-haiku-5-5)))
    (should (equal (familiar-ask--take-tier "what @smart is this") '("what is this" . claude-sonnet-5-5)))
    (should (equal (familiar-ask--take-tier "mail me@fast.org") '("mail me@fast.org")))
    (should (equal (familiar-ask--take-tier "plain") '("plain"))))
  (should (equal (familiar-ask--agent-model '(claude . "opus") 'tier) "opus"))
  (should (eq (familiar-ask--agent-model '(backend . claude-opus-5-5) 'tier) 'claude-opus-5-5))
  (should (eq (familiar-ask--agent-model nil 'tier) 'tier))
  (should (assoc "subscription:opus" (familiar-ask--model-choices)))
  (should (equal (familiar-ask--resolve-model "subscription:opus") '(claude . "opus"))))

(ert-deftest familiar-ask-agent/api-stays-the-default ()
  "Without @agent nothing changes: gptel is asked, no agent starts."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "what is this")
    (should (= (length test-ask-agent--api) 1))
    (should-not (familiar-agent-sessions))
    (with-current-buffer (test-ask-agent--conversation)
      (should (eq familiar-ask--backend 'api)))))

;;;; A turn

(ert-deftest familiar-ask-agent/a-turn ()
  "@agent: the same turn in the same buffer, the agent's answer under it."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "what is this @agent")
    (should-not test-ask-agent--api)
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        ;; The turn as gptel's turns are: stamped heading, folded context.
        (should (string-match-p "^\\*\\* what is this  \\[[0-9-]+ [[:alpha:]]+ [0-9:]+\\]$" text))
        (should-not (string-match-p "@agent" text))
        (should (string-match-p "^#\\+begin_context" text))
        (should (string-match-p "#\\+end_context\n\npong\n\n\\*\\* \n?\\'" text)))
      ;; The answer is the model's, to gptel and to everything built on that.
      (let ((bounds (familiar-ask--last-answer-bounds)))
        (should bounds)
        (should (equal (familiar-ask--answer-text bounds) "pong"))
        (should (eq (get-text-property (car bounds) 'gptel) 'response)))
      (should-not (get-text-property (1- (point-max)) 'gptel))
      (should (eq familiar-ask--backend 'agent))
      (should (eq familiar-ask--last-model 'claude-haiku-5-5))
      (should (equal familiar-ask--last-tokens '(:input 589 :output 4 :cached 0 :written 587)))
      (should (= familiar-ask--cost 0.0))
      (should-not familiar-ask--agent-turn)
      (should (equal (plist-get familiar-ask--agent-limit :utilization) 0.41))
      (should (string-match-p "agent  ·  1 prompt  ·  41% of the week's window"
                              (familiar-ask--header-line)))
      ;; Saved, with what resumes the session.
      (should-not (buffer-modified-p))
      (should (equal (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION")
                     "88e2827b-bf73-423b-a4aa-d9d9af47c284"))
      (should (equal (familiar-ask--agent-property "FAMILIAR_AGENT_SEEN") "1")))
    ;; What the agent was told: the question and where it was asked, once.
    (let ((prompts (test-ask-agent--prompts stdin)))
      (should (= (length prompts) 1))
      (should (string-prefix-p "what is this\n\n#+begin_context" (car prompts)))
      (should (string-match-p "Some text here" (car prompts)))
      (should-not (string-match-p "conversation so far" (car prompts))))
    ;; How it was started: familiar's instructions, no tools, the tier's model.
    (let ((written (split-string (test-ask-agent--file args) "\n")))
      (should (equal (cadr (member "--model" written))
                     (symbol-name (alist-get familiar-ask-tier familiar-models))))
      (should (member "--system-prompt" written))
      (should (equal (cadr (member "--tools" written)) ""))
      (should-not (member "--no-session-persistence" written))
      (should-not (member "--resume" written)))
    ;; The ledger: nothing spent, what the API would have charged kept.
    (let ((entry (car (last (test-ask-agent--ledger)))))
      (should (eq (nth 1 entry) 'claude-haiku-5-5))
      (should (eq (nth 2 entry) 'ask))
      (should (= (nth 3 entry) 589))
      (should (= (nth 6 entry) 0.0))
      (should (eq (nth 10 entry) 'agent))
      (should (= (nth 11 entry) 0.0002445)))
    (should (= (familiar-spent) 0.0))
    ;; The history: the turn, linked to the conversation.
    (let ((history (test-ask-agent--file (familiar-history-file))))
      (should (string-match-p "^\\* what is this" history))
      (should (string-match-p ":MODEL:    claude-haiku-5-5" history))
      (should (string-match-p "pong" history))
      (should (string-match-p ":LINK:" history)))))

(ert-deftest familiar-ask-agent/default-backend-and-api-word ()
  "With the agent the default, plain asks go to it and @api to gptel."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask-backend 'agent))
      (familiar-ask "plain question")
      (test-ask-agent--wait)
      (should-not test-ask-agent--api)
      (should (= (length (test-ask-agent--prompts stdin)) 1))
      (familiar-ask "another @api")
      (should (= (length test-ask-agent--api) 1))
      (with-current-buffer (test-ask-agent--conversation)
        (should (eq familiar-ask--backend 'api))
        (should-not (string-match-p "@api" (buffer-string)))))))

(ert-deftest familiar-ask-agent/tier-word-picks-the-agents-model ()
  "@fast with the agent: its model is the fast tier's, the word isn't sent."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "@fast @agent quick one")
    (test-ask-agent--wait)
    (should (equal (cadr (member "--model" (split-string (test-ask-agent--file args) "\n")))
                   (symbol-name (alist-get 'fast familiar-models))))
    (should (string-prefix-p "quick one\n" (car (test-ask-agent--prompts stdin))))
    (with-current-buffer (test-ask-agent--conversation)
      (should (string-match-p "^\\*\\* quick one  \\[" (buffer-string))))))

(ert-deftest familiar-ask-agent/model-word-picks-the-agents-model ()
  "@model:subscription:opus asks the agent, on that model."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "what @model:subscription:opus")
    (test-ask-agent--wait)
    (should-not test-ask-agent--api)
    (should (equal (cadr (member "--model" (split-string (test-ask-agent--file args) "\n")))
                   "opus"))))

(ert-deftest familiar-ask-agent/markdown-becomes-org ()
  "The agent writes Markdown; the conversation is Org, as with gptel."
  (test-ask-agent--with "claude-markdown.jsonl" nil
    (familiar-ask "how @agent")
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (let* ((bounds (familiar-ask--last-answer-bounds))
             (answer (buffer-substring-no-properties (car bounds) (cdr bounds))))
        (should (string-match-p "Use \\*bold\\* and =code=:" answer))
        (should (string-match-p "#\\+begin_src elisp\n(message \"hi\")\n#\\+end_src" answer))
        (should (string-match-p "Run =M-x revert-buffer= for /Magit/" answer))
        ;; Streamed pieces only: the whole message isn't written again.
        (should-not (string-match-p "(whole)" answer))
        ;; All of it the model's, the piece the converter held back too.
        (should-not (text-property-not-all
                     (car bounds) (+ (car bounds) (length (string-trim-right answer)))
                     'gptel 'response))
        ;; So its suggestions can be applied like any answer's.
        (should (member '(elisp "(message \"hi\")\n" "eval: (message \"hi\")")
                        (familiar-ask-suggestions)))))))

(ert-deftest familiar-ask-agent/echo ()
  "@echo @agent: the answer in the echo area, labelled, no window."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let (shown messages)
      (cl-letf (((symbol-function 'display-buffer) (lambda (b &rest _) (push b shown) nil))
                ((symbol-function 'message)
                 (lambda (fmt &rest a) (when fmt (push (apply #'format fmt a) messages)) nil)))
        (familiar-ask "what is this @echo @agent")
        (test-ask-agent--wait))
      (should-not shown)
      (should (seq-some (lambda (m) (string-match-p "familiar · claude-haiku-5-5: pong" m))
                        messages))
      ;; The agent was asked to keep it short, as the API is.
      (should (string-match-p "one to three short lines" (car (test-ask-agent--prompts stdin)))))))

(ert-deftest familiar-ask-agent/tool-calls-are-folded-blocks ()
  "A tool call and its result: a block in the answer, not part of its text."
  (test-ask-agent--with "claude-tools.jsonl" nil
    (familiar-ask "look @agent")
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (let* ((bounds (familiar-ask--last-answer-bounds))
             (raw (buffer-substring-no-properties (car bounds) (cdr bounds))))
        (should (string-match-p
                 "#\\+begin_tool (Read :file_path \"/tmp/project/a.txt\")\nline one\nline two\n#\\+end_tool"
                 raw))
        (should (equal (familiar-ask--answer-text bounds) "Grüße ✦ \nwhole — nothing streamed"))
        ;; gptel won't send the block to the API as something the model said.
        (save-excursion
          (goto-char (car bounds))
          (search-forward "#+begin_tool")
          (should (eq (get-text-property (point) 'gptel) 'ignore))))
      ;; Billed to an API key in this stream: it counts as spent.
      (should (= familiar-ask--cost 0.0123)))
    (let ((entry (car (last (test-ask-agent--ledger)))))
      (should (eq (nth 10 entry) 'agent-api))
      (should (= (nth 6 entry) 0.0123)))))

;;;; Follow-ups

(ert-deftest familiar-ask-agent/follow-ups-stay-with-the-agent ()
  "A follow-up, typed in the conversation or asked with @follow-up: same session."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (let ((session (buffer-local-value 'familiar-ask--agent-session (test-ask-agent--conversation))))
      ;; Typed under the empty heading, sent with C-c C-c.
      (with-current-buffer (test-ask-agent--conversation)
        (goto-char (point-max))
        (insert "second")
        (familiar-ask-send-follow-up))
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
      ;; Asked from elsewhere, without saying who answers.
      (familiar-ask "third @follow-up")
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 3)))
      (should-not test-ask-agent--api)
      (should (eq session (buffer-local-value 'familiar-ask--agent-session
                                              (test-ask-agent--conversation))))
      (should (= (length (familiar-agent-sessions)) 1)))
    (let ((prompts (test-ask-agent--prompts stdin)))
      (should (equal (nth 1 prompts) "second"))
      (should (string-prefix-p "third\n\n#+begin_context" (nth 2 prompts)))
      ;; The agent kept the conversation: nothing of it is sent again.
      (should-not (seq-some (lambda (p) (string-match-p "conversation so far" p)) prompts)))
    (with-current-buffer (test-ask-agent--conversation)
      (should (= (how-many "^pong$" (point-min) (point-max)) 3))
      (should (equal (familiar-ask--agent-property "FAMILIAR_AGENT_SEEN") "3")))))

(ert-deftest familiar-ask-agent/a-fresh-ask-is-a-fresh-session ()
  "A new conversation doesn't inherit the last one's agent; that one's process ends."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (let ((old (buffer-local-value 'familiar-ask--agent-session (test-ask-agent--conversation))))
      (familiar-ask "second @agent")
      (test-ask-agent--wait)
      (let ((new (buffer-local-value 'familiar-ask--agent-session (test-ask-agent--conversation))))
        (should-not (eq old new))
        (should-not (familiar-agent-live-p old))
        (should (familiar-agent-live-p new))))))

(ert-deftest familiar-ask-agent/taking-over-from-the-api ()
  "After turns the API answered, the agent is handed them with its first prompt."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "asked the api")
    ;; What gptel would have written.
    (with-current-buffer (test-ask-agent--conversation)
      (goto-char (point-max))
      (insert "\n\n" (propertize "the api's answer" 'gptel 'response) "\n\n** ")
      (should (eq familiar-ask--backend 'api)))
    (familiar-ask "and now you @follow-up @agent")
    (test-ask-agent--wait)
    (let ((prompt (car (test-ask-agent--prompts stdin))))
      (should (string-match-p "\\`The conversation so far" prompt))
      (should (string-match-p "asked the api" prompt))
      (should (string-match-p "the api's answer" prompt))
      (should (string-match-p "---\n\nand now you\n\n#\\+begin_context" prompt))
      ;; The earlier turn's context block isn't sent again.
      (should (= (how-many-str "#\\+begin_context" prompt) 1)))
    ;; From here on the agent has it: the next follow-up sends only itself.
    (with-current-buffer (test-ask-agent--conversation)
      (goto-char (point-max))
      (insert "more")
      (familiar-ask-send-follow-up))
    (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
    (should (equal (nth 1 (test-ask-agent--prompts stdin)) "more"))))

(defun how-many-str (regexp string)
  "How often REGEXP matches in STRING."
  (with-temp-buffer (insert string) (how-many regexp (point-min) (point-max))))

(ert-deftest familiar-ask-agent/api-turn-between-is-handed-over ()
  "agent, api, agent: the agent's second turn is told what the API said between."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "one @agent")
    (test-ask-agent--wait)
    (familiar-ask "two @follow-up @api")
    (should (= (length test-ask-agent--api) 1))
    (with-current-buffer (test-ask-agent--conversation)
      (goto-char (point-max))
      (insert "\n\n" (propertize "said by the api" 'gptel 'response) "\n\n** "))
    (familiar-ask "three @follow-up @agent")
    (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
    (let ((prompt (nth 1 (test-ask-agent--prompts stdin))))
      (should (string-match-p "conversation so far" prompt))
      (should (string-match-p "said by the api" prompt))
      ;; Not what it answered itself.
      (should-not (string-match-p "^\\*\\* one" prompt)))))

(ert-deftest familiar-ask-agent/resumes-a-reopened-conversation ()
  "A conversation from an earlier Emacs: the agent takes up its session by id."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (let ((file (buffer-file-name (test-ask-agent--conversation))))
      (with-current-buffer (test-ask-agent--conversation) (kill-buffer))
      (should-not (seq-filter #'familiar-agent-live-p familiar-agent--sessions))
      (delete-file stdin)
      ;; As `familiar-ask-sessions' reopens one.
      (with-current-buffer (find-file-noselect file)
        (rename-buffer "*familiar-ask-agent-test*")
        (familiar-ask--setup (current-buffer))
        (should-not familiar-ask--agent-session)
        (goto-char (point-max))
        (insert "again @agent")
        (familiar-ask-send-follow-up))
      (test-ask-agent--wait (lambda () (file-exists-p stdin)))
      (should (equal (cadr (member "--resume" (split-string (test-ask-agent--file args) "\n")))
                     "88e2827b-bf73-423b-a4aa-d9d9af47c284"))
      ;; Resumed: the agent has the conversation, nothing is sent again.
      (should (equal (test-ask-agent--prompts stdin) '("again"))))))

;;;; When it goes wrong

(ert-deftest familiar-ask-agent/a-failed-turn-says-so ()
  "The agent fails: said in the conversation, nothing recorded as answered."
  (test-ask-agent--with "claude-error.jsonl" nil
    (familiar-ask "what @agent")
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (should (string-match-p "The agent failed: Not logged in" (buffer-string)))
      (should-not familiar-ask--agent-turn)
      ;; Not an answer: the API wouldn't be sent it, nothing to apply.
      (save-excursion
        (goto-char (point-min))
        (search-forward "The agent failed")
        (should (eq (get-text-property (point) 'gptel) 'ignore))))
    (should-not (seq-filter (lambda (e) (memq (nth 10 e) '(agent agent-api)))
                            (test-ask-agent--ledger)))))

(ert-deftest familiar-ask-agent/abort ()
  "C-c C-k stops the agent's answer; what it wrote stays, marked stopped."
  (test-ask-agent--with "claude-pong.jsonl" "hang"
    (familiar-ask "what @agent")
    (let ((deadline (+ (float-time) 5)))
      (while (and (not (buffer-local-value 'familiar-ask--agent-limit (test-ask-agent--conversation)))
                  (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (with-current-buffer (test-ask-agent--conversation)
      (should familiar-ask--agent-turn)
      (should (string-match-p "answering…" (familiar-ask--header-line)))
      (should-error (familiar-ask--agent-send (current-buffer) "impatient") :type 'user-error)
      (familiar-ask-abort))
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (should (string-match-p "(stopped)" (buffer-string)))
      (should (familiar-agent-live-p familiar-ask--agent-session)))))

(ert-deftest familiar-ask-agent/no-agent-installed ()
  "Without the agent's program @agent says so, and how to ask anyway."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-agent-claude-command '("no-such-program-familiar")))
      (should (string-match-p "@api"
                              (cadr (should-error (familiar-ask "what @agent") :type 'user-error)))))))

;;;; @inline, and familiar's other requests

(ert-deftest familiar-ask-agent/inline ()
  "@inline @agent: the agent's text goes into the buffer; one undo takes it out."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (buffer-enable-undo)
    (goto-char (point-max))
    (undo-boundary)
    (let ((before (buffer-string)))
      (familiar-ask "a word @inline @agent")
      (let ((deadline (+ (float-time) 10)))
        (while (and (equal (buffer-string) before) (< (float-time) deadline))
          (accept-process-output nil 0.02))
        (accept-process-output nil 0.1))
      (should (string-match-p "pong" (buffer-string)))
      (should-not test-ask-agent--api)
      (should-not (test-ask-agent--conversation))
      ;; The agent got the inline instructions as its system prompt.
      (should (member familiar-ask--inline-system (split-string (test-ask-agent--file args) "\n")))
      (let ((entry (car (last (test-ask-agent--ledger)))))
        (should (eq (nth 10 entry) 'agent))
        (should (= (nth 6 entry) 0.0)))
      (undo-boundary)
      (let ((last-command nil)) (undo))
      (should (equal (buffer-string) before)))))

(ert-deftest familiar-ask-agent/requests-via-the-agent ()
  "`familiar-request' answered by the agent: same callback, ledger, history."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let (answer info)
      (familiar-request "ping" :task 'explain :system "sys" :via 'agent
                        :callback (lambda (r i) (setq answer r info i)))
      (let ((deadline (+ (float-time) 10)))
        (while (and (not answer) (< (float-time) deadline)) (accept-process-output nil 0.02)))
      (should (equal answer "pong"))
      (should (eq (plist-get info :model) 'claude-haiku-5-5))
      (let ((entry (car (last (test-ask-agent--ledger)))))
        (should (eq (nth 2 entry) 'explain))
        (should (eq (nth 10 entry) 'agent)))
      (should (string-match-p ":MODEL:    claude-haiku-5-5 (agent)"
                              (test-ask-agent--file (familiar-history-file))))
      ;; No effort named for explaining: the agent's own.
      (should-not (test-ask-agent--arg args "--effort"))
      ;; Tasks wanted fast think less (`familiar-task-effort'); said, as said.
      (dolist (case '((complete nil "low") (complete "high" "high")))
        (setq answer nil)
        (familiar-request "ping" :task (car case) :via 'agent :effort (nth 1 case) :silent t
                          :callback (lambda (r _) (setq answer r)))
        (let ((deadline (+ (float-time) 10)))
          (while (and (not answer) (< (float-time) deadline)) (accept-process-output nil 0.02)))
        (should (equal (test-ask-agent--arg args "--effort") (nth 2 case)))))
    ;; Who answers a task: the task's own setting over the general one.
    (let ((familiar-request-via 'api) (familiar-task-via '((commit . agent))))
      (should (eq (familiar-via 'commit) 'agent))
      (should (eq (familiar-via 'explain) 'api)))
    ;; Tools are gptel's: such a request stays with the API whatever is set.
    (let ((familiar-request-via 'agent) called)
      (cl-letf (((symbol-function 'gptel-request) (lambda (&rest _) (setq called t))))
        (familiar-request "x" :task 'explain :tools (list 'a-tool) :callback #'ignore))
      (should called))))

;;;; Earlier conversations

(ert-deftest familiar-ask-agent/earlier-conversations ()
  "The picker says of each conversation who answered, how much, and
whether its agent runs; its actions work on what it lists."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "what is this @agent")
    (test-ask-agent--wait)
    (familiar-ask "and this @follow-up")
    (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
    ;; One of the API's, from another day.
    (let ((old (expand-file-name "20251104-064000.org" familiar-ask-directory)))
      (write-region ":PROPERTIES:\n:GPTEL_MODEL: claude-sonnet-5-5\n:END:\n#+title: x\n\n** old question  [2025-11-04 Di 06:40]\n\nanswer\n\n** "
                    nil old)
      (let* ((candidates (familiar-ask--conversations))
             (mine (car (nth 0 candidates)))
             (theirs (car (nth 1 candidates)))
             (table (familiar-ask--conversation-table candidates))
             (metadata (cdr (funcall table "" nil 'metadata)))
             (annotate (alist-get 'annotation-function metadata))
             (group (alist-get 'group-function metadata)))
        (should (= (length candidates) 2))
        ;; Newest first, and kept so.
        (should (string-match-p "\\`[0-9-]+ [0-9:]+  what is this\\'" mine))
        (should (equal theirs "2025-11-04 06:40  old question"))
        (should (eq (alist-get 'display-sort-function metadata) #'identity))
        (should (eq (alist-get 'category metadata) 'familiar-conversation))
        (should (string-match-p "2 prompts  ·  agent.*● agent running" (funcall annotate mine)))
        (should (string-match-p "1 prompt  ·  API  ·  claude-sonnet-5-5\\'" (funcall annotate theirs)))
        (should (equal (funcall group mine nil) "Today"))
        (should (equal (funcall group theirs nil) "November 2025"))
        (should (equal (funcall group mine t) mine))
        ;; Completion over them (orderless and the like match these strings).
        (should (equal (all-completions "2025" table) (list theirs)))
        ;; Its agent ended from the list: the conversation stays.
        (familiar-ask-end-conversation-agent mine)
        (should-not (familiar-agent-sessions))
        (should (string-match-p "● open\\'"
                                (get-text-property 0 'familiar-annotation
                                                   (car (car (familiar-ask--conversations))))))
        ;; Reopened, deleted.
        (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                  ((symbol-function 'yes-or-no-p) (lambda (&rest _) t)))
          (familiar-ask-open-conversation theirs)
          (should (find-buffer-visiting old))
          (familiar-ask-delete-conversation theirs)
          (should-not (file-exists-p old))
          (should-not (find-buffer-visiting old))
          (should (= (length (familiar-ask--conversations)) 1)))
        (should-error (familiar-ask--conversation-file "no such") :type 'user-error)))))

;;;; Started ahead

(ert-deftest familiar-ask-agent/started-when-the-prompt-opens ()
  "With the agent as the default, its process starts with the prompt and
answers what is then asked; nothing is sent before."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask-backend 'agent))
      (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
      (let ((session (plist-get familiar-ask--agent-spare :session)))
        (should (familiar-agent-live-p session))
        (should (eq (familiar-agent-session-owner session) 'prewarm))
        (should (timerp (plist-get familiar-ask--agent-spare :timer)))
        ;; Up (it wrote its arguments), and told nothing.
        (let ((deadline (+ (float-time) 5)))
          (while (and (string-empty-p (test-ask-agent--file args)) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (should (string-match-p "^--model$" (test-ask-agent--file args)))
        (should (string-empty-p (test-ask-agent--file stdin)))
        ;; The prompt opened again: the same one waits.
        (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
        (should (eq session (plist-get familiar-ask--agent-spare :session)))
        (should (= (length (familiar-agent-sessions)) 1))
        ;; Asked: it answers, as this conversation's.
        (write-region "" nil args)
        (familiar-ask "what is this" nil (with-current-buffer origin (familiar-ask--capture)))
        (test-ask-agent--wait)
        (with-current-buffer (test-ask-agent--conversation)
          (should (eq familiar-ask--agent-session session))
          (should (eq (familiar-agent-session-owner session) (current-buffer)))
          (should (equal (familiar-ask--answer-text (familiar-ask--last-answer-bounds)) "pong")))
        (should-not familiar-ask--agent-spare)
        (should (= (length (familiar-agent-sessions)) 1))
        ;; No second process was started for it.
        (should (string-empty-p (test-ask-agent--file args)))
        (should (= (length (test-ask-agent--prompts stdin)) 1))))))

(ert-deftest familiar-ask-agent/started-ahead-but-not-fitting ()
  "Another model than the one started ahead: its own process; the one
started ahead ends when its time is up, or with the next that doesn't fit."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask-backend 'agent))
      (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
      (let ((spare (plist-get familiar-ask--agent-spare :session))
            (deadline (+ (float-time) 5)))
        ;; Slow to start, it wrote its arguments over the other's.
        (while (and (string-empty-p (test-ask-agent--file args)) (< (float-time) deadline))
          (accept-process-output nil 0.02))
        (familiar-ask "what is this @fast" nil (with-current-buffer origin (familiar-ask--capture)))
        (test-ask-agent--wait)
        (with-current-buffer (test-ask-agent--conversation)
          (should-not (eq familiar-ask--agent-session spare))
          (should (equal (test-ask-agent--arg args "--model")
                         (format "%s" (alist-get 'fast familiar-models)))))
        (should (eq spare (plist-get familiar-ask--agent-spare :session)))
        (should (familiar-agent-live-p spare))
        (familiar-ask--agent-spare-discard)
        (should-not familiar-ask--agent-spare)
        (should-not (familiar-agent-live-p spare))
        (should (= (length (familiar-agent-sessions)) 1))))))

(ert-deftest familiar-ask-agent/started-ahead-without-the-tools-asked-for ()
  "A caller binds tools of the agent's own for one conversation: the process
started ahead has none of them, so the conversation gets its own."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask-backend 'agent))
      (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
      (let ((spare (plist-get familiar-ask--agent-spare :session)))
        (let ((deadline (+ (float-time) 5)))
          (while (and (string-empty-p (test-ask-agent--file args)) (< (float-time) deadline))
            (accept-process-output nil 0.02)))
        (write-region "" nil args)
        (let ((familiar-ask-agent-builtin-tools '("Read" "Grep")))
          (familiar-ask "what is this" nil (with-current-buffer origin (familiar-ask--capture))))
        (test-ask-agent--wait)
        (with-current-buffer (test-ask-agent--conversation)
          (should-not (eq familiar-ask--agent-session spare))
          (should (equal (test-ask-agent--arg args "--tools") "Read,Grep"))
          (should (equal (test-ask-agent--arg args "--allowedTools") "Read,Grep"))
          (should (equal (familiar-ask--answer-text (familiar-ask--last-answer-bounds)) "pong")))
        (should (eq spare (plist-get familiar-ask--agent-spare :session)))))))

(ert-deftest familiar-ask-agent/started-ahead-only-when-the-agent-answers ()
  (test-ask-agent--with "claude-pong.jsonl" nil
    ;; The API is the default: nothing.
    (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
    (should-not familiar-ask--agent-spare)
    (should-not (familiar-agent-sessions))
    ;; Switched off: nothing.
    (let ((familiar-ask-backend 'agent)
          (familiar-ask-agent-prewarm nil))
      (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
      (should-not familiar-ask--agent-spare))
    ;; A follow-up to a conversation of the agent's whose process is gone:
    ;; that conversation's process, taken up again; none started ahead.
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (let ((familiar-ask-follow-up t))
      (with-current-buffer (test-ask-agent--conversation)
        (familiar-agent-stop familiar-ask--agent-session)
        (should-not (familiar-agent-live-p familiar-ask--agent-session)))
      (familiar-ask--agent-prewarm (with-current-buffer origin (familiar-ask--capture)))
      (should-not familiar-ask--agent-spare)
      (with-current-buffer (test-ask-agent--conversation)
        (should (familiar-agent-live-p familiar-ask--agent-session)))
      (let ((deadline (+ (float-time) 5)))
        (while (and (not (test-ask-agent--arg args "--resume")) (< (float-time) deadline))
          (accept-process-output nil 0.02)))
      (should (equal (test-ask-agent--arg args "--resume") "88e2827b-bf73-423b-a4aa-d9d9af47c284"))
      ;; And it answers the follow-up, the conversation kept.
      (let ((session (buffer-local-value 'familiar-ask--agent-session (test-ask-agent--conversation))))
        (familiar-ask "second")
        (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
        (should (eq session (buffer-local-value 'familiar-ask--agent-session
                                                (test-ask-agent--conversation))))
        (should-not (seq-some (lambda (p) (string-match-p "conversation so far" p))
                              (test-ask-agent--prompts stdin)))))))

;;;; When things go wrong, or several at once

(defun test-ask-agent--streaming (buffer)
  "Wait until the agent's answer in BUFFER has begun."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (buffer-local-value 'familiar-ask--agent-limit buffer))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (should (buffer-local-value 'familiar-ask--agent-limit buffer))))

(ert-deftest familiar-ask-agent/process-killed-mid-answer ()
  "The agent's process dies while it answers: said, and the next turn
starts another that takes the conversation up."
  (test-ask-agent--with "claude-pong.jsonl" "hang"
    (familiar-ask "first @agent")
    (test-ask-agent--streaming (test-ask-agent--conversation))
    (let ((session (buffer-local-value 'familiar-ask--agent-session (test-ask-agent--conversation))))
      (signal-process (familiar-agent-session-process session) 'SIGKILL)
      (test-ask-agent--wait)
      (with-current-buffer (test-ask-agent--conversation)
        (should (string-match-p "The agent failed" (buffer-string)))
        (should-not familiar-ask--agent-turn)
        (should-not (familiar-agent-live-p session))
        ;; What it had said of itself is kept: the session can be resumed.
        (should (equal (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION")
                       "88e2827b-bf73-423b-a4aa-d9d9af47c284")))
      (setenv "FAKE_CLAUDE_MODE" "")
      (familiar-ask "second @follow-up")
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
      (with-current-buffer (test-ask-agent--conversation)
        (should-not (eq session familiar-ask--agent-session))
        (should (familiar-agent-live-p familiar-ask--agent-session))
        (should (equal (familiar-ask--answer-text (familiar-ask--last-answer-bounds)) "pong")))
      (should (equal (test-ask-agent--arg args "--resume") "88e2827b-bf73-423b-a4aa-d9d9af47c284")))))

(ert-deftest familiar-ask-agent/two-conversations-at-once ()
  "A fresh conversation asked while the last one is still being answered:
each has its own agent, and stopping one leaves the other."
  (test-ask-agent--with "claude-pong.jsonl" "hang"
    (familiar-ask "first @agent")
    (let ((first (test-ask-agent--conversation)) second)
      (unwind-protect
          (progn
            (test-ask-agent--streaming first)
            (familiar-ask "second @agent" t)
            (setq second (test-ask-agent--conversation))
            (should-not (eq first second))
            (should (buffer-live-p first))
            (test-ask-agent--streaming second)
            (should (= (length (familiar-agent-sessions)) 2))
            (should-not (eq (buffer-local-value 'familiar-ask--agent-session first)
                            (buffer-local-value 'familiar-ask--agent-session second)))
            (should (buffer-local-value 'familiar-ask--agent-turn first))
            (should (buffer-local-value 'familiar-ask--agent-turn second))
            ;; The first is stopped; the second goes on.
            (with-current-buffer first (familiar-ask-abort))
            (let ((deadline (+ (float-time) 5)))
              (while (and (buffer-local-value 'familiar-ask--agent-turn first)
                          (< (float-time) deadline))
                (accept-process-output nil 0.02)))
            (should-not (buffer-local-value 'familiar-ask--agent-turn first))
            (should (buffer-local-value 'familiar-ask--agent-turn second))
            (with-current-buffer first
              (should (string-match-p "first" (buffer-string)))
              (should-not (string-match-p "second" (buffer-string))))
            ;; Closing a conversation ends its agent, and only its.
            (with-current-buffer second
              (familiar-ask-abort))
            (test-ask-agent--wait)
            (with-current-buffer first (set-buffer-modified-p nil))
            (kill-buffer first)
            (should (= (length (familiar-agent-sessions)) 1))
            (should (familiar-agent-live-p (buffer-local-value 'familiar-ask--agent-session second))))
        (when (buffer-live-p first)
          (with-current-buffer first (set-buffer-modified-p nil))
          (kill-buffer first))))))

;;;; Emacs' tools for the agent

(defmacro test-ask-agent--with-tools (tools &rest body)
  "Run BODY (inside `test-ask-agent--with') with TOOLS offered to the agent.
The tool server listens on a free port, with a token of its own."
  (declare (indent 1))
  `(let ((familiar-ask-agent-tools t)
         (familiar-ask-tools ,tools)
         (familiar-mcp-http-token-file (make-temp-file "familiar-token"))
         (familiar-mcp-http-routes nil)
         (familiar-mcp-http--server nil)
         (familiar-mcp-http-port 0))
     (delete-file familiar-mcp-http-token-file)
     (unwind-protect (progn ,@body)
       (familiar-mcp-http-stop)
       (ignore-errors (delete-file familiar-mcp-http-token-file)))))

(defun test-ask-agent--tool (name)
  "A tool called NAME."
  (gptel-make-tool :name name :description (concat "The tool " name) :args nil
                   :function (lambda () name)))

(defun test-ask-agent--arg (args flag)
  "What follows FLAG among the arguments the fake wrote to the file ARGS."
  (cadr (member flag (split-string (test-ask-agent--file args) "\n"))))

(ert-deftest familiar-ask-agent/emacs-tools-are-offered ()
  "The agent gets this conversation's tools, and only those, through a file."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (test-ask-agent--with-tools (list (test-ask-agent--tool "look")
                                      (test-ask-agent--tool "read_it"))
      (familiar-ask "what is this @agent")
      (test-ask-agent--wait)
      (let* ((conversation (test-ask-agent--conversation))
             (offer (buffer-local-value 'familiar-ask--agent-offer conversation))
             (config (test-ask-agent--arg args "--mcp-config"))
             (all (test-ask-agent--file args)))
        (should offer)
        ;; None of Claude Code's own tools; ours run unasked (Emacs asks).
        (should (equal (test-ask-agent--arg args "--tools") ""))
        (should (equal (test-ask-agent--arg args "--allowedTools")
                       "mcp__emacs__look,mcp__emacs__read_it,mcp__emacs__view_image"))
        (should (string-match-p "^--strict-mcp-config$" all))
        ;; The token is in a file of the user's, never among the arguments.
        (should (file-exists-p config))
        (should (= (logand (file-modes config) #o077) 0))
        (should-not (string-search (familiar-mcp-http-token) all))
        (should (string-search (plist-get offer :key) (test-ask-agent--file config)))
        ;; With tools, the agent isn't told it has none.
        (should-not (string-search (string-trim familiar-ask--agent-system-note) all))
        ;; The same tools next turn: the same process.
        (let ((session (buffer-local-value 'familiar-ask--agent-session conversation)))
          (with-current-buffer conversation
            (goto-char (point-max))
            (insert "and now")
            (familiar-ask-send-follow-up))
          (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
          (should (eq session (buffer-local-value 'familiar-ask--agent-session conversation)))
          ;; Other tools: a process that knows them, the conversation resumed.
          (with-current-buffer conversation
            (setq-local gptel-tools (list (test-ask-agent--tool "look")))
            (goto-char (point-max))
            (insert "and then")
            (familiar-ask-send-follow-up))
          (test-ask-agent--wait
           (lambda () (not (eq session (buffer-local-value 'familiar-ask--agent-session
                                                           conversation)))))
          (should (equal (test-ask-agent--arg args "--allowedTools")
                         "mcp__emacs__look,mcp__emacs__view_image"))
          (should (equal (test-ask-agent--arg args "--resume")
                         "88e2827b-bf73-423b-a4aa-d9d9af47c284")))
        ;; The conversation closed: nothing left to call, no file left.
        (let ((key (plist-get offer :key))
              (files (plist-get offer :files)))
          (should files)
          (with-current-buffer conversation (set-buffer-modified-p nil))
          (kill-buffer conversation)
          (should-not (gethash key familiar-agent-tools--offers))
          (should-not (seq-some #'file-exists-p files)))))))

(ert-deftest familiar-ask-agent/no-tools-when-switched-off ()
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask-tools (list (test-ask-agent--tool "look"))))
      (familiar-ask "what is this @agent")
      (test-ask-agent--wait)
      (should-not (buffer-local-value 'familiar-ask--agent-offer (test-ask-agent--conversation)))
      (should-not (test-ask-agent--arg args "--mcp-config"))
      (should-not (test-ask-agent--arg args "--allowedTools"))
      (should (string-search (string-trim familiar-ask--agent-system-note)
                             (test-ask-agent--file args))))))

(ert-deftest familiar-ask-agent/turn-tools-reach-the-agent ()
  "A word that brings tools for a turn (an @server) brings them to the agent."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (test-ask-agent--with-tools (list (test-ask-agent--tool "look"))
      (let ((familiar-ask-keyword-functions (list (lambda () '(("srv" . "a server")))))
            (familiar-ask-turn-tools-functions
             (list (lambda (keywords _origin)
                     (and (memq 'srv keywords) (list (test-ask-agent--tool "remote")))))))
        (familiar-ask "what is this @agent @srv")
        (test-ask-agent--wait)
        (should (equal (test-ask-agent--arg args "--allowedTools")
                       "mcp__emacs__look,mcp__emacs__remote,mcp__emacs__view_image"))
        (should-not (string-match-p "@srv" (car (test-ask-agent--prompts stdin))))
        ;; Asked again without the word: without its tools.
        (familiar-ask "and now @follow-up")
        (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
        (should (equal (test-ask-agent--arg args "--allowedTools")
                         "mcp__emacs__look,mcp__emacs__view_image"))))))

;;;; How hard it thinks

(ert-deftest familiar-ask-agent/effort ()
  (test-ask-agent--with "claude-pong.jsonl" nil
    (should (equal (familiar-ask--take-effort "think @effort:high about it")
                   '("think about it" . "high")))
    (should (equal (familiar-ask--take-effort "plain") '("plain" . nil)))
    (should-error (familiar-ask "q @agent @effort:enormous") :type 'user-error)
    (should-error (familiar-ask "q @agent @effort") :type 'user-error)
    ;; Unsaid: the agent's own default, no argument.
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (should-not (test-ask-agent--arg args "--effort"))
    (let ((session (buffer-local-value 'familiar-ask--agent-session (test-ask-agent--conversation))))
      ;; Said in a follow-up: a process that thinks so, the conversation resumed.
      (familiar-ask "second @follow-up @effort:high")
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
      (should (equal (test-ask-agent--arg args "--effort") "high"))
      (should (equal (test-ask-agent--arg args "--resume") "88e2827b-bf73-423b-a4aa-d9d9af47c284"))
      (should (string-prefix-p "second\n\n#+begin_context" (nth 1 (test-ask-agent--prompts stdin))))
      (with-current-buffer (test-ask-agent--conversation)
        (should-not (string-match-p "@effort" (buffer-string)))
        (should (equal (familiar-ask--agent-property "FAMILIAR_AGENT_EFFORT") "high"))
        (should-not (eq session familiar-ask--agent-session))
        ;; It stays so: typed without the word, the same process.
        (setq session familiar-ask--agent-session)
        (goto-char (point-max))
        (insert "third")
        (familiar-ask-send-follow-up))
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 3)))
      (with-current-buffer (test-ask-agent--conversation)
        (should (eq session familiar-ask--agent-session))
        ;; Typed with the word: taken out, obeyed.
        (goto-char (point-max))
        (insert "fourth @effort:low")
        (familiar-ask-send-follow-up))
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 4)))
      (should (equal (test-ask-agent--arg args "--effort") "low"))
      (should (equal (nth 3 (test-ask-agent--prompts stdin)) "fourth")))))

(ert-deftest familiar-ask-agent/effort-by-default-and-over-the-api ()
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask-agent-effort 'medium))
      (familiar-ask "first @agent")
      (test-ask-agent--wait)
      (should (equal (test-ask-agent--arg args "--effort") "medium")))
    ;; Over the API the word is taken out, and nothing else changes.
    (familiar-ask "what is this @api @effort:high" t)
    (should (= (length test-ask-agent--api) 1))
    (with-current-buffer (car test-ask-agent--api)
      (should-not (string-match-p "@effort\\|:high" (buffer-string))))))

;;;; What it costs, what is left

(ert-deftest familiar-ask-agent/subscription-limits ()
  (skip-unless test-familiar-available)
  (let* ((familiar-ask-agent-limit-warning 0.8)
         (soon (+ (float-time) 3600))
         (calm (list :type 'rate-limit :status "allowed" :window "seven_day"
                     :utilization 0.41 :resets-at soon))
         (near (list :type 'rate-limit :status "allowed" :window "five_hour"
                     :utilization 0.85 :resets-at soon))
         (warned (list :type 'rate-limit :status "allowed_warning" :window "five_hour"
                       :utilization 0.97 :resets-at soon))
         (out (list :type 'rate-limit :status "rejected" :window "five_hour"
                    :utilization 1.0 :resets-at soon :overage t))
         said)
    (should-not (familiar-ask--limit-pressing-p calm))
    (should (familiar-ask--limit-pressing-p near))
    (should (familiar-ask--limit-pressing-p out))
    (let ((familiar-ask-agent-limit-warning nil))
      (should-not (familiar-ask--limit-pressing-p near))
      (should (familiar-ask--limit-pressing-p warned)))
    (should (equal (familiar-ask--limit-text calm) "41% of the week's window"))
    (should (equal (familiar-ask--limit-text near)
                   (format "85%% of the 5-hour window, anew %s" (format-time-string "%R" soon))))
    (should (string-prefix-p "97% of the 5-hour window, nearly used up, anew "
                             (familiar-ask--limit-text warned)))
    (should (string-prefix-p "100% of the 5-hour window, used up, anew "
                             (familiar-ask--limit-text out)))
    ;; A window that ends days from now: the day too.
    (should (string-match-p "anew [[:alpha:]]+\\.? [0-9:]+\\'"
                            (familiar-ask--limit-text
                             (plist-put (copy-sequence near) :resets-at (+ (float-time) (* 72 3600))))))
    ;; Said once when it starts pressing, again when it worsens; not each turn.
    (with-temp-buffer
      (cl-letf (((symbol-function 'message)
                 (lambda (fmt &rest xs) (when fmt (push (apply #'format fmt xs) said)))))
        (familiar-ask--agent-limit calm)
        (should-not said)
        (familiar-ask--agent-limit near)
        (should (= (length said) 1))
        (familiar-ask--agent-limit (copy-sequence near))
        (should (= (length said) 1))
        (familiar-ask--agent-limit warned)
        (should (= (length said) 2))
        (familiar-ask--agent-limit out)
        (should (= (length said) 3))
        (should (string-match-p "used up.*extra usage is being billed" (car said))))
      (should (eq familiar-ask--agent-limit out)))))

(ert-deftest familiar-ask-agent/billed-to-an-api-key-says-so ()
  "An agent that found an API key isn't on the subscription: said, and counted."
  (test-ask-agent--with "claude-billed.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (familiar-ask "second @follow-up")
    (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
    (with-current-buffer (test-ask-agent--conversation)
      ;; In the header line; the answer stays the model's text.
      (should familiar-ask--agent-billed)
      (should (string-match-p "agent, billed to an API key  ·  2 prompts  ·  \\$0\\.000[0-9]"
                              (familiar-ask--header-line)))
      (should (equal (familiar-ask--answer-text (familiar-ask--last-answer-bounds)) "pong"))
      (should (> familiar-ask--cost 0)))
    (let ((entry (car (test-ask-agent--ledger))))
      (should (eq (nth 10 entry) 'agent-api))
      (should (> (nth 6 entry) 0)))))

;;;; Library prompts

(ert-deftest familiar-ask-agent/library-prompts ()
  "@p:NAME on the agent: the steps before the last one run there too."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let* ((root (make-temp-file "familiar-prompts" t))
           (familiar-prompts-directory (expand-file-name "mine" root))
           (familiar-prompts-fabric-directory (expand-file-name "fabric" root))
           (familiar-prompts--cache nil))
      (unwind-protect
          (cl-letf (((symbol-function 'gptel-request)
                     (lambda (&rest _) (error "Asked the API"))))
            (make-directory familiar-prompts-directory t)
            (with-temp-file (expand-file-name "shorten.md" familiar-prompts-directory)
              (insert "Shorten this: {{input}}"))
            (with-temp-file (expand-file-name "polish.md" familiar-prompts-directory)
              (insert "Polish this: {{input}}"))
            ;; One: its instructions around what was asked.
            (familiar-ask "some words @agent @p:polish")
            (test-ask-agent--wait)
            (let ((prompts (test-ask-agent--prompts stdin)))
              (should (= (length prompts) 1))
              (should (string-match-p "Polish this: some words" (car prompts)))
              (should-not (string-match-p "@agent\\|@p:" (car prompts))))
            ;; Two: the first runs on the agent as well, the second on its answer.
            (familiar-ask "other words @agent @p:shorten @p:polish" t)
            (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 3)))
            (let ((prompts (test-ask-agent--prompts stdin)))
              (should (string-match-p "Shorten this: other words" (nth 1 prompts)))
              (should (string-match-p "Polish this: pong" (nth 2 prompts))))
            (should-not test-ask-agent--api))
        (delete-directory root t)))))


;;;; Asked while the agent answers; what waits to be read; what a turn took

(defun test-ask-agent--until-hanging ()
  "Wait until the fake agent, hanging, has written half its answer."
  (let ((deadline (+ (float-time) 5)))
    (while (and (not (buffer-local-value 'familiar-ask--agent-limit (test-ask-agent--conversation)))
                (< (float-time) deadline))
      (accept-process-output nil 0.02))))

(ert-deftest familiar-ask-agent/asked-meanwhile-is-asked-next ()
  "A follow-up asked while the agent answers waits, untouched, and is asked then."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    ;; No output was read yet: the agent is still answering.
    (familiar-ask "second @follow-up")
    (familiar-ask "third @follow-up")
    (with-current-buffer (test-ask-agent--conversation)
      (should familiar-ask--agent-turn)
      (should (= (length familiar-ask--queue) 2))
      (should (string-match-p "2 asked next" (familiar-ask--header-line)))
      ;; Nothing of them is in the conversation yet.
      (should (= (how-many "^\\*\\* ." (point-min) (point-max)) 1))
      (should-not (string-match-p "second" (buffer-string))))
    (test-ask-agent--wait
     (lambda () (and (= (length (test-ask-agent--prompts stdin)) 3)
                     (null (buffer-local-value 'familiar-ask--queue
                                               (test-ask-agent--conversation))))))
    (let ((prompts (test-ask-agent--prompts stdin)))
      (should (string-prefix-p "second" (nth 1 prompts)))
      (should (string-prefix-p "third" (nth 2 prompts))))
    (with-current-buffer (test-ask-agent--conversation)
      (should (= (how-many "^pong$" (point-min) (point-max)) 3))
      ;; In the order asked, each under its own heading.
      (should (string-match-p "\\*\\* first\\(?:.\\|\n\\)*pong\\(?:.\\|\n\\)*\\*\\* second\\(?:.\\|\n\\)*pong\\(?:.\\|\n\\)*\\*\\* third\\(?:.\\|\n\\)*pong"
                              (buffer-string)))
      (should-not (string-match-p "asked next" (familiar-ask--header-line)))
      (should (= (length (familiar-agent-sessions)) 1)))))

(ert-deftest familiar-ask-agent/stopping-keeps-what-waits ()
  "After C-c C-k what was asked next isn't sent; `familiar-ask-queue' asks or removes it."
  (test-ask-agent--with "claude-pong.jsonl" "hang"
    (familiar-ask "first @agent")
    (test-ask-agent--until-hanging)
    (familiar-ask "second @follow-up")
    (familiar-ask "third @follow-up")
    (with-current-buffer (test-ask-agent--conversation)
      (should (= (length familiar-ask--queue) 2))
      (familiar-ask-abort))
    (test-ask-agent--wait)
    (accept-process-output nil 0.2)
    (with-current-buffer (test-ask-agent--conversation)
      (should (= (length familiar-ask--queue) 2))
      (should (= (length (test-ask-agent--prompts stdin)) 1))
      ;; Take the second out.
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _) (car (all-completions "1. " table))))
                ((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?r "remove"))))
        (familiar-ask-queue))
      (should (= (length familiar-ask--queue) 1))
      (should (equal (car (car familiar-ask--queue)) "third"))
      ;; Ask the third now.
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _) (car (all-completions "1. " table))))
                ((symbol-function 'read-multiple-choice) (lambda (&rest _) '(?f "first"))))
        (familiar-ask-queue))
      (should-not familiar-ask--queue)
      (should familiar-ask--agent-turn))
    (let ((deadline (+ (float-time) 5)))
      (while (and (< (length (test-ask-agent--prompts stdin)) 2) (< (float-time) deadline))
        (accept-process-output nil 0.02)))
    (should (string-prefix-p "third" (nth 1 (test-ask-agent--prompts stdin))))
    (with-current-buffer (test-ask-agent--conversation)
      (familiar-ask-abort))
    (test-ask-agent--wait)))

(ert-deftest familiar-ask-agent/queue-cleared ()
  "With a prefix argument everything that waits is taken out."
  (test-ask-agent--with "claude-pong.jsonl" "hang"
    (familiar-ask "first @agent")
    (test-ask-agent--until-hanging)
    (familiar-ask "second @follow-up")
    (with-current-buffer (test-ask-agent--conversation)
      (familiar-ask-queue t)
      (should-not familiar-ask--queue)
      (familiar-ask-abort))
    (test-ask-agent--wait)
    (should (= (length (test-ask-agent--prompts stdin)) 1))))

(ert-deftest familiar-ask-agent/usage-of-the-last-answer ()
  "What an answer took is kept and said in a line."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "what @agent")
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (should (plist-get familiar-ask--last-usage :tokens))
      (should (numberp (plist-get familiar-ask--last-usage :seconds)))
      (let ((text (familiar-ask--usage-text familiar-ask--last-usage)))
        (should (string-match-p " in" text))
        (should (string-match-p " out" text))
        (should (string-match-p "on the subscription" text)))))
  (should (equal (familiar-ask--usage-text
                  '(:model sonnet :seconds 3.44 :first-token 0.92 :billing subscription
                    :tokens (:input 12345 :output 230 :cached 11000) :equivalent 0.0123))
                 "sonnet  ·  first word after 0.9 s  ·  3.4 s  ·  12.3k in + 11.0k from the cache, 230 out  ·  on the subscription (worth $0.0123 at API prices)"))
  (should (string-match-p "\\$0\\.5000 billed to an API key"
                          (familiar-ask--usage-text '(:model opus :billing api :cost 0.5)))))

(ert-deftest familiar-ask-agent/inspect ()
  "How a conversation is answered: the process, what it is run with, its tools."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "what @agent")
    (test-ask-agent--wait)
    (with-current-buffer (test-ask-agent--conversation)
      (let ((lines (familiar-ask--inspect-lines)))
        (should (string-match-p "the agent" (cdr (assoc "Answered by" lines))))
        (should (string-match-p "claude, idle" (cdr (assoc "Agent process" lines))))
        (should (string-match-p "fake-claude\\.sh.*--output-format stream-json"
                                (cdr (assoc "Run as" lines))))
        (should (equal (cdr (assoc "Emacs' tools" lines)) "none"))
        (should (assoc "Session" lines))
        (should (assoc "Last answer" lines)))
      ;; Its process gone: the session is said to be resumed.
      (familiar-ask--agent-stop)
      (let ((lines (familiar-ask--inspect-lines)))
        (should-not (assoc "Run as" lines))
        (should (string-match-p "resumes it" (cdr (assoc "Session" lines))))))
    (save-window-excursion
      (with-current-buffer (test-ask-agent--conversation) (familiar-ask-inspect))
      (with-current-buffer "*familiar inspect*"
        (should (string-match-p "^Conversation:" (buffer-string)))))))

(ert-deftest familiar-ask-agent/an-answer-waits-to-be-read ()
  "The mode line says a conversation is answering, then answered, until it is seen."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let ((familiar-ask--watched nil))
      (should-not (familiar-ask--mode-line))
      (familiar-ask "what @agent")
      (should (string-match-p "answering…" (familiar-ask--mode-line)))
      (test-ask-agent--wait)
      ;; No window showed it (display-buffer does nothing here).
      (should (buffer-local-value 'familiar-ask--unseen (test-ask-agent--conversation)))
      (should (string-match-p "✦answered" (familiar-ask--mode-line)))
      (save-window-excursion
        (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
          (familiar-ask-jump))
        (should (eq (current-buffer) (test-ask-agent--conversation))))
      (should-not (buffer-local-value 'familiar-ask--unseen (test-ask-agent--conversation)))
      (should-not (familiar-ask--mode-line))
      (should-not familiar-ask--watched)
      ;; An @echo answer was read where it was shown.
      (familiar-ask "again @agent @echo")
      (test-ask-agent--wait)
      (should-not (buffer-local-value 'familiar-ask--unseen (test-ask-agent--conversation))))))

(ert-deftest familiar-ask-agent/notified-of-a-long-answer ()
  "An answer that took long and isn't in view is announced; a quick one isn't."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let* ((said nil)
           (familiar-notify-function (lambda (title body) (push (cons title body) said)))
           (familiar-ask-notify-after 0))
      (familiar-ask "what is this @agent")
      (test-ask-agent--wait)
      (should (equal said '(("familiar: the agent has answered" . "what is this"))))
      (setq said nil)
      (let ((familiar-ask-notify-after 3600))
        (familiar-ask "and this @agent")
        (test-ask-agent--wait)
        (should-not said))
      (let ((familiar-ask-notify-after nil))
        (familiar-ask "and that @agent")
        (test-ask-agent--wait)
        (should-not said)))))

;;;; Reopened, and continued in a copy

(ert-deftest familiar-ask-agent/reopened-stays-with-the-agent ()
  "A reopened conversation is the running one, and its follow-up the agent's."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (let ((file (buffer-file-name (test-ask-agent--conversation))))
      (with-current-buffer (test-ask-agent--conversation)
        (should (equal (familiar-ask--agent-property "FAMILIAR_BACKEND") "agent"))
        (kill-buffer))
      (delete-file stdin)
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
        (familiar-ask-open-conversation file))
      (with-current-buffer (test-ask-agent--conversation)
        (should (equal buffer-file-name file))
        (should (eq familiar-ask--backend 'agent)))
      ;; Asked from elsewhere, without saying who answers: the API is the default.
      (familiar-ask "again @follow-up")
      (test-ask-agent--wait (lambda () (file-exists-p stdin)))
      (should-not test-ask-agent--api)
      (should (member "--resume" (split-string (test-ask-agent--file args) "\n")))
      (should-not (member "--fork-session" (split-string (test-ask-agent--file args) "\n"))))))

(ert-deftest familiar-ask-agent/fork ()
  "A copy goes on by itself: its session forked, the original untouched."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (let* ((original (buffer-file-name (test-ask-agent--conversation)))
           (before (test-ask-agent--file original)))
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
        (with-current-buffer (test-ask-agent--conversation) (familiar-ask-fork)))
      ;; The original's process ended with its buffer; the copy has none yet.
      (should-not (familiar-agent-sessions))
      (delete-file stdin)
      (with-current-buffer (test-ask-agent--conversation)
        (should-not (equal buffer-file-name original))
        (should (file-exists-p buffer-file-name))
        (should (equal (familiar-ask--agent-property "FAMILIAR_AGENT_FORK") "t"))
        (should (equal (familiar-ask--agent-property "FAMILIAR_FORKED_FROM")
                       (file-name-base original)))
        (should (string-match-p "^\\*\\* first" (buffer-string)))
        (should (eq familiar-ask--backend 'agent))
        (goto-char (point-max))
        (insert "another way")
        (familiar-ask-send-follow-up))
      (test-ask-agent--wait (lambda () (file-exists-p stdin)))
      (let ((arguments (split-string (test-ask-agent--file args) "\n")))
        (should (equal (cadr (member "--resume" arguments))
                       "88e2827b-bf73-423b-a4aa-d9d9af47c284"))
        (should (member "--fork-session" arguments)))
      ;; Its agent has what was said: only the new prompt is sent.
      (should (equal (test-ask-agent--prompts stdin) '("another way")))
      (with-current-buffer (test-ask-agent--conversation)
        (should-not (familiar-ask--agent-property "FAMILIAR_AGENT_FORK"))
        (should (= (how-many "^pong$" (point-min) (point-max)) 2)))
      (should (equal (test-ask-agent--file original) before))
      ;; The next turn there doesn't fork again.
      (with-current-buffer (test-ask-agent--conversation)
        (familiar-ask--agent-stop)
        (goto-char (point-max))
        (insert "and on")
        (familiar-ask-send-follow-up))
      (test-ask-agent--wait (lambda () (= (length (test-ask-agent--prompts stdin)) 2)))
      (should-not (member "--fork-session" (split-string (test-ask-agent--file args) "\n"))))))

(ert-deftest familiar-ask-agent/fork-with-an-agent-that-cannot ()
  "An agent that can't fork is handed what was said, in a session of its own."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (familiar-ask "first @agent")
    (test-ask-agent--wait)
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function 'familiar-agent-transport-forks-p) #'ignore))
      (with-current-buffer (test-ask-agent--conversation) (familiar-ask-fork)))
    (delete-file stdin)
    (with-current-buffer (test-ask-agent--conversation)
      (should-not (familiar-ask--agent-kept-id))
      (goto-char (point-max))
      (insert "another way @agent")
      (familiar-ask-send-follow-up))
    (test-ask-agent--wait (lambda () (file-exists-p stdin)))
    (let ((arguments (split-string (test-ask-agent--file args) "\n")))
      (should-not (member "--resume" arguments))
      (should-not (member "--fork-session" arguments)))
    (let ((prompt (car (test-ask-agent--prompts stdin))))
      (should (string-match-p "conversation so far" prompt))
      (should (string-match-p "first" prompt))
      (should (string-match-p "another way\\'" prompt)))))

(ert-deftest familiar-ask-agent/while-answering-there-is-no-fork ()
  "A conversation being answered isn't copied half-written."
  (test-ask-agent--with "claude-pong.jsonl" "hang"
    (familiar-ask "first @agent")
    (test-ask-agent--until-hanging)
    (with-current-buffer (test-ask-agent--conversation)
      (should-error (familiar-ask-fork) :type 'user-error)
      (familiar-ask-abort))
    (test-ask-agent--wait)))
(provide 'familiar-ask-agent-test)
;;; familiar-ask-agent-test.el ends here

;;;; Images

(defconst test-ask-agent--png
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="
  "A PNG of one pixel, in base64.")

(defun test-ask-agent--image (directory name)
  "Write the one-pixel PNG as NAME into DIRECTORY; its file name."
  (let ((file (expand-file-name name directory))
        (coding-system-for-write 'binary))
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert (base64-decode-string test-ask-agent--png)))
    file))

(ert-deftest familiar-ask-agent/images-named-in-text ()
  "Links and bare paths to image files that exist, in order, once each."
  (skip-unless test-familiar-available)
  (let* ((dir (file-name-as-directory (make-temp-file "familiar-img" t)))
         (a (test-ask-agent--image dir "a.png"))
         (b (test-ask-agent--image dir "b shot.JPG")))
    (unwind-protect
        (progn
          (should (equal (familiar-ask--images-in
                          (format "see [[file:%s]] and %s, again [[%s]];\n[[file:b shot.JPG]] gone.png /no/such.png notes.org"
                                  a a a)
                          dir)
                         (list a b)))
          (should-not (familiar-ask--images-in "a.png is not a path; 3/4.png neither" dir))
          (let ((familiar-ask-image-max-bytes 10))
            (should-not (familiar-ask--images-in a dir))))
      (delete-directory dir t))))

(ert-deftest familiar-ask-agent/images-go-with-the-question ()
  "An image the question names is shown to the agent and linked in the turn."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let* ((dir (file-name-as-directory (make-temp-file "familiar-img" t)))
           (file (test-ask-agent--image dir "shot.png")))
      (unwind-protect
          (progn
            (familiar-ask (format "what does %s show @agent" file))
            (test-ask-agent--wait)
            (let ((sent (with-temp-buffer (insert-file-contents stdin) (buffer-string))))
              (should (string-search "\"type\":\"image\"" sent))
              (should (string-search "\"media_type\":\"image/png\"" sent))
              (should (string-search test-ask-agent--png sent))
              (should (string-search "Attached, in this order" sent)))
            (with-current-buffer (test-ask-agent--conversation)
              (should (string-search (format "[[file:%s]]\n" (abbreviate-file-name file))
                                     (buffer-string)))))
        (delete-directory dir t)))))

(ert-deftest familiar-ask-agent/images-of-the-region-and-for-the-api ()
  "Images linked where the question is asked go along; the API gets them as links."
  (test-ask-agent--with "claude-pong.jsonl" nil
    (let* ((dir (file-name-as-directory (make-temp-file "familiar-img" t)))
           (file (test-ask-agent--image dir "plot.png"))
           (other (test-ask-agent--image dir "other.png")))
      (unwind-protect
          (with-temp-buffer
            (setq default-directory dir)
            (insert "A plot:\n[[file:plot.png]]\n")
            (let ((origin (list :buffer (current-buffer) :point (point-min))))
              (should (equal (familiar-ask--images "what is this" origin) (list file)))
              ;; The question's own come first; no more than allowed.
              (should (equal (familiar-ask--images (concat "and " other) origin)
                             (list other file)))
              (let ((familiar-ask-images 1))
                (should (equal (familiar-ask--images (concat "and " other) origin)
                               (list other))))
              (familiar-ask "what is this" nil origin)
              (should (= (length test-ask-agent--api) 1))
              (with-current-buffer (test-ask-agent--conversation)
                (should gptel-track-media)
                (should (string-match-p "^\\[\\[file:.*plot\\.png\\]\\]$" (buffer-string))))))
        (delete-directory dir t)))))

(ert-deftest familiar-ask-agent/view-image-gives-the-picture ()
  "The agent's view_image answers with the image itself, over MCP."
  (skip-unless test-familiar-available)
  (require 'familiar-agent-tools)
  (let* ((dir (file-name-as-directory (make-temp-file "familiar-img" t)))
         (file (test-ask-agent--image dir "shot.png"))
         (default-directory dir)
         (tool (familiar-ask--view-image-tool))
         result)
    (unwind-protect
        (progn
          (familiar-agent-tools--run tool '(:file "shot.png") (lambda (r) (setq result r)))
          (let ((content (plist-get result :content)))
            (should (eq (plist-get result :isError) :false))
            (should (equal (plist-get (aref content 0) :type) "image"))
            (should (equal (plist-get (aref content 0) :mimeType) "image/png"))
            (should (equal (plist-get (aref content 0) :data) test-ask-agent--png))
            (should (string-match-p "shot\\.png" (plist-get (aref content 1) :text))))
          ;; What isn't an image is an error in words.
          (familiar-agent-tools--run tool '(:file "nothing.png") (lambda (r) (setq result r)))
          (should (eq (plist-get result :isError) t))
          (should (= 1 (length (plist-get result :content))))
          ;; Offered to the agent with the conversation's tools.
          (let* ((familiar-ask-agent-tools t) (familiar-ask-tools nil)
                 (offer (familiar-ask--agent-offer-for (list nil))))
            (unwind-protect
                (should (member "view_image"
                                (mapcar #'gptel-tool-name (familiar-agent-tools--list offer))))
              (familiar-agent-tools-withdraw offer))))
      (delete-directory dir t))))
