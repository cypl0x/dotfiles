;;; familiar-agent-claude.el --- Claude Code, headless, as an agent transport -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The `claude' transport of familiar-agent.el: one Claude Code process per
;; session, in its headless mode,
;;
;;   claude -p --input-format stream-json --output-format stream-json
;;
;; which reads prompts as JSON lines on stdin for as long as stdin is open and
;; writes what happens as JSON lines on stdout.  It answers from whatever
;; Claude Code is logged in with: a Claude subscription, when no API key is in
;; the environment (this file takes ANTHROPIC_API_KEY out of the process's
;; environment for that reason, and says so when an answer was billed to an
;; API key after all).
;;
;; Why this and not ACP (measured, see PLAN.org): no adapter in between, the
;; system prompt and the tools are ours to set per session, a turn reports its
;; tokens, what it would have cost at API prices and how much of the
;; subscription's window is used, and a session id resumes a conversation
;; after Emacs restarted.  Only the `claude' program is needed; any way of
;; running it works (`familiar-agent-claude-command').
;;
;; The stream's lines, as far as they matter here (Claude Code 2.1.336):
;;
;;   {"type":"system","subtype":"init","session_id":…,"model":…,"apiKeySource":…}
;;   {"type":"rate_limit_event","rate_limit_info":{…}}
;;   {"type":"stream_event","event":{"type":"content_block_delta",
;;        "delta":{"type":"text_delta","text":…}},"parent_tool_use_id":null}
;;   {"type":"assistant","message":{"content":[{"type":"tool_use",…}]}}
;;   {"type":"user","message":{"content":[{"type":"tool_result",…}]}}
;;   {"type":"result","subtype":"success","is_error":false,"usage":{…},
;;        "total_cost_usd":…,"modelUsage":{…}}
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'json)
(require 'familiar-agent)

(defcustom familiar-agent-claude-command '("claude")
  "The program that runs Claude Code, and arguments that come first.
Any way of running it: (\"claude\"), an absolute path, or for the newest
build (\"nix\" \"run\" \"github:sadjow/claude-code-nix\" \"--\")."
  :type '(repeat string) :group 'familiar-agent)

(defcustom familiar-agent-claude-setting-sources ""
  "Which of Claude Code's settings a session loads: \"user,project,local\".
The empty string: none, so your hooks, plugins' instructions and CLAUDE.md
files stay out of familiar's questions (and their tokens out of each turn).
nil: Claude Code's own default, all of them."
  :type '(choice (const :tag "None" "") (const :tag "Claude Code's default" nil) string)
  :group 'familiar-agent)

(defcustom familiar-agent-claude-unset-environment
  '("ANTHROPIC_API_KEY" "ANTHROPIC_AUTH_TOKEN"
    "CLAUDECODE" "CLAUDE_CODE_ENTRYPOINT" "CLAUDE_CODE_SSE_PORT")
  "Environment variables a session's process doesn't inherit.
The API key ones: with one set, Claude Code bills the API, not the
subscription.  The others mark a process as running inside Claude Code,
which Emacs may have inherited from a terminal."
  :type '(repeat string) :group 'familiar-agent)

(defcustom familiar-agent-claude-extra-args nil
  "More arguments for every session's `claude' call."
  :type '(repeat string) :group 'familiar-agent)

(defvar familiar-agent-claude-billed-hook nil
  "Run with a session whose answers are billed to an API key, not a subscription.")

;;;; Starting

(cl-defmethod familiar-agent-transport-available-p ((_transport (eql 'claude)))
  "Non-nil if `familiar-agent-claude-command' is installed."
  (and (executable-find (car familiar-agent-claude-command)) t))

(defun familiar-agent-claude--args (session)
  "The arguments of SESSION's `claude' call, after the command itself.
The session's options: :tools (nil none, t Claude Code's own, or a list of
names), :allowed-tools (names run unasked), :mcp-config (JSON or a file),
:permission-mode, :resume (a session id), :fork (with :resume: go on in a
session of its own, leaving that one as it is), :session-id (a UUID for a new
one), :persist (nil: nothing kept on disk), :append-system (non-nil: the
system prompt goes after Claude Code's own instead of replacing it),
:name."
  (let* ((options (familiar-agent-session-options session))
         (tools (plist-get options :tools))
         (persist (if (plist-member options :persist) (plist-get options :persist) t)))
    (append
     (cdr familiar-agent-claude-command)
     (list "-p" "--input-format" "stream-json" "--output-format" "stream-json"
           "--include-partial-messages" "--verbose")
     (when-let* ((model (familiar-agent-session-model session)))
       (list "--model" (format "%s" model)))
     (when-let* ((effort (familiar-agent-session-effort session)))
       (list "--effort" (format "%s" effort)))
     (when-let* ((system (familiar-agent-session-system session)))
       (list (if (plist-get options :append-system) "--append-system-prompt" "--system-prompt")
             system))
     ;; One argument each: these options take several, and would swallow
     ;; whatever followed.
     (list "--tools" (cond ((eq tools t) "default")
                           ((consp tools) (string-join tools ","))
                           (t "")))
     (when-let* ((allowed (plist-get options :allowed-tools)))
       (list "--allowedTools" (string-join allowed ",")))
     ;; Strict: the MCP servers of your own Claude Code setup aren't ours.
     (list "--strict-mcp-config")
     (when-let* ((mcp (plist-get options :mcp-config)))
       (list "--mcp-config" mcp))
     (when-let* ((mode (plist-get options :permission-mode)))
       (list "--permission-mode" (format "%s" mode)))
     (cond ((plist-get options :resume)
            (append (list "--resume" (plist-get options :resume))
                    ;; A session of its own that starts as that one.
                    (and (plist-get options :fork) (list "--fork-session"))))
           ((plist-get options :session-id) (list "--session-id" (plist-get options :session-id))))
     (when familiar-agent-claude-setting-sources
       (list "--setting-sources" familiar-agent-claude-setting-sources))
     (unless persist (list "--no-session-persistence"))
     (when-let* ((name (plist-get options :name)))
       (list "--name" name))
     familiar-agent-claude-extra-args)))

(cl-defmethod familiar-agent-transport-forks-p ((_transport (eql 'claude)))
  "Claude Code forks a session it resumes (--fork-session)."
  t)

(cl-defmethod familiar-agent-transport-command ((_transport (eql 'claude)) session)
  "The `claude' call of SESSION."
  (cons (car familiar-agent-claude-command) (familiar-agent-claude--args session)))

(defun familiar-agent-claude--environment ()
  "`process-environment' without `familiar-agent-claude-unset-environment'."
  (seq-remove (lambda (entry)
                (seq-some (lambda (name) (string-prefix-p (concat name "=") entry))
                          familiar-agent-claude-unset-environment))
              process-environment))

(cl-defmethod familiar-agent-transport-start ((_transport (eql 'claude)) session)
  "Start SESSION's Claude Code process."
  (let* ((default-directory (familiar-agent-session-directory session))
         (process-environment (familiar-agent-claude--environment))
         (stderr (generate-new-buffer " *familiar-agent stderr*" t))
         (proc (make-process
                :name "familiar-agent-claude"
                :command (cons (car familiar-agent-claude-command)
                               (familiar-agent-claude--args session))
                :buffer nil
                :stderr stderr
                :connection-type 'pipe
                :coding 'utf-8-unix
                :noquery t
                :filter (lambda (_proc chunk)
                          (familiar-agent--feed session chunk #'familiar-agent-claude--line))
                :sentinel (lambda (proc _event)
                            (unless (process-live-p proc)
                              (familiar-agent-claude--exited session proc))))))
    ;; The stderr buffer has a process of its own; it shouldn't ask on exit.
    (when-let* ((err (get-buffer-process stderr)))
      (set-process-query-on-exit-flag err nil))
    (setf (familiar-agent-session-process session) proc
          (familiar-agent-session-stderr session) stderr)
    session))

(defun familiar-agent-claude--exited (session proc)
  "SESSION's process PROC ended: a turn still running failed."
  ;; What it wrote last may not have ended in a newline.
  (let ((rest (familiar-agent-session-partial session)))
    (unless (string-blank-p rest)
      (setf (familiar-agent-session-partial session) "")
      (familiar-agent-claude--line session rest)))
  (familiar-agent--died
   session
   (format "Claude Code ended (status %s)%s" (process-exit-status proc)
           (if-let* ((tail (familiar-agent--stderr-tail session)))
               (concat ": " tail)
             ""))))

;;;; Writing to it

(defun familiar-agent-claude--send (session object)
  "Write OBJECT (a plist) as one JSON line to SESSION's process."
  (process-send-string (familiar-agent-session-process session)
                       (concat (json-serialize object) "\n")))

(cl-defmethod familiar-agent-transport-send ((_transport (eql 'claude)) session text
                                             &optional images)
  "Give SESSION's Claude Code the prompt TEXT, with IMAGES (attachments)."
  (familiar-agent-claude--send
   session
   `(:type "user"
     :message
     (:role "user"
      :content ,(vconcat
                 (list (list :type "text" :text (familiar-agent-attachments-text text images)))
                 (mapcar (lambda (file)
                           (pcase-let ((`(,mime . ,data) (familiar-agent-image file)))
                             (list :type "image"
                                   :source (list :type "base64" :media_type mime
                                                 :data data))))
                         (familiar-agent-images images)))))))

(cl-defmethod familiar-agent-transport-cancel ((_transport (eql 'claude)) session)
  "Interrupt the turn SESSION's Claude Code is answering."
  (familiar-agent-claude--send
   session `(:type "control_request"
             :request_id ,(format "familiar-%d" (random 1000000000))
             :request (:subtype "interrupt"))))

;;;; Reading it

(defun familiar-agent-claude--parse (line)
  "LINE as an alist (arrays as lists), or nil if it isn't a JSON object."
  (condition-case nil
      (let ((object (json-parse-string line :object-type 'alist :array-type 'list
                                       :null-object nil :false-object nil)))
        (and (consp object) object))
    (json-error nil)))

(defun familiar-agent-claude--line (session line)
  "Act on LINE, one line of SESSION's process."
  (when-let* ((object (familiar-agent-claude--parse line)))
    (let-alist object
      (pcase .type
        ("system" (when (equal .subtype "init")
                    (familiar-agent-claude--init session object)))
        ("rate_limit_event" (familiar-agent-claude--rate-limit session .rate_limit_info))
        ("stream_event"
         ;; A subagent's words aren't the answer; its result is, later.
         (unless .parent_tool_use_id
           (familiar-agent-claude--stream-event session .event)))
        ("assistant" (unless .parent_tool_use_id
                       (familiar-agent-claude--assistant session .message)))
        ("user" (unless .parent_tool_use_id
                  (familiar-agent-claude--tool-results session .message)))
        ("result" (familiar-agent-claude--result session object))
        ("control_request" (familiar-agent-claude--control-request session object))))))

(defun familiar-agent-claude--init (session object)
  "SESSION's Claude Code announced itself with OBJECT."
  (let-alist object
    (let ((billing (if (member .apiKeySource '(nil "none")) 'subscription 'api)))
      (familiar-agent--emit
       session (list :type 'init :session-id .session_id :model .model
                     :billing billing :key-source .apiKeySource
                     :version .claude_code_version :tools .tools
                     :mcp-servers .mcp_servers))
      (when (eq billing 'api)
        (run-hook-with-args 'familiar-agent-claude-billed-hook session)))))

(defun familiar-agent-claude--rate-limit (session info)
  "SESSION's Claude Code reported INFO about the subscription's limits."
  (let-alist info
    (let* ((window .rateLimitType)
           (windows .unifiedWindows)
           (mine (and window (alist-get (intern window) windows))))
      (familiar-agent--emit
       session (list :type 'rate-limit :status .status :window window
                     :utilization (alist-get 'utilization mine)
                     :resets-at (or (alist-get 'resetsAt mine) .resetsAt)
                     :overage .isUsingOverage
                     :windows (mapcar (lambda (w)
                                        (list (symbol-name (car w))
                                              (alist-get 'utilization (cdr w))
                                              (alist-get 'resetsAt (cdr w))))
                                      windows))))))

(defun familiar-agent-claude--stream-event (session event)
  "Act on EVENT, a piece of the message SESSION's model is writing."
  (let-alist event
    (pcase .type
      ("message_start" (setf (familiar-agent-session-streamed session) nil))
      ("content_block_delta"
       (pcase (alist-get 'type .delta)
         ("text_delta"
          (let ((text (alist-get 'text .delta)))
            (when (and text (not (string-empty-p text)))
              (setf (familiar-agent-session-streamed session) t)
              (familiar-agent--emit session (list :type 'text :text text)))))
         ("thinking_delta"
          (when-let* ((text (alist-get 'thinking .delta))
                      ((not (string-empty-p text))))
            (familiar-agent--emit session (list :type 'thought :text text)))))))))

(defun familiar-agent-claude--assistant (session message)
  "Act on MESSAGE, a complete message of SESSION's model.
Its text came in pieces already (unless partial messages are off); its
tool calls are complete only here."
  (let ((streamed (familiar-agent-session-streamed session)))
    (dolist (block (alist-get 'content message))
      (pcase (alist-get 'type block)
        ("text" (unless streamed
                  (when-let* ((text (alist-get 'text block))
                              ((not (string-empty-p text))))
                    (familiar-agent--emit session (list :type 'text :text text)))))
        ("tool_use"
         (familiar-agent--emit
          session (list :type 'tool :id (alist-get 'id block)
                        :name (alist-get 'name block)
                        :input (alist-get 'input block))))))
    (setf (familiar-agent-session-streamed session) nil)))

(defun familiar-agent-claude--tool-results (session message)
  "Act on MESSAGE, which carries the results of the tools SESSION called."
  (let ((content (alist-get 'content message)))
    (when (consp content)
      (dolist (block content)
        (when (equal (alist-get 'type block) "tool_result")
          (let ((result (alist-get 'content block)))
            (familiar-agent--emit
             session
             (list :type 'tool-result :id (alist-get 'tool_use_id block)
                   :error (and (alist-get 'is_error block) t)
                   :text (cond ((stringp result) result)
                               ((consp result)
                                (mapconcat (lambda (part) (or (alist-get 'text part) ""))
                                           result "\n"))
                               (t ""))))))))))

(defun familiar-agent-claude--tokens (usage)
  "USAGE of a result as familiar counts tokens: (:input :output :cached :written).
:input is what was read uncached; :cached what came from the prompt cache;
:written what went into it."
  (list :input (+ (or (alist-get 'input_tokens usage) 0)
                  (or (alist-get 'cache_creation_input_tokens usage) 0))
        :output (or (alist-get 'output_tokens usage) 0)
        :cached (or (alist-get 'cache_read_input_tokens usage) 0)
        :written (or (alist-get 'cache_creation_input_tokens usage) 0)))

(defun familiar-agent-claude--result (session object)
  "SESSION's turn ended with OBJECT."
  (let-alist object
    (let* ((cancelled (familiar-agent-session-cancelled session))
           (billing (plist-get (familiar-agent-session-info session) :billing))
           (model (or (and .modelUsage
                           ;; The model that wrote the most: helpers (titles,
                           ;; summaries) run on a small one beside it.
                           (symbol-name
                            (car (car (sort (copy-sequence .modelUsage)
                                            (lambda (a b)
                                              (> (or (alist-get 'outputTokens (cdr a)) 0)
                                                 (or (alist-get 'outputTokens (cdr b)) 0))))))))
                      (plist-get (familiar-agent-session-info session) :model)
                      (familiar-agent-session-model session)))
           (cost (or .total_cost_usd 0)))
      (if (and .is_error (not cancelled))
          (familiar-agent--emit
           session (list :type 'error
                         :message (or (and (stringp .result) (not (string-empty-p .result)) .result)
                                      (and .errors (mapconcat (lambda (e) (format "%s" e)) .errors "; "))
                                      .subtype "The turn failed")))
        (familiar-agent--emit
         session (list :type 'done
                       :stop-reason (if cancelled "cancelled" (or .stop_reason .subtype))
                       :tokens (familiar-agent-claude--tokens .usage)
                       ;; On a subscription nothing is billed; what Claude
                       ;; Code calls the cost is what the API would charge.
                       :cost (if (eq billing 'api) cost 0)
                       :equivalent cost
                       :billing billing
                       :model model
                       :turns .num_turns
                       :denials (length .permission_denials)))))))

(defun familiar-agent-claude--control-request (session object)
  "Answer OBJECT, a question SESSION's Claude Code asks its host.
Permission questions are refused: what a familiar session may do is set
when it starts (its tools, its allowed tools), not asked mid-turn."
  (let-alist object
    (familiar-agent-claude--send
     session
     (if (equal (alist-get 'subtype .request) "can_use_tool")
         `(:type "control_response"
           :response (:subtype "success" :request_id ,.request_id
                      :response (:behavior "deny"
                                 :message "Not allowed in this familiar session")))
       `(:type "control_response"
         :response (:subtype "error" :request_id ,.request_id
                    :error "Not supported by familiar"))))))

(provide 'familiar-agent-claude)

;;; familiar-agent-claude.el ends here
