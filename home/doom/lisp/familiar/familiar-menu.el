;;; familiar-menu.el --- Everything familiar does, in one menu -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; M-x familiar-menu: every command of familiar, and the choices that decide
;; how it answers, in one transient.
;;
;;   Answered by   who answers M-ß when the prompt doesn't say (the API, or
;;                 the coding agent on your subscription), on which tier, how
;;                 hard the agent thinks, whether it gets Emacs' tools, and
;;                 who does everything else (fix, commit message…).  These
;;                 stay open: set several, then ask.
;;   heading       what was spent against the budget, who answers, how much
;;                 of the subscription's window is used, and how many agent
;;                 processes run.
;;
;; The groups are separate (`transient-define-group') so that another menu
;; can take them over.  Choices made here hold for the session; the last
;; group's entries open customize for the ones to keep.
;;
;;; Code:

(require 'transient)
(require 'familiar)

(defvar familiar-ask-backend)
(defvar familiar-ask-tier)
(defvar familiar-ask-agent-effort)
(defvar familiar-ask-agent-tools)
(defvar familiar-mcp-sampling)
(defvar familiar-mcp-sampling-mode)
(defvar familiar-agent-rate-limit)
(defvar familiar-ask--queue)
(defvar familiar-ask--agent-session)
(defvar familiar-ask-auto-scroll)
(defvar familiar-ask-mode)
(declare-function familiar-agent-sessions "familiar-agent" ())
(declare-function familiar-agent-stop-all "familiar-agent" ())
(declare-function familiar-agent-live-p "familiar-agent" (session))
(declare-function familiar-agent-available-p "familiar-agent" (&optional transport))
(declare-function familiar-ask--limit-text "familiar-ask" (&optional limit))
(declare-function familiar-ask--conversation-buffer "familiar-ask" ())
(declare-function familiar-ask--header-line "familiar-ask" ())
(declare-function familiar-ask--answering-p "familiar-ask" (buf))
(declare-function familiar-ask-raise "familiar-ask" ())

;; The menu names commands of files not loaded yet; transient wants them
;; known.  A package manager's autoloads do the same; this is for a bare
;; `load-path'.
(pcase-dolist (`(,file . ,commands)
               '(("familiar-ask" familiar-ask familiar-ask-continue familiar-ask-new
                  familiar-ask-sessions familiar-ask-raise familiar-ask-compose familiar-ask-export
                  familiar-ask-jump familiar-ask-queue familiar-ask-usage familiar-ask-inspect
                  familiar-ask-abort familiar-ask-attention-mode familiar-ask-fork)
                 ("familiar-prompts" familiar-prompts-insert familiar-prompts-update)
                 ("familiar-document" familiar-document-ask)
                 ("familiar-complete" familiar-complete)
                 ("familiar-peers" familiar-peers familiar-peers-send
                  familiar-peers-send-heading familiar-peers-send-region)
                 ("familiar-analytics" familiar-analytics)
                 ("familiar-history" familiar-history familiar-history-replay)
                 ("familiar-footprint" familiar-footprint)
                 ("familiar-trace" familiar-trace-mode familiar-trace-at-point
                  familiar-trace-next familiar-trace-previous familiar-trace-list
                  familiar-trace-tint familiar-trace-forget)
                 ("familiar-rate" familiar-rate-prompts)
                 ("familiar-mcp-menu" familiar-mcp-menu)
                 ("familiar-mcp-http" familiar-mcp-http-start familiar-mcp-http-stop)
                 ("familiar-acp" familiar-acp-start familiar-acp-stop)
                 ("familiar-mcp-sampling" familiar-mcp-sampling-mode)))
  (dolist (command commands)
    (unless (fboundp command) (autoload command file nil t))))

;;;; What the heading and the entries say

(defun familiar-menu--model (tier)
  "TIER's model, without what every name has (claude-, the date)."
  (replace-regexp-in-string "\\`claude-\\|-[0-9]\\{8\\}\\'" ""
                            (format "%s" (alist-get tier familiar-models))))

(defun familiar-menu--agent-p ()
  "Non-nil if M-ß is answered by the agent unless the prompt asks otherwise."
  (eq (bound-and-true-p familiar-ask-backend) 'agent))

(defun familiar-menu--subscription ()
  "How much of the subscription's window is used, as last heard, or nil."
  (when (and (bound-and-true-p familiar-agent-rate-limit)
             (fboundp 'familiar-ask--limit-text))
    (familiar-ask--limit-text familiar-agent-rate-limit)))

(defun familiar-menu--processes ()
  "How many agent processes run."
  (if (fboundp 'familiar-agent-sessions) (length (familiar-agent-sessions)) 0))

(defun familiar-menu--status ()
  "The menu's heading."
  (string-join
   (delq nil
         (list (propertize "familiar" 'face 'transient-heading)
               (format "%s of %s spent"
                       (format "$%.2f" (familiar-spent))
                       (if familiar-budget (format "$%.2f" familiar-budget) "no budget"))
               (format "M-ß: %s, %s"
                       (if (familiar-menu--agent-p) "the agent" "the API")
                       (familiar-menu--model (or (bound-and-true-p familiar-ask-tier) 'smart)))
               (when-let* ((used (familiar-menu--subscription)))
                 (concat "subscription: " used))
               (let ((n (familiar-menu--processes)))
                 (unless (zerop n) (format "%d agent process%s" n (if (= n 1) "" "es"))))
               (when (bound-and-true-p familiar-mcp-sampling-mode)
                 (format "MCP sampling: %s" (bound-and-true-p familiar-mcp-sampling)))))
   (propertize "  ·  " 'face 'shadow)))

(defun familiar-menu--value (text)
  "TEXT as a value shown in an entry."
  (propertize (format "%s" text) 'face 'transient-value))

;;;; Who answers

(defun familiar-menu-toggle-backend ()
  "Change who answers M-ß by default: the API, or the agent on your subscription."
  (interactive)
  (require 'familiar-ask)
  (if (familiar-menu--agent-p)
      (setq familiar-ask-backend 'api)
    (require 'familiar-agent)
    (unless (familiar-agent-available-p)
      (user-error "No coding agent to ask (is Claude Code installed?)"))
    (setq familiar-ask-backend 'agent)))

(defun familiar-menu-toggle-via ()
  "Change who does everything but M-ß (fix, explain, commit message…)."
  (interactive)
  (if (eq familiar-request-via 'agent)
      (setq familiar-request-via 'api)
    (require 'familiar-agent)
    (unless (familiar-agent-available-p)
      (user-error "No coding agent to ask (is Claude Code installed?)"))
    (setq familiar-request-via 'agent)))

(defun familiar-menu--set-tier (tier)
  "Have TIER's model answer M-ß."
  (require 'familiar-ask)
  (unless (alist-get tier familiar-models)
    (user-error "No %s tier in `familiar-models'" tier))
  (setq familiar-ask-tier tier))

(defun familiar-menu-tier-fast () "The fast tier answers M-ß." (interactive) (familiar-menu--set-tier 'fast))
(defun familiar-menu-tier-smart () "The smart tier answers M-ß." (interactive) (familiar-menu--set-tier 'smart))
(defun familiar-menu-tier-deep () "The deep tier answers M-ß." (interactive) (familiar-menu--set-tier 'deep))

(defun familiar-menu--tier (tier)
  "The entry for TIER: its model, marked when it is the one answering."
  (let ((name (format "%s: %s" tier (familiar-menu--model tier))))
    (if (eq (bound-and-true-p familiar-ask-tier) tier) (familiar-menu--value name) name)))

(defun familiar-menu-cycle-effort ()
  "Change how hard the agent thinks: its default, low, medium, high, xhigh, max."
  (interactive)
  (require 'familiar-ask)
  (let ((levels '(nil low medium high xhigh max)))
    (setq familiar-ask-agent-effort
          (cadr (or (memq familiar-ask-agent-effort levels) (last levels))))))

(defun familiar-menu-toggle-tools ()
  "Change whether the agent gets Emacs' tools (the ones the API's models get)."
  (interactive)
  (require 'familiar-ask)
  (setq familiar-ask-agent-tools (not familiar-ask-agent-tools)))

(defun familiar-menu-stop-agents ()
  "End every agent process.
Their conversations stay and are resumed when you follow one up."
  (interactive)
  (require 'familiar-agent)
  (let ((n (length (familiar-agent-sessions))))
    (familiar-agent-stop-all)
    (message "familiar: %d agent process%s ended" n (if (= n 1) "" "es"))))

;;;; Settings

(defun familiar-menu-set-budget (usd)
  "Set familiar's budget to USD dollars (this session; save it with customize)."
  (interactive (list (read-number "Budget in USD: " familiar-budget)))
  (customize-set-variable 'familiar-budget usd)
  (message "familiar: budget $%.2f (M-x customize-save-variable familiar-budget keeps it)" usd))

(defun familiar-menu-cycle-sampling ()
  "Cycle what MCP servers' completion requests get: ask, always, never."
  (interactive)
  (require 'familiar-mcp-sampling)
  (setq familiar-mcp-sampling (pcase familiar-mcp-sampling ('ask 'always) ('always 'never) (_ 'ask))))

(defun familiar-menu-customize-models ()
  "Customize the models of the tiers."
  (interactive)
  (customize-variable 'familiar-models))

(defun familiar-menu-customize-task-tiers ()
  "Customize which tier does which task."
  (interactive)
  (customize-variable 'familiar-task-tiers))

(defun familiar-menu-customize ()
  "Customize all of familiar."
  (interactive)
  (customize-group 'familiar))

;;;; The menu

(transient-define-group familiar-menu-ask-group
  ["Ask"
   ("?" "Ask anything" familiar-ask)
   ("+" "Follow-up" familiar-ask-continue)
   ("N" "New conversation" familiar-ask-new)
   ("A" "Earlier conversations" familiar-ask-sessions)
   ("m" "Show the conversation in a window" familiar-ask-raise)
   ("c" "Compose a long prompt" familiar-ask-compose)
   ("e" "Export a conversation" familiar-ask-export)
   ("p" "Insert a saved prompt" familiar-prompts-insert)
   ("Q" "PDFs: summarize, review…" familiar-document-ask)])

(transient-define-group familiar-menu-code-group
  ["Code"
   ("x" "Explain" familiar-explain)
   ("d" "Explain diagnostic" familiar-explain-diagnostic)
   ("E" "Explain build error" familiar-explain-compilation-error)
   ("F" "Fix (smerge)" familiar-fix)
   ("v" "Review diff" familiar-review)
   ("C" "Commit message" familiar-commit-message)
   ("TAB" "Complete here" familiar-complete)
   ("R" "Rename buffer" familiar-rename-buffer)
   ("X" "Stop what is being answered" familiar-abort)])

(transient-define-group familiar-menu-by-group
  ["Answered by"
   ("B" familiar-menu-toggle-backend :transient t
    :description (lambda () (format "M-ß: %s"
                                    (familiar-menu--value
                                     (if (familiar-menu--agent-p) "the agent (subscription)"
                                       "the API (per token)")))))
   ("1" familiar-menu-tier-fast :transient t
    :description (lambda () (familiar-menu--tier 'fast)))
   ("2" familiar-menu-tier-smart :transient t
    :description (lambda () (familiar-menu--tier 'smart)))
   ("3" familiar-menu-tier-deep :transient t
    :description (lambda () (familiar-menu--tier 'deep)))
   ("f" familiar-menu-cycle-effort :transient t
    :description (lambda () (format "The agent's effort: %s"
                                    (familiar-menu--value
                                     (or (bound-and-true-p familiar-ask-agent-effort) "its default")))))
   ("O" familiar-menu-toggle-tools :transient t
    :description (lambda () (format "Emacs' tools for the agent: %s"
                                    (familiar-menu--value
                                     (if (if (boundp 'familiar-ask-agent-tools) familiar-ask-agent-tools t)
                                         "on" "off")))))
   ("V" familiar-menu-toggle-via :transient t
    :description (lambda () (format "Fix, commit message…: %s"
                                    (familiar-menu--value
                                     (if (eq familiar-request-via 'agent) "the agent" "the API")))))
   ("K" familiar-menu-stop-agents :transient t
    :description (lambda () (format "End the agent's processes (%d)" (familiar-menu--processes)))
    :inapt-if (lambda () (zerop (familiar-menu--processes))))])

(defun familiar-menu--conversation ()
  "The running conversation's buffer, or nil."
  (and (boundp 'familiar-ask--buffer-name)
       (get-buffer (symbol-value 'familiar-ask--buffer-name))))

(defun familiar-menu--queued ()
  "Return how many wait to be asked in the running conversation."
  (if-let* ((buf (familiar-menu--conversation)))
      (length (buffer-local-value 'familiar-ask--queue buf))
    0))

(transient-define-group familiar-menu-conversation-group
  ["The conversation"
   ("J" "Go to the one that waits" familiar-ask-jump)
   ("q" familiar-ask-queue
    :description (lambda () (format "Asked next (%d)" (familiar-menu--queued)))
    :inapt-if (lambda () (zerop (familiar-menu--queued))))
   ("U" "What the last answer took" familiar-ask-usage
    :inapt-if-not familiar-menu--conversation)
   ("D" "How it is answered" familiar-ask-inspect
    :inapt-if-not familiar-menu--conversation)
   ("g" "Go on in a copy (fork)" familiar-ask-fork
    :inapt-if-not familiar-menu--conversation)
   ("n" "Answers in the mode line" familiar-ask-attention-mode :transient t)
   ("." "Its own menu" familiar-conversation-menu
    :inapt-if-not familiar-menu--conversation)])

(transient-define-group familiar-menu-sessions-group
  ["Claude Code sessions"
   ("w" "Write to a session" familiar-peers-send)
   ("W" "Sessions" familiar-peers)
   ("o" "This Org item to one" familiar-peers-send-heading)
   ("y" "Region to one" familiar-peers-send-region)
   ("H" "Hand off context" familiar-handoff)])

(transient-define-group familiar-menu-back-group
  ["Looking back"
   ("$" "Spend" familiar-spend)
   ("a" "Analytics" familiar-analytics)
   ("j" "History of every turn" familiar-history)
   ("r" "Replay a turn" familiar-history-replay)
   ("L" "What the AI changed" familiar-footprint)
   ("M" "Whose text is whose" familiar-trace-menu)
   ("P" "Review my prompts" familiar-rate-prompts)
   ("u" "Update saved prompts" familiar-prompts-update)])

(transient-define-group familiar-menu-bridges-group
  ["Bridges (for agents)"
   ("z" "Emacs' MCP server: tools, agents…" familiar-mcp-menu)
   ("h" "MCP over HTTP: start" familiar-mcp-http-start)
   ("k" "MCP over HTTP: stop" familiar-mcp-http-stop)
   ("i" "ACP server: start" familiar-acp-start)
   ("I" "ACP server: stop" familiar-acp-stop)])

(transient-define-group familiar-menu-settings-group
  ["Settings"
   ("b" "Budget…" familiar-menu-set-budget)
   ("s" familiar-menu-cycle-sampling :transient t
    :description (lambda () (format "MCP sampling: %s"
                                    (familiar-menu--value
                                     (or (bound-and-true-p familiar-mcp-sampling) "ask")))))
   ("S" "MCP sampling on/off" familiar-mcp-sampling-mode :transient t)
   ("l" "Spend in mode line" familiar-mode-line-mode :transient t)
   ("t" "Models and tiers…" familiar-menu-customize-models)
   ("T" "Task tiers…" familiar-menu-customize-task-tiers)
   ("," "All options…" familiar-menu-customize)])

;;;###autoload (autoload 'familiar-trace-menu "familiar-menu" nil t)
(transient-define-prefix familiar-trace-menu ()
  "Whose text is whose in this buffer: what agents wrote, and what you did."
  ["Whose text is whose (familiar-trace)"
   ("w" "Who wrote this" familiar-trace-at-point)
   ("n" "Next of an agent's" familiar-trace-next :transient t)
   ("p" "Previous" familiar-trace-previous :transient t)
   ("l" "Pick one of the buffer's" familiar-trace-list)
   ("t" "Colour all of it (toggle)" familiar-trace-tint)
   ("f" "Make it mine (region, here; C-u: all)" familiar-trace-forget)
   ("L" "Every change, with what was there" familiar-footprint)
   ("m" "Marking on or off" familiar-trace-mode)])
(define-obsolete-function-alias 'familiar-menu-trace #'familiar-trace-menu "0.1.1")

;;;; The menu of a conversation

(defun familiar-menu--scope-value (variable)
  "VARIABLE's value in the conversation the open menu is about."
  (let ((buf (transient-scope)))
    (and (buffer-live-p buf) (buffer-local-value variable buf))))

(defun familiar-menu--answering-p ()
  "Non-nil while the conversation the open menu is about is being answered."
  (let ((buf (transient-scope)))
    (and (buffer-live-p buf) (familiar-ask--answering-p buf))))

(defun familiar-menu--conversation-status ()
  "The heading of `familiar-conversation-menu': the conversation's own line."
  (let ((buf (transient-scope)))
    (if (buffer-live-p buf)
        (with-current-buffer buf
          (propertize (string-trim (familiar-ask--header-line)) 'face 'transient-heading))
      "This conversation")))

;;;###autoload (autoload 'familiar-conversation-menu "familiar-menu" nil t)
(transient-define-prefix familiar-conversation-menu ()
  "What can be done in a `familiar-ask' conversation.
In a conversation: that one.  Elsewhere: the running one, which is shown
and selected first."
  [:description familiar-menu--conversation-status
   ["Say"
    ("s" "Send what is typed under the last prompt" familiar-ask-send-follow-up)
    ("+" "Ask next (waits while an answer is written)" familiar-ask-continue)
    ("c" "Compose a long prompt" familiar-ask-compose)
    ("i" "Insert a saved prompt" familiar-prompts-insert)
    ("q" familiar-ask-queue
     :description (lambda () (format "Asked next (%d)"
                                     (length (familiar-menu--scope-value 'familiar-ask--queue))))
     :inapt-if-not (lambda () (familiar-menu--scope-value 'familiar-ask--queue)))]
   ["The answer"
    ("k" "Stop it" familiar-ask-abort :inapt-if-not familiar-menu--answering-p)
    ("!" "Apply a suggestion from it" familiar-ask-apply)
    ("$" "Apply the first" familiar-ask-apply-first)
    ("y" "Copy it" familiar-ask-copy-answer)
    ("U" "What it took" familiar-ask-usage)]
   ["Move"
    ("n" "Next prompt" familiar-ask-next-prompt :transient t)
    ("p" "Previous prompt" familiar-ask-previous-prompt :transient t)
    ("G" "To the end" end-of-buffer)
    ("f" familiar-ask-cycle-auto-scroll :transient t
     :description (lambda ()
                    (format "A window follows the answer: %s"
                            (familiar-menu--value
                             (pcase (bound-and-true-p familiar-ask-auto-scroll)
                               ('tail "at its end") ('t "always") (_ "never"))))))]]
  [["This conversation"
    ("w" "Show it in a regular window" familiar-ask-raise)
    ("e" "Copy it as Markdown or Org" familiar-ask-export)
    ("g" "Go on in a copy (fork)" familiar-ask-fork)
    ("D" "How it is answered" familiar-ask-inspect)
    ("E" "End its agent process (a follow-up starts it again)" familiar-ask-end-agent
     :inapt-if-not (lambda ()
                     (when-let* ((session (familiar-menu--scope-value 'familiar-ask--agent-session)))
                       (familiar-agent-live-p session))))]
   ["Other conversations"
    ("N" "New conversation" familiar-ask-new)
    ("A" "Earlier conversations" familiar-ask-sessions)
    ("J" "Go to the one that waits for you" familiar-ask-jump)]
   ["More"
    ("M" "All of familiar" familiar-menu)]]
  (interactive)
  (let ((buf (familiar-ask--conversation-buffer)))
    (unless (eq buf (current-buffer))
      (with-current-buffer buf (familiar-ask-raise)))
    (transient-setup 'familiar-conversation-menu nil nil :scope buf)))

;;;###autoload (autoload 'familiar-menu "familiar-menu" nil t)
(transient-define-prefix familiar-menu ()
  "familiar: everything it does, and who answers."
  [:description familiar-menu--status
   familiar-menu-ask-group
   familiar-menu-code-group
   familiar-menu-by-group
   familiar-menu-conversation-group]
  [familiar-menu-back-group
   familiar-menu-sessions-group
   familiar-menu-bridges-group
   familiar-menu-settings-group])

(provide 'familiar-menu)
;;; familiar-menu.el ends here
