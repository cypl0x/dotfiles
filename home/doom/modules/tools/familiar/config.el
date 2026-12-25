;;; tools/familiar/config.el -*- lexical-binding: t; -*-
;;
;; familiar is an AI layer woven into Emacs, built on gptel: a package of its
;; own (lisp/familiar/, see familiar.el there), installed by this module's
;; packages.el.  This file only wires it into Doom: popups, keys, the spend
;; counter in the mode line, the bridges an Emacs daemon starts.
;;
;;   SPC A x / d / F / C / $   explain · explain diagnostic · fix · commit msg · spend
;;   SPC A E / v               explain the compilation error at point · review diff
;;   M-ß, SPC A ? / N / A      ask anything (familiar-ask) · fresh conversation · earlier ones
;;   SPC b R                   rename buffer; a name from its contents fills in (C-u: save too)
;;   SPC A H                   hand context at point to agent-shell / claude-code / clipboard
;;   M-g, SPC m g              in a commit message buffer: write the message (M-r, SPC m G: say why first)
;;   c g / c G, d x / d v      in Magit: commit with the message written · explain · review
;;   X                         embark action on regions, defuns and identifiers
;;   SPC z                     everything, and who answers (familiar-menu)
;;   SPC o l z / ? / n / h / j familiar in Doom's llm prefix: menu · ask · new · earlier · the one that waits
;;   SPC m q / u / i / m       in a conversation: asked next · usage · how it is answered · raise
;;
;;; Code:

(dolist (cmd '(familiar-explain familiar-explain-diagnostic familiar-fix
               familiar-explain-compilation-error familiar-review familiar-handoff
               familiar-commit-message familiar-spend familiar-mode-line-mode
               familiar-rename-buffer))
  (autoload cmd "familiar" nil t))

;; Ask anything from anywhere (familiar-ask.el).  M-ß (one chord on a German
;; keyboard) is unbound in every loaded keymap and evil state, so one global
;; binding reaches it everywhere, M-x prompts included.  (C-M-? was the first
;; pick, but dired binds it in normal state.)
(autoload 'familiar-ask "familiar-ask" nil t)
(autoload 'familiar-ask-sessions "familiar-ask" nil t)
(autoload 'familiar-ask-new "familiar-ask" nil t)
(autoload 'familiar-ask-continue "familiar-ask" nil t)
(autoload 'familiar-ask-compose "familiar-ask" nil t)
(dolist (cmd '(familiar-ask-jump familiar-ask-queue familiar-ask-usage familiar-ask-inspect
               familiar-ask-attention-mode))
  (autoload cmd "familiar-ask" nil t))
(autoload 'familiar-rate-prompts "familiar-rate" nil t)
(autoload 'familiar-prompts-insert "familiar-prompts" nil t)
(autoload 'familiar-prompts-update "familiar-prompts" nil t)
(autoload 'familiar-complete "familiar-complete" nil t)
(autoload 'familiar-footprint "familiar-footprint" nil t)
(autoload 'familiar-trace-menu "familiar-menu" nil t)
(dolist (cmd '(familiar-trace-mode familiar-trace-at-point familiar-trace-next
               familiar-trace-previous familiar-trace-list familiar-trace-tint
               familiar-trace-forget))
  (autoload cmd "familiar-trace" nil t))
(autoload 'familiar-analytics "familiar-analytics" nil t)
(dolist (fn '(familiar-peers familiar-peers-send familiar-peers-send-region familiar-peers-send-heading))
  (autoload fn "familiar-peers" nil t))
(with-eval-after-load '+agent
  ;; Write to your running Claude Code sessions (their own peer messaging).
  (transient-append-suffix '+agent/menu '(1 -1)
    ["Claude Code sessions"
     ("w" "Write to a session" familiar-peers-send)
     ("W" "Sessions" familiar-peers)
     ("o" "This Org item to a session" familiar-peers-send-heading)
     ("y" "Region to a session" familiar-peers-send-region)]))
;; Once every module is configured: Doom's own bindings (:config default,
;; after :tools) make SPC o a keymap of their own (`doom-leader-open-map'),
;; and a key put under SPC o before that is gone with the old one.
;; SPC o l is Doom's llm prefix (:tools llm has a e f l L s m r o O there):
;; familiar joins it on keys those leave free.  Each key in full: a
;; (:prefix ("o l" . "llm") …) form makes a new keymap there, and Doom's
;; keys are gone (it happened, in the running session, 2026-12-05).
(add-hook 'doom-after-modules-config-hook
          (defun +familiar-bind-open-keys-h ()
            (map! :leader
                  :desc "AI analytics (familiar)" "o $" #'familiar-analytics
                  :desc "familiar: everything" "o l z" #'familiar-menu
                  :desc "familiar: ask" "o l ?" #'familiar-ask
                  :desc "familiar: new conversation" "o l n" #'familiar-ask-new
                  :desc "familiar: earlier conversations" "o l h" #'familiar-ask-sessions
                  :desc "familiar: the one that waits" "o l j" #'familiar-ask-jump
                  :desc "familiar: whose text is whose" "o l w" #'familiar-trace-menu
                  :desc "familiar: complete here" "o l TAB" #'familiar-complete)))

;;;; SPC z: everything familiar does, and who answers, in one menu
;; (familiar-menu.el; the same menu as M-x familiar-menu anywhere else).

(autoload 'familiar-menu "familiar-menu" nil t)
(define-obsolete-function-alias '+familiar-menu #'familiar-menu "2026-12")
(map! :leader :desc "familiar (everything)" "z" #'familiar-menu)
(after! +agent
  (transient-append-suffix '+agent/menu "$"
    '("Z" "All of familiar…" familiar-menu)))
;; C-S-SPC: AI completions at point, ranked and explained (corfu-popupinfo).
(map! "C-S-SPC" #'familiar-complete
      :i "C-S-SPC" #'familiar-complete)
;; In the popup (any completion's, not only familiar's): M-f takes the next
;; word of the selected one, M-e up to the end of its line; the popup stays.
(autoload 'familiar-complete-accept-word "familiar-complete" nil t)
(autoload 'familiar-complete-accept-line "familiar-complete" nil t)
(after! corfu
  (dolist (cmd '(familiar-complete-accept-word familiar-complete-accept-line))
    (add-to-list 'corfu-continue-commands cmd))
  (map! :map corfu-map
        "M-f" #'familiar-complete-accept-word
        "M-e" #'familiar-complete-accept-line))
(map! "M-ß" #'familiar-ask
      "C-M-ß" #'familiar-ask-compose          ; straight into the multi-line prompt
      ;; rename-buffer, plus a name suggested from the contents.
      :leader :desc "Rename buffer (suggests)" "b R" #'familiar-rename-buffer)
(set-popup-rule! "^\\*familiar-ask\\*$" :side 'right :size 0.45 :select nil :quit nil :ttl nil
  ;; Closed while an answer is being written, it is a modified file: no
  ;; "Save it?" in the way; the buffer lives on and each answer saves it.
  :autosave 'ignore
  ;; Doom popups skip other-window; this one is a conversation: SPC w w reaches it.
  :parameters '((no-other-window . nil)))
(set-popup-rule! "^\\*familiar-ask prompt\\*$" :size 0.3 :select t :quit nil)
;; SPC m m in a conversation: out of the side window into a regular one;
;; q what was asked while the agent answers, u what the last answer took,
;; i how the conversation is answered.
(map! :after familiar-ask :map familiar-ask-mode-map
      :localleader
      "m" #'familiar-ask-raise
      :desc "Asked next" "q" #'familiar-ask-queue
      :desc "What the answer took" "u" #'familiar-ask-usage
      :desc "How it is answered" "i" #'familiar-ask-inspect)
;; The mode line says when a conversation is answered out of sight;
;; SPC z J goes there.
(after! familiar-ask (familiar-ask-attention-mode 1))
(set-popup-rule! "^\\*familiar inspect\\*$" :size 0.3 :select t :quit t)

;; The prompt completes words too (+completion.el), as you type: corfu turns
;; itself on only in minibuffers that already have their own capfs, which
;; the prompt gets later in its setup.
(after! familiar
  ;; Every AI turn in one Org history (SPC A j).
  (require 'familiar-history))

;; M-ß prompts are rated as you pause typing (familiar-rate.el).
(after! familiar-ask
  (require 'familiar-rate)
  ;; @p:NAME: your prompts and Fabric's patterns (familiar-prompts.el).
  (require 'familiar-prompts)
  ;; What the model changed, apart from what you did (familiar-footprint.el),
  ;; and its text marked where it stands (familiar-trace.el).
  (require 'familiar-footprint)
  (familiar-trace-mode 1))

(after! familiar-ask
  ;; RET sends at the end of a conversation in insert state too: evil's RET
  ;; won over the mode's map.  (C-c C-c sends from anywhere.)
  (after! evil
    (evil-define-key* 'insert familiar-ask-mode-map (kbd "RET") #'familiar-ask-ret))
  ;; @github, @nixos-mcp…: the MCP servers Claude Code knows for the project.
  (require 'familiar-mcp-client)
  ;; ...and when one of them asks for a completion (MCP sampling), familiar
  ;; answers: asking you first, budgeted, in the ledger.
  (require 'familiar-mcp-sampling)
  (familiar-mcp-sampling-mode 1)
  (add-to-list 'familiar-ask-prompt-capfs #'+completion-prose-capf t)
  (add-hook 'familiar-ask-prompt-setup-hook
            (defun +familiar-ask-corfu-h ()
              (when (fboundp 'corfu-mode) (corfu-mode 1)))))

;; straight links each file of familiar into its build directory when the
;; package is built, so a file added since (familiar-mcp-rpc.el and
;; familiar-mcp-socket.el on 2026-12-05) can't be loaded until the next
;; `doom sync': after a daemon restart the MCP socket and HTTP server failed
;; with "Cannot open load file".  The checkout last in `load-path' finds
;; such files; everything built is still found first.
(add-to-list 'load-path (expand-file-name "lisp/familiar" doom-user-dir) t)

;; MCP bridge for agents (claude mcp add ... emacs-mcp-stdio.sh
;; --init-function=familiar-mcp-start); see familiar-mcp.el.
(autoload 'familiar-mcp-start "familiar-mcp")
;; Your call (2026-12-05): agents read buffers, evaluate and edit through
;; the server instead of emacsclient in a shell.  Edits go through
;; +merge-edit-file: next to your unsaved edits, saved only without them.
(after! familiar-mcp
  (setq familiar-mcp-powers '(buffers eval edit org))
  (when (fboundp '+merge-edit-file)
    (setq familiar-mcp-edit-function #'+merge-edit-file)))
(autoload 'familiar-mcp-stop "familiar-mcp")
(autoload 'familiar-mcp-menu "familiar-mcp-menu" nil t)
(autoload 'familiar-mcp-tools "familiar-mcp-menu" nil t)
(autoload 'familiar-mcp-connections "familiar-mcp-rpc" nil t)

;; The same tools on a Unix socket beside emacsclient's,
;; $XDG_RUNTIME_DIR/emacs/NAME.mcp (familiar-mcp-socket.el), for the
;; familiar-mcp bridge (lean/, `familiar-mcp setup claude'): one connection
;; per agent session instead of an emacsclient per message.  Every daemon
;; listens on its own name's socket, so test daemons don't collide.
(autoload 'familiar-mcp-socket-mode "familiar-mcp-socket" nil t)
(when (daemonp)
  (run-with-idle-timer
   1 nil (lambda ()
           (condition-case err
               (familiar-mcp-socket-mode 1)
             (error (message "familiar MCP socket not started: %s" (error-message-string err))))
           ;; What an agent writes through these tools is marked as its
           ;; (familiar-trace.el): a bar in the fringe, who and when at the
           ;; cursor's line, the agent's cursor where it works.
           (condition-case err
               (familiar-trace-mode 1)
             (error (message "familiar-trace not started: %s" (error-message-string err)))))))

;; The same tools over HTTP, served by this Emacs (familiar-mcp-http.el):
;; http://127.0.0.1:39391/mcp with a bearer token, no emacsclient per
;; message.  Only the main daemon serves: test daemons would take the port.
(autoload 'familiar-mcp-http-start "familiar-mcp-http" nil t)
(autoload 'familiar-mcp-http-stop "familiar-mcp-http" nil t)
(autoload 'familiar-acp-start "familiar-acp" nil t)
(autoload 'familiar-acp-stop "familiar-acp" nil t)
(when (eq (daemonp) t)
  (run-with-idle-timer
   3 nil (lambda ()
           (condition-case err
               (progn (require 'familiar-openai)   ; /v1/: OpenAI-compatible, same server
                      (require 'familiar-atuin)    ; /api/cli/: Atuin AI's server
                      (require 'familiar-a2a)      ; /a2a and its agent card
                      (familiar-mcp-http-start)
                      (familiar-acp-start))       ; ACP agent (familiar-acp command)
             (error (message "familiar MCP over HTTP not started: %s" (error-message-string err)))))))

(after! familiar
  ;; Show the budget against what the key is actually charged with.
  (setq familiar-budget 10.0)
  ;; Your call (2026-12-05): commit messages thoroughly by default (c g, M-g;
  ;; a tier higher, earlier commits and the files read).  The menu (c G)
  ;; opens with -t ticked; untick it for a quick one.
  (setq familiar-commit-thorough t)
  ;; What every message is told; per repository in its .dir-locals.el.
  (setq familiar-commit-instructions
        "Conventional Commits. A body that says why the change was made.")
  ;; Your call (2026-11-04): M-ß runs every tool, eval_elisp included, without
  ;; asking.  Text the model reads could steer it; set to 'auto to approve
  ;; evals and edits one by one again.
  (setq familiar-ask-confirm-tools nil)
  ;; Hand off to agent-shell even when none runs: start one (+agent.el), the
  ;; prompt waits until it's ready.  Clipboard stays as the last resort.
  (setf (alist-get 'agent-shell familiar-handoff-targets)
        (list :available (lambda () (locate-library "agent-shell"))
              :send (lambda (text)
                      (agent-shell-insert :text text :submit t
                                          :shell-buffer (+agent-shell-buffer))))))

;; +agent: the coding agent answers by default, on the subscription.
;; Completion stays on the API unless you said otherwise: its first
;; candidate comes sooner from there.
(when (modulep! +agent)
  (after! familiar
    (setq familiar-request-via 'agent)
    (unless (assq 'complete familiar-task-via)
      (push '(complete . api) familiar-task-via)))
  (after! familiar-ask
    (setq familiar-ask-backend 'agent)))

(autoload 'familiar-info "familiar" nil t)
;; #+begin_src familiar in Org.  Loaded with Org, not at a first C-c C-c: Org reads a language's default
;; header arguments before it calls its function, and the first answer came
;; without them (unwrapped).
(after! org (require 'familiar-babel))

(set-popup-rule! "^\\*familiar\\*$" :size 0.35 :select nil :quit t :ttl nil
  :parameters '((no-other-window . nil)))  ; an answer to read: SPC w w reaches it
(set-popup-rule! "^\\*familiar spend\\*$" :size 0.4 :select t :quit t)

;; The spend counter loads familiar (and so gptel); do it when Emacs is idle
;; rather than at startup.
(defun +familiar-mode-line-h ()
  (run-with-idle-timer 3 nil #'familiar-mode-line-mode 1))
(add-hook 'doom-after-init-hook #'+familiar-mode-line-h)

;; `ß' at an empty shell prompt asks familiar, as in zsh
;; (home/shell/zsh/familiar-ai.zsh; ghostel runs zsh itself, so it works
;; there).  `?' is Atuin's AI, as in zsh too (lisp/+atuin-ai.el).  Elsewhere
;; they are just typed.
(defun +familiar/shell-question-mark ()
  "At an empty eshell or shell prompt, `familiar-ask'; else type the key."
  (interactive)
  (if (and (eobp)
           (cond ((derived-mode-p 'eshell-mode)
                  (= (point) (marker-position eshell-last-output-end)))
                 ((derived-mode-p 'comint-mode)
                  (when-let* ((proc (get-buffer-process (current-buffer))))
                    (= (point) (marker-position (process-mark proc)))))))
      (call-interactively #'familiar-ask)
    (self-insert-command 1)))

(map! :after eshell :map eshell-mode-map :i "ß" #'+familiar/shell-question-mark)
(map! :after shell :map shell-mode-map :i "ß" #'+familiar/shell-question-mark)

;; In Magit's menus (familiar-magit.el): c g / c G commit with the message
;; written, d x / d v explain and review; M-g / M-r in a commit message buffer.
(autoload 'familiar-magit-mode "familiar-magit" nil t)
(autoload 'familiar-magit-commit-menu "familiar-magit" nil t)
(after! (:any magit git-commit)
  (familiar-magit-mode 1))
(after! git-commit
  (map! :map git-commit-mode-map
        :localleader
        :desc "Write message (familiar)" "g" #'familiar-commit-message
        :desc "… as you say (why, how, thoroughly)" "G" #'familiar-magit-commit-menu))

(after! embark
  (map! :map (embark-region-map embark-defun-map embark-identifier-map)
        "X" #'familiar-explain))

;; C-c p picks a saved prompt in M-ß (the package itself binds C-c C-p:
;; C-c and a plain letter are the user's).
(after! familiar-prompts
  (define-key familiar-ask-minibuffer-map (kbd "C-c p") #'familiar-prompts-insert))

;;; config.el ends here
