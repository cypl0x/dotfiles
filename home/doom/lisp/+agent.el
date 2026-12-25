;;; lisp/+agent.el --- AI agent integration layer -*- lexical-binding: t; -*-
;;
;; Transient menu, quick-ask, agent status, gptel config, MCP bridge,
;; and unified AI keybindings for agent-shell, gptel, and Claude Code.
;;
;;; Code:

(load! "+agent-replay") ;; long sessions: the newest part at once, older on scrolling up

;;;; Permission auto-allow ───────────────────────────────────────────────────

(after! agent-shell
  ;; No default model here: claude-agent-acp (0.114, a system package from
  ;; llm-agents.nix) knows the current ones, so the session starts on the
  ;; model Claude Code's own settings name.
  (setq agent-shell-permission-responder-function
        #'agent-shell-permission-allow-always)
  ;; A resumed session shows its whole conversation (session/load), not only
  ;; its title: otherwise they all look alike.  Of a long one the newest part
  ;; at first, the rest on scrolling up (+agent-replay.el).
  (setq agent-shell-session-restore-verbosity 'full)
  ;; agent-shell derives from comint-mode → evil insert state.  In insert
  ;; state SPC is literal, not the leader; SPC w w, SPC g g etc. don't work.
  ;; Normal state: SPC prefix works, j/k navigate, `i' enters insert for the
  ;; prompt — consistent with other special buffers (magit, dired).
  (evil-set-initial-state 'agent-shell-mode 'normal))

;;;; The header's menus, in the minibuffer ───────────────────────────────────
;;
;; While a native pop-up menu is open, Emacs on Wayland (PGTK) runs nothing:
;; no timer, no process output, no agent, no MCP server.  The "freeze" of
;; 2026-12-25 04:03 was a click on agent-shell's header, whose menu then
;; stayed open.  The same choices in the minibuffer let all that go on.

(defvar +agent--building-menu nil
  "Non-nil while a menu is built: the menus in it stay keymaps.")

(defun +agent--menu-entries (keymap &optional group)
  "What can be chosen in KEYMAP, a menu: (TITLE GROUP CURRENT COMMAND) each.
Submenus are taken apart; GROUP is the title of the one they are in."
  (let (entries)
    (map-keymap
     (lambda (_event item)
       (pcase item
         (`(menu-item ,title ,target . ,props)
          (if (keymapp target)
              (setq entries (append (reverse (+agent--menu-entries target title)) entries))
            (push (list title group (eval (cdr (plist-get props :button)) t) target) entries)))))
     keymap)
    (nreverse entries)))

(defun +agent--read-menu (keymap)
  "Choose from KEYMAP, a menu, in the minibuffer, and do it."
  (let* ((name (or (keymap-prompt keymap) "Agent shell"))
         (table (mapcar
                 (lambda (entry)
                   ;; Two groups may have an entry of the same name.
                   (cons (if (nth 1 entry) (format "%s: %s" (nth 1 entry) (car entry)) (car entry)) entry))
                 (+agent--menu-entries keymap)))
         (choice (completing-read
                  (concat name ": ")
                  (lambda (string pred action)
                    (if (eq action 'metadata)
                        `(metadata (category . agent-shell-menu)
                                   (display-sort-function . identity)
                                   (annotation-function
                                    . ,(lambda (c) (when (nth 3 (assoc c table)) "  ✓ now")))
                                   (group-function
                                    . ,(lambda (c transform)
                                         (let ((entry (cdr (assoc c table))))
                                           (if transform (if (nth 1 entry) (car entry) c) (or (nth 1 entry) name))))))
                      (complete-with-action action table string pred)))
                  nil t)))
    (when-let* ((entry (cdr (assoc choice table)))) (call-interactively (nth 3 entry)))))

(defun +agent--menu-in-minibuffer-a (build &rest args)
  "Call BUILD with ARGS for a menu; return a command that asks for a choice."
  (if +agent--building-menu (apply build args)
    (let* ((+agent--building-menu t) (menu (apply build args)))
      (lambda () (interactive "@") (+agent--read-menu menu)))))

(dolist (build '(agent-shell--mode-line-model-menu agent-shell--mode-line-mode-menu
                 agent-shell--mode-line-thought-level-menu agent-shell--mode-line-more-menu
                 agent-shell--mode-line-combined-menu))
  (advice-add build :around #'+agent--menu-in-minibuffer-a))

;;;; Follow the output, per window ────────────────────────────────────────────
;;
;; shell-maker follows the output only while point is exactly at the end of
;; the buffer and the end is visible in every window showing it.  Evil's ESC
;; (normal state is the initial one, above) moves point a character back, so
;; does a click on a fold or moving inside a draft: following stops, without
;; anything on screen saying why.  One window elsewhere not at the bottom
;; stops it everywhere.  And `make-cursor-line-fully-visible' nil (set
;; globally by ultra-scroll, for pixel scrolling) lets the line being typed
;; sit half under the mode line, while Doom's `scroll-conservatively' 10
;; recenters when the end runs further away.
;;
;; Here a window follows the output until you scroll it away from the end, and
;; again once you bring the end back into view; where point is doesn't matter.
;; A following window keeps the end of the buffer on its last line, so a
;; prompt being typed stays whole above the mode line.

(defvar +agent-follow-mode)
(defvar +agent--prompt-box)
(defvar +agent--hidden-prompt)

(defun +agent-follow--end ()
  "The end of what is shown: the buffer's end, or where the hidden prompt starts."
  (if (overlayp +agent--hidden-prompt)
      (max (point-min) (1- (overlay-start +agent--hidden-prompt)))
    (point-max)))

(defun +agent-follow--end-start (window)
  "The window start that puts the buffer's end on WINDOW's last line.
Measured in pixels: lines aren't all one height (the boxed headers)."
  (let ((height (window-body-height window t))
        (end (+agent-follow--end)))
    (save-excursion
      (goto-char end)
      (vertical-motion (- 1 (window-body-height window)) window)
      (while (and (< (point) end)
                  (> (cdr (window-text-pixel-size window (point) end))
                     height))
        (vertical-motion 1 window))
      (point))))

(defun +agent-follow--state (window)
  "WINDOW's follow state for its buffer: (BUFFER END FOLLOWING HEIGHT), or nil.
END is the buffer end WINDOW was last kept showing (nil: place it again
before the next redisplay), HEIGHT its body height in pixels then."
  (let ((state (window-parameter window '+agent-follow)))
    (and (proper-list-p state) (= (length state) 4)
         (eq (car state) (window-buffer window)) state)))

(defun +agent-follow--set (window end following)
  "Remember that WINDOW showed END and whether it is FOLLOWING."
  (set-window-parameter window '+agent-follow
                        (list (window-buffer window) end following
                              (window-body-height window t))))

(defun +agent-follow--resized-p (window state)
  "Whether WINDOW changed height since STATE (a popup opened or closed)."
  (/= (nth 3 state) (window-body-height window t)))

(defun +agent-follow--pre-redisplay (window)
  "Keep WINDOW at the end of its agent-shell buffer while it follows."
  (let ((buffer (window-buffer window)))
    (when (buffer-local-value '+agent-follow-mode buffer)
      (with-current-buffer buffer
        (when (or +agent--prompt-box +agent--hidden-prompt) (+agent--prompt-box-sync))
        (let ((state (+agent-follow--state window)))
          (cond
           ((null state)
            ;; Newly shown here: follow from the start.  (Asking whether it
            ;; shows the end is too early: a new session's banner hides it.)
            (+agent-follow--set window nil t)
            (+agent-follow--pre-redisplay window))
           ((and (nth 2 state)
                 (or (not (eql (nth 1 state) (point-max)))
                     (+agent-follow--resized-p window state)))
            ;; Also when the end shows but higher up, scrolled past it.  Point
            ;; the window leaves behind (a fold just clicked) goes to the end
            ;; rather than holding the window back.
            (let ((start (+agent-follow--end-start window)))
              (unless (= start (window-start window))
                (when (< (window-point window) start)
                  (set-window-point window (point-max)))
                (set-window-start window start)))
            (+agent-follow--set window (point-max) t))))))))

(defun +agent-follow--windows ()
  "The windows the last command may have scrolled: the selected one, the wheel's."
  (let* ((posn (and (consp last-input-event) (cadr last-input-event)))
         (event-window (and (consp posn) (car posn))))
    (delete-dups (seq-filter #'window-live-p
                             (list (selected-window)
                                   (and (windowp event-window) event-window))))))

(defun +agent-follow--post-command ()
  "Did the last command scroll an agent-shell window away from the end, or back?
Asked of the end the window last showed, not the buffer's end now: output that
arrived since isn't drawn yet, and doesn't count as scrolling away.  Nor does
a window made smaller, by a popup: that is no scrolling.  A window that still
follows is put back at the end before it is drawn: the command may have
moved the end without new output (a fold closed, leaving space below)."
  (dolist (window (+agent-follow--windows))
    (let ((buffer (window-buffer window)))
      (when (buffer-local-value '+agent-follow-mode buffer)
        (with-current-buffer buffer
          (let ((state (+agent-follow--state window)))
            ;; No state yet: newly shown, the next redisplay places it.
            (unless (or (null state) (+agent-follow--resized-p window state))
              (let* ((end (min (or (nth 1 state) (point-max)) (point-max)))
                     (following
                      ;; Point moved above the window: you go up, it scrolls.
                      (and (>= (window-point window) (window-start window))
                           (or (pos-visible-in-window-p (min end (+agent-follow--end)) window)
                               (pos-visible-in-window-p (+agent-follow--end) window)))))
                ;; No end remembered: the next redisplay places the window.
                (+agent-follow--set window (unless following end) following)))))))))

(define-minor-mode +agent-follow-mode
  "Follow agent output per window, by what the window shows, not by point."
  :lighter nil
  (if +agent-follow-mode
      (progn
        (setq-local make-cursor-line-fully-visible t
                    scroll-conservatively 101
                    scroll-margin 0)
        (add-hook 'post-command-hook #'+agent-follow--post-command)
        (add-hook 'pre-redisplay-functions #'+agent-follow--pre-redisplay))
    (kill-local-variable 'make-cursor-line-fully-visible)
    (kill-local-variable 'scroll-conservatively)
    (kill-local-variable 'scroll-margin)))

(add-hook 'agent-shell-mode-hook #'+agent-follow-mode)

;;;; A prompt box under the output, like Claude Code's ──────────────────────
;;
;; agent-shell's viewport is a buffer of its own for composing a prompt
;; (edit mode) and reading one turn at a time (view mode).  Here its edit
;; buffer is pinned in a small window at the bottom, under the shell: the
;; output scrolls above (following, see above), the box stays where it is.
;; RET sends and leaves the box open and empty (queued while a turn runs),
;; S-RET or C-j starts a new line, C-c C-k closes the box.

(defvar agent-shell-display-action)
(declare-function agent-shell--shell-buffer "ext:agent-shell")
(declare-function agent-shell-viewport--show-buffer "ext:agent-shell-viewport")
(declare-function agent-shell-viewport--buffer "ext:agent-shell-viewport")
(declare-function agent-shell-viewport-compose-send "ext:agent-shell-viewport")
(declare-function evil-make-overriding-map "ext:evil-core")
(declare-function evil-normalize-keymaps "ext:evil-core")
(declare-function evil-insert-state "ext:evil-states")

(defcustom +agent-prompt-box-height 6
  "Lines of the prompt box at the bottom of the frame."
  :type 'natnum
  :group 'agent-shell)

(defvar-keymap +agent-prompt-box-mode-map
  :doc "Keys of the prompt box: RET sends, S-RET and C-j break the line."
  "RET" #'+agent/prompt-box-send
  "<return>" #'+agent/prompt-box-send
  "S-<return>" #'newline
  "C-j" #'newline
  "C-c C-k" #'+agent/prompt-box-close)

(define-minor-mode +agent-prompt-box-mode
  "A viewport edit buffer used as the prompt box under an agent-shell."
  :lighter " Box"
  :keymap +agent-prompt-box-mode-map
  (if +agent-prompt-box-mode
      (setq-local header-line-format nil)  ; the shell above shows it
    ;; Back to the viewport's header: its legend (C-c C-c Submit …).
    (kill-local-variable 'header-line-format)
    (when (fboundp 'agent-shell-viewport--update-header)
      (agent-shell-viewport--update-header)))
  (when (bound-and-true-p evil-local-mode)
    (evil-make-overriding-map +agent-prompt-box-mode-map 'insert)
    (evil-normalize-keymaps)))

;; The box and `g c' (agent-shell-prompt-compose) share one buffer, the
;; viewport.  Box mode stayed on in it, so composing in a full window sent
;; at RET and hid the legend.  Shown anywhere but in the box, it is
;; agent-shell's compose buffer again: RET breaks the line, C-c C-c sends,
;; C-c C-k cancels, as the header says (like org-edit-special).
(declare-function agent-shell-viewport--update-header "ext:agent-shell-viewport")

(defun +agent--prompt-box-leave-a (&rest _)
  "After the viewport is shown: box mode only in the box's window."
  (when (and (bound-and-true-p +agent-prompt-box-mode)
             (not (window-dedicated-p (selected-window))))
    (+agent-prompt-box-mode -1)))

(with-eval-after-load 'agent-shell-viewport
  (advice-add 'agent-shell-viewport--show-buffer :after #'+agent--prompt-box-leave-a))

(defun +agent--prompt-box-header-a (&rest _)
  "Keep the prompt box free of the viewport's header."
  (when (bound-and-true-p +agent-prompt-box-mode)
    (setq-local header-line-format nil)))

(with-eval-after-load 'agent-shell-viewport
  (advice-add 'agent-shell-viewport--update-header :after
              #'+agent--prompt-box-header-a))

(defun +agent--prompt-box-window (shell)
  "The window showing SHELL's prompt box, or nil."
  (when-let* ((viewport (agent-shell-viewport--buffer
                         :shell-buffer shell :existing-only t)))
    (get-buffer-window viewport)))

;; While the box is open, the shell's own prompt at the end ("Me", "❯" and
;; the empty line to type on) is hidden: one place to type, not two.  The
;; chat decoration draws it with overlays at priority 100; one above them
;; displaying nothing hides the lot.  It follows the prompt as turns end
;; (kept in place before each redisplay, see `+agent-follow--pre-redisplay').
(defvar-local +agent--prompt-box nil "The window of this shell's prompt box.")
(defvar-local +agent--hidden-prompt nil "The overlay hiding this shell's prompt.")

(defun +agent--prompt-box-sync ()
  "Hide this shell's inline prompt while its box is open, show it otherwise."
  (if (and (window-live-p +agent--prompt-box)
           (bound-and-true-p comint-last-prompt)
           (buffer-local-value '+agent-prompt-box-mode (window-buffer +agent--prompt-box)))
      (let ((beg (car comint-last-prompt)))
        (if (overlayp +agent--hidden-prompt)
            (unless (and (eql (overlay-start +agent--hidden-prompt) (marker-position beg))
                         (eql (overlay-end +agent--hidden-prompt) (point-max)))
              (move-overlay +agent--hidden-prompt beg (point-max)))
          (setq +agent--hidden-prompt (make-overlay beg (point-max) nil nil t))
          (overlay-put +agent--hidden-prompt 'display "")
          (overlay-put +agent--hidden-prompt 'priority 200)))
    (when (overlayp +agent--hidden-prompt)
      (delete-overlay +agent--hidden-prompt)
      (setq +agent--hidden-prompt nil))))

(defun +agent/prompt-box ()
  "Toggle a prompt box under this agent-shell, like Claude Code's prompt.
It takes the bottom of the shell's window, as wide as the shell."
  (interactive)
  (require 'agent-shell-viewport)
  (let ((shell (or (agent-shell--shell-buffer)
                   (user-error "No agent-shell here"))))
    (if-let* ((window (+agent--prompt-box-window shell)))
        (progn (delete-window window)
               (with-current-buffer shell (+agent--prompt-box-sync)))
      (let ((agent-shell-display-action
             `((display-buffer-in-direction)
               (window . ,(or (get-buffer-window shell) (selected-window)))
               (direction . below)
               (window-height . ,+agent-prompt-box-height)
               (preserve-size . (nil . t)))))
        (agent-shell-viewport--show-buffer :shell-buffer shell :edit t))
      ;; Strongly: other buffers open elsewhere, not in the box.
      (set-window-dedicated-p (selected-window) t)
      (+agent-prompt-box-mode 1)
      (let ((box (selected-window)))
        (with-current-buffer shell
          (setq +agent--prompt-box box)
          (+agent--prompt-box-sync)))
      (when (fboundp 'evil-insert-state) (evil-insert-state)))))

(defun +agent/prompt-box-send ()
  "Send the box's prompt and keep the box, empty, for the next one."
  (interactive)
  (agent-shell-viewport-compose-send t)
  (+agent-prompt-box-mode 1))

(defun +agent/prompt-box-close ()
  "Close the prompt box, keeping its draft for next time."
  (interactive)
  (if-let* ((window (get-buffer-window (current-buffer))))
      (delete-window window)
    (bury-buffer))
  (when-let* ((shell (ignore-errors (agent-shell--shell-buffer :no-create t))))
    (with-current-buffer shell (+agent--prompt-box-sync))))

;;;; Markdown faces while composing ──────────────────────────────────────────
;;
;; The viewport's view mode renders markdown itself; its edit mode (the
;; prompt box, `g c') is plain text-mode.  markdown-mode's own font-lock
;; can't be borrowed alone (it leans on its syntax properties and many of
;; its variables), so here the parts a prompt has: headings, emphasis,
;; inline code and fenced blocks, lists, quotes, links, and agent-shell's
;; @file mentions and /commands at the start.

(defconst +agent-compose-font-lock-keywords
  `(("^```.*\\(?:\n.*\\)*?\n```$" 0 'markdown-pre-face t)
    ("^#+ .*$" 0 'markdown-header-face-1)
    ("`[^`\n]+`" 0 'markdown-inline-code-face)
    ("\\*\\*[^*\n]+\\*\\*" 0 'markdown-bold-face)
    ("\\(?:^\\|[^*]\\)\\(\\*[^*\n ][^*\n]*\\*\\)" 1 'markdown-italic-face)
    ("^ *\\([-*+]\\|[0-9]+[.)]\\) " 1 'markdown-list-face)
    ("^>.*$" 0 'markdown-blockquote-face)
    ("\\[[^]\n]+\\]([^)\n]+)" 0 'markdown-link-face)
    ("\\(?:^\\|[ \t]\\)\\(@[^ \t\n]+\\)" 1 'font-lock-constant-face)
    ("\\`/[^ \t\n]+" 0 'font-lock-keyword-face))
  "Markdown faces for the viewport's edit mode.")

(defun +agent-compose-font-lock-h ()
  "Highlight markdown in a prompt being composed."
  (require 'markdown-mode nil t)
  (setq-local font-lock-multiline t)
  (font-lock-add-keywords nil +agent-compose-font-lock-keywords)
  (font-lock-mode 1)
  (font-lock-flush))

(add-hook 'agent-shell-viewport-edit-mode-hook #'+agent-compose-font-lock-h)

;;;; Wrapped lines align while composing ────────────────────────────────────
;;
;; agent-shell shifts the text by `line-prefix'; adaptive-wrap's indent for
;; the rest of a wrapped line replaces the buffer's `wrap-prefix' and knew
;; nothing of that: a list item went on under its dash, not its text.  Plain
;; lines get the shift too: an empty indent would win over the buffer's.

(defun +agent-compose-wrap-a (prefix)
  "Put the shift of a prompt's text before PREFIX, a wrapped line's indent."
  (if (and (derived-mode-p 'agent-shell-viewport-edit-mode)
           (stringp line-prefix))
      (concat line-prefix prefix)
    prefix))

(advice-add 'adaptive-wrap-fill-context-prefix :filter-return #'+agent-compose-wrap-a)

(defun +agent-compose-wrap-h ()
  "Let numbered items hang like those with a dash."
  (setq-local adaptive-fill-regexp
              (concat "\\(?:[ \t]*[0-9]+[.)][ \t]+\\|" (default-value 'adaptive-fill-regexp) "\\)")))

(add-hook 'agent-shell-viewport-edit-mode-hook #'+agent-compose-wrap-h)

;;;; The prompt queue, listed ────────────────────────────────────────────────
;;
;; agent-shell has commands to add to its queue (`agent-shell-prompt-queue',
;; which reads a new prompt: it looked like an empty list), to send it and
;; to remove from it, but none to see it.  Here: every queued prompt in
;; full; d removes the one at point, s sends the queue now (when idle),
;; g r refreshes (g in Emacs state), q quits.

(defvar agent-shell--state)
(declare-function agent-shell--prompt-queue-migrate "ext:agent-shell-prompt-queue")
(declare-function agent-shell-prompt-queue-resume "ext:agent-shell-prompt-queue")

(defvar-local +agent--queue-shell nil "The shell whose queue this buffer lists.")

(defun +agent--queue (shell)
  (with-current-buffer shell
    (agent-shell--prompt-queue-migrate)
    (map-elt agent-shell--state :pending-prompts)))

(defun +agent--queue-render ()
  (let ((inhibit-read-only t)
        (queue (+agent--queue +agent--queue-shell)))
    (erase-buffer)
    (insert (propertize (format "%d queued for %s" (length queue) (buffer-name +agent--queue-shell))
                        'face 'bold)
            (propertize "    d remove · s send now · gr refresh · q quit\n\n"
                        'face 'shadow))
    (seq-do-indexed
     (lambda (prompt i)
       (insert (propertize (concat (propertize (format "%d  " (1+ i)) 'face 'shadow)
                                   (substring-no-properties prompt) "\n\n")
                           '+agent-queue-index i)))
     queue)
    (goto-char (point-min))
    (forward-line 2)))

(defun +agent/prompt-queue-remove-at-point ()
  "Remove the queued prompt at point."
  (interactive)
  (let ((i (or (get-text-property (point) '+agent-queue-index)
               (user-error "No queued prompt here"))))
    (with-current-buffer +agent--queue-shell
      (let ((queue (map-elt agent-shell--state :pending-prompts)))
        (map-put! agent-shell--state :pending-prompts
                  (append (seq-take queue i) (seq-drop queue (1+ i))))))
    (+agent--queue-render)))

(defun +agent/prompt-queue-send ()
  "Send the queued prompts now (when the agent is idle)."
  (interactive)
  (with-current-buffer +agent--queue-shell (agent-shell-prompt-queue-resume))
  (+agent--queue-render))

(defun +agent/prompt-queue-refresh ()
  "List the queue again."
  (interactive)
  (+agent--queue-render))

(defvar-keymap +agent-queue-mode-map
  "d" #'+agent/prompt-queue-remove-at-point
  "s" #'+agent/prompt-queue-send
  "g" #'+agent/prompt-queue-refresh)

(define-derived-mode +agent-queue-mode special-mode "Agent queue"
  "The prompts queued in an agent-shell."
  (setq-local truncate-lines nil)
  (visual-line-mode 1))

(with-eval-after-load 'evil
  (evil-define-key* 'normal +agent-queue-mode-map
    "d" #'+agent/prompt-queue-remove-at-point
    "s" #'+agent/prompt-queue-send
    "gr" #'+agent/prompt-queue-refresh
    "q" #'quit-window))

(defun +agent/prompt-queue-list ()
  "List the prompts queued in this project's agent-shell."
  (interactive)
  (require 'agent-shell-prompt-queue)
  (let ((shell (or (agent-shell--shell-buffer :no-create t)
                   (user-error "No agent-shell here"))))
    (with-current-buffer (get-buffer-create (format "*queue: %s*" (buffer-name shell)))
      (+agent-queue-mode)
      (setq +agent--queue-shell shell)
      (+agent--queue-render)
      (pop-to-buffer (current-buffer)))))

;; `agent-shell-prompt-queue' (M-x, the name invites it) reads a new prompt
;; from an empty minibuffer: with a prompt queued it still looked like an
;; empty queue.  The minibuffer now says what is queued, above the input.

(defun +agent--queue-minibuffer-text (prompts)
  "What the minibuffer of `agent-shell-prompt-queue' says about PROMPTS."
  (let ((width (max 20 (- (frame-width) 8))))
    (concat
     (if prompts
         (concat
          (propertize (format "%d queued (SPC A Q lists them in full):\n" (length prompts))
                      'face 'shadow)
          (mapconcat
           (lambda (cell)
             (propertize
              (format "  %d  %s\n" (1+ (cdr cell))
                      (truncate-string-to-width
                       (or (car (split-string (substring-no-properties (car cell)) "\n" t)) "")
                       width nil nil t))
              'face 'shadow))
           (seq-map-indexed #'cons prompts) ""))
       (propertize "Nothing queued.\n" 'face 'shadow))
     (propertize "Type the next prompt: queued while a turn runs, sent at once otherwise.\n"
                 'face 'shadow))))

(defun +agent-queue-minibuffer-h (context)
  "Show the shell's queue above the prompt being read.  CONTEXT: see
`agent-shell-prompt-queue-setup-minibuffer-functions'."
  (let* ((shell (map-elt context :shell-buffer))
         (prompts (and (buffer-live-p shell) (+agent--queue shell)))
         (overlay (make-overlay (point-min) (point-min) nil t)))
    (overlay-put overlay 'before-string (+agent--queue-minibuffer-text prompts))))

(add-hook 'agent-shell-prompt-queue-setup-minibuffer-functions #'+agent-queue-minibuffer-h)

;;;; Quick-ask — minibuffer prompt without context switch ────────────────────

(defun +agent/quick-ask (prompt)
  "Send PROMPT to the current or most recent agent-shell buffer.
With active region, prepend selected text as context."
  (interactive
   (list (let ((initial (when (use-region-p)
                          (buffer-substring-no-properties
                           (region-beginning) (region-end)))))
           (read-string "Ask agent: "
                        (when initial
                          (concat "Context:\n" initial "\n\nQuestion: "))))))
  (let ((shell-buf (+agent-shell-buffer)))
    ;; Queued until the session is ready when the shell was just started.
    (agent-shell-insert :text prompt :submit t :no-focus t :shell-buffer shell-buf)
    (message "Sent to %s" (buffer-name shell-buf))))

(defun +agent-shell-buffer ()
  "The most recent agent-shell buffer; start a Claude one if none runs.
A started shell lives until you kill its buffer."
  (require 'agent-shell)
  (or (seq-find (lambda (b) (with-current-buffer b (derived-mode-p 'agent-shell-mode)))
                (buffer-list))
      (progn
        (require 'agent-shell-anthropic)
        (message "Starting a Claude agent-shell…")
        (agent-shell--start :config (agent-shell-anthropic-make-claude-code-config)
                            :no-focus t :new-session t
                            ;; `prompt' (the default) would wait for a session
                            ;; pick nobody is asked for in the background.
                            :session-strategy 'new))))

;;;; Send buffer/region to agent ─────────────────────────────────────────────

(defun +agent/send-buffer ()
  "Send entire buffer content to the current agent-shell session."
  (interactive)
  (let ((content (buffer-substring-no-properties (point-min) (point-max)))
        (fname (or (buffer-file-name) (buffer-name))))
    (+agent/quick-ask
     (format "Here is the content of `%s`:\n\n```\n%s\n```\n\nWhat do you think?"
             fname content))))

(defun +agent/explain-region ()
  "Send region to agent with request to explain."
  (interactive)
  (unless (use-region-p) (user-error "No active region"))
  (let ((text (buffer-substring-no-properties (region-beginning) (region-end)))
        (mode (symbol-name major-mode)))
    (+agent/quick-ask
     (format "Explain this %s code:\n\n```\n%s\n```" mode text))))

(defun +agent/fix-region ()
  "Send region to agent with request to fix/improve."
  (interactive)
  (unless (use-region-p) (user-error "No active region"))
  (let ((text (buffer-substring-no-properties (region-beginning) (region-end)))
        (mode (symbol-name major-mode)))
    (+agent/quick-ask
     (format "Fix or improve this %s code. Show only the corrected version:\n\n```\n%s\n```"
             mode text))))

;;;; Agent status ────────────────────────────────────────────────────────────

(defun +agent/list-sessions ()
  "Show all active agent-shell sessions in a buffer."
  (interactive)
  (let ((buf (get-buffer-create "*Agent Sessions*"))
        (sessions (seq-filter
                   (lambda (b)
                     (with-current-buffer b
                       (derived-mode-p 'agent-shell-mode)))
                   (buffer-list))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Active Agent Sessions\n\n" 'face '(:height 1.3 :weight bold)))
        (if (null sessions)
            (insert "No active sessions.\n")
          (dolist (s sessions)
            (insert (format "  %s  %s\n"
                            (propertize "●" 'face 'success)
                            (buffer-name s))))))
      (goto-char (point-min))
      (view-mode 1))
    (pop-to-buffer buf)))

;;;; gptel — LLM in any buffer ───────────────────────────────────────────────

(use-package! gptel
  :defer t
  :config
  ;; Claude backend — key from ~/.authinfo (plain text, chmod 600):
  ;;   machine api.anthropic.com login apikey password sk-ant-...
  ;; The key is looked up per request, so editing ~/.authinfo needs no reload.
  ;; Models come from gptel's own table (with context/cost metadata).
  (setq gptel-model 'claude-sonnet-5-6
        gptel-backend
        (gptel-make-anthropic "Claude"
          :stream t
          :key #'gptel-api-key-from-auth-source)
        gptel-default-mode 'org-mode)
  ;; This gptel may be older than the model: without this it would not ask
  ;; for prompt caching nor send images (see `familiar-adopt-model').
  (when (fboundp 'familiar-adopt-model)
    (familiar-adopt-model gptel-model gptel-backend)))

(defun +agent/set-model ()
  "Pick the gptel backend and model globally, across all known backends."
  (interactive)
  (require 'gptel)
  (let* ((cands (cl-loop for (name . backend) in gptel--known-backends
                         nconc (cl-loop for model in (gptel-backend-models backend)
                                        collect (list (format "%s:%s" name model)
                                                      backend model))))
         (pick (assoc (completing-read
                       (format "Model (now %s): " gptel-model) cands nil t)
                      cands)))
    (setq gptel-backend (nth 1 pick)
          gptel-model (nth 2 pick))
    (message "gptel → %s" (car pick))))

;;;; Transient menu — unified AI dispatch ────────────────────────────────────

;; Transient refuses suffixes that are neither defined nor autoloaded, so the
;; whole menu fails to open while agent-shell is still unloaded. Declare the
;; commands it lacks cookies for.
(autoload 'agent-shell-view-acp-logs "agent-shell" nil t)
(autoload 'agent-shell-open-transcript "agent-shell" nil t)
(autoload 'agent-shell-show-usage "agent-shell-usage" nil t)

;; Lazy wrappers for autoload safety in transient.
(defun +agent/start-claude ()
  "Start Claude." (interactive) (call-interactively #'agent-shell-anthropic-start-claude-code))
(defun +agent/switch-buf ()
  "Switch agent buffer." (interactive) (call-interactively #'agent-shell-switch-buffer))
(defun +agent/help ()
  "Agent help." (interactive) (call-interactively #'agent-shell-help-menu))
(defun +agent/send-reg ()
  "Send region." (interactive) (call-interactively #'agent-shell-send-region))

;; Groups nested in a vector become columns (as in magit's dispatch), so the
;; menu is two rows of three columns instead of one screen-high stack.
(transient-define-prefix +agent/menu ()
    "AI Agent dispatch menu."
    [["Agent Shell"
      ("s" "Start Claude"     +agent/start-claude)
      ("S" "Switch buffer"    +agent/switch-buf)
      ("n" "New (pick agent)" agent-shell)
      ("l" "List sessions"    +agent/list-sessions)
      ("h" "Help menu"        +agent/help)
      ("i" "Prompt box"       +agent/prompt-box)
      ("Q" "Prompt queue"     +agent/prompt-queue-list)
      ("B" "Running shells"   +agent/shells)
      ("q" "Quit"             transient-quit-one)]
     ["Quick Actions"
      ("a" "Ask (minibuffer)" +agent/quick-ask)
      ("e" "Explain region"   +agent/explain-region)
      ("f" "Fix region"       +agent/fix-region)
      ("b" "Send buffer"      +agent/send-buffer)
      ("r" "Send region"      +agent/send-reg)]
     ["gptel (inline LLM)"
      ("g" "gptel send"       gptel-send)
      ("G" "gptel menu"       gptel-menu)
      ("c" "gptel chat"       gptel)
      ("m" "Set model"        +agent/set-model)]]
    [["✦ familiar"
      ("?" "Ask anything"       familiar-ask)
      ("+" "Ask: follow-up"     familiar-ask-continue)
      ("." "Anticipate next"    +usage/anticipate)
      ("A" "Ask: earlier"       familiar-ask-sessions)
      ("j" "History: all turns" familiar-history)
      ("p" "Review my prompts"  familiar-rate-prompts)
      ("P" "This session's page" +session/analytics)
      ("L" "What the AI changed" familiar-footprint)
      ("w" "Whose text is whose" familiar-trace-menu)
      ("x" "Explain"            familiar-explain)
      ("d" "Explain diagnostic" familiar-explain-diagnostic)
      ("F" "Fix (smerge)"       familiar-fix)
      ("C" "Commit message"     familiar-commit-message)
      ("E" "Explain build error" familiar-explain-compilation-error)
      ("v" "Review diff"        familiar-review)
      ("H" "Hand off to agent"  familiar-handoff)
      ("$" "Spend"              familiar-spend)
      ("M" "Emacs' MCP server…" familiar-mcp-menu)]
     ["Tools"
      ("t" "ACP traffic"      agent-shell-view-acp-logs)
      ("T" "Transcript"       agent-shell-open-transcript)
      ("u" "Usage"            agent-shell-show-usage)]
     ["History"
      ("R" "Browse transcripts"  agent-recall-browse)
      ("/" "Search transcripts"  agent-recall-search-live)
      ("X" "Reindex transcripts" agent-recall-reindex)]])
;; Your prompts in one session and what they set off, how to prompt better.
(dolist (command '(+session/analytics +session/tip))
  (autoload command (expand-file-name "lisp/+session-analytics" doom-user-dir) nil t))
(define-obsolete-function-alias '+agent/transient #'+agent/menu "2026-12-24")

;;;; A working agent isn't ended by accident ────────────────────────────────

;; z x (kill this buffer), meant to stop one command, ended a session in the
;; middle of its work (2026-12-25).  agent-shell asks only when prompts wait.

(declare-function shell-maker-busy "ext:shell-maker" ())
(defvar persp-filter-save-buffers-functions)

(defun +agent-confirm-kill-p ()
  "Whether this agent-shell buffer may go: asked while its agent works."
  (or (not (derived-mode-p 'agent-shell-mode))
      (not (ignore-errors (shell-maker-busy)))
      (yes-or-no-p
       (substitute-command-keys
        "The agent is working; end its session?  (\\<agent-shell-mode-map>\\[agent-shell-interrupt] only interrupts) "))))

(defun +agent-guard-buffer-h ()
  "Ask before this buffer is killed while its agent works."
  (add-hook 'kill-buffer-query-functions #'+agent-confirm-kill-p nil t))
(add-hook 'agent-shell-mode-hook #'+agent-guard-buffer-h)

;; Buffers open already.
(dolist (buffer (buffer-list))
  (with-current-buffer buffer
    (when (derived-mode-p 'agent-shell-mode) (+agent-guard-buffer-h))))

(defun +agent-not-in-layout-p (buffer)
  "Whether BUFFER is an agent shell: a saved workspace leaves it out.
Restored, it would be dead text without an agent; sessions are resumed."
  (eq (buffer-local-value 'major-mode buffer) 'agent-shell-mode))
(with-eval-after-load 'persp-mode
  (add-hook 'persp-filter-save-buffers-functions #'+agent-not-in-layout-p))

;; familiar's lists have keys of their own (RET, t, g, …) that evil's normal
;; state hid: t was "find a character" in the list of MCP tools.
(pcase-dolist (`(,file . ,map)
               '((familiar-mcp-menu . familiar-mcp-tools-mode-map)
                 (familiar-mcp-rpc . familiar-mcp-connections-mode-map)
                 (familiar-footprint . familiar-footprint-mode-map)
                 (familiar-peers . familiar-peers-mode-map)))
  (with-eval-after-load file
    (with-eval-after-load 'evil
      (evil-make-overriding-map (symbol-value map) 'normal))))

;;;; monet + agent-shell bridge ──────────────────────────────────────────────

(after! (:and agent-shell monet)
  (defadvice! +agent/monet-inject-env (fn &rest args)
    "Inject monet IDE env vars into agent-shell sessions."
    :around #'agent-shell-anthropic-make-claude-client
    (let* ((session (monet-start-server-in-directory
                     (or (when (fboundp 'projectile-project-name)
                           (projectile-project-name))
                         "default")
                     default-directory))
           (port (monet--session-port session))
           (agent-shell-anthropic-claude-environment
            (append agent-shell-anthropic-claude-environment
                    (list "ENABLE_IDE_INTEGRATION=t"
                          (format "CLAUDE_CODE_SSE_PORT=%d" port)))))
      (apply fn args))))

;;;; agent-shell ecosystem ────────────────────────────────────────────────────

(use-package! agent-recall
  :after agent-shell
  :config
  ;; Index all Claude Code + agent-shell transcripts.
  (setq agent-recall-search-paths
        '("~/.claude/transcripts"       ; Claude Code CLI sessions
          "~/.agent-shell/transcripts"   ; agent-shell global
          "~/todo"                       ; per-project agent-shell dirs
          "~/dotfiles"
          "~/dev"))
)

;; Add recall to agent transient instead of SPC A prefix (SPC A = transient command, not prefix)


;; familiar (this Emacs, familiar-acp.el) as one of agent-shell's agents: the
;; familiar-acp command connects to the ACP agent this daemon serves.
(defun +agent-familiar-config ()
  "agent-shell configuration for familiar (a maker, as agent-shell prefers)."
  (agent-shell-make-agent-config
   :identifier 'familiar
   :mode-line-name "familiar" :buffer-name "familiar"
   :shell-prompt "familiar> " :shell-prompt-regexp "familiar> "
   :client-maker (lambda (buffer)
                   (agent-shell--make-acp-client :command "familiar-acp"
                                                 :context-buffer buffer))))
(after! agent-shell
  (when (listp agent-shell-agent-configs)
    (add-to-list 'agent-shell-agent-configs #'+agent-familiar-config t)))

(defvar +agent-attention-dashboard-keys
  "RET visit  o other window  - directory  D kill session  gr refresh  q quit"
  "The dashboard's keys as bound below, shown in its header line.")

(defun +agent--attention-header-a (header)
  "Filter the dashboard's HEADER line: name the keys that work under evil.
The package's own hint (RET, o, j, D, g) is for a keymap that evil's normal
state covers: there RET and j only move and g is a prefix."
  (if (and (stringp header) (bound-and-true-p evil-mode)
           (string-match "   RET: visit.*\\'" header))
      (concat (substring header 0 (match-beginning 0)) "   "
              +agent-attention-dashboard-keys)
    header))

(use-package! agent-shell-attention
  :after agent-shell
  :config
  (agent-shell-attention-mode 1)
  ;; The dashboard's keys, in normal state.  j and k stay line motions, so
  ;; the ambient directory moves to -, Doom's key for "the directory of
  ;; this"; refresh is g r as in every other list.
  (map! :map agent-shell-attention-dashboard-mode-map
        :n "RET" #'agent-shell-attention-dashboard-visit
        :n [return] #'agent-shell-attention-dashboard-visit
        :n "o"   #'agent-shell-attention-dashboard-visit-other-window
        :n "-"   #'agent-shell-attention-dashboard-open-ambient-directory
        :n "D"   #'agent-shell-attention-dashboard-kill-session
        :n "gr"  #'agent-shell-attention-dashboard-refresh)
  (advice-add 'agent-shell-attention--dashboard-header-line
              :filter-return #'+agent--attention-header-a))

(use-package! agent-shell-math-renderer
  :after agent-shell)

(use-package! ob-agent-shell
  :after (:all org agent-shell))

;;;; ai-code — unified AI backend interface (evaluation) ─────────────────────

(use-package! ai-code
  :defer t
  :commands (ai-code-menu ai-code-cli-start ai-code-cli-send-command
             ai-code-cli-switch-to-buffer ai-code-set-backend)
  :config
  ;; Claude Code as default backend (uses subscription, not API credits).
  (ai-code-set-backend 'claude-code)
  ;; Agent-shell is also available: (ai-code-set-backend 'agent-shell)
  ;; Narrower menu for split windows.
  ;; (setq ai-code-menu-layout 'two-columns)
  ;; Auto-revert so AI file changes appear immediately.
  (setq ai-code-auto-test-type 'ask-me))

;;;; powerthesaurus ──────────────────────────────────────────────────────────

(use-package! powerthesaurus
  :defer t
  :config
  (map! :leader
        (:prefix "P"
         :desc "Thesaurus (dwim)" "t" #'powerthesaurus-lookup-dwim)))

;;;; Keybindings ─────────────────────────────────────────────────────────────

;; SPC o l is Doom's own llm prefix (:tools llm: a e f l L s m r o O): ai-code
;; goes into it, not over it.
(map! :leader
      :desc "AI agent menu"    "A" #'+agent/menu
      :desc "AI code menu"     "o l c" #'ai-code-menu)

(provide '+agent)
;;; +agent.el ends here
