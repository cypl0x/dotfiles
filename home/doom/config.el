;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;; ---------------------------------------------------------------------------
;; Identity
;; ---------------------------------------------------------------------------

(setq user-full-name "Wolfhard Prell"
      user-mail-address "mail@wolfhard.net")

;; ---------------------------------------------------------------------------
;; UI
;; ---------------------------------------------------------------------------

;; Font configuration moved to lisp/+fonts.el (Maple Mono NF, all 5 slots).
(setq doom-theme 'doom-vibrant)
;; modus-operandi until doom-modus-vibrant-light is polished end to end
;; (mess.org); then back to it.
;; (setq doom-theme 'modus-operandi)
(setq display-line-numbers-type t)

;; Evil in the minibuffer: vim editing in every prompt (M-x, find-file,
;; M-ß etc.).  Insert state, so typing works immediately; ESC → normal
;; for word-motions, paste, etc.  `customize-set-variable' triggers
;; evil's :set function which adds the hook even after evil has loaded.
(customize-set-variable 'evil-want-minibuffer t)
;; evil-initialize (depth 0) calls evil-initialize-state without setting
;; evil-default-state when evil-local-mode is already t (minibuf reused).
;; Set it before evil-initialize runs (depth -10).
(add-hook 'minibuffer-setup-hook
          (defun +evil-minibuffer-insert-h ()
            (setq-local evil-default-state 'insert))
          -10)
;; C-g quits the minibuffer immediately, even from insert state.
;; ESC (capslock) → normal state for vim motions; C-g → bail out.
(map! :map minibuffer-local-map
      [remap evil-force-normal-state] #'abort-recursive-edit
      :i "C-g" #'abort-recursive-edit
      :n "C-g" #'abort-recursive-edit)

;; First-class mouse support: right-click context menus everywhere.
(context-menu-mode 1)

;; The time in the mode line: no date and no load average, it was crowded.
(setq display-time-format "%H:%M"
      display-time-24hr-format t
      display-time-default-load-average nil
      display-time-load-average nil)
(display-time-mode 1)

;; ---------------------------------------------------------------------------
;; Org
;; ---------------------------------------------------------------------------

;; Must be set before org loads.
(setq org-directory "~/vault/")

;; ---------------------------------------------------------------------------
;; Keep the folding state
;; ---------------------------------------------------------------------------

(use-package! savefold
  :init
  ;; Org's backend `require's org: at startup that loaded Org and with it
  ;; everything configured `:after org' (org-roam, org-ql, citar …), 1.9 of
  ;; 3.4 s (Doom's --debug-init log, 2026-11-06).  It comes on when Org
  ;; loads instead, still before the first Org buffer's folds are restored.
  (setq savefold-backends '(outline markdown))
  (setq savefold-directory (locate-user-emacs-file "savefold"))  ;; default

  :config
  (savefold-mode 1)
  (with-eval-after-load 'org
    (require 'savefold-org)
    (savefold-org-mode 1)))

;; ---------------------------------------------------------------------------
;; Editor
;; ---------------------------------------------------------------------------

;; Unbounded kill ring — never discard yanked text.
(setq kill-ring-max most-positive-fixnum)

;; Persist kill ring across restarts.
(after! savehist
  ;; The whole kill ring: savehist writes an additional variable in full.
  (add-to-list 'savehist-additional-variables 'kill-ring)
  (savehist-mode 1))

;; Kill-ring / clipboard UX
(setq save-interprogram-paste-before-kill t
      yank-pop-change-selection t
      kill-do-not-save-duplicates t)

(after! consult
  (map! "M-y" #'consult-yank-pop
        :leader
        "y" #'consult-yank-pop))

;; Completion popup (corfu, e.g. C-SPC): wrap-around at the ends of the
;; candidate list is already on via `corfu-cycle' (set by Doom's corfu
;; module). The minibuffer (vertico) already wraps via `vertico-cycle',
;; which Doom's vertico module also sets to t.

(after! vertico
  (require 'vertico-mouse)
  (vertico-mouse-mode 1)
  (map! :map vertico-map
        "C-j" #'vertico-next
        "C-k" #'vertico-previous
        "C-h" #'vertico-directory-up
        "C-l" #'vertico-insert
        ;; M-DEL (1,989 uses in 14 days) was backward-kill-word: in a file
        ;; name it stopped at - and ., and put every piece on the kill ring.
        ;; This removes a whole path segment (a word elsewhere), no kill.
        "M-DEL" #'vertico-directory-delete-word))

(defun +vertico-preview-candidate ()
  "Show the current Vertico candidate in a read-only buffer."
  (interactive)
  (let* ((cand (when (fboundp 'vertico--candidate)
                 (vertico--candidate)))
         (text (if (stringp cand) (substring-no-properties cand) "")))
    (with-current-buffer (get-buffer-create "*Kill Ring Preview*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert text)
        (goto-char (point-min))
        (view-mode 1))
      (display-buffer (current-buffer)))))

(after! vertico
  (map! :map vertico-map
        "C-c C-o" #'+vertico-preview-candidate))

;; Defaults from tecosaur's and hlissner's configs that change no keys or
;; motions: one-character ellipsis, splits share space evenly, the cursor
;; covers wide characters (tabs), deletions in dired go to the trash (still
;; recoverable), and n/N put the match in the middle of the window.
(setq truncate-string-ellipsis "…"
      window-combination-resize t
      x-stretch-cursor t
      delete-by-moving-to-trash t)
(after! evil
  (advice-add #'evil-ex-search-next :after #'doom-recenter-a)
  (advice-add #'evil-ex-search-previous :after #'doom-recenter-a))

;; Org markup pairs for evil-surround: ysiw~ (code), ysiw= (verbatim),
;; ysiw* (bold), ysiw/ (italic), ysiw_ (underline), ysiw+ (strikethrough).
;; cs~= changes ~code~ → =code=.  S~ in visual mode wraps the selection.
(defun +org-surround-pairs-h ()
  (setq-local evil-surround-pairs-alist
              (append '((?~ . ("~" . "~"))
                        (?= . ("=" . "="))
                        (?* . ("*" . "*"))
                        (?/ . ("/" . "/"))
                        (?_ . ("_" . "_"))
                        (?+ . ("+" . "+")))
                      evil-surround-pairs-alist)))
(add-hook 'org-mode-hook #'+org-surround-pairs-h)

;; QWERTZ dead keys in evil-surround: AltGr+plus sends dead-tilde, not ~.
;; evil-surround-read-char gets the dead key and stops.  Translate it to
;; the character that dead-key + space produces (from key-translation-map).
(defun +evil-surround-translate-dead-keys-a (fn &rest args)
  (let ((c (apply fn args)))
    (if (and (symbolp c) (string-prefix-p "dead-" (symbol-name c)))
        (let ((map (lookup-key key-translation-map (vector c))))
          (if (keymapp map)
              (let ((translated (lookup-key map [32])))
                (if (and (stringp translated) (= (length translated) 1))
                    (aref translated 0)
                  c))
            c))
      c)))
(advice-add 'evil-surround-read-char :around #'+evil-surround-translate-dead-keys-a)

;; Wrap long candidates in the minibuffer (useful for consult-yank-pop).
(defun +minibuffer-wrap-h ()
  "Wrap long lines in the minibuffer at words."
  (setq truncate-lines nil
        word-wrap t))
(add-hook 'minibuffer-setup-hook #'+minibuffer-wrap-h)

;; Buffer cycling on German keyboard layout (ö/ä instead of [/]).
;; All buffers, Info, popups and scratch included (lisp/+nav.el).
(map! "M-ö" #'+buffer/previous
      "M-ä" #'+buffer/next)

;; Font resize on German keyboard layout — C-M-=/C-M--/C-+ are an awkward
;; multi-modifier reach on QWERTZ (no unshifted "=" key at all). ö/ä/ü sit
;; right next to each other and take Ctrl cleanly, same rationale as the
;; buffer-cycling remap above.
(map! "C-ö" #'doom/decrease-font-size
      "C-ä" #'doom/increase-font-size
      "C-ü" #'doom/reset-font-size)

;; Evil, where the umlauts were free: ö/ä are [/] (Doom's paired motions:
;; ]b buffer, ]e error, ]d hunk, ]h heading; AltGr+8/9 on QWERTZ), Ö/Ä are
;; {/} (paragraphs, AltGr+7/0), ü/Ü go to a definition and back (Vim's
;; C-]/C-o, the usual German-layout mapping).  ö/ä get the very [ and ]
;; keymaps, so whatever Doom or a package adds there later works too.  Not a
;; key translation: f ö, t ä and r ü still find and replace umlauts.
(defun +qwertz-umlaut-motions-h ()
  (dolist (map (list evil-normal-state-map evil-motion-state-map))
    (pcase-dolist (`(,key . ,like) '(("ö" . "[") ("ä" . "]")))
      (when (keymapp (lookup-key map like))
        (define-key map key (lookup-key map like)))))
  (map! :m "Ö" #'evil-backward-paragraph
        :m "Ä" #'evil-forward-paragraph
        :n "ü" #'+lookup/definition
        :m "Ü" #'evil-jump-backward))
(add-hook 'doom-after-init-hook #'+qwertz-umlaut-motions-h)

;; ---------------------------------------------------------------------------
;; Packages
;; ---------------------------------------------------------------------------

(use-package! rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

;; ---------------------------------------------------------------------------
;; Git / Version control
;; ---------------------------------------------------------------------------

;; ── Magit ──────────────────────────────────────────────────────────────────
(after! magit
  ;; Show word-granularity diffs in all hunks — spot tiny changes at a glance.
  (setq magit-diff-refine-hunk 'all))

;; s/S stage in magit status again.  evil-snipe-mode-map binds s/S in normal
;; state and shadows magit's normal-state bindings: `evil-snipe-disabled-modes'
;; lists magit-mode, but that doesn't keep snipe out of magit-status-mode.
;; Evil's buffer-local state map wins over minor-mode maps, so bind them there.
(defun +magit-status-restore-s-h ()
  "Bind s and S back to magit's staging commands in this buffer."
  (evil-local-set-key 'normal (kbd "s") #'magit-stage-files)
  (evil-local-set-key 'normal (kbd "S") #'magit-stage-modified))
(add-hook 'magit-status-mode-hook #'+magit-status-restore-s-h)

;; ── Forge — GitHub / GitLab issue & PR management ─────────────────────────
;; Initial setup (once per machine):
;;   1. Add to ~/.authinfo.gpg:
;;        machine api.github.com login USERNAME^forge password GITHUB_TOKEN
;;   2. In a project magit buffer: M-x forge-add-repository  (pulls issues/PRs)
;;   3. Keybindings live under the magit "'" (forge-dispatch) transient.
(after! forge
  ;; Show up to 60 open and 20 recently-closed topics per repository.
  (setq forge-topic-list-limit '(60 . 20)))

;; ── difftastic — structural, syntax-aware diffs ────────────────────────────
;; Understands language syntax: moved/renamed code shows as moves, not add+del.
;; Requires: difft binary  (cargo install difftastic  or  nix: pkgs.difftastic)
;; Usage: press "D" or "S" inside the magit-diff transient (C-c C-d / SPC g d).
(use-package! difftastic
  :after magit
  :config
  ;; Append difftastic commands to the end of the magit-diff transient.
  (transient-append-suffix 'magit-diff '(-1 -1)
    [("D" "Difftastic diff (dwim)" difftastic-magit-diff)
     ("S" "Difftastic show"        difftastic-magit-show)])
  ;; Enable default difftastic bindings (M-RET in blame, M-d in file dispatch).
  (difftastic-bindings-mode))

;; ── blamer.el — GitLens-style inline blame annotation ─────────────────────
(use-package! blamer
  :defer t                              ; 0.8 s at startup; SPC g a loads it
  :custom
  ;; Wait 0.5 s of idle time before rendering the annotation.
  (blamer-idle-time 0.5)
  ;; Start the annotation this many columns from the left edge.
  (blamer-min-offset 70)
  ;; Truncate long commit messages at 60 characters.
  (blamer-max-commit-message-length 60)
  ;; 'visual: annotate only the line the cursor is on (least intrusive).
  ;; 'both:   annotate every line.  'selected: annotate visual selection.
  (blamer-type 'visual)
  (blamer-author-formatter " %s ")
  (blamer-datetime-formatter "[%s] ")
  (blamer-commit-formatter "· %s")
  :config
  ;; Match the annotation colour to the comments face of the active theme.
  (custom-set-faces!
    `(blamer-face ,@(and (+themes-doom-p) (list :foreground (doom-color 'comments))) :italic t)))

;; ── magit-todos — TODO/FIXME/… section in magit status ────────────────────
(after! magit-todos
  ;; Keep in sync with hl-todo keywords.
  (setq magit-todos-keywords-list
        '("TODO" "FIXME" "HACK" "REVIEW" "NOTE" "DEPRECATED" "BUG")))

;; ── git-link — stable commit-hash permalink URLs ───────────────────────────
(use-package! git-link
  :config
  ;; Use commit hash rather than branch name → links survive branch renames.
  (setq git-link-use-commit t))

;; ── embark-vc — embark actions on VC / Magit candidates ───────────────────
(use-package! embark-vc
  :after (embark magit))

;; ── consult-ls-git — consult source: tracked files & recent commits ────────
(use-package! consult-ls-git
  :after consult)

;; ── consult-ghq — browse and jump to GHQ-managed repositories ─────────────
(use-package! consult-ghq
  :after consult)

;; ── gh-notify — GitHub notifications inside Emacs ─────────────────────────
(use-package! gh-notify
  :defer t                              ; 2.6 s at startup (forge); autoloaded
  :config
  ;; Show notifications updated within the last 48 hours.
  (setq gh-notify-max-time-since-update 48))

;; ── consult-gh — interactive GitHub CLI interface ──────────────────────────
;; Requires: gh CLI installed and authenticated via  gh auth login
;; Provides consult-style search for repos, issues, PRs, files, and code.
(use-package! consult-gh
  :after consult
  :config
  ;; Load optional embark integration (provides embark actions on gh results).
  (require 'consult-gh-embark nil t)
  (setq consult-gh-default-clone-directory "~/projects/"
        consult-gh-show-preview t))

;; ── smerge-mode — merge-conflict navigation & resolution ──────────────────
;; Auto-activate when opening a file that contains conflict markers.
(defun +smerge-maybe-h ()
  "Turn on `smerge-mode' in a file that has conflict markers."
  (save-excursion
    (goto-char (point-min))
    (when (re-search-forward "^<<<<<<" nil t)
      (smerge-mode 1))))
(add-hook 'find-file-hook #'+smerge-maybe-h)

;; ── Unified keybindings — SPC g ────────────────────────────────────────────
;; Doom already provides under SPC g:
;;   g/G  magit-status / here          b  magit-branch-checkout
;;   B    magit-blame-addition         t  git-timemachine-toggle
;;   d    diff prefix                  f  find prefix
;;   l    list prefix                  m  magit-merge prefix
;;   o    browse-at-remote prefix      r  rebase prefix
;;   s    stage prefix                 z  stash prefix
;; Below we fill in the remaining slots with our extra tools.
(map! :leader
      (:prefix-map ("g" . "git")
       ;; ── Inline annotations (blamer) ──────────────────────────────────
       ;; SPC g B  = magit-blame-addition  (line-by-line, enter Magit blame)
       ;; SPC g a  = blamer overlay        (idle, non-intrusive, current line)
       :desc "Toggle inline blame"          "a"  #'blamer-mode
       :desc "Show blame popup"             "A"  #'blamer-show-commit-info

       ;; ── Merge-conflict resolution (smerge) ──────────────────────────
       ;; Capital M to avoid collision with magit's lowercase 'm' merge prefix.
       (:prefix ("M" . "conflict")
        :desc "Next conflict"               "n"  #'smerge-next
        :desc "Prev conflict"               "p"  #'smerge-prev
        :desc "Keep mine (upper)"           "u"  #'smerge-keep-upper
        :desc "Keep theirs (lower)"         "l"  #'smerge-keep-lower
        :desc "Keep base"                   "b"  #'smerge-keep-base
        :desc "Keep current (at point)"     "m"  #'smerge-keep-current
        :desc "Keep all variants"           "a"  #'smerge-keep-all
        :desc "Auto-resolve"                "r"  #'smerge-resolve
        :desc "Open in ediff"               "e"  #'smerge-ediff)

       ;; ── SPC g o: open in browser ─────────────────────────────────────
       ;; Only these: this Doom binds nothing under it (no browse-at-remote).
       ;; One described prefix per key: a second one wipes the first.
       (:prefix ("o" . "open in browser")
        :desc "Copy permalink (hash)"       "l"  #'git-link
        :desc "Copy commit permalink"       "L"  #'git-link-commit)

       ;; ── SPC g l: lists ───────────────────────────────────────────────
       ;; Only these: this Doom binds no forge lists here.
       (:prefix ("l" . "list")
        :desc "Files in repo (git ls)"      "g"  #'consult-ls-git
        :desc "Files in repo (other win)"   "G"  #'consult-ls-git-other-window)

       ;; ── GitHub hub (consult-gh + gh-notify) ─────────────────────────
       ;; Requires: gh auth login
       (:prefix ("h" . "github")
        :desc "Search repos"                "r"  #'consult-gh-search-repos
        :desc "Search issues"               "i"  #'consult-gh-search-issues
        :desc "Search pull requests"        "p"  #'consult-gh-search-prs
        :desc "Search code"                 "c"  #'consult-gh-search-code
        :desc "My issues"                   "I"  #'consult-gh-issue-list
        :desc "My pull requests"            "P"  #'consult-gh-pr-list
        :desc "Notifications"               "n"  #'gh-notify)

       ;; ── GHQ repository management ────────────────────────────────────
       :desc "Jump to repo (ghq)"           "q"  #'consult-ghq-find
       :desc "Grep across repos (ghq)"      "Q"  #'consult-ghq-grep))

(use-package! claude-code
  :defer t                              ; 1.1 s at startup; loads on C-c c
  :init
  (global-set-key (kbd "C-c c") #'claude-code-transient)
  :config
  ;; Fall back to default-directory when not inside a Projectile project.
  (defun +claude-code-run-outside-project-a (orig-fn &rest args)
    "Run ORIG-FN with ARGS in `default-directory' when there is no project."
    (unless (projectile-project-root)
      (setq-local projectile-project-root default-directory))
    (apply orig-fn args))
  (advice-add 'claude-code-run :around #'+claude-code-run-outside-project-a))

;; ── monet — Claude Code IDE protocol bridge ────────────────────────────────
;; Claude Code sees the selection, diagnostics and diff views over a local
;; WebSocket, the protocol of the VS Code / JetBrains extensions.  Sessions
;; attach through lock files lisp/+monet.el writes per project, so any
;; `claude' attaches: in kitty, agent-shell, or claude-code (C-c c).  (A hook
;; on `claude-code-process-environment-functions' lived here: that's
;; stevemolitor/claude-code.el's, but the claude-code installed is
;; yuya373/claude-code-emacs, so it never ran.)
(use-package! monet
  :config
  (monet-mode 1))

;; ── aider.el — aider CLI pair-programming ──────────────────────────────────
;; Model/backend (currently local ollama) is configured once in
;; ~/.aider.conf.yml (home/common.nix), shared between the CLI and this
;; package — no aider-args / API key duplicated here.
(use-package! aider
  :defer t                              ; 0.6 s at startup; loads on C-c a
  :init
  (global-set-key (kbd "C-c a") #'aider-transient-menu)
  (after! magit (aider-magit-setup-transients)))

;; eat — terminal emulator in Eshell.
;; Provided by Nix (emacsPackages.eat); no package! declaration needed.
(after! eat
  (add-hook 'eshell-mode-hook #'eat-eshell-mode)
  (setq eat-term-name "xterm-256color"))

;; ── vterm key lock — zellij Ctrl-g-style raw passthrough toggle ───────────
;; vterm reserves a handful of chords (C-c, C-x, C-g, C-u, C-h, C-l, M-x,
;; M-o, C-v, M-v, C-y — see `vterm-keymap-exceptions') for Emacs instead of
;; forwarding them to the terminal. CLIs with their own handling for those
;; chords (Claude Code's C-c to interrupt, C-g to cancel, …) fight with
;; Doom's global bindings as a result. <f9> locks/unlocks the current vterm
;; buffer, forwarding every reserved chord straight to the terminal while
;; locked.
(after! vterm
  (add-to-list 'vterm-keymap-exceptions "<f9>")

  (define-minor-mode +vterm-lock-mode
    "Forward vterm's reserved Emacs chords straight to the terminal."
    :lighter " Locked"
    :keymap (let ((map (make-sparse-keymap)))
              (dolist (key vterm-keymap-exceptions map)
                (unless (equal key "<f9>")
                  (define-key map (kbd key) #'vterm--self-insert)))))

  (define-key vterm-mode-map (kbd "<f9>") #'+vterm-lock-mode))

;; ── ghostel — libghostty-powered terminal emulator ─────────────────────────
;; Native module (Zig) handles PTY/rendering; downloads its prebuilt binary
;; on first use — no C toolchain needed, unlike vterm above.
(use-package! ghostel
  :bind ("C-x m" . ghostel)
  :config
  (add-to-list 'project-switch-commands '(ghostel-project "Ghostel") t))

(use-package! ghostel-eshell
  :hook (eshell-load . ghostel-eshell-visual-command-mode))

;; Compilations run in ghostel.  The mode loads ghostel's native module
;; (0.5 s at every daemon start), so it turns on at the first compilation
;; instead, and that compilation is passed on through it.
(defun +ghostel-compile-first-a (fn &rest args)
  (advice-remove 'compilation-start #'+ghostel-compile-first-a)
  (if (require 'ghostel-compile nil t)
      (progn (ghostel-compile-global-mode 1)
             (apply #'compilation-start args))
    (apply fn args)))
(advice-add 'compilation-start :around #'+ghostel-compile-first-a)

(use-package! evil-ghostel
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode))

(with-eval-after-load 'eshell
  ;; home/shell/eshell/functions.el, linked here by home/common.nix.
  ;; Use doom-user-dir (always ~/.config/doom/) instead of load! which
  ;; bakes in the byte-compile-time directory (the dotfiles checkout,
  ;; where eshell/ does not exist).
  (load (expand-file-name "eshell/functions" doom-user-dir) nil 'nomessage))

;; ---------------------------------------------------------------------------
;; Language Server (LSP)
;; ---------------------------------------------------------------------------

;; Prose is checked by well-formed (lisp/+well-formed.el), not LanguageTool:
;; eglot-ltex with ltex-ls-plus held 2.8 GB of Java per project, took 30 s to
;; start and made capture buffers wait on it (removed 2026-11-05).
;; ---------------------------------------------------------------------------
;; Translation
;;   SPC l t  → go-translate, quick popup (Google/Bing, no key needed)
;;   SPC l T  → go-translate via DeepL (needs a token, see below)
;;   SPC l w  → leo.dict.leo.org word lookup (fast DE<->EN, no key)
;; ---------------------------------------------------------------------------

(use-package! go-translate
  :defer t
  :init
  (map! :leader
        (:prefix ("l" . "language/translate")
         :desc "Translate (Google/Bing)" "t" #'gt-do-translate
         :desc "Translate (DeepL)"       "T" #'+gt-deepl-translate
         :desc "leo word lookup"         "w" #'leo-translate-word))
  :config
  (setq gt-langs '(en de)
        gt-default-translator
        (gt-translator
         :taker   (gt-taker :langs '(en de) :prompt t)
         :engines (list (gt-google-engine) (gt-bing-engine))
         :render  (gt-buffer-render)))

  ;; DeepL token: $DEEPL_AUTH_KEY, else ~/.authinfo(.gpg) line like
  ;;   machine api-free.deepl.com login apikey password <KEY>
  (setq gt-deepl-token
        (or (getenv "DEEPL_AUTH_KEY")
            (auth-source-pick-first-password :host "api-free.deepl.com")
            (auth-source-pick-first-password :host "api.deepl.com")))

  (defun +gt-deepl-translate ()
    "Translate the region/word/buffer with DeepL."
    (interactive)
    (unless gt-deepl-token
      (user-error "No DeepL token — set $DEEPL_AUTH_KEY or add api-free.deepl.com to ~/.authinfo"))
    (gt-start
     (gt-translator
      :taker   (gt-taker :langs '(en de) :prompt t)
      :engines (gt-deepl-engine :key gt-deepl-token)
      :render  (gt-buffer-render)))))

;; leo ends with `switch-to-buffer-other-window', which falls back to a new frame
;; when the selected window can't be split (popup, capture frame); Hyprland then
;; tiles that frame.  A popup rule keeps *leo* in a bottom window of this frame.
(set-popup-rule! "^\\*leo\\*$" :side 'bottom :size 0.4 :select t :quit t)

;; ---------------------------------------------------------------------------
;; Universal app launcher (local lisp file)
;; ---------------------------------------------------------------------------

(load! "lisp/app-launcher")

(after! doom-modeline
  (setq doom-modeline-window-number t))

;; Turm reports through flymake (the :lang turm module); flycheck there only
;; doubled the work per change (noticed by the Turm session while timing input lag).
(after! flycheck
  (setq flycheck-global-modes '(not turm-mode)))

;; ---------------------------------------------------------------------------
;; Private config path override
;; SPC f p opens the dotfiles source instead of the read-only Nix store symlink.
;; ~/.config/doom/ is managed by home-manager; edits belong in ~/dotfiles/home/doom/.

;; ---------------------------------------------------------------------------
;; Turm
;; ---------------------------------------------------------------------------

(after! turm-mode
  ;; Your pick (2026-11-04): the Oct 28 store builds lacked `tx docs'
  ;; (turm-docs-export failed) and `occurrences --types' (variable types,
  ;; ElDoc types, case split).  These are newer, not Nix-built: inari's tx of
  ;; Oct 30 and the Turm-book-rolling cargo build.
  (setq turm-tx-program (expand-file-name "~/dev/turm-emacs-bin/inari/tx")
        turm-program (expand-file-name "~/dev/Turm-book-rolling/target/release/turm")
        turm-tree-sitter-directory (expand-file-name "~/dev/turm-emacs-bin/tree-sitter/lib/")))

;; ---------------------------------------------------------------------------
;; Modular configuration — load lisp/ modules
;; ---------------------------------------------------------------------------
;; Each module is self-contained with its own use-package! declarations,
;; keybindings, and transient menus.  Evaluate this buffer to load them.
;; Modules are loaded in dependency order.

(load! "lisp/+perf")        ;; measured fixes: remote /nix/store freeze (TRAMP+projectile)
(load! "lisp/+kill-ring")   ;; M-y: when each copy was made; one copy of each
(load! "lisp/+usage")       ;; local command/key counts → M-x +usage/report, /suggest
(load! "lisp/+usage-flows") ;; ...and their order: flows → M-x +usage/flows
(load! "lisp/+usage-beyond") ;; ...and outside Emacs: shell, desktop, browser, AI → M-x +usage/beyond
(autoload (quote +usage/analytics) (expand-file-name "lisp/+usage-analytics" doom-user-dir) nil t) ;; the counts and flows as charts
;; Counting is on: the evidence for keybinding and workflow decisions (local only).
(+usage-mode 1)
(load! "lisp/+lsp-fallback") ;; missing LSP server → quiet fallback, not errors
(load! "lisp/+monet")       ;; Claude Code in any terminal attaches to this Emacs (token-checked)
(load! "lisp/+fonts")       ;; Font config, ligatures, face tuning
(load! "lisp/+themes")      ;; one theme at a time: load-theme disables the others
(load! "lisp/+tramp")       ;; TRAMP performance, eglot guard, remote tools
(load! "lisp/+nix")         ;; NixOS integration, nixd, flake ops
(load! "lisp/+org-power")   ;; org-roam, super-agenda, org-ql, org-modern
(load! "lisp/+prose")       ;; Writing mode, jinx, text stats, readability
(load! "lisp/+well-formed") ;; well-formed: the writing assistant (rules, not LanguageTool)
(load! "lisp/+dtt")         ;; Dependently typed language enhancements
;; familiar (AI woven into magit, flycheck, smerge, embark): the module
;; :tools familiar (modules/tools/familiar/), the package in lisp/familiar/.
(load! "lisp/+agent")       ;; AI agent integration, gptel, transient
(load! "lisp/+agent-notify") ;; agent-shell: sticky desktop notifications when it needs you
(load! "lisp/+agent-procs")  ;; agent-shell: the shells sessions are running (SPC A B)
(load! "lisp/+agent-rate")   ;; agent-shell: the prompt rated while you write it
(load! "lisp/+brave-search") ;; Brave Web Search API
(load! "lisp/+persist")     ;; Persistent scratch/new buffers (Sublime-like)
(load! "lisp/+nav")         ;; Navigation, discovery, help, pulsar
(load! "lisp/+dashboard")   ;; Dashboard hub, system overview
(load! "lisp/+daemon")      ;; SPC q R: doom sync, restart daemon, restore session
(load! "lisp/+vellumory")   ;; SPC m F: capture Vellumory review feedback
(load! "lisp/+workflow")    ;; SPC p h/u/P/G: history runs, peer pull, git-closure
(load! "lisp/+tldr")        ;; SPC h X: which -a + tldr examples + man, one buffer
(load! "lisp/+proced")      ;; SPC o k: ps aux | rg, kill N, as live proced
(load! "lisp/+screenshot")   ;; M-Y insert a screenshot, SPC o S browse them
(load! "lisp/+firefox")      ;; SPC o w: Firefox's tabs, bookmarks, history
(load! "lisp/+format")       ;; SPC c f: Org tidy (C-u canonical), eglot, indent
(load! "lisp/+org-archive")  ;; finished tasks older than 30 days → ~/vault/archive.org (M-x +org/archive-old)
(load! "lisp/+org-lint")     ;; Org style rules (markdownlint-like) in org-lint and flycheck
(load! "lisp/+diagnostics")  ;; flycheck messages at point in a child frame that fits
(load! "lisp/+transient")   ;; SPC ' reopens the last minibuffer or transient menu
(load! "lisp/+org-links")   ;; Org links show what they point to (icons, broken ones struck)
(load! "lisp/+lua")         ;; Lua for hyprland.lua: Hyprland API in LuaLS, selene, stylua, eval in Hyprland
(load! "lisp/+messages")    ;; *Messages* with times, colors, rendered markup, buttons
(load! "lisp/+org-roam")    ;; Org-roam: make notes of files, one menu (SPC n r m), a tour
(load! "lisp/+org-graph")   ;; the vault as a graph, in Emacs (SPC n r g)
(load! "lisp/+org-vault")   ;; peek, links panel, tags, properties, unique note, audio (SPC n r)
(load! "lisp/+org-canvas")  ;; canvas: cards on a board, kept as an Org file (SPC n r C)
(load! "lisp/+org-subtree-edit") ;; C-c ' on a heading: the subtree in its own buffer
(load! "lisp/+systemd")     ;; systemd units, timers and the journal, proced-style (SPC o s, SPC o j)
(load! "lisp/+attention")   ;; SPC h !: measure lag or slowness, a dedicated agent fixes it
(load! "lisp/+watch")      ;; errors in the background: said once, caught with a backtrace, SPC h ! e
(load! "lisp/+info")        ;; Info: readable, highlighted, remembers where you were; own manuals in C-h i
(load! "lisp/+hyprland")    ;; Hyprland windows, binds, workspaces, monitors (SPC o h)
(load! "lisp/+desktop")     ;; SPC o y: network, Bluetooth, audio, disks, NixOS generations, power
(load! "lisp/+system")      ;; SPC o y: containers, ports, USB/PCI, temperatures, modules, users, machine
(load! "lisp/+gh-fs")       ;; /github/OWNER/REPO[@REF]/…: GitHub as a read-only file system
(load! "lisp/+wait")        ;; blocked on TRAMP/GitHub/a download: the echo area says on what, and C-g
(load! "lisp/+kitty")       ;; kitty terminals: go to, send to, run in, read (SPC o K)
(load! "lisp/+mindreader")  ;; M-#: what you'd do next here, and the flows you repeat
(load! "lisp/+gh-browse")   ;; SPC o G: GitHub menu: browse, dashboard, search, profiles, clone, report
(load! "lisp/+gh-cli")      ;; SPC o G x every gh command; write issues/PRs/gists; Actions; code grep
(load! "lisp/+merge")       ;; your unsaved edits + changes on disk: three-way merge, no "overwrite?" (SPC f M)
(load! "lisp/+atuin")       ;; Atuin history: SPC s h (consult), M-r in M-!/compile/eshell; Emacs runs recorded
(load! "lisp/+atuin-ai")    ;; SPC !: Atuin AI (zsh's ?) from Emacs; run here, in a terminal or in the background
(load! "lisp/+org-babel")   ;; Babel results that end in a blank line come back (Org bug, report drafted)
(load! "lisp/+hunks")       ;; SPC g H: this change: diff, stage, unstage, revert, commit just it, history; fringe clicks
(load! "lisp/+dired")       ;; dired/dirvish: how long ago (2h 13min ago) next to the exact time
(load! "lisp/+neomacs")     ;; under neomacs: zoom by face height (its x-list-fonts is a stub)
(load! "lisp/+org-slash")    ;; /table5x2, /code, /todo ... in Org (Notion-like)
(load! "lisp/+org-cheatsheet") ;; SPC m ?: Org by example, from the manual
(load! "lisp/+org-ai-capture") ;; SPC m C: write headings, AI files them where they belong
(load! "lisp/+suggest")      ;; ghost-text suggestions in code (minuet, Claude): TAB takes them
(load! "lisp/+zoxide")       ;; SPC f z: zoxide ranking in Emacs; Emacs visits feed it
(load! "lisp/+tailscale")    ;; SPC o n: tailnet peers, settings transient, tailscaled log
(load! "lisp/+pide")         ;; SPC t P: Isabelle/PIDE-style panels (Output, Problems, Outline)
(load! "lisp/+vocab")        ;; leo lookups → org-fc cards; SPC l r review, SPC l v file
(load! "lisp/+docs")         ;; SPC h /: every own command; learning path, Info manual
(load! "lisp/+discover")     ;; C-ß: one place to start looking (keys, commands, manuals, your words)
(load! "lisp/+completion")   ;; C-SPC: completion sources by context (links, tags, words, code)
(load! "lisp/+edit")       ;; v grows the selection, SPC c ~ cases, C-c ' comments apart, tree-sitter text objects
(load! "lisp/+casual")     ;; SPC m m: the mode's Casual menu (dired, Info, agenda, help …); C-o in calc, isearch
(load! "lisp/+where")      ;; where you are in the header line: project › file › function or Org heading (SPC t h)
(load! "lisp/+asked")      ;; from your questions to the assistant: AI tidy, a tag out everywhere, save into the vault, key notation
(load! "lisp/+orgify")     ;; SPC P O: AI converts prose to structured Org (headings, lists, code blocks)

;; ---------------------------------------------------------------------------
;; E-Mail — mu4e + Fastmail
;; ---------------------------------------------------------------------------

(after! mu4e
  (setq mu4e-get-mail-command "mbsync fastmail"
        mu4e-update-interval 300             ; 5 min
        mu4e-maildir "~/Mail/fastmail"
        mu4e-sent-folder "/Sent"
        mu4e-drafts-folder "/Drafts"
        mu4e-trash-folder "/Trash"
        mu4e-refile-folder "/Archive"
        mu4e-compose-signature "Wolfhard"
        mu4e-change-filenames-when-moving t   ; mbsync needs this
        mu4e-headers-auto-update t
        ;; All addresses on this Fastmail account (aliases share one mailbox)
        mu4e-personal-addresses '("mail@wolfhard.net"
                                  "wolfhard@fastmail.com"
                                  "mail@wolfhard.dev"
                                  "mail@wolfhard.tech")
        ;; Default compose address
        mu4e-compose-reply-to-address "mail@wolfhard.net"
        ;; Columns: date, flags, from (or to for sent), recipient address, subject
        mu4e-headers-fields '((:human-date . 12)
                              (:flags . 6)
                              (:from-or-to . 22)
                              (:mailing-list . 10)
                              (:subject . nil))
        ;; Show sender email not just name
        mu4e-headers-show-email-addresses t
        ;; HTML rendering via shr (Emacs built-in)
        mu4e-view-show-images t
        mu4e-view-prefer-html t)
  ;; SMTP: smtpmail uses auth-source (reads ~/.authinfo automatically).
  ;; No msmtp needed — smtpmail talks SMTP directly.
  (setq send-mail-function #'smtpmail-send-it
        message-send-mail-function #'smtpmail-send-it
        smtpmail-smtp-server "smtp.fastmail.com"
        smtpmail-smtp-service 465
        smtpmail-stream-type 'ssl
        smtpmail-smtp-user "wolfhard@fastmail.com")
  ;; New mail: a desktop notification.  No unread count in the mode line
  ;; (mu4e-modeline-mode): 15k unread is noise there.
  (setq mu4e-notification-support t)
  (setq mu4e-modeline-support nil)   ; else mu4e turns it on at every start
  (mu4e-modeline-mode -1))

;; Fetch in the background: mu4e only syncs (mu4e-update-interval) while it
;; runs, and it ran only once opened.  The main daemon starts it hidden a
;; minute after it is idle; SPC o m opens the view as before.
(when (eq (daemonp) t)
  (run-with-idle-timer
   60 nil (lambda ()
            (when (require 'mu4e nil t)
              (condition-case err (mu4e t)
                (error (message "mu4e not started in the background: %s"
                                (error-message-string err))))))))

;; ---------------------------------------------------------------------------
;; RSS — elfeed + Inoreader OPML
;; ---------------------------------------------------------------------------

;; Feeds: Doom's :app rss module uses elfeed-org — feeds in elfeed.org
;; (converted from Inoreader + PocketCasts OPML exports, 115 feeds).
;; SPC o R opens elfeed.  Tags: :podcast: for audio feeds.

;; ---------------------------------------------------------------------------
;; Keymap summary — top-level SPC bindings added by modules
;; ---------------------------------------------------------------------------
;;
;;  M-ß      Ask the model (familiar-ask, with @context); also SPC o l ?
;;  SPC z    familiar menu (also SPC o l z)
;;  SPC '    Resume the last session
;;  SPC A    AI agent transient menu (agent-shell)
;;  SPC D    DTT (proof assistants) menu
;;  SPC F    Font tools (ligature showcase, font info)
;;  SPC H    Feature hub (master transient — start here!)
;;  SPC I    System overview
;;  SPC N    NixOS operations
;;  SPC P    Prose writing tools + thesaurus
;;  SPC R    Remote / TRAMP tools
;;  SPC ?    Help & discovery transient
;;  SPC ,    Buffer operations transient
;;  SPC s b  Brave web search
;;  SPC n r  Org-roam prefix
;;  SPC n v  Org-ql views
;;  SPC n q  Org-ql search
