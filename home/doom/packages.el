;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; Several third-party packages below (claude-code, ollama-buddy, ...) call
;; transient-define-prefix at their top level to define a menu. transient is
;; a macro, so straight's normal dependency handling — loading a dependency's
;; *autoloads* before building a dependent package — isn't enough to make it
;; visible; autoloads only provide lazy function stubs, not macros. Without
;; the real feature loaded, `doom sync`'s autoload generator doesn't
;; recognize transient-define-prefix and inlines the raw form into the
;; dependent package's *-autoloads.el, which then fails to load with
;; "Symbol's function definition is void: transient-define-prefix". `:tools
;; magit` already builds transient earlier in this same sync, so a plain
;; `require' here (not just `package!', which only registers/builds) is
;; enough to make the macro available for everything built after this line.
(require 'transient)

;; ---------------------------------------------------------------------------
;; UI / Editor
;; ---------------------------------------------------------------------------

(package! rainbow-delimiters)

;; :editor word-wrap's language-aware indent needs dtrt-indent's mode table,
;; but only :editor whitespace +guess installs it.  Without it word-wrap
;; tried (require 'dtrt-indent nil t) in every text buffer: a failing search
;; of ~400 load-path dirs, 46 ms each time.  The library only; no guessing.
;; Same pin as Doom's whitespace module.
(package! dtrt-indent :pin "8402da6bcc288709366e0b589fa79e744e877788")

;; ---------------------------------------------------------------------------
;; Save the state of the folding in org-mode
;; ---------------------------------------------------------------------------

(package! savefold)

;; ---------------------------------------------------------------------------
;; Kill ring
;; ---------------------------------------------------------------------------

(package! kill-file-path)
;; (package! clipetty)
;; (package! clipmon)

;; Spookfox: Emacs <-> Firefox bridge (fuzzy tab switching via Vertico).
;; Also requires the browser extension:
;;   https://github.com/bitspook/spookfox/releases  (.xpi)
(package! spookfox
  :recipe (:host github :repo "bitspook/spookfox"
           :files ("lisp/*.el")))

;; ---------------------------------------------------------------------------
;; AI / LLM
;; ---------------------------------------------------------------------------

(package! claude-code)
(package! chatgpt-shell)
(package! codex-cli)         ;; OpenAI Codex CLI
(package! ollama-buddy)
(package! copilot)
(package! agent-shell)
(package! agent-recall)              ;; Search/browse agent-shell transcripts
(package! agent-shell-attention)     ;; Modeline attention tracker
(package! agent-shell-math-renderer) ;; LaTeX math rendering in agent-shell
(package! ob-agent-shell)            ;; Org-babel backend for agent-shell
(package! aider)             ;; aider.el — CLI pair-programming, drives `aider` on PATH
(package! ai-code)           ;; Unified interface for AI coding backends (Codex, Claude Code, etc.)

;; MCP (Model Context Protocol) tooling
;; mcp and mcp-server-lib: in modules/tools/familiar/packages.el (familiar uses them).
(package! org-mcp)
(package! elisp-dev-mcp)

;; ---------------------------------------------------------------------------
;; Git / Version control
;; ---------------------------------------------------------------------------

(package! difftastic)          ;; structural, syntax-aware diffs (via difft binary)
(package! blamer)              ;; GitLens-style inline blame overlay
(package! git-link)            ;; stable commit-hash permalink URLs
(package! github-browse-file)  ;; open file on GitHub in browser
(package! git-undo)            ;; undo git operations
(package! embark-vc)           ;; embark actions for VC / Magit candidates
(package! gh)                  ;; GitHub API client (Elisp)
(package! gh-notify)           ;; GitHub notifications in Emacs
(package! my-repo-pins)        ;; pin / bookmark repositories
(package! consult-ghq)         ;; consult source for GHQ-managed repos
(package! consult-ls-git)      ;; consult source for tracked files & commits
(package! consult-gh)          ;; interactive GitHub CLI interface (uses gh binary)

;; Less commonly used git tools — enable as needed:
;; (package! github-explorer)
;; (package! git-walktree)
;; (package! gited)
;; (package! git-wip-timemachine)
;; (package! dashboard-project-status)
;; (package! git-lens)

;; ---------------------------------------------------------------------------
;; Terminal
;; ---------------------------------------------------------------------------

;; eat is provided via Nix (emacsPackages.eat) — do not manage via straight.el,
;; it causes broken byte-compilation in the NixOS sandbox.
;; (package! eat :recipe (:host codeberg :repo "akib/emacs-eat"))

(package! multi-vterm
  :recipe (:host github :repo "suonlight/multi-vterm"))

;; ghostel: now provided via Doom's :term ghostel module (init.el).
;; evil-ghostel still needed as explicit package.
(package! evil-ghostel)      ;; evil-mode keybindings for ghostel buffers

;; ---------------------------------------------------------------------------
;; Reading
;; ---------------------------------------------------------------------------

(package! nov)                 ;; epub reader

;; ---------------------------------------------------------------------------
;; Misc utilities
;; ---------------------------------------------------------------------------

(package! leo)                 ;; dict.leo.org translation (word lookup, DE<->EN)
;; Spaced repetition on plain Org headings; leo lookups become cards (+vocab.el).
;; The awk scripts find due cards fast, so they ship with the package.
(package! org-fc :recipe (:host github :repo "l3kn/org-fc" :files (:defaults "awk")))
;; gt: multi-engine translation incl. DeepL. Explicit recipe — the bare name
;; isn't in Doom's straight recipe repos (doom sync: "Could not find package").
(package! go-translate
  :recipe (:host github :repo "lorniu/go-translate"))
(package! frameshot)           ;; screenshot tool
(package! monet
  :recipe (:host github :repo "stevemolitor/monet"))

;; ---------------------------------------------------------------------------
;; Elisp linting / development
;; ---------------------------------------------------------------------------

(package! elisp-autofmt)
(package! package-lint)
(package! elsa)

;; ---------------------------------------------------------------------------
;; Language Server (LSP)
;; ---------------------------------------------------------------------------


;; ---------------------------------------------------------------------------
;; Org — knowledge management, agenda, visual polish
;; ---------------------------------------------------------------------------

(package! org-roam)            ;; Zettelkasten: bidirectional links, knowledge graph
(package! consult-org-roam)    ;; Vertico integration for org-roam
(package! org-super-agenda)    ;; Group/filter org-agenda into readable sections
(package! org-ql)              ;; SQL-like query language for org
(package! org-modern)          ;; Modern visual styling (bullets, tables, tags)
(package! org-appear)          ;; Auto-reveal markup at point (links, emphasis)
(package! org-transclusion)    ;; Live embed content from other org files
(package! org-noter)           ;; Synchronized PDF/document annotation
(package! org-download)        ;; Paste/drag images into org
(package! citar)               ;; Citation management with org integration
(package! citar-org-roam)      ;; Bridge citar + org-roam bibliographic notes

;; ---------------------------------------------------------------------------
;; Writing / prose
;; ---------------------------------------------------------------------------

(package! jinx)                ;; Enchant-based spellchecker (faster than flyspell)
(package! autocorrect         ;; learns from jinx corrections, then fixes them as you type (tecosaur)
  :recipe (:host nil :repo "https://code.tecosaur.net/tec/autocorrect.git")
  :pin "37e25a9534af2739ec06ed695a29728d098938d0")
(package! casual                ;; context-sensitive transient menus; Org: SPC m m (+org-power.el)
  :pin "60259e256e34d4f6ae64ef950c740cacbe8b4d37")
(package! separedit)            ;; a comment or string in its own buffer, in its mode (lisp/+edit.el)
(package! expreg)               ;; grow the selection by syntax (tree-sitter where there is one; +edit.el)
(package! evil-textobj-tree-sitter) ;; text objects from tree-sitter: functions, classes, arguments (+edit.el)
(package! minuet               ;; Copilot-like ghost-text suggestions from Claude (+suggest.el)
  :recipe (:host github :repo "milanglacier/minuet-ai.el")
  :pin "bf64c15790a71afd5dab13e08a201ad6c4526361")
(package! mixed-pitch)         ;; Variable-pitch in prose, fixed-pitch in code
(package! svg-tag-mode)        ;; Replace text tags with SVG badges
(package! typst-ts-mode)       ;; Tree-sitter mode for typst
(package! powerthesaurus)       ;; Thesaurus via powerthesaurus.org

;; ---------------------------------------------------------------------------
;; AI / LLM — extensions
;; ---------------------------------------------------------------------------

(package! gptel)               ;; LLM client in any buffer (Claude, GPT, Ollama)
(package! ob-lean              ;; Org-babel for Lean 4 code blocks
  :recipe (:host github :repo "0xAX/ob-lean"))

;; ---------------------------------------------------------------------------
;; Completion / UI
;; ---------------------------------------------------------------------------

(package! nerd-icons-corfu)    ;; Icons in corfu completion popup
(package! pulsar)              ;; Pulse current line after big motions
(package! sideline)            ;; Show info in sideline (diagnostics, blame, etc.)
(package! sideline-flycheck)   ;; Flycheck diagnostics in sideline (:checkers syntax uses flycheck)

;; ---------------------------------------------------------------------------
;; Nix / system
;; ---------------------------------------------------------------------------


;; ---------------------------------------------------------------------------
;; Navigation / discovery
;; ---------------------------------------------------------------------------

(package! elisp-demos)         ;; Inject usage examples into *help* buffers

;; Tables that scroll sideways inside a wrapped buffer (lisp/+prose.el, reading mode)
(package! phscroll
  :recipe (:host github :repo "misohena/phscroll")
  :pin "bf7d159f9ecfdbcbdfb8ba1b6a54563ecf7b88df") ; master, 2026-10-19

;; ---------------------------------------------------------------------------
;; Disabled / under evaluation
;; ---------------------------------------------------------------------------

;; (package! kdeconnect)        ;; KDE Connect — not needed in EXWM sessions
;; (package! magithub)          ;; superseded by forge


;; ---------------------------------------------------------------------------
;; Vellumory, the PDF reader (:tools vellumory, home/vellumory.nix)
;; ---------------------------------------------------------------------------

;; The module's own recipe tracks GitHub main; pin it to the release the flake
;; builds the worker from (flake.nix: github:cypl0x/vellumory/fd9caf3).
(package! vellumory
  :recipe (:host github :repo "cypl0x/vellumory" :files ("lisp/*.el"))
  :pin "fd9caf3c5ea2865d509b13abb2bea38ed50dfbbc") ; main, 2026-12-24 (7 past v0.1.6: Lean 4.37.1, e I interleave, DjVu text, cache budgets)
