# Makefile for NixOS configuration management

# Variables
NIXOS_REBUILD ?= nixos-rebuild
NIX ?= nix
# Extra flake flags after the subcommand (CI: --override-input for private inputs)
NIX_FLAGS ?=
FLAKE ?= .
ARGS ?= # Extra arguments for nixos-rebuild (e.g. --verbose)

# Colors for help output
GREEN  := \033[32m
YELLOW := \033[33m
WHITE  := \033[37m
RESET  := \033[0m

# Detect hostname to select the correct configuration
DETECTED_HOST := $(shell hostname)
# Default to detected hostname; override with HOST=... when needed.
HOST ?= $(DETECTED_HOST)

.PHONY: all
all: help

# ============================================================================
# Core Actions
# ============================================================================

.PHONY: switch
switch: ## Apply configuration and switch (nixos-rebuild switch)
	@echo "${GREEN}Switching system to configuration: ${YELLOW}$(HOST)${RESET}"
	sudo $(NIXOS_REBUILD) switch --flake $(FLAKE)#$(HOST) $(ARGS)

.PHONY: test
test: ## Test configuration without switching boot default (nixos-rebuild test)
	@echo "${GREEN}Testing configuration: ${YELLOW}$(HOST)${RESET}"
	sudo $(NIXOS_REBUILD) test --flake $(FLAKE)#$(HOST) $(ARGS)

.PHONY: boot
boot: ## Apply configuration on next boot (nixos-rebuild boot)
	@echo "${GREEN}Building boot configuration: ${YELLOW}$(HOST)${RESET}"
	sudo $(NIXOS_REBUILD) boot --flake $(FLAKE)#$(HOST) $(ARGS)

.PHONY: build
build: ## Build configuration only, no activation (nixos-rebuild build)
	@echo "${GREEN}Building configuration: ${YELLOW}$(HOST)${RESET}"
	$(NIXOS_REBUILD) build --flake $(FLAKE)#$(HOST) $(ARGS)

.PHONY: dry-run
dry-run: ## Show what would happen (nixos-rebuild dry-build)
	@echo "${GREEN}Dry run build: ${YELLOW}$(HOST)${RESET}"
	$(NIXOS_REBUILD) dry-build --flake $(FLAKE)#$(HOST) $(ARGS)

# ============================================================================
# Emacs
# ============================================================================

.PHONY: emacs-check
emacs-check: ## Lint (warnings are errors) and test home/doom/lisp, no Doom needed
	home/doom/test/run.sh

# ============================================================================
# What CI checks, here
# ============================================================================

# Every CI failure so far came from one of these three (formatting and flake
# checks, the Emacs suite, familiar's MELPA checks), never from the host
# builds.  .githooks/pre-push runs this before a push leaves the machine.
.PHONY: ci
ci: ## Run what CI checks (flake checks incl. formatting, Emacs tests, familiar)
	@echo "${GREEN}[1/3] flake checks (formatting, statix, deadnix, shellcheck, markdownlint, elisp)...${RESET}"
	$(NIX) flake check $(NIX_FLAGS)
	@echo "${GREEN}[2/3] Emacs lint and tests...${RESET}"
	home/doom/test/run.sh >/tmp/dotfiles-ci-emacs.log 2>&1 || { tail -40 /tmp/dotfiles-ci-emacs.log; exit 1; }
	@grep -E '^(lint:|Ran )' /tmp/dotfiles-ci-emacs.log
	@# Again with CI's own Emacs, which is older than the daily one.
	@if emacs=$$(home/doom/test/ci-emacs.sh 2>/dev/null); then \
	  echo "${GREEN}      ... and with CI's Emacs...${RESET}"; \
	  EMACS=$$emacs home/doom/test/run.sh >/tmp/dotfiles-ci-emacs-old.log 2>&1 || { tail -40 /tmp/dotfiles-ci-emacs-old.log; exit 1; }; \
	  grep -E '^(lint:|Ran )' /tmp/dotfiles-ci-emacs-old.log; \
	else \
	  echo "${YELLOW}      CI's Emacs is not in the store, not tested with it (home/doom/test/ci-emacs.sh --fetch)${RESET}"; \
	fi
	@echo "${GREEN}[3/3] familiar: package-lint, checkdoc, compile, tests...${RESET}"
	$(MAKE) -C home/doom/lisp/familiar melpa test >/tmp/dotfiles-ci-familiar.log 2>&1 || { tail -40 /tmp/dotfiles-ci-familiar.log; exit 1; }
	@grep -E '^Ran ' /tmp/dotfiles-ci-familiar.log || true
	@echo "${GREEN}ci: all green${RESET}"

# ============================================================================
# Maintenance
# ============================================================================

.PHONY: update
update: ## Update flake inputs (nix flake update)
	@echo "${GREEN}Updating flake inputs...${RESET}"
	$(NIX) flake update

.PHONY: upgrade
upgrade: update switch ## Update inputs and switch to new configuration
	@echo "${GREEN}System upgraded.${RESET}"

.PHONY: history
history: ## Show NixOS generation history
	nix-env --list-generations --profile /nix/var/nix/profiles/system

.PHONY: gc
gc: ## Garbage collect old generations (older than 7d)
	@echo "${GREEN}Collecting garbage (older than 7d)...${RESET}"
	sudo nix-collect-garbage --delete-older-than 7d

.PHONY: clean
clean: ## Hard cleanup: GC + store optimization
	@echo "${GREEN}Deep cleaning...${RESET}"
	sudo nix-collect-garbage -d
	@echo "${GREEN}Optimizing store...${RESET}"
	sudo nix-store --optimize

# ============================================================================
# Flake Tools
# ============================================================================

.PHONY: check
check: ## Check flake for errors
	@echo "${GREEN}Checking flake...${RESET}"
	$(NIX) flake check $(NIX_FLAGS)

.PHONY: show
show: ## Show flake outputs
	$(NIX) flake show

.PHONY: fmt
fmt: ## Format all files with treefmt
	@echo "${GREEN}Formatting all files with treefmt...${RESET}"
	$(NIX) fmt $(NIX_FLAGS)

.PHONY: fmt-check
fmt-check: ## Check if all files are formatted with treefmt
	@echo "${GREEN}Checking file formatting with treefmt...${RESET}"
	$(NIX) fmt $(NIX_FLAGS) -- --fail-on-change

.PHONY: fmt-nix
fmt-nix: ## Format only Nix files with alejandra
	@echo "${GREEN}Formatting Nix files with alejandra...${RESET}"
	fd -e nix -x alejandra {}

# ============================================================================
# Linting & Quality Checks
# ============================================================================

.PHONY: lint
lint: lint-statix lint-deadnix lint-shellcheck lint-elisp lint-elisp-no-anon lint-markdown ## Run all linting checks (statix + deadnix + shellcheck + elisp + markdown)

.PHONY: lint-statix
lint-statix: ## Check for anti-patterns with statix
	@echo "${GREEN}Running statix linter...${RESET}"
	statix check .

.PHONY: lint-deadnix
lint-deadnix: ## Check for unused code with deadnix
	@echo "${GREEN}Running deadnix linter...${RESET}"
	deadnix --fail .

.PHONY: lint-shellcheck
lint-shellcheck: ## Check shell scripts with shellcheck
	@echo "${GREEN}Running shellcheck linter...${RESET}"
	fd -e sh --exclude 'home/shell/zsh/completions.sh' -x shellcheck {}

.PHONY: lint-elisp
lint-elisp: ## Lint Emacs Lisp files (parens check)
	@echo "${GREEN}Running Emacs Lisp lint...${RESET}"
	./home/bin/elisp-qa lint

.PHONY: lint-elisp-no-anon
lint-elisp-no-anon: ## Lint Emacs Lisp files for anonymous lambdas in sensitive forms
	@echo "${GREEN}Running Emacs Lisp anonymous-lambda lint...${RESET}"
	./home/bin/elisp-qa lint-no-anon

.PHONY: lint-elisp-no-anon-strict
lint-elisp-no-anon-strict: ## Lint Emacs Lisp anonymous lambdas (strict: includes keybindings)
	@echo "${GREEN}Running strict Emacs Lisp anonymous-lambda lint...${RESET}"
	./home/bin/elisp-qa lint-no-anon-strict

.PHONY: lint-markdown
lint-markdown: ## Check markdown files with markdownlint
	@echo "${GREEN}Running markdownlint...${RESET}"
	fd -e md --exclude vendor -x markdownlint {}

.PHONY: elisp-format
elisp-format: ## Format Emacs Lisp files
	@echo "${GREEN}Formatting Emacs Lisp files...${RESET}"
	./home/bin/elisp-qa format

.PHONY: elisp-format-check
elisp-format-check: ## Check Emacs Lisp formatting
	@echo "${GREEN}Checking Emacs Lisp formatting...${RESET}"
	./home/bin/elisp-qa format-check

.PHONY: lint-fix
lint-fix: ## Auto-fix issues where possible
	@echo "${GREEN}Auto-fixing with statix...${RESET}"
	statix fix .
	@echo "${GREEN}Formatting with alejandra...${RESET}"
	$(NIX) fmt $(NIX_FLAGS)

.PHONY: qa
qa: fmt-check lint ## Run all quality assurance checks (format + lint)
	@echo "${GREEN}All QA checks passed!${RESET}"

# ============================================================================
# Development
# ============================================================================

.PHONY: vm
vm: ## Build and run a VM of the configuration
	@echo "${GREEN}Building VM for ${YELLOW}$(HOST)${RESET}"
	$(NIXOS_REBUILD) build-vm --flake $(FLAKE)#$(HOST)
	@echo "${GREEN}VM built. Run: ${YELLOW}./result/bin/run-$(HOST)-vm${RESET}"

.PHONY: repl
repl: ## Start Nix REPL with flake context
	$(NIX) repl --file flake.nix

.PHONY: debug
debug: ## Show detected make variables
	@echo "${YELLOW}Detected Host:${RESET} $(DETECTED_HOST)"
	@echo "${YELLOW}Target Host:${RESET}   $(HOST)"
	@echo "${YELLOW}Flake Path:${RESET}    $(FLAKE)"


# ============================================================================
# Deploy
# ============================================================================

.PHONY: deploy-inari
deploy-inari:
	nixos-rebuild switch --flake .#inari --target-host root@65.109.108.233 --use-remote-sudo


# ============================================================================
# Help
# ============================================================================

.PHONY: help
help: ## Show this help message
	@echo "Usage: make [target] [HOST=hostname]"
	@echo ""
	@echo "Targets:"
	@grep -E '^[a-zA-Z_-]+:.*?## .*$$' $(MAKEFILE_LIST) | sort | awk 'BEGIN {FS = ":.*?## "}; {printf "  %-20s %s\n", $$1, $$2}'
