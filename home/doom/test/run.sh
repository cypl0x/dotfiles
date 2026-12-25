#!/usr/bin/env bash
# Batch tests and lint for home/doom/lisp, Doom not required.
#   run.sh          lint (byte-compile, warnings are errors) + ERT
#   run.sh test     ERT only
#   run.sh lint     lint only
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
lisp=$here/../lisp
emacs=${EMACS:-emacs}
# Modules that stand on their own under the shims; the rest need Doom loaded.
standalone=(+analytics.el +agent-replay.el +datapass-traffic.el +agent-procs.el +agent-rate.el +firefox.el +kill-ring.el +desktop.el +system.el +hyprland.el +info.el +attention.el +systemd.el +org-subtree-edit.el +org-roam.el +messages.el +lua.el +org-links.el +transient.el +diagnostics.el +daemon.el +vellumory.el +workflow.el +tldr.el +proced.el +perf.el +usage.el +usage-flows.el +themes.el +org-graph.el +org-vault.el +org-canvas.el +lsp-fallback.el +monet.el +persist.el +screenshot.el +format.el +vocab.el +docs.el +discover.el +edit.el +watch.el +casual.el +where.el +asked.el +completion.el +org-lint.el +org-slash.el +org-cheatsheet.el +org-ai-capture.el +zoxide.el +tailscale.el +pide.el +gh-fs.el +wait.el +gh-browse.el +gh-cli.el +merge.el +atuin.el +atuin-ai.el +org-babel.el +hunks.el +dired.el +neomacs.el +kitty.el +mindreader.el +usage-beyond.el +usage-analytics.el +prompt-analytics.el +prompt-analytics-agents.el +org-archive.el +claude-md-data.el +claude-md.el +analytics-ask.el +analytics-export.el +translate.el +http-leftovers.el +popup-return.el +perf-analytics.el familiar/familiar.el familiar/familiar-mcp.el familiar/familiar-ask.el familiar/familiar-mcp-client.el familiar/familiar-mcp-http.el familiar/familiar-openai.el familiar/familiar-atuin.el familiar/familiar-history.el familiar/familiar-acp.el familiar/familiar-a2a.el familiar/familiar-rate.el familiar/familiar-prompts.el familiar/familiar-complete.el familiar/familiar-footprint.el familiar/familiar-analytics.el familiar/familiar-peers.el familiar/familiar-mcp-sampling.el well-formed/well-formed.el well-formed/well-formed-rules.el well-formed/well-formed-report.el well-formed/well-formed-menu.el well-formed/well-formed-ai.el well-formed/well-formed-synonyms.el)

lint() {
  # Every file reads (balanced parens), the Doom-dependent ones too, which
  # the byte-compile below can't load.
  local f
  for f in "$lisp"/*.el "$lisp"/*/*.el "$here"/../config.el "$here"/../init.el "$here"/../packages.el; do
    "$emacs" -Q --batch --eval "(with-temp-buffer (insert-file-contents \"$f\") (goto-char (point-min)) (condition-case e (while t (read (current-buffer))) (end-of-file nil) (error (message \"UNREADABLE %s: %S\" \"$f\" e) (kill-emacs 1))))" || return 1
  done
  "$emacs" -Q --batch -l "$here/shims.el" -l "$here/lint.el" \
    "${standalone[@]/#/$lisp/}" || return 1
  echo "lint: OK (${#standalone[@]} files)"
}

tests() {
  "$emacs" -Q --batch -l "$here/test-lisp.el" \
    -l "$lisp/familiar/test/familiar-test.el" -l "$lisp/familiar/test/familiar-ask-test.el" \
    -l "$lisp/well-formed/test/well-formed-test.el" \
    -f ert-run-tests-batch-and-exit
}

case "${1:-all}" in
lint) lint ;;
test) tests ;;
all)
  lint
  tests
  ;;
esac
