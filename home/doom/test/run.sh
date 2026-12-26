#!/usr/bin/env bash
# Batch tests and lint for home/doom/lisp, Doom not required.
#   run.sh          lint (byte-compile, warnings are errors) + ERT
#   run.sh test     ERT only
#   run.sh lint     lint only
set -euo pipefail
here=$(cd "$(dirname "$0")" && pwd)
# From a git hook GIT_DIR may be set, and the tests' own repositories would
# be the one it names.
# shellcheck disable=SC2046  # one name per word is meant
unset $(git rev-parse --local-env-vars 2>/dev/null)
lisp=$here/../lisp
emacs=${EMACS:-emacs}
# Modules that stand on their own under the shims; the rest need Doom loaded.
standalone=(+summary.el +redact.el +agent-logs.el +analytics-overview.el +analytics-overview-data.el +strata-analytics-data.el +strata-analytics.el +vault-contained.el +pdf-ask.el +next-task.el +analytics.el +analytics-suggest.el +prose-index.el +prose-analytics.el +session-analytics.el +prompt-sessions.el +agent-replay.el +datapass-traffic.el +agent-procs.el +agent-rate.el +firefox.el +kill-ring.el +desktop.el +modeline.el +system.el +hyprland.el +info.el +attention.el +systemd.el +org-subtree-edit.el +org-roam.el +messages.el +lua.el +org-links.el +transient.el +diagnostics.el +daemon.el +vellumory.el +workflow.el +tldr.el +proced.el +perf.el +usage.el +usage-flows.el +themes.el +org-graph.el easel/easel.el easel/easel-stage.el +org-graph-view.el +org-graph-menu.el +org-vault.el +org-canvas.el +lsp-fallback.el +monet.el +persist.el +screenshot.el +format.el +vocab.el +docs.el +discover.el +edit.el +watch.el +casual.el +where.el +asked.el +completion.el +org-lint.el +org-slash.el +org-cheatsheet.el +org-ai-capture.el +zoxide.el +tailscale.el +pide.el +gh-fs.el +wait.el +gh-browse.el +gh-cli.el +merge.el +atuin.el +org-babel.el +hunks.el +dired.el +neomacs.el +kitty.el +mindreader.el +usage-beyond.el +usage-beyond-view.el +usage-analytics.el +prompt-analytics.el +prompt-analytics-agents.el +org-archive.el +claude-md-data.el +claude-md.el +analytics-ask.el +analytics-export.el +translate.el +http-leftovers.el +popup-return.el +perf-analytics.el familiar/familiar.el familiar/familiar-mcp.el familiar/familiar-ask.el familiar/familiar-document.el familiar/familiar-mention.el familiar/familiar-ask-keys.el familiar/familiar-mcp-client.el familiar/familiar-mcp-http.el familiar/familiar-openai.el familiar/familiar-history.el familiar/familiar-acp.el familiar/familiar-a2a.el familiar/familiar-rate.el familiar/familiar-prompts.el familiar/familiar-complete.el familiar/familiar-footprint.el familiar/familiar-analytics.el familiar/familiar-peers.el familiar/familiar-mcp-sampling.el well-formed/well-formed.el well-formed/well-formed-rules.el well-formed/well-formed-report.el well-formed/well-formed-menu.el well-formed/well-formed-ai.el well-formed/well-formed-synonyms.el +strata.el strata/strata-store.el strata/strata-record.el strata/strata-check.el strata/strata-weave.el strata/strata-turn.el strata/strata-backend.el strata/strata-commit.el strata/strata-forget.el strata/strata.el strata/strata-timeline.el strata/strata-mouse.el strata/strata-line.el strata/strata-blame.el strata/strata-menu.el strata/strata-machine.el strata/strata-evil.el horizon/horizon-expr.el horizon/horizon-ui.el horizon/horizon-ui-draw.el horizon/horizon-ui-math.el horizon/horizon-ui-view.el horizon/horizon-ui-parts.el horizon/horizon-ui-figure.el horizon/horizon-ui-web.el horizon/horizon-ui-scene.el horizon/horizon-icon.el horizon/horizon-ui-exercise.el horizon/horizon-fsrs.el horizon/horizon-learner.el horizon/horizon-introduction.el horizon/horizon-course.el horizon/horizon-session.el horizon/horizon-author.el horizon/horizon-mascot.el horizon/horizon-indicator.el horizon/horizon-prompt.el horizon/horizon-tutor.el horizon/horizon-ask.el horizon/horizon.el horizon/horizon-shelf.el horizon/horizon-views.el horizon/horizon-usage.el horizon/horizon-footprint.el horizon/horizon-insight.el horizon/horizon-report.el horizon/horizon-match.el horizon/horizon-notebook.el horizon/horizon-ui-days.el horizon/horizon-points.el horizon/horizon-versions.el horizon/horizon-tips.el horizon/horizon-tips-own.el horizon/horizon-manual.el +horizon.el)

lint() {
  # Every file reads (balanced parens), the Doom-dependent ones too, which
  # the byte-compile below can't load.
  "$emacs" -Q --batch --eval "(let (bad) (dolist (f command-line-args-left) (with-temp-buffer (insert-file-contents f) (set-syntax-table emacs-lisp-mode-syntax-table) (setq parse-sexp-ignore-comments t) (goto-char (point-min)) (condition-case e (while (progn (forward-comment (point-max)) (not (eobp))) (read (current-buffer))) (error (setq bad t) (message \"UNREADABLE %s: %S\" f e))))) (kill-emacs (if bad 1 0)))" \
    "$lisp"/*.el "$lisp"/*/*.el "$here"/../config.el "$here"/../init.el "$here"/../packages.el || return 1
  "$emacs" -Q --batch -l "$here/shims.el" -l "$here/lint.el" \
    "${standalone[@]/#/$lisp/}" || return 1
  echo "lint: OK (${#standalone[@]} files)"
}

# The tests in as many Emacsen as there are processors, four at most: each
# takes those whose name hashes to its number.  A part that fails is shown
# whole, of the others only the count.
tests() {
  local parts out failed=0 i pids=()
  parts=$(nproc 2>/dev/null || echo 1)
  ((parts > 4)) && parts=4
  out=$(mktemp -d)
  for ((i = 0; i < parts; i++)); do
    "$emacs" -Q --batch -l "$here/test-lisp.el" -l "$here/test-vault.el" \
      -l "$lisp/familiar/test/familiar-test.el" -l "$lisp/familiar/test/familiar-ask-test.el" \
      -l "$lisp/familiar/test/familiar-mention-test.el" -l "$lisp/familiar/test/familiar-document-test.el" \
      -l "$lisp/well-formed/test/well-formed-test.el" -l "$lisp/strata/test/strata-test.el" \
      -l "$lisp/strata/test/strata-weave-test.el" -l "$lisp/strata/test/strata-turn-test.el" -l "$lisp/strata/test/strata-line-test.el" -l "$lisp/strata/test/strata-blame-test.el" \
      -l "$lisp/strata/test/strata-backend-test.el" -l "$lisp/strata/test/strata-commit-test.el" \
      -l "$lisp/strata/test/strata-forget-test.el" -l "$lisp/strata/test/strata-timeline-test.el" -l "$lisp/strata/test/strata-machine-test.el" \
      -l "$lisp/horizon/test/horizon-expr-test.el" -l "$lisp/horizon/test/horizon-ui-test.el" -l "$lisp/horizon/test/horizon-session-test.el" -l "$lisp/horizon/test/horizon-ask-test.el" -l "$lisp/horizon/test/horizon-views-test.el" \
      --eval "(ert-run-tests-batch-and-exit '(satisfies (lambda (test) (= $i (mod (sxhash-equal (symbol-name (ert-test-name test))) $parts)))))" \
      >"$out/$i" 2>&1 &
    pids+=($!)
  done
  for ((i = 0; i < parts; i++)); do
    if wait "${pids[$i]}"; then
      grep '^Ran ' "$out/$i"
    else
      failed=1
      cat "$out/$i"
    fi
  done
  rm -r "$out"
  return $failed
}

case "${1:-all}" in
lint) lint ;;
test) tests ;;
all)
  lint
  tests
  ;;
esac
