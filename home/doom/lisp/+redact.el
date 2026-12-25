;;; lisp/+redact.el --- Take out what looks like a secret -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; Commands and prompts are quoted in reports, and the reports go to a model
;; when you ask for a tip or a suggestion.  A pasted password, token or key
;; must not go along: `+redact' replaces what looks like one.  It goes by
;; shape, so it is a net with holes, not a promise.
;;
;;; Code:

(defconst +redact--res
  '(;; Authorization: Bearer xyz (case matters: "basic idea" is prose)
    ("\\(\\_<\\(?:Bearer\\|Basic\\) +\\)[^ \"']+" "\\1«…»")
    ;; GITHUB_TOKEN=…, api_key=…
    ("\\(\\_<[A-Za-z_]*\\(?:TOKEN\\|KEY\\|SECRET\\|PASS\\(?:WORD\\)?\\|AUTH\\)[A-Za-z_]*=\\)[^ \"']+" "\\1«…»" t)
    ;; --password …, -p=…
    ("\\(\\_<--?\\(?:password\\|passwd\\|token\\|api-key\\|secret\\)[= ]\\)[^ \"']+" "\\1«…»" t)
    ;; Keys by their shape: sk-…, ghp_…, xoxb-…, and anything long and opaque.
    ("\\_<\\(?:sk-\\|gh[pousr]_\\|github_pat_\\|xox[abpr]-\\)[^ \"']+" "«…»")
    ("[A-Za-z0-9_+=-]\\{40,\\}" "«…»"))
  "What looks like a secret: (REGEXP REPLACEMENT CASE-FOLD).")

(defun +redact (text)
  "TEXT with what looks like a password, token or key replaced by «…»."
  (pcase-dolist (`(,re ,rep ,fold) +redact--res text)
    (let ((case-fold-search fold))
      (setq text (replace-regexp-in-string re rep text t)))))

(provide '+redact)
;;; +redact.el ends here
