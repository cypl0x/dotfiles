;;; familiar-complete-live.el --- Live check: completions as they arrive -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; `familiar-complete' against the real Claude Code (the fast model, on the
;; subscription), in a temporary directory: when the popup would open, and
;; when each further completion joins it.  A batch Emacs has no popup;
;; `completion-at-point' is replaced by a recorder.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-complete-live.el \
;;         -f familiar-complete-live
;;
;;; Code:

(require 'familiar-complete)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-agent-claude)

(defun familiar-complete-live ()
  "Complete once; print when candidates came; exit non-zero on a failure."
  (let* ((tmp (make-temp-file "familiar-complete-live" t))
         (default-directory (file-name-as-directory tmp))
         (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-backend (gptel-make-anthropic "Claude-live" :key "unused"))
         (familiar-request-via 'agent)
         (familiar-task-via nil)
         (started nil) (seen 0) (table nil) (events nil)
         (completion-in-region-mode nil)
         (completion-in-region--data nil))
    (unwind-protect
        (with-temp-buffer
          (emacs-lisp-mode)
          (insert "(defun my-count-words (buffer)\n  \"Count the words of BUFFER.\"\n  (with-cur")
          (save-excursion (insert ")\n"))
          (cl-letf (((symbol-function 'completion-at-point)
                     (lambda ()
                       (let ((capf (funcall (car completion-at-point-functions))))
                         (setq table (nth 2 capf)
                               completion-in-region-mode t
                               completion-in-region--data (list (copy-marker (car capf))))))))
            (setq started (float-time))
            (familiar-complete)
            (let ((deadline (+ (float-time) 60)))
              (while (and (< (float-time) deadline) (null (familiar--ledger)))
                (accept-process-output nil 0.01)
                (when table
                  (let ((n (length (all-completions "" table))))
                    (when (> n seen)
                      (push (cons n (- (float-time) started)) events)
                      (setq seen n))))))
            (accept-process-output nil 0.2)
            (dolist (e (reverse events))
              (princ (format "%d candidate%s after %.2f s\n" (car e) (if (= (car e) 1) "" "s") (cdr e))))
            (princ (format "the whole answer after %.2f s\n" (- (float-time) started)))
            (when table
              (dolist (c (all-completions "" table))
                (princ (format "  %-60s %s\n" (replace-regexp-in-string "\n" "⏎" c)
                               (get-text-property 0 'familiar-why c)))))))
      (familiar-agent-stop-all)
      (delete-directory tmp t))
    (let ((ok (and (> seen 1) (> (length events) 1))))
      (princ (if ok "COMPLETE LIVE OK\n" "COMPLETE LIVE FAILED (no candidates, or all at once)\n"))
      (kill-emacs (if ok 0 1)))))

(provide 'familiar-complete-live)
;;; familiar-complete-live.el ends here
