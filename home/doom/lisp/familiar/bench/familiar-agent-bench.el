;;; familiar-agent-bench.el --- Benchmark: M-ß on the agent, cold, ahead, warm -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; How long M-ß takes on the agent, from the call to the first word in the
;; conversation and to the end of the answer:
;;
;;   cold     a fresh conversation, the process started by the ask
;;   ahead    a fresh conversation, the process started when the prompt
;;            opened (`familiar-ask-agent-prewarm'), asked DELAY seconds later
;;   warm     a follow-up in the same process
;;
;; Against the real Claude Code, in a temporary directory, on the
;; subscription: RUNS short answers of the fast model for each.
;;
;;   emacs -Q --batch -l test/familiar-test-helper.el -l bench/familiar-agent-bench.el \
;;         -f familiar-agent-bench
;;
;;; Code:

(require 'familiar-ask)
(require 'gptel-anthropic)
(require 'familiar-agent)
(require 'familiar-agent-claude)

(defvar familiar-agent-bench-runs 3 "Answers measured for each case.")
(defvar familiar-agent-bench-delay 2.0 "Seconds between the prompt opening and the ask.")

(defun familiar-agent-bench--turn (thunk)
  "Call THUNK (which asks); return (FIRST-WORD TOTAL) in seconds."
  (let ((started (float-time)) first buf)
    (funcall thunk)
    (setq buf (get-buffer familiar-ask--buffer-name))
    (while (buffer-local-value 'familiar-ask--agent-turn buf)
      (accept-process-output nil 0.005)
      (when-let* (((not first))
                  (turn (buffer-local-value 'familiar-ask--agent-turn buf))
                  ((> (marker-position (plist-get turn :end))
                      (marker-position (plist-get turn :start)))))
        (setq first (- (float-time) started)))
      (when (> (- (float-time) started) 120) (error "Timed out")))
    (list (or first (- (float-time) started)) (- (float-time) started))))

(defun familiar-agent-bench--median (values)
  "The median of VALUES."
  (nth (/ (length values) 2) (sort (copy-sequence values) #'<)))

(defun familiar-agent-bench ()
  "Measure and print a table (Org)."
  (let* ((tmp (make-temp-file "familiar-agent-bench" t))
         (familiar-ask-directory (expand-file-name "ask" tmp))
         (familiar-history-directory (expand-file-name "history" tmp))
         (familiar-ledger-file (expand-file-name "ledger.eld" tmp))
         (familiar--spent nil)
         (familiar-budget nil)
         (familiar-backend (gptel-make-anthropic "Claude-bench" :key "unused"))
         (familiar-ask-backend 'agent)
         (familiar-ask-tier 'fast)
         (familiar-ask-follow-up nil)
         (familiar-ask-agent-tools t)
         (default-directory (file-name-as-directory tmp))
         (prompt "Reply with exactly: pong")
         results)
    (cl-letf (((symbol-function 'display-buffer) (lambda (&rest _) nil)))
      (unwind-protect
          (with-temp-buffer
            (insert "Some text.\n")
            (let ((origin (familiar-ask--capture)))
              (dotimes (_ familiar-agent-bench-runs)
                ;; cold
                (let ((familiar-ask-agent-prewarm nil))
                  (push (cons 'cold (familiar-agent-bench--turn
                                     (lambda () (familiar-ask prompt t origin))))
                        results))
                ;; warm: the same process again
                (push (cons 'warm (familiar-agent-bench--turn
                                   (lambda () (familiar-ask prompt 'follow-up origin))))
                      results)
                ;; ahead
                (let ((familiar-ask-agent-prewarm t))
                  (familiar-ask--agent-prewarm origin)
                  (let ((until (+ (float-time) familiar-agent-bench-delay)))
                    (while (< (float-time) until) (accept-process-output nil 0.01)))
                  (push (cons 'ahead (familiar-agent-bench--turn
                                      (lambda () (familiar-ask prompt t origin))))
                        results)
                  (when familiar-ask--agent-spare (error "The process started ahead wasn't used"))))))
        (familiar-ask--agent-spare-discard)
        (familiar-agent-stop-all)
        (dolist (b (buffer-list))
          (when (string-prefix-p "*familiar-ask" (buffer-name b))
            (with-current-buffer b (set-buffer-modified-p nil))
            (kill-buffer b)))
        (delete-directory tmp t)))
    (princ (format "| Case  | First word (median of %d) | Total | All first words |\n|-------+---+---+---|\n"
                   familiar-agent-bench-runs))
    (dolist (case '(cold ahead warm))
      (let* ((mine (mapcar #'cdr (seq-filter (lambda (r) (eq (car r) case)) results)))
             (firsts (mapcar #'car mine)))
        (princ (format "| %s | %.2f s | %.2f s | %s |\n" case
                       (familiar-agent-bench--median firsts)
                       (familiar-agent-bench--median (mapcar #'cadr mine))
                       (mapconcat (lambda (v) (format "%.2f" v)) (reverse firsts) " ")))))))

(provide 'familiar-agent-bench)
;;; familiar-agent-bench.el ends here
