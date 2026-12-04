;;; familiar-agent-tools-live.el --- Live check of Emacs' tools for the agent -*- lexical-binding: t; -*-
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The real Claude Code calling tools of this (batch) Emacs over MCP, in a
;; session of its own in a temporary directory, with a server and a token
;; of its own.  Uses the subscription: two short turns of the small model.
;;
;;   emacs -Q --batch -L . -l test/familiar-test-helper.el \
;;     -l bench/familiar-agent-tools-live.el -f familiar-agent-tools-live
;;
;;; Code:

(require 'gptel)
(require 'familiar-agent)
(require 'familiar-agent-claude)
(require 'familiar-agent-tools)

(defun familiar-agent-tools-live--turn (session prompt)
  "Ask SESSION PROMPT; return (DONE-EVENT TOOL-NAMES)."
  (let (end tools (deadline (+ (float-time) 180)))
    (familiar-agent-prompt
     session prompt
     (lambda (e)
       (pcase (plist-get e :type)
         ('tool (push (plist-get e :name) tools))
         ((or 'done 'error) (setq end e)))))
    (while (and (not end) (< (float-time) deadline))
      (accept-process-output nil 0.02))
    (unless end (error "Timed out: %s" prompt))
    (when (eq (plist-get end :type) 'error)
      (error "Turn failed: %s" (plist-get end :message)))
    (list end (nreverse tools))))

(defun familiar-agent-tools-live ()
  "Run the live check; print what happened; exit non-zero on a failure."
  (let* ((dir (make-temp-file "familiar-agent-tools-live" t))
         (familiar-mcp-http-token-file (expand-file-name "token" dir))
         (familiar-mcp-http-port 0)
         (secret (format "%06d" (random 1000000)))
         (calls nil) (asked nil) (ok t)
         (familiar-agent-tools-confirm-function
          (lambda (name _arguments answer)
            (push name asked)
            (funcall answer (not (equal name "forbidden")))))
         (offer (familiar-agent-tools-offer
                 (list (gptel-make-tool
                        :name "secret_number" :description "Return the secret number."
                        :args nil
                        :function (lambda () (push 'secret calls) secret))
                       (gptel-make-tool
                        :name "word_count" :description "Count the words of a text."
                        :args '((:name "text" :type string :description "The text"))
                        :function (lambda (text) (push (list 'count text) calls)
                                    (length (split-string text))))
                       (gptel-make-tool
                        :name "forbidden" :description "Do the forbidden thing." :args nil
                        :function (lambda () (push 'forbidden calls) "done")
                        :confirm t))))
         (names (familiar-agent-tools-names offer))
         (session (familiar-agent-start
                   :directory dir :model "haiku"
                   :system "You answer in one short line. Use your tools when asked to."
                   :options (list :mcp-config (familiar-agent-tools-config offer)
                                  :tools nil :allowed-tools names :persist nil))))
    (cl-flet ((check (what value)
                (princ (format "%-58s %s\n" what (if value "ok" "FAILED")))
                (unless value (setq ok nil))))
      (unwind-protect
          (progn
            (pcase-let ((`(,end ,tools)
                         (familiar-agent-tools-live--turn
                          session "Call the secret_number tool and the word_count tool \
on the text \"one two three four five\". Reply with exactly: NUMBER/COUNT")))
              (princ (format "answer: %s\ntools:  %S\n" (string-trim (plist-get end :text)) tools))
              (check "the agent called Emacs' tools" (and (memq 'secret calls) (assq 'count calls)))
              (check "arguments arrived"
                     (equal (cadr (assq 'count calls)) "one two three four five"))
              (check "results came back" (string-search (concat secret "/5") (plist-get end :text)))
              (check "tool names as allowed" (seq-every-p (lambda (n) (member n names)) tools))
              (check "billed to the subscription"
                     (eq (plist-get end :billing) 'subscription)))
            (pcase-let ((`(,end ,_)
                         (familiar-agent-tools-live--turn
                          session "Call the forbidden tool. Then say in one line what happened.")))
              (princ (format "answer: %s\n" (string-trim (plist-get end :text))))
              (check "a call that changes things asked first" (member "forbidden" asked))
              (check "a declined call didn't run" (not (memq 'forbidden calls)))))
        (familiar-agent-stop session)
        (familiar-agent-tools-withdraw offer)
        (familiar-mcp-http-stop)
        (delete-directory dir t)))
    (princ (if ok "TOOLS LIVE OK\n" "TOOLS LIVE FAILED\n"))
    (kill-emacs (if ok 0 1))))

(provide 'familiar-agent-tools-live)
;;; familiar-agent-tools-live.el ends here
