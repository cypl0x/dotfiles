;;; lisp/+analytics-ask.el --- Ask an agent about an analytics buffer, with tools -*- lexical-binding: t; -*-
;;
;; Every analytics buffer here (prompts, usage, mobile data, CLAUDE.md) has a
;; key to ask a model about its figures.  They used to send a few figures and
;; "answer based on the data", so the answer could hold no more than the few
;; figures did: the model never opened a log or computed anything.
;;
;; `+analytics-ask' asks the same way for all of them:
;;
;;   - the question, and a digest of the figures as a start;
;;   - where the data behind them is: files, the buffer itself, and Emacs
;;     Lisp forms that return the rows;
;;   - the plain instruction to look for itself when the digest does not
;;     hold the answer, and to say what it looked at.
;;
;; The model has the tools `familiar-ask' gives every conversation (read a
;; buffer, list buffers, describe, evaluate Emacs Lisp, which waits for your
;; yes); when a coding agent answers, it also gets the read-only tools of its
;; own named in `+analytics-ask-agent-tools', so it can open and search the
;; files.  Tools that MCP servers or familiar's siblings add to a
;; conversation are there as in any other ask.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function familiar-ask "ext:familiar-ask" (prompt &optional fresh origin model))
(defvar familiar-ask-agent-builtin-tools)
(defvar familiar-ask--buffer-name)

(defvar +analytics-ask-agent-tools '("Read" "Grep" "Glob")
  "Tools of its own a coding agent may use for an analytics question.
Read-only ones: they run unasked.  Added to `familiar-ask-agent-builtin-tools'
for the conversation the question starts.")

(defun +analytics-ask-prompt (title question digest &optional sources elisp buffer)
  "The prompt for QUESTION about TITLE.
DIGEST is the figures as text; SOURCES an alist of (WHAT . PATH); ELISP an
alist of (FORM . WHAT-IT-RETURNS), FORM a string; BUFFER the analytics
buffer."
  (concat
   (format "This is about %s.\n\n" title)
   (format "The question: %s\n\n" (string-trim question))
   "A digest of the figures, as a start:\n\n" (string-trim digest) "\n\n"
   "The digest is short on purpose.  Where the data behind it is:\n"
   (if buffer
       (format "- the analytics buffer itself, with every figure and list: buffer_text on \"%s\"\n"
               (buffer-name buffer))
     "")
   (mapconcat (lambda (s) (format "- %s: %s\n" (car s) (cdr s))) sources "")
   (mapconcat (lambda (e) (format "- in Emacs, %s gives %s\n" (car e) (cdr e))) elisp "")
   "\nUse your tools.  When the question needs a figure, a quote or a comparison that the "
   "digest does not hold, get it: read the buffer, read or search the files, evaluate "
   "Emacs Lisp that only reads (the user is asked before it runs).  Do not answer from "
   "the digest alone when it does not hold the answer, and do not estimate what you can "
   "count.  Say in a line what you looked at, then answer: specific, with the numbers "
   "and the quotes that carry it, and what to do about it."))

;;;###autoload
(cl-defun +analytics-ask (&key title question digest sources elisp buffer)
  "Ask an agent QUESTION about TITLE, starting a fresh conversation.
DIGEST, SOURCES, ELISP and BUFFER as in `+analytics-ask-prompt'.  Without
QUESTION, it is read."
  (unless (fboundp 'familiar-ask) (user-error "familiar-ask isn't available"))
  (let* ((question (or question (read-string (format "Ask about %s: " title))))
         (tools (delete-dups (append +analytics-ask-agent-tools
                                     (copy-sequence (bound-and-true-p familiar-ask-agent-builtin-tools)))))
         (familiar-ask-agent-builtin-tools tools))
    (when (string-blank-p question) (user-error "No question"))
    (familiar-ask (+analytics-ask-prompt title question digest sources elisp buffer) t)
    ;; The conversation keeps them: a later turn may have to start its agent again.
    (when-let* ((name (bound-and-true-p familiar-ask--buffer-name))
                (conversation (get-buffer name)))
      (with-current-buffer conversation
        (setq-local familiar-ask-agent-builtin-tools tools)))))

(provide '+analytics-ask)
;;; +analytics-ask.el ends here
