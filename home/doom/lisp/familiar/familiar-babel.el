;;; familiar-babel.el --- Prompts as Org source blocks -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; A prompt in an Org file, its answer below it, asked with C-c C-c:
;;
;;   #+begin_src familiar :via agent :tier smart
;;   Three names for a function that …
;;   #+end_src
;;
;;   #+RESULTS:
;;   #+begin_quote
;;   …
;;   #+end_quote
;;
;; (require 'familiar-babel) is all it takes.  Header arguments:
;;
;;   :via agent|api     who answers (else `familiar-via' for the task `babel')
;;   :tier fast|smart|deep, or :model NAME
;;   :effort low … max  how hard an agent thinks
;;   :system "…"        the system prompt (else `familiar-babel-system')
;;   :format markdown   keep the answer as the model wrote it (else it is
;;                      converted to Org)
;;   :timeout SECONDS   how long to wait (else `familiar-babel-timeout')
;;   :var name=value    {{name}} in the prompt is replaced by the value: a
;;                      table, the result of another block, …
;;
;; The answer is waited for (C-g stops waiting).  It is priced and kept in
;; the history like every request.  Blocks are not asked again when the file
;; is exported (:eval no-export): an answer costs, and differs each time.
;;
;;; Code:

(require 'ob)
(require 'org-src)
(require 'familiar)

(declare-function gptel--convert-markdown->org "gptel-org" (str))

(defgroup familiar-babel nil
  "Prompts as Org source blocks."
  :group 'familiar
  :prefix "familiar-babel-")

(defcustom familiar-babel-timeout 180
  "Seconds a source block waits for its answer."
  :type 'number)

(defcustom familiar-babel-system
  "You answer a prompt written in a source block of an Org document; your \
answer is put below it.  Answer directly, without preamble or closing \
remarks.  Markdown."
  "System prompt of a block that names none."
  :type 'string)

;;;###autoload
(defvar org-babel-default-header-args:familiar
  '((:results . "replace") (:wrap . "quote") (:eval . "no-export"))
  "Header arguments of familiar source blocks, unless a block says otherwise.
Autoloaded with the function: Org reads them before it calls that, so a
first block would be asked without them.")

(defun familiar-babel--text (value)
  "VALUE of a :var as text for a prompt: a table as lines of tab-separated cells."
  (cond ((stringp value) value)
        ((and (consp value) (seq-every-p #'listp value))
         (mapconcat (lambda (row)
                      (if (eq row 'hline) "---"
                        (mapconcat (lambda (cell) (format "%s" cell)) row "\t")))
                    value "\n"))
        (t (format "%s" value))))

(defun familiar-babel--expand (body vars)
  "BODY with each {{NAME}} replaced by its value in VARS, an alist."
  (replace-regexp-in-string
   "{{\\([^{}\n]+\\)}}"
   (lambda (match)
     (let ((var (assq (intern (string-trim (match-string 1 match))) vars)))
       (if var (familiar-babel--text (cdr var)) match)))
   body t t))

(defun familiar-babel--to-org (answer)
  "ANSWER, Markdown, as Org."
  (if (or (fboundp 'gptel--convert-markdown->org) (require 'gptel-org nil t))
      ;; After a line break: at the very start of a text gptel's converter
      ;; (0.9.9) leaves the opening ** of a bold word, "**Sum:* 8".
      (string-remove-prefix "\n" (gptel--convert-markdown->org (concat "\n" answer)))
    answer))

(defun familiar-babel--arg (params key)
  "The header argument KEY of PARAMS as a string, or nil."
  (when-let* ((value (alist-get key params)))
    (format "%s" value)))

;;;###autoload
(defun org-babel-execute:familiar (body params)
  "Ask BODY, a prompt, as PARAMS (header arguments) say; return the answer.
See the commentary of familiar-babel.el for the header arguments."
  (let* ((prompt (string-trim (familiar-babel--expand body (org-babel--get-vars params))))
         (via (familiar-babel--arg params :via))
         (tier (familiar-babel--arg params :tier))
         (model (or (familiar-babel--arg params :model)
                    (and tier (or (alist-get (intern tier) familiar-models)
                                  (user-error "No tier named %s in `familiar-models'" tier)))))
         (effort (familiar-babel--arg params :effort))
         (timeout (let ((given (alist-get :timeout params)))
                    (if (numberp given) given familiar-babel-timeout)))
         (deadline (+ (float-time) timeout))
         (answer 'waiting)
         failure)
    (when (string-empty-p prompt) (user-error "An empty prompt"))
    (unless (member via '(nil "agent" "api"))
      (user-error ":via is agent or api, not %s" via))
    (familiar-request
     prompt :task 'babel
     :system (or (familiar-babel--arg params :system) familiar-babel-system)
     :via (and via (intern via))
     :model (and model (intern (format "%s" model)))
     :effort effort
     :callback (lambda (response info)
                 (cond ((stringp response) (setq answer response))
                       ((null response)
                        (setq failure (or (plist-get info :status) "no response")
                              answer nil)))))
    (message "✦ familiar: asking…")
    (while (and (eq answer 'waiting) (< (float-time) deadline))
      (accept-process-output nil 0.05))
    (message nil)
    (cond ((eq answer 'waiting) (error "No answer within %s seconds" timeout))
          ((null answer) (error "The request failed: %s" failure))
          ((equal (familiar-babel--arg params :format) "markdown") (string-trim answer))
          (t (string-trim (familiar-babel--to-org answer))))))

;; A prompt is prose: edited (C-c ') as text.
(add-to-list 'org-src-lang-modes '("familiar" . text))

(provide 'familiar-babel)
;;; familiar-babel.el ends here
