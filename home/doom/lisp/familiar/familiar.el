;;; familiar.el --- An AI familiar woven into your editing -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (gptel "0.9.9") (transient "0.9.2"))
;; Keywords: tools, convenience, vc
;; SPDX-License-Identifier: GPL-3.0-or-later
;; URL: https://github.com/cypl0x/familiar.el
;;
;;; Commentary:
;;
;; A familiar is the spirit that sits on your shoulder.  This one speaks LLM,
;; through gptel, but lives in the places you already work instead of in a
;; chat window:
;;
;;   `familiar-commit-message'      write the commit message for the staged diff,
;;                                  in the style of the repository's own history
;;   `familiar-explain'             explain region / defun / symbol, streamed
;;   `familiar-explain-diagnostic'  explain the flymake/flycheck error at point
;;   `familiar-fix'                 propose a fix as smerge conflict markers:
;;                                  keep, reject or edit with stock smerge keys
;;
;; Every request is priced from gptel's model table and the token counts the
;; API returns, appended to `familiar-ledger-file', and checked against
;; `familiar-budget'.  `familiar-mode-line-mode' shows the spend; `familiar-spend'
;; itemizes it.
;;
;; Cheap work goes to a cheap model: each task has a tier (see
;; `familiar-task-tiers'), and a prefix argument escalates one tier.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'gptel)
(declare-function familiar-history-record "familiar-history" (&rest args))
(declare-function familiar-history-prompt-text "familiar-history" (prompt))

(declare-function flymake-diagnostics "flymake")
(declare-function flymake-diagnostic-text "flymake")
(declare-function flymake-diagnostic-beg "flymake")
(declare-function flycheck-overlay-errors-at "ext:flycheck")
(declare-function flycheck-error-message "ext:flycheck")
(declare-function flycheck-error-line "ext:flycheck")
(declare-function smerge-mode "smerge-mode")
(declare-function gfm-view-mode "ext:markdown-mode")
(declare-function project-root "project")
(declare-function compile-goto-error "compile")
(declare-function compilation-next-error "compile")
(defvar flycheck-mode)
(defvar smerge-mode)


;;;; Customization

(defgroup familiar nil
  "An AI familiar woven into Emacs."
  :group 'tools
  :prefix "familiar-")

(defcustom familiar-models
  '((fast . claude-haiku-5-5)
    (smart . claude-sonnet-5-6)
    (deep . claude-opus-5-5))
  "Model for each tier, cheapest first.  A prefix argument escalates one tier.
Exact model IDs: the API has no name that follows the newest model of a
family (no \"sonnet\"), so a new one is a change here."
  :type '(alist :key-type symbol :value-type symbol))

(defcustom familiar-task-tiers
  '((commit . fast) (explain . fast) (diagnostic . fast) (name . fast) (fix . smart) (review . smart))
  "Default tier for each task."
  :type '(alist :key-type symbol :value-type symbol))

(defcustom familiar-backend nil
  "The gptel backend to use, or nil for the current `gptel-backend'."
  :type '(choice (const :tag "gptel-backend" nil) (sexp :tag "Backend")))

(defcustom familiar-budget 10.0
  "Spending budget in USD; nil for none."
  :type '(choice (const nil) number))

(defcustom familiar-budget-alerts '(0.5 0.8 0.95)
  "Fractions of `familiar-budget' at which to alert once."
  :type '(repeat number))

(defcustom familiar-ledger-file (locate-user-emacs-file "familiar-ledger.eld")
  "File recording every request: one Lisp list per line."
  :type 'file)

(defcustom familiar-context-lines 40
  "Lines of surrounding code to send when nothing narrower is selected."
  :type 'integer)

(defcustom familiar-commit-style-samples 20
  "Recent commit subjects shown to the model as the house style."
  :type 'integer)

(defcustom familiar-commit-style-messages 5
  "Recent commit messages shown whole for a thorough commit message.
Their tone, length and trailers, which subjects don't show."
  :type 'integer)

(defcustom familiar-commit-instructions nil
  "How commit messages are to be written, in your words; nil: as the house style.
For instance \"Conventional Commits.  A body that says why.  End with
Co-Authored-By: Claude <noreply@anthropic.com>\".  Where they differ from
the repository's style, they hold.  For one repository, set it in its
.dir-locals.el; what a message is told for once only is asked for by
`familiar-magit-commit-menu'."
  :type '(choice (const :tag "As the house style" nil) string))

(defcustom familiar-commit-thorough nil
  "Non-nil: commit messages are written thoroughly unless said otherwise.
Thoroughly is elaborate, by a model one tier higher that is shown recent
messages whole and may read earlier commits and the files; it takes
longer.  `familiar-magit-commit-menu' can say otherwise for one message."
  :type 'boolean)

(defcustom familiar-commit-max-diff-chars 120000
  "A diff longer than this is cut before a commit message is written for it.
Its summary of files and line counts stays whole."
  :type 'integer)

(defcustom familiar-notify-function #'familiar-notify-desktop
  "Function called with TITLE and BODY for alerts (budget, failures)."
  :type 'function)


;;;; Pricing and the ledger

(defcustom familiar-model-prices
  '((claude-haiku-5-5 0.10 0.50)
    (claude-sonnet-5-6 2.0 10.0)
    (claude-sonnet-5-5 2.0 10.0)
    (claude-opus-5-6 4.0 20.0)
    (claude-opus-5-5 4.0 20.0)
    (claude-fable-5-2 8.0 40.0)
    (claude-fable-5-1 10.0 50.0))
  "Fallback (MODEL INPUT OUTPUT) prices in USD per million tokens.
Used when gptel's model table has no price for MODEL, e.g. with a gptel
older than the model.  From platform.claude.com, 2026-12."
  :type '(repeat (list symbol number number)))

(defvar familiar--unpriced-warned nil "Models already warned about.")

(defun familiar--prices (model)
  "(INPUT . OUTPUT) USD per million tokens for MODEL, or nil if unknown."
  (let ((in (get model :input-cost)) (out (get model :output-cost)))
    (if (and in out) (cons in out)
      (when-let* ((p (alist-get model familiar-model-prices)))
        (cons (nth 0 p) (nth 1 p))))))

;;;; A model newer than gptel
;;
;; gptel decides by a model's properties what a request may carry: without
;; `cache' among its :capabilities no prompt caching is asked for (every
;; follow-up then pays the whole conversation again), without `media' no
;; image is sent.  A model gptel has not heard of has no properties at all,
;; and nothing says so.  Such a model gets those of its nearest relative
;; that gptel does know (claude-sonnet-5-6 those of claude-sonnet-5-5);
;; its price only from `familiar-model-prices', never from the relative.

(defvar gptel--anthropic-models)
(defvar gptel-backend)
(declare-function gptel-backend-models "ext:gptel-request" (backend) t)

(defun familiar--model-relative (model known)
  "The nearest relative of MODEL in KNOWN, an alist of (NAME . PROPERTIES).
Nearest: the same name up to its last part, then up to the part before;
never down to the bare vendor (claude-).  Of several, the last by name."
  (let ((name (symbol-name model)) relative)
    (while (and (not relative)
                (string-match "\\`\\(.+-.+\\)-[^-]+\\'" name))
      (setq name (match-string 1 name))
      (let ((prefix (concat name "-")))
        (setq relative
              (car (sort (seq-filter (lambda (entry)
                                       (and (consp entry)
                                            (not (eq (car entry) model))
                                            (string-prefix-p prefix (symbol-name (car entry)))
                                            (plist-get (cdr entry) :capabilities)))
                                     known)
                         (lambda (a b) (string> (symbol-name (car a)) (symbol-name (car b)))))))))
    relative))

(defun familiar-adopt-model (model &optional backend)
  "Make MODEL usable in full although this gptel does not know it.
Its properties become those of its nearest known relative, and it is
listed in BACKEND (default `familiar-backend', else `gptel-backend').
Return the relative's name when anything was adopted, else nil."
  (when (and model (symbolp model))
    (let ((backend (or backend familiar-backend (bound-and-true-p gptel-backend)))
          adopted)
      (unless (get model :capabilities)
        (when-let* ((known (append (bound-and-true-p gptel--anthropic-models)
                                   (and backend
                                        (mapcar (lambda (m) (cons m (symbol-plist m)))
                                                (gptel-backend-models backend)))))
                    (relative (familiar--model-relative model known)))
          (cl-loop for (key value) on (cdr relative) by #'cddr
                   unless (memq key '(:input-cost :output-cost :description))
                   do (put model key value))
          (put model :description (format "As %s (newer than this gptel)" (car relative)))
          (when-let* ((price (alist-get model familiar-model-prices)))
            (put model :input-cost (nth 0 price))
            (put model :output-cost (nth 1 price)))
          (setq adopted (car relative))))
      (when (and backend (get model :capabilities)
                 (not (memq model (gptel-backend-models backend))))
        (setf (gptel-backend-models backend)
              (append (gptel-backend-models backend) (list model))))
      adopted)))

(defun familiar-adopt-models ()
  "Adopt every model of `familiar-models' gptel does not know."
  (dolist (tier familiar-models)
    (familiar-adopt-model (cdr tier))))

(with-eval-after-load 'gptel-anthropic (familiar-adopt-models))

(defun familiar-cost (model tokens)
  "USD cost of TOKENS (gptel's :tokens plist) on MODEL.
Prices come from gptel's model table, else `familiar-model-prices'.  Cache
reads are billed at a tenth of the input price (an upper bound: some models
charge less), cache writes (:cache from gptel, :written from the agent;
both are part of :input) at a quarter more.  An unknown price counts as 0,
with a one-time warning."
  (let ((prices (familiar--prices model)))
    (unless (or prices (memq model familiar--unpriced-warned))
      (push model familiar--unpriced-warned)
      (display-warning 'familiar
                       (format "No price known for %s; its spend counts as $0. \
Add it to `familiar-model-prices'." model)))
    (let ((in (or (car prices) 0)) (out (or (cdr prices) 0)))
      (/ (+ (* in (or (plist-get tokens :input) 0))
            (* in 0.1 (or (plist-get tokens :cached) 0))
            (* in 0.25 (or (plist-get tokens :cache) (plist-get tokens :written) 0))
            (* out (or (plist-get tokens :output) 0)))
         1e6))))

(defun familiar--ledger ()
  "All ledger entries: (TIME MODEL TASK INPUT OUTPUT CACHED COST . REST).
REST, in newer entries: SECONDS PROJECT STATUS (see `familiar--record')."
  (when (file-readable-p familiar-ledger-file)
    (with-temp-buffer
      (insert-file-contents familiar-ledger-file)
      (let (entries)
        (condition-case nil
            (while t (push (read (current-buffer)) entries))
          (end-of-file nil))
        (nreverse entries)))))

(defvar familiar--spent nil "Cached total spend, or nil to recompute.")

(defun familiar-spent ()
  "Total USD spent according to the ledger."
  (or familiar--spent
      (setq familiar--spent
            (apply #'+ 0 (mapcar (lambda (e) (nth 6 e)) (familiar--ledger))))))

(defun familiar--record (model task tokens &optional seconds project status backend equivalent)
  "Append a ledger entry for TASK on MODEL with TOKENS; return its cost.
SECONDS the request took, PROJECT it was made in, STATUS (nil: answered,
`error': failed) go at the entry's end, for familiar-analytics.  BACKEND
nil: answered over the API, priced from TOKENS.  `agent': answered by a
coding agent on a subscription, which bills nothing; the entry then costs 0
and keeps EQUIVALENT, what the API would have charged (priced from TOKENS
if the agent didn't say), so the analytics can tell what was saved."
  (let* ((priced (familiar-cost model tokens))
         (cost (pcase backend
                 ('nil priced)
                 ('agent 0.0)
                 ;; An agent that answered from an API key after all.
                 (_ (or equivalent priced))))
         (before (familiar-spent))
         (entry (append
                 (list (format-time-string "%FT%T%z") model task
                       (or (plist-get tokens :input) 0)
                       (or (plist-get tokens :output) 0)
                       (or (plist-get tokens :cached) 0)
                       cost
                       (and seconds (/ (round (* seconds 100)) 100.0)) project status)
                 (and backend (list backend (or equivalent priced))))))
    (make-directory (file-name-directory familiar-ledger-file) t)
    (let ((print-length nil) (print-level nil))
      (write-region (concat (prin1-to-string entry) "\n") nil
                    familiar-ledger-file 'append 'silent))
    (setq familiar--spent (+ before cost))
    (familiar--check-budget before familiar--spent)
    (force-mode-line-update t)
    cost))

(defun familiar--check-budget (before after)
  "Alert for each budget fraction crossed going from BEFORE to AFTER."
  (when familiar-budget
    (dolist (f familiar-budget-alerts)
      (let ((mark (* f familiar-budget)))
        (when (and (< before mark) (>= after mark))
          (funcall familiar-notify-function
                   (format "familiar: %d%% of budget used" (round (* 100 f)))
                   (format "$%.4f of $%.2f spent" after familiar-budget)))))))

(defun familiar-notify-desktop (title body)
  "Show TITLE and BODY as a desktop notification, falling back to `message'."
  (message "%s — %s" title body)
  (when (executable-find "notify-send")
    (call-process "notify-send" nil 0 nil "-a" "Emacs · familiar" title body)))


;;;; Mode line

(defvar familiar--mode-line-map (make-mode-line-mouse-map 'mouse-1 #'familiar-spend)
  "Built once: the segment is evaluated on every redisplay.")

(defun familiar--mode-line ()
  "The mode line segment: spend so far, colored against `familiar-budget'."
  (when familiar-budget
    (let ((spent (familiar-spent)))
      (propertize (format (if (< spent 1) " ✦$%.3f" " ✦$%.2f") spent)
                  'face (cond ((>= spent (* 0.8 familiar-budget)) 'error)
                              ((>= spent (* 0.5 familiar-budget)) 'warning)
                              (t 'shadow))
                  'help-echo (format "familiar: $%.4f of $%.2f spent — mouse-1: details"
                                     spent familiar-budget)
                  'local-map familiar--mode-line-map))))

(defconst familiar--mode-line-construct '(:eval (familiar--mode-line)))

;;;###autoload
(define-minor-mode familiar-mode-line-mode
  "Show familiar's spend in the mode line."
  :global t
  (if familiar-mode-line-mode
      (add-to-list 'global-mode-string familiar--mode-line-construct t)
    (setq global-mode-string
          (delete familiar--mode-line-construct global-mode-string))))

;;;###autoload
(defun familiar-spend ()
  "Show every request familiar made, newest first, with totals."
  (interactive)
  (let ((entries (reverse (familiar--ledger))))
    (with-current-buffer (get-buffer-create "*familiar spend*")
      (tabulated-list-mode)
      (setq tabulated-list-format
            [("When" 20 t) ("Task" 11 t) ("Model" 20 t)
             ("In" 8 t :right-align t) ("Out" 7 t :right-align t)
             ("Cached" 7 t :right-align t) ("USD" 9 t :right-align t)])
      (setq tabulated-list-entries
            (cl-loop for e in entries for i from 0
                     collect (list i (vector (substring (nth 0 e) 0 19)
                                             (format "%s" (nth 2 e))
                                             (format "%s" (nth 1 e))
                                             (number-to-string (nth 3 e))
                                             (number-to-string (nth 4 e))
                                             (number-to-string (nth 5 e))
                                             (format "%.5f" (nth 6 e))))))
      (setq header-line-format
            (format " %d requests · $%.4f spent%s"
                    (length entries) (familiar-spent)
                    (if familiar-budget
                        (format " of $%.2f (%.1f%%)" familiar-budget
                                (* 100 (/ (familiar-spent) familiar-budget)))
                      "")))
      (tabulated-list-init-header)
      (tabulated-list-print)
      (pop-to-buffer (current-buffer)))))


;;;; Requests

(defun familiar--model (task &optional escalate)
  "Model for TASK, one tier up when ESCALATE."
  (let* ((tiers (mapcar #'car familiar-models))
         (tier (or (alist-get task familiar-task-tiers) 'fast))
         (pos (or (cl-position tier tiers) 0)))
    (when escalate (setq pos (min (1+ pos) (1- (length tiers)))))
    (alist-get (nth pos tiers) familiar-models)))
(defvar familiar-footprint--actor nil
  "What of familiar's changes buffers right now (a tool name, \"@inline\"), or nil.
Changes made meanwhile go in familiar-footprint.el's ledger.")


(defcustom familiar-request-via 'api
  "Who answers familiar's requests.
`api' (gptel, billed per token) or `agent' (a coding agent on your
subscription, familiar-agent.el).
`familiar-task-via' decides per task; a request that offers tools, or
names a gptel backend, is always answered over the API."
  :type '(choice (const :tag "The API, through gptel" api)
                 (const :tag "A coding agent, on the subscription" agent)))

(defcustom familiar-task-via nil
  "Who answers which task, where it differs from `familiar-request-via'.
An alist: ((commit . agent) (complete . api)) keeps completion on the API
\(faster to its first word) while commit messages come from the subscription."
  :type '(alist :key-type symbol
                :value-type (choice (const api) (const agent))))

(defcustom familiar-task-effort '((complete . low) (name . low) (commit . low))
  "How hard an agent thinks for which task: an alist (TASK . LEVEL).
LEVEL is low, medium, high, xhigh or max.  Tasks not named get the agent's
own default.  Completions, names and commit messages are wanted fast: a
completion's first candidate came after 6.7 s by default."
  :type '(alist :key-type symbol
                :value-type (choice (const low) (const medium) (const high)
                                    (const xhigh) (const max))))

(defun familiar-via (task)
  "Who answers TASK: `api' or `agent'."
  (or (alist-get task familiar-task-via) familiar-request-via))

(declare-function familiar-agent-request "familiar-agent" (prompt &rest args))
(declare-function familiar-agent-available-p "familiar-agent" (&optional transport))

(declare-function familiar-agent-tools-offer "familiar-agent-tools" (tools &rest args))
(declare-function familiar-agent-tools-withdraw "familiar-agent-tools" (offer))
(declare-function familiar-agent-tools-options "familiar-agent-tools" (transport offer))
(declare-function familiar-agent-tools-names "familiar-agent-tools" (offer))
(defvar familiar-agent-transport)

(defun familiar--request-agent (prompt model task system stream callback silent
                                       &optional effort reads)
  "Ask the agent PROMPT for TASK on MODEL; ledger and history as for the API.
SYSTEM, STREAM, CALLBACK and SILENT as in `familiar-request'; EFFORT is
how hard it thinks (nil: as it does by default).  READS (gptel tools) are
served to it over MCP while it answers, run unasked."
  (let* ((started (float-time))
         (project (familiar--ledger-project))
         (offer (and reads (require 'familiar-agent-tools nil t)
                     (familiar-agent-tools-offer reads :confirm nil)))
         (options (and offer
                       (append (familiar-agent-tools-options familiar-agent-transport offer)
                               (list :allowed-tools (familiar-agent-tools-names offer)))))
        (text (if (stringp prompt) prompt
                ;; Turns, as `gptel-request' takes them: said by the user,
                ;; the model, the user…  An agent takes one text.
                (cl-loop for turn in prompt for i from 0
                         concat (format "%s: %s\n\n" (if (cl-evenp i) "User" "Assistant") turn)))))
    (familiar-agent-request
     text :system system :model (and model (format "%s" model)) :stream stream
     :effort effort :options options
     :callback
     (lambda (response info)
       ;; Answered or failed: its tools are no longer served.
       (when (and offer (or (null response) (eq response t) (not stream)))
         (familiar-agent-tools-withdraw offer))
       (cond
        ((null response)
         (familiar--record model task nil (- (float-time) started) project 'error 'agent 0.0)
         (unless silent
           (funcall familiar-notify-function "familiar: request failed"
                    (or (plist-get info :status) "no response"))))
        ((or (eq response t) (not stream))
         (let* ((answered (if-let* ((name (plist-get info :model))) (intern name) model))
                (tokens (plist-get info :tokens))
                (cost (familiar--record answered task tokens (plist-get info :seconds) project nil
                                        (if (eq (plist-get info :billing) 'api) 'agent-api 'agent)
                                        (plist-get info :equivalent))))
           (plist-put info :model answered)
           (when (and (not silent) (fboundp 'familiar-history-record))
             (familiar-history-record
              :prompt (familiar-history-prompt-text prompt)
              :answer (if (stringp response) response (plist-get info :text))
              :task task :model (format "%s (agent)" answered) :tokens tokens :cost cost)))))
       (funcall callback response info)))))

(cl-defun familiar-request (prompt &key task system escalate stream callback tools model backend silent via effort reads)
  "Send PROMPT for TASK with SYSTEM prompt; call CALLBACK like `gptel-request'.
The model comes from TASK's tier (one higher when ESCALATE), unless MODEL
\(on BACKEND) is given.  STREAM gets the answer in pieces as it arrives.
The request is priced and recorded once it completes.  TOOLS (gptel
tools) are offered; when the model calls them, the streamed segment ends
\(with t) with the calls in INFO's :tool-use and :stop-reason
\"tool_use\", before gptel runs them and continues.  SILENT: a
background request, priced but not kept in the history, failing quietly.
VIA, `api' or `agent', says who answers; without it `familiar-via' does.
EFFORT (low, medium, high, xhigh, max) is how hard an agent thinks.
An agent answers only what needs neither TOOLS nor a certain BACKEND.
READS are gptel tools the model may look things up with, on either
backend; read-only ones, for they run unasked.  It goes on by itself, and
CALLBACK gets the answer only, nothing of what was said or called on the
way.
Returns the model used."
  (let* ((model (or model (familiar--model task escalate)))
         ;; The request runs curl here; a directory deleted since (a test
         ;; project, a removed checkout) made every request fail.
         (default-directory (if (file-directory-p default-directory) default-directory
                              (expand-file-name "~/")))
         (gptel-backend (or backend familiar-backend gptel-backend))
         (gptel-model model)
         (gptel-tools (or tools reads))
         (gptel-use-tools (and (or tools reads) t))
         (gptel-use-context nil)
         (started (float-time))
         (project (familiar--ledger-project)))
    (if (and (eq (or via (familiar-via task)) 'agent)
             (not tools) (not backend)
             (require 'familiar-agent nil t)
             (familiar-agent-available-p))
        (familiar--request-agent prompt model task system stream callback silent
                                 (or effort (alist-get task familiar-task-effort))
                                 reads)
     (familiar-adopt-model model gptel-backend)
     (gptel-request prompt
      :system system
      :stream stream
      :callback
      (let ((answer ""))
        (lambda (response info)
          (when (stringp response) (setq answer (concat answer response)))
          (when (or (eq response t) (and (stringp response) (not stream)))
            (let* ((tokens (plist-get info :tokens))
                   (cost (and tokens (familiar--record model task tokens (- (float-time) started) project))))
              ;; One Org history of every turn (familiar-history.el).
              (when (and (not silent) (fboundp 'familiar-history-record))
                (familiar-history-record
                 :prompt (familiar-history-prompt-text prompt) :answer answer
                 :task task :model model :tokens tokens :cost cost
                 :calls (mapcar (lambda (call)
                                  (format "%s %S" (plist-get call :name) (plist-get call :args)))
                                (plist-get info :tool-use))))
              (setq answer "")))
          (when (null response)
            (familiar--record model task nil (- (float-time) started) project 'error))
          (when (and (null response) (not silent))
            (funcall familiar-notify-function "familiar: request failed"
                     (or (plist-get info :status) "no response")))
          ;; With READS only the answer is passed on: not what was said
          ;; before a look-up (that response has calls pending), nor the
          ;; calls and their results.
          (unless (and reads
                       (or (consp response)
                           (and (stringp response) (plist-get info :tool-use))))
            (funcall callback response info))))))
    model))


;;;; Context

(defun familiar--ledger-project ()
  "The project of `default-directory' for the ledger: its git root's name.
Not looked up on remote or handled directories (TRAMP, /github), where a
lookup would cost a round trip per request."
  (unless (or (file-remote-p default-directory)
              (find-file-name-handler default-directory 'file-exists-p))
    (when-let* ((root (locate-dominating-file default-directory ".git")))
      (file-name-nondirectory (directory-file-name root)))))

(defun familiar--project-name ()
  "The current project's directory name, or nil outside a project."
  (when-let* ((pr (project-current)))
    (file-name-nondirectory (directory-file-name (project-root pr)))))

(defun familiar--target-bounds ()
  "Region, else the defun at point, else `familiar-context-lines' around point."
  (cond ((use-region-p) (cons (region-beginning) (region-end)))
        ((bounds-of-thing-at-point 'defun))
        (t (save-excursion
             (let ((half (/ familiar-context-lines 2)))
               (cons (progn (forward-line (- half)) (line-beginning-position))
                     (progn (forward-line familiar-context-lines)
                            (line-end-position))))))))

(defun familiar--describe-location (beg)
  "Describe BEG for a prompt: file or buffer, mode, line, Emacs, project."
  (format "%s (%s, line %d%s%s)"
          (if buffer-file-name (file-name-nondirectory buffer-file-name) (buffer-name))
          (string-remove-suffix "-mode" (symbol-name major-mode))
          (line-number-at-pos beg)
          ;; Emacs Lisp runs in this Emacs, and models judge it by older
          ;; ones (one called `evenp' "not in the standard library"; it is in
          ;; subr since Emacs 31).
          (if (derived-mode-p 'emacs-lisp-mode)
              (format ", Emacs %s" emacs-version)
            "")
          (if-let* ((p (familiar--project-name))) (format ", project %s" p) "")))

(defun familiar--fenced (text)
  "TEXT in a Markdown code fence named after the major mode."
  (format "```%s\n%s\n```" (string-remove-suffix "-mode" (symbol-name major-mode)) text))

;;;; Stopping

(defvar gptel--request-alist)
(declare-function gptel-abort "ext:gptel-request" (buf))
(declare-function gptel-fsm-info "ext:gptel-request" (fsm) t)
(declare-function familiar-agent-sessions "familiar-agent" ())
(declare-function familiar-agent-busy-p "familiar-agent" (session))
(declare-function familiar-agent-cancel "familiar-agent" (session))

;;;###autoload
(defun familiar-abort ()
  "Stop every answer being waited for: requests to the API and agent turns.
An explain or review had no way to be stopped (`gptel-abort' wants the
buffer it was asked from, an agent's turn none at all).  This stops all
of them, gptel's own requests included; what has arrived stays."
  (interactive)
  (let ((stopped 0))
    (when (bound-and-true-p gptel--request-alist)
      (dolist (buffer (delete-dups
                       (delq nil (mapcar (lambda (entry)
                                           (ignore-errors
                                             (plist-get (gptel-fsm-info (cadr entry)) :buffer)))
                                         gptel--request-alist))))
        (when (buffer-live-p buffer)
          (gptel-abort buffer)
          (setq stopped (1+ stopped)))))
    (when (fboundp 'familiar-agent-sessions)
      (dolist (session (familiar-agent-sessions))
        (when (familiar-agent-busy-p session)
          (familiar-agent-cancel session)
          (setq stopped (1+ stopped)))))
    (message (if (> stopped 0)
                 (format "✦ familiar: stopping %d request%s" stopped (if (= stopped 1) "" "s"))
               "✦ familiar: nothing is being answered"))
    stopped))

(defun familiar--unfence (text)
  "Strip a single surrounding Markdown code fence from TEXT, if any."
  (let ((s (string-trim text)))
    (if (string-match "\\````[^\n]*\n\\(\\(?:.\\|\n\\)*?\\)\n?```\\'" s)
        (match-string 1 s)
      s)))

(defun familiar--diagnostics-at-point ()
  "Messages of the flymake or flycheck diagnostics at point."
  (or (and (bound-and-true-p flycheck-mode)
           (mapcar #'flycheck-error-message (flycheck-overlay-errors-at (point))))
      (and (bound-and-true-p flymake-mode)
           (mapcar #'flymake-diagnostic-text (flymake-diagnostics (point))))))


;;;; Output buffer

(defvar-local familiar--output-turn 0
  "Counts the answers shown in this buffer; see `familiar--stream-into'.")
(put 'familiar--output-turn 'permanent-local t)

(defun familiar--output-buffer (title)
  "Fresh read-only buffer for a streamed answer about TITLE."
  (let ((buf (get-buffer-create "*familiar*")))
    (with-current-buffer buf
      (let ((inhibit-read-only t)
            (turn (1+ familiar--output-turn)))
        (erase-buffer)
        ;; Permanent-local: the mode set below would reset it otherwise.
        (setq familiar--output-turn turn)
        (if (fboundp 'gfm-view-mode) (gfm-view-mode) (special-mode))
        (when (bound-and-true-p display-line-numbers-mode)
          (display-line-numbers-mode -1))
        (setq header-line-format (format " ✦ %s" title))))
    (display-buffer buf)
    buf))

(defun familiar--stream-into (buf)
  "Callback streaming a response into BUF.
Only while BUF still shows the answer this was made for: asked again
before the first had finished, both streams wrote into the one buffer,
their words mixed.  The older one now ends in silence."
  (let ((turn (buffer-local-value 'familiar--output-turn buf)))
   (lambda (response info)
    (when (and (buffer-live-p buf)
               (eql turn (buffer-local-value 'familiar--output-turn buf)))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (cond ((stringp response)
                 ;; Windows whose point is at the end follow the answer; move
                 ;; point up to read and that window stays put.
                 (let* ((end (point-max))
                        (following (seq-filter (lambda (w) (= (window-point w) end))
                                               (get-buffer-window-list buf nil t))))
                   (save-excursion (goto-char end) (insert response))
                   (dolist (w following) (set-window-point w (point-max)))))
                ((eq response t)
                 (setq header-line-format
                       (concat header-line-format
                               (when-let* ((tk (plist-get info :tokens)))
                                 (format "  ·  %s in / %s out"
                                         (plist-get tk :input) (plist-get tk :output)))))
                 (force-mode-line-update))
                ((null response)
                 (save-excursion
                   (goto-char (point-max))
                   (insert (format "\n\n[request failed: %s]" (plist-get info :status))))))))))))


;;;; Explain

(defconst familiar--explain-system
  "You are an expert pair programmer embedded in the user's editor. Explain \
concisely and concretely: what the code does, why, and anything surprising or \
wrong. You see only the code shown, not the rest of the file: never describe \
or warn about lines you were not given. Use Markdown. No preamble.")

;;;###autoload
(defun familiar-explain (&optional escalate)
  "Explain the region, the defun at point, or the code around point.
With prefix arg ESCALATE, use the next model tier."
  (interactive "P")
  (pcase-let* ((`(,beg . ,end) (familiar--target-bounds))
               (where (familiar--describe-location beg))
               (code (familiar--fenced (buffer-substring-no-properties beg end)))
               ;; Last: displaying the output can change the current buffer.
               (buf (familiar--output-buffer (concat "Explain " where))))
    (deactivate-mark)
    (familiar-request (format "Explain this code from %s:\n\n%s" where code)
                      :task 'explain :escalate escalate :stream t
                      :system familiar--explain-system
                      :callback (familiar--stream-into buf))))

;;;###autoload
(defun familiar-explain-diagnostic (&optional escalate)
  "Explain the flymake/flycheck diagnostic at point, in context.
With prefix arg ESCALATE, use the next model tier."
  (interactive "P")
  (let ((diags (or (familiar--diagnostics-at-point)
                   (user-error "No diagnostic at point"))))
    (pcase-let* ((`(,beg . ,end) (familiar--target-bounds))
                 (where (familiar--describe-location (point)))
                 (line (line-number-at-pos))
                 (code (familiar--fenced (buffer-substring-no-properties beg end)))
                 ;; Last: displaying the output can change the current buffer.
                 (buf (familiar--output-buffer (concat "Diagnostic in " where))))
      (familiar-request
       (format "In %s the checker reports:\n%s\n\nThe code (point is on line %d):\n\n%s\n\n\
Explain the cause and how to fix it."
               where (mapconcat (lambda (d) (concat "- " d)) diags "\n")
               line code)
       :task 'diagnostic :escalate escalate :stream t
       :system familiar--explain-system
       :callback (familiar--stream-into buf)))))


;;;###autoload
(defun familiar-explain-compilation-error (&optional escalate)
  "Explain the compilation error at point, with the code at its locus.
Works in `compilation-mode' buffers and `compilation-minor-mode' (e.g. the
*run: …* buffers).  With prefix arg ESCALATE, use the next model tier."
  (interactive "P")
  (let* ((message-text
          (buffer-substring-no-properties
           (line-beginning-position)
           (save-excursion
             (let ((start (point)))
               (condition-case nil (compilation-next-error 1)
                 (error (goto-char (point-max))))
               (when (<= (point) start) (goto-char (point-max)))
               (forward-line -1)
               (min (line-end-position)
                    (save-excursion (goto-char start) (forward-line 30) (point)))))))
         (locus (save-window-excursion
                  (save-excursion
                    (condition-case nil (compile-goto-error)
                      (error (user-error "No compilation error at point")))
                    (let ((half (/ familiar-context-lines 2)))
                      (list (familiar--describe-location (point))
                            (line-number-at-pos)
                            (familiar--fenced
                             (buffer-substring-no-properties
                              (save-excursion (forward-line (- half)) (point))
                              (save-excursion (forward-line half) (line-end-position)))))))))
         (buf (familiar--output-buffer (concat "Compilation error in " (car locus)))))
    (familiar-request
     (format "The build reports:\n```\n%s\n```\n\nThe code at %s (error on line %d):\n\n%s\n\n\
Explain the cause and the fix."
             (string-trim message-text) (nth 0 locus) (nth 1 locus) (nth 2 locus))
     :task 'diagnostic :escalate escalate :stream t
     :system familiar--explain-system
     :callback (familiar--stream-into buf))))


;;;; Review

(defconst familiar--review-system
  "You review a diff as a senior engineer. Report only real problems: bugs, \
edge cases, races, security, misleading names, missing tests. One bullet each, \
most severe first, with file and line. If it is fine, say so in one line.")

(defcustom familiar-review-max-chars 60000
  "Diffs longer than this are truncated before review, to bound cost."
  :type 'integer)

;;;###autoload
(defun familiar-review (&optional escalate)
  "Review the staged diff (or, with nothing staged, the unstaged one).
With prefix arg ESCALATE, use the next model tier."
  (interactive "P")
  (let* ((staged (familiar--git "diff" "--cached" "--no-color" "--no-ext-diff"))
         (which (if (string-empty-p (string-trim (or staged ""))) "unstaged" "staged"))
         (diff (if (equal which "staged") staged
                 (familiar--git "diff" "--no-color" "--no-ext-diff"))))
    (when (string-empty-p (string-trim (or diff "")))
      (user-error "No changes to review"))
    (when (> (length diff) familiar-review-max-chars)
      (setq diff (concat (substring diff 0 familiar-review-max-chars)
                         "\n[… truncated by familiar-review-max-chars]")))
    (familiar-request
     (format "Review these %s changes%s:\n\n```diff\n%s\n```" which
             (if-let* ((p (familiar--project-name))) (format " in %s" p) "")
             diff)
     :task 'review :escalate escalate :stream t
     :system familiar--review-system
     :callback (familiar--stream-into
                (familiar--output-buffer (format "Review of %s changes" which))))))


;;;; Fix: proposals as smerge conflicts

(defconst familiar--fix-system
  "You rewrite code. Reply with ONLY the complete replacement for the given \
code, no explanation, no Markdown fences. Keep everything that needs no change \
exactly as it is, including indentation and comments.")

(defun familiar--propose (buf beg end replacement)
  "Show REPLACEMENT for BEG..END of BUF as an smerge conflict and enable smerge."
  (with-current-buffer buf
    (let ((original (buffer-substring-no-properties beg end)))
      (if (string= (string-trim original) (string-trim replacement))
          (message "familiar: no change proposed")
        (undo-boundary)
        (save-excursion
          (goto-char beg)
          (delete-region beg end)
          (insert "<<<<<<< current\n" original
                  (if (string-suffix-p "\n" original) "" "\n")
                  "=======\n" replacement
                  (if (string-suffix-p "\n" replacement) "" "\n")
                  ">>>>>>> familiar\n"))
        (undo-boundary)
        (smerge-mode 1)
        (goto-char beg)
        (message "familiar: proposal inserted; keep it with %s, reject with %s"
                 (substitute-command-keys "\\[smerge-keep-lower]")
                 (substitute-command-keys "\\[smerge-keep-upper]"))))))

;;;###autoload
(defun familiar-fix (instruction &optional escalate)
  "Ask for a fix of the region or defun at point, following INSTRUCTION.
The proposal appears inline as smerge conflict markers.  Defaults to fixing
the diagnostics at point.  With prefix arg ESCALATE, use the next model tier."
  (interactive
   (let ((diags (familiar--diagnostics-at-point)))
     (list (read-string "Fix: " (when diags (concat "Fix: " (string-join diags "; "))))
           current-prefix-arg)))
  (pcase-let* ((`(,beg . ,end) (familiar--target-bounds))
               (buf (current-buffer))
               (beg (copy-marker beg))
               (end (copy-marker end t))
               (where (familiar--describe-location beg)))
    (deactivate-mark)
    (message "familiar: thinking about %s…" where)
    (familiar-request
     (format "%s\n\nCode from %s:\n\n%s" instruction where
             (familiar--fenced (buffer-substring-no-properties beg end)))
     :task 'fix :escalate escalate :system familiar--fix-system
     :callback (lambda (response _info)
                 ;; The buffer may be gone by the time the answer is here.
                 (when (and (stringp response) (buffer-live-p buf))
                   (familiar--propose buf beg end (familiar--unfence response)))
                 (unless (consp response)   ; answered, failed or aborted
                   (set-marker beg nil)
                   (set-marker end nil))))))


;;;; Hand-off to agents

(declare-function agent-shell-buffers "ext:agent-shell" ())
(declare-function agent-shell-insert "ext:agent-shell" (&rest args))
(declare-function claude-code-buffer-name "ext:claude-code-core" ())
(declare-function claude-code-send-string "ext:claude-code-core" (string &optional paste-p))

(defcustom familiar-handoff-targets
  '((agent-shell
     :available (lambda () (and (fboundp 'agent-shell-buffers) (car (agent-shell-buffers))))
     :send (lambda (text)
             (agent-shell-insert :text text :submit t
                                 :shell-buffer (car (agent-shell-buffers)))))
    (claude-code
     :available (lambda () (and (fboundp 'claude-code-buffer-name)
                                ;; Signals "not part of a project" outside one.
                                (when-let* ((name (ignore-errors (claude-code-buffer-name))))
                                  (get-buffer name))))
     :send (lambda (text) (claude-code-send-string text t)))
    (clipboard
     :available always
     :send (lambda (text)
             (kill-new text)
             (message "familiar: hand-off copied; paste it into your agent"))))
  "Where `familiar-handoff' sends context, first available first.
Each entry is (NAME :available PREDICATE :send FUNCTION-OF-TEXT)."
  :type '(repeat (cons symbol plist)))

(defun familiar--relative (file)
  "FILE relative to the current project's root, else abbreviated."
  (if-let* ((pr (project-current)) (root (project-root pr)))
      (file-relative-name file root)
    (abbreviate-file-name file)))

(defun familiar-handoff-context ()
  "Markdown describing what is at point, for an agent that can open files.
The region, else the diagnostics at point, else the compilation error at
point, else the defun or surrounding lines."
  (cond
   ((derived-mode-p 'compilation-mode)
    (let ((msg (buffer-substring-no-properties (line-beginning-position)
                                               (min (point-max)
                                                    (save-excursion (forward-line 8) (point))))))
      (format "The build in `%s` reports:\n```\n%s\n```"
              (abbreviate-file-name default-directory) (string-trim msg))))
   (t
    (pcase-let* ((`(,beg . ,end) (familiar--target-bounds))
                 (file (and buffer-file-name (familiar--relative buffer-file-name)))
                 (diags (familiar--diagnostics-at-point))
                 (where (if file (format "%s:%d-%d" file (line-number-at-pos beg)
                                         ;; A defun's bounds end after its newline.
                                         (line-number-at-pos (max beg (1- end))))
                          (buffer-name))))
      (concat (format "In `%s`" where)
              (when diags
                (concat ", the checker reports:\n"
                        (mapconcat (lambda (d) (concat "- " d)) diags "\n")))
              "\n\n" (familiar--fenced (string-trim-right
                                         (buffer-substring-no-properties beg end))))))))

;;;###autoload
(defun familiar-handoff (instruction &optional choose)
  "Hand the context at point and INSTRUCTION to a running coding agent.
Targets come from `familiar-handoff-targets' (agent-shell, a claude-code
session for this project, else the clipboard for an agent in a terminal).
With prefix arg CHOOSE, pick the target.  Costs nothing here: the agent
does the work."
  (interactive
   (list (read-string "Ask the agent: "
                      (when (familiar--diagnostics-at-point) "Fix this. "))
         current-prefix-arg))
  (let* ((available (seq-filter (lambda (tg) (funcall (plist-get (cdr tg) :available)))
                                familiar-handoff-targets))
         (target (if (and choose (cdr available))
                     (assq (intern (completing-read "Hand off to: "
                                                    (mapcar #'car available) nil t))
                           available)
                   (car available)))
         (text (concat (string-trim instruction) "\n\n" (familiar-handoff-context))))
    (deactivate-mark)
    (funcall (plist-get (cdr target) :send) text)
    (message "familiar: handed to %s" (car target))
    (car target)))

;;;; Naming buffers

(defconst familiar--name-system
  "You name Emacs buffers after their contents. Reply with exactly two \
lines: 1. a short buffer name: lowercase words joined by hyphens, with the \
file extension that fits the major mode (e.g. nix-flake-notes.org); 2. a \
file path to save it under, inside the given project directory if there is \
one, else under ~/. No other text.")

(defun familiar--name-suggestion (callback)
  "Ask for a name and path for this buffer; call CALLBACK with (NAME . PATH)."
  (let ((text (buffer-substring-no-properties
               (point-min) (min (point-max) (+ (point-min) 6000)))))
    (familiar-request
     (format "Major mode: %s\nCurrent name: %s\nProject directory: %s\n\nContents:\n%s"
             major-mode (buffer-name)
             (or (and (fboundp 'project-current) (project-current)
                      (abbreviate-file-name (project-root (project-current))))
                 "none")
             (familiar--fenced text))
     :task 'name :system familiar--name-system
     :callback (lambda (response _info)
                 (when (stringp response)
                   (let ((lines (split-string (string-trim response) "\n" t "[ \t`]+")))
                     (when lines
                       (funcall callback (cons (car lines) (cadr lines))))))))))

;;;###autoload
(defun familiar-rename-buffer (&optional save)
  "Rename this buffer; a name suggested from its contents fills in as you wait.
Type your own and the suggestion stays out of the way.  With prefix arg SAVE,
then offer to save it under a suggested path."
  (interactive "P")
  (let* ((buf (current-buffer))
         (suggestion nil)
         (mb nil)
         (answered nil)
         (name
          (minibuffer-with-setup-hook
              (lambda ()
                (setq mb (current-buffer))
                (with-current-buffer buf
                  (familiar--name-suggestion
                   (lambda (s)
                     (setq suggestion s)
                     ;; Only into an untouched prompt, and only this one:
                     ;; Emacs uses the same minibuffer again for the next
                     ;; prompt, so a late suggestion once landed in M-x.
                     (when (and (not answered)
                                (buffer-live-p mb) (minibufferp mb t)
                                (string-empty-p (with-current-buffer mb
                                                  (minibuffer-contents-no-properties))))
                       (with-current-buffer mb
                         (insert (car s))
                         (when-let* ((w (get-buffer-window mb t)))
                           (set-window-point w (point-max)))))))))
            (unwind-protect
                (read-string (format "Rename %s to (suggestion on its way): " (buffer-name)))
              (setq answered t)))))
    (unless (string-blank-p name)
      (rename-buffer name t))
    (when save
      (write-file (read-file-name "Save as: " nil nil nil
                                  (or (and suggestion (cdr suggestion)
                                           (expand-file-name (cdr suggestion)))
                                      (buffer-name)))))))

;;;; Commit messages

(defconst familiar--commit-system
  "You write git commit messages. Follow the repository's style exactly as \
shown by its recent subjects (e.g. Conventional Commits, scopes, casing, \
language). Subject at most 72 characters, imperative. Add a body, wrapped at \
72, only when the why is not obvious from the subject. Instructions from the \
author, if there are any, come before all of this. Reply with only the \
message.")

(defconst familiar--commit-system-thorough
  "You write git commit messages, thoroughly. Follow the repository's style \
as its recent subjects and messages show it (e.g. Conventional Commits, \
scopes, casing, language, trailers). A subject of at most 72 characters, \
imperative; then a body wrapped at 72 that says what changes and why, \
grouped by concern and not by file, and what a reviewer or a later reader \
has to know: changed behaviour, migrations, risks, what was left out. Write \
from what the changes do, not from the names of the files; don't retell the \
diff line by line. Look before you write, where the diff alone doesn't say \
what a change is for or how this repository words such a change: git_log \
shows earlier commits (also of one file), git_show one commit, read_file a \
file as it will be committed. Instructions from the author, if there are \
any, come before all of this. Reply with only the message.")

(defun familiar--git (&rest args)
  "Output of git with ARGS, or nil if it fails."
  (with-temp-buffer
    (when (zerop (apply #'process-file "git" nil t nil args))
      (buffer-string))))

(defvar familiar-commit-diff-args '("--cached")
  "What `git diff' is given to see what a commit message is about.
What is staged; let-bound to (\"HEAD\") for a commit of everything changed.")

;;;;; What a thorough message's model may look up

(defconst familiar--commit-lookup-max 40000
  "Characters one look-up returns at most.")

(defun familiar--commit-path (path)
  "PATH if it names something inside the repository, relative to its root.
Else an error: absolute, leading out of it, or an option in disguise."
  (if (and (stringp path) (not (string-empty-p path))
           (not (file-name-absolute-p path))
           (not (string-prefix-p "-" path))
           (not (member ".." (split-string path "/"))))
      path
    (error "Not a path inside the repository: %s" path)))

(defun familiar--commit-cut (text)
  "TEXT, cut at `familiar--commit-lookup-max' characters, saying so."
  (cond ((null text) "Error: git could not show that")
        ((> (length text) familiar--commit-lookup-max)
         (concat (substring text 0 familiar--commit-lookup-max) "\n[… cut]"))
        (t text)))

(declare-function gptel-make-tool "gptel-request" (&rest slots))

(defun familiar--commit-tools (root staged)
  "Tools to look into the repository at ROOT with, read-only: a list.
STAGED: files are read as staged (what a plain commit takes); else as they
are in the working tree."
  (let ((in-root (lambda (function)
                   (lambda (&rest args)
                     (let ((default-directory root))
                       (condition-case err (apply function args)
                         (error (format "Error: %s" (error-message-string err)))))))))
    (list
     (gptel-make-tool
      :name "git_log"
      :description "Earlier commits, newest first: hash, date, author and the whole message of each. With a path, those that touched it."
      :args '((:name "count" :type integer :optional t
               :description "How many (default 10, at most 50)")
              (:name "path" :type string :optional t
               :description "A file or directory, relative to the repository's root"))
      :category "familiar-commit"
      :function
      (funcall in-root
               (lambda (&optional count path)
                 (familiar--commit-cut
                  (apply #'familiar--git "log" "--no-color" "--date=short"
                         "-n" (number-to-string
                               (max 1 (min 50 (if (integerp count) count 10))))
                         "--format=commit %h  %ad  %an%n%B"
                         (and path (not (equal path ""))
                              (list "--" (familiar--commit-path path))))))))
     (gptel-make-tool
      :name "git_show"
      :description "One earlier commit: its message, the files it changed and its diff. With a path, only that file's part."
      :args '((:name "commit" :type string
               :description "A hash (4 to 40 hex digits) as git_log shows it, or HEAD, HEAD~1, …")
              (:name "path" :type string :optional t
               :description "A file, relative to the repository's root"))
      :category "familiar-commit"
      :function
      (funcall in-root
               (lambda (commit &optional path)
                 (unless (and (stringp commit)
                              (string-match-p
                               "\\`\\(?:[0-9a-fA-F]\\{4,40\\}\\|HEAD\\(?:~[0-9]\\{1,4\\}\\)?\\)\\'"
                               commit))
                   (error "Not a commit: a hash, HEAD or HEAD~N"))
                 (familiar--commit-cut
                  (apply #'familiar--git "show" "--no-color" "--no-ext-diff" "--stat" "--patch"
                         commit
                         (and path (not (equal path ""))
                              (list "--" (familiar--commit-path path))))))))
     (gptel-make-tool
      :name "read_file"
      :description "A file of the repository as it will be committed, whole or some lines of it."
      :args '((:name "path" :type string
               :description "The file, relative to the repository's root")
              (:name "start" :type integer :optional t :description "First line (default 1)")
              (:name "end" :type integer :optional t :description "Last line (default: the last)"))
      :category "familiar-commit"
      :function
      (funcall in-root
               (lambda (path &optional start end)
                 (let* ((path (familiar--commit-path path))
                        (text (if staged
                                  (familiar--git "show" (concat ":" path))
                                (and (file-regular-p path)
                                     ;; A link may lead out of the repository.
                                     (file-in-directory-p (file-truename path) root)
                                     (with-temp-buffer
                                       (insert-file-contents path)
                                       (buffer-string))))))
                   (unless text (error "No such file in the repository: %s" path))
                   (when (or (integerp start) (integerp end))
                     (let ((lines (split-string text "\n")))
                       (setq text (string-join
                                   (seq-subseq lines
                                               (max 0 (1- (or start 1)))
                                               (min (length lines) (or end (length lines))))
                                   "\n"))))
                   (familiar--commit-cut text))))))))

(defun familiar--commit-prompt (diff style &optional rationale instructions messages)
  "What a commit message's model is given.
DIFF is what is committed and STYLE the recent subjects.  RATIONALE is why
the change was made and INSTRUCTIONS how the message is to be written,
both in the author's words; MESSAGES are recent messages, whole."
  (concat
   (format "Recent commit subjects (house style):\n%s\n" (or style ""))
   (if (and messages (not (string-blank-p messages)))
       (format "The last commit messages, whole (their tone, length and trailers):\n%s\n"
               messages)
     "")
   (if instructions
       (format "Instructions from the author for this message (where they differ from \
the house style, they hold):\n%s\n\n" instructions)
     "")
   (if rationale
       (format "Why the change was made, from its author (the message says so, \
in the house style):\n%s\n\n" rationale)
     "")
   "Staged diff:\n"
   (if (> (length diff) familiar-commit-max-diff-chars)
       (concat (substring diff 0 familiar-commit-max-diff-chars)
               "\n[… the diff is cut here; the summary of files above it is whole]")
     diff)))

(defun familiar--commit-instructions (&optional once)
  "The standing `familiar-commit-instructions' and those given ONCE, or nil."
  (let ((all (seq-remove (lambda (text) (or (null text) (string-blank-p text)))
                         (list familiar-commit-instructions once))))
    (and all (mapconcat #'string-trim all "\n"))))

;;;###autoload
(defun familiar-commit-message (&optional escalate rationale instructions thorough)
  "Write the commit message for what is staged into this buffer.
Meant for git-commit buffers (magit's COMMIT_EDITMSG).  With prefix arg
ESCALATE, use the next model tier.  RATIONALE (a string) is why the change
was made, in your words: what the diff can't show.  INSTRUCTIONS (a
string) say how to write this one message, on top of
`familiar-commit-instructions'.  THOROUGH: an elaborate message, from a
model one tier higher that is shown recent messages whole and may look
into earlier commits and the files themselves before it writes; nil: as
`familiar-commit-thorough' says; the symbol `quick': not thoroughly."
  (interactive "P")
  (let* ((thorough (if (eq thorough 'quick) nil
                     (or thorough familiar-commit-thorough)))
         (diff (apply #'familiar--git "diff" "--stat" "--patch" "--no-color"
                      "--no-ext-diff" familiar-commit-diff-args))
         (style (familiar--git "log" "-n" (number-to-string familiar-commit-style-samples)
                               "--format=%s"))
         (messages (and thorough (> familiar-commit-style-messages 0)
                        (familiar--git "log" "-n"
                                       (number-to-string familiar-commit-style-messages)
                                       "--format=%B%n----")))
         (root (and thorough
                    (when-let* ((top (familiar--git "rev-parse" "--show-toplevel")))
                      (file-name-as-directory (string-trim top)))))
         (buf (current-buffer)))
    (when (string-empty-p (string-trim (or diff "")))
      (user-error "Nothing staged"))
    (message (if thorough "familiar: reading the changes; the message takes a moment…"
               "familiar: writing commit message…"))
    (familiar-request
     (familiar--commit-prompt diff style rationale
                              (familiar--commit-instructions instructions) messages)
     :task 'commit :escalate (or escalate thorough)
     :system (if thorough familiar--commit-system-thorough familiar--commit-system)
     :effort (and thorough 'medium)
     :reads (and root (require 'gptel nil t)
                 (familiar--commit-tools root (equal familiar-commit-diff-args '("--cached"))))
     :callback (lambda (response _info)
                 (when (and (stringp response) (buffer-live-p buf))
                   (with-current-buffer buf
                     (save-excursion
                       (goto-char (point-min))
                       (insert (string-trim (familiar--unfence response)) "\n"))
                     (message "familiar: message written")))))))

;;;; The manual

(defun familiar--info-file ()
  "The manual next to this library (doc/familiar.info), or nil.
A package manager installs it where Info finds it; this is for a checkout
on the `load-path', whose files may be links into it."
  (when-let* ((library (locate-library "familiar"))
              (dir (file-name-directory (file-truename library))))
    (seq-find #'file-readable-p
              (list (expand-file-name "doc/familiar.info" dir)
                    (expand-file-name "familiar.info" dir)))))

;;;###autoload
(defun familiar-info ()
  "Read familiar's manual in Info."
  (interactive)
  (info (or (familiar--info-file) "(familiar)")))

(provide 'familiar)
;;; familiar.el ends here
