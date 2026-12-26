;;; horizon-report.el --- What the numbers say, written in depth by the model  -*- lexical-binding: t; -*-

;;; Commentary:

;; The analytics view has tables Horizon reckons itself.  Under them stands
;; a report the model composes for this learner from the parts of the
;; library: what stands out, charts of how it went, a forecast one can move
;; with a slider, facts, a drawn scene.  An agent writes it with tools: it
;; reads the numbers and the log (the tools of the insights), reckons with
;; the calculator, and hands the report in as a tree of parts, which is
;; checked; what does not hold comes back with what is wrong.
;;
;; A report is a file under reports/ in the state directory, so it is there
;; without the model, earlier ones stay, and strata has every state.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-ui)
(require 'horizon-insight)

(declare-function horizon-views-refresh "horizon-views")
(declare-function horizon-ask "horizon-ask")
(declare-function horizon-prompt-read "horizon-prompt")
(declare-function horizon-model-id "horizon-author")
(declare-function gptel-make-tool "gptel")
(declare-function gptel-tool-name "gptel")
(declare-function familiar-agent-available-p "familiar-agent")
(declare-function familiar-agent-start "familiar-agent")
(declare-function familiar-agent-prompt "familiar-agent")
(declare-function familiar-agent-stop "familiar-agent")
(declare-function familiar-agent-tools-offer "familiar-agent-tools")
(declare-function familiar-agent-tools-options "familiar-agent-tools")
(declare-function familiar-agent-tools-names "familiar-agent-tools")
(declare-function familiar-agent-tools-withdraw "familiar-agent-tools")
(declare-function strata-record-file "strata-record")
(defvar familiar-agent-transport)
(defvar horizon-effort)
(defvar horizon-author--expressions)
(defvar horizon-views--current)
(defvar horizon-home-buffer)
(defvar horizon--home-shown)

(defcustom horizon-report-after 3
  "Days after which the report on the analytics view is written anew by itself.
That happens when the view is opened, the newest report is older than this
and something was answered since.  nil: only when you ask for it."
  :type '(choice (const :tag "Only on request" nil) integer) :group 'horizon)

(defvar horizon-report--busy nil "While a report is written: (SINCE . WISH).")
(defvar horizon-report--shown nil "The file of the earlier report that is shown, or nil for the newest.")
(defvar horizon-report--taken nil "The report the agent handed in during this turn, or nil.")

;;;; Kept

(defun horizon-report-directory () "Where reports are kept." (expand-file-name "reports/" horizon-state-directory))

(defun horizon-report-files ()
  "The files of the reports, the newest first."
  (let ((directory (horizon-report-directory)))
    (and (file-directory-p directory) (nreverse (directory-files directory t "\\.eld\\'")))))

(defun horizon-report-read (file)
  "The report in FILE: a plist :time :tree :answers :wish :model :seconds, or nil."
  (when (and file (file-readable-p file))
    (let ((report (with-temp-buffer
                    (insert-file-contents file)
                    (ignore-errors (read (current-buffer))))))
      (and (consp report) (plist-get report :tree) report))))

(defun horizon-report--keep (tree wish seconds)
  "Keep TREE as the newest report, asked for with WISH, written in SECONDS."
  (let* ((now (float-time))
         (stamp now)
         (file nil)
         (print-length nil) (print-level nil) (coding-system-for-write 'utf-8-unix))
    (make-directory (horizon-report-directory) t)
    ;; Two in one second: neither takes the other's place.
    (while (file-exists-p
            (setq file (expand-file-name (format-time-string "%Y%m%d-%H%M%S.eld" stamp)
                                         (horizon-report-directory))))
      (setq stamp (1+ stamp)))
    (write-region (prin1-to-string
                   (list :time now :tree tree :wish wish :seconds seconds
                         :answers (plist-get (horizon-insight-facts) :answers-all)
                         :model (ignore-errors (format "%s" (horizon-model-id)))))
                  nil file nil 'silent)
    (when (fboundp 'strata-record-file)
      (ignore-errors (strata-record-file file '(:author agent :name "horizon"))))
    (horizon-log :what 'composed :kind 'report :seconds seconds)
    file))

;;;; The agent

(defun horizon-report--system ()
  "What the agent that writes the report is told once."
  (concat
   "You write a report on one learner's own learning in Horizon, a learning environment inside Emacs. It stands on their analytics view, under tables Horizon reckons itself, and is read by them alone. It says what the tables cannot: what stands out, how it developed, what it means, what is to be expected.

You do not answer in text: nobody reads it. Work with your tools:
- horizon_numbers: every number Horizon has about this learner. horizon_log: the events themselves. Read both before you write.
- reckon: a calculator. Every number you show that you did not read is reckoned with it, never in your head.
- report_check: checks a draft and says what is wrong. report_write: hands the report in; it is refused with what is wrong until it holds. Hand in once.

The report is one tree of the parts of the catalog below, as JSON: {\"type\": \"stack\", \"children\": [ … ]}. A node is {\"type\": NAME, \"id\": optional, …its properties…, \"children\": [nodes] for parts that hold children}.

What makes it good:
- Four to seven sections, each a heading of level 3 and what belongs to it. Begin with the one thing that matters most right now.
- Show, do not only tell: a chart for a development, a heat for when in the week or day, a plot for a curve, a table only for what is looked up. One sentence says what to look at. Every figure's numbers are read or reckoned.
- A forecast the learner can move: a slider (say, answers a day, or days a week) and a stat or a text whose value follows it by an expression. Say what the forecast assumes.
- One scene: a drawing that pictures where the learner stands (a path, a garden, a mountain: yours to choose), with two or three frames so that it moves a little. It carries a number of theirs, not decoration alone.
- Facts in callouts, and one or two that are simply curious (the hour of the fastest answer, the longest row of right answers): true ones from the log, marked as what they are.
- What to do next, concretely, in one short list.
- Honest about small numbers: with a handful of answers say that it is a first look, and write less. Never invent data. No praise, no blame, no exclamation marks.
- 250 to 600 words to read, figures not counted.

"
   horizon-author--expressions
   "\n\n# The catalog of parts\n\n"
   (horizon-ui-catalog '(layout text input figure))))

(defun horizon-report--bare (node)
  "The first value in NODE that reads as an expression but is not marked as one."
  (when (and (consp node) (keywordp (car node)))
    (or (cl-loop for (_ value) on (plist-get node :props) by #'cddr
                 thereis (and (consp value) (stringp (car value)) (cdr value)
                              (member (car value) '("state" "var" "+" "-" "*" "/" "round" "if" "pow" "format"
                                                    "min" "max" "floor" "ceil" "concat" "=" "<" ">"))
                              (or (member (car value) '("state" "var")) (seq-some #'consp (cdr value)))
                              (format "%S" value)))
        (seq-some #'horizon-report--bare (plist-get node :children)))))

(defun horizon-report--checked (json)
  "The report written as JSON checked: (TREE) or (nil . WHAT-IS-WRONG)."
  (condition-case err
      (pcase-let* ((`(,tree . ,problems) (horizon-ui-check (horizon-ui-read-json (format "%s" json)))))
        (cond ((null tree) (cons nil "It is no part of the catalog. Begin with {\"type\": \"stack\", \"children\": [ … ]}."))
              (problems
               (cons nil (concat "Not sound yet:\n"
                                 (mapconcat (lambda (problem) (format "- %s: %s" (car problem) (cdr problem)))
                                            (seq-take problems 20) "\n"))))
              ((horizon-ui-exercises tree) (cons nil "A report asks nothing of the learner: leave exercises out."))
              ((horizon-report--bare tree)
               (cons nil (format "%s is a bare array and would be shown as it stands. A value that follows others is written {\"expr\": [ … ]}."
                                 (horizon-report--bare tree))))
              (t (list tree))))
    (error (cons nil (format "It does not read as JSON: %s" (error-message-string err))))))

(defun horizon-report-tool-check (json)
  "What the agent is told of the draft JSON."
  (pcase (horizon-report--checked json)
    (`(nil . ,wrong) wrong)
    (_ "Sound. Hand it in with report_write.")))

(defun horizon-report-tool-write (json)
  "Take the report JSON from the agent, if it holds; what it is told."
  (pcase (horizon-report--checked json)
    (`(nil . ,wrong) (concat "Not taken. " wrong))
    (`(,tree) (setq horizon-report--taken tree) "Taken. End your turn with one short line.")))

(defun horizon-report--tools ()
  "The tools of the agent that writes the report."
  (when (and (require 'gptel nil t) (fboundp 'gptel-make-tool))
    (append
     (seq-filter (lambda (tool) (member (gptel-tool-name tool) '("horizon_numbers" "horizon_log" "reckon")))
                 (horizon-insight-tools))
     (list
      (gptel-make-tool :name "report_check" :category "horizon" :function #'horizon-report-tool-check
                       :description "Check a draft of the report: says what is wrong, or that it is sound"
                       :args '((:name "json" :type string :description "The report as JSON, one tree of parts")))
      (gptel-make-tool :name "report_write" :category "horizon" :function #'horizon-report-tool-write
                       :description "Hand the report in; refused with what is wrong until it holds"
                       :args '((:name "json" :type string :description "The report as JSON, one tree of parts")))))))

(defun horizon-report--agent (wish done)
  "Have the agent write a report, with WISH if the learner said one.
DONE is called with the tree, or nil and a word on why there is none."
  (unless (and (require 'familiar-agent nil t) (familiar-agent-available-p))
    (error "The agent backend of familiar is not available"))
  (require 'familiar-agent-tools)
  (require 'horizon-author)
  (let* ((tools (or (horizon-report--tools) (error "The tools of the report need gptel")))
         (offer (familiar-agent-tools-offer tools :confirm nil))
         (session (familiar-agent-start
                   :model (format "%s" (horizon-model-id)) :effort horizon-effort
                   :system (horizon-report--system) :owner 'horizon-report
                   :directory horizon-state-directory
                   :options (append (familiar-agent-tools-options familiar-agent-transport offer)
                                    (list :allowed-tools (familiar-agent-tools-names offer)
                                          :persist nil :name "Horizon: report"))))
         (started (float-time))
         (end (lambda ()
                (ignore-errors (familiar-agent-stop session))
                (ignore-errors (familiar-agent-tools-withdraw offer)))))
    (setq horizon-report--taken nil)
    (familiar-agent-prompt
     session
     (concat "Write the report now."
             (if (and wish (not (string-blank-p wish)))
                 (format "\n\nThe learner asks for this in particular: %s" wish) "")
             (if-let* ((before (horizon-report-read (car (horizon-report-files)))))
                 (format-time-string "\n\nThe report before this one was written %F; say what changed since, where the numbers show it."
                                     (plist-get before :time))
               ""))
     (lambda (event)
       (pcase (plist-get event :type)
         ('done
          (let ((tokens (plist-get event :tokens)))
            (horizon-log :what 'request :purpose "report" :ok (and horizon-report--taken t)
                         :model (or (plist-get event :model) (horizon-model-id))
                         :seconds (or (plist-get event :seconds) (- (float-time) started))
                         :input (plist-get tokens :input) :output (plist-get tokens :output)
                         :cached (plist-get tokens :cached) :equivalent (plist-get event :equivalent)))
          (funcall end)
          (funcall done horizon-report--taken (unless horizon-report--taken "the model handed in no report")))
         ('error (funcall end) (funcall done nil (format "%s" (or (plist-get event :message) "the request failed")))))))))

(defvar horizon-report-agent-function #'horizon-report--agent
  "What has a report written: called with WISH and DONE.
DONE takes the tree of the report, or nil and a word on why there is none.")

(defun horizon-report--redraw ()
  "Draw the analytics view again, if it is the one that is shown."
  (when-let* (((eq (bound-and-true-p horizon-views--current) 'horizon-analytics))
              (buffer (get-buffer horizon-home-buffer))
              ((not (buffer-local-value 'horizon--home-shown buffer))))
    (horizon-views-refresh)))

;;;###autoload
(defun horizon-report-write (&optional wish)
  "Have the report of the analytics view written anew, with WISH if given.
It is written beside your work; the view shows it when it is there."
  (interactive)
  (if horizon-report--busy (message "Horizon: a report is being written already")
    (let ((started (float-time)))
      (setq horizon-report--busy (cons started wish) horizon-report--shown nil)
      (condition-case err
          (funcall horizon-report-agent-function wish
                   (lambda (tree &optional why)
                     (setq horizon-report--busy nil)
                     (if tree (horizon-report--keep tree wish (round (- (float-time) started)))
                       (message "Horizon: no report was written: %s" (or why "nothing came")))
                     (run-at-time 0 nil #'horizon-report--redraw)))
        (error (setq horizon-report--busy nil)
               (message "Horizon: no report is written: %s" (error-message-string err)))))))

(defun horizon-report--due-p ()
  "Non-nil if a report should be written by itself now."
  (and horizon-report-after (not horizon-report--busy)
       ;; A batch Emacs asks the model for nothing by itself.
       (or (not noninteractive) (not (eq horizon-report-agent-function #'horizon-report--agent)))
       (let ((answers (plist-get (horizon-insight-facts) :answers-all))
             (newest (horizon-report-read (car (horizon-report-files)))))
         (and (>= answers 10)
              (or (null newest)
                  (and (> (- (float-time) (plist-get newest :time)) (* 86400 horizon-report-after))
                       (> answers (or (plist-get newest :answers) 0))))))))

;;;; On the analytics view

(defun horizon-report--apart (node)
  "NODE with the ids it was given by the check set apart from the view's.
Ids the model chose stay: values that follow others name them."
  (if (not (and (consp node) (keywordp (car node)))) node
    (let ((copy (copy-sequence node))
          (id (plist-get node :id)))
      (when (and (stringp id) (string-match-p (format "\\`%s-[0-9]+\\'" (plist-get node :type)) id))
        (setq copy (plist-put copy :id (concat "report-" id))))
      (when (plist-get node :children)
        (setq copy (plist-put copy :children (mapcar #'horizon-report--apart (plist-get node :children)))))
      copy)))

(defun horizon-report-emit (what &rest arguments)
  "Do WHAT the learner asked of the report: `write', `words', `show', `ask'.
ARGUMENTS belong to it: for `show' the file of an earlier report, or nil."
  (pcase what
    ('write (horizon-report-write) (horizon-report--redraw))
    ('words (require 'horizon-prompt)
            (horizon-report-write (horizon-prompt-read "What the report should look at: "))
            (horizon-report--redraw))
    ('show (setq horizon-report--shown (car arguments)) (horizon-views-refresh))
    ('ask (require 'horizon-ask)
          (horizon-ask
           (list :node "horizon-report" :title "The analytics view"
                 :info "how learning goes, in numbers"
                 :text (concat "The learner looks at the analytics view of Horizon and asks about what it shows. "
                               "The numbers behind it:\n" (horizon-insight-numbers-words)))))))

(defun horizon-report-nodes ()
  "What the analytics view shows of the report: a list of parts."
  (when (and (null horizon-report--busy) (horizon-report--due-p))
    (horizon-report-write))
  (let* ((files (horizon-report-files))
         (file (or (and horizon-report--shown (member horizon-report--shown files) horizon-report--shown)
                   (car files)))
         (report (horizon-report-read file)))
    `((:type heading :props (:level 2 :text "In depth"))
      ,@(cond
         (horizon-report--busy
          `((:type activity :props (:label "The report is being written" :since ,(car horizon-report--busy)
                                    :usual 120
                                    :info "An agent reads your numbers and the log, reckons, and composes the report from the parts of the library"))))
         ((null report)
          '((:type text :props (:tone dim :text "A report the model composes for you from these numbers: what stands out, how it developed, a forecast to move, facts. It asks the model once; the report is kept and is there without it afterwards.")))))
      ,@(when report
          `((:type text
             :props (:tone dim
                     :text ,(format "Written %s by %s from %d answers%s.%s"
                                    (format-time-string "%F %R" (plist-get report :time))
                                    (or (plist-get report :model) "the model") (or (plist-get report :answers) 0)
                                    (if (plist-get report :seconds) (format ", in %d s" (plist-get report :seconds)) "")
                                    (if (and (plist-get report :wish) (not (string-blank-p (plist-get report :wish))))
                                        (format " Asked for: %s." (string-remove-suffix "." (plist-get report :wish)))
                                      ""))))
            ,(horizon-report--apart (plist-get report :tree))))
      (:type row :children
       ((:type button :props (:label ,(if report "Write it anew" "Have it written") :action (emit report write)
                              :info "Asks the model once; it reads the numbers and the log with tools. The report before is kept"))
        (:type button :props (:label "In your words…" :tone plain :action (emit report words)
                              :info "Say what the report should look at: one course, the reviews, the evenings"))
        (:type button :props (:label "Ask about this view" :tone plain :action (emit report ask)
                              :info "Asks the tutor; it is told every number behind this view"))))
      ,@(when (cdr files)
          `((:type fold :props (:label ,(format "Earlier reports: %d" (1- (length files))))
             :children
             ((:type row :children
               ,(mapcar (lambda (other)
                          (let ((time (plist-get (horizon-report-read other) :time)))
                            `(:type button
                              :props (:label ,(if time (format-time-string "%F %R" time) (file-name-base other))
                                      :tone ,(if (equal other file) 'good 'plain)
                                      :action (emit report show ,other)))))
                        (seq-take files 12))))))))))

(provide 'horizon-report)
;;; horizon-report.el ends here
