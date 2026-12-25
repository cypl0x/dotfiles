;;; lisp/+analytics-overview-data.el --- What the overview says of each analytics page -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; For `+overview/analytics' (+analytics-overview.el).  Every page's own
;; functions work out its figures and suggestions, so the overview never
;; says something else than the page; that takes some seconds in all and
;; is done here, in an Emacs of its own.  It prints one record a line, as
;; each page is done:
;;
;;   emacs -Q --batch -l +analytics-overview-data.el \
;;         --eval SETTINGS -f +overview-data-batch
;;
;; A record is a plist:
;;   :page         the page's id in `+analytics-pages'
;;   :time         when it was worked out
;;   :as-of        when its data was read, if that is not the same
;;   :file         the file it is about, for a page that can show several
;;   :note         a few words about the data (which session, how old)
;;   :figures      a list of plists (`+overview-data-figure')
;;   :rows         what there is by day: (ID LABEL UNIT ((DAY . VALUE) …))
;;   :keep         figures without a past of their own: (ID LABEL UNIT VALUE);
;;                 the overview notes them once a day and makes the row
;;   :alerts       sentences about what should not wait
;;   :suggestions  plists :id :impact :title :why, as the page has them
;;   :dismissed    the file with the ids dismissed on the page
;;   :error        what went wrong, instead of all this
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defconst +overview-data--directory
  (file-name-directory (or load-file-name buffer-file-name default-directory))
  "Where this file is.")

(defvar +overview-data-days 7 "The figures are of so many days, beside as many before.")
(defconst +overview-data-row-days 60 "So many days are given by day.")

(defvar +usage-analytics-days)
(defvar +usage-analytics-suggestions-file)
(defvar +prompt-sessions-dismissed-file)
(defvar +prompt-sessions-file)
(defvar +prose-analytics-dismissed-file)
(defvar +prose-index-file)
(defvar +vault-contained-dismissed-file)
(defvar +claude-md-global-file)
(defvar familiar-budget)
(declare-function +usage-analytics--events "+usage-analytics" ())
(declare-function +usage-analytics-active "+usage-analytics" (events))
(declare-function +usage-analytics-days "+usage-analytics" (active))
(declare-function +usage-analytics-typing-p "+usage-analytics" (command))
(declare-function +usage-analytics-invoked-by "+usage-analytics" (keys))
(declare-function +usage-analytics-suggestions "+usage-analytics" (events &optional cancelled))
(declare-function +usage--events-merged "+usage" ())
(declare-function +datapass--history "+desktop" ())
(declare-function +datapass--forecast "+desktop" (history))
(declare-function +datapass-traffic-days "+datapass-traffic" (&optional days))
(declare-function +datapass-analytics--insights "+datapass-analytics" (data history days-data))
(declare-function +prompt-sessions-prompts "+prompt-sessions" (&optional since projects))
(declare-function +prompt-sessions-suggestions "+prompt-sessions" (prompts))
(declare-function +prompt-sessions--index "+prompt-sessions" ())
(declare-function +prompt-sessions--stale "+prompt-sessions" (table))
(declare-function +prompt-sessions--sum "+prompt-sessions" (key prompts))
(declare-function +prompt-sessions--share "+prompt-sessions" (predicate prompts))
(declare-function +prompt-sessions--corrected-p "+prompt-sessions" (prompt))
(declare-function +prompt-sessions-batch "+prompt-sessions" ())
(declare-function +session-analytics--duration "+session-analytics" (seconds))
(declare-function familiar-analytics--requests "ext:familiar-analytics" (&optional since))
(declare-function familiar-analytics--view "ext:familiar-analytics" (requests))
(declare-function familiar-analytics--viewed "ext:familiar-analytics" (reqs view))
(declare-function familiar-analytics--failed-p "ext:familiar-analytics" (r))
(declare-function familiar-analytics--figures "ext:familiar-analytics" (reqs all))
(declare-function familiar-analytics--impact "ext:familiar-analytics" (insight))
(declare-function familiar-analytics--req-time "ext:familiar-analytics" (r))
(declare-function familiar-analytics--req-cost "ext:familiar-analytics" (r))
(declare-function familiar-analytics-limits "ext:familiar-analytics" (&optional now))
(declare-function familiar-analytics-insights "ext:familiar-analytics" (reqs all figures))
(declare-function familiar-analytics-more-insights "ext:familiar-analytics" (reqs before))
(declare-function familiar-analytics-plan-insights "ext:familiar-analytics" (requests reqs))
(declare-function +claude-md--marks "+claude-md" (file))
(declare-function +claude-md-events "+claude-md-data" (&optional root progress))
(declare-function +claude-md-analyse "+claude-md-data" (file text root events &optional now))
(declare-function +claude-md-suggestions "+claude-md-data" (result))
(declare-function +prose-analytics-many-data "+prose-analytics" (scope source &optional days))
(declare-function +vault-contained-read "+vault-contained" (&optional files))
(declare-function +vault-contained-degree "+vault-contained" (data))
(declare-function +vault-contained-suggestions "+vault-contained" (data))
(declare-function +vault-contained--in "+vault-contained" (items kind &rest states))

;;;; Shared

(defun +overview-data--load (&rest names)
  "Load the libraries NAMES from beside this file, each once."
  (dolist (name names)
    (unless (featurep (intern (file-name-nondirectory name)))
      (load (expand-file-name name +overview-data--directory) nil t))))

(cl-defun +overview-data-figure (id value text label &key before good points floor)
  "A figure ID: its VALUE, as TEXT, and LABEL, what it is.
BEFORE is the value of the time before, nil if not known.  GOOD, `up' or
`down', says which way is better.  With POINTS the two are percentages and
compared in points.  A change below FLOOR is too small to speak of."
  (list :id id :value value :text text :label label :before before :good good :points points :floor floor))

(defun +overview-data--ago (days)
  "The time DAYS days ago, in seconds."
  (- (float-time) (* 86400.0 days)))

(defun +overview-data--by-day (items time &optional value)
  "ITEMS by day: ((DAY . SUM) …), oldest first.
TIME gives an item's time in seconds, VALUE what it counts (default 1)."
  (let ((table (make-hash-table :test #'equal)) (from (+overview-data--ago +overview-data-row-days)) out)
    (dolist (item items)
      (let ((at (funcall time item)))
        (when (> at from)
          (cl-incf (gethash (format-time-string "%F" at) table 0) (if value (funcall value item) 1)))))
    (maphash (lambda (day sum) (push (cons day sum) out)) table)
    (sort out (lambda (a b) (string< (car a) (car b))))))

(defun +overview-data--split (items time)
  "ITEMS of the range and those of the range before it: (NOW . BEFORE)."
  (let* ((days +overview-data-days) (from (+overview-data--ago days)) (before (+overview-data--ago (* 2 days))) now then)
    (dolist (item items)
      (let ((at (funcall time item)))
        (cond ((>= at from) (push item now)) ((>= at before) (push item then)))))
    (cons (nreverse now) (nreverse then))))

(defun +overview-data--plain (suggestions)
  "SUGGESTIONS without what cannot be printed and read again."
  (mapcar (lambda (s)
            (list :id (format "%s" (plist-get s :id)) :impact (plist-get s :impact)
                  :title (substring-no-properties (plist-get s :title))
                  :why (mapcar (lambda (why) (substring-no-properties why)) (ensure-list (plist-get s :why)))))
          suggestions))

(defun +overview-data--insights (insights &optional impact)
  "INSIGHTS, a list of (LEVEL TITLE TEXT …), as suggestions.
IMPACT gives an insight's worth.  Those of the level `info' ask for nothing
and are left out."
  (cl-loop for insight in insights
           for (level title text) = insight
           unless (eq level 'info)
           ;; The figures in a title change every day, the thing does not.
           collect (list :id (replace-regexp-in-string "[0-9][0-9.,:/-]*" "#" title)
                         :impact (if impact (funcall impact insight) (if (eq level 'warning) 60 40))
                         :title title :why (list text))))

(defun +overview-data--modified (file)
  "When FILE was changed last, in seconds, or nil."
  (when-let* ((attributes (file-attributes file))) (float-time (file-attribute-modification-time attributes))))

(defun +overview-data--number (n)
  "N with commas between the thousands."
  (let ((s (number-to-string (round n))))
    (while (string-match "\\`\\(-?[0-9]+\\)\\([0-9]\\{3\\}\\)" s)
      (setq s (replace-match "\\1,\\2" nil nil s)))
    s))

;;;; The pages

(defun +overview-data-usage ()
  "How Emacs is used."
  (+overview-data--load "+usage-flows" "+usage" "+usage-analytics")
  (let* ((days +overview-data-days)
         (+usage-analytics-days (max (* 2 days) +overview-data-row-days))
         (events (+usage-analytics--events)) (active (+usage-analytics-active events))
         (parts (+overview-data--split active #'caar))
         (hours (lambda (rows) (/ (cl-loop for a in rows sum (cdr a)) 3600.0 days)))
         (commands (lambda (rows) (cl-loop for ((_ _ command n) . _) in rows
                                           unless (+usage-analytics-typing-p command) sum n)))
         (by-name (lambda (rows)
                    (/ (* 100.0 (cl-loop for ((_ _ command n keys) . _) in rows
                                         when (and (not (+usage-analytics-typing-p command))
                                                   (equal (+usage-analytics-invoked-by keys) "M-x"))
                                         sum n))
                       (max 1 (funcall commands rows)))))
         (now (car parts)) (then (cdr parts)))
    (list :figures
          (list (+overview-data-figure 'hours (funcall hours now) (format "%.1f h" (funcall hours now)) "a day at work in Emacs"
                                       :before (and then (funcall hours then)) :floor 0.5)
                (+overview-data-figure 'commands (funcall commands now) (+overview-data--number (funcall commands now))
                                       "commands" :before (and then (funcall commands then)) :floor 500)
                (+overview-data-figure 'm-x (funcall by-name now) (format "%.1f %%" (funcall by-name now)) "of them by name (M-x)"
                                       :before (and then (funcall by-name then)) :points t :good 'down))
          :rows (list (list 'hours "Emacs" "h" (mapcar (lambda (d) (cons (car d) (nth 1 d))) (+usage-analytics-days active))))
          ;; As many days as the page shows at first.
          :suggestions (+usage-analytics-suggestions
                        (let ((from (+overview-data--ago 30))) (seq-filter (lambda (e) (>= (car e) from)) events))
                        (plist-get (+usage--events-merged) :cancelled))
          :dismissed +usage-analytics-suggestions-file)))

(defun +overview-data-used-by-day (history)
  "The GB used on each day of HISTORY, (TIMESTAMP . READING) newest first.
What a reading has more than the one before it of the same plan counts for
its day; a new plan begins at nothing.  A plan is known by its end and its
size: a pass for a night comes between two readings of the large one."
  (let (out plans)
    (pcase-dolist (`(,time . ,reading) (reverse history))
      (let* ((used (alist-get 'used_gb reading)) (day (substring time 0 10))
             (plan (cons (alist-get 'valid_until reading) (alist-get 'total_gb reading))) (known (assoc plan plans)))
        (when (numberp used)
          (unless (assoc day out) (push (cons day 0.0) out))
          ;; What the very first reading has was used before there were any.
          (when plans (cl-incf (cdr (assoc day out)) (max 0.0 (- used (if known (cdr known) 0)))))
          (if known (setcdr known used) (push (cons plan used) plans)))))
    (nreverse out)))

(defun +overview-data-datapass ()
  "The mobile data."
  (+overview-data--load "+desktop" "+datapass-analytics")
  (let* ((history (+datapass--history)) (data (cdar history)))
    (if (null data) (list :note "no reading of the plan yet")
      (let* ((forecast (+datapass--forecast history)) (days (plist-get forecast :days))
             (left (or (alist-get 'remaining_gb data) 0)) (total (or (alist-get 'total_gb data) 0))
             (used (+overview-data-used-by-day history))
             (parts (+overview-data--split used (lambda (d) (float-time (date-to-time (concat (car d) " 12:00"))))))
             (sum (lambda (rows) (cl-loop for d in rows sum (cdr d)))))
        (list :as-of (float-time (date-to-time (string-replace "T" " " (caar history))))
              :figures
              (list (+overview-data-figure 'left left (format "%.1f GB" left)
                                           (format "of %.0f left, until %s" total
                                                   (replace-regexp-in-string " [0-9]\\{4\\}\\'" "" (or (alist-get 'valid_until data) "?"))))
                    (+overview-data-figure 'used (funcall sum (car parts)) (format "%.1f GB" (funcall sum (car parts))) "used"
                                           :before (and (cdr parts) (funcall sum (cdr parts))) :good 'down :floor 1.0)
                    (+overview-data-figure 'lasts days (if days (format "%.0f d" days) "–") "it lasts at this pace"))
              :alerts (and days (< days 7)
                           (list (format "The mobile data lasts %.0f more day%s at this pace" days (if (= (round days) 1) "" "s"))))
              :rows (list (list 'mobile "mobile data" "GB" used))
              :suggestions (+overview-data--insights (+datapass-analytics--insights data history (+datapass-traffic-days 30))))))))

(defun +overview-data-prompts ()
  "Your prompts to the agents."
  (+overview-data--load "+session-analytics" "+prompt-sessions")
  (let* ((prompts (+prompt-sessions-prompts (+overview-data--ago (max (* 2 +overview-data-days) +overview-data-row-days))))
         (time (lambda (p) (plist-get p :time)))
         (parts (+overview-data--split prompts time)) (now (car parts)) (then (cdr parts))
         (cost (lambda (some) (+prompt-sessions--sum :cost some)))
         (corrected (lambda (some) (+prompt-sessions--share #'+prompt-sessions--corrected-p some)))
         (stale (length (+prompt-sessions--stale (+prompt-sessions--index)))))
    (list :as-of (and (> stale 0) (+overview-data--modified +prompt-sessions-file))
          :figures
          (list (+overview-data-figure 'prompts (length now) (+overview-data--number (length now)) "prompts of yours"
                                       :before (and then (length then)) :floor 10)
                (+overview-data-figure 'worth (funcall cost now) (format "$%.0f" (funcall cost now)) "worth, not billed"
                                       :before (and then (funcall cost then)) :floor 10)
                (+overview-data-figure 'corrected (funcall corrected now) (format "%.0f %%" (funcall corrected now))
                                       "corrected by the next one"
                                       ;; A share of a handful says nothing.
                                       :before (and (nthcdr 19 now) (nthcdr 19 then) (funcall corrected then)) :points t :good 'down))
          :rows (list (list 'prompts "prompts" "" (+overview-data--by-day prompts time))
                      (list 'worth "agents' work" "$" (+overview-data--by-day prompts time (lambda (p) (or (plist-get p :cost) 0)))))
          :suggestions (let ((from (+overview-data--ago 30)))
                         (+prompt-sessions-suggestions (seq-filter (lambda (p) (>= (plist-get p :time) from)) prompts)))
          :dismissed +prompt-sessions-dismissed-file)))

(defun +overview-data-session ()
  "The session you typed in last."
  (+overview-data--load "+session-analytics" "+prompt-sessions")
  (let* ((file (plist-get (car (last (+prompt-sessions-prompts))) :file))
         (record (and file (gethash file (+prompt-sessions--index)))) (prompts (plist-get record :prompts))
         (busy (+prompt-sessions--sum :busy prompts)) (cost (+prompt-sessions--sum :cost prompts)))
    (if (null prompts) (list :note "no session known yet")
      (list :file file
            :note (format "the last one: %s" (or (plist-get record :title) "no title"))
            :figures
            (list (+overview-data-figure 'prompts (length prompts) (+overview-data--number (length prompts))
                                         (format-time-string "prompts since %-d %b" (plist-get (car prompts) :time)))
                  (+overview-data-figure 'busy busy (+session-analytics--duration busy) "of work set off")
                  (+overview-data-figure 'worth cost (format "$%.0f" cost) "worth, not billed"))))))

(defun +overview-data-familiar ()
  "The requests of familiar."
  (add-to-list 'load-path (expand-file-name "familiar" +overview-data--directory))
  (require 'familiar)
  (+overview-data--load "familiar/familiar-analytics")
  (let* ((every (familiar-analytics--requests)) (view (familiar-analytics--view every)) (plan (eq view 'subscription))
         (all (familiar-analytics--viewed every view))
         (time (lambda (r) (float-time (familiar-analytics--req-time r))))
         (parts (+overview-data--split all time))
         (answered (lambda (some) (seq-remove #'familiar-analytics--failed-p some)))
         (now (funcall answered (car parts))) (then (funcall answered (cdr parts)))
         (cost (lambda (some) (cl-loop for r in some sum (familiar-analytics--req-cost r))))
         (failed (lambda (some) (/ (* 100.0 (seq-count #'familiar-analytics--failed-p some)) (max 1 (length some)))))
         (limits (familiar-analytics-limits))
         (figures (let ((familiar-budget (and (not plan) familiar-budget)))
                    (familiar-analytics--figures now all))))
    (list :figures
          (delq nil
                (list (+overview-data-figure 'requests (length now) (+overview-data--number (length now)) "requests answered"
                                             :before (and then (length then)) :floor 50)
                      (+overview-data-figure 'cost (funcall cost now) (format "$%.2f" (funcall cost now)) (if plan "worth, not billed" "spent")
                                             :before (and then (funcall cost then)) :floor 1 :good (and (not plan) 'down))
                      (if-let* ((week (or (seq-find (lambda (l) (equal (plist-get l :window) "seven_day")) limits) (car limits))))
                          (+overview-data-figure 'limit (* 100 (plist-get week :used)) (format "%.0f %%" (* 100 (plist-get week :used)))
                                                 (format "of the plan's %s, %.0f %% gone" (plist-get week :label) (* 100 (plist-get week :passed))))
                        (+overview-data-figure 'failed (funcall failed (car parts)) (format "%.1f %%" (funcall failed (car parts))) "got no answer"
                                               :before (and (cdr parts) (funcall failed (cdr parts))) :points t :good 'down))))
          :rows (list (list 'requests "familiar" "" (+overview-data--by-day all time)))
          :alerts (cl-loop for l in limits when (or (plist-get l :full) (>= (plist-get l :used) 0.9))
                           collect (format "%.0f %% of the plan's %s is used with %.0f %% of the time gone" (* 100 (plist-get l :used))
                                           (plist-get l :label) (* 100 (plist-get l :passed))))
          :suggestions (+overview-data--insights
                        (append (and plan (familiar-analytics-plan-insights every now))
                                (familiar-analytics-insights now all figures)
                                (familiar-analytics-more-insights (car parts) then))
                        #'familiar-analytics--impact))))

(defvar +claude-md-state-file)

(defun +overview-data-claude-md ()
  "The instruction file every session loads."
  (+overview-data--load "+claude-md-data" "+claude-md")
  (let ((file +claude-md-global-file))
    (if (not (file-readable-p file)) (list :note "no instruction file for all projects")
      (let* ((text (with-temp-buffer (insert-file-contents file) (buffer-string)))
             (result (+claude-md-analyse file text nil (+claude-md-events nil))) (score (plist-get result :score))
             (total (plist-get score :total)) (marks (+claude-md--marks file))
             (from (format-time-string "%F" (+overview-data--ago +overview-data-days))))
        (list :file file
              :note "~/.claude/CLAUDE.md, loaded in every session"
              :figures
              (list (+overview-data-figure 'mark total (format "%.0f" total) "of 100, its mark"
                                           :before (cdr (seq-find (lambda (m) (not (string< from (car m)))) marks)) :points t :good 'up)
                    (+overview-data-figure 'rules (length (plist-get result :rules)) (number-to-string (length (plist-get result :rules)))
                                           (format "rules on %d lines" (length (split-string text "\n"))))
                    (+overview-data-figure 'coverage (plist-get score :coverage) (format "%.0f %%" (plist-get score :coverage))
                                           "of what you repeat is in it" :good 'up))
              :rows (and marks (list (list 'mark "CLAUDE.md mark" "" (reverse (cons (cons (format-time-string "%F") total)
                                                                                    (assoc-delete-all (format-time-string "%F") (copy-sequence marks)))))))
              :keep (and (not marks) (list (list 'mark "CLAUDE.md mark" "" total)))
              :suggestions (+claude-md-suggestions result)
              :dismissed +claude-md-state-file)))))

(defun +overview-data-prose ()
  "How the vault's texts read."
  (add-to-list 'load-path (expand-file-name "well-formed" +overview-data--directory))
  (+overview-data--load "+prose-index" "+prose-analytics")
  (let* ((data (+prose-analytics-many-data 'vault nil)) (sum (plist-get data :sum)) (stale (length (plist-get data :stale))))
    (if (zerop (plist-get sum :words)) (list :note "no text checked yet")
      (list :as-of (and (> stale 0) (+overview-data--modified +prose-index-file))
            :note (and (> stale 0) (format "%d text%s changed since" stale (if (= stale 1) "" "s")))
            :figures
            (list (+overview-data-figure 'score (plist-get sum :score) (format "%.0f" (plist-get sum :score)) "of 100, the vault's score"
                                         :points t :good 'up)
                  (+overview-data-figure 'ease (plist-get sum :ease) (format "%.0f" (plist-get sum :ease)) "reading ease" :good 'up :points t)
                  (+overview-data-figure 'words (plist-get sum :words) (+overview-data--number (plist-get sum :words))
                                         (format "words in %s texts" (+overview-data--number (plist-get sum :files))) :floor 5000))
            :keep (list (list 'score "vault: prose" "" (plist-get sum :score)) (list 'words "vault: words" "" (plist-get sum :words)))
            :suggestions (plist-get data :suggestions)
            :dismissed +prose-analytics-dismissed-file))))

(defun +overview-data-vault ()
  "How self-contained the vault is."
  (+overview-data--load "+org-graph" "+org-vault" "+vault-contained")
  (let* ((data (+vault-contained-read)) (degree (+vault-contained-degree data)) (items (plist-get data :targets))
         (missing (length (+vault-contained--in items nil 'missing))) (outside (length (+vault-contained--in items nil 'outside))))
    (list :figures
          (list (+overview-data-figure 'degree degree (format "%.0f %%" degree) "of what the notes need is in" :points t :good 'up)
                (+overview-data-figure 'missing missing (+overview-data--number missing) "links lead nowhere" :good 'down :floor 5)
                (+overview-data-figure 'outside outside (+overview-data--number outside) (format "lead outside, of %d notes" (plist-get data :notes)) :good 'down :floor 20))
          :keep (list (list 'degree "vault: self-contained" "%" degree) (list 'missing "vault: dead links" "" missing))
          :suggestions (+vault-contained-suggestions data)
          :dismissed +vault-contained-dismissed-file)))

(defvar strata-directory)
(defvar strata-turn-pauses)
(defvar +strata-analytics-pauses)
(defvar +strata-analytics-dismissed-file)
(declare-function +strata-analytics-read "+strata-analytics-data" (file days &optional under))
(declare-function +strata-analytics-suggestions "+strata-analytics-data" (data))

(defun +overview-data-strata ()
  "Who wrote what, from strata's record of every edit."
  (+overview-data--load "+strata-analytics-data")
  (let ((file (expand-file-name "strata.sqlite" (if (boundp 'strata-directory) strata-directory "~/.local/state/strata/"))))
    (if (not (file-readable-p file)) (list :note "no record yet")
      (when (boundp 'strata-turn-pauses) (setq +strata-analytics-pauses strata-turn-pauses))
      (let* ((now (+strata-analytics-read file +overview-data-days))
             ;; Twice the days, for what was before.
             (both (+strata-analytics-read file (* 2 +overview-data-days)))
             (share (lambda (data kind field)
                      (and (> (plist-get data field) 0)
                           (/ (* 100.0 (cl-loop for (key . plist) in (plist-get data :authors)
                                                when (eq (car key) kind) sum (plist-get plist field)))
                              (plist-get data field)))))
             ;; Nothing before the record began is no figure to compare with.
             (older (and (plist-get both :since)
                         (< (plist-get both :since) (* 1000 (+overview-data--ago +overview-data-days))))))
        (list :figures
              (delq nil
                    (list (+overview-data-figure 'edits (plist-get now :edits) (+overview-data--number (plist-get now :edits))
                                                 (format "edits in %d documents" (plist-get now :count))
                                                 :before (and older (- (plist-get both :edits) (plist-get now :edits))) :floor 50)
                          (when-let* ((agents (funcall share now 'agent :written)))
                            (+overview-data-figure 'agents agents (format "%.0f %%" agents) "of the text is by agents" :points t))
                          (when-let* ((unknown (funcall share now 'unknown :edits)))
                            (+overview-data-figure 'unknown unknown (format "%.1f %%" unknown) "of the edits have no author"
                                                   :points t :good 'down))))
              :keep (list (list 'size "strata: record" "MB" (/ (round (/ (plist-get now :bytes) 1e5)) 10.0)))
              :suggestions (+strata-analytics-suggestions now)
              :dismissed (expand-file-name "strata-suggestions.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory)))))))

;;;; The batch entry

(defun +overview-data-record (id)
  "The record of the page ID; an error becomes its :error."
  (let ((record (condition-case err (funcall (intern (format "+overview-data-%s" id)))
                  (error (list :error (error-message-string err))))))
    (setq record (plist-put record :suggestions (+overview-data--plain (plist-get record :suggestions))))
    (append (list :page id :time (float-time)) record)))

(defun +overview-data--print (id)
  "Print the record of the page ID, on one line."
  (let ((print-length nil) (print-level nil) (print-escape-newlines t) (print-circle nil)
        ;; What the libraries say while they work is no record.
        (record (let ((standard-output #'ignore)) (+overview-data-record id))))
    (princ (concat (prin1-to-string record) "\n"))))

(defun +overview-data-batch ()
  "Print the record of each page named on the command line.
The settings may have changed `+overview-data-days'."
  ;; Days and months as the other pages write them, whatever the system says.
  (setq system-time-locale "C")
  ;; The libraries bind keys with Doom's macros; there are none here.
  (dolist (macro '(map! load! use-package! add-hook! custom-set-faces!))
    (unless (fboundp macro) (defalias macro '(macro . (lambda (&rest _) nil)))))
  (unless (fboundp 'after!) (defalias 'after! '(macro . (lambda (package &rest body) `(with-eval-after-load ',package ,@body)))))
  (let ((pages (mapcar #'intern command-line-args-left)))
    (setq command-line-args-left nil)
    (dolist (page pages)
      (+overview-data--print page)
      ;; Transcripts that grew since: read, then said again.
      (when (and (eq page 'session) (memq 'prompts pages)
                 (executable-find "jq") (+prompt-sessions--stale (+prompt-sessions--index)))
        (ignore-errors (+prompt-sessions-batch))
        (mapc #'+overview-data--print '(prompts session))))))

(provide '+analytics-overview-data)
;;; +analytics-overview-data.el ends here
