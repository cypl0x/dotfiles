;;; +prompt-sessions.el --- Your prompts to Claude Code, over all sessions -*- lexical-binding: t; -*-

;;; Commentary:

;; What the prompts page shows first (+prompt/analytics): every prompt typed
;; in agent-shell or a terminal, on the subscription, and what it set off.
;; `+session-analytics.el' looks at one session; this looks at all of them,
;; so it can say which habits work for you and which cost you a second round.
;;
;; The transcripts are gigabytes, from this machine and others (see
;; +agent-logs.el).  A batch Emacs reads those that
;; changed and keeps the prompts in `+prompt-sessions-file'; nothing leaves
;; the machine.  Sessions no person typed in are left out: `claude -p', which
;; is how familiar asks, and what runs under /tmp (tests).

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(eval-and-compile
  (let ((directory (file-name-directory
                    (or (bound-and-true-p byte-compile-current-file) load-file-name buffer-file-name default-directory))))
    (require '+session-analytics (expand-file-name "+session-analytics" directory))
    (require '+analytics-suggest (expand-file-name "+analytics-suggest" directory))))

(defconst +prompt-sessions--directory
  (file-name-directory (or load-file-name (bound-and-true-p byte-compile-current-file) buffer-file-name default-directory))
  "Where this file is.")

(defvar +prompt-sessions-file
  (expand-file-name "prompt-sessions.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the prompts of each transcript are kept.")

(defvar +prompt-sessions-dismissed-file
  (expand-file-name "prompt-suggestions.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the suggestions taken off the page are kept.")

(defvar +prompt-tips-file
  (expand-file-name "prompt-tips.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "The tips `+prompt/tip' gave, newest first: ((TIME . TEXT) …).")

(defvar +prompt-tip-days 30 "Days of prompts `+prompt/tip' looks at, away from the page.")

;;;; The index

(defun +prompt-sessions--files ()
  "The transcripts there are, without those of runs under /tmp."
  (seq-remove (lambda (file) (string-prefix-p "-tmp" (file-name-nondirectory (directory-file-name (file-name-directory file)))))
              (+agent-logs-files)))

(defvar +prompt-sessions--cache nil "(MTIME . HASH): the index as read last.")

(defun +prompt-sessions--index ()
  "The index: a hash of transcript to record."
  (let ((mtime (file-attribute-modification-time (file-attributes +prompt-sessions-file))))
    (unless (and mtime (equal mtime (car +prompt-sessions--cache)))
      (let ((table (make-hash-table :test #'equal)))
        (when mtime
          (ignore-errors
            (with-temp-buffer
              (insert-file-contents +prompt-sessions-file)
              (dolist (record (read (current-buffer))) (puthash (plist-get record :file) record table)))))
        (setq +prompt-sessions--cache (cons mtime table))))
    (cdr +prompt-sessions--cache)))

(defun +prompt-sessions--stale (table)
  "The transcripts TABLE does not know as they are now."
  (seq-filter (lambda (file)
                (when-let* ((size (file-attribute-size (file-attributes file))))
                  (not (eql size (plist-get (gethash file table) :size)))))
              (+prompt-sessions--files)))

(defun +prompt-sessions--typed-p (file)
  "Whether a person typed in the session of the transcript FILE."
  (with-temp-buffer
    (insert-file-contents file nil 0 300000)
    (not (re-search-forward "\"entrypoint\":\"sdk-cli\"" nil t))))

(defun +prompt-sessions--record (file)
  "The record of the transcript FILE; its size is taken before it is read."
  (let ((size (file-attribute-size (file-attributes file))) data)
    (when (+prompt-sessions--typed-p file)
      (with-temp-buffer
        (+agent-logs-jq file +session-analytics--jq)
        (setq data (+session-analytics-digest-rows (+session-analytics--rows (current-buffer))))))
    (list :file file :size size :title (plist-get data :title) :directory (plist-get data :directory)
          :prompts
          (mapcar (lambda (p)
                    (list :n (plist-get p :n) :time (plist-get p :time) :end (plist-get p :end)
                          :text (let ((text (substring-no-properties (plist-get p :text))))
                                  (substring text 0 (min 3000 (length text))))
                          :calls (plist-get p :calls) :ncalls (plist-get p :ncalls)
                          :errors (mapcar (lambda (e) (list (car e) (truncate-string-to-width (or (cadr e) "") 120)))
                                          (plist-get p :errors))
                          :out (plist-get p :out) :cost (plist-get p :cost) :busy (plist-get p :busy)
                          :compactions (plist-get p :compactions) :interrupted (plist-get p :interrupted)
                          :before-edit (plist-get p :before-edit)))
                  (plist-get data :prompts)))))

(defun +prompt-sessions-batch ()
  "Read the transcripts that changed into the index; runs in a batch Emacs."
  (let* ((table (+prompt-sessions--index)) (stale (+prompt-sessions--stale table))
         (print-length nil) (print-level nil)
         (new (concat +prompt-sessions-file ".new")))
    (dolist (file stale)
      (condition-case err (puthash file (+prompt-sessions--record file) table)
        (error (message "%s: %s" file (error-message-string err)))))
    ;; Claude Code deletes old transcripts; what was asked in them stays known.
    (make-directory (file-name-directory +prompt-sessions-file) t)
    (with-file-modes #o600
      (with-temp-file new
        (insert "(")
        (maphash (lambda (_ record) (prin1 record (current-buffer)) (insert "\n")) table)
        (insert ")")))
    (rename-file new +prompt-sessions-file t)))

(defvar +prompt-sessions--process nil "The batch Emacs that reads, while it runs.")

(defun +prompt-sessions-update (then)
  "Read what changed in the background, then call THEN; return whether it runs."
  (cond
   ((process-live-p +prompt-sessions--process) t)
   ((and (executable-find "jq") (+prompt-sessions--stale (+prompt-sessions--index)))
    (setq +prompt-sessions--process
          (make-process
           :name "prompt-sessions" :noquery t :connection-type 'pipe
           :buffer (get-buffer-create " *prompt sessions*")
           :command (+agent-logs-emacs (expand-file-name "+prompt-sessions.el" +prompt-sessions--directory)
                                       '+prompt-sessions-batch '+prompt-sessions-file)
           :sentinel (lambda (process _)
                       (unless (process-live-p process)
                         (when (zerop (process-exit-status process)) (funcall then))))))
    t)))

(defun +prompt-sessions-prompts (&optional since projects)
  "Your prompts after SINCE in PROJECTS (names; nil is all), oldest first.
Each is as `+session-analytics-digest-rows' has it, with :file and :project
(which names the machine when it is another one, \"inari:dotfiles\"),
and :next, the prompt after it in its session."
  (let ((since (and since (float-time since))) out)
    (maphash
     (lambda (file record)
       (let ((project (+agent-logs-project file)))
         (when (or (null projects) (member project projects))
           (let ((next nil))
             (dolist (prompt (reverse (plist-get record :prompts)))
               (let ((prompt (append (list :file file :project project :next next) prompt)))
                 (setq next prompt)
                 (when (or (null since) (>= (plist-get prompt :time) since)) (push prompt out))))))))
     (+prompt-sessions--index))
    (sort out (lambda (a b) (< (plist-get a :time) (plist-get b :time))))))

;;;; What there is to see

(defun +prompt-sessions--corrected-p (prompt)
  "Whether the prompt after PROMPT corrects what it set off."
  (when-let* ((next (plist-get prompt :next)))
    (let ((case-fold-search t)) (string-match-p +session-analytics--correction-re (plist-get next :text)))))

(defconst +prompt-sessions-habits
  '(("names a file, key or command" "Name the file, key or command you mean"
     "[~/][[:alnum:]._-]+/\\|\\.[a-z]\\{2,4\\}\\b\\|[~=`][^ \n]+[~=`]\\|https?:\\|\\bSPC \\|\\b[CMS]-[a-z]\\b")
    ("says when it is done" "Say when it is done, and how you will check it"
     "\\bdone when\\|\\buntil\\b\\|\\bverif\\|\\bmake sure\\|\\btests?\\b\\|\\bend to end\\|\\bcheck\\b\\|\\bprüf")
    ("says why" "Say why you want it" "\\bbecause\\b\\|\\bso that\\b\\|\\bso I can\\b\\|\\bsince\\b\\|\\bweil\\b\\|\\bdamit\\b")
    ("lists its requests" "Put several requests in a list"
     "\\(?:\\`\\|\n\\)[ \t]*\\(?:[-+*]\\|[0-9]+[.)]\\)[ \t]")
    ("shows the error or output" "Paste the error or the output"
     "```\\|#\\+begin\\|\\berror:\\|\\bTraceback\\|\\bDebugger entered\\|\\[Screenshot\\|\\.png"))
  "Habits of prompts: (WHAT ADVICE REGEXP).")

(defun +prompt-sessions--median (numbers)
  "The median of NUMBERS, 0 for none."
  (if numbers (nth (/ (length numbers) 2) (sort (copy-sequence numbers) #'<)) 0))

(defun +prompt-sessions--share (predicate prompts)
  "The percentage of PROMPTS for which PREDICATE holds."
  (/ (* 100.0 (seq-count predicate prompts)) (max 1 (length prompts))))

(defun +prompt-sessions--sum (key prompts)
  "The sum of KEY over PROMPTS."
  (cl-loop for p in prompts sum (or (plist-get p key) 0)))

(defun +prompt-sessions--minutes (prompt)
  "How long PROMPT kept the agent at work, in minutes, without long pauses."
  (/ (or (plist-get prompt :busy) 0) 60.0))

(defun +prompt-sessions-habit-rows (prompts)
  "How PROMPTS with each habit went, beside those without:
\(HABIT WITH WITHOUT CORRECTED-WITH CORRECTED-WITHOUT); the last two are percent.
Only prompts with one after them count: nothing else tells whether it was right."
  (let ((case-fold-search t) (judged (seq-filter (lambda (p) (plist-get p :next)) prompts)))
    (cl-loop for habit in +prompt-sessions-habits
             for with = (seq-filter (lambda (p) (string-match-p (nth 2 habit) (plist-get p :text))) judged)
             for without = (seq-difference judged with #'eq)
             collect (list habit (length with) (length without)
                           (+prompt-sessions--share #'+prompt-sessions--corrected-p with)
                           (+prompt-sessions--share #'+prompt-sessions--corrected-p without)))))

(defvar +prompt-sessions--repeated-memo nil
  "(KEY . GROUPS): what `+prompt-sessions--repeated' found last.
A page is drawn several times with the same prompts; this is most of the work.")

(defun +prompt-sessions--repeated (prompts)
  "What PROMPTS say again and again, see `+prompt-sessions--find-repeated'."
  (let ((key (list (length prompts) (sxhash-equal (mapcar (lambda (p) (plist-get p :time)) prompts))
                   (cl-loop for p in prompts sum (sxhash-equal (plist-get p :text))))))
    (unless (equal key (car +prompt-sessions--repeated-memo))
      (setq +prompt-sessions--repeated-memo (cons key (+prompt-sessions--find-repeated prompts))))
    (cdr +prompt-sessions--repeated-memo)))

(defun +prompt-sessions--find-repeated (prompts)
  "What PROMPTS say again and again: (((PROMPT . SENTENCE) …) …), at most five.
Two sentences are alike when they share half of all their telling words, and
at least four.  Which share any is looked up by word, so that hundreds of
prompts take a moment, not half a minute."
  (let* ((all (vconcat (cl-loop for p in prompts append
                                (mapcar (lambda (s) (cons p s)) (+session-analytics--sentences (plist-get p :text))))))
         (by-word (make-hash-table :test #'equal)) (taken (make-bool-vector (length all) nil)) groups)
    (dotimes (i (length all))
      (dolist (word (cddr (aref all i))) (push i (gethash word by-word))))
    (dotimes (i (length all))
      (let ((shared (make-hash-table)) (mine (length (cddr (aref all i)))) group)
        (dolist (word (cddr (aref all i)))
          (dolist (j (gethash word by-word)) (cl-incf (gethash j shared 0))))
        (maphash (lambda (j n)
                   (when (and (>= n 4) (>= (* 2 n) (- (+ mine (length (cddr (aref all j)))) n))) (push j group)))
                 shared)
        (when (cdr group) (push (sort group #'<) groups))))
    ;; The largest first; a sentence is in one group, a prompt in it once.
    (setq groups (sort groups (lambda (a b) (> (length a) (length b)))))
    (cl-loop for group in groups
             for free = (seq-remove (lambda (i) (aref taken i)) group)
             for members = (cl-remove-duplicates (mapcar (lambda (i) (aref all i)) free) :key #'car :test #'eq :from-end t)
             when (cdr members)
             collect (mapcar (lambda (m) (cons (car m) (cadr m))) members) into found
             and do (dolist (i free) (aset taken i t))
             until (nthcdr 4 found) finally return found)))

(defun +prompt-sessions--quote (prompt &optional width)
  "PROMPT with its place and time, quoted at WIDTH."
  (format "%s, %s: %s" (plist-get prompt :project) (format-time-string "%m-%d %R" (plist-get prompt :time))
          (+session-analytics--quote (plist-get prompt :text) (or width 130))))

(defun +prompt-sessions-show (prompt)
  "Show PROMPT whole, with the answers its transcript still has."
  (let ((file (plist-get prompt :file)))
    (if (not (file-exists-p file)) (+session-analytics-show-prompt prompt)
      (+session-analytics--read
       file
       (lambda (data)
         (+session-analytics-show-prompt
          (or (seq-find (lambda (p) (eql (plist-get p :time) (plist-get prompt :time))) (plist-get data :prompts))
              prompt)))))))

(defun +prompt-sessions-suggestions (prompts)
  "How to prompt better, from PROMPTS of many sessions, the most worth it first."
  (let* ((case-fold-search t) (total (max 0.01 (+prompt-sessions--sum :cost prompts))) (count (length prompts))
         out)
    (cl-labels ((add (key impact title prompt &rest why)
                  (push (list :id key :impact (max 1 (min 95 (round impact))) :title title
                              :does (and prompt "show the prompt") :why (delq nil why)
                              :do (and prompt (lambda () (+prompt-sessions-show prompt))))
                        out)))
      ;; Said in several sessions: it belongs where every session reads it.
      (let ((instructions (+session-analytics--instructions nil)))
        (dolist (group (+prompt-sessions--repeated prompts))
          (let ((sessions (length (delete-dups (mapcar (lambda (g) (plist-get (car g) :file)) group)))))
            (when (> sessions 1)
              (let* ((shortest (car (sort (mapcar #'cdr group) (lambda (a b) (< (length a) (length b))))))
                     (words (+session-analytics--words shortest))
                     (there (seq-find (lambda (i) (+session-analytics--alike-p words (cddr i))) instructions)))
                (apply #'add (format "again-%s" (md5 (string-join (seq-take (sort (copy-sequence words) #'string<) 5) " ")))
                       (- (+ 20 (* 6 (length group)) (* 5 sessions)) (if there 40 0))
                       (format "Say it once, in CLAUDE.md or as a command: %s, %d times in %d sessions"
                               (+session-analytics--quote shortest 60) (length group) sessions)
                       (caar group)
                       (append (mapcar (lambda (g) (+prompt-sessions--quote (append (list :text (cdr g)) (car g)))) (last group 2))
                               (list (if there (format "%s has it by now: %s." (abbreviate-file-name (car there))
                                                       (+session-analytics--quote (cadr there) 100))
                                       "~/.claude/CLAUDE.md is read by every session; a prompt is read by one.")))))))))
      ;; What a second round costs.
      (when-let* ((first (seq-filter #'+prompt-sessions--corrected-p prompts))
                  ((nthcdr 2 first))
                  (again (mapcar (lambda (p) (plist-get p :next)) first))
                  (cost (+prompt-sessions--sum :cost again))
                  (worst (car (sort (copy-sequence first)
                                    (lambda (a b) (> (plist-get (plist-get a :next) :cost) (plist-get (plist-get b :next) :cost)))))))
        (add "corrections" (+ 25 (* 1.2 (/ (* 100 cost) total)))
             (format "%d of %d prompts needed a second round; those were %.0f%% of the use" (length first) count (/ (* 100 cost) total))
             worst
             (format "The dearest: %s" (+prompt-sessions--quote worst))
             (format "then %s" (+session-analytics--quote (plist-get (plist-get worst :next) :text) 130))
             "Say what you will look at to check it: “it is done when I see … after pressing …”."))
      ;; The habit that makes the most difference, by your own numbers.
      (when-let* ((rows (seq-filter (pcase-lambda (`(,_ ,with ,without ,a ,b)) (and (>= with 10) (>= without 10) (> (- b a) 5)))
                                    (+prompt-sessions-habit-rows prompts)))
                  (best (car (sort rows (lambda (x y) (> (- (nth 4 x) (nth 3 x)) (- (nth 4 y) (nth 3 y))))))))
        (pcase-let ((`((,what ,advice ,re) ,with ,without ,a ,b) best))
          (add "habit" (+ 25 (* 1.5 (- b a))) advice
               (car (last (seq-remove (lambda (p) (string-match-p re (plist-get p :text)))
                                      (seq-filter #'+prompt-sessions--corrected-p prompts))))
               (format "A prompt that %s was corrected in %.0f%% of cases, one that does not in %.0f%% (%d and %d prompts)."
                       what a b with without))))
      ;; The further into a session, the more each answer reads again.
      (let* ((early (seq-filter (lambda (p) (<= (plist-get p :n) 5)) prompts))
             (late (seq-filter (lambda (p) (> (plist-get p :n) 15)) prompts))
             (per-call (lambda (ps) (/ (+prompt-sessions--sum :cost ps) (float (max 1 (+prompt-sessions--sum :ncalls ps)))))))
        (when (and (nthcdr 9 early) (nthcdr 9 late) (> (funcall per-call late) (* 1.3 (funcall per-call early))))
          (add "long" (+ 15 (* 0.4 (/ (* 100 (+prompt-sessions--sum :cost late)) total)))
               "Start a new session for a new subject" nil
               (format "After the 15th prompt of a session a tool call uses %.1f times what it does in the first five; %.0f%% of the use is there."
                       (/ (funcall per-call late) (max 1e-6 (funcall per-call early)))
                       (/ (* 100 (+prompt-sessions--sum :cost late)) total)))))
      (let ((pushes (seq-filter (lambda (p) (and (string-match-p +session-analytics--push-re (plist-get p :text))
                                                 ;; With more to say it is not only a push.
                                                 (<= (length (split-string (plist-get p :text))) 15)))
                                prompts)))
        (when (nthcdr 2 pushes)
          (add "push" (+ 12 (* 0.8 (/ (* 100.0 (length pushes)) count)) (min 25 (* 2 (length pushes))))
               (format "Give an end instead of a push: %d prompts only set it going again" (length pushes))
               (car (last pushes)) (+prompt-sessions--quote (car (last pushes)))
               "“Go on until the list is empty; look at it again after each task”, or /goal, which checks it for you.")))
      (let ((stopped (seq-filter (lambda (p) (plist-get p :interrupted)) prompts)))
        (when (nthcdr 2 stopped)
          (add "interrupted" (+ 10 (* 1.0 (/ (* 100 (+prompt-sessions--sum :cost stopped)) total)) (min 20 (length stopped)))
               (format "You interrupted %d prompts, %.0f%% of the use: ask for the plan first there" (length stopped)
                       (/ (* 100 (+prompt-sessions--sum :cost stopped)) total))
               (car (last stopped)) (+prompt-sessions--quote (car (last stopped))))))
      (pcase-dolist (`(,tool ,failed ,calls ,text ,often) (seq-take (+session-analytics--errors prompts) 3))
        (when (and (>= failed 10) (> (/ (float failed) (max 1 calls)) 0.04))
          (add (format "tool-%s" tool) (min 45 (+ 8 (* 0.1 failed) (* 60 (/ (float failed) calls))))
               (format "%s failed %d of %d times: a line in CLAUDE.md may prevent it" tool failed calls) nil
               (and (> often 1) (format "%d× %s" often (+session-analytics--quote text 110)))))))
    (+analytics-suggest-sort out)))

;;;; One tip

(declare-function +prompt-analytics--since "+prompt-analytics")
(defvar +prompt-analytics--projects)

(defun +prompt-sessions--digest (prompts)
  "What PROMPTS show, as text for a question: figures, findings, the prompts."
  (let ((corrected (seq-filter #'+prompt-sessions--corrected-p prompts)))
    (concat
     (format "%d prompts in %d sessions, %d of them corrected by the next one, %d interrupted.\n"
             (length prompts) (length (delete-dups (mapcar (lambda (p) (plist-get p :file)) prompts)))
             (length corrected) (seq-count (lambda (p) (plist-get p :interrupted)) prompts))
     "\nHow prompts with a habit went, and those without:\n"
     (mapconcat (pcase-lambda (`((,what . ,_) ,with ,without ,a ,b))
                  (format "- %s: %d prompts, %.0f%% corrected; without: %d, %.0f%%" what with a without b))
                (+prompt-sessions-habit-rows prompts) "\n")
     "\n\nCounted already, the most worth it first:\n"
     (mapconcat (lambda (s) (format "- (%d) %s  %s" (plist-get s :impact) (plist-get s :title)
                                    (string-join (plist-get s :why) " ")))
                (seq-take (+prompt-sessions-suggestions prompts) 10) "\n")
     "\n\nPrompts and the correction each got, the newest 15:\n"
     (mapconcat (lambda (p) (format "- %s\n  then: %s" (+prompt-sessions--quote p 300)
                                    (+session-analytics--quote (plist-get (plist-get p :next) :text) 200)))
                (last corrected 15) "\n")
     "\n\nThe newest 40 prompts and what each set off:\n"
     (mapconcat (lambda (p) (format "- %s → %d tool calls, %.0f min" (+prompt-sessions--quote p 300)
                                    (or (plist-get p :ncalls) 0) (+prompt-sessions--minutes p)))
                (last prompts 40) "\n"))))

(defun +prompt-tip-prompt (prompts)
  "What a model is asked for the one tip about PROMPTS."
  (concat "You coach somebody in working with coding agents.  Below is how they prompted, over many sessions, "
          "and what came of it (\"inari:\" is another machine).\n"
          "Give the ONE change that would help them most now: a wording, a line for CLAUDE.md, a command or "
          "skill for what they type again and again, a way to split or check work.  Rest it on a figure or a "
          "quote from below, and give the wording to use.  At most 70 words, plain text on one line, no "
          "preamble, no praise.  Claim nothing the data does not show.\n"
          (when-let* ((tips (seq-take (+analytics-suggest-tips +prompt-tips-file) 20)))
            (concat "Already given, so suggest something else:\n"
                    (mapconcat (lambda (tip) (concat "- " (cdr tip))) tips "\n") "\n"))
          "\n<prompts>\n" (+prompt-sessions--digest prompts) "\n</prompts>\n"
          (let ((file "~/.claude/CLAUDE.md"))
            (when (file-readable-p file)
              (concat "\nWhat every session of theirs reads already; do not suggest what it says:\n<claude-md>\n"
                      (with-temp-buffer (insert-file-contents file nil 0 12000) (buffer-string))
                      "\n</claude-md>\n")))))

;;;###autoload
(defun +prompt/tip (&optional list)
  "One tip for your prompts, from all your sessions, in the echo area.
It looks at the last `+prompt-tip-days' days; on the prompts page, at the range
and the projects shown there.  With prefix arg LIST, the tips given so far
instead.  Figures and quotes of your prompts go to the model."
  (interactive "P")
  (if list (+analytics-suggest-show-tips +prompt-tips-file "*prompt tips*")
    (let ((prompts (if (derived-mode-p '+prompt-analytics-mode)
                       (+prompt-sessions-prompts (+prompt-analytics--since) +prompt-analytics--projects)
                     (+prompt-sessions-prompts (time-subtract nil (days-to-time +prompt-tip-days))))))
      ;; What was typed since is read meanwhile, for the next one.
      (cond (prompts (+prompt-sessions-update #'ignore)
                     (+analytics-suggest-tip +prompt-tips-file (+prompt-tip-prompt prompts)))
            ((+prompt-sessions-update (lambda () (message "Your prompts are read: ask for the tip again")))
             (message "Reading your sessions first…"))
            (t (user-error "No prompts here"))))))

;;;; Drawing

(defun +prompt-sessions--line (prompt)
  "Insert the line of PROMPT; RET there shows it whole."
  (let ((start (point)))
    (insert (propertize (format-time-string "  %m-%d %R  " (plist-get prompt :time)) 'face 'shadow)
            (string-pad (truncate-string-to-width (plist-get prompt :project) 20 nil nil "…") 21)
            (format "%8s %5d calls %7s  " (format "$%.2f" (plist-get prompt :cost)) (plist-get prompt :ncalls)
                    (+session-analytics--duration (* 60 (+prompt-sessions--minutes prompt))))
            (truncate-string-to-width (string-clean-whitespace (plist-get prompt :text)) 80 nil nil "…") "\n")
    (put-text-property start (point) '+analytics-suggestion
                       (list :do (lambda () (+prompt-sessions-show prompt)) :prompt prompt))))

(defun +prompt-sessions--lengths (prompts)
  "Insert what PROMPTS of each length set off."
  (insert (propertize (format "  %-14s %7s %10s %9s %9s %10s %12s\n" "words" "prompts" "calls" "minutes" "API $" "corrected" "interrupted")
                      'face 'shadow))
  (pcase-dolist (`(,low ,high ,label) '((0 10 "up to 10") (11 30 "11 to 30") (31 80 "31 to 80") (81 200 "81 to 200") (201 1000000 "over 200")))
    (when-let* ((those (seq-filter (lambda (p) (<= low (length (split-string (plist-get p :text))) high)) prompts)))
      (insert (format "  %-14s %7d %10d %9.0f %9.2f %9.0f%% %11.0f%%\n" label (length those)
                      (+prompt-sessions--median (mapcar (lambda (p) (plist-get p :ncalls)) those))
                      (+prompt-sessions--median (mapcar #'+prompt-sessions--minutes those))
                      (+prompt-sessions--median (mapcar (lambda (p) (plist-get p :cost)) those))
                      (+prompt-sessions--share #'+prompt-sessions--corrected-p those)
                      (+prompt-sessions--share (lambda (p) (plist-get p :interrupted)) those)))))
  (insert (propertize "  Calls, minutes and $ are the median of one prompt; corrected: the next prompt corrects it.\n" 'face 'shadow)))

(defun +prompt-sessions--per-day (prompts days)
  "How many of PROMPTS fell on each of the last DAYS days, oldest first."
  (let ((counts (make-vector days 0)) (today (time-to-days nil)))
    (dolist (p prompts)
      (let ((ago (- today (time-to-days (plist-get p :time)))))
        (when (< -1 ago days) (cl-incf (aref counts (- days 1 ago))))))
    (append counts nil)))

(defun +prompt-sessions-insert (&optional since projects)
  "Insert the page's part on your sessions, after SINCE, in PROJECTS."
  (let* ((since (and since (float-time since))) (prompts (+prompt-sessions-prompts since projects))
         (reading (process-live-p +prompt-sessions--process)))
    (when reading
      (insert (propertize "\n  Reading the transcripts that changed, in the background; the page is drawn again when done.\n" 'face 'warning)))
    (if (null prompts) (unless reading (insert "\n  No prompt of yours in this range and these projects.\n"))
      (let* ((count (length prompts)) (cost (+prompt-sessions--sum :cost prompts)) (calls (+prompt-sessions--sum :ncalls prompts))
             (work (apply #'+ (mapcar #'+prompt-sessions--minutes prompts)))
             (before (and since (seq-filter (lambda (p) (< (plist-get p :time) since))
                                            (+prompt-sessions-prompts (- since (- (float-time) since)) projects)))))
        (+analytics-suggest-heading "Figures")
        (+analytics-suggest-figure (number-to-string count)
                                   (format "prompts of yours in %d sessions, %d words at the median%s"
                                           (length (delete-dups (mapcar (lambda (p) (plist-get p :file)) prompts)))
                                           (+prompt-sessions--median (mapcar (lambda (p) (length (split-string (plist-get p :text)))) prompts))
                                           (if before (format "; %d in the time before" (length before)) "")))
        (+analytics-suggest-figure (+session-analytics--duration (* 60 work))
                                   (format "of work set off, %s a prompt at the median"
                                           (+session-analytics--duration (* 60 (+prompt-sessions--median (mapcar #'+prompt-sessions--minutes prompts))))))
        (+analytics-suggest-figure (+analytics-suggest-number calls) (format "tool calls, %d a prompt" (/ calls count)))
        (+analytics-suggest-figure (format "$%.0f" cost)
                                   (format "worth at API prices, not billed; $%.2f a prompt at the median"
                                           (+prompt-sessions--median (mapcar (lambda (p) (plist-get p :cost)) prompts))))
        (+analytics-suggest-figure (format "%.0f%%" (+prompt-sessions--share #'+prompt-sessions--corrected-p prompts))
                                   (concat "were corrected by the next one"
                                           (if before (format "; %.0f%% in the time before" (+prompt-sessions--share #'+prompt-sessions--corrected-p before)) "")))
        (+analytics-suggest-heading "Suggestions")
        (+analytics-suggest-insert (+prompt-sessions-suggestions prompts))
        (+analytics-suggest-heading "Prompts per day, the last 60 days")
        (let ((days (+prompt-sessions--per-day prompts 60)))
          (insert "  " (propertize (+analytics-suggest-spark days 0) 'face 'success)
                  (propertize (format "  most %d\n" (apply #'max days)) 'face 'shadow)))
        (+analytics-suggest-heading "What a length sets off")
        (+prompt-sessions--lengths prompts)
        (+analytics-suggest-heading "Your habits, and how often the next prompt corrects")
        (insert (propertize (format "  %-32s %10s %12s %12s\n" "a prompt that" "of yours" "with it" "without") 'face 'shadow))
        (pcase-dolist (`((,what . ,_) ,with ,without ,a ,b) (+prompt-sessions-habit-rows prompts))
          (insert (format "  %-32s %9.0f%% %11.0f%% " what (/ (* 100.0 with) (max 1 (+ with without))) a)
                  ;; A handful of prompts proves nothing: no colour.
                  (propertize (format "%11.0f%%" b) 'face (if (and (>= with 10) (> (- b a) 5)) 'success 'default)) "\n"))
        (+analytics-suggest-heading "The prompts that used most (RET: whole)")
        (dolist (p (seq-take (sort (copy-sequence prompts) (lambda (a b) (> (plist-get a :cost) (plist-get b :cost)))) 10))
          (+prompt-sessions--line p))
        (+analytics-suggest-heading "The latest (RET: whole)")
        (dolist (p (reverse (last prompts 10))) (+prompt-sessions--line p))))))

(defun +prompt-sessions-table (&optional since projects)
  "Your prompts after SINCE in PROJECTS as an export table: (NAME HEADER ROWS)."
  (list "sessions" '("time" "project" "words" "calls" "minutes" "tokens_out" "api_usd" "failed" "corrected" "interrupted" "prompt")
        (mapcar (lambda (p)
                  (list (format-time-string "%FT%T" (plist-get p :time)) (plist-get p :project)
                        (length (split-string (plist-get p :text))) (plist-get p :ncalls)
                        (/ (round (* 10 (+prompt-sessions--minutes p))) 10.0) (plist-get p :out)
                        (/ (round (* 1e4 (plist-get p :cost))) 1e4) (length (plist-get p :errors))
                        (if (+prompt-sessions--corrected-p p) 1 0) (if (plist-get p :interrupted) 1 0)
                        (string-clean-whitespace (plist-get p :text))))
                (+prompt-sessions-prompts (and since (float-time since)) projects))))

(provide '+prompt-sessions)
;;; +prompt-sessions.el ends here
