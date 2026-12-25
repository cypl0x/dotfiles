;;; lisp/+usage-beyond-view.el --- The usage page's other half: outside Emacs -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; `b' on the usage page changes between Emacs and what you do around it:
;; shell, desktop, browser, prompts to agents, tmux.  +usage-beyond.el reads
;; that in a child Emacs; this draws it with the charts of the usage page.
;; The page shows what was read last at once, and draws itself again when a
;; newer reading (after ten minutes, or with g) is there.
;;
;; The suggestions are counted, no model is asked.  What each is worth is the
;; time it costs in the range, estimated: typing at six characters a second,
;; ten seconds for a command that failed, one for a change of windows.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(eval-and-compile
  (let ((directory (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                            buffer-file-name default-directory))))
    (require '+usage-analytics (expand-file-name "+usage-analytics" directory))
    (require '+usage-beyond (expand-file-name "+usage-beyond" directory))))

(defun +usage-beyond-view--days ()
  "The page's range in days."
  (or +usage-analytics-days +usage-beyond-all-days))

(defun +usage-beyond-view--reading ()
  "What was read last in the page's range: (TIME SUMMARY . DATA) or nil."
  (alist-get (+usage-beyond-view--days) +usage-beyond--cache))

(defun +usage-beyond-view--read ()
  "Read the page's range in the background, then draw this page again."
  (let ((page (current-buffer)) (days (+usage-beyond-view--days)))
    (+usage-beyond-refresh
     (lambda (summary _)
       (when (buffer-live-p page)
         (with-current-buffer page
           (when (and (derived-mode-p '+usage-analytics-mode) (eq +usage-analytics--view 'outside)
                      (eql days (+usage-beyond-view--days)))
             (if (null summary) (message "What you do outside Emacs could not be read")
               (let* ((line (line-number-at-pos)) (window (get-buffer-window page t)))
                 (+usage-analytics--render)
                 (forward-line (1- line))
                 (when window (set-window-point window (point)))))))))
     days)))

;;;; Suggestions

(defun +usage-beyond-view--copy (text)
  "A function that copies TEXT and says so."
  (lambda () (kill-new text) (message "Copied: %s" text)))

(defun +usage-beyond-view-suggestions (data)
  "What DATA, see `+usage-beyond-data', suggests, the most worth it first.
Each as `+usage-analytics-suggestions' has them; :do is what RET does."
  (let ((shell (alist-get 'shell data)) (desktop (alist-get 'desktop data)) (ai (alist-get 'ai data)) out)
    (cl-flet ((add (id seconds title do &rest why)
                (push (list :id (concat "outside:" id) :seconds seconds :impact (+usage-analytics-impact seconds)
                            :title title :do do :why (delq nil why))
                      out))
              (short (text) (truncate-string-to-width text 60 nil nil "…"))
              (typing (n text) (* n (/ (length text) 6.0))))
      (pcase-dolist (`(,command . ,n) (plist-get shell :long))
        (add (concat "alias:" (md5 command)) (typing n command)
             (format "Give it a short name: %s" (short command)) (+usage-beyond-view--copy command)
             (format "Typed %d times, %d characters each.  An alias or a small script would do.  RET copies the command."
                     n (length command))))
      (pcase-dolist (`(,program ,n ,failed) (plist-get shell :programs))
        (when (and (>= failed 3) (>= (* 4 failed) n))
          (let ((often (seq-find (lambda (f) (equal (+usage-beyond--program (car f)) program)) (plist-get shell :failing))))
            (add (concat "fails:" program) (* 10 failed)
                 (format "%s fails %d of %d times" program failed n)
                 (and often (+usage-beyond-view--copy (car often)))
                 (and often (format "Most often: %s, %d times.  RET copies it." (short (car often)) (cdr often)))))))
      ;; Both ways between two windows are one habit.
      (let (pairs)
        (pcase-dolist (`((,from . ,to) . ,n) (plist-get desktop :switch))
          (cl-incf (alist-get (sort (list from to) #'string<) pairs 0 nil #'equal) n))
        (pcase-dolist (`((,a ,b) . ,n) pairs)
          (when (>= n 20)
            (add (format "switch:%s:%s" a b) n
                 (format "Put %s and %s side by side" a b) nil
                 (format "%d changes between them.  On one workspace, or with a key that brings the other one here." n)))))
      (pcase-dolist (`(,text . ,n) (plist-get ai :same))
        (when (>= n 3)
          (add (concat "prompt:" (md5 text)) (+ (typing n text) (* 5 n))
               (format "Make a command of this prompt: “%s”" (short text)) (+usage-beyond-view--copy text)
               (format "Sent to agents %d times.  A slash command, a skill, or a line in CLAUDE.md.  RET copies it." n)))))
    (sort out (lambda (a b) (> (plist-get a :seconds) (plist-get b :seconds))))))

;;;; Drawing

(defun +usage-beyond-view-days (data)
  "DATA by day: ((DAY HOURS COMMANDS) …), the gaps filled.
HOURS are those a window had focus, COMMANDS those of the shell."
  (let* ((focus (plist-get (alist-get 'desktop data) :by-day)) (commands (plist-get (alist-get 'shell data) :by-day))
         (days (sort (delete-dups (mapcar #'car (append focus commands))) #'string<)) out)
    (when days
      (let ((time (date-to-time (concat (car days) " 12:00"))) (end (car (last days))) day)
        (while (progn (setq day (format-time-string "%F" time))
                      (push (list day (/ (alist-get day focus 0 nil #'equal) 3600.0) (alist-get day commands 0 nil #'equal)) out)
                      (string< day end))
          (setq time (time-add time 86400)))))
    (nreverse out)))

(defun +usage-beyond-view-grid (data)
  "Shell commands and prompts of DATA by weekday and hour, 168 counts."
  (let ((shell (plist-get (alist-get 'shell data) :grid)) (ai (plist-get (alist-get 'ai data) :grid)))
    (vconcat (cl-loop for i below 168 collect (+ (if shell (aref shell i) 0) (if ai (aref ai i) 0))))))

(defun +usage-beyond-view--bars (title rows &optional format)
  "Under TITLE, ROWS ((LABEL VALUE NOTE) …) as bars; nothing without any."
  (when rows
    (+usage-analytics--heading title)
    (+usage-analytics--hbars rows format)))

(defun +usage-beyond-view--list (title rows)
  "Under TITLE, ROWS ((TEXT . COUNT) …) as lines, cut to the window."
  (when rows
    (+usage-analytics--heading title)
    (pcase-dolist (`(,text . ,n) rows)
      (insert (format "  %4d×  %s\n" n (truncate-string-to-width text (max 40 (- (window-body-width) 12)) nil nil "…"))))))

(defun +usage-beyond-view--inline (label rows)
  "A line with LABEL and ROWS ((NAME . COUNT) …)."
  (when rows
    (insert "  " (propertize (string-pad label 10) 'face 'shadow)
            (mapconcat (lambda (r) (format "%s ×%d" (car r) (cdr r))) rows "   ") "\n")))

(defun +usage-beyond-view--figures (data)
  "The large figures of DATA."
  (let ((shell (alist-get 'shell data)) (desktop (alist-get 'desktop data)) (browser (alist-get 'browser data))
        (ai (alist-get 'ai data)))
    (cl-flet ((figure (value label)
                (insert (propertize (format "%10s" value) 'face '(:inherit bold :height 1.3))
                        "  " (propertize label 'face 'shadow) "\n")))
      (when-let* ((n (plist-get shell :count)))
        (figure (+usage-analytics--n n) (format "shell commands, %.0f a day; %d%% failed"
                                                (/ n (plist-get shell :days)) (round (* 100.0 (plist-get shell :failed)) n)))
        (figure (+usage-analytics--hours (plist-get shell :nix-seconds)) "waited for nix builds and switches"))
      (when-let* ((seconds (plist-get desktop :seconds)))
        (figure (+usage-analytics--hours seconds)
                (let ((days (max 1 (plist-get desktop :days))))
                  (format "with a window in focus, on %d recorded day%s" days (if (= days 1) "" "s"))))
        (figure (+usage-analytics--n (plist-get desktop :workspace))
                (format "workspace changes; %d glances (back within 10 s)" (plist-get desktop :back))))
      (when-let* ((visits (plist-get browser :visits)))
        (figure (+usage-analytics--n visits) (format "page visits on %d sites" (plist-get browser :count))))
      (when-let* ((n (plist-get ai :count)))
        (figure (+usage-analytics--n n) (format "prompts to coding agents, %d characters on average (3: more about them)"
                                                (plist-get ai :chars)))))))

(defun +usage-beyond-view-insert ()
  "Insert what you do outside Emacs, as read last; read it when that is old."
  (pcase-let* ((`(,time ,_ . ,data) (+usage-beyond-view--reading))
               (shell (alist-get 'shell data)) (desktop (alist-get 'desktop data)) (ai (alist-get 'ai data)))
    (unless (and time (< (- (float-time) time) 600))
      (+usage-beyond-view--read)
      (insert (propertize "\n  Reading the shell, desktop, browser and AI histories in the background …\n" 'face 'warning)))
    (cond
     ((null time))
     ((null data) (insert "\nNothing recorded in this range.\n"))
     (t
      (+usage-analytics--heading "Figures")
      (+usage-beyond-view--figures data)
      (+usage-analytics--heading "Suggestions")
      (+usage-analytics--insert-suggestions (+usage-beyond-view-suggestions data))
      (when-let* ((days (+usage-beyond-view-days data)))
        (+usage-analytics--heading "Per day")
        (+usage-analytics--day-chart days "hours with a window in focus" "shell commands"))
      (when (or shell ai)
        (+usage-analytics--heading "When (shell commands and prompts, weekday × hour)")
        (+usage-analytics--heatmap (+usage-beyond-view-grid data)))
      (+usage-beyond-view--bars "Shell: programs"
                                (mapcar (pcase-lambda (`(,program ,n ,failed))
                                          (list program n (and (> failed 0) (format "%d failed" failed))))
                                        (plist-get shell :programs)))
      (+usage-beyond-view--list "Shell: long commands typed again and again" (plist-get shell :long))
      (+usage-beyond-view--list "Shell: what failed most" (plist-get shell :failing))
      (+usage-beyond-view--bars "Shell: where"
                                (mapcar (lambda (d) (list (car d) (cdr d))) (plist-get shell :dirs)))
      (when (or (plist-get shell :git) (plist-get shell :nix))
        (+usage-analytics--heading "Shell: git and nix")
        (+usage-beyond-view--inline "git" (plist-get shell :git))
        (+usage-beyond-view--inline "nix" (plist-get shell :nix)))
      (+usage-beyond-view--bars "Desktop: time with focus"
                                (mapcar (lambda (w) (list (car w) (cdr w))) (plist-get desktop :time))
                                #'+usage-analytics--hours)
      (+usage-beyond-view--bars "Desktop: from window to window"
                                (mapcar (lambda (s) (list (format "%s → %s" (caar s) (cdar s)) (cdr s)))
                                        (plist-get desktop :switch)))
      (+usage-beyond-view--bars "Browser: sites"
                                (mapcar (lambda (s) (list (car s) (cdr s))) (plist-get (alist-get 'browser data) :sites)))
      (+usage-beyond-view--bars "Agents: projects"
                                (mapcar (lambda (p) (list (car p) (cdr p))) (plist-get ai :projects)))
      (+usage-beyond-view--list "Agents: said more than once" (plist-get ai :same))
      (when ai
        (+usage-analytics--heading "Agents: how prompts start, and familiar's requests in Emacs")
        (+usage-beyond-view--inline "agents" (plist-get ai :openers))
        (+usage-beyond-view--inline "familiar" (plist-get ai :familiar)))
      (when-let* ((windows (alist-get 'tmux data)))
        (+usage-analytics--heading "tmux, now")
        (dolist (w windows) (insert "  " (format "%s" w) "\n")))
      (pcase-dolist (`(,source . ,found) data)
        (when (eq (car-safe found) :error)
          (insert (propertize (format "\n  %s: not read (%s)\n" source (plist-get found :error)) 'face 'warning))))))))

;;;; Its data, for the export

(defun +usage-beyond-view-tables ()
  "What the page shows as tables, for `+analytics-export'."
  (let ((data (cddr (+usage-beyond-view--reading))) rows)
    (cl-flet ((add (what entries) (pcase-dolist (`(,name . ,n) entries) (push (list what (format "%s" name) n) rows))))
      (add "shell program" (mapcar (lambda (p) (cons (car p) (cadr p))) (plist-get (alist-get 'shell data) :programs)))
      (add "shell program failed" (mapcar (lambda (p) (cons (car p) (nth 2 p))) (plist-get (alist-get 'shell data) :programs)))
      (add "shell command repeated" (plist-get (alist-get 'shell data) :long))
      (add "shell command failed" (plist-get (alist-get 'shell data) :failing))
      (add "shell directory" (plist-get (alist-get 'shell data) :dirs))
      (add "window focus seconds" (mapcar (lambda (w) (cons (car w) (round (cdr w)))) (plist-get (alist-get 'desktop data) :time)))
      (add "window change" (mapcar (lambda (s) (cons (format "%s → %s" (caar s) (cdar s)) (cdr s)))
                                   (plist-get (alist-get 'desktop data) :switch)))
      (add "site" (plist-get (alist-get 'browser data) :sites))
      (add "agent project" (plist-get (alist-get 'ai data) :projects))
      (add "prompt repeated" (plist-get (alist-get 'ai data) :same)))
    (list (list "outside-emacs" '("what" "name" "count") (nreverse rows))
          (list "outside-suggestions" '("worth" "seconds" "suggestion" "evidence")
                (mapcar (lambda (s) (list (plist-get s :impact) (round (plist-get s :seconds)) (plist-get s :title)
                                          (string-join (plist-get s :why) " ")))
                        (+usage-beyond-view-suggestions data))))))

(provide '+usage-beyond-view)
;;; +usage-beyond-view.el ends here
