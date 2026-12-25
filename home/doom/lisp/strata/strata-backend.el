;;; strata-backend.el --- Versions of whole projects, kept by other tools -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; The record has every edit made in Emacs.  What it can't have is what other
;; programs write, and files that were deleted.  So whole projects are also
;; given to version control, a few seconds after a save and every few minutes.
;;
;; A backend must do three things: save a version, list the versions, and
;; give one back into an empty directory.  Several work side by side; each
;; has a queue of its own, so a slow one holds up no other.  All that writes
;; runs beside Emacs.
;;
;;   git     a repository of strata's own for each project.  The project's
;;           own index, branches and objects are never touched, nothing of it
;;           goes along with a push, and a project without git has one too.
;;   restic  encrypted, may be on another machine; with the project's .git.
;;
;; Files that git ignores are not saved.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'strata-record)

(defcustom strata-backends '(git)
  "Which tools keep versions of the projects, the first one leading."
  :type '(repeat symbol)
  :group 'strata)

(defcustom strata-backend-delay 5
  "Seconds after a save until a version is made."
  :type 'number
  :group 'strata)

(defcustom strata-backend-interval 300
  "Seconds between looks at projects for what other programs wrote."
  :type 'number
  :group 'strata)

(defcustom strata-backend-most 300
  "Megabytes a project may have for a version to be made without being asked."
  :type 'natnum
  :group 'strata)

(defcustom strata-backend-pauses '((restic . 3600))
  "Seconds between two versions of a project, for the slower backends."
  :type '(alist :key-type symbol :value-type number)
  :group 'strata)

(defcustom strata-backend-exclude '("/nix/store/" "/tmp/" "/proc/" "/run/")
  "Directories below which no project is kept."
  :type '(repeat directory)
  :group 'strata)

(defcustom strata-user-name t
  "What you are called beside your own edits.
t takes your name from Emacs (`user-full-name'), else from git, else your
login name.  A string is used as it is.  nil shows just \"you\"."
  :type '(choice (const :tag "Your name from Emacs, git or the system" t)
                 (string :tag "This name") (const :tag "Just \"you\"" nil))
  :group 'strata)

(defvar strata--git-name nil "Your name in git, once it was looked up; `none' if there is none.")

(defun strata-user-name ()
  "Your name as `strata-user-name' says, or nil."
  (cl-flet ((name (string) (and (stringp string) (not (string-blank-p string)) (string-trim string))))
    (if (not (eq t strata-user-name)) (name strata-user-name)
      (or (name user-full-name)
          (progn
            (unless strata--git-name
              (setq strata--git-name
                    (or (ignore-errors
                          (with-temp-buffer
                            (setq default-directory (expand-file-name "~/"))
                            (and (eq 0 (call-process "git" nil t nil "config" "--global" "user.name"))
                                 (name (buffer-string)))))
                        'none)))
            (name strata--git-name))
          (name user-login-name)))))

(defvar strata-backend-roots-functions nil
  "Functions that return directories in which other programs are at work.")

(defvar strata-backend-look-hook nil "Run after the regular look at the projects.")
(defvar strata-backend-version-functions nil "Called with a job that made a new version.")

(cl-defstruct (strata-job (:constructor strata-job--make) (:copier nil))
  "How far a backend is with a project."
  backend root
  process                               ; the one that saves now
  again                                 ; non-nil: once more when it is done
  (time 0.0)                            ; when it last began
  version made                          ; the last one made, and when
  (count 0) (spent 0.0)
  error                                 ; why the last one failed
  refused)                              ; non-nil: too large, not kept

(defvar strata-backend--jobs (make-hash-table :test 'equal) "(BACKEND . ROOT) to its job.")
(defvar strata-backend--roots nil "Projects in which something was edited.")
(defvar strata-backend--soon nil "Timer for the projects just saved in.")
(defvar strata-backend--regular nil "Timer for all projects.")
(defvar strata-backend--noted (make-hash-table) "Document to its last step in a version.")
(defvar strata-backend--since 0 "When versions began to be made, in milliseconds.")

;;;; What a backend does

(cl-defgeneric strata-backend-save-command (backend root note)
  "How BACKEND saves ROOT as it is, with NOTE: (ENVIRONMENT PROGRAM ARGS...).
It runs beside Emacs in ROOT and prints the name of the new version, or
nothing if nothing had changed.  Exit status 4 means too large.")

(cl-defgeneric strata-backend-versions (backend root &optional file)
  "The versions BACKEND has of ROOT, or only those where FILE changed.
A list of (VERSION TIME NOTE), newest first; TIME is in seconds.")

(cl-defgeneric strata-backend-fetch (backend root version target &optional file)
  "Put ROOT as it was in VERSION of BACKEND into the empty directory TARGET.
With FILE, relative to ROOT, only that one.")

(defun strata-backend--directory (backend root)
  "Where BACKEND keeps what it has of ROOT, if that is on this machine."
  (let ((root (directory-file-name (expand-file-name root))))
    (expand-file-name (format "%s/%s-%s" backend (file-name-nondirectory root)
                              (substring (sha1 root) 0 10))
                      strata-directory)))

(defun strata-backend--call (environment program &rest args)
  "The output of PROGRAM with ARGS and ENVIRONMENT; an error if it fails.
Some take many seconds: Emacs goes on with everything else meanwhile, and
\\[keyboard-quit] ends it."
  (with-temp-buffer
    (let* ((process-environment (append environment process-environment))
           (default-directory temporary-file-directory)
           (coding-system-for-read 'utf-8-unix)
           (process (make-process :name "strata-ask" :buffer (current-buffer) :noquery t
                                  :connection-type 'pipe :command (cons program args)
                                  :sentinel #'ignore)))
      (unwind-protect
          (progn
            (while (accept-process-output process))
            (while (process-live-p process) (accept-process-output process 0.01)))
        (when (process-live-p process) (delete-process process)))
      (unless (eq 0 (process-exit-status process))
        (error "%s: %s" program (string-trim (buffer-string))))
      (buffer-string))))

;;;; git

(defun strata-backend--git-environment (root)
  "The environment in which git works for ROOT in strata's repository."
  (let ((dir (strata-backend--directory 'git root)))
    (append (list (concat "GIT_DIR=" dir)
                  (concat "GIT_WORK_TREE=" (directory-file-name (expand-file-name root)))
                  (concat "GIT_INDEX_FILE=" dir "/index"))
            ;; Names without a value are taken out.
            '("GIT_OBJECT_DIRECTORY" "GIT_ALTERNATE_OBJECT_DIRECTORIES" "GIT_COMMON_DIR"
              "GIT_NAMESPACE" "GIT_PREFIX" "GIT_CEILING_DIRECTORIES"
              "GIT_OPTIONAL_LOCKS=0" "GIT_TERMINAL_PROMPT=0" "LC_ALL=C.UTF-8"
              "GIT_COMMITTER_NAME=strata" "GIT_COMMITTER_EMAIL=strata@localhost"
              "GIT_AUTHOR_NAME=strata" "GIT_AUTHOR_EMAIL=strata@localhost"))))

(defconst strata-backend--git-script "
umask 077
if [ ! -f \"$GIT_DIR/strata\" ]; then
  mkdir -p \"$GIT_DIR\" &&
    env -u GIT_WORK_TREE -u GIT_INDEX_FILE git init -q --bare \"$GIT_DIR\" >&2 || exit 1
  git config core.bare false
  git config core.hooksPath /dev/null
  git config core.autocrlf false
  git config core.safecrlf false
  git config core.fsmonitor false
  git config core.logAllRefUpdates false
  git config gc.autoDetach false
  # Each file as it is, whatever the project does to them.
  mkdir -p \"$GIT_DIR/info\"
  echo '* -text -filter -ident -eol -working-tree-encoding' >\"$GIT_DIR/info/attributes\"
  printf '%s\\n' \"$GIT_WORK_TREE\" >\"$GIT_DIR/strata\"
fi
# Left by a process that was killed.
find \"$GIT_DIR\" -maxdepth 1 -name index.lock -mmin +10 -delete
own=$GIT_WORK_TREE/.git
[ -f \"$own/info/exclude\" ] && cat \"$own/info/exclude\" >\"$GIT_DIR/info/exclude\"
last=$(git rev-parse -q --verify refs/heads/strata)
if [ -z \"$last\" ]; then
  size=$(git ls-files -o --exclude-standard -z | du -ck --files0-from=- 2>/dev/null | tail -n 1 | cut -f 1)
  [ \"${size:-0}\" -gt \"$STRATA_MOST\" ] && exit 4
fi
failed=0
git -c advice.addEmbeddedRepo=false add -A --ignore-errors . >&2 || failed=1
tree=$(git write-tree) || exit 1
if [ -z \"$last\" ] || [ \"$tree\" != \"$(git rev-parse \"$last^{tree}\")\" ]; then
  new=$(git commit-tree \"$tree\" ${last:+-p \"$last\"} -m \"$1\") || exit 1
  git update-ref refs/heads/strata \"$new\" || exit 1
  echo \"$new\"
  git gc --auto -q >&2
fi
exit $failed
" "What makes a version with git; its argument is the note.")

(cl-defmethod strata-backend-save-command ((_backend (eql 'git)) root note)
  "Save ROOT with NOTE in strata's own repository."
  (list (cons (format "STRATA_MOST=%d" (* 1024 strata-backend-most))
              (strata-backend--git-environment root))
        "sh" "-c" strata-backend--git-script "strata" note))

(defun strata-backend--git (root &rest args)
  "Call git with ARGS on strata's repository of ROOT."
  (apply #'strata-backend--call (strata-backend--git-environment root) "git" args))

(cl-defmethod strata-backend-versions ((_backend (eql 'git)) root &optional file)
  "The commits with ROOT, or those that changed FILE."
  (when (and (file-exists-p (expand-file-name "strata" (strata-backend--directory 'git root)))
             (not (equal "" (strata-backend--git root "for-each-ref" "refs/heads/strata"))))
    (mapcar (lambda (entry)
              (pcase-let ((`(,version ,time ,note) (split-string entry "\0")))
                (list version (string-to-number time) (string-trim note))))
            (split-string (apply #'strata-backend--git root "log" "--format=%H%x00%ct%x00%B%x01"
                                 "refs/heads/strata"
                                 (and file (list "--" (concat ":(top,literal)" file))))
                          "\1\n?" t))))

(cl-defmethod strata-backend-fetch ((_backend (eql 'git)) root version target &optional file)
  "Put VERSION of ROOT, or its FILE, into TARGET."
  (let* ((index (make-temp-name (expand-file-name "fetch-" (strata-backend--directory 'git root))))
         (environment (append (list (concat "GIT_INDEX_FILE=" index)
                                    (concat "GIT_WORK_TREE=" (directory-file-name
                                                              (expand-file-name target))))
                              (strata-backend--git-environment root))))
    (unwind-protect
        (progn
          (strata-backend--call environment "git" "read-tree" version)
          (if file
              (strata-backend--call environment "git" "-C" (expand-file-name target)
                                    "checkout-index" "--" file)
            (strata-backend--call environment "git" "-C" (expand-file-name target)
                                  "checkout-index" "-a")))
      (ignore-errors (delete-file index)))))

;;;; restic

(defcustom strata-restic-repository nil
  "Where restic keeps the projects, as it names repositories; nil: nowhere."
  :type '(choice (const nil) string)
  :group 'strata)

(defcustom strata-restic-password-command nil
  "A command that prints restic's password."
  :type '(choice (const nil) string)
  :group 'strata)

(defun strata-backend--restic-environment ()
  "The environment restic needs."
  (unless (and strata-restic-repository strata-restic-password-command)
    (error "Set `strata-restic-repository' and `strata-restic-password-command'"))
  (list (concat "RESTIC_REPOSITORY=" strata-restic-repository)
        (concat "RESTIC_PASSWORD_COMMAND=" strata-restic-password-command)
        "RESTIC_PASSWORD" "RESTIC_PASSWORD_FILE" "RESTIC_PROGRESS_FPS=0"))

(defconst strata-backend--restic-script "
umask 077
root=$PWD
export GIT_OPTIONAL_LOCKS=0
list=$(mktemp) || exit 1
trap 'rm -f \"$list\"' EXIT
# What git ignores, as patterns that mean just that file.
if git rev-parse -q --git-dir >/dev/null 2>&1; then
  git -c core.quotePath=false ls-files -oi --exclude-standard --directory |
    awk -v root=\"$root\" '/^\"/ { next }
      { gsub(/[][*?\\\\]/, \"\\\\\\\\&\"); gsub(/\\$/, \"$$\"); sub(/\\/$/, \"\"); print root \"/\" $0 }' >\"$list\"
fi
restic snapshots -q --latest 1 >/dev/null 2>&1 || restic init -q >&2 || exit 1
restic backup --json --skip-if-unchanged --exclude-file \"$list\" --tag strata --tag \"$1\" . |
  sed -n 's/.*\"message_type\":\"summary\".*\"snapshot_id\":\"\\([0-9a-f]*\\)\".*/\\1/p'
" "What makes a version with restic; its argument is the note.")

(cl-defmethod strata-backend-save-command ((_backend (eql 'restic)) _root note)
  "Save the project with NOTE as a tag."
  (list (strata-backend--restic-environment)
        "sh" "-c" strata-backend--restic-script "strata"
        ;; A comma would make two tags of it.
        (string-replace "," ";" (car (split-string note "\n")))))

(cl-defmethod strata-backend-versions ((_backend (eql 'restic)) root &optional file)
  "The snapshots of ROOT; with FILE those where it is not as in the one before."
  (let* ((root (directory-file-name (expand-file-name root))) before found)
    (dolist (snapshot (sort (append (json-parse-string
                                     (strata-backend--call (strata-backend--restic-environment)
                                                           "restic" "snapshots" "--json" "--tag" "strata"
                                                           "--path" root)
                                     :object-type 'alist :array-type 'list)
                                    nil)
                            (lambda (a b) (string< (alist-get 'time a) (alist-get 'time b))))
                      found)
      (let* ((id (alist-get 'id snapshot))
             (state (and file
                         (cl-loop for line in (split-string
                                               (strata-backend--call
                                                (strata-backend--restic-environment) "restic" "ls" "--json"
                                                id (concat "/" file))
                                               "\n" t)
                                  for node = (json-parse-string line :object-type 'alist)
                                  when (equal (alist-get 'path node) (concat "/" file))
                                  return (list (alist-get 'size node) (alist-get 'mtime node))))))
        (when (or (not file) (and state (not (equal state before))))
          (push (list id (float-time (date-to-time (alist-get 'time snapshot)))
                      (or (cl-find "strata" (alist-get 'tags snapshot) :test-not #'equal) ""))
                found))
        (setq before state)))))

(cl-defmethod strata-backend-fetch ((_backend (eql 'restic)) _root version target &optional file)
  "Put VERSION, or its FILE, into TARGET."
  (apply #'strata-backend--call (strata-backend--restic-environment)
         "restic" "restore" "-q" version "--target" (expand-file-name target)
         (and file (list "--include"
                         (concat "/" (replace-regexp-in-string "[][*?\\\\]" "\\\\\\&" file))))))

;;;; When

(defun strata-backend-root (directory)
  "The project DIRECTORY is in, or nil if it is in none that is kept."
  (when (and directory (not (file-remote-p directory)))
    (when-let* ((root (locate-dominating-file directory ".git"))
                (root (file-name-as-directory (file-truename root))))
      (unless (or (cl-some (lambda (other) (string-prefix-p other root)) strata-backend-exclude)
                  (string-prefix-p (file-name-as-directory (file-truename strata-directory)) root))
        root))))

(defun strata-backend--note (root)
  "What was edited in ROOT since the last version, and by whom."
  (let ((store (cl-find 'sqlite strata--open :key #'strata-store-type)) lines names trailers)
    (when store
      (let (authors)
        (maphash
         (lambda (_ doc)
           (when-let* (((strata-doc-p doc)) (file (strata-doc-file doc))
                       ((string-prefix-p root file)) (id (strata-doc-id doc))
                       (seq (strata-doc-seq doc)) (from (or (gethash id strata-backend--noted)
                                 (strata-store-step-before store id strata-backend--since)))
                       ((> seq from)))
             (puthash id seq strata-backend--noted)
             (let (counts)
               (pcase-dolist (`(,who ,count) (strata-store-authors store id from seq))
                 (let* ((who (gethash who (or authors (setq authors (strata-store-who store)))))
                        (name (pcase (plist-get who :author)
                                ('user (or (strata-user-name) "you")) ('agent (or (plist-get who :name) "agent"))
                                ('disk "disk") ('program (or (plist-get who :name) "Emacs")) (_ "unknown"))))
                   (cl-incf (alist-get name counts 0 nil #'equal) count)))
               (when counts
                 (push (format "%s: %s" (file-relative-name file root)
                               (mapconcat (lambda (entry) (format "%d by %s" (cdr entry) (car entry)))
                                          (sort counts (lambda (a b) (> (cdr a) (cdr b)))) ", "))
                       lines)
                 (push (file-name-nondirectory file) names)
                 (push (format "Strata-Steps: %d %d-%d" id (1+ from) seq) trailers)))))
         strata--docs)))
    (if (not lines) "Written outside Emacs"
      (concat (if (cdr lines) (string-join (delete-dups names) ", ") (car lines)) "\n\n"
              (and (cdr lines) (concat (string-join lines "\n") "\n\n"))
              (string-join trailers "\n") "\n"))))

(defun strata-backend-save (root &optional anyway)
  "Give ROOT as it is now to every backend.
ANYWAY non-nil: also to those that paused, failed or refused."
  (interactive (list (or (strata-backend-root default-directory) (user-error "No project here")) t))
  (let ((note (strata-backend--note root)))
    (dolist (backend strata-backends)
      (let* ((key (cons backend root))
             (job (or (gethash key strata-backend--jobs)
                      (puthash key (strata-job--make :backend backend :root root)
                               strata-backend--jobs))))
        (cond
         ((and (strata-job-refused job) (not anyway)))
         ((process-live-p (strata-job-process job))
          (setf (strata-job-again job) (concat (strata-job-again job) note)))
         ((and (not anyway)
               (< (- (float-time) (strata-job-time job)) (alist-get backend strata-backend-pauses 0))))
         (t (strata-backend--start job note anyway)))))))

(defun strata-backend--start (job note &optional anyway)
  "Begin the save JOB with NOTE; ANYWAY non-nil: however large it is."
  (condition-case err
      (pcase-let* ((strata-backend-most (if anyway 1000000 strata-backend-most))
                   (`(,environment . ,command)
                    (strata-backend-save-command (strata-job-backend job) (strata-job-root job) note))
                   (default-directory (strata-job-root job))
                   (process-environment (append environment process-environment))
                   (errors (generate-new-buffer " *strata errors*" t))
                   (output (generate-new-buffer " *strata version*" t)))
        (setf (strata-job-time job) (float-time) (strata-job-again job) nil
              (strata-job-process job)
              (make-process :name "strata-save" :buffer output :stderr errors :noquery t
                            :connection-type 'pipe :command command
                            :sentinel (lambda (process _event)
                                        (unless (process-live-p process)
                                          (strata-backend--done job process errors)))))
        (when-let* ((process (get-buffer-process errors)))
          (set-process-query-on-exit-flag process nil)
          (set-process-sentinel process #'ignore)))
    (error (strata-backend--failed job (error-message-string err)))))

(defun strata-backend--done (job process errors)
  "Note how PROCESS ended for JOB; ERRORS is the buffer with what it said."
  (let ((status (process-exit-status process)) (output (process-buffer process)))
    (accept-process-output (get-buffer-process errors) 0.01)
    (let ((version (with-current-buffer output (string-trim (buffer-string))))
          (said (with-current-buffer errors (string-trim (buffer-string)))))
      (kill-buffer output) (kill-buffer errors)
      (cl-incf (strata-job-spent job) (- (float-time) (strata-job-time job)))
      (unless (equal version "")
        (setf (strata-job-version job) version (strata-job-made job) (float-time))
        (cl-incf (strata-job-count job))
        (with-demoted-errors "strata: %S"
          (run-hook-with-args 'strata-backend-version-functions job)))
      (pcase status
        (0 (setf (strata-job-error job) nil (strata-job-refused job) nil))
        (4 (setf (strata-job-refused job) t))
        (_ (strata-backend--failed job (if (equal said "") (format "exit status %s" status) said))))
      (when-let* ((note (strata-job-again job))) (strata-backend--start job note)))))

(defun strata-backend--failed (job message)
  "Note that JOB failed with MESSAGE; it is said once and tried again later."
  (unless (strata-job-error job)
    (display-warning 'strata (format "%s could not save %s: %s" (strata-job-backend job)
                                     (abbreviate-file-name (strata-job-root job)) message)))
  (setf (strata-job-error job) message))

(defun strata-backend--saved ()
  "A file was saved: a version of its project is due."
  (ignore-errors
    (when-let* ((root (and buffer-file-name (strata-backend-root default-directory))))
      (cl-pushnew root strata-backend--roots :test #'equal)
      (unless (timerp strata-backend--soon)
        (setq strata-backend--soon
              (run-with-timer strata-backend-delay nil #'strata-backend--run-soon (list root))))
      (cl-pushnew root (car (timer--args strata-backend--soon)) :test #'equal))))

(defun strata-backend--run-soon (roots)
  "Make versions of ROOTS."
  (setq strata-backend--soon nil)
  (mapc #'strata-backend-save roots))

(defun strata-backend--look ()
  "Make versions of all projects in which something changed."
  (dolist (directory (mapcan (lambda (fn) (ignore-errors (copy-sequence (funcall fn))))
                             (copy-sequence strata-backend-roots-functions)))
    (when-let* ((root (ignore-errors (strata-backend-root directory))))
      (cl-pushnew root strata-backend--roots :test #'equal)))
  (dolist (root strata-backend--roots)
    (if (file-directory-p root) (strata-backend-save root)
      (setq strata-backend--roots (remove root strata-backend--roots))))
  (run-hooks 'strata-backend-look-hook))

;;;###autoload
(define-minor-mode strata-backend-mode
  "Keep versions of whole projects with the tools in `strata-backends'."
  :global t
  :group 'strata
  (remove-hook 'after-save-hook #'strata-backend--saved)
  (when (timerp strata-backend--regular) (cancel-timer strata-backend--regular))
  (when (timerp strata-backend--soon) (cancel-timer strata-backend--soon))
  (setq strata-backend--soon nil strata-backend--regular nil)
  (when strata-backend-mode
    (setq strata-backend--since (strata--now))
    (add-hook 'after-save-hook #'strata-backend--saved 95)
    (setq strata-backend--regular
          (run-with-timer strata-backend-interval strata-backend-interval #'strata-backend--look))))

(defun strata-backend-status ()
  "Show what the backends did since Emacs started."
  (interactive)
  (let (lines)
    (maphash (lambda (key job)
               (push (format "%-7s %-32s %s" (car key) (abbreviate-file-name (cdr key))
                             (cond ((strata-job-refused job)
                                    (format "not kept: over %d MB (M-x strata-backend-save there keeps it)"
                                            strata-backend-most))
                                   ((strata-job-error job) (concat "failed: " (strata-job-error job)))
                                   (t (format "%d versions, looked %s" (strata-job-count job)
                                              (format-time-string "%H:%M:%S" (strata-job-time job))))))
                     lines))
             strata-backend--jobs)
    (message "%s" (if lines (string-join (sort lines #'string<) "\n") "No project was saved in yet"))))

(provide 'strata-backend)
;;; strata-backend.el ends here
