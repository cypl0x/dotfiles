;;; lisp/+prose-index.el --- What the prose files of a place look like, in figures -*- lexical-binding: t; -*-

;;; Commentary:
;;
;; For `+prose/analytics' on more than one text: each file's words,
;; sentences, reading ease, score and findings, kept in one local file.
;;
;; The checking runs in an Emacs of its own, at low priority: about 100 KB a
;; second, which is seconds for a vault and minutes for a whole home
;; directory, the first time.  After that only files that changed are read.
;; The same text in several places (a repository's worktrees) is checked
;; once and counted once.
;;
;; The index holds figures and one short example a rule and file.  It stays
;; on this machine, readable by you alone.
;;
;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(declare-function markdown-mode "ext:markdown-mode" ())
(declare-function well-formed-report-data "well-formed-report" (&optional beg end))
(defvar well-formed-time-file)
(defvar well-formed-words-file)

(defconst +prose-index--directory
  (file-name-directory (or load-file-name byte-compile-current-file buffer-file-name default-directory))
  "Where this file is; well-formed is beside it.")

(defvar +prose-index-file
  (expand-file-name "prose-index.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where the figures of each file are kept.")

(defvar +prose-index-extensions '("org" "md" "markdown" "txt" "tex" "rst" "adoc")
  "Extensions of the files that count as prose.")

(defvar +prose-index-max-size 200000
  "Files with more bytes than this are left out (logs, dumps, whole books).")

;;;; Which files

(defun +prose-index-files (directory)
  "The prose files under DIRECTORY that git would not ignore, none hidden."
  (let* ((default-directory (file-name-as-directory (expand-file-name directory)))
         (out (if (executable-find "fd")
                  (with-temp-buffer
                    (apply #'call-process "fd" nil '(t nil) nil "--type" "f" "--absolute-path"
                           "--size" (format "-%db" +prose-index-max-size)
                           (append (mapcan (lambda (e) (list "-e" e)) (copy-sequence +prose-index-extensions))
                                   (list "." default-directory)))
                    (split-string (buffer-string) "\n" t))
                (seq-filter
                 (lambda (f) (<= (or (file-attribute-size (file-attributes f)) 0) +prose-index-max-size))
                 (directory-files-recursively
                  default-directory (concat "\\." (regexp-opt +prose-index-extensions) "\\'")
                  nil (lambda (d) (not (string-prefix-p "." (file-name-nondirectory d)))))))))
    ;; A generated text tells nothing about anybody's writing.
    (seq-remove (lambda (f) (string-match-p "/\\(?:node_modules\\|target\\|dist\\|vendor\\|LICENSE\\|COPYING\\)[/.]" f))
                out)))

;;;; Which of them are yours

(defvar +prose-index-own-file
  (expand-file-name "prose-own.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Where it is kept which texts of a repository you wrote.")

(defvar +prose-index-not-yours '("~/Downloads/" "~/nltk_data/")
  "Directories outside any repository whose texts others wrote.")

(defconst +prose-index--own-script "
while [ $# -gt 1 ]; do
  root=$1 known=$2; shift 2
  head=$(git -C \"$root\" rev-parse -q --verify HEAD 2>/dev/null) || head=none
  [ \"$head\" = \"$known\" ] && continue
  printf 'R\\t%s\\t%s\\n' \"$head\" \"$root\"
  [ \"$head\" = none ] && continue
  name=$(git -C \"$root\" config user.name) mail=$(git -C \"$root\" config user.email)
  [ -n \"$name\" ] && [ -n \"$mail\" ] || continue
  git -C \"$root\" -c core.quotePath=false log -F --author=\"$name\" --author=\"$mail\" --name-only --format= -- $EXTENSIONS |
    sort -u | while IFS= read -r f; do printf 'F\\t%s\\n' \"$f\"; done
done"
  "Lists, for repositories given as ROOT HEAD pairs, the texts you committed to.
One whose head is still HEAD is left out.")

(defun +prose-index--own-read ()
  "What is known: a hash of repository to (HEAD . FILES), names from its root."
  (let ((table (make-hash-table :test #'equal)))
    (when (file-readable-p +prose-index-own-file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents +prose-index-own-file)
          (pcase-dolist (`(,root . ,entry) (read (current-buffer))) (puthash root entry table)))))
    table))

(defun +prose-index-by-repository (files)
  "FILES as ((ROOT . FILES) …); ROOT is nil for those in no repository."
  (let ((roots (make-hash-table :test #'equal)) (groups (make-hash-table :test #'equal)) out)
    (cl-labels ((root (directory)
                  (let ((known (gethash directory roots 'new)))
                    (if (not (eq known 'new)) known
                      (puthash directory
                               (let ((up (file-name-directory (directory-file-name directory))))
                                 (cond ((file-exists-p (concat directory ".git")) directory)
                                       ((or (null up) (equal up directory)) nil)
                                       (t (root up))))
                               roots)))))
      (dolist (file files) (push file (gethash (root (file-name-directory file)) groups))))
    (maphash (lambda (root those) (push (cons root (nreverse those)) out)) groups)
    out))

(defun +prose-index-own (files)
  "Those of FILES you wrote, and the repositories nothing is known of yet:
\(FILES . ROOTS).  Outside a repository all are yours but
those in `+prose-index-not-yours'; in one, those you
committed to, or all if that is half of them or more."
  (let ((table (+prose-index--own-read)) own unknown
        (not-yours (mapcar #'expand-file-name +prose-index-not-yours)))
    (pcase-dolist (`(,root . ,those) (+prose-index-by-repository files))
      (let ((entry (and root (gethash root table))))
        (cond ((null root)
               (setq own (append (seq-remove (lambda (f) (seq-some (lambda (d) (string-prefix-p d f)) not-yours)) those)
                                 own)))
              ((null entry) (push root unknown))
              (t (let* ((names (make-hash-table :test #'equal))
                        (mine (progn (dolist (name (cdr entry)) (puthash (concat root name) t names))
                                     (seq-filter (lambda (f) (gethash f names)) those))))
                   (setq own (append (if (>= (* 2 (length mine)) (length those)) those mine) own)))))))
    (cons own unknown)))

(defvar +prose-index--own-process nil "The process that asks git, while it runs.")

(defun +prose-index-own-update (files then)
  "Ask git in the background which of FILES you wrote.
Call THEN when done, with whether anything is new."
  (unless (process-live-p +prose-index--own-process)
    (let* ((table (+prose-index--own-read)) (buffer (generate-new-buffer " *prose own*" t))
           (process-environment
            (cons (concat "EXTENSIONS=" (mapconcat (lambda (e) (concat "*." e)) +prose-index-extensions " ")) process-environment)))
      (setq +prose-index--own-process
            (make-process
             :name "prose-own" :buffer buffer :noquery t :connection-type 'pipe
             :command (append (and (executable-find "nice") '("nice" "-n" "19"))
                              ;; -f: the patterns are git's, not the shell's.
                              (list "sh" "-f" "-c" +prose-index--own-script "sh")
                              (cl-loop for (root) in (+prose-index-by-repository files)
                                       when root append (list root (or (car (gethash root table)) "unknown"))))
             :sentinel
             (lambda (process _)
               (unless (process-live-p process)
                 (let (root new)
                   (with-current-buffer buffer
                     (dolist (line (split-string (buffer-string) "\n" t))
                       (pcase (split-string line "\t")
                         (`("R" ,head ,name) (setq root name new t) (puthash root (list head) table))
                         (`("F" ,name) (push name (cdr (gethash root table)))))))
                   (kill-buffer buffer)
                   (when (and new (zerop (process-exit-status process)))
                     (let ((print-length nil) (print-level nil) out)
                       (maphash (lambda (k v) (push (cons k v) out)) table)
                       (make-directory (file-name-directory +prose-index-own-file) t)
                       (with-file-modes #o600
                         (with-temp-file +prose-index-own-file (prin1 out (current-buffer))))))
                   (funcall then new)))))))))

;;;; The file

(defun +prose-index-read ()
  "The index: a hash of file name to record."
  (let ((table (make-hash-table :test #'equal)))
    (when (file-readable-p +prose-index-file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents +prose-index-file)
          (dolist (record (read (current-buffer))) (puthash (plist-get record :file) record table)))))
    table))

(defun +prose-index--write (table)
  "Keep TABLE; the file is put in place whole."
  (let ((print-length nil) (print-level nil) (temporary (concat +prose-index-file ".new")))
    (make-directory (file-name-directory +prose-index-file) t)
    (with-file-modes #o600
      (with-temp-file temporary
        (insert "(")
        (maphash (lambda (_ record) (prin1 record (current-buffer)) (insert "\n")) table)
        (insert ")")))
    (rename-file temporary +prose-index-file t)))

(defun +prose-index-stale (files table)
  "Those of FILES that TABLE does not know as they are now."
  (seq-filter (lambda (file)
                (let ((attributes (file-attributes file)) (record (gethash file table)))
                  (and attributes
                       (not (and record
                                 (= (plist-get record :mtime)
                                    (time-convert (file-attribute-modification-time attributes) 'integer))
                                 (= (plist-get record :size) (file-attribute-size attributes)))))))
              files))

;;;; Checking, in an Emacs of its own

(defun +prose-index-record (file)
  "The record of FILE: its figures, its findings by rule with an example."
  (with-temp-buffer
    (insert-file-contents file)
    (let* ((attributes (file-attributes file)) (hash (secure-hash 'md5 (current-buffer)))
           (default-directory (file-name-directory file)) rules)
      (delay-mode-hooks
        (pcase (downcase (or (file-name-extension file) ""))
          ("org" (let ((org-inhibit-startup t)) (ignore org-inhibit-startup) (org-mode)))
          ((and (or "md" "markdown") (guard (require 'markdown-mode nil t))) (markdown-mode))
          (_ (text-mode))))
      (let ((data (well-formed-report-data)))
        (dolist (finding (plist-get data :findings))
          (let ((entry (assq (nth 2 finding) rules)))
            (if entry (cl-incf (nth 1 entry))
              (push (list (nth 2 finding) 1 (nth 3 finding) (line-number-at-pos (car finding))
                          (truncate-string-to-width
                           (string-clean-whitespace (or (nth 6 finding) "")) 80 nil nil "…"))
                    rules))))
        (list :file file :hash hash
              :mtime (time-convert (file-attribute-modification-time attributes) 'integer)
              :size (file-attribute-size attributes)
              :words (length (plist-get data :words))
              :sentences (length (plist-get data :sentences))
              :long (seq-count (lambda (s) (> (cadr s) 30)) (plist-get data :sentences))
              :ease (round (alist-get 'ease (plist-get data :read)))
              :lang (plist-get data :lang)
              :score (alist-get 'overall (plist-get data :scores))
              :rules rules)))))

(defun +prose-index--load-compiled ()
  "Load well-formed compiled, from copies made for this process.
That takes half a second and makes the checking a third faster."
  (let* ((source (expand-file-name "well-formed" +prose-index--directory))
         (directory (make-temp-file "prose-index" t))
         (byte-compile-dest-file-function
          (lambda (file) (expand-file-name (concat (file-name-base file) ".elc") directory)))
         (byte-compile-warnings nil))
    (add-to-list 'load-path source)
    (unwind-protect
        (dolist (name '("well-formed" "well-formed-rules" "well-formed-report"))
          (let ((file (expand-file-name (concat name ".el") source)))
            (load (if (ignore-errors (byte-compile-file file))
                      (expand-file-name (concat name ".elc") directory)
                    file)
                  nil t)))
      (delete-directory directory t))))

(defun +prose-index-batch (list-file)
  "Check the files named in LIST-FILE and put them into the index.
Runs in the batch Emacs `+prose-index-update' starts; says how far it is on
stdout, and saves now and then, so a stopped run is not lost."
  (require 'org)
  (+prose-index--load-compiled)
  (let* ((files (with-temp-buffer (insert-file-contents list-file) (split-string (buffer-string) "\n" t)))
         (table (+prose-index-read)) (by-hash (make-hash-table :test #'equal))
         (total (length files)) (n 0) (saved (float-time)) (inhibit-message t))
    ;; What this process learns about writing time is not anybody's.
    (setq well-formed-time-file (make-temp-name "/tmp/none") well-formed-words-file well-formed-time-file
          kill-emacs-hook nil)
    (maphash (lambda (_ r) (puthash (plist-get r :hash) r by-hash)) table)
    (dolist (file files)
      (setq n (1+ n))
      (condition-case nil
          (let* ((attributes (file-attributes file))
                 (hash (with-temp-buffer (insert-file-contents file) (secure-hash 'md5 (current-buffer))))
                 (same (gethash hash by-hash))
                 (record (if (not same) (+prose-index-record file)
                           (plist-put (plist-put (plist-put (copy-sequence same) :file file)
                                                 :mtime (time-convert (file-attribute-modification-time attributes) 'integer))
                                      :size (file-attribute-size attributes)))))
            (puthash hash record by-hash)
            (puthash file record table))
        ;; Unreadable, or gone meanwhile: known as empty, not asked about again.
        (error (when-let* ((attributes (file-attributes file)))
                 (puthash file (list :file file :hash file :size (file-attribute-size attributes)
                                     :mtime (time-convert (file-attribute-modification-time attributes) 'integer)
                                     :words 0)
                          table))))
      (when (or (zerop (% n 10)) (= n total)) (princ (format "%d/%d\n" n total)))
      (when (> (- (float-time) saved) 20)
        (+prose-index--write table)
        (setq saved (float-time))))
    (+prose-index--write table)))

(defvar +prose-index--process nil "The batch Emacs that checks, while it runs.")
(defvar +prose-index-progress nil "(DONE . TOTAL) of the check that runs, or nil.")

(defun +prose-index-update (files then)
  "Check FILES in the background; call THEN when done, with whether it worked."
  (when (process-live-p +prose-index--process)
    (user-error "A check runs already (%s of %s files)" (car +prose-index-progress) (cdr +prose-index-progress)))
  (let ((list-file (make-temp-file "prose-files"))
        (command (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                       "-L" +prose-index--directory
                       "-L" (expand-file-name "well-formed" +prose-index--directory)
                       "--eval" (format "(setq +prose-index-file %S)" +prose-index-file)
                       "-l" (expand-file-name "+prose-index.el" +prose-index--directory))))
    (write-region (string-join files "\n") nil list-file nil 'silent)
    (setq +prose-index-progress (cons 0 (length files))
          +prose-index--process
          (make-process
           :name "prose-index" :buffer nil :noquery t :connection-type 'pipe
           :command (append (and (executable-find "nice") '("nice" "-n" "19")) command
                            (list "--eval" (format "(+prose-index-batch %S)" list-file)))
           :filter (lambda (_ text)
                     (when (string-match "\\([0-9]+\\)/[0-9]+\n\\'" text)
                       (setcar +prose-index-progress (string-to-number (match-string 1 text)))))
           :sentinel (lambda (process _)
                       (unless (process-live-p process)
                         (setq +prose-index-progress nil)
                         (ignore-errors (delete-file list-file))
                         (funcall then (zerop (process-exit-status process)))))))))

(defun +prose-index-stop ()
  "Stop the check that runs; what it has saved stays."
  (interactive)
  (if (process-live-p +prose-index--process) (delete-process +prose-index--process)
    (user-error "No check runs")))

;;;; Many files as one

(defun +prose-index-records (files table &optional since)
  "The records of FILES in TABLE, each text once; SINCE: changed after it."
  (let ((seen (make-hash-table :test #'equal)))
    (cl-loop for file in files
             for record = (gethash file table)
             when (and record (> (plist-get record :words) 0)
                       (or (null since) (>= (plist-get record :mtime) since))
                       (not (gethash (plist-get record :hash) seen)))
             do (puthash (plist-get record :hash) t seen) and collect record)))

(defun +prose-index-sum (records)
  "RECORDS together: :files :words :sentences :long :ease :score :rules.
Ease and score are means weighted by words.  :rules is a list
\(ID COUNT LEVEL FILES EXAMPLE), the most weight first, EXAMPLE a list
\(FILE LINE TEXT) from the file that has the rule most."
  (let ((words 0) (sentences 0) (long 0) (ease 0.0) (score 0.0)
        (rules (make-hash-table :test #'eq)) list)
    (dolist (r records)
      (let ((w (plist-get r :words)))
        (cl-incf words w) (cl-incf sentences (plist-get r :sentences)) (cl-incf long (plist-get r :long))
        (cl-incf ease (* w (max 0 (min 100 (plist-get r :ease))))) (cl-incf score (* w (plist-get r :score))))
      (pcase-dolist (`(,id ,n ,level ,line ,text) (plist-get r :rules))
        (pcase-let ((`(,count ,_ ,files ,most ,example) (or (gethash id rules) '(0 nil 0 0 nil))))
          (puthash id (list (+ count n) level (1+ files) (max most n)
                            (if (> n most) (list (plist-get r :file) line text) example))
                   rules))))
    (maphash (lambda (id v) (push (list id (nth 0 v) (nth 1 v) (nth 2 v) (nth 4 v)) list)) rules)
    (list :files (length records) :words words :sentences sentences :long long
          :ease (/ ease (max 1 words)) :score (/ score (max 1 words))
          :rules (sort list (lambda (a b) (> (+prose-index-weight a) (+prose-index-weight b)))))))

(defun +prose-index-weight (rule)
  "What RULE, (ID COUNT LEVEL …), weighs in the score."
  (* (nth 1 rule) (pcase (nth 2 rule) ('error 4.0) ('warning 2.0) (_ 0.7))))

(provide '+prose-index)
;;; +prose-index.el ends here
