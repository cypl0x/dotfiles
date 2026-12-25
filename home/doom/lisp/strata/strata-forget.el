;;; strata-forget.el --- Remove a text from the record and all versions -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; The record keeps everything, so also a password typed or pasted by
;; mistake.  `strata-forget' removes a text everywhere strata keeps it: each
;; letter becomes an x, so that every other place stays where it was and the
;; record can still be played back.
;;
;;   the record   A text typed letter by letter is in no single step.  Each
;;                document is played back; where the text stood at any moment,
;;                its letters are followed to the steps that brought them and
;;                those that took them away.
;;   git          Strata's own repositories are written anew, with the times
;;                they had.  The project's own is only looked at.
;;   restic       What is in a snapshot can't be changed: the snapshots of a
;;                project since the text first showed up are removed.
;;
;; Another Emacs does the work; this one goes on recording meanwhile.
;;
;; `strata-watch-mode' has gitleaks read what each version brought and
;; says so when that looks like a password or a key.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'subr-x)
(require 'strata-store)
(require 'strata-backend)

(declare-function strata-commit--scan "strata-commit")
(declare-function strata-commit--run "strata-commit")

(defun strata-forget--blank (text)
  "TEXT with an x for every character but line breaks."
  (replace-regexp-in-string "[^\n]" "x" text t t))

;;;; Places: sorted lists of (FROM . TO), which don't overlap

(defun strata-forget--join (&rest lists)
  "The places in any of LISTS."
  (let (result)
    (dolist (place (sort (apply #'append (mapcar #'copy-sequence lists))
                         (lambda (a b) (< (car a) (car b)))))
      (if (and result (<= (car place) (cdar result)))
          (setcar result (cons (caar result) (max (cdar result) (cdr place))))
        (push place result)))
    (nreverse result)))

(defun strata-forget--move (places pos old new)
  "PLACES after OLD characters at POS became NEW ones; those in there are gone."
  (cl-loop for (from . to) in places
           when (< from pos) collect (cons from (min to pos))
           when (> to (+ pos old))
           collect (cons (+ (max from (+ pos old)) (- new old)) (+ to (- new old)))))

(defun strata-forget--within (places pos length)
  "Those of PLACES in the LENGTH characters at POS, counted from there."
  (cl-loop for (from . to) in places
           for a = (max from pos) for b = (min to (+ pos length))
           when (< a b) collect (cons (- a pos) (- b pos))))

(defun strata-forget--shift (places by)
  "PLACES, BY characters further on."
  (mapcar (lambda (place) (cons (+ by (car place)) (+ by (cdr place)))) places))

(defun strata-forget--put-x (text places)
  "TEXT with an x for each character at PLACES, counted from 0."
  (if (null places) text
    (let ((at 0) pieces)
      (pcase-dolist (`(,from . ,to) places)
        (push (substring text at from) pieces)
        (push (strata-forget--blank (substring text from to)) pieces)
        (setq at to))
      (apply #'concat (nreverse (cons (substring text at) pieces))))))

(defun strata-forget--plain (text needle)
  "TEXT with NEEDLE made unreadable wherever it is."
  (if (and text (string-search needle text))
      (string-replace needle (strata-forget--blank needle) text)
    text))

;;;; One document

(defun strata-forget--found (needle from to)
  "Where NEEDLE is between FROM and TO in the current buffer."
  (let (places)
    (save-excursion
      (goto-char (max 1 from))
      (while (search-forward needle (min to (point-max)) t)
        (push (cons (match-beginning 0) (match-end 0)) places)
        ;; It may overlap itself.
        (goto-char (1+ (match-beginning 0)))))
    (strata-forget--join places)))

(defun strata-forget--play (steps body fn)
  "Play STEPS back in the current buffer and call FN after each with its index.
BODY gives the text for a hash.  Nil if they don't fit together."
  (let ((wanted (make-hash-table)) (states (make-hash-table)) (fits t))
    (cl-loop for step across steps
             when (plist-get step :ref) do (puthash (plist-get step :ref) t wanted))
    (buffer-disable-undo)
    (cl-loop
     for step across steps for i from 0 while fits do
     (pcase (plist-get step :kind)
       ('base (let ((text (funcall body (plist-get step :hash))))
                (erase-buffer)
                (set-buffer-multibyte (not (eql 0 (plist-get step :pos))))
                (if (null text) (setq fits nil)
                  (insert (if enable-multibyte-characters text (string-to-unibyte text))))))
       ('goto (let ((text (gethash (plist-get step :ref) states)))
                (erase-buffer)
                (if text (insert text) (setq fits nil))))
       ((or 'mark 'close))
       (_ (let* ((pos (plist-get step :pos)) (del (plist-get step :del)) (end (+ pos (length del))))
            (if (not (and (<= end (point-max)) (equal del (buffer-substring-no-properties pos end))))
                (setq fits nil)
              (goto-char pos) (delete-region pos end) (insert (plist-get step :ins))))))
     (when fits
       (funcall fn i)
       (when (gethash (plist-get step :seq) wanted)
         (puthash (plist-get step :seq) (buffer-string) states))))
    fits))

(defun strata-forget--places (steps found)
  "Where in the text after each of STEPS there is something to remove.
FOUND has the places where the whole of it stood.  A letter is followed back
to the step that brought it, and on to the one that takes it away."
  (let* ((count (length steps)) (places (copy-sequence found))
         (index (make-hash-table)) (undone (make-hash-table :test 'equal)))
    (cl-loop for step across steps for i from 0 do (puthash (plist-get step :seq) i index))
    (cl-loop
     for i from (1- count) downto 1
     for step = (aref steps i) for here = (aref places i) do
     (pcase (plist-get step :kind)
       ('base)
       ('goto (when-let* ((there (gethash (plist-get step :ref) index)))
                (setf (aref places there) (strata-forget--join (aref places there) here))))
       ((or 'mark 'close)
        (setf (aref places (1- i)) (strata-forget--join (aref places (1- i)) here)))
       (_ (setf (aref places (1- i))
                (strata-forget--join (aref places (1- i))
                                     (strata-forget--move here (plist-get step :pos)
                                                          (length (plist-get step :ins))
                                                          (length (plist-get step :del))))))))
    (cl-loop
     for i from 0 below count
     for step = (aref steps i)
     for before = (and (> i 0) (aref places (1- i))) do
     (pcase (plist-get step :kind)
       ('base)
       ('goto (when-let* ((there (gethash (plist-get step :ref) index)))
                (setf (aref places i) (strata-forget--join (aref places there) (aref places i)))))
       ((or 'mark 'close) (setf (aref places i) (strata-forget--join before (aref places i))))
       (_ (let* ((pos (plist-get step :pos)) (del (plist-get step :del)) (ins (plist-get step :ins))
                 (gone (strata-forget--within before pos (length del))))
            (when gone (puthash del gone undone))
            (setf (aref places i)
                  (strata-forget--join
                   (strata-forget--move before pos (length del) (length ins))
                   (aref places i)
                   ;; An undo brings back a piece that was taken away.
                   (and (eq 'undo (plist-get step :kind))
                        (strata-forget--shift (gethash ins undone) pos))))))))
    places))

(defun strata-forget--steps (steps body needle)
  "Remove NEEDLE from STEPS, a vector; BODY gives the text for a hash.
Return nil if it is nowhere, else (CHANGED TEXTS TIME): the steps that are
different now, the new whole texts as (HASH . TEXT), and when it first
showed up."
  (let* ((count (length steps)) (found (make-vector count nil)) (raw (encode-coding-string needle 'utf-8))
         (length 0) time changed texts
         (fits
          (with-temp-buffer
            (let ((case-fold-search nil))
              (strata-forget--play
               steps body
               (lambda (i)
                 (let* ((step (aref steps i)) (pos (plist-get step :pos)) (ins (plist-get step :ins))
                        (needle (if enable-multibyte-characters needle raw)))
                   (setq length (length needle))
                   (setf (aref found i)
                         (cond ((memq (plist-get step :kind) '(base goto))
                                (strata-forget--found needle 1 (point-max)))
                               (ins (strata-forget--found needle (- pos length -1)
                                                          (+ pos (length ins) length -1)))))
                   (when (and (aref found i) (not time)) (setq time (plist-get step :time))))))))))
    (cond
     ((not fits)
      ;; Without a text to follow the letters in, what is in one piece at least.
      (cl-loop for step across steps
               for del = (plist-get step :del) for ins = (plist-get step :ins)
               for text = (and (eq 'base (plist-get step :kind)) (funcall body (plist-get step :hash)))
               when (or (and del (string-search needle del)) (and ins (string-search needle ins))
                        (and text (string-search needle text)))
               do (unless time (setq time (plist-get step :time)))
               (let ((new (copy-sequence step)))
                 (when del (plist-put new :del (strata-forget--plain del needle)))
                 (when ins (plist-put new :ins (strata-forget--plain ins needle)))
                 (when text
                   (let* ((text (strata-forget--plain text needle)) (hash (sha1 text)))
                     (push (cons hash text) texts) (plist-put new :hash hash)))
                 (push new changed)))
      (and changed (list (nreverse changed) texts time)))
     (time
      (let ((places (strata-forget--places steps found)) (new (copy-sequence steps)) (bodies (make-hash-table)))
        (cl-loop
         for i from 0 below count for step = (aref steps i)
         for pos = (plist-get step :pos) for del = (plist-get step :del) for ins = (plist-get step :ins) do
         (cond
          ((eq 'base (plist-get step :kind))
           (when (aref places i)
             (puthash i (strata-forget--put-x (funcall body (plist-get step :hash))
                                              (strata-forget--shift (aref places i) -1))
                      bodies)))
          (ins
           (let ((gone (and (> i 0) (strata-forget--within (aref places (1- i)) pos (length del))))
                 (come (strata-forget--within (aref places i) pos (length ins))))
             (when (or gone come)
               (setf (aref new i) (plist-put (plist-put (copy-sequence step)
                                                        :del (strata-forget--put-x del gone))
                                             :ins (strata-forget--put-x ins come))))))))
        ;; The hashes too: from one, a short text could be guessed.
        (with-temp-buffer
          (let ((at -1))
            (unless (strata-forget--play
                     new
                     ;; The bases come in order, one call each.
                     (lambda (hash)
                       (setq at (cl-position 'base new :start (1+ at) :key (lambda (step) (plist-get step :kind))))
                       (or (gethash at bodies) (funcall body hash)))
                     (lambda (i)
                       (when (and (plist-get (aref new i) :hash) (aref places i))
                         (setf (aref new i) (plist-put (copy-sequence (aref new i)) :hash (buffer-hash)))
                         (when (gethash i bodies)
                           (push (cons (plist-get (aref new i) :hash) (gethash i bodies)) texts)))))
              (error "The record would no longer fit together"))))
        (list (cl-loop for i from 0 below count
                       unless (eq (aref steps i) (aref new i)) collect (aref new i))
              texts time))))))

;;;; The stores

(defun strata-forget--sqlite (store needle)
  "Remove NEEDLE from the database STORE; return a list of (DOC COUNT TIME)."
  (let ((db (strata-store-handle store)) result old)
    (sqlite-execute db "PRAGMA busy_timeout=20000")
    (sqlite-select db "PRAGMA secure_delete=ON")
    (dolist (doc (mapcar #'car (sqlite-select db "SELECT DISTINCT doc FROM step")))
      (when-let* ((new (strata-forget--steps (vconcat (strata-store-steps store doc 0))
                                             (lambda (hash) (strata-store-body store hash)) needle)))
        (pcase-let ((`(,steps ,texts ,time) new))
          (sqlite-transaction db)
          (condition-case err
              (progn
                (pcase-dolist (`(,hash . ,text) texts) (strata-store--write store (list 'text hash text)))
                (dolist (step steps)
                  (when (eq 'base (plist-get step :kind))
                    (push (plist-get (car (strata-store-steps store doc (plist-get step :seq) (plist-get step :seq))) :hash)
                          old))
                  (strata-store--write store (cons 'step step)))
                (sqlite-commit db))
            (error (sqlite-rollback db) (signal (car err) (cdr err))))
          (push (list doc (length steps) time) result))))
    ;; Another document may begin with the same text.
    (dolist (hash old)
      (sqlite-execute db "DELETE FROM text WHERE hash = ?1 AND NOT EXISTS (SELECT 1 FROM step WHERE kind = 'base' AND hash = ?1)"
                      (list hash)))
    (pcase-dolist (`(,id ,data) (sqlite-select db "SELECT id, data FROM who"))
      (unless (equal data (strata-forget--plain data needle))
        (sqlite-execute db "UPDATE who SET data = ? WHERE id = ?" (list (strata-forget--plain data needle) id))))
    (when result
      ;; Pages given free earlier may still hold it, and so may the log.
      (sqlite-execute db "VACUUM"))
    (cl-loop repeat 100 until (eql 0 (caar (sqlite-select db "PRAGMA wal_checkpoint(TRUNCATE)")))
             do (sleep-for 0.1))
    result))

(defun strata-forget--files (store needle)
  "Remove NEEDLE from the files of STORE; return a list of (DOC COUNT TIME)."
  (let ((all (strata-store-load store)) (new (make-hash-table :test 'equal)) result kept
        (texts (expand-file-name "texts/" (strata-store-directory store))))
    (maphash
     (lambda (doc steps)
       (when-let* ((changes (strata-forget--steps steps (lambda (hash) (strata-store-body store hash)) needle)))
         (pcase-dolist (`(,hash . ,text) (nth 1 changes)) (strata-store--write store (list 'text hash text)))
         (dolist (step (car changes)) (puthash (cons doc (plist-get step :seq)) step new))
         (push (list doc (length (car changes)) (nth 2 changes)) result)))
     (plist-get all :steps))
    (dolist (file (directory-files (strata-store-directory store) t "\\`[-0-9]+\\.eld\\'"))
      (let (lines changed)
        (with-temp-buffer
          (let ((coding-system-for-read 'utf-8-emacs-unix)) (insert-file-contents file))
          (while (not (eobp))
            (let* ((line (buffer-substring (point) (line-end-position)))
                   (entry (ignore-errors (read line)))
                   (step (and (eq 'step (car-safe entry))
                              (gethash (cons (plist-get (cdr entry) :doc) (plist-get (cdr entry) :seq)) new)))
                   (out (cond (step (strata-store--print (cons 'step step)))
                              ;; What can't be read, authors and names: as it stands.
                              ((eq 'step (car-safe entry)) line)
                              (t (strata-forget--plain line needle)))))
              (unless (equal out line) (setq changed t))
              (when (eq 'step (car-safe entry))
                (let ((step (or step (cdr entry))))
                  (when (eq 'base (plist-get step :kind)) (push (plist-get step :hash) kept))))
              (push out lines))
            (forward-line 1)))
        (when changed
          (let ((coding-system-for-write 'utf-8-emacs-unix) (new (concat file ".new")))
            (strata-store--private
              (write-region (string-join (nreverse lines) "\n") nil new nil 'silent)
              (rename-file new file t))))))
    (when result
      (dolist (file (directory-files texts t directory-files-no-dot-files-regexp))
        (unless (member (file-name-nondirectory file) kept) (delete-file file))))
    result))

;;;; Strata's repositories

(defun strata-forget--git (directory input &rest args)
  "The output of git with ARGS in the repository DIRECTORY, as bytes, given INPUT."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((process-environment (append (list (concat "GIT_DIR=" directory) "GIT_WORK_TREE" "GIT_INDEX_FILE"
                                             "GIT_OPTIONAL_LOCKS=0" "LC_ALL=C.UTF-8")
                                       process-environment))
          (coding-system-for-read 'binary) (coding-system-for-write 'binary)
          (default-directory temporary-file-directory)
          (errors (make-temp-file "strata")))
      (unwind-protect
          (progn
            (when input (insert input))
            (unless (eq 0 (apply #'call-process-region (point-min) (point-max) "git" t (list t errors) nil args))
              (error "Git %s: %s" (car args)
                     (with-temp-buffer (insert-file-contents errors) (string-trim (buffer-string)))))
            (buffer-string))
        (delete-file errors)))))

(defun strata-forget--blobs (directory bytes)
  "The names of all files' contents with BYTES in the repository DIRECTORY."
  (let ((read-process-output-max (ash 1 20)) (case-fold-search nil) found)
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (buffer-disable-undo)
      (let* ((process-environment (append (list (concat "GIT_DIR=" directory) "GIT_WORK_TREE" "GIT_INDEX_FILE")
                                          process-environment))
             (process
              (make-process
               :name "strata-objects" :buffer (current-buffer) :coding 'binary :connection-type 'pipe
               :noquery t :sentinel #'ignore
               :command '("git" "cat-file" "--batch-all-objects" "--batch" "--unordered")
               :filter
               (lambda (process output)
                 (with-current-buffer (process-buffer process)
                   (goto-char (point-max)) (insert output)
                   (goto-char 1)
                   (while (when-let* (((looking-at "\\([0-9a-f]+\\) \\([a-z]+\\) \\([0-9]+\\)\n"))
                                      (start (match-end 0))
                                      (end (+ start (string-to-number (match-string 3))))
                                      ((< end (point-max))))
                            (let ((name (match-string 1)) (blob (equal "blob" (match-string 2))))
                              (goto-char start)
                              (when (and blob (search-forward bytes end t)) (push name found))
                              (goto-char (1+ end)))
                            t))
                   (delete-region 1 (point)))))))
        (while (accept-process-output process))
        (while (process-live-p process) (accept-process-output process 0.01))
        (unless (and (eq 0 (process-exit-status process)) (= 1 (point-max)))
          (error "The objects in %s can't be read" directory))))
    found))

(defun strata-forget--repository (directory needle)
  "Write the repository DIRECTORY anew without NEEDLE.
Return nil if it isn't in there, else (COUNT TIME): in how many versions of
files it was, and when the first was made."
  (let* ((bytes (encode-coding-string needle 'utf-8)) (blank (strata-forget--blank bytes))
         (found (strata-forget--blobs directory bytes)) (new (make-hash-table :test 'equal)) time)
    (when found
      (dolist (name found)
        (puthash name (string-trim
                       (strata-forget--git directory
                                           (string-replace bytes blank (strata-forget--git directory nil "cat-file" "blob" name))
                                           "hash-object" "-w" "--stdin"))
                 new))
      (unless (equal "" (strata-forget--git directory nil "for-each-ref" "refs/heads/strata"))
        (with-temp-buffer
          (set-buffer-multibyte nil)
          (insert (strata-forget--git directory nil "fast-export" "--no-data" "--reencode=no"
                                      "--signed-tags=strip" "refs/heads/strata"))
          (goto-char 1)
          (let (now)
            (while (not (eobp))
              (cond
               ((looking-at "data \\([0-9]+\\)\n") ; a note: not to be mistaken for the rest
                (goto-char (+ (match-end 0) (string-to-number (match-string 1)))))
               (t (cond ((looking-at "committer .* \\([0-9]+\\) [-+][0-9]+$")
                         (setq now (string-to-number (match-string 1))))
                        ((looking-at "M [0-9]+ \\([0-9a-f]+\\) ")
                         (when-let* ((name (gethash (match-string 1) new)))
                           (setq time (min now (or time now)))
                           (replace-match name t t nil 1))))
                  (forward-line 1)))))
          (strata-forget--git directory (buffer-string) "fast-import" "--force" "--quiet")))
      ;; The index names the old contents; the next version makes it anew.
      (ignore-errors (delete-file (expand-file-name "index" directory)))
      (strata-forget--git directory nil "reflog" "expire" "--expire=now" "--all")
      (strata-forget--git directory nil "gc" "--prune=now" "--quiet")
      (when (strata-forget--blobs directory bytes) (error "It is still in %s" directory))
      (list (length found) (* 1000 (or time 0))))))

;;;; restic

(defun strata-forget--restic (root since)
  "Remove restic's snapshots of ROOT made after SINCE; return how many."
  (let ((snapshots (cl-loop for (id time _) in (strata-backend-versions 'restic root)
                            when (>= (* 1000 time) (- since 1000)) collect id)))
    (when snapshots
      (apply #'strata-backend--call (strata-backend--restic-environment)
             "restic" "forget" "-q" "--prune" snapshots))
    (length snapshots)))

;;;; All of it, in an Emacs of its own

(defun strata-forget--repositories ()
  "Strata's repositories: a list of (DIRECTORY . ROOT)."
  (cl-loop for file in (file-expand-wildcards (expand-file-name "git/*/strata" strata-directory))
           collect (cons (directory-file-name (file-name-directory file))
                         (file-name-as-directory
                          (with-temp-buffer (insert-file-contents file) (string-trim (buffer-string)))))))

(defun strata-forget--project-git (root)
  "The directory of the project ROOT's own git, or nil."
  (let ((git (expand-file-name ".git" root)))
    (and (file-directory-p git) git)))

(defun strata-forget-everywhere (needle)
  "Remove NEEDLE from all that is in `strata-directory' and from restic.
Return a plist: :steps, :versions and :snapshots are numbers, :projects the
projects whose own history has it, :problems what didn't work."
  (let ((gc-cons-threshold (ash 1 28)) (steps 0) (versions 0) (snapshots 0) since projects problems)
    (cl-flet ((note (root time) (push time (alist-get root since nil nil #'equal)))
              (try (what fn) (condition-case err (funcall fn)
                               (error (push (format "%s: %s" what (error-message-string err)) problems) nil))))
      (let ((repositories (strata-forget--repositories)))
        (dolist (type '(sqlite files))
          (when (or (eq type 'files) (file-exists-p (expand-file-name "strata.sqlite" strata-directory)))
            (try type
                 (lambda ()
                   (let ((store (strata-store-open type)))
                     (unwind-protect
                         (let* ((sqlite (eq type 'sqlite))
                                (files (and sqlite (sqlite-select (strata-store-handle store) "SELECT id, file FROM doc")))
                                (result (if sqlite (strata-forget--sqlite store needle)
                                          (strata-forget--files store needle))))
                           (setq steps (max steps (cl-reduce #'+ (mapcar #'cadr result))))
                           (pcase-dolist (`(,doc ,_ ,time) result)
                             (when-let* ((file (cadr (assoc doc files)))
                                         (root (cdr (cl-find-if (lambda (entry) (string-prefix-p (cdr entry) file))
                                                                repositories))))
                               (note root time))))
                       (when (strata-store-handle store) (sqlite-close (strata-store-handle store)))))))))
        (pcase-dolist (`(,directory . ,root) repositories)
          (when-let* ((result (try "git" (lambda () (strata-forget--repository directory needle)))))
            (cl-incf versions (car result))
            (note root (cadr result)))
          (when-let* ((git (strata-forget--project-git root))
                      ((try "git" (lambda () (strata-forget--blobs git (encode-coding-string needle 'utf-8))))))
            (push root projects)))
        (when strata-restic-repository
          (pcase-dolist (`(,root . ,times) since)
            (when-let* ((count (try "restic" (lambda () (strata-forget--restic root (apply #'min times))))))
              (cl-incf snapshots count))))
        (let ((log (expand-file-name "commits.eld" strata-directory)))
          (when (file-exists-p log)
            (with-temp-buffer
              (let ((coding-system-for-read 'utf-8-emacs-unix) (coding-system-for-write 'utf-8-emacs-unix))
                (insert-file-contents log)
                (let ((new (strata-forget--plain (buffer-string) needle)))
                  (unless (equal new (buffer-string))
                    (strata-store--private (write-region new nil log nil 'silent))))))))))
    (list :steps steps :versions versions :snapshots snapshots :projects projects
          :problems (nreverse problems))))

(defun strata-forget-batch ()
  "Do what a line on the standard input says and print what was found."
  (let ((order (car (read-from-string (decode-coding-string (base64-decode-string (read-from-minibuffer "")) 'utf-8-emacs)))))
    (setq strata-directory (plist-get order :directory)
          strata-restic-repository (plist-get order :repository)
          strata-restic-password-command (plist-get order :password-command))
    (princ (concat "\nresult " (strata-store--print (strata-forget-everywhere (plist-get order :text))) "\n"))))

;;;; Asking for it

(defcustom strata-forget-shortest 6
  "A text shorter than this is not removed: it would be part of others."
  :type 'natnum
  :group 'strata)

(defvar strata-forget--process nil "The Emacs that removes something now.")
(defvar strata-forget--seen nil "What gitleaks marked: a list of (WHERE . TEXT).")

(defun strata-forget--in-files (text)
  "The files of the kept projects in which TEXT is now."
  (let ((line (car (split-string text "\n" t))) files)
    (dolist (root (delete-dups (append (mapcar #'cdr (strata-forget--repositories))
                                       (copy-sequence strata-backend--roots))))
      (when (file-directory-p root)
        (with-temp-buffer
          (let* ((default-directory root)
                 (process-environment (cons "GIT_OPTIONAL_LOCKS=0" process-environment))
                 (process (make-process :name "strata-ask" :buffer (current-buffer) :noquery t
                                        :connection-type 'pipe :sentinel #'ignore :coding 'utf-8-unix
                                        ;; On the standard input: others can see a command's arguments.
                                        :command '("git" "grep" "--untracked" "-lzaF" "-f" "-"))))
            (ignore-errors (process-send-string process (concat line "\n")) (process-send-eof process))
            (while (accept-process-output process))
            (dolist (name (split-string (buffer-string) "\0" t))
              (push (expand-file-name name root) files))))))
    files))

(defun strata-forget--still (text)
  "The buffers that have TEXT now, and those of files that have it."
  (let ((case-fold-search nil) buffers)
    (cl-flet ((look (buffer)
                (with-current-buffer buffer
                  (save-excursion
                    (save-restriction
                      (widen) (goto-char (point-min))
                      (when (search-forward text nil t) (cl-pushnew buffer buffers)))))))
      (dolist (buffer (buffer-list))
        (when (strata-doc-p (gethash buffer strata--docs)) (look buffer)))
      (dolist (file (strata-forget--in-files text))
        (look (let ((inhibit-message t)) (find-file-noselect file t)))))
    buffers))

(defun strata-forget--from-buffers (text buffers)
  "Put x for TEXT in BUFFERS, save their files, and drop their undo lists."
  (dolist (buffer buffers)
    (with-current-buffer buffer
      (let ((inhibit-read-only t) (case-fold-search nil) (blank (strata-forget--blank text)))
        (save-excursion
          (save-restriction
            (widen) (goto-char (point-min))
            (while (search-forward text nil t) (replace-match blank t t))))
        (when buffer-file-name (save-buffer))
        (unless (eq buffer-undo-list t) (setq buffer-undo-list nil))))))

(defun strata-forget--read ()
  "Ask for the text to remove: the region, what gitleaks marked, or typed."
  (cond
   ((use-region-p) (prog1 (buffer-substring-no-properties (region-beginning) (region-end))
                     (deactivate-mark)))
   (t (let* ((typed "Something else, typed unseen")
             (choice (and strata-forget--seen
                          (completing-read "Remove from the record and all versions: "
                                           (append (mapcar #'car strata-forget--seen) (list typed)) nil t))))
        (if (and choice (not (equal choice typed))) (cdr (assoc choice strata-forget--seen))
          (read-passwd "Text to remove from the record and all versions: "))))))

;;;###autoload
(defun strata-forget (text)
  "Remove TEXT everywhere strata keeps it: each letter becomes an x.
That is the region, something gitleaks marked, or typed unseen.  Where it
stands now it is replaced as well, after a question.

The project's own git, the kill ring and what other programs keep are not
touched; if the project's own history has it, that is said at the end."
  (interactive (list (strata-forget--read)))
  (when (< (length text) strata-forget-shortest)
    (user-error "Only texts of %d characters or more: a shorter one is part of others" strata-forget-shortest))
  (when (process-live-p strata-forget--process) (user-error "Something is being removed already"))
  (let ((buffers (strata-forget--still text)))
    (unless (yes-or-no-p
             (concat (format "Remove this text of %d characters from every edit and version, for good? " (length text))
                     (and buffers
                          (format "It stands in %s: there too, saved, and without undo. "
                                  (string-join (mapcar #'buffer-name buffers) ", ")))))
      (user-error "Nothing was removed"))
    (strata-forget--from-buffers text buffers)
    (strata-forget--begin text)))

(defun strata-forget--begin (text)
  "Start the Emacs that removes TEXT once the backends are done."
  (if (cl-loop for job being the hash-values of strata-backend--jobs
               thereis (process-live-p (strata-job-process job)))
      (run-with-timer 0.5 nil #'strata-forget--begin text)
    (let ((output (generate-new-buffer " *strata forget*" t)))
      ;; No version is made meanwhile; it is made up for afterwards.
      (dolist (root (delete-dups (append (mapcar #'cdr (strata-forget--repositories))
                                         (copy-sequence strata-backend--roots))))
        (dolist (backend strata-backends)
          (let ((key (cons backend root)))
            (unless (gethash key strata-backend--jobs)
              (puthash key (strata-job--make :backend backend :root root) strata-backend--jobs)))))
      (dolist (store strata--open)
        (strata-store-flush store t)
        ;; The files are written anew: new steps wait in memory.
        (when (eq 'files (strata-store-type store)) (setf (strata-store-retry store) (+ (float-time) 86400))))
      (setq strata-forget--process
            (make-process
             :name "strata-forget" :buffer output :noquery nil :connection-type 'pipe :coding 'utf-8-emacs-unix
             :command (list (expand-file-name invocation-name invocation-directory) "-Q" "--batch"
                            "-L" (file-name-directory (locate-library "strata-forget"))
                            "-l" "strata-forget" "-f" "strata-forget-batch")
             :sentinel (lambda (process _event)
                         (unless (process-live-p process) (strata-forget--done process)))))
      (cl-loop for job being the hash-values of strata-backend--jobs
               do (setf (strata-job-process job) strata-forget--process))
      (process-send-string
       strata-forget--process
       (concat (base64-encode-string
                (encode-coding-string
                 (strata-store--print (list :text text :directory (expand-file-name strata-directory)
                                            :repository strata-restic-repository
                                            :password-command strata-restic-password-command))
                 'utf-8-emacs)
                t)
               "\n"))
      (message "Removing it from the record and all versions …"))))

(defun strata-forget--done (process)
  "Go on recording as before and tell what PROCESS did."
  (let* ((output (with-current-buffer (process-buffer process) (buffer-string)))
         (result (and (string-match "^result \\(.*\\)$" output)
                      (ignore-errors (car (read-from-string (match-string 1 output)))))))
    (kill-buffer (process-buffer process))
    (dolist (store strata--open)
      (when (eq 'files (strata-store-type store))
        (setf (strata-store-retry store) 0.0)
        (strata-store-flush store t)))
    ;; An author may have been renamed.
    (clrhash strata--who-known)
    (cl-loop for job being the hash-values of strata-backend--jobs do
             (setf (strata-job-process job) nil)
             (when-let* ((note (strata-job-again job))) (strata-backend--start job note)))
    (if (null result)
        (display-warning 'strata "Removing the text failed; it may still be in the record" :error)
      (pcase-let (((map :steps :versions :snapshots :projects :problems) result))
        (unless problems (setq strata-forget--seen nil))
        (when problems
          (display-warning 'strata (format "The text could not be removed everywhere.\n%s" (string-join problems "\n")) :error))
        (when projects
          (display-warning 'strata (format "The text is also in the git history of %s.\nThat is left as it is.  If it was pushed, change the password or key."
                                           (string-join (mapcar #'abbreviate-file-name projects) ", "))))
        (message "Removed from %d edits and %d versions of files%s" steps versions
                 (if (> snapshots 0) (format "; %d snapshots of restic are gone" snapshots) ""))))))

;;;; Telling when something is there that should not be

(defvar strata-forget-announce-function
  (lambda (where) (message "This looks like a password or key: %s (M-x strata-forget removes it from the record)" where))
  "Called with a description when gitleaks marked something new.")

(defconst strata-forget--most 1000000
  "Of what a version brought, gitleaks reads so many characters.")

(defun strata-forget--added (diff)
  "The lines added by DIFF: their text, and a vector of the file of each."
  (let (file lines files)
    (dolist (line (split-string diff "\n"))
      (cond ((string-prefix-p "+++ " line) (setq file (string-remove-prefix "+++ " line)))
            ((string-prefix-p "+" line) (push (substring line 1) lines) (push file files))))
    (cons (string-join (nreverse lines) "\n") (vconcat (nreverse files)))))

(defun strata-forget--watch (job)
  "Have gitleaks read what the last version of JOB brought."
  (when (and (eq 'git (strata-job-backend job)) (executable-find "gitleaks"))
    (require 'strata-commit)
    (let ((root (strata-job-root job)) (version (strata-job-version job)))
      (strata-commit--run
       (list "sh" "-c" "GIT_DIR=$1 git diff -U0 --no-color --no-ext-diff --no-prefix --no-textconv \"$2^\" \"$2\" -- 2>/dev/null | head -c \"$3\""
             "sh" (strata-backend--directory 'git root) version (number-to-string strata-forget--most))
       ""
       (lambda (_status diff)
         (pcase-let ((`(,text . ,files) (strata-forget--added diff)))
           (unless (string-empty-p text)
             (strata-commit--scan
              text
              (lambda (found)
                (cl-loop for finding across (or found [])
                         for file = (ignore-errors (aref files (1- (alist-get 'StartLine finding))))
                         for secret = (alist-get 'Secret finding)
                         for where = (format "%s, %s" (or file "?") (alist-get 'RuleID finding))
                         unless (or (not (stringp secret)) (rassoc secret strata-forget--seen))
                         do (push (cons (format "%s (%d characters, %s)" where (length secret)
                                                (format-time-string "%H:%M"))
                                        secret)
                                  strata-forget--seen)
                         (funcall strata-forget-announce-function where)))
              t))))))))

;;;###autoload
(define-minor-mode strata-watch-mode
  "Tell when a new version brings a password or a key."
  :global t
  :group 'strata
  (if strata-watch-mode (add-hook 'strata-backend-version-functions #'strata-forget--watch)
    (remove-hook 'strata-backend-version-functions #'strata-forget--watch)))

(provide 'strata-forget)
;;; strata-forget.el ends here
