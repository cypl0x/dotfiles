;;; horizon-shelf.el --- Shelves: courses others made, over git -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A shelf is a git repository of course files: someone's own, a group's,
;; anybody's.  There is no centre: a shelf is added by its address
;; (`horizon-shelf-add'), brought up to date (`horizon-shelf-update'), and
;; looked through (`horizon-shelves'), where a course is taken in among
;; one's own with a click.  Taking in is `horizon-import-course': a name
;; of its own, no progress, and a question first when the course brings
;; Emacs Lisp.
;;
;; `horizon-shelf-put' writes one of the learner's courses onto a shelf,
;; without what is theirs alone, and commits it there.  It never pushes:
;; publishing is done by the learner, with git, when they want to.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-course)

(defcustom horizon-shelf-directory
  (expand-file-name "horizon/shelves/" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "Where the shelves are: one git repository each."
  :type 'directory :group 'horizon)

(defun horizon-shelf--git (directory &rest arguments)
  "Run git with ARGUMENTS in DIRECTORY; its output, or an error with it."
  (with-temp-buffer
    (let* ((default-directory (file-name-as-directory directory))
           (status (apply #'call-process "git" nil t nil arguments))
           (output (string-trim (buffer-string))))
      (unless (eql status 0)
        (error "git %s: %s" (car arguments) (if (string-empty-p output) status output)))
      output)))

(defun horizon-shelves-list ()
  "The shelves: a list of (NAME . DIRECTORY)."
  (when (file-directory-p horizon-shelf-directory)
    (cl-loop for directory in (directory-files horizon-shelf-directory t "\\`[^.]")
             when (file-directory-p directory)
             collect (cons (file-name-nondirectory directory) (file-name-as-directory directory)))))

(defun horizon-shelf-courses (directory)
  "The courses on the shelf in DIRECTORY, each a plist :file :title :summary
:lessons :ready :lisp."
  (cl-loop for file in (directory-files-recursively directory "\\.org\\'")
           for course = (and (not (string-match-p "/\\.git/" file))
                             (ignore-errors
                               (with-temp-buffer
                                 (insert-file-contents file)
                                 (and (let ((case-fold-search t))
                                        (re-search-forward "^#\\+horizon:" nil t))
                                      (horizon-course-parse (buffer-string))))))
           for lessons = (and course (horizon-course-lessons course))
           when lessons
           collect (list :file file :title (plist-get course :title)
                         :summary (plist-get course :summary)
                         :lessons (length lessons)
                         :ready (cl-count-if #'horizon-lesson-ready-p lessons)
                         :lisp (length (horizon-course-lisp course)))))

(defun horizon-shelf-clone (address &optional name)
  "Put the shelf at ADDRESS beside the others as NAME; its directory."
  (let* ((name (horizon-slug (or name (file-name-base (string-remove-suffix ".git" (directory-file-name address))))))
         (directory (expand-file-name name horizon-shelf-directory)))
    (when (file-exists-p directory) (user-error "There is a shelf called %s already" name))
    (make-directory horizon-shelf-directory t)
    (horizon-shelf--git horizon-shelf-directory "clone" "--quiet" "--depth" "1"
                        (if (file-directory-p address) (concat "file://" (expand-file-name address)) address)
                        directory)
    (file-name-as-directory directory)))

;;;###autoload
(defun horizon-shelf-add (address &optional name)
  "Add the shelf at ADDRESS, a git repository of courses, as NAME."
  (interactive "sAddress of the shelf (a git repository): ")
  (message "Horizon: fetching the shelf …")
  (let* ((directory (horizon-shelf-clone address name))
         (count (length (horizon-shelf-courses directory))))
    (message "Horizon: the shelf %s has %d %s" (file-name-nondirectory (directory-file-name directory))
             count (if (= count 1) "course" "courses"))
    (when (called-interactively-p 'any) (horizon-shelves))))

;;;###autoload
(defun horizon-shelf-update ()
  "Bring every shelf up to date; what could not be, is said."
  (interactive)
  (let (failed)
    (dolist (shelf (horizon-shelves-list))
      (condition-case err (horizon-shelf--git (cdr shelf) "pull" "--quiet" "--ff-only")
        (error (push (format "%s (%s)" (car shelf) (error-message-string err)) failed))))
    (message "Horizon: the shelves are up to date%s"
             (if failed (format ", but not: %s" (string-join (nreverse failed) "; ")) ""))))

;;;###autoload
(defun horizon-shelf-put (course shelf)
  "Write COURSE onto SHELF, a name, and commit it there.  Nothing is pushed.
What is the learner's own (what they said about themselves, wishes,
questions kept, progress, the material it was built on) stays here."
  (interactive
   (let ((shelves (or (horizon-shelves-list) (user-error "There is no shelf yet")))
         (titles (mapcar (lambda (course) (cons (plist-get course :title) course)) (horizon-courses))))
     (unless titles (user-error "There is no course yet"))
     (list (cdr (assoc (completing-read "Course to put on a shelf: " titles nil t) titles))
           (completing-read "Shelf: " (mapcar #'car shelves) nil t))))
  (let* ((directory (or (cdr (assoc shelf (horizon-shelves-list))) (user-error "No such shelf: %s" shelf)))
         (name (concat (plist-get course :id) ".org")))
    (horizon-course-export course (expand-file-name name directory))
    (horizon-shelf--git directory "add" "--" name)
    (horizon-shelf--git directory "commit" "--quiet" "-m" (format "Add %s" (plist-get course :title)) "--" name)
    (message "Horizon: \"%s\" is on the shelf %s, committed there.  Publishing it (git push in %s) is yours."
             (plist-get course :title) shelf (abbreviate-file-name directory))))

(declare-function horizon-views--show "horizon-views")

;;;###autoload
(defun horizon-shelves ()
  "Show the shelves and the courses on them; take one in with a click."
  (interactive)
  (require 'horizon-views)
  (let ((shelves (horizon-shelves-list)))
    (horizon-views--show
     "Shelves" #'horizon-shelves
     `((:type text :props (:tone dim :text "A shelf is a git repository of courses, someone's own or a group's. A course taken in becomes one of yours: a name of its own, no progress, and a question first if it brings Emacs Lisp."))
       (:type row :children
        ((:type button :props (:label "Add a shelf" :action (emit shelf-add)
                               :info "Give the address of a git repository of courses"))
         ,@(when shelves
             '((:type button :props (:label "Bring up to date" :action (emit shelf-update)))
               (:type button :props (:label "Put a course of yours on a shelf" :action (emit shelf-put)
                                     :info "Written there without what is yours, and committed; nothing is pushed"))))))
       ,@(or (mapcar
              (lambda (shelf)
                (let ((courses (horizon-shelf-courses (cdr shelf))))
                  `(:type card :props (:title ,(car shelf))
                    :children
                    ,(or (cl-loop for course in courses
                                  append `((:type text :props (:text ,(format "*%s*" (plist-get course :title))))
                                           ,@(when (plist-get course :summary)
                                               `((:type text :props (:tone dim :text ,(plist-get course :summary)))))
                                           (:type row :children
                                            ((:type text
                                              :props (:tone dim
                                                      :text ,(format "%d lessons, %d composed%s"
                                                                     (plist-get course :lessons) (plist-get course :ready)
                                                                     (if (> (plist-get course :lisp) 0)
                                                                         ", brings Emacs Lisp" ""))))
                                             (:type button :props (:label "Take in" :action (emit take ,(plist-get course :file))
                                                                   :info "Make it one of your courses"))))))
                         '((:type text :props (:tone dim :text "No courses on this shelf.")))))))
              shelves)
             '((:type callout :props (:tone tip :title "No shelf yet"
                                      :text "Add one by its address. To make your own: a git repository, and \"Put a course of yours on a shelf\"."))))))))

(provide 'horizon-shelf)
;;; horizon-shelf.el ends here
