;;; horizon-manual.el --- The manual, with what is read off the code -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; `horizon-info' opens the manual in Info.  Its source is doc/horizon.org,
;; written by hand, with a few lines that stand for what would grow old if
;; it were written by hand too:
;;
;;   # PARTS      every part lessons are made of, with its properties
;;   # ACTIONS    every action a place can have
;;   # WORDS      every word of the expression language
;;   # COMMANDS   every command, with its key here
;;   # OPTIONS    every option, with its value from the start
;;
;; `horizon-manual-org' writes the manual with those lines filled in.  That
;; is quick and done in this Emacs, which knows the keys.  Turning it into
;; an Info file takes seconds and is done by another Emacs, so nothing
;; waits; the manual opens when it is there.  It is made again only when
;; its text changed.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-ui)
(require 'horizon-expr)

(defvar horizon-state-directory)
(defvar doom-leader-map)
(declare-function info "info" (&optional file-or-node buffer))

(defconst horizon-manual-source
  (expand-file-name "doc/horizon.org"
                    (file-name-directory (or load-file-name buffer-file-name default-directory)))
  "The manual as it is written by hand.")

(defvar horizon-manual-directory nil
  "Where the manual is made; nil: \"manual/\" in `horizon-state-directory'.")

(defconst horizon-manual-libraries
  '(horizon horizon-views horizon-points horizon-usage horizon-shelf horizon-ask
            horizon-tutor horizon-prompt horizon-mascot horizon-indicator
            horizon-notebook horizon-introduction horizon-session)
  "What is loaded before the commands and options are listed.")

(defun horizon-manual--directory ()
  (file-name-as-directory
   (or horizon-manual-directory
       (expand-file-name "manual/" (if (boundp 'horizon-state-directory) horizon-state-directory
                                     temporary-file-directory)))))

;;;; What is read off the code

(defun horizon-manual--words (doc)
  "DOC, a docstring, as Org: names in quotes as code, nothing read as markup."
  (let* ((text (replace-regexp-in-string "\\\\\\\\=\\|\\\\=" "" (or doc "")))
         (text (replace-regexp-in-string "[`‘]\\([^`'‘’ \n]+\\)['’]" "=\\1=" text))
         ;; A line must not begin like a heading, a keyword or a list it is not.
         (text (replace-regexp-in-string "^\\([*#]\\)" "\u200b\\1" text)))
    (string-trim text)))

(defun horizon-manual--one-line (doc)
  (replace-regexp-in-string "[ \n]+" " " (horizon-manual--words doc)))

(defun horizon-manual--code (value)
  "VALUE as Org shows code inside a line."
  (let ((text (if (stringp value) value (prin1-to-string value))))
    ;; Org's =verbatim= ends at the first = followed by a blank.
    (format "~%s~" (replace-regexp-in-string "~" "-" text))))

(defun horizon-manual--prop (spec)
  "One property SPEC of a part as an item of a list."
  (pcase-let ((`(,name ,type ,doc . ,more) spec))
    (format "- %s (%s%s%s%s) :: %s\n"
            (horizon-manual--code name)
            (replace-regexp-in-string "[ \n]+" " " (prin1-to-string type))
            (if (plist-get more :required) ", required" "")
            (if (plist-member more :default)
                (format ", from the start %s" (prin1-to-string (plist-get more :default)))
              "")
            (if (plist-get more :live) ", may follow the state" "")
            (horizon-manual--one-line doc))))

(defun horizon-manual-parts ()
  "Every part, in its group, as Org under a heading of the second level."
  (let ((groups '((layout . "Parts that hold and arrange others")
                  (text . "Parts that say something")
                  (input . "Parts the learner sets")
                  (exercise . "Exercises")
                  (figure . "Figures and pictures")
                  (action . "Parts that do something")))
        (seen nil) (out nil))
    (cl-flet ((group (name title)
                (when-let* ((parts (cl-remove-if-not
                                    (lambda (entry) (eq (plist-get (cdr entry) :group) name))
                                    (reverse horizon-ui-parts))))
                  (push (format "** %s\n\n" title) out)
                  (dolist (entry parts)
                    (push (car entry) seen)
                    (let ((plist (cdr entry)))
                      (push (format "*** The part %s\n\n%s%s\n\n%s%s\n"
                                    (car entry)
                                    (horizon-manual--words (plist-get plist :doc))
                                    (if (plist-get plist :children) "  It holds other parts as its children." "")
                                    (mapconcat #'horizon-manual--prop (plist-get plist :props) "")
                                    (if-let* ((example (plist-get plist :example)))
                                        (format "\n#+begin_src lisp-data\n%s#+end_src\n"
                                                (let ((print-length nil) (print-level nil))
                                                  (replace-regexp-in-string
                                                   "^\\([*#]\\)" " \\1"
                                                   (pp-to-string example))))
                                      ""))
                            out))))))
      (pcase-dolist (`(,name . ,title) groups) (group name title))
      ;; A group nobody thought of here is not left out.
      (dolist (name (delete-dups (mapcar (lambda (entry) (plist-get (cdr entry) :group))
                                         (reverse horizon-ui-parts))))
        (unless (assq name groups)
          (group name (format "Parts of the group %s" (or name "without a name"))))))
    (concat (format "Every part also takes %s: %s\n\n"
                    (mapconcat (lambda (spec) (horizon-manual--code (car spec))) horizon-ui-common-props ", ")
                    (mapconcat (lambda (spec) (horizon-manual--one-line (nth 2 spec)))
                               horizon-ui-common-props " "))
            (apply #'concat (nreverse out)))))

(defun horizon-manual-actions ()
  "Every action as an Org list."
  (mapconcat (lambda (entry)
               (format "- %s :: %s\n" (horizon-manual--code (car entry))
                       (horizon-manual--one-line (plist-get (cdr entry) :doc))))
             (sort (copy-sequence horizon-ui-actions)
                   (lambda (a b) (string< (car a) (car b))))
             ""))

(defun horizon-manual-expr-words ()
  "Every word of the expression language, in one paragraph."
  (concat (mapconcat (lambda (word) (horizon-manual--code (if (consp word) (car word) word)))
                     horizon-expr-words " ")
          "\n"))

(defun horizon-manual--key (command)
  "The key of COMMAND here, as one presses it, or nil."
  (or (when-let* (((boundp 'doom-leader-map)) ((keymapp doom-leader-map))
                  (key (where-is-internal command doom-leader-map t)))
        (concat "SPC " (key-description key)))
      (when-let* ((key (where-is-internal command (current-global-map) t)))
        (key-description key))))

(defun horizon-manual--load ()
  (dolist (library horizon-manual-libraries) (require library nil t)))

(defun horizon-manual-commands ()
  "Every command of Horizon, with its key here, as an Org list."
  (horizon-manual--load)
  (let (commands)
    (mapatoms (lambda (symbol)
                (let ((name (symbol-name symbol)))
                  (when (and (string-prefix-p "horizon" name) (not (string-search "--" name))
                             (commandp symbol) (not (string-suffix-p "-mode" name)))
                    (push symbol commands)))))
    (mapconcat (lambda (command)
                 (format "#+findex: %s\n- %s%s :: %s\n" command
                         (horizon-manual--code (format "M-x %s" command))
                         (if-let* ((key (horizon-manual--key command))) (format " (%s)" (horizon-manual--code key)) "")
                         (horizon-manual--one-line
                          (car (split-string (or (ignore-errors (documentation command t)) "") "\n")))))
               (sort commands #'string<) "")))

(defun horizon-manual-options ()
  "Every option of Horizon, with its value from the start, as an Org list."
  (horizon-manual--load)
  (let (options)
    (mapatoms (lambda (symbol)
                (let ((name (symbol-name symbol)))
                  (when (and (string-prefix-p "horizon" name) (not (string-search "--" name))
                             (custom-variable-p symbol))
                    (push symbol options)))))
    (mapconcat (lambda (option)
                 (format "#+vindex: %s\n- %s :: %s\n\n  : %s\n\n" option
                         (horizon-manual--code option)
                         (horizon-manual--one-line
                          (car (split-string (or (documentation-property option 'variable-documentation t) "") "\n")))
                         (truncate-string-to-width
                          (replace-regexp-in-string
                           "[ \n]+" " "
                           ;; Not the home of whoever makes the manual.
                           (replace-regexp-in-string
                            (regexp-quote (expand-file-name "~")) "~"
                            (prin1-to-string (ignore-errors (eval (car (get option 'standard-value)) t)))))
                          66 nil nil "…")))
               (sort options #'string<) "")))

;;;; The manual

(defconst horizon-manual--filled
  '(("PARTS" . horizon-manual-parts) ("ACTIONS" . horizon-manual-actions)
    ("WORDS" . horizon-manual-expr-words) ("COMMANDS" . horizon-manual-commands)
    ("OPTIONS" . horizon-manual-options))
  "The lines of the manual that are filled in, and what fills them.")

(defun horizon-manual-text ()
  "The manual as Org, with what is read off the code filled in."
  ;; The parts are there once what defines them is loaded.
  (horizon-manual--load)
  (with-temp-buffer
    (insert-file-contents horizon-manual-source)
    (pcase-dolist (`(,word . ,function) horizon-manual--filled)
      (goto-char (point-min))
      (while (re-search-forward (format "^# %s$" word) nil t)
        (replace-match (save-match-data (funcall function)) t t)))
    (buffer-string)))

;;;###autoload
(defun horizon-manual-org ()
  "Write the manual as Org with everything filled in; the file.
It is written only when its text changed, so its time says when it did."
  (let* ((file (expand-file-name "horizon.org" (horizon-manual--directory)))
         (text (horizon-manual-text)))
    (unless (and (file-exists-p file)
                 (equal text (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (make-directory (file-name-directory file) t)
      (let ((coding-system-for-write 'utf-8-unix))
        (write-region text nil file nil 'silent)))
    file))

(defun horizon-manual-export (org info)
  "Make the Info file INFO from the Org file ORG.  It takes seconds."
  (require 'ox-texinfo)
  (let ((texi (concat (file-name-sans-extension info) ".texi")))
    (with-temp-buffer
      (insert-file-contents org)
      (setq default-directory (file-name-directory org))
      (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
      (with-no-warnings
        (org-export-to-file 'texinfo texi nil nil nil nil '(:with-broken-links mark))))
    (with-temp-buffer
      (unless (zerop (call-process "makeinfo" nil t nil "--no-split" "--force" "-o" info texi))
        (error "Horizon: makeinfo failed: %s" (buffer-string))))
    ;; Its line in a directory file beside it, so that Info lists the manual
    ;; among the others (see `horizon-manual-in-info').
    (when (executable-find "install-info")
      (ignore-errors
        (call-process "install-info" nil nil nil info (expand-file-name "dir" (file-name-directory info)))))
    info))

(defvar Info-additional-directory-list)

;;;###autoload
(defun horizon-manual-in-info ()
  "Let Info know where the manual of Horizon is.
Then it stands in Info's directory (\\[info]) under Emacs, and
\"(horizon)\" names it wherever a manual is asked for.  It is there
once `horizon-info' has made it."
  (require 'info)
  (add-to-list 'Info-additional-directory-list (directory-file-name (horizon-manual--directory))))

(defvar horizon-manual--making nil "The process that makes the manual now, or nil.")

;;;###autoload
(defun horizon-info (&optional node)
  "Open the manual of Horizon, at NODE if given.
After a change of Horizon it is made anew first, by another Emacs: that
takes a few seconds, and the manual opens when it is there."
  (interactive)
  (horizon-manual-in-info)
  (let* ((org (horizon-manual-org))
         (info (concat (file-name-sans-extension org) ".info"))
         (open (lambda () (info (if node (format "(%s)%s" info node) info)))))
    (cond ((and (file-exists-p info) (not (file-newer-than-file-p org info))) (funcall open))
          ((not (executable-find "makeinfo"))
           (find-file org)
           (message "Horizon: makeinfo is not installed; this is the manual as Org"))
          (noninteractive (horizon-manual-export org info) (funcall open))
          ((process-live-p horizon-manual--making) (message "Horizon: the manual is being made…"))
          (t (message "Horizon: making the manual, a few seconds…")
             (setq horizon-manual--making
                   (make-process
                    :name "horizon-manual" :buffer (get-buffer-create " *horizon-manual*")
                    :command (list (expand-file-name invocation-name invocation-directory)
                                   "--batch" "-Q"
                                   "-L" (expand-file-name ".." (file-name-directory horizon-manual-source))
                                   "-l" "horizon-manual"
                                   "--eval" (format "(horizon-manual-export %S %S)" org info))
                    :sentinel (lambda (process _event)
                                (unless (process-live-p process)
                                  (setq horizon-manual--making nil)
                                  (if (and (zerop (process-exit-status process)) (file-exists-p info))
                                      (funcall open)
                                    (message "Horizon: the manual could not be made; see the buffer \" *horizon-manual*\""))))))))))

(provide 'horizon-manual)
;;; horizon-manual.el ends here
