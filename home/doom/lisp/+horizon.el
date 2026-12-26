;;; lisp/+horizon.el --- Doom integration for Horizon (lisp/horizon/) -*- lexical-binding: t; -*-
;;
;; Horizon makes courses on what you ask for: a model asks what it has to
;; know about you, plans the course and composes every lesson from parts
;; (texts, figures you can move, exercises).  Lessons are written into an
;; Org file per course (`horizon-directory', ~/.local/share/horizon/courses),
;; so they work without a network; what you learned comes back for review
;; before it fades.  The model is asked through familiar's agent backend (Claude Code,
;; the subscription), never through a paid API.
;;
;;   SPC L L   the home view: courses, what is due, the overviews
;;   SPC L n   a new course, in your words
;;   SPC L c   a course on what is here: the region, this PDF, or the
;;             keys of this buffer's mode as they are bound in this Emacs
;;   SPC L r   review what is due
;;   SPC L a   ask the tutor about the region or what is at point (any
;;             buffer); in Horizon itself: a on anything
;;   SPC L m t s p ,   map of concepts, timeline, analytics, parts, settings
;;   SPC L M E   the model everything is made with, and how hard it thinks
;;   SPC L y   introduce yourself: who you are goes with every request
;;   SPC L P   what is being made: every request, its time and tokens; the
;;             same is in the mode line, small (click it)
;;   SPC L w   note a topic for later
;;   in every prompt of Horizon: C-c ' writes it in a buffer of its own;
;;             @model: @effort: @file: @buffer: @region @lang: @scope:
;;             (an @ offers them in a popup; TAB or C-SPC completes),
;;             C-c m/e/f pick, C-r an earlier one, C-c ? help
;;   H in Embark (C-;)   ask the tutor about the target
;;   [[horizon:COURSE/LESSON]]   an Org link to a lesson; org-store-link in
;;             a lesson makes one
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(add-to-list 'load-path
             (expand-file-name "horizon" (file-name-directory (or load-file-name buffer-file-name))))

(autoload 'horizon "horizon" nil t)
(autoload 'horizon-new-course "horizon" nil t)
(autoload 'horizon-review "horizon" nil t)
(autoload 'horizon-want "horizon" nil t)
(autoload 'horizon-resume-intake "horizon" nil t)
(autoload 'horizon-introduction "horizon" nil t)
(autoload 'horizon-introduction-kinds "horizon" nil t)
(autoload 'horizon-compose-all "horizon" nil t)
(autoload 'horizon-icons "horizon" nil t)
(autoload 'horizon-open-lesson "horizon")
(autoload 'horizon-export-course "horizon" nil t)
(autoload 'horizon-import-course "horizon" nil t)
(autoload 'horizon-write-material "horizon" nil t)
(autoload 'horizon-open-material "horizon" nil t)
(autoload 'horizon-new-tutor "horizon-tutor" nil t)
(autoload 'horizon-choose-tutor "horizon-tutor" nil t)
(autoload 'horizon-open-tutor "horizon-tutor" nil t)
(autoload 'horizon-mascot-make "horizon-mascot" nil t)
(autoload 'horizon-tips-timeline "horizon-tips" nil t)
(autoload 'horizon-insights "horizon-insight" nil t)
(autoload 'horizon-matches "horizon-match" nil t)
(autoload 'horizon-match-timeline "horizon-match" nil t)
(autoload 'horizon-mascot-customize "horizon-mascot" nil t)
(autoload 'horizon-mascot-back "horizon-mascot" nil t)
(autoload 'horizon-shelves "horizon-shelf" nil t)
(autoload 'horizon-mascot-reset "horizon-mascot" nil t)
(autoload 'horizon-map "horizon-views" nil t)
(autoload 'horizon-timeline "horizon-views" nil t)
(autoload 'horizon-analytics "horizon-views" nil t)
(autoload 'horizon-gallery "horizon-views" nil t)
(autoload 'horizon-settings "horizon-views" nil t)
(autoload 'horizon-select-model "horizon-views" nil t)
(autoload 'horizon-progress "horizon-views" nil t)
(autoload 'horizon-usage "horizon-usage" nil t)
(autoload 'horizon-course-usage "horizon-usage" nil t)
(autoload 'horizon-footprint "horizon-footprint" nil t)
(autoload 'horizon-course-customize "horizon-versions" nil t)
(autoload 'horizon-lesson-customize "horizon-versions" nil t)
(autoload 'horizon-course-timeline "horizon-versions" nil t)
(autoload 'horizon-lesson-timeline "horizon-versions" nil t)
(autoload 'horizon-itself "horizon-views" nil t)
(autoload 'horizon-removed "horizon-views" nil t)
(autoload 'horizon-notebook "horizon-views" nil t)
(autoload 'horizon-points "horizon-points" nil t)
(autoload 'horizon-info "horizon-manual" nil t)
(autoload 'horizon-manual-org "horizon-manual")
(autoload 'horizon-manual-in-info "horizon-manual")
;; The manual stands in Info's own directory too, among the other manuals.
(with-eval-after-load 'info (horizon-manual-in-info))
(autoload 'horizon-remember "horizon-views" nil t)
(autoload 'horizon-remove-course "horizon" nil t)
(autoload 'horizon-restore-course "horizon" nil t)
(autoload 'horizon-indicator-mode "horizon-indicator" nil t)
(autoload 'horizon-introduce-yourself "horizon-views" nil t)
(autoload 'horizon-select-effort "horizon-views" nil t)
(autoload 'horizon-ask "horizon-ask" nil t)
(autoload 'horizon-ask-this "horizon-ask" nil t)
(autoload 'horizon-course "horizon-course")

(defvar +summary-table)
(defvar embark-general-map)
(defvar horizon-ui-host)
(declare-function +summary-here "+summary")
(declare-function +summary--entries "+summary" (name))
(declare-function horizon-session--get "horizon-session" (key))
(declare-function horizon-course-lesson "horizon-course" (course id))
(declare-function org-link-set-parameters "ol" (type &rest parameters))
(declare-function org-link-store-props "ol" (&rest plist))

;; What Horizon does in the background is shown in the mode line from the
;; first time it asks the model.
(with-eval-after-load 'horizon-author
  (unless noninteractive (horizon-indicator-mode 1)))

;;;; A course on what is here

(defvar +horizon-document-pages 40
  "How many pages of a PDF are read for a course on it.")

(defun +horizon--keys-material ()
  "The keys that matter in this buffer, as text for a course, or nil.
A cons of the title and the text.  The keys are looked up now, in this
buffer, so the course teaches them as they are bound here."
  (when (fboundp '+summary-here)
    (let (title lines)
      (dolist (name (+summary-here))
        (when-let* ((entries (ignore-errors (+summary--entries name))))
          (unless title (setq title (car entries)))
          (dolist (entry (cdr entries))
            (when (nth 0 entry)
              (push (format "- %s: %s (%s)" (nth 0 entry) (nth 1 entry) (nth 2 entry)) lines)))))
      (when lines
        (cons title
              (concat (format "The keys of %s in this Emacs (Doom Emacs with Evil), each with what it does and its command. These are the keys as they are bound for this learner; teach these, not the defaults of the package:\n\n" title)
                      (string-join (delete-dups (nreverse lines)) "\n")))))))

(defun +horizon--document-material (file)
  "The text of the first pages of the PDF FILE, or nil."
  (when (and file (executable-find "pdftotext"))
    (with-temp-buffer
      (when (eql 0 (ignore-errors
                     (call-process "pdftotext" nil t nil "-l" (number-to-string +horizon-document-pages)
                                   "-layout" (expand-file-name file) "-")))
        (let ((text (string-trim (buffer-string))))
          (unless (string-empty-p text) text))))))

;;;###autoload
(defun +horizon/course-on-this ()
  "Have a course made on what is here.
With a region: on that text.  In a PDF: on the document.  Otherwise: on
working in this kind of buffer, with the keys as they are bound here."
  (interactive)
  (let ((file (buffer-file-name)))
    (cond
     ((use-region-p)
      (let ((text (buffer-substring-no-properties (region-beginning) (region-end))))
        (deactivate-mark)
        (horizon-new-course
         (read-string "What do you want to learn from this text? "
                      (format "What this passage of %s says, so that I can use it" (buffer-name)))
         text)))
     ((and file (string-match-p "\\.pdf\\'" file))
      (let ((text (or (+horizon--document-material file)
                      (user-error "No text could be read from %s" (file-name-nondirectory file)))))
        (horizon-new-course
         (read-string "What do you want to learn from this document? "
                      (format "What %s says" (file-name-base file)))
         (concat (format "The first %d pages of %s:\n\n" +horizon-document-pages (file-name-nondirectory file))
                 text))))
     (t
      (pcase-let ((`(,title . ,keys) (+horizon--keys-material)))
        (horizon-new-course
         (read-string "What do you want to learn here? "
                      (format "Working fluently with %s in my Emacs" (or title (format-mode-line mode-name))))
         keys))))))

;;;; Org links to lessons

(defun +horizon/follow-link (path &rest _)
  "Open the lesson PATH names: COURSE/LESSON, or the home view for COURSE alone."
  (pcase-let ((`(,course-id ,lesson-id) (split-string path "/")))
    (let ((course (or (horizon-course course-id) (user-error "No course %s" course-id))))
      (if lesson-id (horizon-open-lesson course lesson-id) (horizon)))))

(defun +horizon/store-link ()
  "In a lesson: a link to it for `org-store-link'."
  (when (derived-mode-p 'horizon-session-mode)
    (when-let* ((course (horizon-session--get :course))
                (lesson (horizon-session--get :lesson)))
      (org-link-store-props
       :type "horizon"
       :link (format "horizon:%s/%s" (plist-get course :id) (plist-get lesson :id))
       :description (format "%s › %s" (plist-get course :title) (plist-get lesson :title))))))

;; A prompt of Horizon offers its keywords the way familiar's does: in
;; corfu's popup beside the text, as soon as an @ is typed.  corfu turns
;; itself on only in minibuffers that complete already when they are set up.
(defun +horizon-prompt-popup-h ()
  "Show completions of a Horizon prompt in corfu's popup."
  (when (fboundp 'corfu-mode) (corfu-mode 1)))
(add-hook 'horizon-prompt-setup-hook #'+horizon-prompt-popup-h)

(with-eval-after-load 'ol
  (org-link-set-parameters "horizon" :follow #'+horizon/follow-link :store #'+horizon/store-link))

;;;; Keys

;; The target of Embark, whatever it is, can be asked about.
(with-eval-after-load 'embark
  (define-key embark-general-map (kbd "H") #'horizon-ask-this))

(map! :leader
      (:prefix ("L" . "learn (Horizon)")
       :desc "Courses and what is due"        "L" #'horizon
       :desc "New course, in your words"      "n" #'horizon-new-course
       :desc "Course on what is here"         "c" #'+horizon/course-on-this
       :desc "Review what is due"             "r" #'horizon-review
       :desc "Ask the tutor about this"       "a" #'horizon-ask-this
       :desc "Map of concepts"                "m" #'horizon-map
       :desc "Timeline"                       "t" #'horizon-timeline
       :desc "Analytics"                      "s" #'horizon-analytics
       :desc "Parts lessons are made of"      "p" #'horizon-gallery
       :desc "Settings"                       "," #'horizon-settings
       :desc "The model Horizon asks"         "M" #'horizon-select-model
       :desc "What is being made, in detail"  "P" #'horizon-progress
       :desc "What the model took, in depth"  "U" #'horizon-usage
       :desc "What a course took, by lesson"  "C" #'horizon-course-usage
       :desc "With what a course was made"    "F" #'horizon-footprint
       :desc "Customize a course, in words"   "k" #'horizon-course-customize
       :desc "Customize a lesson, in words"   "K" #'horizon-lesson-customize
       :desc "A course's states, to bring back" "v" #'horizon-course-timeline
       :desc "A lesson's states, to bring back" "V" #'horizon-lesson-timeline
       :desc "Horizon itself: what, where"    "?" #'horizon-itself
       :desc "The manual"                     "h" #'horizon-info
       :desc "Points and level, closely"      "l" #'horizon-points
       :desc "What Horizon remembers of you"  "R" #'horizon-notebook
       :desc "Note something about you"       "N" #'horizon-remember
       :desc "Remove a course (it is kept)"   "x" #'horizon-remove-course
       :desc "Bring a removed course back"    "z" #'horizon-restore-course
       :desc "Removed courses"                "X" #'horizon-removed
       :desc "Introduce yourself"             "y" #'horizon-introduce-yourself
       :desc "How hard the model thinks"      "E" #'horizon-select-effort
       :desc "The questions for a new course" "q" #'horizon-resume-intake
       :desc "Introduction of a course"       "I" #'horizon-introduction
       :desc "Begin a course another way"     "b" #'horizon-introduction-kinds
       :desc "Compose all lessons of a course" "A" #'horizon-compose-all
       :desc "The icon of a course"           "o" #'horizon-icons
       :desc "Learn later"                    "w" #'horizon-want
       :desc "Something to read, written"     "d" #'horizon-write-material
       :desc "Open what was written"          "D" #'horizon-open-material
       :desc "Make a tutor, in your words"    "T" #'horizon-new-tutor
       :desc "Choose the tutor that answers"  "u" #'horizon-choose-tutor
       :desc "Shelves: courses others made"   "S" #'horizon-shelves
       :desc "Give a course away (file)"      "e" #'horizon-export-course
       :desc "Take in a course (file)"        "i" #'horizon-import-course
       :desc "Tips, as they were shown"       "H" #'horizon-tips-timeline
       :desc "Insights: what the numbers say" "#" #'horizon-insights
       :desc "Matches: courses that could suit" "f" #'horizon-matches))

(provide '+horizon)
;;; +horizon.el ends here
