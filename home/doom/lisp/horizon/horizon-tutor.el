;;; horizon-tutor.el --- Tutors with a name, a manner and things they know -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; A tutor is who answers when the learner asks: a name, a role, a manner,
;; rules it keeps, and a knowledge base it draws on first.  The learner
;; says in their own words what tutor they want (`horizon-new-tutor'), the
;; model writes it down, and a file or a region can be handed over as what
;; the tutor knows.
;;
;; A tutor is one Org file in `horizon-tutor-directory', made to be read
;; and changed by hand:
;;
;;   #+title: Mara
;;   #+horizon_tutor: 1
;;   #+icon: 🦉
;;   #+role: A gardener who has grown vegetables for thirty years
;;   #+language: English
;;   #+mantra: Look at the plant before the book.
;;
;;   * Manner
;;   Patient, with dry humour.
;;   * Rules
;;   - Always ask what the learner saw before explaining.
;;   * Knowledge
;;   Everything below is what the tutor draws on first.
;;
;; The tutor chosen (`horizon-choose-tutor') answers every question; a
;; course can name one of its own with "#+tutor:" and its name.  Words in
;; that place that name no tutor are taken as the manner wished for, as
;; before there were tutors.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)
(require 'horizon-course)
(require 'horizon-author)
(require 'horizon-prompt)

(defcustom horizon-tutor-directory
  (expand-file-name "horizon/tutors/" (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "Where the tutors are: one Org file each."
  :type 'directory :group 'horizon)

(defcustom horizon-tutor-knowledge-limit 40000
  "How many characters of its knowledge a tutor is given with a question."
  :type 'integer :group 'horizon)

(defcustom horizon-tutor-document-pages 60
  "How many pages of a PDF become a tutor's knowledge."
  :type 'integer :group 'horizon)

;;;; The file

(defun horizon-tutor-file (tutor)
  "The file TUTOR is kept in."
  (or (plist-get tutor :file)
      (expand-file-name (concat (plist-get tutor :id) ".org") horizon-tutor-directory)))

(defun horizon-tutor-text (tutor)
  "TUTOR as the text of its Org file."
  (concat
   (format "#+title: %s\n#+horizon_tutor: 1\n" (horizon--one-line (plist-get tutor :name)))
   (mapconcat (lambda (key)
                (if-let* ((value (plist-get tutor key)))
                    (format "#+%s: %s\n" (substring (symbol-name key) 1) (horizon--one-line value))
                  ""))
              '(:icon :role :language :mantra :created) "")
   (format "\n* Manner\n%s\n" (string-trim (or (plist-get tutor :manner) "")))
   (format "* Rules\n%s"
           (mapconcat (lambda (rule) (format "- %s\n" (horizon--one-line rule))) (plist-get tutor :rules) ""))
   (format "* Knowledge\n%s\n" (string-trim (or (plist-get tutor :knowledge) "")))))

(defun horizon-tutor-write (tutor)
  "Write TUTOR to its file, whole or not at all; the file."
  (let* ((file (horizon-tutor-file tutor))
         (directory (file-name-directory file))
         (coding-system-for-write 'utf-8-unix))
    (make-directory directory t)
    (let ((temp (make-temp-file (expand-file-name ".tutor" directory))))
      (with-temp-file temp (insert (horizon-tutor-text tutor)))
      (rename-file temp file t))
    file))

(defun horizon-tutor-read (file)
  "The tutor written in FILE, or nil when it is none."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((case-fold-search t) tutor)
      (when (re-search-forward "^#\\+horizon_tutor:" nil t)
        (goto-char (point-min))
        (while (re-search-forward "^#\\+\\(title\\|icon\\|role\\|language\\|mantra\\|created\\):[ \t]*\\(.*\\)$" nil t)
          (let ((key (downcase (match-string 1))) (value (string-trim (match-string 2))))
            (unless (string-empty-p value)
              (setq tutor (plist-put tutor (if (equal key "title") :name (intern (concat ":" key))) value)))))
        (cl-flet ((section (name)
                    (goto-char (point-min))
                    (when (re-search-forward (format "^\\* %s[ \t]*\n" name) nil t)
                      (let ((start (point)))
                        (string-trim
                         (buffer-substring-no-properties
                          start
                          ;; What the tutor knows is the last and runs to the end,
                          ;; so headings of its own do no harm in it.
                          (if (equal name "Knowledge") (point-max)
                            (if (re-search-forward "^\\* \\(Manner\\|Rules\\|Knowledge\\)[ \t]*$" nil t)
                                (match-beginning 0)
                              (point-max)))))))))
          (setq tutor (plist-put tutor :manner (section "Manner")))
          (setq tutor (plist-put tutor :rules
                                 (cl-loop for line in (split-string (or (section "Rules") "") "\n" t)
                                          when (string-match "\\`[ \t]*[-+][ \t]+\\(.+\\)\\'" line)
                                          collect (string-trim (match-string 1 line)))))
          (let ((knowledge (section "Knowledge")))
            (unless (string-empty-p (or knowledge ""))
              (setq tutor (plist-put tutor :knowledge knowledge)))))
        (setq tutor (plist-put tutor :id (file-name-base file)))
        (unless (plist-get tutor :name) (setq tutor (plist-put tutor :name (plist-get tutor :id))))
        (plist-put tutor :file (expand-file-name file))))))

(defun horizon-tutors ()
  "The learner's tutors, by name."
  (when (file-directory-p horizon-tutor-directory)
    (sort (delq nil (mapcar (lambda (file) (ignore-errors (horizon-tutor-read file)))
                            (directory-files horizon-tutor-directory t "\\`[^.].*\\.org\\'")))
          (lambda (a b) (string-lessp (plist-get a :name) (plist-get b :name))))))

(defun horizon-tutor (name)
  "The tutor called NAME, by its name or the name of its file, or nil."
  (when (and (stringp name) (not (string-blank-p name)))
    (cl-find-if (lambda (tutor)
                  (or (equal name (plist-get tutor :id))
                      (string-equal (downcase name) (downcase (plist-get tutor :name)))))
                (horizon-tutors))))

;;;; Who answers

(defun horizon-tutor-current (&optional wished)
  "The tutor that answers: the one WISHED names, else the one chosen, or nil.
WISHED is what a course says about its tutor."
  (or (horizon-tutor wished) (horizon-tutor (horizon-pref :tutor-id))))

(defun horizon-tutor-label (&optional wished)
  "What the tutor that answers is called, with its icon; \"The tutor\" for none."
  (if-let* ((tutor (horizon-tutor-current wished)))
      (string-trim (format "%s %s" (or (plist-get tutor :icon) "") (plist-get tutor :name)))
    "The tutor"))

(defun horizon-tutor-persona (&optional wished)
  "What the model is told about who it is, or nil for the plain tutor.
WISHED is what a course says about its tutor: the name of one, or words
on its manner."
  (let* ((tutor (horizon-tutor-current wished))
         (words (cond ((horizon-tutor wished) nil)
                      ((and (stringp wished) (not (string-blank-p wished))) wished)
                      (t (horizon-pref :tutor)))))
    (string-join
     (delq nil
           (list
            (when tutor
              (concat
               (format "You are %s%s." (plist-get tutor :name)
                       (if-let* ((role (plist-get tutor :role))) (format ": %s" role) ""))
               (if-let* ((manner (plist-get tutor :manner)) ((not (string-blank-p manner))))
                   (format " Your manner: %s" manner) "")
               (if-let* ((rules (plist-get tutor :rules)))
                   (format " Rules you keep: %s" (mapconcat (lambda (rule) (concat "(" rule ")")) rules " ")) "")
               (if-let* ((mantra (plist-get tutor :mantra))) (format " Your mantra: %s" mantra) "")
               (if-let* ((language (plist-get tutor :language))) (format " You answer in %s." language) "")))
            (when (and (stringp words) (not (string-blank-p words)))
              (concat "How you are, as the learner wished: " words))
            (when-let* ((knowledge (and tutor (plist-get tutor :knowledge))))
              (format "What you know and draw on first; where it says nothing, say so and answer from what you know otherwise:\n<knowledge>\n%s\n</knowledge>"
                      (if (> (length knowledge) horizon-tutor-knowledge-limit)
                          (concat (substring knowledge 0 horizon-tutor-knowledge-limit)
                                  "\n[cut off here; the rest was not given to you]")
                        knowledge)))))
     "\n")))

;;;; Making one

(defconst horizon-tutor--system
  (concat "A learner describes the tutor they want to learn with. Write that tutor down. Keep everything they said; fill in what they left open so that it fits what they said, and no more. The name is short, a person's or a figure's name unless they gave one. The icon is one emoji. Rules are things the tutor always or never does, at most five, each one sentence. The language is the one the tutor answers in: the one they asked for, else the language they wrote in. "
          "JSON: {\"name\": \"…\", \"icon\": \"…\", \"role\": \"who the tutor is and what in, one sentence\", \"manner\": \"how it speaks and behaves, two or three sentences\", \"rules\": [\"…\"], \"mantra\": \"one short sentence it lives by\", \"language\": \"…\"}. "
          horizon-author--json-only)
  "What the model is told when it writes a tutor down.")

(defun horizon-tutor--file-text (file)
  "The text of FILE for a tutor to know: a PDF's first pages, or the file."
  (let ((file (expand-file-name file)))
    (with-temp-buffer
      (if (string-match-p "\\.pdf\\'" (downcase file))
          (unless (and (executable-find "pdftotext")
                       (eql 0 (call-process "pdftotext" nil t nil "-l"
                                            (number-to-string horizon-tutor-document-pages)
                                            "-layout" file "-")))
            (user-error "The PDF could not be read (pdftotext)"))
        (insert-file-contents file))
      (let ((text (string-trim (buffer-substring-no-properties (point-min) (point-max)))))
        (when (string-empty-p text) (user-error "There is no text in %s" file))
        text))))

(defun horizon-tutor-fresh-id (name)
  "A name for the file of a new tutor called NAME that no tutor has yet."
  (let* ((base (horizon-slug name)) (id base) (n 1))
    (while (file-exists-p (expand-file-name (concat id ".org") horizon-tutor-directory))
      (setq id (format "%s-%d" base (cl-incf n))))
    id))

(defun horizon-tutor-compose (wish knowledge callback)
  "Have the tutor the learner describes in WISH written down.
KNOWLEDGE is text it is to know, or nil.  CALLBACK gets the tutor, written
to its file, or nil and a word on why."
  (horizon-author-ask
   (concat "The tutor I want: " wish
           (if knowledge
               (format "\n\nIt will be given this as what it knows (the beginning of it):\n%s"
                       (substring knowledge 0 (min (length knowledge) 1500)))
             ""))
   horizon-tutor--system
   (lambda (json why)
     (let ((name (and json (horizon-author--get json 'name))))
       (if (not (and (stringp name) (not (string-blank-p name))))
           (funcall callback nil (or why "the answer named no tutor"))
         (let ((tutor (list :id (horizon-tutor-fresh-id name) :name name
                            :icon (horizon-author--get json 'icon)
                            :role (horizon-author--get json 'role)
                            :language (horizon-author--get json 'language)
                            :mantra (horizon-author--get json 'mantra)
                            :created (format-time-string "%F")
                            :manner (horizon-author--get json 'manner)
                            :rules (cl-remove-if-not #'stringp (horizon-author--get json 'rules))
                            :knowledge knowledge)))
           (horizon-tutor-write tutor)
           (funcall callback (horizon-tutor (plist-get tutor :id)) nil)))))))

;;;###autoload
(defun horizon-new-tutor (wish &optional knowledge)
  "Have a tutor made as you describe it in WISH, and let it answer from now on.
Say who it is, what it is an expert in, how it speaks, what it always or
never does, in which language.  KNOWLEDGE is text it knows: the region
when one is active, else a file you may name (a PDF, an Org file, any
text); it draws on that first when you ask."
  (interactive
   (let* ((region (and (use-region-p)
                       (buffer-substring-no-properties (region-beginning) (region-end))))
          (wish (horizon-prompt-read "The tutor you want (who, expert in what, how it speaks): "))
          (file (and (not region)
                     (let ((name (read-file-name "A file it knows (empty: none): " nil "" nil)))
                       (and (not (string-blank-p name)) (file-regular-p name) name)))))
     (list wish (or region (and file (horizon-tutor--file-text file))))))
  (when (string-blank-p wish) (user-error "Nothing said about the tutor"))
  (message "Horizon: the tutor is being written down …")
  (horizon-tutor-compose
   wish knowledge
   (lambda (tutor why)
     (if (null tutor) (message "Horizon: no tutor was made: %s" why)
       (horizon-set-pref :tutor-id (plist-get tutor :id))
       (horizon-save)
       (message "Horizon: %s answers from now on%s.  Its file: %s"
                (horizon-tutor-label)
                (if (plist-get tutor :knowledge)
                    (format ", knowing %d characters of what you gave" (length (plist-get tutor :knowledge)))
                  "")
                (abbreviate-file-name (plist-get tutor :file)))))))

;;;###autoload
(defun horizon-choose-tutor (name)
  "Let the tutor called NAME answer from now on; none of them for an empty NAME."
  (interactive
   (let ((tutors (horizon-tutors)))
     (unless tutors (user-error "There is no tutor yet; make one with `horizon-new-tutor'"))
     (list (completing-read
            (format "Who answers (now: %s; empty: the plain tutor): " (horizon-tutor-label))
            (mapcar (lambda (tutor)
                      (propertize (plist-get tutor :name) 'horizon-tutor (plist-get tutor :id)))
                    tutors)
            nil t))))
  (let ((tutor (horizon-tutor name)))
    (horizon-set-pref :tutor-id (and tutor (plist-get tutor :id)))
    (horizon-save)
    (message "Horizon: %s answers from now on" (horizon-tutor-label))))

;;;###autoload
(defun horizon-open-tutor (name)
  "Open the file of the tutor called NAME, to read or change it."
  (interactive
   (list (completing-read "Tutor: " (mapcar (lambda (tutor) (plist-get tutor :name)) (horizon-tutors)) nil t)))
  (find-file (horizon-tutor-file (or (horizon-tutor name) (user-error "No such tutor: %s" name)))))

(provide 'horizon-tutor)
;;; horizon-tutor.el ends here
