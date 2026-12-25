;;; horizon-notebook.el --- What Horizon remembers about the learner -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; Notes about the learner that last: what they know, how they like to
;; learn, where they stumble again and again.  They lie in one Org file
;; (`horizon-notebook-file'), a line each, and go with every request, so that
;; a lesson made next month still knows what was found out today.
;;
;; Who writes them:
;;   - the learner: `horizon-remember', the view (`horizon-notebook'), or the
;;     file itself, by hand, for corrections;
;;   - the model, when asked to (\"remember that …\" in a question to the
;;     tutor) and by itself, when it learns something that lasts: it ends
;;     its answer with lines REMEMBER: … or FORGET: …, which are taken off
;;     the answer here and never shown as part of it.
;;
;; Nothing is deleted: a note that is forgotten moves under \"Forgotten\" in
;; the file and can be remembered again.  Where strata records, it is given
;; the file after every change, with who made it.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'horizon-learner)

(declare-function strata-record-file "strata-record")

(defcustom horizon-notebook-most 40
  "How many notes go with a request at most, the newest ones."
  :type 'natnum
  :group 'horizon)

(defconst horizon-notebook--head
  "#+title: What Horizon remembers about you
# Every line under \"Remembered\" that begins with \"- \" goes with each
# request to the model.  Change, add and remove lines as you like.

* Remembered
* Forgotten
"
  "The file as it begins.")

(defun horizon-notebook-file ()
  "The file the notes lie in."
  (expand-file-name "memory.org" horizon-state-directory))

(defun horizon-notebook--read ()
  "The notes of the file: (REMEMBERED . FORGOTTEN), lists of lines, oldest first.
A line is what follows the dash."
  (let ((file (horizon-notebook-file)) remembered forgotten section)
    (when (file-readable-p file)
      (with-temp-buffer
        ;; What the learner has not saved yet counts as well.
        (if-let* ((buffer (find-buffer-visiting file)))
            (insert-buffer-substring-no-properties buffer)
          (insert-file-contents file))
        (goto-char (point-min))
        (while (not (eobp))
          (let ((line (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
            (cond ((string-match "\\`\\* +\\(.*?\\) *\\'" line)
                   (setq section (downcase (match-string 1 line))))
                  ((string-match "\\`[-+] +\\(.*\\S-\\) *\\'" line)
                   (pcase section
                     ("remembered" (push (match-string 1 line) remembered))
                     ("forgotten" (push (match-string 1 line) forgotten))))))
          (forward-line 1))))
    (cons (nreverse remembered) (nreverse forgotten))))

(defun horizon-notebook-notes ()
  "What is remembered, a list of lines, oldest first."
  (car (horizon-notebook--read)))

(defun horizon-notebook-forgotten ()
  "What was forgotten, a list of lines, oldest first."
  (cdr (horizon-notebook--read)))

(defun horizon-notebook-words (note)
  "NOTE without its time and its author: what it says."
  (if (string-match "\\`\\[[^]]*\\] *\\(?:([^)]*) *\\)?" note)
      (substring note (match-end 0))
    note))

(defun horizon-notebook--change (edit by)
  "Change the file by EDIT, called in a buffer that holds its text.
BY is who does it, `learner' or `model'.  A buffer that visits the file is
changed and saved, so that nothing is written behind it."
  (let* ((file (horizon-notebook-file))
         (visiting (find-buffer-visiting file)))
    (make-directory (file-name-directory file) t)
    (if visiting
        (with-current-buffer visiting
          (save-excursion (save-restriction (widen) (funcall edit)))
          (let ((save-silently t)) (save-buffer)))
      (let ((coding-system-for-write 'utf-8-unix))
        (with-temp-file file
          (if (file-exists-p file) (insert-file-contents file) (insert horizon-notebook--head))
          (funcall edit)))
      (when (fboundp 'strata-record-file)
        (ignore-errors
          (strata-record-file file (if (eq by 'model) '(:author agent :name "horizon") '(:author user))))))))

(defun horizon-notebook--section (name)
  "Go to where a line is added under the heading NAME, made if missing."
  (goto-char (point-min))
  (unless (re-search-forward (format "^\\* +%s *$" (regexp-quote name)) nil t)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert "* " name "\n")
    (forward-line -1))
  (forward-line 1)
  (while (and (not (eobp)) (not (looking-at-p "\\* "))) (forward-line 1))
  ;; Blank lines before the next heading stay behind what is added.
  (while (and (not (bobp)) (save-excursion (forward-line -1) (looking-at-p "[ \t]*$")))
    (forward-line -1)))

(defun horizon-notebook--take-out (note)
  "Delete the line of NOTE in the buffer; non-nil if it was there."
  (goto-char (point-min))
  (when (re-search-forward (format "^[-+] +%s *$" (regexp-quote note)) nil t)
    (delete-region (line-beginning-position) (min (point-max) (1+ (line-end-position))))
    t))

(defun horizon-notebook--same (words)
  "The remembered note that says WORDS, or nil."
  (let ((words (downcase (string-trim words))))
    (cl-find-if (lambda (note) (equal words (downcase (horizon-notebook-words note))))
                (horizon-notebook-notes))))

(defun horizon-notebook-add (words &optional by where)
  "Remember WORDS about the learner; the note, or nil if it was known.
BY is who says so, `learner' (so without) or `model'; WHERE is what it came
from, in a few words."
  (let ((words (string-trim (replace-regexp-in-string "[ \t\n]+" " " (or words "")))))
    (unless (or (string-empty-p words) (horizon-notebook--same words))
      (let ((note (format "[%s] (%s%s) %s"
                          (format-time-string "%F %a %R")
                          (if (eq by 'model) "horizon" "you")
                          (if (and where (not (string-blank-p where))) (concat ", " where) "")
                          words)))
        (horizon-notebook--change
         (lambda ()
           (horizon-notebook--section "Remembered")
           (insert "- " note "\n"))
         by)
        (horizon-log :what 'remembered :by (or by 'learner) :chars (length words))
        note))))

(defun horizon-notebook-forget (note &optional by)
  "Forget NOTE, a line that is remembered; it moves under Forgotten.
A NOTE that only says the words of one stands for that one.  Non-nil if
there was such a note."
  (when-let* ((note (or (car (member note (horizon-notebook-notes))) (horizon-notebook--same note))))
    (horizon-notebook--change
     (lambda ()
       (when (horizon-notebook--take-out note)
         (horizon-notebook--section "Forgotten")
         (insert "- " note "\n")))
     by)
    (horizon-log :what 'forgot :by (or by 'learner))
    note))

(defun horizon-notebook-again (note)
  "Remember NOTE, a line that was forgotten, again."
  (when (member note (horizon-notebook-forgotten))
    (horizon-notebook--change
     (lambda ()
       (when (horizon-notebook--take-out note)
         (horizon-notebook--section "Remembered")
         (insert "- " note "\n")))
     'learner)
    note))

(defun horizon-notebook-by-itself-p ()
  "Non-nil if the model may note things about the learner by itself."
  (not (eq (horizon-pref :notes-by-itself 'on) 'off)))

(defconst horizon-notebook--asking
  "If, while doing this, you learn something about the learner that will still matter in later lessons (what they know or lack, a habit, a preference, a mistake that keeps coming back), or they ask you to remember something, end your answer with a line of its own for each such thing: `REMEMBER: ` and one plain sentence. For a note above that is wrong by now: `FORGET: ` and its words. At most two lines, only what is new and lasting, nothing that is in the notes already, nothing private that has nothing to do with learning. These lines come after everything else and are the one exception to any rule that nothing may follow your answer; they are taken off before the learner sees it. Most answers need none."
  "What the model is told about noting things.")

(defun horizon-notebook-text ()
  "The notes as words for the model, and how it notes more; nil without both."
  (let* ((notes (last (horizon-notebook-notes) horizon-notebook-most))
         (parts (delq nil
                      (list (and notes
                                 (concat "What was noted about the learner before. Take it into account without reciting it:\n"
                                         (mapconcat (lambda (note) (concat "- " note)) notes "\n")))
                            (and (horizon-notebook-by-itself-p) horizon-notebook--asking)))))
    (and parts (string-join parts "\n\n"))))

(defun horizon-notebook-take (answer &optional where)
  "Take the lines that note or forget something off ANSWER; what is left.
They are obeyed: WHERE says what the answer was for.  Only lines at the end
count, so that a lesson about such lines stays whole."
  (if (not (stringp answer)) answer
    (let ((lines (split-string answer "\n")) taken)
      (while (and lines
                  (or (string-blank-p (car (last lines)))
                      (let ((case-fold-search nil))
                        (string-match-p "\\`[ \t]*\\(?:REMEMBER\\|FORGET\\): " (car (last lines))))))
        (unless (string-blank-p (car (last lines))) (push (string-trim (car (last lines))) taken))
        (setq lines (butlast lines)))
      (if (null taken) answer
        (let (added)
          (dolist (line (seq-take taken 4))
            (if (string-prefix-p "REMEMBER: " line)
                (when (horizon-notebook-by-itself-p)
                  (when-let* ((note (horizon-notebook-add (substring line 10) 'model where)))
                    (push (horizon-notebook-words note) added)))
              (horizon-notebook-forget (substring line 8) 'model)))
          (when added
            (message "Horizon noted about you: %s" (string-join (nreverse added) " · ")))
          (string-join lines "\n"))))))

(provide 'horizon-notebook)
;;; horizon-notebook.el ends here
