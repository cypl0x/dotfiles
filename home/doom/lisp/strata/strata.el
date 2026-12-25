;;; strata.el --- See who changed what, and take it back -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; Version: 0.1
;; Package-Requires: ((emacs "30.1"))
;; Keywords: vc, convenience
;;
;;; Commentary:
;;
;; `strata' shows the turns of this document, newest first: what each agent
;; did, what you did.  The change a turn made is shown in the text itself:
;; what taking it back would remove is struck out, what would come back is
;; green, what stays because you wrote in it too is yellow.  Text that only
;; goes back to another place has one colour of its own at both ends.
;;
;;   u  take this turn back (here again: bring it back)   m  mark several
;;   x  only this place        s  only this section       n p  next, previous place
;;   U  all of this author since then                     t  the text as it was then
;;   d  as a diff              a  in all documents        q  close
;;   v  versions of the file, as git or restic keep them, also of what other
;;      programs wrote (with a prefix argument: of the whole project)
;;   c  sort all that changed in the project into commits
;;
;; Everything others wrote since stays, also inside text that had been moved.
;;
;; The record: strata-record.el.  How it takes back: strata-weave.el.

;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'hl-line)
(require 'strata-turn)
(require 'strata-backend)
(require 'strata-commit)

(defface strata-gone '((t :inherit diff-removed :strike-through t))
  "Text that taking back removes." :group 'strata)
(defface strata-back '((t :inherit diff-added))
  "Text that taking back brings back." :group 'strata)
(defface strata-moved '((t :inherit diff-changed))
  "Text that taking back moves, where it goes to." :group 'strata)
(defface strata-moved-away '((t :inherit strata-moved :strike-through t))
  "Text that taking back moves, where it is now." :group 'strata)
(defface strata-stays '((t :inherit warning :inverse-video t))
  "Text that stays though a part of the turn, or whose place was a choice."
  :group 'strata)
(defface strata-user '((t :inherit default)) "Your turns." :group 'strata)
(defface strata-agent '((t :inherit font-lock-keyword-face :weight bold))
  "The turns of agents." :group 'strata)
(defface strata-other '((t :inherit shadow)) "The turns of others." :group 'strata)

(defcustom strata-list-height 14
  "Lines the window with the turns has at most."
  :type 'natnum
  :group 'strata)

(defvar-local strata--target nil "The buffer whose turns are listed.")
(defvar-local strata--everywhere nil "Non-nil if the turns of all documents are listed.")
(defvar-local strata--turns nil "The turns listed.")
(defvar-local strata--marked nil "Marked turns.")
(defvar-local strata--shown nil "A plist of what the preview shows.")
(defvar-local strata--opened nil "When the list was opened, and with how many keys before.")
(defvar-local strata--most 5000 "How many steps are looked at.")

;;;; The list

(autoload 'strata-list-timeline "strata-timeline" nil t)
(autoload 'strata-time-machine "strata-machine" nil t)
(autoload 'strata-mouse-copy "strata-mouse" nil t)
(declare-function strata-menu "strata-menu")

(defvar strata-list-mode-map
  (let ((map (make-sparse-keymap)))
    (pcase-dolist (`(,key . ,command)
                   '(("u" . strata-take-back) ("U" . strata-take-back-since)
                     ("x" . strata-take-back-place) ("s" . strata-take-back-section)
                     ("m" . strata-mark) ("n" . next-line) ("p" . previous-line)
                     ("TAB" . strata-next-place) ("<backtab>" . strata-previous-place)
                     ("w" . strata-mouse-copy) ("T" . strata-list-timeline) ("M" . strata-time-machine)
                     ("t" . strata-as-it-was) ("d" . strata-diff) ("a" . strata-everywhere)
                     ("v" . strata-versions) ("c" . strata-list-commit)
                     ("g" . strata-refresh) ("+" . strata-more) ("?" . strata-help)
                     ("q" . strata-quit) ("RET" . strata-go) ("i" . strata-info)
                     ;; Evil and others have a q of their own.
                     ("<remap> <quit-window>" . strata-quit)))
      (define-key map (kbd key) command))
    map)
  "Keys in the list of turns.")

(define-derived-mode strata-list-mode special-mode "Strata"
  "Turns of a document, newest first.

\\{strata-list-mode-map}"
  (setq truncate-lines t
        header-line-format
        (substitute-command-keys
         " \\<strata-list-mode-map>\\[strata-take-back] take back  \\[strata-take-back-place] this place  \\[strata-take-back-section] this section  \\[strata-next-place]/\\[strata-previous-place] places  \\[strata-mark] mark  \\[strata-as-it-was] then  \\[strata-diff] diff  \\[strata-everywhere] everywhere  \\[strata-versions] versions  \\[strata-list-commit] commit  \\[strata-help] help  \\[strata-quit] close"))
  (hl-line-mode)
  (require 'strata-mouse)
  (add-hook 'post-command-hook #'strata--moved nil t)
  (add-hook 'kill-buffer-hook #'strata--clear nil t))

(defface strata-under-mouse '((t :inherit region))
  "The line of the list the mouse is over." :group 'strata)

(defun strata--name (who)
  "What to call the author WHO."
  (pcase (plist-get who :author)
    ;; A long name is cut, not the "(you)" behind it.
    ('user (if-let* ((name (strata-user-name)))
               (concat (truncate-string-to-width name 18 nil nil "…") " (you)")
             "you"))
    ('agent (or (plist-get who :name) "agent"))
    ('disk (or (plist-get who :name) "file on disk"))
    ('program (or (plist-get who :name) "Emacs"))
    (_ "unknown")))

(defun strata--amount (n sign)
  "N characters as a short text with SIGN."
  (cond ((zerop n) "") ((< n 1000) (format "%s%d" sign n))
        (t (format "%s%.1fk" sign (/ n 1000.0)))))

(defun strata--taken-p (turn pairs)
  "Non-nil if TURN is taken back, by PAIRS as `strata--pairs' gives them."
  (let ((seqs (cdar (strata-turn-parts turn))) void)
    (dolist (pair pairs)
      (unless (strata--in-ranges-p (caar (car pair)) void)
        (setq void (append (cdr pair) void))))
    (and void (cl-every (lambda (seq) (strata--in-ranges-p seq void)) seqs))))

(defun strata--line (turn pairs)
  "The line for TURN; PAIRS tell what is taken back."
  (let* ((who (strata-turn-who turn)) (takes (plist-get who :takes))
         (face (pcase (plist-get who :author)
                 ('user 'strata-user) ('agent 'strata-agent) (_ 'strata-other)))
         (time (/ (strata-turn-end turn) 1000)) (taken (strata--taken-p turn pairs))
         (sample (string-trim (replace-regexp-in-string "[ \t\n]+" " " (or (strata-turn-sample turn) ""))))
         (what (string-remove-prefix "org-" (or (car (strata-turn-commands turn)) "")))
         (line (concat
                (format-time-string (if (equal (format-time-string "%F" time) (format-time-string "%F"))
                                        " %H:%M  " " %a %H:%M  ")
                                    time)
                (propertize (truncate-string-to-width (strata--name who) 24 nil ?\s t) 'face face)
                (format " %5s %-6s %-6s " (strata-turn-count turn)
                        (strata--amount (strata-turn-new turn) "+")
                        (strata--amount (strata-turn-gone turn) "−"))
                (cond (taken (propertize "taken back  " 'face 'success))
                      (takes (propertize (if (plist-get who :part) "took back a part  " "took back  ")
                                         'face 'success))
                      ((plist-get who :rest) (propertize "what is left  " 'face 'success))
                      (t ""))
                (if strata--everywhere
                    (concat (propertize
                             (mapconcat (lambda (part)
                                          (let ((doc (strata-store-doc (strata--store) (car part))))
                                            (or (and (nth 1 doc) (file-name-nondirectory (nth 1 doc)))
                                                (nth 0 doc) "?")))
                                        (strata-turn-parts turn) ", ")
                             'face 'font-lock-string-face)
                            "  ")
                  "")
                (propertize (truncate-string-to-width what 22 nil ?\s t) 'face 'shadow) "  " sample)))
    (when taken (setq line (propertize line 'face 'shadow)))
    (propertize (concat (if (memq turn strata--marked) (propertize "*" 'face 'warning) " ") line "\n")
                'strata-turn turn 'help-echo #'strata-mouse-help-line
                ;; A new list for each: lines with the same one light up together.
                'mouse-face (list 'strata-under-mouse))))

(defun strata--document (&optional buffer)
  "The document of BUFFER or the target."
  (with-current-buffer (or buffer strata--target) (strata-document)))

(defvar-local strata--refresh-function #'strata--refresh-list
  "Reads the turns again and shows them.")

(defvar-local strata--newest-function (lambda () (goto-char (point-min)))
  "Goes to the newest turn.")

(defun strata-refresh ()
  "Read the turns again."
  (interactive nil strata-list-mode)
  (funcall strata--refresh-function))

(defun strata--window ()
  "The window with the turns, as a list or a timeline."
  (or (get-buffer-window "*strata*") (get-buffer-window "*strata timeline*")))

(defun strata--refresh-list ()
  "Read the turns again and list them."
  (let* ((store (strata--store)) (inhibit-read-only t)
         (doc (and (not strata--everywhere) (strata-doc-id (strata--document))))
         (pairs (and doc (strata--pairs store doc))) (line (line-number-at-pos)))
    ;; What was left of a turn and is taken back too is in the lines around.
    (setq strata--turns (cl-remove-if (lambda (turn)
                                        (and (plist-get (strata-turn-who turn) :rest)
                                             doc (strata--taken-p turn pairs)))
                                      (strata-turns store doc strata--most))
          strata--marked nil)
    (erase-buffer)
    (dolist (turn strata--turns) (insert (strata--line turn pairs)))
    (when (bobp)
      (insert "  Nothing changed here since strata records.  a: all documents\n"))
    (goto-char (point-min))
    (forward-line (1- line))
    (when (eobp) (goto-char (point-min)))
    (strata--fit)))

(defun strata--turn ()
  "The turn at point."
  (or (get-text-property (line-beginning-position) 'strata-turn)
      (user-error "No turn on this line")))

;;;###autoload
(defun strata (&optional everywhere)
  "Show who changed what in this document, and take back what you don't want.
With a prefix argument EVERYWHERE, the turns in all documents."
  (interactive "P")
  (let* ((target (or (buffer-base-buffer) (current-buffer)))
         (buffer (get-buffer-create "*strata*")))
    (strata--store)
    (unless (or everywhere (strata-document))
      (message "This buffer is not recorded; showing all documents")
      (setq everywhere t))
    (with-current-buffer buffer
      (unless (derived-mode-p 'strata-list-mode) (strata-list-mode))
      (strata--clear)
      (setq strata--target target strata--everywhere everywhere
            strata--opened (list (float-time) 0))
      (setq default-directory (buffer-local-value 'default-directory target))
      (strata-refresh)
      ;; Most often it is an agent's last turn one is after.
      (goto-char (point-min))
      (when-let* ((pairs (or everywhere (strata--pairs (strata--store) (strata-doc-id (strata--document)))
                             t))
                  (turn (cl-find-if (lambda (turn)
                                      (and (eq 'agent (plist-get (strata-turn-who turn) :author))
                                           (not (and (consp pairs) (strata--taken-p turn pairs)))))
                                    strata--turns)))
        (forward-line (cl-position turn strata--turns))))
    (select-window
     (display-buffer buffer `((display-buffer-below-selected)
                              (window-height . ,strata-list-height)
                              (dedicated . t))))
    (hl-line-highlight)
    (strata--fit)
    (strata--moved)))

(defun strata--fit ()
  "Make the window of the list as high as its lines need."
  (when-let* ((window (get-buffer-window "*strata*")))
    (unless (window-full-height-p window)
      (let ((window-min-height 3))
        (fit-window-to-buffer window strata-list-height 4)))))

(defun strata-quit ()
  "Close the list and the preview."
  (interactive nil strata-list-mode)
  (strata--clear)
  (let ((target strata--target))
    (quit-window)
    (when-let* ((window (and (buffer-live-p target) (get-buffer-window target))))
      (select-window window))))

(defun strata-everywhere ()
  "Change between the turns of this document and those of all."
  (interactive nil strata-list-mode)
  (setq strata--everywhere (not strata--everywhere))
  (goto-char (point-min))
  (strata--clear)
  (strata-refresh))

(defun strata-more ()
  "Look further back."
  (interactive nil strata-list-mode)
  (setq strata--most (* 4 strata--most))
  (strata-refresh)
  (message "The last %d steps" strata--most))

(defun strata-mark ()
  "Mark this turn, or no longer; `u' then takes back all marked ones."
  (interactive nil strata-list-mode)
  (let ((turn (strata--turn)) (inhibit-read-only t) (at (line-beginning-position)))
    (setq strata--marked (if (memq turn strata--marked) (remq turn strata--marked)
                           (cons turn strata--marked)))
    (save-excursion
      (goto-char at)
      (delete-char 1)
      (insert (propertize (if (memq turn strata--marked) "*" " ")
                          'face 'warning 'strata-turn turn 'mouse-face (get-text-property (point) 'mouse-face)
                          'help-echo #'strata-mouse-help-line)))
    (forward-line 1)))

(declare-function info "info" (&optional file-or-node buffer))
(autoload 'strata-mouse-help-line "strata-mouse")

;;;###autoload
(defun strata-info ()
  "Open the manual."
  (interactive)
  (info "(strata)"))

(defun strata-help ()
  "Show what can be done, in groups, each with its key."
  (interactive nil strata-list-mode)
  (require 'strata-menu)
  (strata-menu))

;;;; The preview, in the text itself

(defun strata--clear ()
  "Remove the preview."
  (mapc #'delete-overlay (plist-get strata--shown :overlays))
  (setq strata--shown nil))

(defun strata--out-of-sight ()
  "Remove previews whose list is in no window any more."
  (let (left)
    (dolist (buffer (buffer-list))
      (when (buffer-local-value 'strata--shown buffer)
        (if (get-buffer-window buffer t) (setq left t)
          (with-current-buffer buffer (strata--clear)))))
    (unless left (remove-hook 'window-configuration-change-hook #'strata--out-of-sight))))

(defun strata--chosen ()
  "The turns to act on: the marked ones, or the one at point."
  (or strata--marked (list (strata--turn))))

(defun strata--seqs (turns doc)
  "The steps of TURNS in the document with number DOC."
  (cl-loop with store = (strata--store)
           for turn in turns append (strata-turn-steps store doc turn)))

(defun strata--one-author (turns)
  "The author of TURNS, or nil if there are several."
  (let ((who (strata-turn-who (car turns))))
    (and (cl-every (lambda (turn) (equal (strata-turn--key (strata-turn-who turn) nil)
                                         (strata-turn--key who nil)))
                   turns)
         who)))

(defun strata--compute (buffer turns)
  "What taking TURNS back does to BUFFER.
A plist: :differences, :stays (places in the buffer) and :takes."
  (with-current-buffer buffer
    (let* ((doc (or (strata-document) (user-error "Not recorded: %s" (buffer-name))))
           (seqs (strata--seqs turns (strata-doc-id doc)))
           (now (save-restriction (widen) (buffer-substring-no-properties 1 (point-max)))))
      (when seqs
        (let* ((result (strata-without (strata--store) (strata-doc-id doc) now seqs))
               (differences (strata-differences now (plist-get result :text))))
          (list :differences differences :author (strata--one-author turns) :takes (strata--ranges seqs)
                :stays (strata--places (append (plist-get result :kept) (plist-get result :unsure))
                                       differences)
                :kept (length (plist-get result :kept))
                :unsure (length (plist-get result :unsure))
                :tick (buffer-chars-modified-tick)))))))

(defun strata--places (spots differences)
  "SPOTS, given in the text to come, in the text there is before DIFFERENCES."
  (cl-loop for (pos . len) in spots
           for shift = (cl-loop with shift = 0
                                for (at del ins) in differences
                                while (<= (+ at shift) pos)
                                do (cl-incf shift (- (length ins) (length del)))
                                finally return shift)
           collect (cons (max 1 (- pos shift)) len)))

(defun strata--moved-p (text others)
  "Non-nil if TEXT is among OTHERS, so that it only changes its place."
  (let ((text (string-trim text)))
    (and (> (length text) 15)
         (cl-some (lambda (other) (string-search text other)) others))))

(defun strata--show (buffer computed turns)
  "Show in BUFFER what was COMPUTED for TURNS."
  (strata--clear)
  (add-hook 'window-configuration-change-hook #'strata--out-of-sight)
  (let* ((differences (plist-get computed :differences)) overlays
         (gone (mapcar #'cadr differences)) (back (mapcar #'caddr differences))
         (whose (strata--whose turns)))
    (with-current-buffer buffer
      (save-restriction
        (widen)
        (cl-flet ((add (beg end &rest properties)
                    (let ((overlay (make-overlay beg (min end (point-max)))))
                      (overlay-put overlay 'priority 100)
                      (while properties
                        (overlay-put overlay (pop properties) (pop properties)))
                      (push overlay overlays))))
          (pcase-dolist (`(,pos ,del ,ins) differences)
            (add pos (+ pos (length del))
                 'face (cond ((equal del "") nil)
                             ((strata--moved-p del back) 'strata-moved-away)
                             (t 'strata-gone))
                 'help-echo (if (strata--moved-p del back) (concat whose " moved this here; taking it back moves it to where it was")
                              (concat whose " wrote this; taking it back removes it"))
                 'before-string
                 (and (not (equal ins ""))
                      (propertize (if (< (length ins) 3000) ins
                                    (concat (substring ins 0 3000) "…\n"))
                                  'face (if (strata--moved-p ins gone) 'strata-moved
                                          'strata-back)
                                  'help-echo (if (strata--moved-p ins gone) (concat whose " moved this away; taking it back brings it here")
                                               (concat whose " removed this; taking it back puts it here again"))))))
          (pcase-dolist (`(,pos . ,len) (plist-get computed :stays))
            (add (min pos (point-max)) (+ pos len) 'face 'strata-stays
                 'help-echo (concat "Others wrote here after " whose "; this stays as it is"))))))
    (setq strata--shown (append (list :turns turns :buffer buffer :overlays overlays :at 0) computed)))
  (strata--to-place 0)
  (strata--tell))

(defun strata--whose (turns)
  "Whose TURNS these are and when, for the help of the preview."
  (let ((who (strata-turn-who (car turns))))
    (if (cdr turns) "These turns"
      (format "%s (%s)" (strata--name who) (format-time-string "%F %H:%M" (/ (strata-turn-end (car turns)) 1000))))))

(defun strata--tell ()
  "Say what the preview shows."
  (let ((message-log-max nil) (places (length (plist-get strata--shown :differences)))
        (kept (plist-get strata--shown :kept)) (unsure (plist-get strata--shown :unsure)))
    (message "%s"
             (concat
              (if (zerop places) "Nothing of this is left to take back"
                (format "Place %d of %d" (1+ (plist-get strata--shown :at)) places))
              (if (zerop kept) ""
                (format "; %d stay: others wrote in the same words" kept))
              (if (zerop unsure) ""
                (format "; %d have a place that had to be chosen" unsure))))))

(defvar-local strata--rest nil "The timer that waits for the wheel to rest, or nil.")

(defun strata--moved (&optional act)
  "Show the turn at point, if it is another one or the text is.
ACT non-nil: also if it was left out after something was taken back.
While the wheel turns nothing is shown: it would be worked out for each
turn that passes."
  (when-let* (((derived-mode-p 'strata-list-mode))
              ((or act (not strata--rest)))
              (turn (get-text-property (line-beginning-position) 'strata-turn))
              (turns (or strata--marked (list turn)))
              (buffer (or (strata--buffer-of turns) t))
              ((not (and (equal turns (plist-get strata--shown :turns))
                         (if-let* ((tick (plist-get strata--shown :tick)))
                             (and (buffer-live-p buffer)
                                  (eql tick (buffer-chars-modified-tick buffer)))
                           (not act))))))
    (progn
      (strata--clear)
      (if (eq buffer t)
          (let ((message-log-max nil)) (message "RET opens the document of this turn"))
        ;; A key typed meanwhile comes first.
        (let ((computed (while-no-input
                         ;; See "Hooks that were dropped" in strata-record.el.
                         (let ((inhibit-modification-hooks t))
                          (condition-case err (or (strata--compute buffer turns) '(:differences nil))
                            (error (message "%s" (error-message-string err)) nil))))))
          (when (consp computed)
            (strata--show buffer (append computed '(:kept 0 :unsure 0)) turns)))))))

(defun strata--buffer-of (turns)
  "The buffer to show TURNS in, if one is open."
  (if (not strata--everywhere) strata--target
    (cl-loop for (doc . _) in (strata-turn-parts (car turns))
             thereis (cl-loop for buffer being the hash-keys of strata--docs using (hash-values entry)
                              thereis (and (strata-doc-p entry) (eql doc (strata-doc-id entry))
                                           (buffer-live-p buffer) buffer)))))

(defun strata-go ()
  "Go to the place shown; open the document if it is not."
  (interactive nil strata-list-mode)
  (let* ((turns (strata--chosen)) (buffer (strata--buffer-of turns)))
    (if buffer
        (pop-to-buffer buffer '((display-buffer-reuse-window display-buffer-use-some-window)))
      (let ((file (nth 1 (strata-store-doc (strata--store) (caar (strata-turn-parts (car turns)))))))
        (unless (and file (file-exists-p file)) (user-error "This document is gone"))
        (let ((buffer (find-file-noselect file)))
          (with-current-buffer buffer (strata-document))
          (setq strata--target buffer)
          (save-selected-window
            (display-buffer buffer '((display-buffer-reuse-window display-buffer-use-some-window))))
          (strata--moved))))))

(defun strata--to-place (n)
  "Show the place with number N."
  (when-let* ((places (plist-get strata--shown :differences))
              (buffer (plist-get strata--shown :buffer)) (n (mod n (length places))))
    (setq strata--shown (plist-put strata--shown :at n))
    (let ((window (or (get-buffer-window buffer)
                      (display-buffer buffer '((display-buffer-reuse-window
                                                display-buffer-use-some-window)
                                               (inhibit-same-window . t))))))
      (with-selected-window window
        (let ((pos (car (nth n places))))
          (when (or (< pos (point-min)) (> pos (point-max))) (widen))
          (goto-char pos)
          (when (and (derived-mode-p 'org-mode) (invisible-p pos) (fboundp 'org-fold-show-context))
            (org-fold-show-context 'isearch))
          (recenter (/ (window-height) 3)))))))

(defun strata-next-place (&optional n)
  "Show the next place this turn changed, or the Nth."
  (interactive "p" strata-list-mode)
  (strata--moved t)
  (strata--to-place (+ (or n 1) (or (plist-get strata--shown :at) 0)))
  (strata--tell))

(defun strata-previous-place (&optional n)
  "Show the previous place this turn changed, or N back."
  (interactive "p" strata-list-mode)
  (strata-next-place (- (or n 1))))

;;;; Taking back

(defun strata--take (buffer computed differences what)
  "Make DIFFERENCES, all or a part of COMPUTED, in BUFFER; WHAT says of whom."
  (with-current-buffer buffer
    (when buffer-read-only (user-error "%s is read-only" (buffer-name)))
    (unless (eql (plist-get computed :tick) (buffer-chars-modified-tick))
      (user-error "The text has changed meanwhile")))
  (strata--clear)
  (let ((part (< (length differences) (length (plist-get computed :differences)))))
    (when (and part (null (plist-get computed :author)))
      (user-error "These turns are of several authors: take a part of one at a time"))
    (with-current-buffer buffer
      (strata-apply differences (plist-get computed :takes)
                    (plist-get computed :differences) (plist-get computed :author))
      (strata-document))
    (strata--count :taken)
    (when strata--opened
      (strata--count :taken-seconds (- (float-time) (car strata--opened))))
    (goto-char (point-min))
    (strata-refresh)
    (funcall strata--newest-function)
    ;; After a part, what is left of the turn is the first line: one goes
    ;; on there with the next place.  Else the preview would only confuse.
    (if part (strata--moved)
      (setq strata--shown (list :turns (list (get-text-property (point) 'strata-turn)))))
    (message (cond (part "Took back %s%s; the rest is shown.  u one line below brings it back%s")
                   ((string-prefix-p "Brought" what) "%s%s.  u here takes it back again%s")
                   (t "Took back %s%s.  u here brings it back%s"))
             what
             (if part (format ", %d of %d places" (length differences)
                              (length (plist-get computed :differences)))
               "")
             (if (zerop (or (plist-get computed :kept) 0)) ""
               (format "; %d places stay, you wrote in them too" (plist-get computed :kept))))))

(defun strata--what (turns)
  "TURNS in words."
  (cond
   ((cdr turns) (format "%d turns" (length turns)))
   ((plist-get (strata-turn-who (car turns)) :takes) "Brought back what was taken back")
   (t (format "%d edit%s by %s" (strata-turn-count (car turns))
              (if (= 1 (strata-turn-count (car turns))) "" "s")
              (strata--name (strata-turn-who (car turns)))))))

(defun strata-take-back ()
  "Take back the turn at point, or the marked ones; the rest stays.
On a turn that took something back, this brings it back."
  (interactive nil strata-list-mode)
  (let* ((turns (strata--chosen)) (what (strata--what turns)))
    (if (not strata--everywhere)
        (let ((computed (strata--compute strata--target turns)))
          (unless (plist-get computed :differences)
            (user-error "Nothing of this is left to take back"))
          (strata--take strata--target computed (plist-get computed :differences) what))
      ;; All documents of the turn, open or not.
      (let* ((store (strata--store))
             (docs (delete-dups (cl-loop for turn in turns append (mapcar #'car (strata-turn-parts turn)))))
             (done 0))
        (when (or (null (cdr docs))
                  (y-or-n-p (format "Take back %s in %d documents? " what (length docs))))
          (dolist (doc docs)
            (let* ((file (nth 1 (strata-store-doc store doc)))
                   (buffer (or (cl-loop for buffer being the hash-keys of strata--docs using (hash-values entry)
                                        thereis (and (strata-doc-p entry) (eql doc (strata-doc-id entry)) buffer))
                               (and file (file-exists-p file) (find-file-noselect file)))))
              (when buffer
                (let ((computed (strata--compute buffer turns)))
                  (when (plist-get computed :differences)
                    (strata--take buffer computed (plist-get computed :differences) what)
                    (cl-incf done))))))
          (message "Took back %s in %d documents (not saved yet)" what done))))))

(defun strata-take-back-since ()
  "Take back all this author did in this document from this turn on."
  (interactive nil strata-list-mode)
  (let* ((turn (strata--turn)) (who (strata-turn-who turn)) (key (strata-turn--key who nil)))
    (when (plist-get who :takes) (user-error "Use u on what was taken back"))
    (setq strata--marked
          (cl-remove-if-not (lambda (other)
                              (and (>= (strata-turn-end other) (strata-turn-end turn))
                                   (not (plist-get (strata-turn-who other) :takes))
                                   (equal key (strata-turn--key (strata-turn-who other) nil))))
                            strata--turns))
    (strata-take-back)))

(defun strata--take-some (test)
  "Take back the places for which TEST, called with a difference, holds."
  (strata--moved t)
  (let* ((shown strata--shown) (differences (plist-get shown :differences))
         (chosen (cl-remove-if-not test differences)))
    (unless differences (user-error "Nothing of this is left to take back"))
    ;; Moved text goes back with both ends, else it would be there twice.
    (dolist (difference differences)
      (unless (memq difference chosen)
        (when (cl-some (lambda (other)
                         (or (strata--moved-p (nth 1 difference) (list (nth 2 other)))
                             (strata--moved-p (nth 2 difference) (list (nth 1 other)))
                             (strata--moved-p (nth 1 other) (list (nth 2 difference)))
                             (strata--moved-p (nth 2 other) (list (nth 1 difference)))))
                       chosen)
          (push difference chosen))))
    (strata--take (plist-get shown :buffer) shown
                  (cl-remove-if-not (lambda (difference) (memq difference chosen)) differences)
                  (strata--what (plist-get shown :turns)))))

(defun strata-take-back-place ()
  "Take back only the place shown (n and p choose it)."
  (interactive nil strata-list-mode)
  (strata--moved t)
  (let ((place (nth (or (plist-get strata--shown :at) 0) (plist-get strata--shown :differences))))
    (strata--take-some (lambda (difference) (eq difference place)))))

(defun strata--lines-only-p (difference)
  "Non-nil if DIFFERENCE only brings text back, and no heading first."
  (and (equal (nth 1 difference) "") (not (string-prefix-p "*" (nth 2 difference)))))

(defun strata-take-back-section ()
  "Take back only what is in the section of the place shown.
That is the Org heading, or the function."
  (interactive nil strata-list-mode)
  (strata--moved t)
  (unless (plist-get strata--shown :differences) (user-error "Nothing of this is left to take back"))
  (let* ((place (nth (or (plist-get strata--shown :at) 0) (plist-get strata--shown :differences)))
         (bounds (with-current-buffer (or (plist-get strata--shown :buffer) (user-error "Nothing is shown"))
                   (save-excursion
                     (save-restriction
                       (widen)
                       (goto-char (car place))
                       ;; Lines that come back before a heading belong above it.
                       (when (and (strata--lines-only-p place) (bolp) (not (bobp)))
                         (forward-char -1))
                       (if (derived-mode-p 'org-mode)
                           (progn
                             (end-of-line) ; a change of the heading itself is in its section
                             (cons (save-excursion
                                     (if (re-search-backward "^\\*+ " nil t) (point) (point-min)))
                                   (progn (end-of-line)
                                          (if (re-search-forward "^\\*+ " nil t) (match-beginning 0)
                                            (point-max)))))
                         (or (bounds-of-thing-at-point 'defun)
                             (cons (line-beginning-position) (line-end-position)))))))))
    (strata--take-some
     (lambda (difference)
       (let ((pos (car difference)))
         (or (eq difference place)
             (if (strata--lines-only-p difference) (and (< (car bounds) pos) (<= pos (cdr bounds)))
               (and (<= (car bounds) pos) (< pos (cdr bounds))))))))))

(defun strata--later (turn)
  "The steps of the target after TURN, all authors."
  (let* ((doc (strata-doc-id (strata--document))) (last (cl-reduce #'max (strata--seqs (list turn) doc))))
    (cl-loop for step in (strata-store-steps (strata--store) doc (1+ last))
             when (plist-get step :ins) collect (plist-get step :seq))))

(defvar strata-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "q" #'strata-view-quit)
    (define-key map "r" #'strata-view-restore)
    map)
  "Keys where a text is shown as it was.")

(define-minor-mode strata-view-mode
  "A text as it was; \\<strata-view-mode-map>\\[strata-view-quit] closes it."
  :lighter " as it was"
  (setq header-line-format
        (and strata-view-mode
             (substitute-command-keys
              " \\<strata-view-mode-map>As it was then.  \\[strata-view-restore] make the text like this again  \\[strata-view-quit] close"))))

(defvar-local strata--viewed nil "The buffer whose former text this is.")

(defun strata--view (buffer text time &optional from)
  "Show TEXT, what BUFFER had at TIME in seconds, FROM a backend."
  (let ((mode (buffer-local-value 'major-mode buffer))
        (name (format "*%s as of %s%s*" (buffer-name buffer) (format-time-string "%F %H:%M" time)
                      (if from (format " (%s)" from) ""))))
    (with-current-buffer (get-buffer-create name)
      ;; It is in the record already.
      (let ((inhibit-read-only t) (strata--busy t)) (erase-buffer) (insert text))
      (delay-mode-hooks (funcall mode))
      (setq buffer-read-only t strata--viewed buffer)
      (strata-view-mode)
      (goto-char (point-min))
      (pop-to-buffer (current-buffer) '((display-buffer-use-some-window) (inhibit-same-window . t))))))

(defun strata--make-text (text)
  "Make the current buffer's text TEXT, by changing only what differs."
  (barf-if-buffer-read-only)
  (save-restriction
    (widen)
    (let ((differences (strata-differences (buffer-substring-no-properties 1 (point-max)) text)))
      (unless differences (user-error "The text is like this already"))
      (undo-boundary)
      (with-undo-amalgamate
        (save-excursion
          (pcase-dolist (`(,pos ,del ,ins) (reverse differences))
            (goto-char pos) (insert ins) (delete-region (point) (+ (point) (length del))))))
      (undo-boundary))))

(defun strata-view-restore ()
  "Make the text what is shown here again; that is an edit like any other."
  (interactive nil strata-view-mode)
  (let ((text (buffer-substring-no-properties 1 (point-max))) (name (buffer-name)) (buffer strata--viewed))
    (unless (buffer-live-p buffer) (user-error "Its buffer is gone"))
    (with-current-buffer buffer (strata--make-text text))
    (strata-view-quit)
    (message "%s is like %s again; u in SPC U or undo takes that back" (buffer-name buffer) name)))

(defun strata-list-commit ()
  "Propose commits for all that changed in the project of this document."
  (interactive nil strata-list-mode)
  (let ((target strata--target))
    (strata-quit)
    (with-current-buffer target (call-interactively #'strata-commit))))

(defun strata-versions (&optional all)
  "Look at a former version of this file, as the backends keep them.
They also have what other programs wrote.  With a prefix argument ALL,
write a version of the whole project into a directory you name."
  (interactive "P")
  (let* ((buffer (if (derived-mode-p 'strata-list-mode) strata--target
                   (or (buffer-base-buffer) (current-buffer))))
         (file (buffer-file-name buffer))
         (root (or (strata-backend-root (buffer-local-value 'default-directory buffer))
                   (user-error "This is in no project that is kept")))
         (relative (cond (all nil) (file (file-relative-name (file-truename file) root))
                         (t (user-error "No file here; C-u gives the whole project"))))
         (choices (cl-loop for backend in strata-backends append
                           (cl-loop for (version time note) in (strata-backend-versions backend root relative)
                                    collect (list (format "%s  %s  %s" (format-time-string "%F %a %H:%M:%S" time)
                                                          backend (car (split-string note "\n")))
                                                  backend version time))))
         (choice (assoc (completing-read
                         (format "%s as of: " (or relative (abbreviate-file-name root)))
                         (lambda (string predicate action)
                           (if (eq action 'metadata) '(metadata (display-sort-function . identity))
                             (complete-with-action
                              action (or choices (user-error "No version yet of %s" (or relative root)))
                              string predicate)))
                         nil t)
                        choices)))
    (pcase-let ((`(,_ ,backend ,version ,time) choice))
      (if all
          (let ((target (read-directory-name "Write it into the new directory: " nil nil nil
                                             (format "%s-%s" (file-name-nondirectory (directory-file-name root))
                                                     (format-time-string "%F-%H%M" time)))))
            (when (and (file-exists-p target)
                       (directory-files target nil directory-files-no-dot-files-regexp t))
              (user-error "%s is not empty" target))
            (make-directory target t)
            (strata-backend-fetch backend root version target)
            (dired target))
        (let ((target (make-temp-file "strata" t)))
          (unwind-protect
              (progn
                (strata-backend-fetch backend root version target relative)
                (strata--view buffer (with-temp-buffer
                                       (let ((coding-system-for-read
                                              (buffer-local-value 'buffer-file-coding-system buffer)))
                                         (insert-file-contents (expand-file-name relative target)))
                                       (buffer-string))
                              time backend))
            (delete-directory target t)))))))

(defun strata-view-quit ()
  "Close the text as it was and go back to the list."
  (interactive nil strata-view-mode)
  (quit-window t)
  (when-let* ((window (strata--window)))
    (select-window window)
    (strata-refresh)
    (strata--moved)))

(defun strata-as-it-was ()
  "Show the text as it was after this turn, in a buffer of its own."
  (interactive nil strata-list-mode)
  (when strata--everywhere (user-error "Only in one document (a)"))
  (let* ((turn (strata--turn)) (doc (strata-doc-id (strata--document)))
         (last (cl-reduce #'max (strata--seqs (list turn) doc)))
         (now (with-current-buffer strata--target
                (save-restriction (widen) (buffer-substring-no-properties 1 (point-max)))))
         (steps (strata--edits (strata--store) doc (1+ last) now)))
    (strata--view strata--target (car steps) (/ (strata-turn-end turn) 1000))))

(defun strata-diff ()
  "Show what taking back would change as a diff."
  (interactive nil strata-list-mode)
  (strata--moved t)
  (let* ((shown strata--shown) (buffer (plist-get shown :buffer)))
    (unless (plist-get shown :differences) (user-error "Nothing of this is left to take back"))
    (let ((now (generate-new-buffer " *now*")) (then (generate-new-buffer " *without*")))
      (unwind-protect
          (progn
            (dolist (copy (list now then))
              (with-current-buffer copy
                (insert (with-current-buffer buffer
                          (save-restriction (widen) (buffer-substring-no-properties 1 (point-max)))))))
            (with-current-buffer then
              (pcase-dolist (`(,pos ,del ,ins) (reverse (plist-get shown :differences)))
                (goto-char pos) (delete-region pos (+ pos (length del))) (insert ins)))
            (require 'diff)
            (pop-to-buffer (diff-no-select now then "-u" t (get-buffer-create "*strata diff*"))
                           '((display-buffer-use-some-window) (inhibit-same-window . t))))
        (kill-buffer now) (kill-buffer then)))))

(provide 'strata)
;;; strata.el ends here
