;;; familiar-complete.el --- AI completions at point, explained -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; `familiar-complete' (C-S-SPC in the author's config) asks the fast model
;; what could go at point: completions of the word being typed, or what
;; comes next (a line, a block), ranked by what fits the text around it.
;; They show in the completion popup (corfu, or *Completions*) in that
;; order, each with a line on why it fits, in the popup's documentation
;; window (corfu-popupinfo), like an IDE explains its suggestions.
;;
;; The answer is read as it is written: the popup opens with the first
;; completion and the others join it as they arrive, so the best one is
;; there about as fast as the model's first line.  Typing on meanwhile
;; narrows what is shown; the ones still coming join what matches.
;;
;; Nothing is sent until you ask; what comes after you moved away, or took
;; a completion, is dropped.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'familiar)

(declare-function corfu--exhibit "ext:corfu" ())
(declare-function corfu--goto "ext:corfu" (index))
(defvar corfu--input)
(defvar corfu--index)

(defcustom familiar-complete-count 8
  "How many completions to ask for."
  :type 'natnum :group 'familiar)

(defcustom familiar-complete-excerpt 3000
  "Characters before point sent along (half as many after it)."
  :type 'natnum :group 'familiar)

(defconst familiar-complete--system
  "You complete text in an Emacs buffer at the cursor, marked ⟦here⟧ in the \
excerpt.  Offer what the writer most likely means to put there: the rest of \
the word being typed, or what comes next (a word, a line, a short block).  \
In code: valid for that language, using the names in the excerpt.  In \
prose: the same language and tone.  Reply with one JSON object per line and \
nothing else (no code fence), the best completion first: {\"text\": \"the \
text, starting with the word being typed (given as `typed`) if any\", \
\"why\": \"one short line on why it fits\"}.  A line break inside a text is \
written \\n: every object stays on one line."
  "System prompt of `familiar-complete'.")

(defun familiar-complete--bounds ()
  "Start and end of the word being typed at point (empty at a space)."
  (let ((beg (save-excursion (skip-syntax-backward "w_") (point))))
    (cons beg (point))))

(defun familiar-complete--request (beg)
  "What `familiar-complete' sends.
An excerpt marked at point, the word typed from BEG, the mode."
  (let ((from (max (point-min) (- (point) familiar-complete-excerpt)))
        (to (min (point-max) (+ (point) (/ familiar-complete-excerpt 2)))))
    (format "Buffer %s (%s).  typed: %S.  Up to %d completions.\n\n%s⟦here⟧%s"
            (buffer-name) major-mode (buffer-substring-no-properties beg (point))
            familiar-complete-count
            (buffer-substring-no-properties from (point))
            (buffer-substring-no-properties (point) to))))

;;;; The reply, as it arrives

(defun familiar-complete--candidate (object typed)
  "OBJECT (a plist with :text and :why) as a candidate continuing TYPED.
nil when it doesn't continue it, or only repeats it.  Its explanation is
the text property `familiar-why'."
  (let ((text (plist-get object :text))
        (case-fold-search t))
    (when (and (stringp text) (not (string-empty-p text))
               (string-prefix-p typed text t)
               (not (string= typed text)))
      (propertize text 'familiar-why (or (plist-get object :why) "")))))

(defun familiar-complete--candidates (answer typed)
  "ANSWER's completions that continue TYPED, best first.
ANSWER is a whole reply given as one object: {\"completions\": […]}."
  (delete-dups
   (seq-keep (lambda (c) (familiar-complete--candidate c typed))
             (plist-get answer :completions))))

(defun familiar-complete--parse (text)
  "TEXT as JSON, a plist, or nil when it isn't JSON."
  (ignore-errors (json-parse-string text :object-type 'plist :array-type 'list)))

;; A completion being fetched: what was asked where, and what came so far.
(cl-defstruct (familiar-complete--state (:constructor familiar-complete--state-make)
                                        (:copier nil))
  buffer beg point tick typed
  candidates                            ; best first
  pending                               ; the reply's last, unfinished line
  reply                                 ; all of it (for one not in lines)
  shown                                 ; the popup was opened
  dropped                               ; you moved on: the rest is ignored
  timer)                                ; a display is due

(defun familiar-complete--take (state chunk)
  "Add what CHUNK of the reply completes to STATE.
The reply is one JSON object a line; a line is taken once it is whole.
Non-nil if that gave a candidate not there before."
  (let* ((text (concat (familiar-complete--state-pending state) chunk))
         (lines (split-string text "\n"))
         (typed (familiar-complete--state-typed state))
         new)
    (setf (familiar-complete--state-reply state)
          (concat (familiar-complete--state-reply state) chunk)
          (familiar-complete--state-pending state) (car (last lines)))
    (dolist (line (butlast lines))
      (when-let* ((object (and (string-match-p "\\`[ \t]*{" line)
                               (familiar-complete--parse (string-trim line))))
                  (candidate (familiar-complete--candidate object typed))
                  ((not (member candidate (familiar-complete--state-candidates state)))))
        (setf (familiar-complete--state-candidates state)
              (append (familiar-complete--state-candidates state) (list candidate)))
        (setq new t)))
    new))

(defun familiar-complete--finish (state)
  "The reply to STATE is complete: take its last line.
A reply that came as one object ({\"completions\": […]}), in a code fence
or not, is read as that.  Non-nil if this gave candidates not there before."
  (let ((new (familiar-complete--take state "\n")))
    (unless (familiar-complete--state-candidates state)
      (when-let* ((reply (familiar-complete--state-reply state))
                  (answer (familiar-complete--parse
                           (replace-regexp-in-string "\\`[^{]*\\|[^}]*\\'" "" reply)))
                  (candidates (familiar-complete--candidates
                               answer (familiar-complete--state-typed state))))
        (setf (familiar-complete--state-candidates state) candidates)
        (setq new t)))
    new))

;;;; The popup

(defun familiar-complete--capf (state)
  "A completion function offering STATE's candidates, as given.
The table reads them when asked: the ones that arrive later are in it."
  (lambda ()
    (list (familiar-complete--state-beg state) (point)
          (lambda (str pred action)
            (if (eq action 'metadata)
                '(metadata (category . familiar-completion)
                           (display-sort-function . identity)
                           (cycle-sort-function . identity))
              (complete-with-action action (familiar-complete--state-candidates state)
                                    str pred)))
          :annotation-function
          (lambda (c) (when (string-search "\n" c) "  ⏎ more lines"))
          :company-doc-buffer
          (lambda (c)
            (let ((c (or (car (member c (familiar-complete--state-candidates state))) c)))
              (with-current-buffer (get-buffer-create " *familiar-complete*")
                (erase-buffer)
                (insert (or (get-text-property 0 'familiar-why c) "") "\n\n" c)
                (current-buffer))))
          :exclusive t)))

;; Opening the popup with the usual styles inserted the candidates' common
;; prefix ("with-current-buffer"), which matched the first one exactly, so
;; it was taken and the rest (a two-line block among them) were gone.  This
;; style shows them as given; typing on filters with your usual styles.
(defun familiar-complete--try (string _table _pred point)
  "Leave STRING and POINT as they are."
  (cons string point))

(defun familiar-complete--all (_string table pred _point)
  "Every completion in TABLE that PRED accepts, as given."
  (when-let* ((all (all-completions "" table pred)))
    (nconc all 0)))

(add-to-list 'completion-styles-alist
             '(familiar-as-given familiar-complete--try familiar-complete--all
               "Candidates as given: no prefix inserted, none filtered out."))

(defun familiar-complete--active-p (state)
  "Non-nil while the popup opened for STATE is still the one open."
  (and (bound-and-true-p completion-in-region-mode)
       (eq (current-buffer) (familiar-complete--state-buffer state))
       (when-let* ((start (car completion-in-region--data)))
         (= start (familiar-complete--state-beg state)))))

(defun familiar-complete--open (state)
  "Open the popup on STATE's candidates (or list them again)."
  (let ((completion-at-point-functions (list (familiar-complete--capf state)))
        (completion-styles '(familiar-as-given))
        (completion-category-overrides nil))
    (completion-at-point)))

(defun familiar-complete--show (state)
  "Show STATE's candidates: open the popup, or add to the one open.
Not if you typed or moved before the first came, or left the popup since."
  (setf (familiar-complete--state-timer state) nil)
  (let ((buf (familiar-complete--state-buffer state)))
    (cond
     ((familiar-complete--state-dropped state))
     ((not (and (buffer-live-p buf) (eq (current-buffer) buf)))
      (setf (familiar-complete--state-dropped state) t))
     ((not (familiar-complete--state-shown state))
      (if (not (and (= (point) (familiar-complete--state-point state))
                    (= (buffer-chars-modified-tick) (familiar-complete--state-tick state))))
          (setf (familiar-complete--state-dropped state) t)
        (message nil)
        (setf (familiar-complete--state-shown state) t)
        (familiar-complete--open state)
        ;; corfu draws from post-command-hook; there was no command (a
        ;; timer), so draw now.
        (when (and (bound-and-true-p completion-in-region-mode)
                   (fboundp 'corfu--exhibit))
          (corfu--exhibit)
          ;; They're ranked: the best is selected, and its reason shows in
          ;; the documentation window at once.
          (when (fboundp 'corfu--goto) (corfu--goto 0) (corfu--exhibit)))))
     ((not (familiar-complete--active-p state))
      ;; Taken, or left: what still comes is for nobody.
      (setf (familiar-complete--state-dropped state) t))
     ((and (fboundp 'corfu--exhibit) (boundp 'corfu--input))
      ;; corfu keeps what it computed for the input: have it ask again, and
      ;; stay on the candidate you were on.
      (let ((index (max 0 corfu--index)))
        (setq corfu--input nil)
        (corfu--exhibit)
        (when (bound-and-true-p completion-in-region-mode)
          (corfu--goto index)
          (corfu--exhibit))))
     (t
      ;; *Completions*: listed again, with the new ones.
      (familiar-complete--open state)))))

(defun familiar-complete--show-soon (state)
  "Show STATE's candidates from the command loop (not a process filter).
Several that arrive together are shown together."
  (unless (or (familiar-complete--state-timer state)
              (familiar-complete--state-dropped state))
    (setf (familiar-complete--state-timer state)
          (run-at-time 0 nil #'familiar-complete--show state))))

;;;; Taking part of a completion

(defvar corfu--candidates)

(defun familiar-complete--selected ()
  "Return the candidate selected in the open popup with its start, or nil.
A cons (CANDIDATE . START).  For any completion corfu shows, not only
familiar's."
  (when (and (bound-and-true-p completion-in-region-mode)
             (boundp 'corfu--candidates) (boundp 'corfu--index)
             (car completion-in-region--data))
    (when-let* ((candidate (nth (max 0 corfu--index) corfu--candidates)))
      (cons (substring-no-properties candidate)
            ;; A position (corfu) or a marker (`completion-in-region').
            (let ((start (car completion-in-region--data)))
              (if (markerp start) (marker-position start) start))))))

(defun familiar-complete--take-part (regexp what)
  "Insert the selected completion up to the end of the next match of REGEXP.
WHAT says what that is, for the message when there is nothing to take.  The
popup stays open on what is left of it."
  (pcase-let ((`(,candidate . ,start) (or (familiar-complete--selected)
                                          (user-error "No completion is offered"))))
    (let* ((typed (buffer-substring-no-properties start (point)))
           (rest (and (string-prefix-p typed candidate t)
                      (substring candidate (length typed)))))
      (cond
       ((or (null rest) (string-empty-p rest))
        (user-error "No %s left to take" what))
       ((string-match regexp rest)
        ;; As the candidate writes what was typed too (its capitals).
        (delete-region start (point))
        (insert (substring candidate 0 (+ (length typed) (match-end 0)))))
       (t (user-error "No %s left to take" what))))))

;;;###autoload
(defun familiar-complete-accept-word ()
  "Take the next word of the selected completion; the popup stays open.
For a completion of several words or lines of which the beginning is right."
  (interactive)
  (familiar-complete--take-part "\\`[ \t\n]*[^ \t\n]+" "word"))

;;;###autoload
(defun familiar-complete-accept-line ()
  "Take the selected completion up to the end of its line; the popup stays open."
  (interactive)
  (familiar-complete--take-part "\\`\n?[^\n]+" "line"))

;;;###autoload
(defun familiar-complete ()
  "Completions at point from the fast model, ranked, each explained.
The popup opens with the first; the others join it as they arrive."
  (interactive)
  (pcase-let* ((`(,beg . ,end) (familiar-complete--bounds))
               (state (familiar-complete--state-make
                       :buffer (current-buffer) :beg (copy-marker beg)
                       :point (point) :tick (buffer-chars-modified-tick)
                       :typed (buffer-substring-no-properties beg end))))
    (message "✦ Completing…")
    (familiar-request
     (familiar-complete--request beg)
     :task 'complete :system familiar-complete--system :silent t :stream t
     :callback
     (lambda (response _info)
       (cond
        ((familiar-complete--state-dropped state))
        ((stringp response)
         (when (familiar-complete--take state response)
           (familiar-complete--show-soon state)))
        ((eq response t)
         (cond ((familiar-complete--finish state)
                (familiar-complete--show-soon state))
               ((not (familiar-complete--state-candidates state))
                (message "✦ No completion")))))))))

(provide 'familiar-complete)
;;; familiar-complete.el ends here
