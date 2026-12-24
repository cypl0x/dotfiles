;;; lisp/+agent-rate.el --- agent-shell: the prompt rated while you write it -*- lexical-binding: t; -*-
;;
;; What M-ß does for its prompts (familiar-rate.el), for the prompt box
;; and the compose buffer of agent-shell: pause while writing and a fast
;; model scores the prompt, ☆☆☆☆☆ to ★★★★★, with a tip of a few words, shown
;; under the text.  When it would write the prompt differently, the first
;; lines of that follow, and
;;
;;   C-c C-r    takes the rewrite (undo brings yours back)
;;   C-c C-v    shows yours and the rewrite side by side, in full
;;
;; The rater is the model familiar uses for its `rate' task, over the API,
;; not a second agent session: a session takes seconds to start and has
;; the whole project to read, a rating has to be there before you send.
;; It sees the prompt and the name of the session, nothing of the
;; conversation; so it is told that a short answer to a question it cannot
;; see is a good prompt.  `+agent-rate-live' nil turns it off.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(declare-function familiar-request "familiar" (prompt &rest args))
(declare-function agent-shell-viewport--shell-buffer "ext:agent-shell-viewport")

(defvar +agent-rate-live t
  "Non-nil: a prompt written for agent-shell is rated as you pause.")

(defvar +agent-rate-delay 2.0
  "Seconds of pause in the prompt before it is rated.")

(defvar +agent-rate-min-length 20
  "Prompts shorter than this many characters aren't rated.")

(defvar +agent-rate-request-function #'+agent-rate--request
  "Called with the prompt, the session's name and a callback, which gets
the model's answer as a string (or nil).")

(defconst +agent-rate-system
  "The prompt is written to a coding agent (Claude Code) that works in a \
project with a shell, file and search tools and can look everything up \
itself: never suggest pasting files, paths it can find, or context it can \
read.  It may be one message in a running conversation you do not see: a \
short answer, a choice (\"A and B\", \"yes, go on\") or a correction that \
refers to what came before is a good prompt, score it 5 with no tip.  \
You rate the prompt before it is sent.  Reply with JSON only:
{\"score\": 0-5,
 \"tip\": \"at most 12 words that would make it clearer; empty if it is fine\",
 \"better\": \"the prompt rewritten, in its language and voice, saying the \
same and nothing new, only if that is clearly better; else empty\"}
What makes a prompt for an agent good: the goal and why, what done looks \
like and how to check it, what must not be touched, one task or an ordered \
list, no hedging on what is an instruction.  Judge what is written; do \
not invent requirements, names or facts in the rewrite."
  "System prompt of the rating.")

(defvar-local +agent-rate--timer nil)
(defvar-local +agent-rate--overlay nil)
(defvar-local +agent-rate--asked nil "Prompt text last sent for rating.")
(defvar-local +agent-rate--better nil "The rewrite offered for the prompt as it is now.")

(defun +agent-rate--request (text session callback)
  (familiar-request (format "Session: %s\n\nPrompt:\n%s" session text)
                    :task 'rate :system +agent-rate-system :silent t
                    :callback (lambda (response _info) (funcall callback response))))

(defun +agent-rate--json (text)
  "TEXT, a model's JSON answer (maybe fenced), parsed to a plist, or nil."
  (when (stringp text)
    (ignore-errors
      (json-parse-string (string-trim (replace-regexp-in-string "\\`[^{]*\\|[^}]*\\'" "" text))
                         :object-type 'plist :array-type 'list))))

(defun +agent-rate--stars (score)
  (let ((n (max 0 (min 5 (if (numberp score) (round score) 0)))))
    (concat (make-string n ?★) (make-string (- 5 n) ?☆))))

(defun +agent-rate--text ()
  "The prompt being written here."
  (string-trim (buffer-substring-no-properties (point-min) (point-max))))

(defun +agent-rate--line (answer text)
  "What to show under the prompt TEXT for ANSWER, a plist; sets the rewrite."
  (let* ((tip (string-trim (or (plist-get answer :tip) "")))
         (better (string-trim (or (plist-get answer :better) "")))
         (better (and (not (string-empty-p better)) (not (equal better text)) better)))
    (setq +agent-rate--better better)
    (concat (+agent-rate--stars (plist-get answer :score))
            (if (string-empty-p tip) "" (concat " " tip))
            (when better
              (let* ((lines (split-string better "\n"))
                     ;; The box is a few lines high: a glimpse, C-c C-v has it all.
                     (shown (mapcar (lambda (line) (truncate-string-to-width line 150 nil nil t))
                                    (seq-take lines 2))))
                (concat "\n↳ " (string-join shown "\n  ")
                        (if (> (length lines) 2) " …" "")
                        "\n  C-c C-r takes it · C-c C-v compares"))))))

(defun +agent-rate--show (string)
  "Show STRING under the prompt (nil: nothing)."
  (unless (overlayp +agent-rate--overlay)
    (setq +agent-rate--overlay (make-overlay (point-max) (point-max) nil t nil)))
  (move-overlay +agent-rate--overlay (point-max) (point-max))
  (overlay-put +agent-rate--overlay 'after-string
               (and string
                    (let ((s (concat "\n" (propertize string 'face 'shadow))))
                      ;; The cursor stays before it, at the end of the prompt.
                      (put-text-property 0 1 'cursor t s)
                      s))))

(defun +agent-rate--session ()
  (let ((shell (and (fboundp 'agent-shell-viewport--shell-buffer)
                    (ignore-errors (agent-shell-viewport--shell-buffer)))))
    (buffer-name (if (buffer-live-p shell) shell (current-buffer)))))

(defun +agent-rate--run (buffer)
  "Rate the prompt in BUFFER, unless it was rated as it is or is too short."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (let ((text (+agent-rate--text)))
        (when (and +agent-rate-live
                   (>= (length text) +agent-rate-min-length)
                   (not (equal text +agent-rate--asked)))
          (setq +agent-rate--asked text)
          (funcall +agent-rate-request-function text (+agent-rate--session)
                   (lambda (response)
                     (when-let* ((answer (+agent-rate--json response))
                                 ((buffer-live-p buffer)))
                       (with-current-buffer buffer
                         ;; Only for the text rated: typing on made it stale.
                         (when (equal (+agent-rate--text) text)
                           (+agent-rate--show (+agent-rate--line answer text))))))))))))

(defun +agent-rate--changed (&rest _)
  "The prompt changed: clear the rating, rate again after a pause."
  (when (timerp +agent-rate--timer) (cancel-timer +agent-rate--timer))
  (setq +agent-rate--better nil)
  (+agent-rate--show nil)
  (when +agent-rate-live
    (setq +agent-rate--timer
          (run-with-idle-timer +agent-rate-delay nil #'+agent-rate--run (current-buffer)))))

(defun +agent-rate--cleanup-h ()
  (when (timerp +agent-rate--timer) (cancel-timer +agent-rate--timer)))

(defun +agent/rate-take ()
  "Replace the prompt by the rewrite offered under it."
  (interactive)
  (let ((better (or +agent-rate--better (user-error "No rewrite offered for this prompt"))))
    ;; Rated as it stands, so it isn't sent to be rated again right away.
    (setq +agent-rate--asked better)
    (let ((inhibit-modification-hooks nil))
      (delete-region (point-min) (point-max))
      (insert better))
    (message "The rewrite; undo brings yours back")))

(defun +agent/rate-compare ()
  "Show the prompt and the rewrite offered for it, in full."
  (interactive)
  (let ((mine (+agent-rate--text))
        (better (or +agent-rate--better (user-error "No rewrite offered for this prompt"))))
    (with-current-buffer (get-buffer-create "*prompt rewrite*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize "Yours\n" 'face 'bold) mine "\n\n"
                (propertize "Rewrite\n" 'face 'bold) better "\n"))
      (special-mode)
      (setq-local truncate-lines nil)
      (visual-line-mode 1)
      (display-buffer (current-buffer)))))

(defvar-keymap +agent-rate-mode-map
  "C-c C-r" #'+agent/rate-take
  "C-c C-v" #'+agent/rate-compare)

(define-minor-mode +agent-rate-mode
  "Rate the prompt written in this buffer as you pause."
  :lighter nil
  (if +agent-rate-mode
      (progn
        (add-hook 'after-change-functions #'+agent-rate--changed nil t)
        (add-hook 'kill-buffer-hook #'+agent-rate--cleanup-h nil t))
    (remove-hook 'after-change-functions #'+agent-rate--changed t)
    (remove-hook 'kill-buffer-hook #'+agent-rate--cleanup-h t)
    (+agent-rate--cleanup-h)
    (when (overlayp +agent-rate--overlay) (delete-overlay +agent-rate--overlay))
    (setq +agent-rate--overlay nil +agent-rate--better nil +agent-rate--asked nil)))

(defun +agent-rate-setup-h ()
  "Rate the prompt written in this compose buffer (`+agent-rate-live')."
  (when +agent-rate-live (+agent-rate-mode 1)))

(add-hook 'agent-shell-viewport-edit-mode-hook #'+agent-rate-setup-h)

(provide '+agent-rate)
;;; +agent-rate.el ends here
