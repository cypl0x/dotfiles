;;; familiar-ask-keys.el --- agent-shell's keys in familiar's prompts -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; What a key does in agent-shell it does in familiar, where familiar has the
;; thing.  In evil's normal state (in insert state and without evil: C-c …):
;;
;;                        the prompt (minibuffer, buffer)  the conversation
;;   g c                  go on writing in a buffer        write the follow-up in one
;;   g v    C-c C-v       which model answers              the same, for the follow-up
;;          C-c C-t       how hard the agent thinks        the same
;;   g m    C-c RET       where the answer goes
;;   g s    C-<tab>       … the next of these
;;   g o    C-c C-o       look at the conversation         to the buffer asked from
;;   g p                  paste; an image as a file        the same
;;   g /    M-r           an earlier prompt
;;   g ?    C-c C-h       the menu before sending          its menu (C-c ?)
;;   g q                                                   what is asked next
;;   g x                                                   stop the answer
;;   g F                                                   go on in a copy
;;   g R                                                   end the agent's process
;;   g r                                                   write a follow-up
;;   g y                                                   copy the session's ID
;;   g j / g k, ] ] / [ [                                  next, previous prompt
;;   Z Z    C-c C-c       send
;;   Z Q    C-c C-k       keep it for later, and leave
;;
;; They are set in each buffer (`evil-local-set-key'): evil's own keys, and
;; those of modes loaded later, would win over a mode's map.  Change
;; `familiar-ask-prompt-keys' and `familiar-ask-conversation-keys'.
;;
;;; Code:

(require 'familiar-ask)

(declare-function evil-local-set-key "ext:evil-core" (state key def))
(declare-function evil-insert-state "ext:evil-states" (&optional arg))
(declare-function evil-paste-after "ext:evil-commands" (count &optional register yank-handler))
(declare-function familiar-agent-session-id "familiar-agent" (session))

(defcustom familiar-ask-prompt-keys
  '(("gv" "C-c C-v" familiar-ask-prompt-model)
    (nil "C-c C-t" familiar-ask-prompt-effort)
    ("gm" "C-c RET" familiar-ask-prompt-place)
    ("gs" "C-<tab>" familiar-ask-prompt-cycle-place)
    ("go" "C-c C-o" familiar-ask-show-conversation)
    ("gp" nil familiar-ask-paste)
    ("g/" "M-r" familiar-ask-pick-history)
    ("g?" "C-c C-h" familiar-ask-prompt-menu))
  "Keys in a prompt: (NORMAL KEY COMMAND).
NORMAL is for evil's normal state, KEY for everywhere; either may be nil."
  :type '(repeat (list (choice (const nil) string) (choice (const nil) string) function))
  :group 'familiar)

(defcustom familiar-ask-conversation-keys
  '(("gc" nil familiar-ask-compose-follow-up)
    ("gv" "C-c C-v" familiar-ask-prompt-model)
    (nil "C-c C-t" familiar-ask-prompt-effort)
    ("go" "C-c C-o" familiar-ask-visit-origin)
    ("gp" nil familiar-ask-paste)
    ("g?" nil familiar-conversation-menu)
    ("gq" nil familiar-ask-queue)
    ("gx" nil familiar-ask-abort)
    ("gF" nil familiar-ask-fork)
    ("gR" nil familiar-ask-end-agent)
    ("gr" nil familiar-ask-write-follow-up)
    ("gy" nil familiar-ask-copy-session-id)
    ("gj" nil familiar-ask-next-prompt)
    ("gk" nil familiar-ask-previous-prompt)
    ("]]" nil familiar-ask-next-prompt)
    ("[[" nil familiar-ask-previous-prompt))
  "Keys in a conversation, as in `familiar-ask-prompt-keys'."
  :type '(repeat (list (choice (const nil) string) (choice (const nil) string) function))
  :group 'familiar)

;;;; What the prompt says about itself

(defun familiar-ask--prompt-start ()
  "Where the prompt being written begins: in a conversation, the follow-up."
  (cond ((minibufferp) (minibuffer-prompt-end))
        (familiar-ask-mode
         (save-excursion
           (goto-char (point-max))
           (unless (re-search-backward "^\\*\\*\\(?: \\|$\\)" nil t)
             (user-error "No prompt to write here"))
           (forward-char 2)
           (if (eolp) (insert " ") (forward-char 1))
           (point)))
        (t (point-min))))

(defun familiar-ask--put-word (word names)
  "Put the modifier WORD in front of the prompt, in place of those in NAMES.
WORD nil: only take them out.  Point stays where it is in the text."
  (save-excursion
    (let ((start (familiar-ask--prompt-start)))
      ;; Narrowed: the prompt's first word is at ^.
      (save-restriction
        (narrow-to-region start (point-max))
        (goto-char start)
        (while (re-search-forward (format "\\(^\\|[ \t]\\)@%s\\(?::[^ \t\n]*\\)?\\(?:[ \t]+\\|$\\)"
                                          (regexp-opt names t))
                                  nil t)
          (replace-match "\\1")
          (goto-char (max start (1- (point))))))
      (when word
        (goto-char start)
        (insert word " "))))
  ;; At the start of an empty prompt: after what was put there.
  (when (looking-at-p (concat (regexp-quote (or word "")) "[ \t]*\\'")) (goto-char (point-max))))

(defun familiar-ask--choose (prompt choices)
  "Ask with PROMPT for one of CHOICES, (NAME . EXPLANATION)s, in their order."
  (let ((enable-recursive-minibuffers t))
    (completing-read
     prompt
     (lambda (string pred action)
       (if (eq action 'metadata)
           `(metadata (display-sort-function . identity) (cycle-sort-function . identity)
                      (annotation-function
                       . ,(lambda (name) (concat "  " (cdr (assoc name choices))))))
         (complete-with-action action choices string pred)))
     nil t)))

(defun familiar-ask-prompt-model ()
  "Pick which model or agent answers the prompt being written (@model:NAME)."
  (interactive)
  (let* ((models (mapcar (lambda (choice)
                           (let ((parts (split-string (car choice) ":")))
                             (cons (cadr parts) (car parts))))
                         (familiar-ask--model-choices)))
         (name (familiar-ask--choose "Answered by: "
                                     (cons '("the default" . "no @model in the prompt")
                                           (seq-uniq models (lambda (a b) (equal (car a) (car b))))))))
    (familiar-ask--put-word (unless (equal name "the default") (concat "@model:" name))
                            ;; A tier would win over it.
                            '("model" "fast" "smart" "deep"))))

(defun familiar-ask-prompt-effort ()
  "Pick how hard the agent thinks about the prompt being written (@effort)."
  (interactive)
  (let ((level (familiar-ask--choose
                "Effort: " (cons '("the default" . "no @effort in the prompt")
                                 (mapcar #'list familiar-ask--efforts)))))
    (familiar-ask--put-word (unless (equal level "the default") (concat "@effort:" level))
                            '("effort"))))

(defconst familiar-ask--places
  '(("the default" . "a conversation in a window")
    ("follow-up" . "goes on in the running conversation")
    ("echo" . "a short answer in the echo area")
    ("inline" . "written into the buffer")
    ("replace" . "written in place of the selection"))
  "Where an answer can go: modifiers, and what each does.")

(defun familiar-ask--put-place (place)
  "Let the answer to the prompt being written go to PLACE."
  (familiar-ask--put-word (unless (equal place "the default") (concat "@" place))
                          (mapcar #'car (cdr familiar-ask--places))))

(defun familiar-ask-prompt-place ()
  "Pick the place for the answer to the prompt being written."
  (interactive)
  (familiar-ask--put-place (familiar-ask--choose "The answer goes to: " familiar-ask--places)))

(defun familiar-ask-prompt-cycle-place ()
  "Let the answer go to the next place: window, follow-up, echo area, buffer.
Not in place of the selection: that you pick (`familiar-ask-prompt-place')."
  (interactive)
  (let* ((text (buffer-substring-no-properties (familiar-ask--prompt-start) (point-max)))
         (cycle '("the default" "follow-up" "echo" "inline"))
         (now (or (seq-find (lambda (place)
                              (string-match-p (format "\\(?:^\\|[ \t]\\)@%s\\(?:[ \t]\\|$\\)" place) text))
                            (cdr cycle))
                  "the default")))
    (familiar-ask--put-place (or (cadr (member now cycle)) (car cycle)))))

(defun familiar-ask-prompt-menu ()
  "Choose how the prompt just written is asked, in a menu, then send it."
  (interactive)
  (save-excursion
    (goto-char (point-max))
    (insert " @transient"))
  (familiar-ask-prompt-send))

;;;; Around the prompt

(defun familiar-ask-prompt-send ()
  "Send the prompt being written, in the minibuffer or in a buffer."
  (interactive)
  (if (minibufferp) (exit-minibuffer) (familiar-ask-edit-send)))

(defun familiar-ask-prompt-keep ()
  "Leave the prompt being written, and keep it for the next one."
  (interactive)
  (if (not (minibufferp)) (familiar-ask-edit-keep)
    (setq familiar-ask--draft
          (familiar-ask--without-token (string-trim (minibuffer-contents-no-properties))
                                       familiar-ask--token))
    (when (string-empty-p familiar-ask--draft) (setq familiar-ask--draft nil))
    (abort-recursive-edit)))

(defun familiar-ask-show-conversation ()
  "Show the running conversation; the prompt stays selected."
  (interactive)
  (let ((buf (or (get-buffer familiar-ask--buffer-name) (user-error "No conversation yet"))))
    (with-selected-window (or (minibuffer-selected-window) (selected-window))
      (display-buffer buf))))

(defun familiar-ask-visit-origin ()
  "Go to the buffer this conversation was asked from last."
  (interactive)
  (let ((buf (plist-get (familiar-ask--origin-now) :buffer)))
    (unless (buffer-live-p buf) (user-error "The buffer asked from is gone"))
    (pop-to-buffer buf)))

(defun familiar-ask--clipboard-image ()
  "The PNG image in the clipboard, as bytes, or nil."
  (let ((data (and (display-graphic-p)
                   (ignore-errors (gui-get-selection 'CLIPBOARD 'image/png)))))
    (and (stringp data)
         (string-prefix-p "\211PNG" (encode-coding-string data 'raw-text t))
         (encode-coding-string data 'raw-text t))))

(defun familiar-ask-paste ()
  "Paste; an image in the clipboard is saved and named with @."
  (interactive)
  (if-let* ((image (familiar-ask--clipboard-image)))
      (let ((file (expand-file-name (format-time-string "images/%Y%m%d-%H%M%S.png")
                                    familiar-ask-directory))
            (coding-system-for-write 'binary))
        (make-directory (file-name-directory file) t)
        (write-region image nil file nil 'silent)
        ;; Normal state: after the character the cursor is on, as p does.
        (when (and (eq (bound-and-true-p evil-state) 'normal) (not (eolp))) (forward-char 1))
        (unless (or (bolp) (= (point) (familiar-ask--prompt-start)) (memq (char-before) '(?\s ?\t ?\n)))
          (insert " "))
        (let ((name (abbreviate-file-name file)))
          (insert (if (string-search " " name) (format "@\"%s\" " name) (format "@%s " name)))))
    (if (and (eq (bound-and-true-p evil-state) 'normal) (fboundp 'evil-paste-after))
        (evil-paste-after 1)
      (yank))))

;;;; In a conversation

(defun familiar-ask-write-follow-up ()
  "Go to the end of this conversation, to write a follow-up."
  (interactive)
  (familiar-ask--prompt-start)
  (goto-char (point-max))
  (when (fboundp 'evil-insert-state) (evil-insert-state)))

(defun familiar-ask-copy-session-id ()
  "Copy the ID of the agent's session behind this conversation."
  (interactive)
  (let ((id (or (and familiar-ask--agent-session (familiar-agent-session-id familiar-ask--agent-session))
                (familiar-ask--agent-property "FAMILIAR_AGENT_SESSION"))))
    (when (member id '(nil "")) (user-error "No agent answered here"))
    (kill-new id)
    (message "Copied: %s" id)))

(defun familiar-ask-compose-follow-up ()
  "Write the follow-up to this conversation in a buffer of its own.
What is typed under the last heading moves there."
  (interactive)
  (let* ((conversation (current-buffer))
         (start (familiar-ask--prompt-start))
         (text (string-trim (buffer-substring-no-properties start (point-max)))))
    (delete-region start (point-max))
    ;; Asked about the same place; nothing is selected any more.
    (setq familiar-ask--origin
          (plist-put (plist-put (plist-put (copy-sequence (familiar-ask--origin-now))
                                           :region nil)
                                :region-text nil)
                     :region-token nil))
    (familiar-ask--open-editor text)
    (setq familiar-ask--edit-conversation conversation)))

;;;; The keys

(defvar-local familiar-ask--evil-keys nil
  "The keys set for evil in this minibuffer: ((STATE . KEY) …).")

(defun familiar-ask--set-evil-key (state key command)
  "Let KEY run COMMAND in evil's STATE, in this buffer."
  (when (fboundp 'evil-local-set-key)
    (evil-local-set-key state key command)
    ;; The next minibuffer is this buffer again, with its keys.
    (when (minibufferp)
      (push (cons state key) familiar-ask--evil-keys)
      (add-hook 'minibuffer-exit-hook #'familiar-ask--unset-evil-keys-h nil t))))

(defun familiar-ask--unset-evil-keys-h ()
  "Take the prompt's keys out of its minibuffer, for the next use of it."
  (pcase-dolist (`(,state . ,key) familiar-ask--evil-keys)
    (evil-local-set-key state key nil))
  (setq familiar-ask--evil-keys nil))

(defun familiar-ask--set-keys (keys map)
  "Set KEYS in this buffer, those for every state in MAP.
KEYS are as in `familiar-ask-prompt-keys'."
  (pcase-dolist (`(,normal ,key ,command) keys)
    (when key (define-key map (kbd key) command))
    (when normal (familiar-ask--set-evil-key 'normal (kbd normal) command))))

(defun familiar-ask-prompt-keys-h ()
  "Set the keys of a prompt, in the minibuffer or in its buffer."
  ;; A map of this buffer's own: the current one is shared, in the edit
  ;; buffer it is Org's.
  (use-local-map (make-composed-keymap (make-sparse-keymap) (current-local-map)))
  (familiar-ask--set-keys familiar-ask-prompt-keys (current-local-map))
  (familiar-ask--set-evil-key 'normal "ZZ" #'familiar-ask-prompt-send)
  (familiar-ask--set-evil-key 'normal "ZQ" #'familiar-ask-prompt-keep)
  (when (minibufferp)
    (define-key (current-local-map) (kbd "C-c C-c") #'familiar-ask-prompt-send)
    (define-key (current-local-map) (kbd "C-c C-k") #'familiar-ask-prompt-keep)
    ;; Evil pastes a register with it in insert state.
    (familiar-ask--set-evil-key 'insert (kbd "C-r") #'familiar-ask-pick-history)
    (familiar-ask--set-evil-key 'normal "gc" #'familiar-ask-edit-prompt)))

(defun familiar-ask-conversation-keys-h ()
  "Set the keys of a conversation."
  (when familiar-ask-mode
    (familiar-ask--set-keys familiar-ask-conversation-keys familiar-ask-mode-map)))

(defun familiar-ask-edit-keys-h ()
  "Set the keys of the buffer a prompt is written in."
  (when familiar-ask-edit-mode (familiar-ask-prompt-keys-h)))

(add-hook 'familiar-ask-prompt-setup-hook #'familiar-ask-prompt-keys-h)
(add-hook 'familiar-ask-edit-mode-hook #'familiar-ask-edit-keys-h)
(add-hook 'familiar-ask-mode-hook #'familiar-ask-conversation-keys-h)
;; Conversations open already.
(dolist (buf (buffer-list))
  (with-current-buffer buf (familiar-ask-conversation-keys-h)))

(provide 'familiar-ask-keys)
;;; familiar-ask-keys.el ends here
