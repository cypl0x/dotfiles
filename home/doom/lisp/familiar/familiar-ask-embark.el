;;; familiar-ask-embark.el --- Embark actions for familiar-ask -*- lexical-binding: t; -*-
;;
;; C-; in a familiar conversation buffer acts on code spans, src blocks,
;; @keywords, and @p:NAME prompt library entries.  In history search
;; (consult-grep), + replays a past prompt.
;;
;;; Code:

(require 'cl-lib)
(defvar embark-target-finders)
(defvar embark-keymap-alist)
(defvar embark-consult-search-map)
(declare-function familiar-ask "familiar-ask" (prompt &optional fresh origin model))
(declare-function familiar-ask-continue "familiar-ask" (prompt &optional origin))
(declare-function familiar-history-replay "familiar-history" ())
(declare-function org-in-src-block-p "org" (&optional inside element))
(declare-function org-babel-get-src-block-info "ob-core" (&optional no-eval datum))


;;;; Group 1: Suggestions in conversation buffer ──────────────────────────────

(defun familiar-ask-embark-target ()
  "Embark target: runnable item at point in a familiar conversation."
  (when (and (derived-mode-p 'org-mode)
             (string-match-p "\\`\\*familiar" (buffer-name)))
    (or
     ;; Inline ~code~ or =verbatim= span
     (save-excursion
       (let ((start (point)))
         (when (and (re-search-backward "[~=]" (line-beginning-position) t)
                    (let ((opener (point)))
                      (forward-char 1)
                      (and (re-search-forward (string (char-after (1- (point))))
                                              (line-end-position) t)
                           (<= opener start (point)))))
           (let* ((beg (1+ (match-beginning 0)))
                  (end (1- (point)))
                  (text (buffer-substring-no-properties
                         (save-excursion (goto-char (match-beginning 0))
                                         (forward-char 1) (point))
                         (1- (point)))))
             (cond
              ((and (intern-soft text) (commandp (intern-soft text)))
               `(familiar-command ,text ,beg . ,end))
              ((condition-case nil (key-valid-p text) (error nil))
               `(familiar-keys ,text ,beg . ,end))
              (t `(familiar-elisp ,text ,beg . ,end)))))))
     ;; Src block
     (when (org-in-src-block-p)
       (let* ((info (ignore-errors (org-babel-get-src-block-info t)))
              (lang (car info))
              (body (and info (string-trim (nth 1 info)))))
         (when body
           (cond
            ((member lang '("sh" "bash" "shell" "zsh"))
             `(familiar-shell ,body))
            ((member lang '("elisp" "emacs-lisp"))
             `(familiar-elisp ,body)))))))))

;; Actions
(defun familiar-embark-run-command (cmd)
  "Execute CMD as an interactive command."
  (interactive "s")
  (call-interactively (intern cmd)))

(defun familiar-embark-eval-elisp (code)
  "Evaluate CODE as Emacs Lisp."
  (interactive "s")
  (eval (read code) t))

(defun familiar-embark-run-shell (cmd)
  "Run CMD in a compilation buffer."
  (interactive "s")
  (compile cmd))

(defun familiar-embark-follow-up (thing)
  "Ask a follow-up about THING."
  (interactive "s")
  (familiar-ask-continue (format "Tell me more about %s" thing)))

(defun familiar-embark-describe (name)
  "Describe NAME with helpful or describe-function."
  (interactive "s")
  (let ((sym (intern-soft name)))
    (cond ((and sym (fboundp 'helpful-symbol)) (helpful-symbol sym))
          ((and sym (fboundp sym)) (describe-function sym))
          ((and sym (boundp sym)) (describe-variable sym))
          (t (message "Unknown symbol: %s" name)))))

;; Keymaps
(defvar-keymap familiar-embark-command-map
  :doc "Actions on a command in a familiar answer."
  "RET" #'familiar-embark-run-command
  "d"   #'familiar-embark-describe
  "+"   #'familiar-embark-follow-up
  "w"   #'kill-new)

(defvar-keymap familiar-embark-keys-map
  :doc "Actions on a key sequence in a familiar answer."
  "RET" #'familiar-embark-run-command
  "d"   #'describe-key
  "+"   #'familiar-embark-follow-up
  "w"   #'kill-new)

(defvar-keymap familiar-embark-elisp-map
  :doc "Actions on an elisp snippet in a familiar answer."
  "RET" #'familiar-embark-eval-elisp
  "+"   #'familiar-embark-follow-up
  "w"   #'kill-new)

(defvar-keymap familiar-embark-shell-map
  :doc "Actions on a shell command in a familiar answer."
  "RET" #'familiar-embark-run-shell
  "+"   #'familiar-embark-follow-up
  "w"   #'kill-new)


;;;; Group 2: @keywords in the prompt ──────────────────────────────────────────

(defun familiar-ask-embark-keyword-target ()
  "Embark target: @keyword at point in a familiar prompt."
  (when (minibufferp)
    (save-excursion
      (let ((pos (point)))
        (when (and (re-search-backward "@\\([[:alnum:]_:-]+\\)" (line-beginning-position) t)
                   (<= (match-beginning 0) pos (match-end 0)))
          `(familiar-keyword ,(match-string-no-properties 0)
                              ,(match-beginning 0) . ,(match-end 0)))))))

(defun familiar-embark-keyword-remove (kw)
  "Remove KW from the minibuffer."
  (interactive "s")
  (when (minibufferp)
    (save-excursion
      (goto-char (minibuffer-prompt-end))
      (when (search-forward kw nil t)
        (replace-match "")
        ;; Clean up extra spaces
        (when (looking-at "\\s-+") (replace-match " "))))))

(defun familiar-embark-keyword-describe (kw)
  "Explain what KW does."
  (interactive "s")
  (message "%s"
           (pcase (replace-regexp-in-string ":.*" "" kw)
             ("@follow-up" "Continue the conversation (re-send context, cache-friendly)")
             ("@echo"      "Show the answer in the echo area, not a buffer")
             ("@fast"      "Use the fast/cheap model (Haiku)")
             ("@smart"     "Use the smart model (Sonnet)")
             ("@deep"      "Use the deep model (Opus)")
             ("@model"     "Use a specific model (e.g. @model:claude-opus-4-6)")
             ("@inline"    "Insert the answer at point in the current buffer")
             ("@p"         "Use a prompt from the prompt library")
             (_ (format "Unknown keyword: %s" kw)))))

(defvar-keymap familiar-embark-keyword-map
  :doc "Actions on @keyword in a familiar prompt."
  "RET" #'familiar-embark-keyword-describe
  "d"   #'familiar-embark-keyword-describe
  "k"   #'familiar-embark-keyword-remove
  "w"   #'kill-new)


;;;; Group 3: History replay augmentation ──────────────────────────────────────

(defun familiar-embark-history-replay (cand)
  "Replay the prompt of history turn CAND."
  (interactive "s")
  (when-let* ((loc (get-text-property 0 'consult-location cand))
              (marker (car loc)))
    (with-current-buffer (marker-buffer marker)
      (save-excursion
        (goto-char marker)
        (familiar-history-replay)))))


;;;; Group 4: Earlier conversations (`familiar-ask-sessions') ──────────────────

(declare-function familiar-ask-open-conversation "familiar-ask" (candidate))
(declare-function familiar-ask-delete-conversation "familiar-ask" (candidate))
(declare-function familiar-ask-end-conversation-agent "familiar-ask" (candidate))
(declare-function familiar-ask-copy-conversation-file "familiar-ask" (candidate))

(defvar-keymap familiar-embark-conversation-map
  :doc "Actions on an earlier conversation."
  "RET" #'familiar-ask-open-conversation
  "o"   #'familiar-ask-open-conversation
  "d"   #'familiar-ask-delete-conversation
  "k"   #'familiar-ask-end-conversation-agent
  "w"   #'familiar-ask-copy-conversation-file)


;;;; Registration ──────────────────────────────────────────────────────────────

(with-eval-after-load 'embark
  (add-to-list 'embark-target-finders #'familiar-ask-embark-target)
  (add-to-list 'embark-target-finders #'familiar-ask-embark-keyword-target)
  (setf (alist-get 'familiar-command embark-keymap-alist) 'familiar-embark-command-map)
  (setf (alist-get 'familiar-keys    embark-keymap-alist) 'familiar-embark-keys-map)
  (setf (alist-get 'familiar-elisp   embark-keymap-alist) 'familiar-embark-elisp-map)
  (setf (alist-get 'familiar-shell   embark-keymap-alist) 'familiar-embark-shell-map)
  (setf (alist-get 'familiar-keyword embark-keymap-alist) 'familiar-embark-keyword-map)
  (setf (alist-get 'familiar-conversation embark-keymap-alist)
        'familiar-embark-conversation-map)
  ;; History replay: add to consult-grep map
  (with-eval-after-load 'embark-consult
    (when (boundp 'embark-consult-search-map)
      (define-key embark-consult-search-map "+" #'familiar-embark-history-replay))))

(provide 'familiar-ask-embark)
;;; familiar-ask-embark.el ends here
