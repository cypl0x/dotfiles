;;; familiar-magit.el --- familiar in Magit's menus -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; M-x familiar-magit-mode puts familiar where the work on a commit happens:
;;
;;   c g     (magit-commit)  commit; familiar writes the message.  The commit
;;           buffer opens at once, as for a plain commit, and the message
;;           arrives in it: nothing waits, and you edit it as any other.
;;   c G     the same as you say, in a menu of its own: why the change was
;;           made (what a diff can't show), how the message is to be written
;;           ("with a Co-Authored-By trailer", "a long body"), and whether
;;           thoroughly: then a model one tier higher is shown recent
;;           messages whole and looks into earlier commits and the files
;;           itself before it writes.  `familiar-commit-instructions' holds
;;           what you would say every time.
;;   d x     (magit-diff)  explain the commit at point, the diff shown, or
;;           what is staged
;;   d v     review what is staged (or the unstaged changes)
;;   M-g, M-r   in a commit message buffer: write the message; the menu
;;
;; Who writes: `familiar-via' for the tasks `commit', `explain', `review' —
;; with `familiar-request-via' (or `familiar-task-via') set to `agent', the
;; coding agent on your subscription.
;;
;; Magit is not required: without it only the two keys in commit message
;; buffers are bound (git-commit).
;;
;;; Code:

(require 'familiar)
(require 'transient)

(defvar git-commit-mode-map)
(defvar git-commit-setup-hook)
(declare-function magit-commit-arguments "ext:magit-commit" ())
(declare-function magit-commit-create "ext:magit-commit" (&optional args))
(declare-function magit-commit-at-point "ext:magit-git" ())
(declare-function magit-toplevel "ext:magit-git" (&optional directory))

(defgroup familiar-magit nil
  "Familiar in Magit's menus."
  :group 'familiar
  :prefix "familiar-magit-")

(defcustom familiar-magit-commit-keys '("M-g" . "M-r")
  "Keys in commit message buffers: (WRITE . WRITE-AS-YOU-SAY).
The second opens `familiar-magit-commit-menu': why, how, how thoroughly.
nil: none.  Takes effect when `familiar-magit-mode' is turned on."
  :type '(choice (const :tag "None" nil) (cons string string)))

(defcustom familiar-magit-explain-max-chars 60000
  "A diff longer than this is cut before it is explained."
  :type 'integer)

(defconst familiar-magit--explain-system
  "You explain a git diff to the developer who will maintain the code: what \
changes, in the order that makes it understandable (not file order); why, as \
far as the diff or its message shows it; what could break. Name files and \
functions. You see only the diff: don't guess at code you weren't shown. \
Concise Markdown, no preamble."
  "System prompt of `familiar-magit-explain'.")

;;;; Commit

(defvar familiar-magit-wait 300
  "Seconds a commit buffer may take to open and still get its message.
Time for the hooks git runs first; after that the request is forgotten.")

(defun familiar-magit--commit (args rationale &optional instructions thorough escalate)
  "Commit with ARGS; the message is written into the buffer that opens.
RATIONALE, if any, is why the change was made; INSTRUCTIONS, THOROUGH and
ESCALATE as for `familiar-commit-message'."
  ;; With --all nothing need be staged: the message is about all of it.
  (let* ((all (seq-some (lambda (a) (member a '("--all" "-a"))) args))
         (dir default-directory)
         (asked (float-time))
         write)
    (setq write
          (lambda ()
            (remove-hook 'git-commit-setup-hook write)
            ;; Another commit's buffer (a rebase's, a second repository's)
            ;; isn't the one asked for.  Nor is one that opens long after:
            ;; `magit-commit-create' can return without a buffer and
            ;; without an error ("Commit all?" answered no, a pre-commit
            ;; hook failing), and the next plain commit then got a message
            ;; nobody had asked for, billed.
            (when (and (< (- (float-time) asked) familiar-magit-wait)
                       (file-equal-p (or (magit-toplevel) default-directory)
                                     (or (magit-toplevel dir) dir)))
              (let ((familiar-commit-diff-args (if all '("HEAD") '("--cached"))))
                (condition-case err
                    (familiar-commit-message escalate rationale instructions thorough)
                  (user-error (message "familiar: %s" (error-message-string err))))))))
    (add-hook 'git-commit-setup-hook write 90)
    (condition-case err
        (magit-commit-create args)
      ;; Aborted before a buffer opened (nothing to commit, C-g).
      ((error quit)
       (remove-hook 'git-commit-setup-hook write)
       (signal (car err) (cdr err))))))

;;;###autoload
(defun familiar-magit-commit (&optional args)
  "Commit with ARGS (the menu's); familiar writes the message."
  (interactive (list (magit-commit-arguments)))
  (familiar-magit--commit args nil))

;;;###autoload
(defun familiar-magit-commit-with-rationale (rationale &optional args)
  "Commit with ARGS; familiar writes the message, knowing RATIONALE (why)."
  (interactive (list (read-string "Why this change: ") (magit-commit-arguments)))
  (familiar-magit--commit args (unless (string-blank-p rationale) rationale)))

;;;###autoload
(defun familiar-commit-message-with-rationale (rationale &optional escalate)
  "Write the commit message into this buffer, knowing RATIONALE (why).
With prefix arg ESCALATE, use the next model tier."
  (interactive (list (read-string "Why this change: ") current-prefix-arg))
  (familiar-commit-message escalate (unless (string-blank-p rationale) rationale)))

;;;;; As you say: why, how, thoroughly

(defvar git-commit-mode)
(defvar familiar-magit--commit-args nil
  "Magit's commit arguments while `familiar-magit-commit-menu' is open.")

(defun familiar-magit--standing ()
  "A line saying what `familiar-commit-instructions' hold here, or that none do."
  (if (and familiar-commit-instructions (not (string-blank-p familiar-commit-instructions)))
      (concat "Always: "
              (propertize (truncate-string-to-width
                           (replace-regexp-in-string "[ \t]*\n[ \t]*" " " familiar-commit-instructions)
                           70 nil nil "…")
                          'face 'transient-value))
    (propertize "No standing instructions (familiar-commit-instructions)"
                'face 'transient-inactive-value)))

(defun familiar-magit-commit-as-said (&optional said)
  "Commit, or write this buffer's message, as SAID in `familiar-magit-commit-menu'.
SAID is that menu's arguments."
  (interactive (list (transient-args 'familiar-magit-commit-menu)))
  (let ((why (transient-arg-value "--why=" said))
        (how (transient-arg-value "--how=" said))
        ;; Said in the menu, it holds against `familiar-commit-thorough'.
        (thorough (if (member "--thorough" said) t 'quick))
        (escalate (and (member "--tier-up" said) t)))
    (if (bound-and-true-p git-commit-mode)
        (familiar-commit-message escalate why how thorough)
      (familiar-magit--commit familiar-magit--commit-args why how thorough escalate))))

;;;###autoload (autoload 'familiar-magit-commit-menu "familiar-magit" nil t)
(transient-define-prefix familiar-magit-commit-menu (&optional args)
  "Commit with a message written as you say: why, how, how thoroughly.
In a commit message buffer the message is written there.  ARGS are Magit's
commit arguments.  What you say holds for this one message; \\[transient-set]
keeps it for the session and \\[transient-save] for good, as in any such menu."
  :value (lambda () (and familiar-commit-thorough '("--thorough")))
  [:description familiar-magit--standing
   ("-w" "Why the change was made" "--why="
    :class transient-option :reader familiar-magit--read-said)
   ("-i" "How to write it (instructions)" "--how="
    :class transient-option :reader familiar-magit--read-said)
   ("-t" "Thoroughly: earlier commits and the files are read" "--thorough")
   ("-m" "A model tier higher" "--tier-up")]
  [("g" familiar-magit-commit-as-said
    :description (lambda () (if (bound-and-true-p git-commit-mode)
                                "Write the message here"
                              "Commit")))]
  (interactive (list (and (not (bound-and-true-p git-commit-mode))
                          (fboundp 'magit-commit-arguments)
                          (ignore-errors (magit-commit-arguments)))))
  (setq familiar-magit--commit-args args)
  (transient-setup 'familiar-magit-commit-menu))

(defun familiar-magit--read-said (prompt initial history)
  "Read a line for `familiar-magit-commit-menu' with PROMPT, INITIAL and HISTORY."
  (let ((said (read-string prompt initial history)))
    (and (not (string-blank-p said)) said)))

;;;; Explain

(defun familiar-magit--diff ()
  "What to explain here, as (TITLE . DIFF).
The commit at point; else the diff this buffer shows; else what is staged;
else the unstaged changes."
  (let ((rev (and (fboundp 'magit-commit-at-point) (magit-commit-at-point))))
    (cond
     (rev
      (cons (format "commit %s" rev)
            (familiar--git "show" "--stat" "--patch" "--no-color" "--no-ext-diff" rev)))
     ((derived-mode-p 'magit-diff-mode 'diff-mode)
      (cons "the diff shown" (buffer-substring-no-properties (point-min) (point-max))))
     (t
      (let ((staged (familiar--git "diff" "--cached" "--no-color" "--no-ext-diff")))
        (if (string-blank-p (or staged ""))
            (cons "the unstaged changes" (familiar--git "diff" "--no-color" "--no-ext-diff"))
          (cons "what is staged" staged)))))))

;;;###autoload
(defun familiar-magit-explain (&optional escalate)
  "Explain the commit at point, the diff shown, or what is not committed.
With prefix arg ESCALATE, use the next model tier."
  (interactive "P")
  (pcase-let ((`(,title . ,diff) (familiar-magit--diff)))
    (when (string-blank-p (or diff ""))
      (user-error "No changes to explain"))
    (when (> (length diff) familiar-magit-explain-max-chars)
      (setq diff (concat (substring diff 0 familiar-magit-explain-max-chars)
                         "\n[… cut by familiar-magit-explain-max-chars]")))
    (familiar-request
     (format "Explain %s%s:\n\n```diff\n%s\n```" title
             (if-let* ((p (familiar--project-name))) (format " in %s" p) "")
             diff)
     :task 'explain :escalate escalate :stream t
     :system familiar-magit--explain-system
     :callback (familiar--stream-into
                (familiar--output-buffer (format "Explanation of %s" title))))))

;;;; The mode

(defconst familiar-magit--suffixes
  '((magit-commit "c"
                  ("g" "Commit, familiar writes the message" familiar-magit-commit)
                  ("G" "… as you say: why, how, thoroughly" familiar-magit-commit-menu))
    (magit-diff "t"
                ("x" "Explain (familiar)" familiar-magit-explain)
                ("v" "Review changes (familiar)" familiar-review)))
  "What `familiar-magit-mode' adds: (PREFIX AFTER-KEY SUFFIX…).")

(defun familiar-magit--menus (add)
  "ADD familiar's entries to Magit's menus, or take them out."
  (pcase-dolist (`(,prefix ,after . ,suffixes) familiar-magit--suffixes)
    (when (get prefix 'transient--layout)
      (dolist (suffix suffixes)
        (ignore-errors (transient-remove-suffix prefix (car suffix))))
      (when add
        ;; Each after the one before, so they read in the order given.
        (let ((at after))
          (dolist (suffix suffixes)
            (transient-append-suffix prefix at suffix)
            (setq at (car suffix))))))))

(defun familiar-magit--keys (add)
  "ADD `familiar-magit-commit-keys' to commit message buffers, or take them out."
  (when (and familiar-magit-commit-keys (boundp 'git-commit-mode-map))
    (pcase-dolist (`(,key . ,command)
                   `((,(car familiar-magit-commit-keys) . familiar-commit-message)
                     (,(cdr familiar-magit-commit-keys) . familiar-magit-commit-menu)))
      (when (or add (eq (keymap-lookup git-commit-mode-map key) command))
        (keymap-set git-commit-mode-map key (and add command))))))

(defun familiar-magit--setup ()
  "Put familiar into the menus and keymaps loaded so far."
  (familiar-magit--menus t)
  (familiar-magit--keys t))

;;;; Next to gptel-magit

(declare-function gptel-magit-install "ext:gptel-magit" ())
(defvar familiar-magit-mode)

(defun familiar-magit--after-gptel-magit (&rest _)
  "Put familiar's entries back after gptel-magit installed its own.
It uses the same keys, in the commit and diff menus and in commit message
buffers, and installs them when Magit is first used, later than this mode
is turned on: its entries replaced familiar's, and messages were written
over the API only, outside the ledger.  Its \"with rationale\" entry goes
too: familiar has its own."
  (when familiar-magit-mode
    (ignore-errors
      (transient-remove-suffix 'magit-commit 'gptel-magit-commit-generate-with-rationale))
    (familiar-magit--setup)))

;;;###autoload
(define-minor-mode familiar-magit-mode
  "Familiar in Magit's commit and diff menus, and in commit message buffers.
\\<git-commit-mode-map>See the commentary of familiar-magit.el for the keys."
  :global t :group 'familiar-magit
  (cond
   (familiar-magit-mode
    (familiar-magit--setup)
    (advice-add 'gptel-magit-install :after #'familiar-magit--after-gptel-magit)
    (when (featurep 'gptel-magit) (familiar-magit--after-gptel-magit))
    ;; And what is loaded later.
    (dolist (feature '(magit-commit magit-diff git-commit))
      (with-eval-after-load feature
        (when familiar-magit-mode (familiar-magit--setup)))))
   (t
    (advice-remove 'gptel-magit-install #'familiar-magit--after-gptel-magit)
    (familiar-magit--menus nil)
    (familiar-magit--keys nil)
    ;; gptel-magit's own entries again, where it is in use.
    (when (and (featurep 'gptel-magit) (fboundp 'gptel-magit-install))
      (ignore-errors (gptel-magit-install))))))

(provide 'familiar-magit)
;;; familiar-magit.el ends here
