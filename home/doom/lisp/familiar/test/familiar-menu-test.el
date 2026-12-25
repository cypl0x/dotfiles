;;; familiar-menu-test.el --- Tests for familiar-menu -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; The menu: every entry names a command, the choices change what they say
;; they change, the heading tells what is the case.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(unless (fboundp 'test-familiar--with)
  (load (expand-file-name "familiar-test" (file-name-directory (or load-file-name buffer-file-name))) nil t))
(when test-familiar-available
  (require 'familiar-ask)
  (require 'familiar-agent)
  (require 'familiar-menu))

(defconst test-familiar-menu--keys
  '("?" "+" "N" "A" "m" "c" "e" "p" "Q"
    "x" "d" "E" "F" "v" "C" "TAB" "R"
    "B" "1" "2" "3" "f" "O" "V" "K"
    "J" "q" "U" "D" "g" "n" "."
    "$" "a" "j" "r" "L" "M" "P" "u"
    "w" "W" "o" "y" "H"
    "h" "k" "i" "I"
    "b" "s" "S" "l" "t" "T" ",")
  "Every key of the menu.")

(defun test-familiar-menu--command (key)
  "The command KEY runs in the menu."
  (let ((suffix (transient-get-suffix 'familiar-menu key)))
    ;; (CLASS . PLIST); transient before 0.10 had (LEVEL CLASS PLIST).
    (plist-get (if (keywordp (cadr suffix)) (cdr suffix) (nth 2 suffix)) :command)))

(ert-deftest familiar-menu/every-entry-is-a-command ()
  (skip-unless test-familiar-available)
  (dolist (key test-familiar-menu--keys)
    (let ((command (test-familiar-menu--command key)))
      (should command)
      ;; Known, loaded or not: transient refuses a menu with an unknown one.
      (should (fboundp command))
      (should (or (autoloadp (symbol-function command)) (commandp command)))))
  ;; No key twice.
  (should (= (length test-familiar-menu--keys)
             (length (delete-dups (copy-sequence test-familiar-menu--keys)))))
  ;; The files the autoloads name exist.
  (dolist (key test-familiar-menu--keys)
    (let ((fn (symbol-function (test-familiar-menu--command key))))
      (when (autoloadp fn)
        (should (locate-library (nth 1 fn)))))))

(ert-deftest familiar-menu/who-answers ()
  (skip-unless test-familiar-available)
  (let ((familiar-ask-backend 'api)
        (familiar-request-via 'api)
        (familiar-ask-tier 'smart)
        (familiar-ask-agent-effort nil)
        (familiar-ask-agent-tools t)
        (familiar-models '((fast . claude-haiku-5-5) (smart . claude-sonnet-5-5)
                           (deep . claude-opus-5-5-20270101)))
        (familiar-ledger-file (make-temp-file "familiar-ledger"))
        (familiar--spent nil)
        (familiar-budget 10.0)
        (familiar-agent-rate-limit nil)
        (familiar-agent--sessions nil)
        (available t))
    (unwind-protect
        (cl-letf (((symbol-function 'familiar-agent-available-p) (lambda (&rest _) available)))
          (should (string-match-p "\\$0\\.00 of \\$10\\.00 spent" (familiar-menu--status)))
          (should (string-match-p "M-ß: the API, sonnet-5-5" (familiar-menu--status)))
          (should-not (string-match-p "subscription\\|agent process" (familiar-menu--status)))
          ;; The backend, both ways.
          (familiar-menu-toggle-backend)
          (should (eq familiar-ask-backend 'agent))
          (should (string-match-p "M-ß: the agent, sonnet-5-5" (familiar-menu--status)))
          (familiar-menu-toggle-backend)
          (should (eq familiar-ask-backend 'api))
          ;; No agent installed: said, nothing changed.
          (setq available nil)
          (should-error (familiar-menu-toggle-backend) :type 'user-error)
          (should (eq familiar-ask-backend 'api))
          (should-error (familiar-menu-toggle-via) :type 'user-error)
          (should (eq familiar-request-via 'api))
          (setq available t)
          (familiar-menu-toggle-via)
          (should (eq familiar-request-via 'agent))
          (familiar-menu-toggle-via)
          (should (eq familiar-request-via 'api))
          ;; Tiers, with the date taken off a model's name.
          (familiar-menu-tier-deep)
          (should (eq familiar-ask-tier 'deep))
          (should (equal (familiar-menu--tier 'deep) "deep: opus-5-5"))
          (should (eq (get-text-property 0 'face (familiar-menu--tier 'deep)) 'transient-value))
          (should-not (get-text-property 0 'face (familiar-menu--tier 'fast)))
          (familiar-menu-tier-fast)
          (should (eq familiar-ask-tier 'fast))
          (let ((familiar-models '((smart . claude-sonnet-5-5))))
            (should-error (familiar-menu-tier-deep) :type 'user-error))
          ;; Effort goes round.
          (let (seen)
            (dotimes (_ 6)
              (familiar-menu-cycle-effort)
              (push familiar-ask-agent-effort seen))
            (should (equal (nreverse seen) '(low medium high xhigh max nil))))
          (familiar-menu-toggle-tools)
          (should-not familiar-ask-agent-tools)
          (familiar-menu-toggle-tools)
          (should familiar-ask-agent-tools)
          ;; What an agent said of the subscription last is in the heading.
          (let ((session (familiar-agent--make-session :transport 'test)))
            (familiar-agent--emit session (list :type 'rate-limit :status "allowed"
                                                :window "seven_day" :utilization 0.45)))
          (should (numberp (plist-get familiar-agent-rate-limit :heard)))
          (should (string-match-p "subscription: 45% of the week's window" (familiar-menu--status))))
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-menu/transient-words ()
  "@transient: who answers and how hard, as words of the prompt."
  (skip-unless test-familiar-available)
  (should (equal (familiar-ask--transient-prompt "q" '("--by=agent" "--effort=high" "--follow-up"))
                 "q @follow-up @agent @effort:high"))
  (should (equal (familiar-ask--transient-prompt "q" '("--by=api")) "q @new @api"))
  (let ((familiar-ask-follow-up nil)
        (familiar-ask--turn-effort "low"))
    (should (equal (familiar-ask--transient-value '(agent echo) nil)
                   '("--where=echo" "--by=agent" "--effort=low"))))
  (let ((familiar-ask-follow-up nil)
        (familiar-ask--turn-effort nil))
    (should (equal (familiar-ask--transient-value '(api) "opus") '("--model=opus" "--by=api")))))

;;;; The menu of a conversation

(defconst test-familiar-menu--conversation-keys
  '("s" "+" "c" "i" "q"
    "k" "!" "$" "y" "U"
    "n" "p" "G" "f"
    "w" "e" "g" "D" "E"
    "N" "A" "J" "M")
  "Every key of the conversation's menu.")

(ert-deftest familiar-menu/conversation-every-entry-is-a-command ()
  (skip-unless test-familiar-available)
  (dolist (key test-familiar-menu--conversation-keys)
    (let* ((suffix (transient-get-suffix 'familiar-conversation-menu key))
           (command (plist-get (if (keywordp (cadr suffix)) (cdr suffix) (nth 2 suffix)) :command)))
      (should command)
      (should (fboundp command))
      (should (or (autoloadp (symbol-function command)) (commandp command)))))
  (should (= (length test-familiar-menu--conversation-keys)
             (length (delete-dups (copy-sequence test-familiar-menu--conversation-keys)))))
  ;; Reachable: a key in the conversation, an entry in familiar's menu.
  (should (eq (lookup-key familiar-ask-mode-map (kbd "C-c ?")) #'familiar-conversation-menu))
  (should (eq (test-familiar-menu--command ".") #'familiar-conversation-menu)))

(ert-deftest familiar-menu/conversation-says-what-is-the-case ()
  "The heading is the conversation's own line; an entry that cannot do
anything now is greyed: nothing to stop, nothing asked next, no process."
  (skip-unless test-familiar-available)
  (with-temp-buffer
    (insert "** one\n\nanswer\n")
    (setq-local familiar-ask--queue nil familiar-ask--agent-session nil
                familiar-ask--agent-turn nil)
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) buf)))
        (should (string-match-p "familiar-ask" (familiar-menu--conversation-status)))
        (should (string-match-p "1 prompt" (familiar-menu--conversation-status)))
        (should-not (familiar-menu--answering-p))
        (should-not (familiar-menu--scope-value 'familiar-ask--queue))
        (setq-local familiar-ask--queue '("next") familiar-ask--agent-turn t)
        (should (familiar-menu--answering-p))
        (should (equal (familiar-menu--scope-value 'familiar-ask--queue) '("next")))
        (should (string-match-p "1 asked next" (familiar-menu--conversation-status))))
      ;; The conversation is gone while the menu is open: no error.
      (cl-letf (((symbol-function 'transient-scope) (lambda (&rest _) nil)))
        (should (equal (familiar-menu--conversation-status) "This conversation"))
        (should-not (familiar-menu--answering-p))))))

(ert-deftest familiar-menu/conversation-commands ()
  "Moving between prompts, copying the answer, how windows follow, the
pointer in the header line."
  (skip-unless test-familiar-available)
  (with-temp-buffer
    (insert "** one\n\nfirst answer\n\n** two\n\n")
    (let ((answer (point)))
      (insert "second answer\n#+begin_tool (read :file \"x\")\nmuch output\n#+end_tool\nits end\n")
      (put-text-property answer (point) 'gptel 'response))
    (insert "\n** ")
    (familiar-ask-mode 1)
    ;; From the top: the prompts in turn, then no further.
    (goto-char (point-min))
    (familiar-ask-next-prompt)
    (should (looking-at-p "\\*\\* two"))
    (familiar-ask-next-prompt)
    (should (looking-at-p "\\*\\* two"))
    (familiar-ask-previous-prompt)
    (should (looking-at-p "\\*\\* one"))
    (familiar-ask-previous-prompt)
    (should (looking-at-p "\\*\\* one"))
    (familiar-ask-next-prompt 5)
    (should (looking-at-p "\\*\\* two"))
    ;; From inside an answer: back to its prompt.
    (search-forward "its end")
    (familiar-ask-previous-prompt)
    (should (looking-at-p "\\*\\* two"))
    ;; The latest answer, without the tool call folded into it.
    (let ((kill-ring nil) (interprogram-cut-function nil))
      (familiar-ask-copy-answer)
      (should (string-match-p "\\`second answer" (car kill-ring)))
      (should (string-match-p "its end\\'" (car kill-ring)))
      (should-not (string-match-p "much output" (car kill-ring))))
    ;; No agent process: said, not an error.  Answering: refused.
    (setq-local familiar-ask--agent-session nil familiar-ask--agent-turn nil)
    (should (equal (familiar-ask-end-agent) "No agent process runs for it"))
    (let (stopped)
      (cl-letf (((symbol-function 'familiar-ask--agent-stop) (lambda () (setq stopped t))))
        (setq-local familiar-ask--agent-session (familiar-agent--make-session :transport 'claude)
                    familiar-ask--agent-turn t)
        (should-error (familiar-ask-end-agent) :type 'user-error)
        (should-not stopped)
        (setq-local familiar-ask--agent-turn nil)
        (familiar-ask-end-agent)
        (should stopped))))
  (let ((familiar-ask-auto-scroll 'tail))
    (familiar-ask-cycle-auto-scroll)
    (should (eq familiar-ask-auto-scroll t))
    (familiar-ask-cycle-auto-scroll)
    (should (null familiar-ask-auto-scroll))
    (familiar-ask-cycle-auto-scroll)
    (should (eq familiar-ask-auto-scroll 'tail)))
  ;; The header line names the menu's key, whatever it is; none, no pointer.
  (let ((familiar-ask--menu-hint nil))
    (should (string-match-p "C-c \\? menu" (familiar-ask--menu-hint)))
    (should (eq (get-text-property 2 'local-map (familiar-ask--menu-hint))
                familiar-ask--header-line-map))
    (let ((familiar-ask-mode-map (make-sparse-keymap)))
      (should (equal (familiar-ask--menu-hint) ""))
      (define-key familiar-ask-mode-map (kbd "C-c m") #'familiar-conversation-menu)
      (should (string-match-p "C-c m menu" (familiar-ask--menu-hint))))))

(provide 'familiar-menu-test)
;;; familiar-menu-test.el ends here
