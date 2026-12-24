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
  '("?" "+" "N" "A" "m" "c" "e" "p"
    "x" "d" "E" "F" "v" "C" "TAB" "R"
    "B" "1" "2" "3" "f" "O" "V" "K"
    "J" "q" "U" "D" "g" "n"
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

(provide 'familiar-menu-test)
;;; familiar-menu-test.el ends here
