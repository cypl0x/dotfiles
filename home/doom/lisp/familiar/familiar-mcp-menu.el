;;; familiar-mcp-menu.el --- See and set what agents get from Emacs -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; `familiar-mcp-menu' is the one place for Emacs's MCP server: whether it
;; listens and to whom, which powers agents have, and the way to the lists.
;; `familiar-mcp-tools' lists every tool: offered or not, how often it was
;; called since Emacs started, how much its answers held, and what its
;; description costs a model that loads it.
;;
;; What is changed here holds until Emacs ends, and agents on the socket are
;; told at once; `w' in the menu keeps it for later sessions.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'transient)
(require 'tabulated-list)
(require 'familiar-mcp)
(require 'familiar-mcp-rpc)

(declare-function familiar-mcp-socket-mode "familiar-mcp-socket" (&optional arg))
(declare-function familiar-mcp-socket-file "familiar-mcp-socket" ())
(declare-function familiar-mcp-http-start "familiar-mcp-http" ())
(declare-function familiar-mcp-http-stop "familiar-mcp-http" ())
(defvar familiar-mcp-socket-mode)

(defconst familiar-mcp-menu--powers
  '((buffers . "Read buffers and *Messages*")
    (eval . "Evaluate Emacs Lisp, load files")
    (edit . "Edit files through their buffers")
    (org . "Find, read and change Org headings"))
  "What each power is, for people.")

;;;; What a tool costs

(defun familiar-mcp-menu--tokens (spec)
  "About how many tokens SPEC's name, description and parameters take."
  (/ (length (json-serialize (familiar-mcp-rpc--tool-entry (familiar-mcp--rpc-tool spec))
                             :null-object :null :false-object :false))
     4))

(defun familiar-mcp-menu--number (n)
  "N, short: 950, 12k, 3.4M."
  (cond ((< n 1000) (format "%d" n))
        ((< n 1000000) (format "%.0fk" (/ n 1000.0)))
        (t (format "%.1fM" (/ n 1000000.0)))))

;;;; The menu

(defun familiar-mcp-menu--status ()
  "The menu's heading."
  (let ((tools (familiar-mcp--tool-specs))
        (agents (length familiar-mcp-rpc--conns)))
    (string-join
     (list (propertize "Emacs as an MCP server" 'face 'transient-heading)
           (if (bound-and-true-p familiar-mcp-socket-mode)
               (concat "listening on " (file-name-nondirectory (familiar-mcp-socket-file)))
             (propertize "not listening on the socket" 'face 'warning))
           (format "%d agent%s" agents (if (= agents 1) "" "s"))
           (format "%d tools, %s tokens" (length tools)
                   (familiar-mcp-menu--number (apply #'+ (mapcar #'familiar-mcp-menu--tokens tools)))))
     (propertize "  ·  " 'face 'shadow))))

(defun familiar-mcp-menu--toggle (power)
  "Give agents POWER, or take it from them."
  (setq familiar-mcp-powers
        (if (memq power familiar-mcp-powers) (remq power familiar-mcp-powers)
          (append familiar-mcp-powers (list power)))))

(defun familiar-mcp-menu--power (power)
  "The menu's entry for POWER: on or off, what it is, its tools."
  (let ((on (memq power familiar-mcp-powers)))
    (concat (propertize (if on "on  " "off ") 'face (if on 'transient-value 'transient-inactive-value))
            (alist-get power familiar-mcp-menu--powers)
            (propertize (format "  %s" (mapconcat (lambda (spec) (plist-get (cdr spec) :id))
                                                  (familiar-mcp--tools-of power) ", "))
                        'face 'shadow))))

(defmacro familiar-mcp-menu--define-toggles (&rest powers)
  "Define a command familiar-mcp-menu-toggle-POWER for each of POWERS."
  `(progn
     ,@(mapcar
        (lambda (power)
          `(defun ,(intern (format "familiar-mcp-menu-toggle-%s" power)) ()
             ,(format "Give agents the power `%s', or take it from them." power)
             (interactive)
             (familiar-mcp-menu--toggle ',power)))
        powers)))
(familiar-mcp-menu--define-toggles buffers eval edit org)

(defun familiar-mcp-menu-toggle-socket ()
  "Listen on the socket, or stop."
  (interactive)
  (require 'familiar-mcp-socket)
  (familiar-mcp-socket-mode (if familiar-mcp-socket-mode -1 1)))

(defun familiar-mcp-menu-save ()
  "Keep the powers and the disabled tools for later sessions (customize)."
  (interactive)
  (customize-save-variable 'familiar-mcp-powers familiar-mcp-powers)
  (customize-save-variable 'familiar-mcp-disabled-tools familiar-mcp-disabled-tools)
  (message "familiar: saved (a value your configuration sets later wins)"))

(defun familiar-mcp-menu-customize ()
  "Customize the MCP server."
  (interactive)
  (customize-group 'familiar-mcp))

;;;###autoload (autoload 'familiar-mcp-menu "familiar-mcp-menu" nil t)
(transient-define-prefix familiar-mcp-menu ()
  "Emacs's MCP server: who is connected, what agents may do."
  [:description familiar-mcp-menu--status
   ["Agents may"
    ("c" "always  Read code: definitions, references, outline" familiar-mcp-tools)
    ("b" familiar-mcp-menu-toggle-buffers :transient t
     :description (lambda () (familiar-mcp-menu--power 'buffers)))
    ("e" familiar-mcp-menu-toggle-eval :transient t
     :description (lambda () (familiar-mcp-menu--power 'eval)))
    ("f" familiar-mcp-menu-toggle-edit :transient t
     :description (lambda () (familiar-mcp-menu--power 'edit)))
    ("o" familiar-mcp-menu-toggle-org :transient t
     :description (lambda () (familiar-mcp-menu--power 'org)))]]
  [["Look"
    ("t" "Tools: use, cost, on or off" familiar-mcp-tools)
    ("a" "Connected agents" familiar-mcp-connections)
    ("l" "Traffic log" familiar-mcp-connections-log)]
   ["Listen"
    ("s" familiar-mcp-menu-toggle-socket :transient t
     :description (lambda () (if (bound-and-true-p familiar-mcp-socket-mode)
                                 "Stop listening on the socket" "Listen on the socket")))
    ("h" "Over HTTP: start" familiar-mcp-http-start)
    ("k" "Over HTTP: stop" familiar-mcp-http-stop)]
   ["Settings"
    ("w" "Keep this for later sessions" familiar-mcp-menu-save)
    ("," "All options…" familiar-mcp-menu-customize)]])

;;;; The tools

(defun familiar-mcp-menu--all ()
  "Every tool there is, as (POWER . SPEC)."
  (cl-loop for power in (cons 'code (mapcar #'car familiar-mcp--power-tools))
           append (mapcar (lambda (spec) (cons power spec)) (familiar-mcp--tools-of power))))

(defun familiar-mcp-menu--state (power name)
  "Whether the tool NAME of POWER is offered: \"on\", \"off\" or \"no power\"."
  (cond ((member name familiar-mcp-disabled-tools) "off")
        ((or (eq power 'code) (memq power familiar-mcp-powers)) "on")
        (t "no power")))

(defun familiar-mcp-menu--entries ()
  "The rows of `familiar-mcp-tools'."
  (mapcar
   (pcase-lambda (`(,power . ,spec))
     (let* ((name (plist-get (cdr spec) :id))
            (state (familiar-mcp-menu--state power name))
            (use (gethash name familiar-mcp-rpc-usage))
            (calls (or (plist-get use :calls) 0)))
       (list name
             (vector (propertize name 'face 'bold)
                     (propertize state 'face (if (equal state "on") 'success 'shadow))
                     (symbol-name power)
                     (number-to-string calls)
                     (number-to-string (or (plist-get use :errors) 0))
                     (if (zerop calls) "–"
                       (familiar-mcp-menu--number (/ (plist-get use :chars) calls)))
                     (number-to-string (familiar-mcp-menu--tokens spec))
                     (plist-get (cdr spec) :description)))))
   (familiar-mcp-menu--all)))

(defun familiar-mcp-menu--by-number (column)
  "A sort predicate for the numbers in COLUMN."
  (lambda (a b)
    (< (string-to-number (aref (cadr a) column)) (string-to-number (aref (cadr b) column)))))

(defvar-keymap familiar-mcp-tools-mode-map
  :doc "Keys of the list of tools."
  "t" #'familiar-mcp-tools-toggle
  "RET" #'familiar-mcp-tools-describe
  "?" #'familiar-mcp-menu)

(define-derived-mode familiar-mcp-tools-mode tabulated-list-mode "MCP tools"
  "What Emacs's MCP server can offer agents.
\\<familiar-mcp-tools-mode-map>\\[familiar-mcp-tools-toggle] offers the tool at point or no longer, \
\\[familiar-mcp-tools-describe] shows it
as models get it, \\[familiar-mcp-menu] opens the menu.  Calls are counted since Emacs started."
  (setq tabulated-list-format
        `[("Tool" 14 t) ("Offered" 9 t) ("Power" 8 t)
          ("Calls" 6 ,(familiar-mcp-menu--by-number 3) :right-align t)
          ("Failed" 6 ,(familiar-mcp-menu--by-number 4) :right-align t)
          ("Chars/call" 10 nil :right-align t)
          ("Tokens" 6 ,(familiar-mcp-menu--by-number 6) :right-align t)
          ("What the model is told" 0 nil)]
        tabulated-list-entries #'familiar-mcp-menu--entries)
  (tabulated-list-init-header))

;;;###autoload
(defun familiar-mcp-tools ()
  "List the tools of Emacs's MCP server, their use and their cost."
  (interactive)
  (with-current-buffer (get-buffer-create "*familiar-mcp-tools*")
    (familiar-mcp-tools-mode)
    (tabulated-list-print t)
    (pop-to-buffer (current-buffer))
    (message "%s" (substitute-command-keys
                   "\\<familiar-mcp-tools-mode-map>\\[familiar-mcp-tools-toggle] on/off, \\[familiar-mcp-tools-describe] what the model reads, \\[familiar-mcp-menu] menu"))))

(defun familiar-mcp-tools-toggle ()
  "Offer the tool at point, or no longer.
One whose power agents don't have gets the power too."
  (interactive)
  (let* ((name (or (tabulated-list-get-id) (user-error "No tool here")))
         (power (car (seq-find (lambda (tool) (equal (plist-get (cddr tool) :id) name))
                               (familiar-mcp-menu--all)))))
    (pcase (familiar-mcp-menu--state power name)
      ("on" (setq familiar-mcp-disabled-tools (cons name familiar-mcp-disabled-tools)))
      ("off" (setq familiar-mcp-disabled-tools (remove name familiar-mcp-disabled-tools)))
      (_ (familiar-mcp-menu--toggle power)
         (message "Agents may now: %s" (alist-get power familiar-mcp-menu--powers))))
    (tabulated-list-print t)))

(defun familiar-mcp-tools-describe ()
  "Show the tool at point as a model gets it."
  (interactive)
  (let* ((name (or (tabulated-list-get-id) (user-error "No tool here")))
         (spec (cdr (seq-find (lambda (tool) (equal (plist-get (cddr tool) :id) name))
                              (familiar-mcp-menu--all))))
         (tool (familiar-mcp--rpc-tool spec)))
    (help-setup-xref (list #'familiar-mcp-tools-describe) t)
    (with-help-window (help-buffer)
      (princ (format "%s (about %d tokens)\n\n%s\n" name (familiar-mcp-menu--tokens spec)
                     (plist-get tool :description)))
      (pcase-dolist (`(,param ,type ,description ,optional) (plist-get tool :params))
        (princ (format "\n  %s  %s%s\n      %s\n" param type
                       (if optional ", optional" "") description)))
      (princ "\nThe function is ")
      (with-current-buffer standard-output
        (insert-text-button (symbol-name (plist-get tool :function))
                            'type 'help-function
                            'help-args (list (plist-get tool :function))))
      (princ "."))))

(provide 'familiar-mcp-menu)
;;; familiar-mcp-menu.el ends here
