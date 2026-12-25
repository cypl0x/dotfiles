;;; familiar-mcp-org-test.el --- Tests for the Org tools of the MCP server -*- lexical-binding: t; -*-
;;; Commentary:
;; Each test works on real files in a directory of its own.
;;; Code:

(require 'ert)
(require 'familiar-mcp)
(require 'familiar-mcp-org)

(defconst familiar-mcp-org-test--inbox
  "* TODO Fix the parser :emacs:bug:
[2026-12-20 So 10:00]

It fails on tabs.

** TODO Write a test
** DONE Find the place

* TODO Buy milk :home:

* DONE Fix the printer :emacs:

* Notes
Something about the parser.
")

(defmacro familiar-mcp-org-test--with (&rest body)
  "Run BODY with `inbox.org' and `later.org' in a fresh `org-directory'."
  (declare (indent 0))
  `(let* ((org-directory (file-name-as-directory (make-temp-file "familiar-org" t)))
          (org-agenda-files (list (expand-file-name "inbox.org" org-directory)))
          (org-todo-keywords '((sequence "TODO" "WAIT" "|" "DONE")))
          (org-log-done nil) (org-tags-column 0) (org-adapt-indentation nil)
          (familiar-mcp-edit-function nil)
          (create-lockfiles nil) (make-backup-files nil)
          (inhibit-message t))
     (write-region familiar-mcp-org-test--inbox nil (expand-file-name "inbox.org" org-directory))
     (write-region "* Someday\n** Old\n\n* Shelf\n" nil (expand-file-name "later.org" org-directory))
     (unwind-protect (progn ,@body)
       (dolist (buf (buffer-list))
         (when (and (buffer-file-name buf) (file-in-directory-p (buffer-file-name buf) org-directory))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory org-directory t))))

(defun familiar-mcp-org-test--disk (file)
  "What FILE has on disk."
  (with-temp-buffer
    (insert-file-contents (expand-file-name file org-directory))
    (buffer-string)))

(defun familiar-mcp-org-test--error (fn &rest args)
  "The message FN fails with, called with ARGS."
  (cadr (should-error (apply fn args) :type 'familiar-mcp-tool-error)))

(ert-deftest familiar-mcp-org-test-query ()
  "By match, by words, without words, limited; no buffers are left behind."
  (familiar-mcp-org-test--with
    (should (equal (familiar-mcp-org-query nil "emacs/!TODO")
                   "inbox.org\n1: TODO Fix the parser :emacs:bug:\n6: * TODO Write a test"))
    (should (equal (familiar-mcp-org-query "inbox.org" "LEVEL=1/!" "-milk")
                   "inbox.org\n1: TODO Fix the parser :emacs:bug:"))
    (should (equal (familiar-mcp-org-query nil nil "PARSER something") "inbox.org\n13: Notes"))
    (should (equal (familiar-mcp-org-query nil nil nil 1)
                   "inbox.org\n1: TODO Fix the parser :emacs:bug:\n[5 more; limit 1]"))
    (should (string-match-p "later.org\n1: Someday" (familiar-mcp-org-query "." "LEVEL=1")))
    (should (equal (familiar-mcp-org-query nil "nosuchtag") "No heading matches."))
    (should-not (find-buffer-visiting (expand-file-name "inbox.org" org-directory)))
    ;; What the user has not saved yet counts.
    (with-current-buffer (find-file-noselect (expand-file-name "inbox.org" org-directory))
      (goto-char (point-max)) (insert "* TODO Unsaved\n"))
    (should (string-match-p "TODO Unsaved" (familiar-mcp-org-query nil "/!TODO")))))

(ert-deftest familiar-mcp-org-test-naming-a-heading ()
  "By title, by a part only it has, by line; else the error helps."
  (familiar-mcp-org-test--with
    (should (string-prefix-p "[line 9]\n* TODO Buy milk" (familiar-mcp-org-read "inbox.org" "Buy milk")))
    (should (string-prefix-p "[line 9]\n" (familiar-mcp-org-read "inbox.org" "MILK")))
    (should (string-prefix-p "[line 9]\n" (familiar-mcp-org-read "inbox.org" "9")))
    (should (string-suffix-p "** DONE Find the place" (familiar-mcp-org-read "inbox.org" "Fix the parser")))
    (should (equal (familiar-mcp-org-test--error #'familiar-mcp-org-read "inbox.org" "fix the")
                   "2 headings match “fix the”; name one by its line:\n1: TODO Fix the parser :emacs:bug:\n11: DONE Fix the printer :emacs:"))
    (should (string-match-p "Line 4 is no heading" (familiar-mcp-org-test--error #'familiar-mcp-org-read "inbox.org" "4")))
    (should (string-match-p "No file" (familiar-mcp-org-test--error #'familiar-mcp-org-read "nope.org" "x")))))

(ert-deftest familiar-mcp-org-test-update ()
  "State, tags, a date and a note in one call, saved; the rest untouched."
  (familiar-mcp-org-test--with
    (let ((org-enforce-todo-dependencies nil))
      (should (equal (familiar-mcp-org-update "inbox.org" "Fix the parser" "WAIT" "+later -bug"
                                              nil "2026-12-31" "First.\n* not a heading")
                     "“Fix the parser”: state TODO → WAIT, tags :emacs:later:, deadline 2026-12-31, note added; saved")))
    (let ((text (familiar-mcp-org-test--disk "inbox.org")))
      (should (string-match-p "\\`\\* WAIT Fix the parser :emacs:later:\nDEADLINE: <2026-12-31 [^>]+>\n\\[2026-12-20 So 10:00\\]\n\nIt fails on tabs\\.\n\n\\[[0-9-]+ [^]]+ [0-9:]+\\] First\\.\n \\* not a heading\n\n\\*\\* TODO Write a test\n" text))
      (should (string-suffix-p (substring familiar-mcp-org-test--inbox
                                          (string-search "** TODO Write" familiar-mcp-org-test--inbox))
                               text)))
    ;; A heading without text of its own; the last one of the file.
    (familiar-mcp-org-update "inbox.org" "Buy milk" nil nil nil nil "Two litres.")
    (should (string-match-p "\\* TODO Buy milk :home:\n\\[[^]]+\\] Two litres\\.\n\n\\* DONE" (familiar-mcp-org-test--disk "inbox.org")))
    (familiar-mcp-org-update "inbox.org" "Notes" nil "a b" nil nil "End.")
    (should (string-match-p "\\* Notes +:a:b:\nSomething about the parser\\.\n\n\\[[^]]+\\] End\\.\n\\'" (familiar-mcp-org-test--disk "inbox.org")))
    (should (string-match-p "there are: TODO WAIT DONE, none"
                            (familiar-mcp-org-test--error #'familiar-mcp-org-update "inbox.org" "Notes" "OPEN")))
    (should (equal (familiar-mcp-org-test--error #'familiar-mcp-org-update "inbox.org" "Notes") "Nothing to change"))))

(ert-deftest familiar-mcp-org-test-update-says-what-really-happened ()
  "A state another task blocks is reported; a state that logs asks nothing."
  (familiar-mcp-org-test--with
    ;; What the option sets up when Org is loaded with it on.
    (let ((org-blocker-hook '(org-block-todo-from-children-or-siblings-or-parent))
          (org-enforce-todo-dependencies t))
      (should (string-match-p "state TODO → TODO (not DONE:"
                              (familiar-mcp-org-update "inbox.org" "Fix the parser" "DONE"))))
    (let ((org-log-done 'note))
      (should (string-match-p "TODO → DONE" (familiar-mcp-org-update "inbox.org" "Buy milk" "DONE")))
      (should-not (memq 'org-add-log-note (default-value 'post-command-hook)))
      (should (string-match-p "Buy milk :home:\nCLOSED: \\[" (familiar-mcp-org-test--disk "inbox.org"))))))

(ert-deftest familiar-mcp-org-test-unsaved-edits-stay ()
  "In a buffer with unsaved edits the change waits for the user's save."
  (familiar-mcp-org-test--with
    (with-current-buffer (find-file-noselect (expand-file-name "inbox.org" org-directory))
      (goto-char (point-max)) (insert "typing")
      (should (string-match-p "not saved" (familiar-mcp-org-update "inbox.org" "Buy milk" "DONE")))
      (should (buffer-modified-p))
      (should (string-suffix-p "typing" (buffer-string)))
      (should (string-match-p "DONE Buy milk" (buffer-string))))
    (should (equal (familiar-mcp-org-test--disk "inbox.org") familiar-mcp-org-test--inbox))))

(ert-deftest familiar-mcp-org-test-add ()
  "At the end of the file, or as a child, its body's headings below it."
  (familiar-mcp-org-test--with
    (should (equal (familiar-mcp-org-add "inbox.org" "New one" "TODO" "emacs agent" "Why.\n\n* Step")
                   "inbox.org:16 added; saved"))
    (should (string-match-p "parser\\.\n\n\\* TODO New one :emacs:agent:\n\\[[^]]+\\]\n\nWhy\\.\n\n\\*\\* Step\n\\'"
                            (familiar-mcp-org-test--disk "inbox.org")))
    (should (equal (familiar-mcp-org-add "later.org" "Child" nil nil nil "Someday") "later.org:4 added; saved"))
    (should (string-match-p "\\`\\* Someday\n\\*\\* Old\n\n\\*\\* Child\n\\[[^]]+\\]\n\n\\* Shelf\n\\'"
                            (familiar-mcp-org-test--disk "later.org")))))

(ert-deftest familiar-mcp-org-test-refile ()
  "To another file under a heading, and within one; never under itself."
  (familiar-mcp-org-test--with
    (should (string-match-p "moved to later.org, about line 4"
                            (familiar-mcp-org-refile "inbox.org" "Fix the parser" "later.org" "Someday")))
    (should (string-match-p "\\*\\* Old\n\n\\*\\* TODO Fix the parser :emacs:bug:\n\\(?:.*\n\\)+?\\*\\*\\* TODO Write a test\n\\*\\*\\* DONE Find the place\n\n\\* Shelf"
                            (familiar-mcp-org-test--disk "later.org")))
    (should (string-prefix-p "* TODO Buy milk" (familiar-mcp-org-test--disk "inbox.org")))
    ;; Within the file, to right before itself and to its end.
    (familiar-mcp-org-refile "inbox.org" "Notes" "inbox.org" "Fix the printer")
    (should (equal (familiar-mcp-org-test--disk "inbox.org")
                   "* TODO Buy milk :home:\n\n* DONE Fix the printer :emacs:\n\n** Notes\nSomething about the parser.\n"))
    (familiar-mcp-org-refile "inbox.org" "Buy milk" "inbox.org")
    (should (string-match-p "\\`\\* DONE Fix the printer\\(?:.*\n\\)+\\* TODO Buy milk :home:\n\\'"
                            (familiar-mcp-org-test--disk "inbox.org")))
    (let ((before (familiar-mcp-org-test--disk "later.org")))
      (should (string-match-p "under itself" (familiar-mcp-org-test--error
                                              #'familiar-mcp-org-refile "later.org" "Fix the parser" "later.org" "Write a test")))
      (should (equal (familiar-mcp-org-test--disk "later.org") before)))))

(ert-deftest familiar-mcp-org-test-offered-with-the-power ()
  "The `org' power adds the tools, typed; what they change is not read-only."
  (let ((familiar-mcp-powers '(org)) (familiar-mcp-rpc-tools-function nil))
    (familiar-mcp-use-rpc)
    (let ((tools (nthcdr 3 (familiar-mcp-rpc-tools))))
      (should (equal (mapcar (lambda (tl) (plist-get tl :name)) tools)
                     '("org_query" "org_read" "org_update" "org_add" "org_refile")))
      (should (equal (mapcar (lambda (tl) (and (plist-get tl :read-only) t)) tools) '(t t nil nil nil)))
      (should (eq (nth 1 (assq 'limit (plist-get (car tools) :params))) 'integer))
      (should (cl-every (lambda (p) (> (length (nth 2 p)) 5)) (mapcan (lambda (tl) (copy-sequence (plist-get tl :params))) tools))))))

(ert-deftest familiar-mcp-org-test-the-menu-and-the-list ()
  "Powers and tools go on and off; the list has every tool with its use."
  (require 'familiar-mcp-menu)
  (let ((familiar-mcp-powers '(org)) (familiar-mcp-disabled-tools nil)
        (familiar-mcp-rpc-usage (make-hash-table :test #'equal))
        (state (lambda (name) (substring-no-properties
                               (aref (cadr (assoc name (familiar-mcp-menu--entries))) 1)))))
    (familiar-mcp-rpc--count "org_query" [((type . "text") (text . "abcd"))] nil)
    (familiar-mcp-rpc--count "org_query" [((type . "text") (text . "no"))] t)
    (let ((row (cadr (assoc "org_query" (familiar-mcp-menu--entries)))))
      (should (equal (mapcar (lambda (i) (substring-no-properties (aref row i))) '(1 2 3 4 5))
                     '("on" "org" "2" "1" "3")))
      (should (< 40 (string-to-number (aref row 6)) 400)))
    (should (string-match-p "8 tools" (familiar-mcp-menu--status)))
    (should (equal (funcall state "eval_elisp") "no power"))
    (familiar-mcp-menu-toggle-eval)
    (should (equal (funcall state "eval_elisp") "on"))
    (with-temp-buffer
      (familiar-mcp-tools-mode)
      (tabulated-list-print)
      (goto-char (point-min)) (search-forward "org_read")
      (familiar-mcp-tools-toggle)
      (should (equal familiar-mcp-disabled-tools '("org_read")))
      (should-not (assq 'familiar-mcp-org-read (familiar-mcp--tool-specs)))
      (familiar-mcp-tools-toggle)
      (should-not familiar-mcp-disabled-tools)
      ;; Without its power: it gets it.
      (goto-char (point-min)) (search-forward "messages")
      (familiar-mcp-tools-toggle)
      (should (memq 'buffers familiar-mcp-powers)))))

(provide 'familiar-mcp-org-test)
;;; familiar-mcp-org-test.el ends here
