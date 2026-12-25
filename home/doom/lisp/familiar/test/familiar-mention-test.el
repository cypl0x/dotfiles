;;; familiar-mention-test.el --- Tests for familiar-mention -*- lexical-binding: t; -*-
;;
;; Author: Wolfhard Prell <mail@wolfhard.dev>
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is part of familiar (see familiar.el), not of GNU Emacs.
;;
;;; Commentary:
;;
;; What a prompt names with @: finding it, reading it, the token of the
;; selection, and how it reaches the model.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'familiar-mention)

(defvar test-mention--available (require 'familiar-ask nil t))
(defvar familiar-agent-claude--sent nil)

(defmacro test-mention--with (&rest body)
  "Run BODY in a directory with files to name; `dir' is it."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (file-truename (make-temp-file "familiar-mention" t))))
          (default-directory dir) (inhibit-message t))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name "a.el" dir)
             (dotimes (i 9) (insert (format ";; line %d\n" (1+ i)))))
           (with-temp-file (expand-file-name "my notes.org" dir)
             (insert "* One\ntext one\n* TODO Two words\n:PROPERTIES:\n:CUSTOM_ID: two\n:END:\ntext two\n** Below\ndeep\n* Three\nend\n"))
           (make-directory (expand-file-name "fast" dir))
           (with-temp-file (expand-file-name "fast/x.md" dir) (insert "fast file"))
           ,@body)
       (dolist (buf (buffer-list))
         (when (and (buffer-file-name buf) (string-prefix-p dir (buffer-file-name buf)))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory dir t))))

(defun test-mention--texts (text &optional names region)
  "The mentions in TEXT as (TEXT KIND FROM TO SEARCH); NAMES, REGION as there."
  (mapcar (lambda (m) (list (plist-get m :text) (plist-get m :kind)
                            (plist-get m :from) (plist-get m :to) (plist-get m :search)))
          (familiar-mention-parse text default-directory names region)))

(defun test-mention--read (text)
  "What the one mention in TEXT stands for."
  (let ((mentions (familiar-mention-parse text default-directory)))
    (should (= (length mentions) 1))
    (familiar-mention-resolve (car mentions))))

(ert-deftest familiar-mention/finds-names-and-leaves-text ()
  (test-mention--with
    (should (equal (test-mention--texts "why does @a.el:2-4, fail (@./a.el#L3) and @a.el.")
                   '(("@a.el:2-4" file 2 4 nil) ("@./a.el#L3" file 3 3 nil) ("@a.el" file nil nil nil))))
    (should (equal (test-mention--texts "see @\"my notes.org\"::*One")
                   '(("@\"my notes.org\"::*One" file nil nil "*One"))))
    (should (equal (test-mention--texts "[[file:my notes.org::#two][x]] and [[https://x.y]]")
                   '(("[[file:my notes.org::#two][x]]" file nil nil "#two"))))
    ;; Text, not names.
    (should-not (test-mention--texts "me@a.el @types/node @someone, a @ b @fast @nope" '("fast")))
    (should (equal (mapcar #'cadr (test-mention--texts "@/nowhere/at/all.txt")) '(missing)))
    ;; A modifier's name is one, a file below it is a file.
    (should (equal (mapcar #'car (test-mention--texts "@fast @fast/x.md" '("fast"))) '("@fast/x.md")))))

(ert-deftest familiar-mention/reads-lines ()
  (test-mention--with
    (let ((part (test-mention--read "@a.el:2-3")))
      (should (equal (plist-get part :text) ";; line 2\n;; line 3"))
      (should (string-suffix-p "a.el, lines 2-3" (plist-get part :title)))
      (should-not (plist-get part :whole)))
    (should (plist-get (test-mention--read "@a.el") :whole))
    (let ((part (test-mention--read "@a.el:8-30")))
      (should (= (plist-get part :to) 9))
      (should (equal (plist-get part :note) "it ends at line 9")))
    (should (string-search "9 lines only" (plist-get (test-mention--read "@a.el:50") :error)))
    ;; What is open and not saved is what goes along.
    (with-current-buffer (find-file-noselect "a.el")
      (goto-char (point-min)) (insert ";; new\n")
      (should (equal (plist-get (test-mention--read "@a.el:1") :text) ";; new")))
    (let ((familiar-mention-max-chars 25))
      (should (string-search "first 2 of" (plist-get (test-mention--read "@./a.el") :note))))))

(ert-deftest familiar-mention/reads-subtrees-directories-and-buffers ()
  (test-mention--with
    (dolist (name '("@\"my notes.org\"::#two" "@\"my notes.org::*two  words\""
                    "[[file:my notes.org::*Two words]]"))
      (let ((part (test-mention--read name)))
        (should (string-search "text two" (plist-get part :text)))
        (should (string-search "deep" (plist-get part :text)))
        (should-not (string-search "Three" (plist-get part :text)))))
    (should (string-search "No heading" (plist-get (test-mention--read "[[file:my notes.org::*Nope]]") :error)))
    (should (equal (plist-get (test-mention--read "@./") :text) "a.el\nfast/\nmy notes.org"))
    (with-temp-file "b.bin" (set-buffer-multibyte nil) (insert "x\0y"))
    (should (string-search "binary" (plist-get (test-mention--read "@b.bin") :error)))
    (with-current-buffer (get-buffer-create "*mention test*") (insert "l1\nl2\nl3"))
    (unwind-protect
        (should (equal (plist-get (test-mention--read "look at @*mention test*:2-3") :text) "l2\nl3"))
      (kill-buffer "*mention test*"))))

(ert-deftest familiar-mention/the-selection-is-a-token ()
  (test-mention--with
    (with-current-buffer (find-file-noselect "a.el")
      (goto-char (point-min)) (forward-line 1)
      (let* ((beg (point)) (end (progn (forward-line 2) (point)))
             (token (familiar-mention-region-token (current-buffer) (cons beg end))))
        (should (string-suffix-p "a.el:2-3" token))
        (should (equal (mapcar #'cadr (test-mention--texts (concat token " why") nil token)) '(region)))
        ;; Another range is a file's.
        (should (equal (mapcar #'cadr (test-mention--texts (concat token "0 why") nil token)) '(file)))))))

(ert-deftest familiar-mention/completes-paths-and-headings ()
  (test-mention--with
    (cl-flet ((offered (text)
                (with-temp-buffer
                  (setq default-directory dir)
                  (insert text)
                  (pcase (familiar-mention-capf)
                    (`(,beg ,end ,table . ,_)
                     (all-completions (buffer-substring beg end) table))))))
      (should (member "*Two words" (offered "@\"my notes.org\"::*T")))
      ;; What it writes is read again.
      (dolist (typed '("see @\"my notes.org\"::*T" "see @\"my notes.org::*T"))
        (with-temp-buffer
          (setq default-directory dir)
          (insert typed)
          (pcase-let ((`(,beg ,end ,_ . ,props) (familiar-mention-capf)))
            (delete-region beg end) (insert "*Two words")
            (funcall (plist-get props :exit-function) "*Two words" 'finished)
            (should (equal (buffer-string) "see @\"my notes.org::*Two words\"")))
          (should (string-search "text two" (plist-get (test-mention--read (buffer-string)) :text)))))
      (should (seq-some (lambda (c) (string-search "a.el" c)) (offered "x @./a")))
      ;; After a range nothing.
      (should-not (offered "@a.el:"))
      (should-not (offered "plain ./a")))))

(ert-deftest familiar-mention/a-remote-name-opens-no-connection-while-typed ()
  (cl-letf (((symbol-function 'file-exists-p)
             (lambda (f) (when (string-match-p "\\`/ssh:" f) (error "Looked at %s" f)) nil)))
    (let ((mention (car (familiar-mention-parse "@/ssh:nohost:/etc/hosts:3" "/tmp/"))))
      (should (eq (plist-get mention :kind) 'file))
      (should (= (plist-get mention :from) 3))
      (should (equal (plist-get mention :file) "/ssh:nohost:/etc/hosts"))
      (should (familiar-mention-face mention)))))

;;;; In familiar-ask

(defun test-mention--ask (prompt origin)
  "What `familiar-ask' sends for PROMPT typed at ORIGIN: (PROMPT . ORIGIN)."
  (let (sent)
    (cl-letf (((symbol-function 'familiar-ask--send)
               (lambda (prompt _follow _echo origin &rest _) (setq sent (cons prompt origin)))))
      (familiar-ask prompt nil (familiar-ask--settle origin prompt)))
    sent))

(ert-deftest familiar-mention/a-prompt-with-names-is-sent-whole ()
  (skip-unless test-mention--available)
  (test-mention--with
    (with-temp-buffer
      (setq default-directory dir)
      (insert "one\ntwo\nthree\n")
      (let* ((origin (list :buffer (current-buffer) :point 1 :region '(1 . 4)
                           :region-token "@region"))
             (sent (test-mention--ask "@region @echo what is @fast/x.md:1 for" origin)))
        ;; The modifier is out, the file's name isn't, the token at the start is.
        (should (string-prefix-p "what is @fast/x.md:1 for" (car sent)))
        (should (equal (plist-get (cdr sent) :region) '(1 . 4)))
        (should (equal (mapcar (lambda (p) (plist-get p :text)) (plist-get (cdr sent) :attached))
                       '("fast file")))
        ;; Token deleted: as if nothing were selected.
        (setq sent (test-mention--ask "what is this" origin))
        (should-not (plist-get (cdr sent) :region))
        (should-not (string-search "Region" (familiar-ask--context (cdr sent))))
        ;; In the middle it stays.
        (setq sent (test-mention--ask "is @region like @a.el" origin))
        (should (equal (car sent) "is @region like @a.el"))
        (should (plist-get (cdr sent) :region))
        (should-error (test-mention--ask "@region " origin) :type 'user-error)
        ;; From Lisp nothing is a name.
        (let (asked)
          (cl-letf (((symbol-function 'familiar-ask--send)
                     (lambda (_p _f _e origin &rest _) (setq asked origin))))
            (familiar-ask "about @a.el" nil (list :buffer (current-buffer) :point 1)))
          (should-not (plist-get asked :attached)))))))

(ert-deftest familiar-mention/nothing-in-a-block-is-a-name ()
  (skip-unless test-mention--available)
  (test-mention--with
    (should (equal (mapcar (lambda (m) (plist-get m :text))
                           (familiar-ask--mentions
                            "@a.el\n#+begin_src python\n@a.el\n#+end_src\n@./a.el" dir))
                   '("@a.el" "@./a.el")))))

(ert-deftest familiar-mention/the-block-in-the-conversation ()
  (skip-unless test-mention--available)
  (test-mention--with
    (let ((block (familiar-ask--attached-block
                  (familiar-ask--attach (familiar-ask--mentions "@a.el:2 @/no/file" dir)))))
      (should (string-match-p "Named in the question as @a.el:2: File .*a.el, line 2" block))
      (should (string-search "#+begin_src emacs-lisp\n;; line 2\n#+end_src" block))
      (should (string-search "@/no/file: not attached (There is no such file)" block)))
    (should (equal (familiar-ask--attached-block nil) ""))))

(ert-deftest familiar-mention/deleting-into-the-token-takes-it-out ()
  (skip-unless test-mention--available)
  (cl-flet ((after (edit &optional command)
              (with-temp-buffer
                (insert "@~/x.el:1-20 why")
                (familiar-ask--token-setup "@~/x.el:1-20")
                (funcall edit)
                (let ((this-command command)) (familiar-ask--token-h))
                (cons (buffer-string) (and familiar-ask--token-overlay t)))))
    (should (equal (after #'ignore) '("@~/x.el:1-20 why" . t)))
    ;; Its last character: all of it.
    (should (equal (after (lambda () (delete-region 12 13))) '("why" . nil)))
    ;; Changed within: a file's name from now on.
    (should (equal (after (lambda () (goto-char 9) (delete-char 1) (insert "2")))
                   '("@~/x.el:2-20 why" . nil)))
    ;; Typing before it leaves it.
    (should (equal (after (lambda () (goto-char 1) (insert "x "))) '("x @~/x.el:1-20 why" . t)))
    ;; An earlier prompt gets it.
    (should (equal (after (lambda () (erase-buffer) (insert "earlier")) 'previous-history-element)
                   '("@~/x.el:1-20 earlier" . t)))
    (should (equal (after (lambda () (erase-buffer) (insert "other")) 'yank) '("other" . nil)))))

(ert-deftest familiar-mention/a-follow-up-names-its-own ()
  "Also when saving took the space of the heading it is typed under."
  (skip-unless test-mention--available)
  (test-mention--with
    (with-temp-buffer
      (org-mode)
      (insert "** about @a.el:1\n\nAn answer.\n\n**\n")
      (let ((before (current-buffer)) sent)
        (familiar-ask--mend-heading)
        (should (string-suffix-p "\n\n** " (buffer-string)))
        (goto-char (point-max))
        (delete-char -1)
        (insert "\nand @a.el:2 @fast")
        (setq familiar-ask--backend 'agent)
        (let ((familiar-ask--origin (list :buffer before :point 1)))
          (cl-letf (((symbol-function 'familiar-ask--agent-send)
                     (lambda (_buf prompt &optional _m _e _r images) (setq sent (cons prompt images)))))
            (familiar-ask--send-here)))
        (should (equal (car sent) "and @a.el:2"))
        (should (equal (mapcar (lambda (p) (plist-get p :text)) (cdr sent)) '(";; line 2")))
        ;; And it is written under the question.
        (should (string-search "@fast\n#+begin_context\nNamed in the question as @a.el:2"
                               (buffer-string)))))))

(ert-deftest familiar-mention/the-token-stays-out-of-the-history ()
  (skip-unless test-mention--available)
  (should (equal (familiar-ask--without-token "@r why" "@r") "why"))
  (should (equal (familiar-ask--without-token "@echo @model:x @r why" "@r") "@echo @model:x why"))
  (should (equal (familiar-ask--without-token "why @r" "@r") "why @r"))
  (should (equal (familiar-ask--without-token "@rest" "@r") "@rest"))
  (let ((familiar-ask-modifiers '("@echo")) (familiar-ask-remember-modifiers t)
        (familiar-ask--draft nil) (familiar-ask-history '("old")) initial)
    (cl-letf (((symbol-function 'read-string)
               (lambda (_p init &rest _)
                 (setq initial init) (push (concat init "x") familiar-ask-history)
                 (concat init "x"))))
      (should (equal (familiar-ask--read nil "@r") "@echo @r x"))
      (should (equal initial "@echo @r "))
      (should (equal familiar-ask-history '("old")))
      (setq familiar-ask--draft "draft")
      (familiar-ask--read nil "@r")
      (should (equal initial "@r draft")))))

(ert-deftest familiar-mention/a-rectangle-is-its-columns ()
  (skip-unless test-mention--available)
  (with-temp-buffer
    (insert "abcd\nefgh\nijkl\n")
    (transient-mark-mode 1)
    (goto-char 2) (push-mark (point) t t)
    (goto-char 14)
    (rectangle-mark-mode 1)
    (cl-letf (((symbol-function 'window-buffer) (lambda (&rest _) (current-buffer))))
      (let ((origin (familiar-ask--capture)))
        (should (equal (plist-get origin :region-text) "bc\nfg\njk"))
        (should (string-search "\nbc\nfg\njk\n" (familiar-ask--context origin)))
        (should-error (familiar-ask--inline-place origin t) :type 'user-error)))))

(ert-deftest familiar-ask-keys/words-are-put-in-front-once ()
  (skip-unless test-mention--available)
  (cl-flet ((after (text &rest words)
              (with-temp-buffer
                (insert text)
                (dolist (w words) (familiar-ask--put-word (car w) (cdr w)))
                (buffer-string))))
    (should (equal (after "why" '("@model:x" "model")) "@model:x why"))
    (should (equal (after "@model:a why @fast that" '("@model:x" "model" "fast")) "@model:x why that"))
    (should (equal (after "@model:a why" '(nil "model")) "why"))
    ;; Names that only begin like it stay.
    (should (equal (after "@fast/x.md @faster" '(nil "fast")) "@fast/x.md @faster")))
  (with-temp-buffer
    (insert "why")
    (dolist (want '("@follow-up why" "@echo why" "@inline why" "why" "@follow-up why"))
      (familiar-ask-prompt-cycle-place)
      (should (equal (buffer-string) want))
      (should (= (point) (point-max))))))

(ert-deftest familiar-ask-keys/a-follow-up-is-written-in-a-buffer ()
  (skip-unless test-mention--available)
  (let ((familiar-ask-prompt-capfs nil) (familiar-ask-history nil) sent)
    (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
              ((symbol-function 'quit-window) (lambda (&rest _) (kill-buffer)))
              ((symbol-function 'familiar-ask--send-here) (lambda () (setq sent (buffer-string)))))
      (with-temp-buffer
        (let ((conversation (current-buffer)) (familiar-ask--origin (list :buffer (current-buffer) :point 1)))
          (org-mode)
          (insert "** one\n\nAnswer.\n\n** and")
          (familiar-ask-mode 1)
          (dolist (send '(nil t))
            (with-current-buffer conversation (familiar-ask-compose-follow-up))
            (with-current-buffer "*familiar-ask prompt*"
              (should (string-prefix-p "and" (buffer-string)))
              (goto-char (point-max)) (insert " two")
              (if send (familiar-ask-edit-send) (familiar-ask-edit-keep))))
          (should (equal sent "** one\n\nAnswer.\n\n** and two two"))
          (should (equal familiar-ask-history '("and two two"))))))))

(ert-deftest familiar-mention/agents-get-text-in-their-own-form ()
  (skip-unless (and test-mention--available (require 'familiar-agent nil t)
                    (require 'familiar-agent-acp nil t)))
  (let* ((whole (list :mention "@a b.el" :title "File /t/a b.el" :file "/t/a b.el" :whole t :lang "elisp" :text "x ``` y"))
         (part (list :mention "@c:2" :title "File /t/c, line 2" :file "/t/c" :text "two"))
         (bad (list :mention "@d" :title nil :error "gone"))
         (session (familiar-agent--make-session :transport 'acp :options nil)))
    (should (equal (familiar-agent-attachments-text "q" (list "/i.png" whole bad))
                   "q\n\nNamed in the question as @a b.el: File /t/a b.el:\n````elisp\nx ``` y\n````\n\nNamed in the question as @d: not attached (gone)"))
    ;; Without embeddedContext: a whole file linked, a part in the text.
    (let ((blocks (familiar-agent-acp--blocks session "q" (list whole part))))
      (should (equal (mapcar (lambda (b) (alist-get 'type b)) blocks) '("text" "resource_link")))
      (should (equal (alist-get 'uri (nth 1 blocks)) "file:///t/a%20b.el"))
      (should (string-search "two" (alist-get 'text (car blocks)))))
    (familiar-agent-acp--put session 'agent
                             '((agentCapabilities (promptCapabilities (embeddedContext . t)))))
    (let ((blocks (familiar-agent-acp--blocks session "q" (list whole part bad))))
      (should (equal (mapcar (lambda (b) (alist-get 'type b)) blocks) '("text" "resource" "resource")))
      (should (equal (map-nested-elt (nth 2 blocks) '(resource text)) "two"))
      (should (string-search "File /t/c, line 2" (alist-get 'text (car blocks))))
      (should (string-search "gone" (alist-get 'text (car blocks)))))))

(provide 'familiar-mention-test)
;;; familiar-mention-test.el ends here
