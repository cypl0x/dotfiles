;;; familiar-test.el --- Tests for familiar -*- lexical-binding: t; -*-
;;
;; No network: `gptel-request' is replaced by a fake that answers instantly
;; with canned text and token counts.  Needs gptel on the load path
;; (familiar-test-helper.el finds it); skipped otherwise.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(load (expand-file-name "familiar-test-helper" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(defconst test-familiar-available
  (and (require 'gptel nil t) (require 'gptel-anthropic nil t)))
(defvar test-familiar-backend
  (when test-familiar-available
    (gptel-make-anthropic "Claude-test" :key "sk-test" :stream t))
  "A Claude backend, as in the real config; creating it attaches model prices.")

(when test-familiar-available
  (load (expand-file-name "../familiar"
                          (file-name-directory (or load-file-name buffer-file-name)))
        nil t))

(defmacro test-familiar--with (reply &rest body)
  "Run BODY with an empty ledger, alerts captured in `alerts', and a fake
`gptel-request' answering REPLY with 1000 input / 200 output tokens.
Requests are captured in `requests' as (PROMPT MODEL SYSTEM)."
  (declare (indent 1))
  `(progn
     (skip-unless test-familiar-available)
     (let* ((familiar-backend test-familiar-backend)
            (familiar-ledger-file (make-temp-file "familiar-ledger"))
            (familiar--spent nil)
            (alerts nil)
            (requests nil)
            (familiar-notify-function (lambda (title body) (push (list title body) alerts))))
       (cl-letf (((symbol-function 'gptel-request)
                  (cl-function
                   (lambda (prompt &key callback system stream &allow-other-keys)
                     (push (list prompt gptel-model system) requests)
                     (let ((info (list :tokens (list :input 1000 :output 200 :cached 0))))
                       (if stream
                           (progn (funcall callback ,reply info)
                                  (funcall callback t info))
                         (funcall callback ,reply info)))))))
         (unwind-protect (progn ,@body)
           (delete-file familiar-ledger-file))))))

(ert-deftest familiar/cost-uses-gptel-prices-and-cache-discount ()
  (skip-unless test-familiar-available)
  ;; Haiku 5.5: $0.10 in, $0.50 out per MTok.
  (should (< (abs (- (familiar-cost 'claude-haiku-5-5 '(:input 1000000 :output 1000000 :cached 0))
                     0.6))
             1e-9))
  (should (< (abs (- (familiar-cost 'claude-haiku-5-5 '(:input 0 :output 0 :cached 1000000))
                     0.01))
             1e-9))
  ;; Written into the cache: part of the input, and a quarter dearer.
  (should (< (abs (- (familiar-cost 'claude-haiku-5-5 '(:input 1000000 :output 0 :cached 0 :cache 1000000))
                     0.125))
             1e-9)))

(ert-deftest familiar/tiers-and-escalation ()
  (skip-unless test-familiar-available)
  (should (eq (familiar--model 'commit) 'claude-haiku-5-5))
  (should (eq (familiar--model 'commit t) 'claude-sonnet-5-6))
  (should (eq (familiar--model 'fix) 'claude-sonnet-5-6))
  (should (eq (familiar--model 'fix t) 'claude-opus-5-6))
  ;; The top tier does not overflow.
  (let ((familiar-task-tiers '((x . deep))))
    (should (eq (familiar--model 'x t) 'claude-opus-5-6))))

(ert-deftest familiar/requests-are-recorded-in-ledger ()
  (test-familiar--with "ok"
    (familiar-request "hi" :task 'commit :callback #'ignore)
    (let ((e (car (familiar--ledger))))
      (should (eq (nth 1 e) 'claude-haiku-5-5))
      (should (eq (nth 2 e) 'commit))
      (should (equal (seq-subseq e 3 6) '(1000 200 0)))
      (should (> (familiar-spent) 0)))))

(ert-deftest familiar/streamed-requests-recorded-once ()
  (test-familiar--with "chunk"
    (familiar-request "hi" :task 'explain :stream t :callback #'ignore)
    (should (= 1 (length (familiar--ledger))))))

(ert-deftest familiar/budget-alerts-fire-once-per-threshold ()
  (test-familiar--with "ok"
    (let ((familiar-budget 0.0003)        ; one fake haiku call costs $0.0002
          (familiar-budget-alerts '(0.5 0.8)))
      (familiar-request "a" :task 'commit :callback #'ignore)
      (should (= 1 (length alerts)))      ; crossed 50%
      (familiar-request "b" :task 'commit :callback #'ignore)
      (should (= 2 (length alerts))))))   ; crossed 80%, 50% not repeated

(ert-deftest familiar/failures-alert ()
  (test-familiar--with nil
    (familiar-request "a" :task 'commit :callback #'ignore)
    (should (string-match-p "failed" (caar alerts)))))

(ert-deftest familiar/unfence ()
  (skip-unless test-familiar-available)
  (should (equal (familiar--unfence "```elisp\n(a)\n(b)\n```") "(a)\n(b)"))
  (should (equal (familiar--unfence "  plain\n") "plain")))

(ert-deftest familiar/fix-inserts-smerge-proposal-for-defun ()
  (test-familiar--with "(defun f ()\n  2)"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert ";; head\n(defun f ()\n  1)\n;; tail\n")
      (goto-char (point-min)) (forward-line 2)
      (familiar-fix "make it return 2")
      (should (bound-and-true-p smerge-mode))
      (should (string-match-p
               "<<<<<<< current\n(defun f ()\n  1)\n=======\n(defun f ()\n  2)\n>>>>>>> familiar\n"
               (buffer-string)))
      ;; Accepting the proposal leaves clean code.
      (goto-char (point-min))
      (smerge-next)
      (smerge-keep-lower)
      (should (equal (buffer-string) ";; head\n(defun f ()\n  2)\n;; tail\n")))))

(ert-deftest familiar/fix-identical-proposal-changes-nothing ()
  (test-familiar--with "(defun f ()\n  1)"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f ()\n  1)\n")
      (goto-char 3)
      (familiar-fix "noop")
      (should (equal (buffer-string) "(defun f ()\n  1)\n")))))

(ert-deftest familiar/explain-streams-into-output-buffer ()
  (test-familiar--with "It returns one."
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f () 1)\n")
      (goto-char 3)
      (cl-letf (((symbol-function 'display-buffer) #'ignore))
        (familiar-explain))
      (should (string-match-p "(defun f () 1)" (car (car requests))))
      (with-current-buffer "*familiar*"
        (should (string-match-p "It returns one." (buffer-string)))
        (should (string-match-p "1000 in / 200 out" header-line-format))))))

(ert-deftest familiar/explain-reads-the-source-before-showing-output ()
  ;; Showing the output can make another buffer current (seen live: the
  ;; code fence was labelled with that buffer's mode, "+dashboard").
  (test-familiar--with "ok"
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f () 1)\n")
      (goto-char 3)
      (cl-letf (((symbol-function 'display-buffer)
                 (lambda (&rest _) (set-buffer (get-buffer-create " other")))))
        (familiar-explain))
      (should (string-match-p "```emacs-lisp\n(defun f () 1)" (car (car requests)))))))

(ert-deftest familiar/elisp-location-names-the-emacs-version ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (should (string-match-p (concat ", Emacs " (regexp-quote emacs-version))
                            (familiar--describe-location (point)))))
  (with-temp-buffer
    (text-mode)
    (should-not (string-match-p "Emacs" (familiar--describe-location (point))))))

(ert-deftest familiar/commit-message-from-staged-diff-in-house-style ()
  (test-familiar--with "feat(x): add file"
    (let* ((repo (make-temp-file "familiar-repo" t))
           (default-directory (file-name-as-directory repo)))
      (unwind-protect
          (progn
            (dolist (args '(("init" "-q" "-b" "main")
                            ("-c" "user.name=t" "-c" "user.email=t@t"
                             "commit" "-q" "--allow-empty" "-m" "chore: start")))
              (apply #'process-file "git" nil nil nil args))
            (write-region "hello\n" nil "a.txt")
            (process-file "git" nil nil nil "add" "a.txt")
            (with-temp-buffer
              (insert "\n# Please enter the commit message\n")
              (familiar-commit-message)
              (should (string-prefix-p "feat(x): add file\n" (buffer-string)))
              (let ((prompt (car (car requests))))
                (should (string-match-p "chore: start" prompt))   ; house style
                (should (string-match-p "\\+hello" prompt)))))    ; staged diff
        (delete-directory repo t)))))

(ert-deftest familiar/commit-message-refuses-empty-stage ()
  (test-familiar--with "x"
    (let* ((repo (make-temp-file "familiar-repo" t))
           (default-directory (file-name-as-directory repo)))
      (unwind-protect
          (progn
            (process-file "git" nil nil nil "init" "-q")
            (with-temp-buffer
              (should-error (familiar-commit-message) :type 'user-error)
              (should-not requests)))
        (delete-directory repo t)))))


(defmacro test-familiar--in-repo (&rest body)
  "Run BODY in a fresh git repo with one commit and `repo' bound."
  `(let* ((repo (file-name-as-directory (make-temp-file "familiar-repo" t)))
          (default-directory repo))
     (unwind-protect
         (progn
           (dolist (args '(("init" "-q" "-b" "main")
                           ("-c" "user.name=t" "-c" "user.email=t@t"
                            "commit" "-q" "--allow-empty" "-m" "start")))
             (apply #'process-file "git" nil nil nil args))
           ,@body)
       (delete-directory repo t))))

(ert-deftest familiar/review-prefers-staged-changes ()
  (test-familiar--with "Looks fine."
    (test-familiar--in-repo
     (write-region "staged\n" nil "a.txt")
     (process-file "git" nil nil nil "add" "a.txt")
     (write-region "unstaged\n" nil "b.txt")
     (process-file "git" nil nil nil "add" "-N" "b.txt")
     (cl-letf (((symbol-function 'display-buffer) #'ignore))
       (familiar-review))
     (let ((prompt (caar requests)))
       (should (string-match-p "these staged changes" prompt))
       (should (string-match-p "\\+staged" prompt))
       (should-not (string-match-p "\\+unstaged" prompt)))
     ;; Reviews default to the smart tier.
     (should (eq (nth 1 (car requests)) 'claude-sonnet-5-6)))))

(ert-deftest familiar/review-falls-back-to-unstaged-and-truncates ()
  (test-familiar--with "ok"
    (test-familiar--in-repo
     (write-region "x\n" nil "a.txt")
     (process-file "git" nil nil nil "add" "a.txt")
     (process-file "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@t"
                   "commit" "-q" "-m" "a")
     (write-region (make-string 5000 ?y) nil "a.txt")
     (let ((familiar-review-max-chars 1000))
       (cl-letf (((symbol-function 'display-buffer) #'ignore))
         (familiar-review)))
     (let ((prompt (caar requests)))
       (should (string-match-p "these unstaged changes" prompt))
       (should (string-match-p "truncated by familiar-review-max-chars" prompt))
       (should (< (length prompt) 1300))))))

(ert-deftest familiar/review-refuses-clean-tree ()
  (test-familiar--with "x"
    (test-familiar--in-repo
     (should-error (familiar-review) :type 'user-error)
     (should-not requests))))

(ert-deftest familiar/explain-compilation-error-sends-message-and-locus ()
  (test-familiar--with "Undefined variable."
    (let* ((dir (file-name-as-directory (make-temp-file "familiar-build" t)))
           (default-directory dir))
      (unwind-protect
          (progn
            (write-region "line one\nline two\n(boom)\nline four\n" nil "src.el")
            (with-current-buffer (get-buffer-create "*familiar-test-compilation*")
              (let ((inhibit-read-only t)) (erase-buffer))
              (setq default-directory dir)
              (insert "make: building\nsrc.el:3:2: error: void-variable boom\n  more detail\n")
              (compilation-mode)
              (compilation--ensure-parse (point-max))
              (goto-char (point-min)) (forward-line 1)
              (cl-letf (((symbol-function 'display-buffer) #'ignore))
                (familiar-explain-compilation-error))
              (kill-buffer))
            (let ((prompt (caar requests)))
              (should (string-match-p "error: void-variable boom" prompt))
              (should (string-match-p "more detail" prompt))
              (should (string-match-p "src.el" prompt))
              (should (string-match-p "error on line 3" prompt))
              (should (string-match-p "(boom)" prompt))))
        (delete-directory dir t)))))

(ert-deftest familiar/explain-compilation-error-needs-an-error ()
  (test-familiar--with "x"
    (with-temp-buffer
      (insert "all good\n")
      (compilation-mode)
      (goto-char (point-min))
      (should-error (familiar-explain-compilation-error) :type 'user-error)
      (should-not requests))))


(ert-deftest familiar/prices-fall-back-when-gptel-lacks-the-model ()
  "An older gptel without the model's metadata must not make spend $0."
  (skip-unless test-familiar-available)
  (let ((in (get 'claude-haiku-5-5 :input-cost))
        (out (get 'claude-haiku-5-5 :output-cost)))
    (unwind-protect
        (progn
          (put 'claude-haiku-5-5 :input-cost nil)
          (put 'claude-haiku-5-5 :output-cost nil)
          (should (equal (familiar--prices 'claude-haiku-5-5) '(0.10 . 0.50)))
          (should (> (familiar-cost 'claude-haiku-5-5 '(:input 1000)) 0)))
      (put 'claude-haiku-5-5 :input-cost in)
      (put 'claude-haiku-5-5 :output-cost out))))

(ert-deftest familiar/unknown-price-warns-once-and-counts-zero ()
  (skip-unless test-familiar-available)
  (let ((familiar--unpriced-warned nil) (warnings 0))
    (cl-letf (((symbol-function 'display-warning) (lambda (&rest _) (cl-incf warnings))))
      (should (= 0 (familiar-cost 'claude-unknown-9 '(:input 1000 :output 10))))
      (familiar-cost 'claude-unknown-9 '(:input 1))
      (should (= warnings 1)))))


(ert-deftest familiar/handoff-picks-first-available-target ()
  (skip-unless test-familiar-available)
  (let* ((sent nil)
         (familiar-handoff-targets
          `((dead :available ignore :send ,(lambda (_) (error "Not me")))
            (live :available always :send ,(lambda (text) (setq sent text)))
            (later :available always :send ,(lambda (_) (error "Not me either"))))))
    (with-temp-buffer
      (emacs-lisp-mode)
      (insert "(defun f () 1)\n")
      (goto-char 3)
      (should (eq (familiar-handoff "Make it return 2.") 'live)))
    (should (string-prefix-p "Make it return 2.\n\nIn `" sent))
    (should (string-match-p "(defun f () 1)" sent))))

(ert-deftest familiar/handoff-context-names-file-and-lines ()
  (skip-unless test-familiar-available)
  (let ((file (make-temp-file "familiar-ctx" nil ".el")))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (insert ";; x\n(defun g ()\n  2)\n")
          (goto-char (point-min)) (forward-line 2)
          (let ((ctx (familiar-handoff-context)))
            (should (string-match-p ":2-3`" ctx))
            (should (string-match-p "(defun g ()" ctx)))
          (set-buffer-modified-p nil)
          (kill-buffer))
      (delete-file file))))

(ert-deftest familiar/handoff-clipboard-fallback ()
  (skip-unless test-familiar-available)
  (let ((kill-ring nil))
    (with-temp-buffer
      (insert "plain text here\n")
      (should (eq (familiar-handoff "Explain.") 'clipboard)))
    (should (string-prefix-p "Explain." (car kill-ring)))))


;;; familiar-mcp (tool functions; the MCP wiring is tested live)

(load (expand-file-name "../familiar-mcp"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defmacro test-familiar--with-elisp-file (content &rest body)
  "Write CONTENT to a temp .el file bound to `file' and run BODY."
  `(let ((file (make-temp-file "familiar-mcp" nil ".el" ,content)))
     (cl-letf (((symbol-function 'mcp-server-lib-tool-throw)
                (lambda (msg) (error "%s" msg))))
       (unwind-protect (progn ,@body)
         (when-let* ((b (find-buffer-visiting file))) (kill-buffer b))
         (delete-file file)))))

(ert-deftest familiar-mcp/definitions-via-elisp-xref ()
  (test-familiar--with-elisp-file
   ";;; x -*- lexical-binding: t -*-\n(defun my-f (s)\n  (string-trim s))\n"
   (let ((out (familiar-mcp-definitions file "3" "string-trim")))
     (should (string-match-p "\\[definitions via elisp\\]" out))
     ;; A real line, not "?": elisp locations are resolved via markers.
     (should (string-match-p "subr\\(-x\\)?\\.el:[0-9]+: (defun string-trim)" out)))))

(ert-deftest familiar-mcp/outline-lists-definitions-with-lines ()
  (test-familiar--with-elisp-file
   ";;; x -*- lexical-binding: t -*-\n(defun alpha () 1)\n\n(defvar beta 2)\n(defun gamma () 3)\n"
   (let ((out (familiar-mcp-outline file)))
     (should (string-match-p "^2: .*alpha" out))
     (should (string-match-p "^5: .*gamma" out)))))

(ert-deftest familiar-mcp/powers-decide-the-tools ()
  (let ((ids (lambda () (mapcar (lambda (spec) (plist-get (cdr spec) :id))
                                (familiar-mcp--tool-specs)))))
    (let ((familiar-mcp-powers nil))
      (should (equal (funcall ids) '("definitions" "references" "outline"))))
    (let ((familiar-mcp-powers '(buffers eval edit)))
      (should (equal (funcall ids) '("definitions" "references" "outline" "buffer_text"
                                     "messages" "eval_elisp" "load_files" "edit_file"))))))

(ert-deftest familiar-mcp/eval-elisp ()
  (cl-letf (((symbol-function 'mcp-server-lib-tool-throw) (lambda (msg) (error "%s" msg))))
    (should (equal (familiar-mcp-eval-elisp "(+ 40 2)") "42"))
    ;; Several forms, lexical: the last one's value.
    (should (equal (familiar-mcp-eval-elisp "(setq test-familiar--x 1) (let ((y 2)) (funcall (lambda () (+ y test-familiar--x))))")
                   "3"))
    (should (equal (familiar-mcp-eval-elisp "\"a\nb\"") "\"a\nb\""))
    ;; A question fails the call; it doesn't wait for anybody.
    (should (string-match-p "asked a question"
                            (cadr (should-error (familiar-mcp-eval-elisp "(y-or-n-p \"Sure? \")")))))
    (should-error (familiar-mcp-eval-elisp "(car 1)"))
    (should-error (familiar-mcp-eval-elisp "(unbalanced"))
    (should-error (familiar-mcp-eval-elisp "   "))
    ;; Many short sleeps, not one long one: a sleep-for checks timers only
    ;; while its time lasts, so a machine busy past its end (one run of the
    ;; suite took exactly 2.0 s here) returned without the timeout firing.
    (let ((familiar-mcp-eval-timeout 0.2))
      (should (string-match-p "Timed out"
                              (cadr (should-error (familiar-mcp-eval-elisp "(dotimes (_ 40) (sleep-for 0.05))"))))))
    (let ((familiar-mcp-max-chars 10))
      (should (string-match-p "more characters cut" (familiar-mcp-eval-elisp "(make-string 50 ?x)"))))))

(ert-deftest familiar-mcp/buffer-text-and-messages ()
  (cl-letf (((symbol-function 'mcp-server-lib-tool-throw) (lambda (msg) (error "%s" msg))))
    (with-temp-buffer
      (rename-buffer "*familiar-mcp-test*" t)
      (insert "one\ntwo\nthree\n")
      (should (equal (familiar-mcp-buffer-text (buffer-name)) "one\ntwo\nthree\n"))
      (should (equal (familiar-mcp-buffer-text (buffer-name) "2" "2") "two\n"))
      (should-error (familiar-mcp-buffer-text (buffer-name) "x")))
    (should-error (familiar-mcp-buffer-text "*no such buffer*"))
    (message "familiar-mcp-test %s" "marker")
    (should (string-match-p "familiar-mcp-test marker" (familiar-mcp-messages "5")))))

(ert-deftest familiar-mcp/edit-file-through-its-buffer ()
  (cl-letf (((symbol-function 'mcp-server-lib-tool-throw) (lambda (msg) (error "%s" msg))))
    (let ((file (make-temp-file "familiar-mcp" nil ".org" "* a\nalpha\n* b\nbeta\nbeta\n"))
          (familiar-mcp-edit-function nil))
      (unwind-protect
          (progn
            ;; Not open: opened, changed, saved.
            (should (string-match-p "changed and saved" (familiar-mcp-edit-file file "alpha" "ALPHA")))
            (should (string-search "ALPHA" (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should-error (familiar-mcp-edit-file file "beta" "x"))     ; twice
            (should-error (familiar-mcp-edit-file file "gamma" "x"))    ; not there
            (should-error (familiar-mcp-edit-file "rel.org" "a" "b")) ; relative
            ;; Open with the user's unsaved edit: both kept, nothing saved.
            (with-current-buffer (find-buffer-visiting file)
              (goto-char (point-max)) (insert "mine\n"))
            (should (string-match-p "not saved" (familiar-mcp-edit-file file "* b" "* B")))
            (with-current-buffer (find-buffer-visiting file)
              (should (string-search "* B" (buffer-string)))
              (should (string-search "mine" (buffer-string))))
            (should-not (string-search "* B" (with-temp-buffer (insert-file-contents file) (buffer-string))))
            ;; A merging function, if set, is used.
            (let* ((called nil)
                   (familiar-mcp-edit-function
                    (lambda (f fn) (setq called f)
                      (with-current-buffer (find-buffer-visiting f)
                        (save-excursion (goto-char (point-min)) (funcall fn)))
                      'in-buffer)))
              (familiar-mcp-edit-file file "mine" "MINE")
              (should (equal called file))))
        (when-let* ((b (find-buffer-visiting file)))
          (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b))
        (delete-file file)))))

(ert-deftest familiar-mcp/errors-are-reported ()
  (test-familiar--with-elisp-file
   "(defun a () 1)\n"
   (should-error (familiar-mcp-definitions file "0" "a"))
   (should-error (familiar-mcp-definitions file "1" "nonexistent-xyz"))
   (should-error (familiar-mcp-outline "/nonexistent/file.el"))))

(ert-deftest familiar-mcp/reads-the-file-as-on-disk ()
  ;; An agent edits the file after an earlier call left a buffer behind.
  (test-familiar--with-elisp-file
   "(defun alpha () 1)\n"
   (familiar-mcp-outline file)
   (with-temp-file file (insert "\n\n(defun beta () 2)\n"))
   (set-file-times file (time-add nil 5))
   (should (string-match-p "^3: .*beta" (familiar-mcp-outline file)))
   ;; Unsaved edits in Emacs and a newer file on disk: refuse, don't guess.
   (with-current-buffer (find-buffer-visiting file) (insert ";; edit\n"))
   (set-file-times file (time-add nil 10))
   (should-error (familiar-mcp-outline file))
   (with-current-buffer (find-buffer-visiting file) (set-buffer-modified-p nil))))

(ert-deftest familiar-mcp/tool-specs-are-read-only ()
  (dolist (spec familiar-mcp--tools)
    (should (fboundp (car spec)))
    (should (plist-get (cdr spec) :read-only))))


(ert-deftest familiar/name-suggestion-parses-name-and-path ()
  (test-familiar--with "`nix-flake-notes.org`\n~/dotfiles/notes/nix-flake-notes.org\n"
    (with-temp-buffer
      (org-mode)
      (insert "* Flake inputs\nnixpkgs follows ...")
      (let (got)
        (familiar--name-suggestion (lambda (s) (setq got s)))
        (should (equal got '("nix-flake-notes.org" . "~/dotfiles/notes/nix-flake-notes.org")))
        ;; Fast tier, and the contents went along.
        (should (eq (nth 1 (car requests)) 'claude-haiku-5-5))
        (should (string-match-p "Flake inputs" (nth 0 (car requests))))
        (should (eq (nth 2 (car (last (familiar--ledger)))) 'name))))))


(ert-deftest familiar/stream-follows-windows-at-the-end ()
  (skip-unless test-familiar-available)
  (let ((buf (get-buffer-create "*familiar-follow-test*")))
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer buf)
          (let ((w (selected-window))
                (cb (familiar--stream-into buf)))
            (funcall cb "line 1\n" nil)
            (should (= (window-point w) (with-current-buffer buf (point-max))))
            ;; Reading above: the window stays where it is.
            (set-window-point w 1)
            (funcall cb "line 2\n" nil)
            (should (= (window-point w) 1))))
      (kill-buffer buf))))


(provide 'familiar-test)
;;; familiar-test.el ends here

;;;; Analytics

(defun test-familiar--ledger-lines (entries)
  "A ledger file holding ENTRIES (lists as the ledger keeps them)."
  (let ((file (make-temp-file "familiar-ledger")))
    (with-temp-file file (dolist (e entries) (prin1 e (current-buffer)) (insert "\n")))
    file))

(ert-deftest familiar-analytics/figures-groups-and-quantiles ()
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let* ((now (format-time-string "%FT%T%z"))
         (familiar-ledger-file
          (test-familiar--ledger-lines
           `((,now claude-haiku-5-5 commit 1000 100 0 0.001)
             (,now claude-haiku-5-5 commit 1000 100 1000 0.002)
             (,now claude-sonnet-5-5 fix 200 50 0 0.010))))
         (familiar-budget 1.0))
    (unwind-protect
        (let* ((reqs (familiar-analytics--requests))
               (figs (familiar-analytics--figures reqs reqs)))
          (should (= (plist-get figs :requests) 3))
          (should (< (abs (- (plist-get figs :spent) 0.013)) 1e-9))
          (should (= (plist-get figs :cached) 1000))
          (should (< (abs (- (plist-get figs :left) 0.987)) 1e-9))
          (should (plist-get figs :runs-out))
          (should (equal (mapcar #'car (familiar-analytics--group #'familiar-analytics--req-task reqs)) '(fix commit)))
          (should (= (familiar-analytics--quantile '(5 1 3 2 4) 0.5) 3))
          (should (= (familiar-analytics--quantile '(5 1 3 2 4) 0.95) 5))
          (should (= (length (familiar-analytics--days reqs)) 1)))
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-analytics/a-day-of-23-or-25-hours-is-one-day ()
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let ((tz (getenv "TZ")))
    (unwind-protect
        (progn
          (setenv "TZ" "Europe/Berlin")
          (pcase-dolist (`(,start . ,first) '(("2026-10-25 00:30" "2026-10-25" "2026-10-26" "2026-10-27")
                                             ("2026-03-28 23:30" "2026-03-28" "2026-03-29" "2026-03-30")))
            (let ((days (mapcar #'car (familiar-analytics--days
                                       (list (familiar-analytics--req-make :time (date-to-time start) :cost 0.0))))))
              (should (equal (seq-take days 3) first))
              (should (equal days (seq-uniq days))))))
      (setenv "TZ" tz))))

(ert-deftest familiar-analytics/failed-requests-are-counted-apart ()
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let* ((now (format-time-string "%FT%T%z"))
         (familiar-ledger-file
          (test-familiar--ledger-lines
           (append (cl-loop repeat 2 collect `(,now claude-sonnet-5-5 fix 2000 400 0 0.02 4.0 nil nil))
                   (cl-loop repeat 3 collect `(,now claude-sonnet-5-5 fix 0 0 0 0.0 30.0 nil error)))))
         (familiar-budget 10.0))
    (unwind-protect
        (with-temp-buffer
          (familiar-analytics-mode)
          (familiar-analytics--render)
          (let ((text (buffer-string)))
            (should (string-match-p "spent on 2 requests" text))
            (should (string-match-p "3 more failed" text))
            ;; Still under reliability: 3 of 5.
            (should (string-match-p "3 (60%)" text))))
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-analytics/who-answered ()
  "Answers on the subscription: counted, worth their API price, spent nothing."
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let* ((now (format-time-string "%FT%T%z"))
         (familiar-ledger-file
          (test-familiar--ledger-lines
           `((,now claude-haiku-5-5 commit 1000 100 1000 0.002)
             (,now claude-haiku-5-5 ask 500 50 2000 0.0 1.5 nil nil agent 0.004)
             (,now claude-haiku-5-5 ask 500 50 0 0.0 1.5 nil nil agent 0.001)
             (,now claude-haiku-5-5 ask 500 50 0 0.003 1.5 nil nil agent-api 0.003))))
         (familiar-budget 1.0)
         (csv (make-temp-file "familiar-csv")))
    (unwind-protect
        (let* ((reqs (familiar-analytics--requests))
               (backends (familiar-analytics--backends reqs)))
          (should (equal (mapcar #'car backends) '(api agent agent-api)))
          (should (= (plist-get (cdr (assq 'agent backends)) :requests) 2))
          (should (= (plist-get (cdr (assq 'agent backends)) :spent) 0.0))
          (should (< (abs (- (plist-get (cdr (assq 'agent backends)) :worth) 0.005)) 1e-9))
          (should (< (abs (- (plist-get (cdr (assq 'agent-api backends)) :spent) 0.003)) 1e-9))
          ;; Older entries have no backend: the API's.
          (should (eq (familiar-analytics--req-backend (car reqs)) 'api))
          ;; The budget counts what was billed.
          (should (< (abs (- (plist-get (familiar-analytics--figures reqs reqs) :spent) 0.005)) 1e-9))
          ;; The cache saved nothing on answers that cost nothing.
          (should (= (familiar-analytics--saved (seq-filter #'familiar-analytics--subscription-p reqs))
                     0))
          ;; On the page, and in the CSV.
          (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
                    ((symbol-function 'familiar-analytics--svg-p) (lambda () nil)))
            (save-current-buffer (familiar-analytics))
            (with-current-buffer "*familiar analytics*"
              (should (string-match-p
                       "The subscription answered 2 of 4 requests (50%): \\$0\\.00500 at API prices, not billed"
                       (buffer-string)))
              (should (string-match-p "1 of the agent's answers were billed to an API key"
                                      (buffer-string)))
              (kill-buffer)))
          (familiar-analytics-csv csv)
          (with-temp-buffer
            (insert-file-contents csv)
            (should (string-match-p ",status,backend,api_equivalent_usd$" (buffer-string)))
            (should (string-match-p ",ok,agent,0\\.0040000$" (buffer-string)))
            (should (string-match-p ",ok,api,0\\.0020000$" (buffer-string)))))
      (delete-file csv)
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-analytics/the-subscription-has-limits-not-costs ()
  "With most answers on the subscription the page counts worth and limits."
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (require 'familiar-agent)
  (let* ((now (format-time-string "%FT%T%z")) (time (float-time))
         (familiar-agent-limits-file (make-temp-file "familiar-limits"))
         (familiar-agent--limits-noted nil) (familiar-agent-rate-limit nil)
         (resets (floor (+ time (* 0.5 604800))))
         (familiar-ledger-file
          (test-familiar--ledger-lines
           (append `((,now claude-haiku-5-5 commit 1000 100 0 0.5))
                   (cl-loop repeat 4 collect `(,now claude-sonnet-5-6 ask 500 50 0 0.0 1.5 nil nil agent 0.25)))))
         (familiar-budget 1.0)
         (familiar-analytics-other-work-function (lambda (_since) 9.0)))
    (unwind-protect
        (progn
          ;; Noted when it changes, not each time it is told.
          (dolist (used '(0.3 0.301 0.6 0.8))
            (familiar-agent--note-limits (list :windows (list (list "seven_day" used resets)))))
          (should (equal (mapcar #'caddr (familiar-analytics--limit-notes)) '(0.3 0.6 0.8)))
          (let ((week (car (familiar-analytics-limits))))
            (should (= (plist-get week :used) 0.8))
            (should (< (abs (- (plist-get week :passed) 0.5)) 0.01))
            (should (< (abs (- (plist-get week :forecast) 1.6)) 0.05))
            ;; Half the week took 80%: the rest is gone after another eighth.
            (should (< (abs (- (plist-get week :full) (+ time (* 0.125 604800)))) 7200)))
          ;; Begun anew since: it says nothing any more.
          (should-not (familiar-analytics-limits (+ resets 1)))
          (with-temp-buffer
            (familiar-analytics-mode)
            (familiar-analytics--render)
            (let ((text (buffer-string)))
              (dolist (part '("on the subscription" "The plan's limits" " 80% used" "at this pace used up"
                              "familiar is 10.0%" "worth at API prices, not billed: 4 requests"
                              "Over the API in the same time: 1 requests" "What uses the plan most"))
                (should (string-search part text)))
              (should-not (string-search "Budget" text))
              ;; The most worth it first.
              (should (< (string-search "is used up before" text) (string-search "was still billed over the API" text))))
            (familiar-analytics-scope 'all)
            (should (string-search "The subscription answered 4 of 5" (buffer-string)))
            (should (string-search "Budget" (buffer-string)))))
      (delete-file familiar-agent-limits-file)
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-analytics/recommends-the-fast-tier-for-short-answers ()
  "A task answering in a few tokens on the smart tier gets a recommendation with its saving."
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let* ((now (format-time-string "%FT%T%z"))
         (familiar-ledger-file
          (test-familiar--ledger-lines
           (cl-loop repeat 6 collect `(,now claude-sonnet-5-5 rename 3000 20 0 0.0093))))
         (familiar-budget 10.0)
         (familiar-models '((fast . claude-haiku-5-5) (smart . claude-sonnet-5-5))))
    (unwind-protect
        (cl-letf (((symbol-function 'familiar-cost) (lambda (_m tokens) (* 1e-6 (plist-get tokens :input)))))
          (let* ((reqs (familiar-analytics--requests))
                 (insights (familiar-analytics-insights reqs reqs (familiar-analytics--figures reqs reqs)))
                 (rec (cl-find-if (lambda (i) (string-match-p "rename could run on the fast tier" (nth 1 i))) insights)))
            (should rec)
            (should (string-match-p "would have cost \\$0\\.018 instead of \\$0\\.056" (nth 2 rec)))
            (should (cl-find-if (lambda (i) (equal (nth 1 i) "Budget forecast")) insights))))
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-analytics/renders-every-section-in-text ()
  "Without SVG (batch), every section renders as text."
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let* ((familiar-ledger-file
          (test-familiar--ledger-lines
           `(("2026-11-01T10:00:00+0100" claude-haiku-5-5 commit 1000 100 0 0.001)
             (,(format-time-string "%FT%T%z") claude-sonnet-5-5 fix 200 50 0 0.010))))
         (familiar-budget 10.0))
    (unwind-protect
        (with-temp-buffer
          (familiar-analytics-mode)
          (familiar-analytics--render)
          (dolist (s '("Figures" "Spend per day" "Tokens per day" "When you ask" "Where it goes: tasks"
                       "Statistics per task" "Statistics per model" "Suggestions, the most worth it first"
                       "most expensive requests" "Budget forecast"))
            (should (save-excursion (goto-char (point-min)) (search-forward s nil t))))
          (should (save-excursion (goto-char (point-min)) (re-search-forward "[▁▂▃▄▅▆▇█]" nil t))))
      (delete-file familiar-ledger-file))))

(ert-deftest familiar-analytics/speed-failures-projects-and-the-period-before ()
  "Newer ledger entries carry seconds, project and status; old ones still
read.  The buffer shows the strip, the speed table, projects, the cache's
saving and the change against the period before."
  (skip-unless test-familiar-available)
  (require 'familiar-analytics)
  (let* ((now (format-time-string "%FT%T%z"))
         (old (format-time-string "%FT%T%z" (time-subtract nil (* 10 86400))))
         (familiar-ledger-file
          (test-familiar--ledger-lines
           (append
            `((,old claude-haiku-5-5 commit 1000 100 0 0.001))   ; an old entry: no extra fields
            (cl-loop repeat 9 collect `(,now claude-sonnet-5-5 fix 2000 400 1000 0.02 4.0 "dotfiles" nil))
            (cl-loop repeat 3 collect `(,now claude-sonnet-5-5 fix 0 0 0 0.0 30.0 "dotfiles" error)))))
         (familiar-budget 10.0))
    (unwind-protect
        (cl-letf (((symbol-function 'familiar-cost)
                   (lambda (_m tokens) (* 1e-5 (+ (or (plist-get tokens :input) 0) (or (plist-get tokens :output) 0))))))
          (let ((reqs (familiar-analytics--requests)))
            (should (null (familiar-analytics--req-seconds (car reqs))))
            (should (equal (familiar-analytics--req-project (cadr reqs)) "dotfiles"))
            (should (eq (familiar-analytics--req-status (car (last reqs))) 'error))
            ;; Cached input billed in full would have cost more.
            (should (> (familiar-analytics--saved reqs) 0))
            ;; 3 of 12 timed fail: a warning.
            (should (cl-find-if (lambda (i) (string-match-p "fails 25%" (nth 1 i)))
                                (familiar-analytics-more-insights reqs nil))))
          (with-temp-buffer
            (familiar-analytics-mode)
            (setq familiar-analytics--days 7)
            (familiar-analytics--render)
            (let ((text (buffer-string)))
              (should (string-match-p "Where the money goes" text))
              (should (string-match-p "Speed and reliability per model" text))
              (should (string-match-p "claude-sonnet-5-5 +12 +3 (25%)" text))
              (should (string-match-p "Where it goes: projects" text))
              (should (string-match-p "The cache saved" text))
              ;; Against the 7 days before: 1 request then, 12 now.
              (should (string-match-p "▲" text)))))
      (delete-file familiar-ledger-file))))

(defconst test-familiar--dir (file-name-directory (or load-file-name buffer-file-name))
  "This test directory (its fixtures/).")

(defun test-familiar--sampling-run (policy)
  "Start the fake server (it asks for a completion) under POLICY; its record."
  (let* ((out (make-temp-file "mcp-sampling" nil ".json"))
         (familiar-mcp-sampling policy)
         (familiar-models '((fast . claude-haiku-5-5) (smart . claude-sonnet-5-5)))
         (seen nil))
    (delete-file out)
    (unwind-protect
        (cl-letf (((symbol-function 'familiar-request)
                   (lambda (prompt &rest args)
                     (setq seen (list prompt (plist-get args :model) (plist-get args :system) (plist-get args :task)))
                     (funcall (plist-get args :callback) "hi there" (list :stop-reason "end_turn"))
                     (plist-get args :model))))
          (familiar-mcp-sampling-mode 1)
          (mcp-connect-server "fake-sampler" :command "node"
                              :args (list (expand-file-name "fixtures/mcp-sampling-server.js"
                                                            test-familiar--dir)
                                          out)
                              :syncp t)
          (with-timeout (10 nil)
            (while (not (file-exists-p out)) (accept-process-output nil 0.05)))
          (list :seen seen
                :record (and (file-exists-p out)
                             (json-parse-string (with-temp-buffer (insert-file-contents out) (buffer-string))
                                                :object-type 'plist))))
      (familiar-mcp-sampling-mode -1)
      (ignore-errors (mcp-stop-server "fake-sampler"))
      (when (file-exists-p out) (delete-file out)))))

(ert-deftest familiar-mcp-sampling/quit-at-the-question-still-answers ()
  (skip-unless test-familiar-available)
  (require 'familiar-mcp-sampling)
  (let ((familiar-mcp-sampling--deferred (list (cons 'conn 7))) sent)
    (cl-letf (((symbol-function 'familiar-mcp-sampling--allowed-p) (lambda (&rest _) (signal 'quit nil)))
              ((symbol-function 'jsonrpc--reply) (lambda (_c id _m &rest args) (push (cons id args) sent))))
      (familiar-mcp-sampling--answer "srv" 'conn 7 '(:messages []))
      (should (equal (plist-get (plist-get (cdar sent) :error) :message) "User rejected sampling request"))
      (should-not familiar-mcp-sampling--deferred))))

(ert-deftest familiar-mcp-sampling/server-asks-familiar-answers ()
  "A server asks for a completion: the client offered sampling, familiar
answers on the hinted model (budgeted task mcp-sampling), one reply; and
a refusal is an MCP error, not a hang."
  (skip-unless (and test-familiar-available (executable-find "node") (require 'mcp nil t)))
  (require 'familiar-mcp-sampling)
  (let* ((run (test-familiar--sampling-run 'always))
         (record (plist-get run :record))
         (result (plist-get (plist-get record :reply) :result)))
    (should (plist-member (plist-get record :clientCaps) :sampling))
    (should (equal (plist-get run :seen) '("Say hi" claude-haiku-5-5 "Be brief." mcp-sampling)))
    (should (equal (plist-get (plist-get result :content) :text) "hi there"))
    (should (equal (plist-get result :stopReason) "endTurn"))
    (should-not familiar-mcp-sampling--deferred))
  (let* ((run (test-familiar--sampling-run 'never))
         (reply (plist-get (plist-get run :record) :reply)))
    (should-not (plist-get run :seen))
    (should (equal (plist-get (plist-get reply :error) :message) "User rejected sampling request"))
    ;; Never: not even offered.
    (should-not (plist-member (plist-get (plist-get run :record) :clientCaps) :sampling))))

;;;; The manual

(ert-deftest familiar-test-info-file ()
  "The manual is found next to the library, and every menu entry leads somewhere."
  (let ((file (familiar--info-file)))
    (should (and file (file-readable-p file)))
    (save-window-excursion
      (familiar-info)
      (should (equal Info-current-node "Top"))
      (dolist (node '("Overview" "Installation" "Asking" "The agent" "Tasks"
                      "Completion" "Magit" "The menu" "Cost and analytics"
                      "Bridges" "Writing a transport"))
        (Info-goto-node node)
        (should (equal Info-current-node node))))))

(ert-deftest familiar-test-manual-names-exist ()
  "Every familiar- name the manual mentions is a function, variable or feature."
  (require 'familiar-ask) (require 'familiar-agent) (require 'familiar-agent-claude)
  (require 'familiar-agent-acp) (require 'familiar-agent-tools)
  (require 'familiar-menu) (require 'familiar-magit) (require 'familiar-complete)
  (require 'familiar-analytics) (require 'familiar-history) (require 'familiar-prompts)
  (require 'familiar-rate) (require 'familiar-footprint) (require 'familiar-mcp-http)
  (require 'familiar-babel) (require 'familiar-mcp-socket) (require 'familiar-trace)
  (let ((org (expand-file-name
              "doc/familiar.org"
              (file-name-directory (file-truename (locate-library "familiar")))))
        missing)
    (with-temp-buffer
      (insert-file-contents org)
      (while (re-search-forward "=\\(familiar-[a-z0-9-]+\\)=" nil t)
        (let ((name (intern (match-string 1))))
          (unless (or (fboundp name) (boundp name) (featurep name)
                      (locate-library (symbol-name name))
                      (get name 'transient--layout)
                      (memq name '(familiar-acp)))
            (cl-pushnew name missing)))))
    (should-not missing)))

(ert-deftest familiar/a-model-newer-than-gptel-gets-its-relatives-properties ()
  ;; Unknown to gptel, a model has no :capabilities: no prompt caching, no
  ;; images, and nothing says so.
  (let* ((known '((claude-haiku-5-5 :capabilities (media cache) :input-cost 0.1 :output-cost 0.5)
                  (claude-sonnet-5 :capabilities (media) :input-cost 2 :output-cost 10)
                  (claude-sonnet-5-5 :capabilities (media tool-use cache url)
                                     :context-window 1000 :input-cost 2 :output-cost 10)
                  (gpt-9 :capabilities (media))))
         (gptel--anthropic-models known)
         (familiar-backend nil) (gptel-backend nil)
         (familiar-model-prices '((claude-test-9-1 3.0 15.0))))
    (should (eq (car (familiar--model-relative 'claude-sonnet-5-6 known)) 'claude-sonnet-5-5))
    (should (eq (car (familiar--model-relative 'claude-sonnet-6 known)) 'claude-sonnet-5-5))
    ;; never across families: nothing of claude-opus is known here
    (should-not (familiar--model-relative 'claude-opus-5-6 known))
    (should-not (familiar--model-relative 'claude known))
    (unwind-protect
        (progn
          (setplist 'claude-test-5-6 nil)
          (setplist 'claude-test-9-1 nil)
          (let ((gptel--anthropic-models
                 (append known '((claude-test-5-5 :capabilities (cache) :context-window 200
                                                  :input-cost 99 :output-cost 99)
                                 (claude-test-9-0 :capabilities (cache) :input-cost 1 :output-cost 1)))))
            (should (eq (familiar-adopt-model 'claude-test-5-6) 'claude-test-5-5))
            (should (equal (get 'claude-test-5-6 :capabilities) '(cache)))
            (should (eql (get 'claude-test-5-6 :context-window) 200))
            ;; a relative's price is not this model's: none, so the warning speaks
            (should-not (get 'claude-test-5-6 :input-cost))
            (should-not (familiar--prices 'claude-test-5-6))
            ;; our own table's price is
            (familiar-adopt-model 'claude-test-9-1)
            (should (equal (familiar--prices 'claude-test-9-1) '(3.0 . 15.0)))
            ;; a second call changes nothing
            (should-not (familiar-adopt-model 'claude-test-5-6))))
      (setplist 'claude-test-5-6 nil)
      (setplist 'claude-test-9-1 nil))))

(ert-deftest familiar/an-older-answer-does-not-write-into-the-newer-one ()
  ;; Explain, then explain again before the first has finished: both
  ;; streams wrote into *familiar*, interleaved.
  (cl-letf (((symbol-function 'display-buffer) #'ignore))
    (unwind-protect
        (let* ((first (familiar--stream-into (familiar--output-buffer "one")))
               (buf (get-buffer "*familiar*")))
          (funcall first "A1 " nil)
          (should (equal (with-current-buffer buf (buffer-string)) "A1 "))
          (let ((second (familiar--stream-into (familiar--output-buffer "two"))))
            (funcall first "A2 " nil)
            (funcall second "B1" nil)
            (funcall first nil '(:status "late failure"))
            (funcall first t nil)
            (should (equal (with-current-buffer buf (buffer-string)) "B1"))))
      (when (get-buffer "*familiar*") (kill-buffer "*familiar*")))))

(ert-deftest familiar/fix-survives-its-buffer-being-killed ()
  (let (callback)
    (cl-letf (((symbol-function 'familiar-request)
               (lambda (_prompt &rest args) (setq callback (plist-get args :callback))))
              ((symbol-function 'familiar--propose)
               (lambda (&rest _) (error "Proposed into a dead buffer"))))
      (with-temp-buffer
        (emacs-lisp-mode)
        (insert "(defun f () 1)\n")
        (goto-char 3)
        (familiar-fix "make it 2"))
      ;; the buffer is gone; the answer arrives
      (funcall callback "(defun f () 2)" nil))))

;; gptel's; given a value here so that it is special without gptel loaded.
(defvar gptel--request-alist nil)

(ert-deftest familiar/abort-stops-api-requests-and-busy-agents ()
  (let* ((asked-from (generate-new-buffer "asked-from"))
         ;; With gptel loaded its accessor is compiled in (a struct's is, on
         ;; load too) and no stub of it is called: a real state machine then.
         (fsm1 (if (fboundp 'gptel-make-fsm)
                   (gptel-make-fsm :info (list :buffer asked-from))
                 'fsm1))
         aborted cancelled)
    (unwind-protect
        (let ((gptel--request-alist
               (list (list 'proc1 fsm1) (list 'proc2 fsm1) (list 'proc3 'gone))))
         (cl-letf (((symbol-function 'gptel-fsm-info)
                   (lambda (fsm) (if (eq fsm fsm1) (list :buffer asked-from) (error "No info"))))
                  ((symbol-function 'gptel-abort) (lambda (buffer) (push buffer aborted)))
                  ((symbol-function 'familiar-agent-sessions) (lambda () '(idle busy)))
                  ((symbol-function 'familiar-agent-busy-p) (lambda (s) (eq s 'busy)))
                  ((symbol-function 'familiar-agent-cancel) (lambda (s) (push s cancelled))))
          (should (= (familiar-abort) 2))
          (should (equal aborted (list asked-from)))   ; once per buffer
          (should (equal cancelled '(busy)))
          (let ((gptel--request-alist nil))
            (cl-letf (((symbol-function 'familiar-agent-sessions) (lambda () nil)))
              (should (= (familiar-abort) 0))))))
      (kill-buffer asked-from))))
