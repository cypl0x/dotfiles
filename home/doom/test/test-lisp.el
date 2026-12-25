;;; test/test-lisp.el --- Batch tests for private lisp/ modules -*- lexical-binding: t; -*-
;;
;; Run: home/doom/test/run.sh   (emacs -Q --batch, Doom not required)
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'server)
(load (expand-file-name "shims" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(defvar evil-snipe-disabled-modes)
;; familiar's variables, bound here before familiar is loaded.
(defvar familiar-models)
(defvar familiar-history-directory)
(defvar familiar-history-enabled)

(defconst test-lisp-dir
  (expand-file-name "../lisp/" (file-name-directory (or load-file-name buffer-file-name))))

(load (expand-file-name "+daemon" test-lisp-dir) nil t)
(load (expand-file-name "+vellumory" test-lisp-dir) nil t)


;;; +kitty

(ert-deftest kitty/ask-about-output-shows-its-end ()
  ;; Errors end up at the end; point sits at the start of the output buffer.
  (load (expand-file-name "+kitty" test-lisp-dir) nil t)
  (let (asked)
    (cl-letf (((symbol-function 'require) (lambda (&rest _) t))
              ((symbol-function 'familiar-ask--capture)
               (lambda () (list :buffer (current-buffer) :point (point) :region nil)))
              ((symbol-function 'familiar-ask) (lambda (prompt _fresh origin) (setq asked (list prompt origin)))))
      (with-temp-buffer
        (dotimes (i 500) (insert (format "line %d\n" i)))
        (insert "error: boom")
        (goto-char (point-min))
        (setq-local +kitty--source '(:cmd "make" :cwd "/src"))
        (let ((+kitty-ask-lines 10)) (+kitty/ask-about-output))
        (should (string-match-p "`make` in my terminal (/src)" (car asked)))
        (let ((region (plist-get (cadr asked) :region)))
          (should (= (cdr region) (point-max)))
          (should (string-prefix-p "line 490\n" (buffer-substring (car region) (cdr region)))))))))

(ert-deftest kitty/windows-send-and-keys-through-the-socket ()
  ;; inbox: kitty from Emacs (list tabs, run in a shell, send keys).
  (load (expand-file-name "+kitty" test-lisp-dir) nil t)
  (let* ((dir (make-temp-file "kitty" t))
         (log (expand-file-name "log" dir))
         (fake (expand-file-name "kitten" dir))
         (+kitty-program fake)
         (+kitty--target nil))
    (with-temp-file fake
      (insert "#!/bin/sh\n"
              "echo \"ARGS $*\" >> " log "\n"
              "case \"$*\" in *--stdin*) printf 'STDIN ' >> " log "; cat >> " log "; echo >> " log ";; esac\n"
              "case \"$*\" in *' ls'*) cat <<'EOF'\n"
              "[{\"id\":1,\"is_active\":true,\"tabs\":[{\"id\":2,\"title\":\"build\",\"is_active\":true,\"windows\":["
              "{\"id\":3,\"title\":\"make\",\"cwd\":\"/src\",\"at_prompt\":false,\"is_active\":true,"
              "\"last_reported_cmdline\":\"make -j8\",\"last_cmd_exit_status\":0,"
              "\"foreground_processes\":[{\"cmdline\":[\"/usr/bin/make\",\"-j8\"]}]},"
              "{\"id\":4,\"title\":\"zsh\",\"cwd\":\"/home\",\"at_prompt\":true,\"is_active\":false,"
              "\"last_reported_cmdline\":\"false\",\"last_cmd_exit_status\":1,\"foreground_processes\":[]}]}]}]\n"
              "EOF\n;; esac\n"
              "case \"$*\" in *launch*) echo 9;; esac\n"))
    (set-file-modes fake #o755)
    (unwind-protect
        (cl-letf (((symbol-function '+kitty-sockets) (lambda () '("/run/user/1000/kitty-77")))
                  ((symbol-function '+kitty--active-pid) (lambda (_pids) nil))
                  ((symbol-function 'executable-find) (lambda (p &rest _) (and (equal p "timeout") "/usr/bin/timeout")))
                  ((symbol-function 'completing-read)
                   (lambda (_p table &rest _) (car (last (all-completions "" table))))))
          (let ((ws (+kitty-windows)))
            (should (equal (mapcar (lambda (w) (plist-get w :id)) ws) '(3 4)))
            (should (equal (+kitty--label (car ws)) "build › make"))
            (should (string-match-p "▶ make -j8" (+kitty--annotation (car ws))))
            (should (string-match-p "at the prompt  ✘ last exit 1" (+kitty--annotation (cadr ws)))))
          ;; By name (the @kitty tool): +kitty-windows's own matching mustn't clobber the name's.
          (should (= 4 (plist-get (+kitty--window-by-name "kitty-77:4") :id)))
          ;; Send the line: Enter after it; the window is remembered.
          (with-temp-buffer
            (insert "ls -la\nsecond")
            (goto-char (point-min))
            (+kitty/send))
          (should (equal +kitty--target '("/run/user/1000/kitty-77" . 4)))
          (+kitty/send-key "ctrl+c")
          (let ((default-directory "/tmp/")) (+kitty/cd))
          (with-temp-buffer (insert (with-temp-buffer (insert-file-contents log) (buffer-string)))
            (let ((text (buffer-string)))
              (should (string-match-p "ARGS @ --to unix:/run/user/1000/kitty-77 send-text --match id:4 --stdin\nSTDIN ls -la\r" text))
              (should (string-match-p "send-key --match id:4 ctrl\\+c" text))
              (should (string-match-p "STDIN cd -- /tmp/\r" text))))
          ;; cd refuses a window where a program runs.
          (setq +kitty--target '("/run/user/1000/kitty-77" . 3))
          (should-error (+kitty/cd) :type 'user-error)
          ;; M-ß gets the tools only with @kitty.
          (should-not (+kitty-ask-tools '(echo) nil)))
      (delete-directory dir t))))

;;; +mindreader

(defvar test-mr--ran nil)
(dolist (c '(test-mr-open test-mr-capture test-mr-tag test-mr-finish test-mr-other))
  (defalias c (lambda () (interactive) (push c test-mr--ran))))

(defmacro test-mr--with-events (events &rest body)
  "BODY with EVENTS (COMMAND MODE SECONDS-AGO) as today's recorded flow."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "flows" t)))
          (+usage-flows-directory dir)
          (+usage-flows--pending nil)
          (+mindreader--cache (make-hash-table :test #'equal))
          (now (float-time)))
     (unwind-protect
         (progn
           (with-temp-file (expand-file-name (format-time-string "%F.eld") dir)
             (dolist (e ,events)
               (let ((tm (- now (nth 2 e))))
                 (prin1 (list tm tm (nth 0 e) 1 "x" (nth 1 e) "proj" nil) (current-buffer))
                 (insert "\n"))))
           ,@body)
       (delete-directory dir t))))

(defun test-mr--day (start)
  "One capture flow starting START seconds ago, with typing and noise."
  (list (list 'test-mr-open 'org-mode start)
        (list 'test-mr-capture 'org-mode (- start 5))
        (list 'self-insert-command 'org-mode (- start 6))
        (list 'evil-next-line 'org-mode (- start 7))
        (list 'vertico-next 'minibuffer (- start 8))
        (list 'test-mr-tag 'org-mode (- start 30))
        (list 'test-mr-finish 'org-mode (- start 60))))

(ert-deftest mindreader/predicts-from-the-same-situation-and-walks-a-flow ()
  ;; inbox: M-# shows what I'd do next here, and full flows.
  (load (expand-file-name "+usage-flows" test-lisp-dir) nil t)
  (load (expand-file-name "+mindreader" test-lisp-dir) nil t)
  (test-mr--with-events (append (test-mr--day 4000) (test-mr--day 3000) (test-mr--day 2000)
                                (test-mr--day 1000)
                                (list (list 'test-mr-other 'text-mode 500)))
    (let ((steps (+mindreader-steps)))
      ;; Typing, moving and the minibuffer aren't steps.
      (should (equal (delete-dups (mapcar (lambda (s) (aref s 1)) steps))
                     '(test-mr-open test-mr-capture test-mr-tag test-mr-finish test-mr-other)))
      ;; After the capture, in Org: tagging first.
      (should (eq (caar (+mindreader-predict (list 'test-mr-open 'test-mr-capture 'org-mode "proj") steps))
                  'test-mr-tag))
      ;; The flow from the capture, as a whole.
      (let ((flow (car (+mindreader-flows 'test-mr-capture steps))))
        (should (equal (car flow) '(test-mr-capture test-mr-tag test-mr-finish)))
        (should (= (nth 2 flow) 4))))
    ;; A week ago counts half.
    (should (< (abs (- (+mindreader--weight (- (float-time) (* 7 86400)) (float-time)) 0.5)) 0.01))
    ;; Picking the flow runs its first step, then walks through the rest.
    (let ((+usage-mode t) (test-mr--ran nil) (+mindreader--walk nil) shown)
      (cl-letf (((symbol-function '+mindreader-context)
                 (lambda () (list 'test-mr-finish 'test-mr-open 'org-mode "proj")))
                ((symbol-function 'completing-read)
                 (lambda (_p table &rest _)
                   (seq-find (lambda (c) (string-prefix-p "▶ test-mr-capture" c)) (all-completions "" table))))
                ((symbol-function 'message) (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
        (+mindreader/next)
        (should (equal test-mr--ran '(test-mr-capture)))
        (should (equal +mindreader--walk '(test-mr-tag test-mr-finish)))
        (+mindreader--walk-h)               ; after the first step
        (should (string-match-p "next: test-mr-tag" shown))
        (let ((real-this-command 'test-mr-other) (this-command 'test-mr-other)) (+mindreader--walk-h))
        (should (equal +mindreader--walk '(test-mr-tag test-mr-finish)))   ; in between: still on
        (let ((real-this-command 'test-mr-tag) (this-command 'test-mr-tag)) (+mindreader--walk-h))
        (should (string-match-p "next: test-mr-finish" shown))
        (let ((real-this-command 'test-mr-finish) (this-command 'test-mr-finish)) (+mindreader--walk-h))
        (should (equal shown "Flow done"))
        (should-not +mindreader--walk)))))

;;; +usage-beyond

(ert-deftest usage-beyond/shell-desktop-browser-and-prompts ()
  ;; inbox: +usage should also read the shell, desktop, browser, AI prompts.
  (load (expand-file-name "+usage-beyond" test-lisp-dir) nil t)
  (let* ((now (float-time))
         (rows (append (make-list 5 (list "nix build .#thing --print-build-logs" 1 60.0 "/src" (- now 9000)))
                       (list (list "ssh host" 255 900.0 "/home" (- now 8000))
                             (list "nix develop" 1 3000.0 "/src" (- now 7000))
                             (list "NIXPKGS_ALLOW_UNFREE=1 nix run .#agent" 0 90000.0 "/src" (- now 6000))
                             (list "sudo git push" 0 2.0 "/src" (- now 100)))))
         (shell (+usage-beyond-shell rows)))
    (should (string-match-p "^- nix ×7, failed ×5 (71%)$" shell))   ; nix develop's exit isn't nix's failure
    (should (string-match-p "^- ssh ×1$" shell))                    ; a session's exit status isn't a failure
    (should (string-match-p "^- git ×1$" shell))                    ; after sudo
    (should (string-match-p "×5  nix build .#thing" shell))
    (should (string-match-p "(5 min waited for builds and switches)" shell)))
  ;; One command however spelled: home as ~, \# as #; exit isn't a program.
  (let* ((home (expand-file-name "~"))
         (now (float-time))
         (shell (+usage-beyond-shell
                 (list (list (concat home "/.config/emacs/bin/doom sync") 0 1.0 "/" (- now 50))
                       (list "~/.config/emacs/bin/doom  sync" 0 1.0 "/" (- now 40))
                       (list "~/.config/emacs/bin/doom sync" 0 1.0 "/" (- now 30))
                       (list "nix build .\\#tx --out-link x" 1 1.0 "/" (- now 20))
                       (list "nix build .#tx --out-link x" 1 1.0 "/" (- now 10))
                       (list "exit" 1 0.0 "/" (- now 5))))))
    (should (equal (+usage-beyond--command-key (concat "cd " home "x/y")) (concat "cd " home "x/y")))
    (should (string-match-p "^- ×3  ~/.config/emacs/bin/doom sync$" shell))
    (should (string-match-p "^- ×2  nix build .#tx --out-link x$" shell))
    (should-not (string-match-p "^- exit" shell)))
  ;; Desktop: focus time, switches, glances back.
  (let ((+usage-beyond--desktop (list :focus nil :time nil :switch nil :workspace 0 :back 0))
        (+usage-beyond--current nil) (+usage-beyond--previous nil)
        (+usage-beyond-desktop-directory (make-temp-file "desk" t)))
    (unwind-protect
        (progn
          (+usage-beyond-desktop-event "activewindow>>emacs,init.el" 100)
          (+usage-beyond-desktop-event "activewindow>>firefox,Docs" 400)
          (+usage-beyond-desktop-event "activewindow>>emacs,init.el" 405)
          (+usage-beyond-desktop-event "workspace>>2" 406)
          (+usage-beyond-desktop-event "activewindow>>,"  407)       ; no window: ignored
          (should (equal (alist-get "emacs" (plist-get +usage-beyond--desktop :time) nil nil #'equal) 300))
          (should (equal (alist-get '("emacs" . "firefox") (plist-get +usage-beyond--desktop :switch) nil nil #'equal) 1))
          (should (= 1 (plist-get +usage-beyond--desktop :back)))
          (should (= 1 (plist-get +usage-beyond--desktop :workspace)))
          ;; A night with one window in front is not work; Hyprland gone, none is.
          (let ((+usage-beyond--desktop (list :focus nil :time nil :switch nil :workspace 0 :back 0))
                (+usage-beyond--current '("emacs" . 0)) (+usage-beyond--previous nil))
            (+usage-beyond-desktop-event "activewindow>>firefox,Docs" 40000)
            (should (equal (plist-get +usage-beyond--desktop :time) '(("emacs" . 7200))))
            (+usage-beyond--hypr-gone (make-pipe-process :name "test-hypr" :noquery t :stop t) nil)
            (should +usage-beyond--current)
            (let ((process (make-pipe-process :name "test-hypr" :noquery t)))
              (delete-process process)
              (+usage-beyond--hypr-gone process nil)
              (should-not +usage-beyond--current)))
          ;; Saved and merged into the day's file; the report reads it.
          (+usage-beyond-desktop-save)
          (+usage-beyond-desktop-event "activewindow>>firefox,Docs" 500)
          (+usage-beyond-desktop-save)
          (let ((report (+usage-beyond-desktop)))
            (should (string-match-p "^- emacs 7min$" report))   ; 300 s + 95 s
            (should (string-match-p "^- emacs → firefox ×2$" report))))
      (delete-directory +usage-beyond-desktop-directory t)))
  ;; Browser: sites from Firefox's reversed hosts.
  (should (string-match-p "^- github.com ×7$"
                          (+usage-beyond-browser '(("moc.buhtig.www." . 7) ("." . 3)))))
  ;; Prompts: harness messages aren't prompts; repeats are found.
  (should-not (+usage-beyond--prompt-p "<command-name>/goal</command-name>"))
  (should-not (+usage-beyond--prompt-p "Stop hook feedback: …"))
  (should-not (+usage-beyond--prompt-p "Unknown skill: login"))
  (should (+usage-beyond--prompt-p "Can you fix the build?"))
  (let ((ai (let ((familiar-history-directory nil))
              (+usage-beyond-ai '((claude 1.7e9 "dotfiles" "continue") (claude 1.7e9 "dotfiles" "Continue")
                                  (claude 1.7e9 "todo" "Can you fix\nthe build?"))))))
    (should (string-match-p "claude ×3" ai))
    (should (string-match-p "dotfiles ×2" ai))
    (should (string-match-p "^- ×2  continue$" ai))))

(ert-deftest usage-beyond/prompts-of-the-index-and-of-codex ()
  (skip-unless (executable-find "jq"))
  (load (expand-file-name "+usage-beyond" test-lisp-dir) nil t)
  (let ((file (make-temp-file "codex" nil ".jsonl")) (now (float-time)) recorded)
    (unwind-protect
        (progn
          (with-temp-file file
            (dolist (row `(("2020-01-01T08:00:00Z" "Long ago")
                           (,(format-time-string "%FT%TZ" now t) "Fix the popup colors")
                           (,(format-time-string "%FT%TZ" now t) "<environment_context>x</environment_context>")))
              (insert (json-serialize `(:type "response_item" :timestamp ,(car row)
                                        :payload (:role "user" :content [(:type "input_text" :text ,(cadr row))])))
                      "\n"))
            (insert "{\"type\":\"response_item\",\"payload\":{\"role\":\"assistant\"}}\n"))
          (should (equal (mapcar (lambda (p) (nth 3 p)) (+usage-beyond--codex-prompts file))
                         '("Long ago" "Fix the popup colors")))
          (cl-letf (((symbol-function 'file-expand-wildcards) (lambda (&rest _) (list file)))
                    ((symbol-function '+prompt-sessions--index) (lambda () (setq recorded (make-hash-table :test #'equal))))
                    ((symbol-function '+prompt-sessions--stale) (lambda (_) '("/new.jsonl")))
                    ((symbol-function '+prompt-sessions--record) (lambda (f) (list :file f)))
                    ((symbol-function '+prompt-sessions-prompts)
                     (lambda (since) (should (< since now)) `((:time ,now :project "far:x" :text "Hello")))))
            (should (equal (mapcar (lambda (p) (list (car p) (nth 2 p) (nth 3 p))) (+usage-beyond--agent-prompts))
                           '((claude "far:x" "Hello") (codex "codex" "Fix the popup colors"))))
            ;; What the index does not have yet is read, in memory only.
            (should (gethash "/new.jsonl" recorded))))
      (delete-file file))))

(ert-deftest usage-beyond/secrets-redacted-recent-prompts-only-evidence-never-waits ()
  (load (expand-file-name "+usage-beyond" test-lisp-dir) nil t)
  ;; Secrets in quoted commands and prompts; prose stays.
  (should (equal (+redact "curl -H \"Authorization: Bearer abc.def\" x")
                 "curl -H \"Authorization: Bearer «…»\" x"))
  (should (equal (+redact "GITHUB_TOKEN=ghp_x gh pr list") "GITHUB_TOKEN=«…» gh pr list"))
  (should (equal (+redact "export api_key=sk-1 && mysql --password hunter2")
                 "export api_key=«…» && mysql --password «…»"))
  (should (equal (+redact (concat "x " (make-string 44 ?a))) "x «…»"))
  (dolist (prose '("the basic idea" "the token expires" "keyboard layout" "gh auth login"
                   "nix build .#tx" "cd /nix/store/abcdefghijklmnopqrstuvwxyz012345-foo"))
    (should (equal (+redact prose) prose)))
  ;; Evidence: a fresh summary as is; a stale one meanwhile, read anew aside.
  (let ((refreshed 0))
    (cl-letf (((symbol-function '+usage-beyond-refresh) (lambda () (cl-incf refreshed))))
      (let ((+usage-beyond--cache `((,+usage-beyond-days ,(float-time) "* Shell\n"))))
        (should (equal (+usage-beyond--evidence) "Outside Emacs:\n\n* Shell\n"))
        (should (= refreshed 0)))
      (let ((+usage-beyond--cache `((,+usage-beyond-days ,(- (float-time) 3600) "* Shell\n"))))
        (should (equal (+usage-beyond--evidence) "Outside Emacs:\n\n* Shell\n"))
        (should (= refreshed 1)))
      (let ((+usage-beyond--cache nil))
        (should-not (+usage-beyond--evidence))
        (should (= refreshed 2))))))

(ert-deftest usage-beyond/the-page-reads-in-a-child-emacs-and-draws-again ()
  (load (expand-file-name "+usage-beyond" test-lisp-dir) nil t)
  (load (expand-file-name "+usage-analytics" test-lisp-dir) nil t)
  (let* ((+usage-beyond-desktop-directory (file-name-as-directory (make-temp-file "desk" t)))
         (+usage-beyond-sources '(desktop)) (+usage-analytics-days 7)
         (+usage-beyond--desktop (list :focus nil :time nil :switch nil :workspace 0 :back 0))
         (+usage-beyond--cache nil) (+usage-beyond--running nil) asked)
    (with-temp-file (expand-file-name (format-time-string "%F.eld") +usage-beyond-desktop-directory)
      (prin1 '(:focus (("emacs" . 30) ("firefox" . 30)) :time (("emacs" . 7200) ("firefox" . 600))
               :switch ((("emacs" . "firefox") . 30) (("firefox" . "emacs") . 29)) :workspace 4 :back 2)
             (current-buffer)))
    (unwind-protect
        (cl-letf (((symbol-function '+usage-beyond--ask) (lambda (text) (setq asked text)))
                  ((symbol-function 'pop-to-buffer) #'ignore))
          (+usage/beyond)
          (with-current-buffer "*usage analytics*"
            (should (eq +usage-analytics--view 'outside))
            (should (string-search "Reading the shell" (buffer-string)))
            (should-not (string-search "Desktop" (buffer-string)))
            (with-timeout (30 (ert-fail "Nothing read"))
              (while +usage-beyond--running (accept-process-output nil 0.05)))
            (let ((text (buffer-string)))
              (should-not (string-search "Reading the shell" text))
              (dolist (part '("b: in Emacs" "2.2h  with a window in focus" "Put emacs and firefox side by side"
                              "59 changes" "emacs → firefox" "workspace changes; 2 glances"))
                (should (string-search part text))))
            (should (equal (caar (+usage-beyond-view-tables)) "outside-emacs"))
            ;; Read a moment ago: drawn without reading again.
            (+usage-analytics--render)
            (should-not +usage-beyond--running))
          (+usage/suggest-everywhere)
          (with-timeout (30 (ert-fail "No summary"))
            (while (not asked) (accept-process-output nil 0.05)))
          (should (string-search "* Desktop (Hyprland, 1 day recorded)" asked)))
      (when (get-buffer "*usage analytics*") (kill-buffer "*usage analytics*"))
      (delete-directory +usage-beyond-desktop-directory t))))

(ert-deftest usage-beyond/what-could-be-shorter ()
  (load (expand-file-name "+usage-beyond-view" test-lisp-dir) nil t)
  (let* ((data '((shell :programs (("ping" 6 3) ("git" 40 3))
                        :long (("command ssh me@host.example" . 18)) :failing (("ping nowhere" . 3)))
                 (ai :same (("continue" . 9) ("twice" . 2)))))
         (suggestions (+usage-beyond-view-suggestions data)) (kill-ring nil))
    (should (equal (mapcar (lambda (s) (plist-get s :title)) suggestions)
                   '("Give it a short name: command ssh me@host.example"
                     "Make a command of this prompt: “continue”"
                     "ping fails 3 of 6 times")))
    (let ((interprogram-cut-function nil)) (funcall (plist-get (car suggestions) :do)))
    (should (equal (car kill-ring) "command ssh me@host.example"))
    ;; Days without anything are there too.
    (should (equal (+usage-beyond-view-days '((shell :by-day (("2026-12-01" . 3) ("2026-12-03" . 1)))
                                              (desktop :by-day (("2026-12-01" . 7200)))))
                   '(("2026-12-01" 2.0 3) ("2026-12-02" 0.0 0) ("2026-12-03" 0.0 1))))))

;;; +daemon

(ert-deftest daemon/relaunch-script-waits-restarts-and-restores ()
  (let* ((server-name "my server")
         (script (+daemon--relaunch-script "/tmp/a session/restart")))
    (should (string-match-p (format "kill -0 %d" (emacs-pid)) script))
    (should (string-match-p "--daemon='my server'\\|--daemon=my\\\\ server" script))
    (should (string-match-p " -c -n -e " script))
    (should (string-match-p "doom-load-session" script))
    (should (string-match-p "a\\\\ session/restart" script))))

(defvar doom-user-dir)
(defvar doom-profile-dir)
(ert-deftest daemon/status-names-what-lags-and-the-fix ()
  ;; inbox: "Is my Emacs instance or daemon out of sync?"
  (let* ((root (file-truename (make-temp-file "insync" t)))
         (repo (expand-file-name "repo/" root))
         (user (expand-file-name "user/" root))
         (profile (expand-file-name "profile/" root))
         (old (time-subtract (current-time) 3600))
         (start (time-subtract (current-time) 1800)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "lisp" repo) t)
          (make-directory user t) (make-directory profile t)
          (make-symbolic-link (expand-file-name "lisp" repo) (expand-file-name "lisp" user))
          (with-temp-file (expand-file-name "lisp/a.el" repo) (insert ";; edited"))
          (with-temp-file (expand-file-name "lisp/b.el" repo) (insert ";; untouched"))
          (set-file-times (expand-file-name "lisp/b.el" repo) old)
          (with-temp-file (expand-file-name "config.el" repo) (insert ";; new"))
          (with-temp-file (expand-file-name "config.el" user) (insert ";; old"))
          (set-file-times (expand-file-name "config.el" user) old)
          (let ((init (expand-file-name (format "init.%d.%d.el" emacs-major-version emacs-minor-version)
                                        profile)))
            (with-temp-file init (insert ";; synced"))
            (set-file-times init old))
          (let ((doom-user-dir user)
                (doom-profile-dir profile)
                (before-init-time start)
                (+daemon--load-times (make-hash-table :test #'equal))
                (+daemon--deployed nil)
                (load-history (list (list (expand-file-name "lisp/a.el" user))
                                    (list (expand-file-name "lisp/b.el" user))
                                    (list "/usr/share/emacs/other.el")))
                (invocation-directory (file-name-directory (or (executable-find "emacs") "/bin/")))
                (invocation-name "emacs"))
            (let ((checks (+daemon-sync-checks)))
              (should (equal (mapcar #'car checks)
                             '("1 file edited since loaded" "config.el: your edit isn't deployed")))
              (should (string-match-p "\\`lisp/a\\.el (" (nth 1 (car checks))))
              (should (eq (nth 2 (car checks)) #'+daemon/load-stale))
              (should (eq (nth 2 (cadr checks)) 'nrs)))
            ;; Loaded again after the edit: no longer stale.
            (puthash (expand-file-name "lisp/a.el" repo) (current-time) +daemon--load-times)
            (should-not (+daemon--stale-files))
            ;; Deployed anew: told apart by the store path, not the link's time.
            (setq +daemon--deployed (list (cons "config.el" "/nix/store/old-hm_config.el")))
            (should (assoc "config.el deployed anew since this Emacs started" (+daemon-sync-checks)))
            (+daemon--note-deployed '("config.el"))
            (should-not (assoc "config.el deployed anew since this Emacs started" (+daemon-sync-checks)))
            ;; A doom sync after start: restart.
            (set-file-times (expand-file-name (format "init.%d.%d.el" emacs-major-version emacs-minor-version)
                                              profile))
            (should (seq-find (lambda (c) (string-prefix-p "doom sync ran at" (car c)))
                              (+daemon-sync-checks)))))
      (delete-directory root t))))

(defun test-lisp--run-sync (doom-bin)
  "Run `+daemon/sync-and-restart' with DOOM-BIN; return the restart calls."
  (let (calls)
    (cl-letf (((symbol-function 'daemonp) #'always)
              ((symbol-function 'save-some-buffers) #'ignore)
              ((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function '+daemon--doom-bin) (lambda () doom-bin))
              ((symbol-function '+daemon--restart) (lambda (s) (push s calls))))
      (+daemon/sync-and-restart)
      (let ((proc (get-process "doom-sync")))
        (while (and proc (process-live-p proc))
          (accept-process-output proc 0.1))
        ;; Let the sentinel run.
        (accept-process-output nil 0.1)))
    calls))

(ert-deftest daemon/failed-sync-does-not-restart ()
  (should-not (test-lisp--run-sync (executable-find "false")))
  (should (get-buffer "*doom sync*")))

(ert-deftest daemon/successful-sync-restarts-with-session ()
  (should (equal (test-lisp--run-sync (executable-find "true"))
                 (list (doom-session-file +daemon-session-name)))))

(ert-deftest daemon/prefix-arg-skips-sync ()
  (let (calls)
    (cl-letf (((symbol-function 'daemonp) #'always)
              ((symbol-function 'save-some-buffers) #'ignore)
              ((symbol-function 'make-process) (lambda (&rest _) (error "Synced")))
              ((symbol-function '+daemon--restart) (lambda (s) (push s calls))))
      (+daemon/sync-and-restart '(4)))
    (should (= 1 (length calls)))))

(ert-deftest daemon/refuses-outside-a-daemon ()
  (cl-letf (((symbol-function 'daemonp) #'ignore))
    (should-error (+daemon/sync-and-restart) :type 'user-error)))


;;; +vellumory

(defmacro test-lisp--with-repo (&rest body)
  "Run BODY with `+vellumory-checkout' bound to a fresh one-commit git repo."
  `(let* ((repo (make-temp-file "vellumory-test" t))
          (+vellumory-checkout repo)
          (default-directory repo))
     (unwind-protect
         (progn
           (dolist (args '(("init" "-q" "-b" "main")
                           ("-c" "user.name=t" "-c" "user.email=t@t"
                            "commit" "-q" "--allow-empty" "-m" "x")))
             (apply #'process-file "git" nil nil nil args))
           ,@body)
       (delete-directory repo t))))

(ert-deftest vellumory/build-info-names-branch-commit-worker ()
  (test-lisp--with-repo
   (should (string-match-p "\\`main@[0-9a-f]\\{7,\\}, worker .+\\'"
                           (+vellumory-build-info)))))

(ert-deftest vellumory/build-info-flags-dirty-checkout ()
  (test-lisp--with-repo
   (write-region "" nil (expand-file-name "new" repo))
   (should (string-match-p "@[0-9a-f]+ (dirty), worker" (+vellumory-build-info)))))

(ert-deftest vellumory/build-info-survives-missing-checkout ()
  (let ((+vellumory-checkout "/nonexistent/vellumory"))
    (should (string-prefix-p "?@?" (+vellumory-build-info)))))

(ert-deftest vellumory/selection-quotes-active-region ()
  (with-temp-buffer
    (insert "alpha beta gamma")
    (transient-mark-mode 1)
    (set-mark 7) (goto-char 11) (activate-mark)
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'org-capture-get)
                 (lambda (key &rest _) (when (eq key :original-buffer) buf))))
        (should (equal (+vellumory-feedback-selection)
                       "#+begin_quote\nbeta\n#+end_quote\n"))))))

(ert-deftest vellumory/no-selection-no-quote ()
  (with-temp-buffer
    (let ((buf (current-buffer)))
      (cl-letf (((symbol-function 'org-capture-get) (lambda (&rest _) buf)))
        (should-not (+vellumory-feedback-selection))))))

(ert-deftest vellumory/capture-template-registered ()
  (require 'org-capture)
  (let ((tpl (assoc "V" org-capture-templates)))
    (should tpl)
    (should (equal (nth 3 tpl) '(file +vellumory-feedback-file)))
    (should (string-match-p "%a" (nth 4 tpl)))))




(ert-deftest vellumory/latest-release-resolves-annotated-tags ()
  (should (equal (+vellumory-latest-release
                  (concat "a573338\trefs/tags/v0.1.0\n"
                          "7cdddc3\trefs/tags/v0.1.0^{}\n"))
                 '("v0.1.0" . "7cdddc3"))))

(ert-deftest vellumory/latest-release-orders-by-version-not-string ()
  (should (equal (car (+vellumory-latest-release
                       (concat "aaa\trefs/tags/v0.9.0\n"
                               "bbb\trefs/tags/v0.10.0\n"
                               "ccc\trefs/tags/v0.2.1\n"
                               "ddd\trefs/tags/nightly\n")))
                 "v0.10.0")))

(ert-deftest vellumory/latest-release-none ()
  (should-not (+vellumory-latest-release ""))
  (should-not (+vellumory-latest-release "abc\trefs/heads/main\n")))

(ert-deftest vellumory/main-head-is-read-beside-the-tags ()
  (should (equal (+vellumory-main-head "aaa111\trefs/heads/main\nbbb222\trefs/tags/v0.1.0\n") "aaa111"))
  (should-not (+vellumory-main-head "aaa111\trefs/heads/mainline\n"))
  (should (equal (car (+vellumory-latest-release "aaa111\trefs/heads/main\nbbb222\trefs/tags/v0.1.0\n"))
                 "v0.1.0")))

(ert-deftest vellumory/update-advice-knows-a-pin-on-main ()
  "A pin past the newest release is not told to go back to the release."
  (let ((rel '("v0.1.7" . "2847822aaaa")))
    ;; At the release.
    (should (string-match-p "newest release, and the one in use\\'"
                            (nth 1 (+vellumory-update-advice "2847822aaaa" rel "2847822aaaa" 0))))
    (should (string-match-p "main has moved on (38b7398)"
                            (nth 1 (+vellumory-update-advice "2847822aaaa" rel "38b7398bbbb" 0))))
    ;; On main, past the release.
    (should (equal (nth 1 (+vellumory-update-advice "38b7398bbbb" rel "38b7398bbbb" 64))
                   "In use: main (38b7398), 64 past v0.1.7. Nothing newer."))
    ;; Past the release, main went further.
    (let ((advice (+vellumory-update-advice "38b7398bbbb" rel "ccc9999dddd" 64)))
      (should (equal (car advice) "Vellumory: main has moved on"))
      (should (string-match-p "64 past v0.1.7; main is ccc9999" (nth 1 advice)))
      (should (string-match-p ":pin → ccc9999dddd," (nth 1 advice))))
    ;; Older than the release.
    (let ((advice (+vellumory-update-advice "1111111eeee" rel "38b7398bbbb" nil)))
      (should (equal (car advice) "Vellumory v0.1.7 is out"))
      (should (string-match-p ":pin → 2847822aaaa," (nth 1 advice))))
    ;; No answer from the remote.
    (should (nth 2 (+vellumory-update-advice "38b7398bbbb" nil nil nil)))))

(ert-deftest vellumory/past-counts-commits-after-a-release ()
  (test-lisp--with-repo
   (let ((first (+vellumory--git "rev-parse" "HEAD")))
     (should (equal (+vellumory--past first) 0))
     (let ((default-directory (file-name-as-directory repo)))
       (call-process "git" nil nil nil "-c" "user.name=t" "-c" "user.email=t@example.org"
                     "commit" "-q" "--allow-empty" "-m" "two"))
     (should (equal (+vellumory--past first) 1))
     (should-not (+vellumory--past "0000000000000000000000000000000000000000"))
     (should-not (+vellumory--past nil)))))


;;; +tldr

(load (expand-file-name "+tldr" test-lisp-dir) nil t)

(defmacro test-lisp--with-tldr (&rest body)
  "BODY with a temp tldr cache (tar in linux and common, git in common)
and a temp exec-path where bin/tar links to store/tar."
  `(let* ((root (make-temp-file "tldr" t))
          (+tldr-pages-dir (file-name-as-directory (expand-file-name "pages" root)))
          (bin (expand-file-name "bin" root))
          (store (expand-file-name "store" root))
          (exec-path (list bin store)))
     (unwind-protect
         (progn
           (dolist (d '("linux" "common")) (make-directory (expand-file-name d +tldr-pages-dir) t))
           (with-temp-file (expand-file-name "linux/tar.md" +tldr-pages-dir)
             (insert "# tar\n\n> Linux tar.\n\n- Create:\n\n`tar cf {{a.tar}} {{file}}`\n"))
           (with-temp-file (expand-file-name "common/tar.md" +tldr-pages-dir) (insert "# tar\n"))
           (with-temp-file (expand-file-name "common/git.md" +tldr-pages-dir) (insert "# git\n"))
           (make-directory bin) (make-directory store)
           (with-temp-file (expand-file-name "tar" store) (insert "#!/bin/sh\n"))
           (set-file-modes (expand-file-name "tar" store) #o755)
           (make-symbolic-link (expand-file-name "tar" store) (expand-file-name "tar" bin))
           ,@body)
       (delete-directory root t))))

(ert-deftest tldr/linux-page-wins-and-names-are-unique ()
  (test-lisp--with-tldr
   (should (string-suffix-p "linux/tar.md" (+tldr-page-file "tar")))
   (should (string-suffix-p "common/git.md" (+tldr-page-file "git")))
   (should-not (+tldr-page-file "nope"))
   (should (equal (sort (+tldr-commands) #'string<) '("git" "tar")))))

(ert-deftest tldr/which-lists-every-match-with-its-target ()
  (test-lisp--with-tldr
   (let ((hits (+tldr-which "tar")))
     (should (= 2 (length hits)))
     (should (string-suffix-p "bin/tar" (car (car hits))))
     (should (string-suffix-p "store/tar" (cdr (car hits))))
     (should-not (+tldr-which "git")))))

(ert-deftest tldr/lookup-shows-which-and-copies-examples ()
  (test-lisp--with-tldr
   (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
     (+tldr/lookup "tar"))
   (unwind-protect
       (with-current-buffer "*tldr: tar*"
         (should (string-match-p "y/RET: copy example" (buffer-string)))
         (should (string-match-p "which: .*bin/tar\n    → .*store/tar" (buffer-string)))
         (should (string-match-p "Linux tar" (buffer-string)))
         ;; Point starts on the first example.
         (should (equal (+tldr-example-at-point) "tar cf {{a.tar}} {{file}}"))
         (let ((kill-ring nil)) (+tldr/copy-example) (should (equal (car kill-ring) "tar cf {{a.tar}} {{file}}"))))
     (kill-buffer "*tldr: tar*"))))

(ert-deftest tldr/missing-page-says-so-without-updating ()
  (test-lisp--with-tldr
   (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
     (+tldr/lookup "git"))
   (unwind-protect
       (with-current-buffer "*tldr: git*"
         (should (string-match-p "not on PATH" (buffer-string))))
     (kill-buffer "*tldr: git*"))
   (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer))
     (+tldr/lookup "nope"))
   (unwind-protect
       (with-current-buffer "*tldr: nope*"
         (should (string-match-p "No tldr page for nope" (buffer-string))))
     (kill-buffer "*tldr: nope*"))))

;;; +proced

(load (expand-file-name "+proced" test-lisp-dir) nil t)
(require 'proced)

(ert-deftest proced/defaults-show-everyone-with-command-lines ()
  (should (eq (default-value 'proced-filter) 'all))
  (should (eq (default-value 'proced-format) 'medium))
  (should (eq (default-value 'proced-auto-update-flag) 'visible)))

(ert-deftest proced/grep-narrows-to-matching-command-lines ()
  (let ((proc (make-process :name "claude-proced-probe" :noquery t
                            :command '("sleep" "31.4159"))))
    (unwind-protect
        (with-temp-buffer
          (proced-mode)
          (proced-update t t)
          (let ((all (count-lines (point-min) (point-max))))
            (+proced/grep "31\\.4159")
            (should (string-match-p "sleep 31\\.4159" (buffer-string)))
            (should (< (count-lines (point-min) (point-max)) all))
            (+proced/grep "")
            (should (eq proced-filter 'all))))
      (delete-process proc))))
;;; +workflow

(load (expand-file-name "+workflow" test-lisp-dir) nil t)

(ert-deftest workflow/history-ranks-by-frequency-and-drops-noise ()
  (cl-letf (((symbol-function 'executable-find) (lambda (p) (when (equal p "atuin") "/bin/atuin")))
            ((symbol-function 'process-lines)
             (lambda (&rest _)
               '("0\tnix develop -c just gpui" "0\tcd .." "0\tgit push" "0\tclear"
                 "1\tnix develop -c just broken"
                 "0\tnix develop -c just run-gpui-release ~/vault"
                 "0\tnix develop -c just run-gpui-release ~/vault" "0\t  " "0\tls -la"))))
    (should (equal (+workflow-history "/x")
                   '(("nix develop -c just run-gpui-release ~/vault" . 2)
                     ("nix develop -c just gpui" . 1))))))

(ert-deftest workflow/history-without-atuin-is-empty ()
  (cl-letf (((symbol-function 'executable-find) #'ignore))
    (should-not (+workflow-history "/x"))))

(ert-deftest workflow/ignore-matches-whole-words-only ()
  (should (string-match-p +workflow-history-ignore "git pull x"))
  (should-not (string-match-p +workflow-history-ignore "gitk"))
  (should-not (string-match-p +workflow-history-ignore "just run")))

(ert-deftest workflow/closure-snapshot-replaces-and-copies-path ()
  (let* ((root (file-name-as-directory (make-temp-file "proj" t)))
         (fake (expand-file-name "fake-closure" root))
         (out (expand-file-name (concat (file-name-nondirectory (directory-file-name root))
                                        ".gcl.txt")
                                root))
         (kill-ring nil))
    (unwind-protect
        (progn
          ;; Fake git-closure: writes its --output argument.
          (write-region "#!/bin/sh\necho snapshot > \"$4\"\n" nil fake)
          (set-file-modes fake #o755)
          (write-region "stale" nil out)
          (write-region "stale" nil (string-remove-suffix ".txt" out))
          (cl-letf (((symbol-function '+workflow--root) (lambda () root))
                    (+workflow-closure-program fake))
            (+workflow/closure-snapshot)
            (let ((p (get-process "git-closure")))
              (while (process-live-p p) (accept-process-output p 0.05))
              (accept-process-output nil 0.05)))
          (should (equal (with-temp-buffer (insert-file-contents out) (buffer-string))
                         "snapshot\n"))
          (should-not (file-exists-p (string-remove-suffix ".txt" out)))
          (should (equal (car kill-ring) out)))
      (delete-directory root t))))


(ert-deftest workflow/peer-url-prefers-remote-on-peer-host ()
  (test-lisp--with-repo
   (process-file "git" nil nil nil "remote" "add" "origin"
                 "cypl0x@wolfhard.net:/home/cypl0x/dev/emacs-pdf")
   (should (equal (+workflow--peer-url repo)
                  "cypl0x@wolfhard.net:/home/cypl0x/dev/emacs-pdf"))))

(ert-deftest workflow/peer-url-falls-back-to-pattern ()
  (test-lisp--with-repo
   (process-file "git" nil nil nil "remote" "add" "origin" "git@github.com:x/y")
   (should (equal (+workflow--peer-url repo)
                  (format +workflow-peer-format
                          (file-name-nondirectory (directory-file-name repo)))))))



;;; +perf

(defun test-lisp--generic-seq-union (s1 s2 &optional testfn)
  "The stock algorithm, copied from seq.el, as the oracle."
  (let* ((accum (lambda (acc elt)
                  (if (seq-contains-p acc elt testfn) acc (cons elt acc))))
         (result (seq-reduce accum s2 (seq-reduce accum s1 '()))))
    (nreverse result)))

(load (expand-file-name "+perf" test-lisp-dir) nil t)

(ert-deftest perf/seq-union-matches-stock-results-and-order ()
  (random "perf")
  (dotimes (_ 200)
    (let ((a (cl-loop repeat (random 150) collect (number-to-string (random 60))))
          (b (cl-loop repeat (random 150) collect (number-to-string (random 60)))))
      (should (equal (seq-union a b) (test-lisp--generic-seq-union a b))))))

(ert-deftest perf/seq-union-respects-custom-testfn ()
  (let ((a (number-sequence 1 100)) (b '(1.0 2.0 500.0)))
    (should (equal (seq-union a b #'=) (test-lisp--generic-seq-union a b #'=)))))

(ert-deftest perf/seq-union-is-linear ()
  "The case that froze Emacs: ~80k store entries merged with two dirs."
  (let ((l (mapcar #'number-to-string (number-sequence 1 80000))))
    (should (= (length (seq-union l '("./" "../"))) 80002))
    ;; The best of three: a busy machine can make any one of them slow.
    (should (cl-loop repeat 3 thereis (< (car (benchmark-run 1 (seq-union l '("./" "../")))) 1.0)))))

(ert-deftest perf/nix-store-p ()
  (should (+perf-nix-store-p "/nix/store/abc-etc/hosts"))
  (should (+perf-nix-store-p "/ssh:cypl0x@inari:/nix/store/"))
  (should (+perf-nix-store-p "/ssh:a|sudo:root@a:/nix/store/x"))
  (should-not (+perf-nix-store-p "/ssh:inari:/home/nix/store/"))
  (should-not (+perf-nix-store-p "/etc/hosts"))
  (should-not (+perf-nix-store-p nil)))

(ert-deftest perf/projectile-root-skipped-in-store ()
  (let ((called nil))
    (should-not (+perf-projectile-skip-store-a
                 (lambda (&rest _) (setq called t) "/root/") "/ssh:h:/nix/store/x/"))
    (should-not called)
    (should (equal (+perf-projectile-skip-store-a (lambda (&rest _) "/p/") "/home/u/p/")
                   "/p/"))))



;;; +usage

(load (expand-file-name "+usage" test-lisp-dir) nil t)

(defmacro test-lisp--with-usage (&rest body)
  `(let ((+usage-file (make-temp-file "usage" nil ".eld"))
         (+usage--counts (make-hash-table :test #'eq)))
     (delete-file +usage-file)
     (unwind-protect (progn ,@body)
       (when (file-exists-p +usage-file) (delete-file +usage-file)))))

(defun test-lisp--run-command (cmd keys &optional via-mx)
  (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () keys)))
    (let ((this-command cmd)
          (real-this-command (if via-mx 'execute-extended-command cmd)))
      (+usage--record-h))))

(ert-deftest usage/tip-gives-one-and-not-the-same-again ()
  ;; inbox: "+usage/suggest like command but just a single suggestion".
  (let* ((+usage-tips-file (make-temp-file "tips" nil ".eld"))
         (familiar-models '((smart . m-smart)))
         (+usage-evidence-functions (list (lambda () "* Shell\nzz-evidence")))
         sent shown)
    (delete-file +usage-tips-file)
    (unwind-protect
        (cl-letf (((symbol-function 'require) (lambda (f &rest _) (or (eq f 'familiar) (featurep f))))
                  ((symbol-function '+usage-summary) (lambda () "counts"))
                  ((symbol-function 'familiar-request)
                   (lambda (prompt &rest args)
                     (push prompt sent)
                     (funcall (plist-get args :callback) "  Bind SPC g b to magit-blame (M-x ×40).  " nil)))
                  ((symbol-function 'message)
                   (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
          (+usage/tip)
          (should (string-match-p "exactly ONE change" (car sent)))
          (should (string-match-p "zz-evidence" (car sent)))
          (should-not (string-match-p "Already given" (car sent)))
          (should (equal (substring-no-properties shown)
                         "✦ Tip (m-smart): Bind SPC g b to magit-blame (M-x ×40)."))
          ;; The next one is told what was given.
          (+usage/tip)
          (should (string-match-p "Already given.*\n- Bind SPC g b to magit-blame" (car sent)))
          (should (= 2 (length (+usage--tips)))))
      (ignore-errors (delete-file +usage-tips-file)))))

(ert-deftest usage/off-by-default ()
  (should-not +usage-mode))

(ert-deftest usage/counts-commands-by-invocation ()
  (test-lisp--with-usage
   (test-lisp--run-command 'magit-status [32 103 103])
   (test-lisp--run-command 'magit-status [32 103 103])
   (test-lisp--run-command 'magit-status [?\M-x] t)
   (test-lisp--run-command 'self-insert-command [?a])
   (let ((m (+usage--merged)))
     (should (equal (sort (copy-sequence (alist-get 'magit-status m))
                          (lambda (a b) (string< (car a) (car b))))
                    '(("M-x" . 1) ("SPC g g" . 2))))
     (should-not (assq 'self-insert-command m)))))

(ert-deftest usage/mx-names-the-key-of-a-bound-twin ()
  "M-x of an unbound command whose twin has a key: the echo area names it."
  (test-lisp--with-usage
   (defun test-usage--twin () (interactive))
   (let ((+usage-equivalents '((kill-file-path . test-usage--twin)))
         (old (current-global-map))
         shown)
     (use-global-map (copy-keymap old))
     (keymap-set (current-global-map) "C-c t w" #'test-usage--twin)
     (unwind-protect
     (cl-letf (((symbol-function 'run-at-time) (lambda (_ _ fn) (funcall fn)))
               ((symbol-function 'current-message) (lambda () "Copied: /a/b"))
               ((symbol-function 'message) (lambda (fmt &rest args) (setq shown (apply #'format fmt args)))))
       (test-lisp--run-command 'kill-file-path [?\M-x] t)
       (should (equal (substring-no-properties shown) "Copied: /a/b   Next time: C-c t w (test-usage--twin)"))
       (setq shown nil)
       ;; By its own key, or a command without a twin: nothing.
       (test-lisp--run-command 'kill-file-path [?\C-c ?k])
       (test-lisp--run-command 'find-file [?\M-x] t)
       (should-not shown))
       (use-global-map old)))))

(ert-deftest usage/mx-gave-up-learns-what-was-meant ()
  "C-g in M-x after typing; the next real command (not a motion) is what the
words meant: their start finds it again.  Too late, nothing is learned."
  (let ((+usage-mx-file (make-temp-file "usage-mx" nil ".eld"))
        (+usage--mx-data nil) (+usage--mx-pending nil))
    (delete-file +usage-mx-file)
    (unwind-protect
        (cl-flet ((run (cmd) (let ((this-command cmd) (real-this-command cmd)) (+usage--mx-meant-h))))
          (+usage--mx-gave-up "Word  Count")
          (run 'evil-next-line) (run 'vertico-next)
          (should +usage--mx-pending)
          (run 'count-words)
          (should-not +usage--mx-pending)
          (should (eq (+usage-mx-meant "word co") 'count-words))
          (should-not (+usage-mx-meant "wo"))      ; under 3 characters
          (should-not (+usage-mx-meant "count"))   ; not the start of what was typed
          ;; Kept in the file, read back fresh.
          (setq +usage--mx-data nil)
          (should (equal (plist-get (+usage--mx-data) :gave-up) '(("word count" . 1))))
          (+usage--mx-gave-up "zz top")
          (setcdr +usage--mx-pending (- (float-time) 500))
          (run 'magit-status)
          (should-not (+usage-mx-meant "zz top")))
      (when (file-exists-p +usage-mx-file) (delete-file +usage-mx-file)))))


(ert-deftest usage/mx-learns-only-related-commands ()
  "What M-x was left with means a command sharing a word with it; the
editing and moving in between is passed over (the cases are real ones),
and meanings learned before that are dropped."
  (should (+usage-mx-related-p "screen" '+screenshot/browse))
  (should (+usage-mx-related-p "sync" '+nix/doom-sync))
  (should (+usage-mx-related-p "remote" 'magit-remote))
  (should-not (+usage-mx-related-p "reop" 'backward-kill-word))
  (should-not (+usage-mx-related-p "slender fix" 'evil-window-down))
  (should-not (+usage-mx-related-p "buffer" 'find-file))
  (should-not (+usage-mx-related-p "consult mode" 'org-cycle))   ; "mode" in its doc
  (let ((+usage-mx-file (make-temp-file "usage-mx" nil ".eld"))
        (+usage--mx-data nil) (+usage--mx-pending nil))
    (unwind-protect
        (cl-flet ((run (cmd) (let ((this-command cmd) (real-this-command cmd)) (+usage--mx-meant-h))))
          (with-temp-file +usage-mx-file
            (prin1 '(:gave-up nil :meant ((("reop" . backward-kill-word) . 1)
                                          (("screen" . +screenshot/browse) . 1)
                                          (("later" . test-usage-not-loaded-yet) . 1)))
                   (current-buffer)))
          (defun +screenshot/browse () "Browse screenshots." (interactive))
          (unless (fboundp (quote magit-blame-addition))
            (defun magit-blame-addition () "Blame." (interactive)))
          (should-not (+usage-mx-meant "reop"))
          (should (eq (+usage-mx-meant "screen") '+screenshot/browse))
          (should (assoc '("later" . test-usage-not-loaded-yet) (plist-get (+usage--mx-data) :meant)))
          (should-not (assoc '("reop" . backward-kill-word) (plist-get (+usage--mx-data) :meant)))
          (+usage--mx-gave-up "kill buffer")
          (run 'backward-kill-word)               ; "kill" is in it: related
          (should-not +usage--mx-pending)
          (+usage--mx-gave-up "magit blame")
          (run 'other-window) (run 'save-buffer)  ; unrelated: still waiting
          (should +usage--mx-pending)
          (run 'magit-blame-addition)
          (should (eq (+usage-mx-meant "magit bl") 'magit-blame-addition)))
      (when (file-exists-p +usage-mx-file) (delete-file +usage-mx-file)))))
(ert-deftest usage/save-merges-across-sessions ()
  (test-lisp--with-usage
   (test-lisp--run-command 'find-file [?\C-x ?\C-f])
   (+usage-save)
   (should (zerop (hash-table-count +usage--counts)))
   (test-lisp--run-command 'find-file [?\C-x ?\C-f])
   (test-lisp--run-command 'find-file [32 46])
   (+usage-save)
   (let ((m (+usage--read)))
     (should (equal (alist-get "C-x C-f" (alist-get 'find-file m) nil nil #'equal) 2))
     (should (equal (alist-get "SPC ." (alist-get 'find-file m) nil nil #'equal) 1)))))



;;; +lsp-fallback

(load (expand-file-name "+lsp-fallback" test-lisp-dir) nil t)

(defun test-lisp--connect (contact &optional command)
  "Run the advice with CONTACT; return (CALLED . MESSAGES)."
  (let (called msgs (+lsp-fallback--noticed nil) (this-command command))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (apply #'format fmt args) msgs))))
      (+lsp-fallback-connect-a (lambda (&rest _) (setq called t) 'server)
                               '(haskell-ts-mode) 'project 'class contact '("haskell"))
      (+lsp-fallback-connect-a (lambda (&rest _) (setq called t) 'server)
                               '(haskell-ts-mode) 'project 'class contact '("haskell")))
    (cons called msgs)))

(ert-deftest lsp-fallback/missing-server-is-skipped-with-one-notice ()
  (let ((r (test-lisp--connect '("no-such-language-server-xyz" "--lsp"))))
    (should-not (car r))
    (should (= 1 (length (cdr r))))
    (should (string-match-p "no-such-language-server-xyz" (cadr r)))))

(ert-deftest lsp-fallback/installed-server-connects ()
  (should (car (test-lisp--connect (list (executable-find "sh"))))))

(ert-deftest lsp-fallback/explicit-eglot-is-never-intercepted ()
  (should (car (test-lisp--connect '("no-such-language-server-xyz") 'eglot))))

(ert-deftest lsp-fallback/tcp-and-odd-contacts-pass-through ()
  (should-not (+lsp-fallback-missing-program '("localhost" 6008)))
  (should-not (+lsp-fallback-missing-program '(eglot-lsp-server)))
  (should-not (+lsp-fallback-missing-program nil)))

(ert-deftest lsp-fallback/remote-directories-are-left-to-eglot ()
  (let ((default-directory "/ssh:inari:/home/"))
    (cl-letf (((symbol-function 'file-remote-p) (lambda (&rest _) "/ssh:inari:")))
      (should-not (+lsp-fallback-missing-program '("no-such-language-server-xyz"))))))



;;; +monet

(load (expand-file-name "+monet" test-lisp-dir) nil t)

(defvar monet-mode nil)        ; special, as when monet is loaded
(defvar monet--sessions nil)
(cl-defstruct test-lisp--session directory)

(defmacro test-lisp--with-monet (&rest body)
  "BODY with a fake monet: `started' collects (KEY DIR)."
  `(let ((monet--sessions (make-hash-table :test #'equal))
         (monet-mode t)
         (started nil))
     (cl-letf (((symbol-function 'monet--session-directory) #'test-lisp--session-directory)
               ((symbol-function 'monet-start-server-in-directory)
                (lambda (key dir)
                  (push (list key dir) started)
                  (puthash key (make-test-lisp--session :directory dir) monet--sessions))))
       ,@body)))

(ert-deftest monet/one-session-per-project ()
  (test-lisp--with-monet
   (cl-letf (((symbol-function '+monet--root) (lambda () "/home/u/dev/Turm/")))
     (+monet-ensure-session-h)
     (+monet-ensure-session-h))
   (should (equal started '(("Turm" "/home/u/dev/Turm/"))))))

(ert-deftest monet/unique-keys-for-same-named-projects ()
  (test-lisp--with-monet
   (dolist (root '("/a/Turm/" "/b/Turm/"))
     (cl-letf (((symbol-function '+monet--root) (lambda () root)))
       (+monet-ensure-session-h)))
   (should (equal (sort (mapcar #'car started) #'string<) '("Turm" "Turm<2>")))))

(ert-deftest monet/skips-store-home-and-non-projects ()
  (test-lisp--with-monet
   (dolist (root (list "/nix/store/abc-x/" (expand-file-name "~") nil))
     (cl-letf (((symbol-function '+monet--root) (lambda () root)))
       (+monet-ensure-session-h)))
   (should-not started)))

(ert-deftest monet/nothing-without-monet-mode ()
  (test-lisp--with-monet
   (let ((monet-mode nil))
     (cl-letf (((symbol-function '+monet--root) (lambda () "/home/u/dev/x/")))
       (+monet-ensure-session-h)))
   (should-not started)))


(ert-deftest monet/token-check ()
  (let ((h "GET / HTTP/1.1\r\nHost: 127.0.0.1\r\nX-Claude-Code-Ide-Authorization: abc-123\r\nUpgrade: websocket\r\n\r\n"))
    (should (+monet-token-ok-p h "abc-123"))
    (should (+monet-token-ok-p (downcase h) "abc-123"))
    (should-not (+monet-token-ok-p h "abc-12"))   ; no prefix match
    (should-not (+monet-token-ok-p h "wrong"))
    (should-not (+monet-token-ok-p "GET / HTTP/1.1\r\n\r\n" "abc-123"))
    (should-not (+monet-token-ok-p nil "abc-123"))))

(cl-defstruct test-lisp--msession directory auth-token)

(ert-deftest monet/refused-connection-keeps-session ()
  (let ((+monet--refused (make-hash-table :test #'eq :weakness 'key))
        (+monet-auto-start-mode nil)
        (opened nil) (closed nil) (ws (list 'ws)))
    (cl-letf (((symbol-function 'monet--session-auth-token) #'test-lisp--msession-auth-token)
              ((symbol-function 'monet--session-directory) #'test-lisp--msession-directory)
              ((symbol-function 'websocket-close) #'ignore))
      (let ((s (make-test-lisp--msession :directory "/p/" :auth-token "tok")))
        (let ((+monet--handshake "x-claude-code-ide-authorization: nope\r\n"))
          (+monet--check-token-a (lambda (&rest _) (setq opened t)) s ws))
        (should-not opened)
        (+monet--on-close-a (lambda (&rest _) (setq closed t)) s ws)
        (should-not closed)                 ; session survives the impostor
        (let ((+monet--handshake "x-claude-code-ide-authorization: tok\r\n"))
          (+monet--check-token-a (lambda (&rest _) (setq opened t)) s ws))
        (should opened)
        (+monet--on-close-a (lambda (&rest _) (setq closed t)) s ws)
        (should closed)))))                  ; a real close goes through

(ert-deftest monet/remote-buffers-have-no-root ()
  (with-temp-buffer
    (setq buffer-file-name "/ssh:inari:/home/x/f.el"
          default-directory "/ssh:inari:/home/x/")
    (cl-letf (((symbol-function 'file-remote-p) (lambda (&rest _) "/ssh:inari:"))
              ((symbol-function 'doom-project-root) (lambda (&rest _) "/never/")))
      (should-not (+monet--root)))
    (setq buffer-file-name nil)))



;;; +persist (booted against a temporary cache dir, never the real one)

(defvar doom-cache-dir)
(let ((doom-cache-dir (file-name-as-directory (make-temp-file "persist-cache" t))))
  (load (expand-file-name "+persist" test-lisp-dir) nil t))

(defmacro test-lisp--persist-buffer (name mode content &rest body)
  "Run BODY with `buf', a buffer NAME in MODE holding CONTENT."
  `(let ((buf (generate-new-buffer ,name)))
     (unwind-protect
         (progn (with-current-buffer buf (funcall ,mode)
                  (let ((inhibit-read-only t)) (insert ,content)))
                ,@body)
       (let ((kill-buffer-hook nil)) (kill-buffer buf)))))

(ert-deftest persist/keeps-the-users-own-text ()
  (dolist (case '(("*new*" fundamental-mode) ("*new*<3>" text-mode)
                  ("*scratch*" lisp-interaction-mode) ("my notes" org-mode)))
    (test-lisp--persist-buffer (car case) (cadr case) "x"
      (should (+persist/--should-persist-p buf)))))

(ert-deftest persist/skips-generated-buffers ()
  (dolist (case '(("*Brave: doom*" org-mode) ("*tramp/ssh localhost*" fundamental-mode)
                  ("*vellumory-update*" fundamental-mode) ("CAPTURE-todo.org" org-mode)
                  ("acp-client-stderr(x)" fundamental-mode) ("dev" dired-mode)
                  ("*new*" special-mode)))
    (test-lisp--persist-buffer (car case) (cadr case) "x"
      (should-not (+persist/--should-persist-p buf)))))

(ert-deftest persist/skips-read-only-and-empty ()
  (test-lisp--persist-buffer "notes" 'text-mode "x"
    (with-current-buffer buf (setq buffer-read-only t))
    (should-not (+persist/--should-persist-p buf)))
  (test-lisp--persist-buffer "notes" 'text-mode ""
    (should-not (+persist/--should-persist-p buf))))

(ert-deftest persist/killing-a-buffer-forgets-it ()
  (add-hook 'kill-buffer-hook #'+persist/--forget-killed-h)
  (let ((buf (generate-new-buffer "*new*")))
    (with-current-buffer buf (insert "keep me"))
    (+persist/save-buffer buf)
    (let ((file (+persist/--file-for-buffer (buffer-name buf))))
      (should (file-exists-p file))
      (kill-buffer buf)
      (should-not (file-exists-p file)))))


(defun test-lisp--write-persisted (name mode content)
  (let ((buf (generate-new-buffer name)))
    (with-current-buffer buf (funcall mode) (let ((inhibit-read-only t)) (insert content)))
    ;; Write the file the way save does, but for any buffer (incl. junk).
    (with-temp-file (+persist/--file-for-buffer name)
      (insert (format "(setq +persist/--name %S)\n(setq +persist/--mode '%s)\n(setq +persist/--content %S)\n"
                      name mode content)))
    (let ((kill-buffer-hook nil)) (kill-buffer buf))))

(ert-deftest persist/restore-restores-own-text-and-skips-junk ()
  (let ((+persist/directory (file-name-as-directory (make-temp-file "persist" t))))
    (test-lisp--write-persisted "*new*<7>" 'text-mode "my thoughts")
    (test-lisp--write-persisted "*Brave: x*" 'org-mode "results")
    (unwind-protect
        (progn
          (+persist/restore-all)
          (should (equal (with-current-buffer "*new*<7>" (buffer-string)) "my thoughts"))
          (should-not (get-buffer "*Brave: x*"))
          ;; The loaded values stay dynamic, not leaked into globals.
          (should-not +persist/--name))
      (when (get-buffer "*new*<7>") (let ((kill-buffer-hook nil)) (kill-buffer "*new*<7>")))
      (delete-directory +persist/directory t))))

(ert-deftest persist/prune-moves-junk-keeps-own-text ()
  (let ((+persist/directory (file-name-as-directory (make-temp-file "persist" t))))
    (test-lisp--write-persisted "*new*" 'fundamental-mode "keep")
    (test-lisp--write-persisted "*tramp/ssh localhost*" 'fundamental-mode "log")
    (test-lisp--write-persisted "dev" 'dired-mode "listing")
    (unwind-protect
        (progn
          (should (= 2 (+persist/prune)))
          (should (equal (mapcar #'file-name-nondirectory
                                 (directory-files +persist/directory nil "\\.el\\'"))
                         '("_new_.el")))
          (should (= 2 (length (directory-files
                                (car (file-expand-wildcards
                                      (concat (directory-file-name +persist/directory) ".pruned-*")))
                                nil "\\.el\\'")))))
      (delete-directory +persist/directory t)
      (dolist (d (file-expand-wildcards (concat (directory-file-name +persist/directory) ".pruned-*")))
        (delete-directory d t)))))


(ert-deftest perf/eldoc-command-completions-same-set-as-stock ()
  "The one-pass version registers exactly what the stock function does."
  (require 'eldoc)
  (let ((names '("forward-" "backward-" "next-" "scroll-" "newline" "delete-char"
                 "move-" "goto-" "self-insert-command"))
        (collect (lambda () (let (r) (mapatoms (lambda (s) (push (symbol-name s) r))
                                               eldoc-message-commands)
                              (sort r #'string<)))))
    (let* ((eldoc-message-commands (obarray-make))
           (stock (progn (advice-remove 'eldoc-add-command-completions
                                        #'+perf-eldoc-add-command-completions-a)
                         (apply #'eldoc-add-command-completions names)
                         (funcall collect)))
           (eldoc-message-commands (obarray-make))
           (fast (progn (advice-add 'eldoc-add-command-completions :around
                                    #'+perf-eldoc-add-command-completions-a)
                        (apply #'eldoc-add-command-completions names)
                        (funcall collect))))
      (should (> (length stock) 50))
      (should (equal stock fast)))))


(ert-deftest perf/an-open-menu-is-no-freeze ()
  (should (+perf--freeze-menu-p 21 0.6 "header-line mouse-1- (C-h for help)"))
  (should (+perf--freeze-menu-p 21 0.6 "down-mouse-3-"))
  (should-not (+perf--freeze-menu-p 21 15.0 "header-line mouse-1- (C-h for help)"))
  (should-not (+perf--freeze-menu-p 21 0.6 "mouse-1: open"))
  (should-not (+perf--freeze-menu-p 21 nil "mouse-1-"))
  (should-not (+perf--freeze-menu-p 21 0.6 nil)))

(ert-deftest perf/freeze-gap ()
  (let ((+perf-freeze-threshold 20))
    (should-not (+perf-freeze-gap 100.0 nil))         ; first tick
    (should-not (+perf-freeze-gap 102.1 100.0))       ; normal 2 s period
    (should-not (+perf-freeze-gap 121.0 100.0))       ; 19 s late: below threshold
    (should (= 28.0 (+perf-freeze-gap 130.0 100.0)))))


(ert-deftest perf/freeze-context-names-commands-processes-and-echo ()
  (let ((+perf--freeze-commands (make-ring 20))
        (proc (make-process :name "claude-freeze-probe" :command '("sleep" "5")
                            :noquery t)))
    (unwind-protect
        (progn
          (dolist (cmd '(find-file magit-status))
            (let ((this-command cmd)) (+perf--freeze-note-command-h)))
          (cl-letf (((symbol-function 'current-message) (lambda () "Contacting host…")))
            (let ((text (+perf-freeze-context 42.0)))
              (should (string-match-p "Frozen for 42 s" text))
              ;; Newest first.
              (should (string-match-p "magit-status\n.*find-file" text))
              (should (string-match-p "claude-freeze-probe \\[run\\] sleep 5" text))
              (should (string-match-p "Echo area: Contacting host…" text)))))
      (delete-process proc))))

(ert-deftest perf/freeze-context-says-waiting-or-computing-and-names-client-evals ()
  (let ((+perf--freeze-commands (make-ring 20))
        (+perf--client-evals (make-ring 10))
        (+perf--client-eval-running nil))
    ;; A slow client eval through the freeze, and one long before it.
    (ring-insert +perf--client-evals (list (- (float-time) 500) (- (float-time) 490) "(old)"))
    (ring-insert +perf--client-evals (list (- (float-time) 35) (- (float-time) 1) "(where-is-internal\n  'foo)"))
    (let ((text (+perf-freeze-context 33.0 1.2 0.4)))
      (should (string-match-p "computed 1.2 s of it (0.4 s collecting garbage): mostly waiting" text))
      (should (string-match-p "Client evals during it.*\n +34 s  (where-is-internal 'foo)" text))
      (should-not (string-match-p "(old)" text)))
    (should (string-match-p "mostly computing" (+perf-freeze-context 30.0 29.0 3.0)))
    ;; Without CPU figures (the first tick), no verdict.
    (should-not (string-match-p "computed" (+perf-freeze-context 30.0)))))

(ert-deftest perf/freeze-culprits-are-this-configs-functions-by-share ()
  ;; +perf-freeze-gap is this config's (lisp/+perf.el); car and
  ;; tramp-send-command are not.
  (let ((log (make-hash-table :test #'equal)))
    (puthash (vector 'car '+perf-freeze-gap 'tramp-send-command nil) 90 log)
    (puthash (vector '+perf-freeze-gap '+perf-freeze-gap nil) 5 log) ; counted once per sample
    (puthash (vector 'car nil) 5 log)
    (let ((c (+perf-freeze-culprits log)))
      (should (equal '(+perf-freeze-gap) (mapcar #'car c)))
      (should (= 95.0 (cdar c)))))
  ;; Below 5%: not named.
  (let ((log (make-hash-table :test #'equal)))
    (puthash (vector '+perf-freeze-gap nil) 4 log)
    (puthash (vector 'car nil) 96 log)
    (should-not (+perf-freeze-culprits log)))
  (should (string-search "Your code in it: +completion-sort-files-newest (88%)"
                          (let ((+perf--freeze-commands (make-ring 20)))
                            (+perf-freeze-context 30.0 29.0 2.0 '((+completion-sort-files-newest . 88.0)))))))

(ert-deftest perf/culprits-are-looked-up-in-a-set-not-file-by-file ()
  ;; `symbol-file' walks all of `load-history' per symbol; with hundreds
  ;; of symbols in the samples that was the freeze of 2026-12-04.
  (let ((log (make-hash-table :test #'equal)))
    (puthash (vector 'while 'let* '+perf-freeze-gap 'car nil) 10 log)
    (cl-letf (((symbol-function 'symbol-file)
               (lambda (&rest _) (error "symbol-file called"))))
      (should (equal '(+perf-freeze-gap) (mapcar #'car (+perf-freeze-culprits log))))))
  ;; A file loaded later is seen: the set is made again.
  (let ((load-history (cons '("/x/home/doom/lisp/+later.el" (defun . test-perf-later-fn))
                            load-history))
        (log (make-hash-table :test #'equal)))
    (puthash (vector 'test-perf-later-fn nil) 10 log)
    (should (equal '(test-perf-later-fn) (mapcar #'car (+perf-freeze-culprits log)))))
  ;; And gone again with it.
  (let ((log (make-hash-table :test #'equal)))
    (puthash (vector 'test-perf-later-fn nil) 10 log)
    (should-not (+perf-freeze-culprits log))))

(ert-deftest perf/a-command-starts-with-no-samples-of-earlier-ones ()
  ;; What is read at a slow command's end is that command's alone.
  (let ((read 0) (+perf--command-start nil))
    (cl-letf (((symbol-function 'profiler-cpu-running-p) (lambda () t))
              ((symbol-function '+perf--cpu-log) (lambda () (cl-incf read) nil)))
      (let ((+perf-freeze-recorder-mode t))
        (+perf--command-start-h)
        (should (= read 1))
        (should +perf--command-start))
      ;; Without the recorder there is no profile to touch.
      (let ((+perf-freeze-recorder-mode nil))
        (+perf--command-start-h)
        (should (= read 1))))))

(ert-deftest perf/a-collection-inside-a-command-is-named ()
  ;; A letter typed while the collector ran is not a slow command of its own.
  (let ((+perf-slow-threshold 0.25) (asked 0))
    (cl-flet ((sampled () (cl-incf asked) (list '+mine)))
      ;; 0.5 s of which 0.4 s collecting: without it, not slow.  The samples
      ;; are not even read.
      (should (equal (+perf--slow-culprits 0.5 0.4 #'sampled) '(garbage-collect)))
      (should (= asked 0))
      ;; 2 s of which 1.2 s collecting: both, the collector first.
      (should (equal (+perf--slow-culprits 2.0 1.2 #'sampled) '(garbage-collect +mine)))
      ;; 2 s with a short collection: the command's own doing.
      (should (equal (+perf--slow-culprits 2.0 0.3 #'sampled) '(+mine)))
      (should (equal (+perf--slow-culprits 2.0 0.0 #'sampled) '(+mine)))))
  ;; End to end: the collector's time since the command began is what counts.
  (let* ((+perf--slow (make-hash-table :test #'equal))
         (+perf-slow-threshold 0.25)
         (+perf-freeze-recorder-mode nil)
         (this-command 'test-typed-letter))
    (setq +perf--command-start (cons (- (float-time) 0.5) num-nonmacro-input-events)
          +perf--command-start-gc (- gc-elapsed 0.45))
    (+perf--command-end-h)
    (pcase-let ((`((,cmd ,n ,_total ,_worst ,culprits)) (+perf-slow-rows 1)))
      (should (eq cmd 'test-typed-letter))
      (should (= n 1))
      (should (equal culprits '(garbage-collect))))))

(ert-deftest perf/slow-commands-counted-unless-they-read-input ()
  (let* ((+perf--slow (make-hash-table :test #'equal))
         (+perf-slow-threshold 0.2)
         (+perf-freeze-recorder-mode nil)
         (this-command 'test-slow-cmd))
    ;; Took 0.3 s and read nothing more: counted.
    (setq +perf--command-start (cons (- (float-time) 0.3) num-nonmacro-input-events)
          +perf--command-start-gc gc-elapsed)
    (+perf--command-end-h)
    ;; Took 0.1 s: not.
    (setq +perf--command-start (cons (- (float-time) 0.1) num-nonmacro-input-events))
    (+perf--command-end-h)
    ;; Took 5 s but read a key meanwhile (a y/n prompt): not.
    (setq +perf--command-start (cons (- (float-time) 5) (1- num-nonmacro-input-events)))
    (+perf--command-end-h)
    (pcase-let ((`((,cmd ,n ,total ,_worst ,_c)) (+perf-slow-rows 1)))
      (should (eq cmd 'test-slow-cmd))
      (should (= n 1))
      (should (< 0.29 total 0.4)))))

(ert-deftest perf/slow-commands-add-up-over-days-saved-and-read-back ()
  (let* ((file (make-temp-file "slow" nil ".eld"))
         (+perf-slow-file file)
         (+perf--slow (make-hash-table :test #'equal))
         (+perf--slow-dirty nil)
         (yesterday (format-time-string "%F" (time-subtract nil 86400)))
         (old (format-time-string "%F" (time-subtract nil (* 40 86400)))))
    (unwind-protect
        (progn
          (+perf-note-slow 'a 0.5 '(+x))
          (+perf-note-slow 'a 0.3 '(+x +y))
          (puthash (cons yesterday 'a) (list 2 2.0 1.5 '((+y . 2))) +perf--slow)
          (puthash (cons yesterday 'b) (list 1 0.4 0.4 nil) +perf--slow)
          (puthash (cons old 'c) (list 9 99.0 9.0 nil) +perf--slow)
          (should (equal (mapcar #'car (+perf-slow-rows 1)) '(a)))
          (let ((week (+perf-slow-rows 7)))
            (should (equal (mapcar #'car week) '(a b)))       ; c is 40 days old
            (should (equal (cdr (assq 'a week)) '(4 2.8 1.5 (+y +x))))) ; +y named 3×, +x 2×
          (+perf--slow-save)
          ;; Read back: entries over 30 days old are dropped.
          (let ((+perf--slow nil))
            (should (gethash (cons yesterday 'b) (+perf--slow-table)))
            (should-not (gethash (cons old 'c) (+perf--slow-table))))
          (save-window-excursion
            (+perf/slow-commands)
            (with-current-buffer "*slow commands*"
              (should (string-match-p "| 0.8 s | +2 | 0.50 s | a +| \\+x, \\+y" (buffer-string)))
              (kill-buffer))))
      (delete-file file))))

(ert-deftest perf/client-evals-of-a-second-or-more-are-noted ()
  (let ((+perf--client-evals (make-ring 10))
        (+perf--client-eval-running nil))
    (+perf--client-eval-a (lambda (_ _) (should (equal "(fast)" (cdr +perf--client-eval-running)))) "(fast)" nil)
    (should (ring-empty-p +perf--client-evals))
    (should-not +perf--client-eval-running)
    (+perf--client-eval-a (lambda (_ _) (sleep-for 1.05)) "(slow)" nil)
    (should (equal "(slow)" (nth 2 (ring-ref +perf--client-evals 0))))))

(ert-deftest perf/freeze-recorder-ignores-suspend ()
  (let* ((dir (make-temp-file "freezes" t))
         (counter (make-temp-file "suspends" nil nil "3\n"))
         (+perf-freeze-dir (file-name-as-directory dir))
         (+perf-suspend-count-file counter)
         (+perf--suspend-count nil)
         (+perf--freeze-last nil)
         (+perf--freeze-ticks 1)
         (inhibit-message t))
    (cl-letf (((symbol-function 'executable-find) #'ignore)
              ((symbol-function 'profiler-cpu-running-p) (lambda () t))
              ((symbol-function 'profiler-cpu-log) #'ignore))
      (unwind-protect
          (progn
            (+perf--freeze-tick)                        ; first tick
            ;; 30 s later, the laptop slept in between.
            (setq +perf--freeze-last (- (float-time) 30))
            (with-temp-file counter (insert "4\n"))
            (+perf--freeze-tick)
            (should-not (directory-files dir nil "\\.txt\\'"))
            ;; 30 s later, no suspend: a real freeze.
            (setq +perf--freeze-last (- (float-time) 30))
            (+perf--freeze-tick)
            (should (= 1 (length (directory-files dir nil "\\.txt\\'")))))
        (delete-directory dir t)
        (delete-file counter)))))

(ert-deftest perf/freeze-recorder-turns-off-when-the-profile-cant-be-read ()
  ;; Emacs 32.0.50: once exporting the CPU log fails, it fails every time.
  (let ((+perf-freeze-recorder-mode t) stopped msg)
    (cl-letf (((symbol-function 'profiler-cpu-log) (lambda () (error "Stack overflow in equal")))
              ((symbol-function 'profiler-cpu-stop) (lambda () (setq stopped t)))
              ((symbol-function '+perf-freeze-recorder-mode)
               (lambda (arg) (setq +perf-freeze-recorder-mode (> arg 0))))
              ((symbol-function 'message) (lambda (fmt &rest args) (setq msg (apply #'format fmt args)))))
      (should-not (+perf--cpu-log))
      (should-not +perf-freeze-recorder-mode)
      (should stopped)
      (should (string-match-p "Freeze recorder off.*Stack overflow in equal" msg)))))
(ert-deftest perf/freeze-recorder-off-in-batch ()
  (should-not +perf-freeze-recorder-mode))

(defvar pulsar-pulse-functions)
(defvar pulsar-pulse-region-functions)

(ert-deftest perf/pulsar-aliases-resolved-only-when-something-changed ()
  (let ((+perf--pulsar-resolved nil)
        (pulsar-pulse-functions (list 'a))
        (pulsar-pulse-region-functions (list 'b))
        (load-history (list '("x")))
        (runs 0))
    (cl-flet ((resolve () (+perf-pulsar-resolve-once-a (lambda () (cl-incf runs)))))
      (resolve) (resolve)
      (should (= runs 1))
      (push '("y") load-history)          ; new code loaded
      (resolve)
      (should (= runs 2))
      (setq pulsar-pulse-functions (list 'a 'c)) ; user replaced the list
      (resolve) (resolve)
      (should (= runs 3)))))


(ert-deftest perf/savehist-drops-huge-and-secret-kills ()
  (let* ((key (concat "sk-ant-" "api03-" (make-string 40 ?x)))
         (gh (concat "ghp_" (make-string 36 ?a)))
         (kills (list "normal text" (make-string 70000 ?y)
                      (concat "export KEY=" key) gh "sk-ant- mentioned in prose"
                      "-----BEGIN OPENSSH PRIVATE KEY-----\nabc")))
    (should (equal (+perf-persistable-kills kills)
                   '("normal text" "sk-ant- mentioned in prose")))))

(require 'savehist)

(ert-deftest perf/savehist-filter-leaves-live-kill-ring-alone ()
  (let ((kill-ring (list "keep" (make-string 70000 ?z)))
        seen)
    (+perf-savehist-filter-a (lambda () (setq seen (copy-sequence kill-ring))))
    (should (equal seen '("keep")))
    (should (= 2 (length kill-ring)))))


(ert-deftest perf/savehist-filters-secrets-in-every-history ()
  (defvar claude-test-history nil)
  (let* ((key (concat "sk-ant-" "usr-" (make-string 40 ?k)))
         (savehist-minibuffer-history-variables '(claude-test-history))
         (savehist-additional-variables '(register-alist))
         (claude-test-history (list "(setq x 1)" (format "(setq k %S)" key)))
         (register-alist (list (cons ?a "plain") (cons ?k key)))
         (kill-ring nil)
         seen)
    (+perf-savehist-filter-a
     (lambda () (setq seen (list claude-test-history register-alist))))
    (should (equal seen '(("(setq x 1)") ((?a . "plain")))))
    ;; Live values untouched.
    (should (= 2 (length claude-test-history)))
    (should (= 2 (length register-alist)))))

(ert-deftest perf/savehist-filter-keeps-variable-list-intact ()
  ;; delete-dups on (append ... savehist-additional-variables) once dropped
  ;; kill-ring from the live list, so savehist stopped writing it.
  (let* ((savehist-minibuffer-history-variables '(kill-ring))
         (savehist-additional-variables (list 'kill-ring '(search-ring . 10)))
         (kill-ring (list "keep"))
         (search-ring nil))
    (+perf-savehist-filter-a #'ignore)
    (should (equal savehist-additional-variables '(kill-ring (search-ring . 10))))))

(provide 'test-lisp)
;;; test-lisp.el ends here

;;; +screenshot

(load (expand-file-name "../lisp/+screenshot" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(ert-deftest screenshot/files-newest-first ()
  (let* ((+screenshot-dir (file-name-as-directory (make-temp-file "shots" t)))
         (old (expand-file-name "b-old.png" +screenshot-dir))
         (new (expand-file-name "a-new.png" +screenshot-dir)))
    (unwind-protect
        (progn
          (write-region "" nil old) (write-region "" nil new)
          (write-region "" nil (expand-file-name "notes.txt" +screenshot-dir))
          (set-file-times old (time-subtract nil 3600))
          ;; By time, not by name; images only.
          (should (equal (+screenshot-files) (list new old))))
      (delete-directory +screenshot-dir t))))

(ert-deftest screenshot/insert-file-per-mode ()
  (let ((file (expand-file-name "~/Pictures/Screenshots/x.png")))
    (with-temp-buffer
      (+screenshot-insert-file file)
      (should (equal (buffer-string) "~/Pictures/Screenshots/x.png")))
    (with-temp-buffer
      (org-mode)
      (+screenshot-insert-file file)
      (should (equal (buffer-string) "[[file:~/Pictures/Screenshots/x.png]]")))))

(ert-deftest screenshot/inline-is-a-data-uri-org-reads-back ()
  ;; inbox 2026-12-24: the picture itself in the text, also without a file.
  (let* ((+screenshot-dir (file-name-as-directory (make-temp-file "shots" t)))
         (file (expand-file-name "shot.png" +screenshot-dir))
         (bytes (apply #'unibyte-string (number-sequence 0 255)))
         (+screenshot-inline-max-bytes 100000))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'binary)) (write-region bytes nil file nil 'silent))
          ;; One line unless asked to wrap; wrapped, base64 starts on the comma's line.
          (should (equal (+screenshot-data-uri "image/png" "abc") "data:image/png;base64,YWJj"))
          (should (string-match-p "\\`data:image/png;base64,[A-Za-z0-9+/]\\{10\\}\n"
                                  (+screenshot-data-uri "image/png" bytes 10)))
          (should (equal (+screenshot-data-decode (substring (+screenshot-data-uri "image/png" bytes 10) 5))
                         (cons "image/png" bytes)))
          (should-not (+screenshot-data-decode "text/plain,hello"))
          ;; Org: a link of type data whose path decodes to the file's bytes.
          (with-temp-buffer
            (org-mode)
            (insert "Look: ")
            (should (string-match-p "1 KB as 1 KB of text" (+screenshot/insert-inline)))
            (should (string-match-p "\\`Look: \\[\\[data:image/png;base64," (buffer-string)))
            (should (<= (apply #'max (mapcar #'length (cdr (split-string (buffer-string) "\n")))) 78))
            (goto-char 10)
            (let ((link (org-element-context)))
              (should (eq (org-element-type link) 'link))
              (should (equal (org-element-property :type link) "data"))
              (should (equal (cdr (+screenshot-data-decode (org-element-property :path link))) bytes))))
          ;; A file link becomes the image inline.
          (with-temp-buffer
            (org-mode)
            (insert (format "See [[file:%s]] here" file))
            (goto-char 8)
            (+screenshot/inline-link-at-point)
            (should (string-match-p "\\`See \\[\\[data:image/png;base64,[^]]+\\]\\] here\\'" (buffer-string))))
          ;; Elsewhere: Markdown an image, plain text the bare URI, on one line.
          (with-temp-buffer
            (+screenshot-insert-inline file)
            (should (string-match-p "\\`data:image/png;base64,[A-Za-z0-9+/=]+\\'" (buffer-string))))
          (should (equal (+screenshot-data-export "image/png;base64,YW\nJj" "x" 'html)
                         "<img src=\"data:image/png;base64,YWJj\" alt=\"x\"/>"))
          (should-not (+screenshot-data-export "image/png;base64,YWJj" nil 'latex)))
      (delete-directory +screenshot-dir t))))

(ert-deftest screenshot/insert-latest-no-prompt ()
  (let* ((+screenshot-dir (file-name-as-directory (make-temp-file "shots" t)))
         (old (expand-file-name "old.png" +screenshot-dir))
         (new (expand-file-name "new.png" +screenshot-dir)))
    (unwind-protect
        (progn
          (write-region "" nil old) (write-region "" nil new)
          (set-file-times old (time-subtract nil 3600))
          (with-temp-buffer
            (org-mode)
            (+screenshot/insert-latest)
            (should (equal (buffer-string) (format "[[file:%s]]" (abbreviate-file-name new)))))
          ;; A prefix arg counts back: 2 is the one before.
          (with-temp-buffer
            (org-mode)
            (+screenshot/insert-latest 2)
            (should (equal (buffer-string) (format "[[file:%s]]" (abbreviate-file-name old)))))
          (should-error (with-temp-buffer (+screenshot/insert-latest 3)) :type 'user-error))
      (delete-directory +screenshot-dir t))))

(ert-deftest screenshot/clipboard-history-images ()
  "Images in cliphist are decoded once, text skipped; a picked one is kept."
  (let* ((run (make-temp-file "run" t))
         (process-environment (cons (concat "XDG_RUNTIME_DIR=" run) process-environment))
         (+screenshot-dir (file-name-as-directory (make-temp-file "shots" t)))
         (decoded nil))
    (unwind-protect
        (cl-letf (((symbol-function 'executable-find) (lambda (_) t))
                  ((symbol-function 'process-lines)
                   (lambda (&rest _) '("9\tsome text" "8\t[[ binary data 39 KiB png 944x1016 ]]"
                                       "7\t[[ binary data 2 KiB jpeg 10x10 ]]")))
                  ((symbol-function 'call-process-region)
                   (lambda (beg end &rest _)
                     (let ((id (string-trim (buffer-substring beg end))))
                       (push id decoded)
                       (delete-region beg end)
                       (insert "IMG" id)))))
          (let ((files (+screenshot--history-images)))
            (should (equal (mapcar #'file-name-nondirectory files) '("8.png" "7.jpeg")))
            (should (equal (with-temp-buffer (insert-file-contents (car files)) (buffer-string)) "IMG8"))
            (+screenshot--history-images)
            (should (equal decoded '("7" "8")))
            (let ((kept (+screenshot--keep (car files))))
              (should (equal kept (expand-file-name "clip-8.png" +screenshot-dir)))
              (should (file-exists-p kept)))
            (should (equal (+screenshot--keep "/x/shot.png") "/x/shot.png"))
            ;; The same bytes saved as a screenshot: that file stands in.
            (let ((same (expand-file-name "s1.png" +screenshot-dir))
                  (other (expand-file-name "s2.png" +screenshot-dir)))
              (write-region "IMG7" nil other) (write-region "IMG8" nil same)
              (should (equal (+screenshot--saved-twin (car files) (list other same)) same))
              (should (equal (+screenshot--saved-twin (cadr files) (list same)) (cadr files))))))
      (delete-directory run t)
      (delete-directory +screenshot-dir t))))

;;; +format

(load (expand-file-name "../lisp/+format" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(ert-deftest diagnostics/format-wraps-and-labels ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (cl-letf (((symbol-function 'flycheck-error-message) (lambda (e) (car e)))
            ((symbol-function 'flycheck-error-level) (lambda (e) (cadr e)))
            ((symbol-function 'flycheck-error-checker) (lambda (_) '+org-lint))
            ((symbol-function 'flycheck-error-id) (lambda (_) "blank-lines")))
    (let ((text (+diagnostics--format
                 (list (list (concat "No blank line before this heading, and the text goes on for "
                                     "quite a while so that it has to wrap somewhere sensible")
                             'warning)
                       (list "Second" 'error))
                 40)))
      (should (string-prefix-p "● No blank line" text))
      ;; Wrapped under the text, not under the mark.
      (should (string-match-p "\n  [a-z]" text))
      (should (cl-every (lambda (l) (<= (length l) 42)) (split-string text "\n")))
      (should (string-match-p "\\+org-lint · blank-lines" text))
      (should (string-match-p "\n● Second" text)))))

(ert-deftest transient/borrowed-window-is-given-back ()
  "A menu shown in a window that had a buffer already: the window keeps
its buffer and `other-window' can reach it again.  Since Emacs 31 the
record of the borrowing is in `quit-restore-prev', where transient does
not look; it deleted the window (or its frame) or left it unreachable."
  (skip-unless (>= emacs-major-version 31))
  (load (expand-file-name "+transient" test-lisp-dir) nil t)
  (save-window-excursion
    (delete-other-windows)
    (switch-to-buffer (get-buffer-create " tr-first"))
    (let ((work (get-buffer-create " tr-work"))
          (menu (get-buffer-create " tr-menu"))
          (win (selected-window))
          (handed 'not-called))
      (unwind-protect
          (progn
            ;; The window was filled by `display-buffer' before, twice.
            (display-buffer work '(display-buffer-same-window))
            (display-buffer work '(display-buffer-same-window))
            (should (eq (car (window-parameter win 'quit-restore)) 'same))
            ;; What transient does when its menu finds no room of its own.
            (display-buffer menu '(display-buffer-use-some-window))
            (should (eq (window-buffer win) menu))
            (set-window-parameter win 'prev--no-other-window nil)
            (set-window-parameter win 'no-other-window t)
            (should (+transient--borrowed-p win))
            (dlet ((transient--window win))
              (+transient--give-back-a (lambda () (setq handed transient--window))))
            ;; Transient's own removal ran, but without the window.
            (should-not handed)
            (should (window-live-p win))
            (should (eq (window-buffer win) work))
            (should-not (window-parameter win 'no-other-window))
            ;; A window made for the menu is transient's to delete.
            (let ((own (split-window)))
              (set-window-buffer own menu)
              (set-window-parameter own 'quit-restore (list 'window 'window win menu))
              (should-not (+transient--borrowed-p own))
              (dlet ((transient--window own))
                (+transient--give-back-a (lambda () (setq handed transient--window))))
              (should (eq handed own))
              (delete-window own))
            ;; A window an earlier menu left behind is released.
            (set-window-parameter win 'quit-restore-prev (list 'other nil nil menu))
            (set-window-parameter win 'no-other-window t)
            (should (= (+transient--heal-windows) 1))
            (should-not (window-parameter win 'no-other-window))
            (should (= (+transient--heal-windows) 0)))
        (mapc #'kill-buffer (list work menu " tr-first"))))))

(ert-deftest transient/a-menus-commands-are-loaded-ahead ()
  ;; What a menu's first opening would load is loaded in an idle moment.
  (load (expand-file-name "+transient" test-lisp-dir) nil t)
  ;; The commands of a layout, whatever its shape.
  (should (equal (+transient--layout-commands
                  '([1 transient-columns nil
                       ([1 transient-column (:description "A")
                           ((1 transient-suffix (:key "a" :description "one" :command test-pre-one))
                            (transient-suffix :key "b" :command test-pre-two))])]))
                 '(test-pre-one test-pre-two)))
  (should-not (+transient--layout-commands nil))
  (let* ((dir (make-temp-file "preload" t))
         (file (expand-file-name "test-pre-lib.el" dir))
         (+transient--preload-tried nil)
         (+transient--preload-timer nil)
         (+transient-preload-menus "\\`test-pre/")
         (scheduled 0))
    (unwind-protect
        (cl-letf (((symbol-function '+transient--preload-schedule) (lambda () (cl-incf scheduled))))
          (with-temp-file file
            (insert ";;; -*- lexical-binding: t -*-\n(defun test-pre-one () (interactive) 1)\n"))
          (autoload 'test-pre-one file nil t)
          ;; A command whose library is missing is tried once and left.
          (autoload 'test-pre-gone (expand-file-name "test-pre-gone.el" dir) nil t)
          (defalias 'test-pre-two #'ignore)
          (put 'test-pre/menu 'transient--prefix t)
          (put 'test-pre/menu 'transient--layout
               '([1 transient-column nil
                    ((1 transient-suffix (:key "a" :command test-pre-one))
                     (1 transient-suffix (:key "b" :command test-pre-two))
                     (1 transient-suffix (:key "c" :command test-pre-gone)))]))
          ;; Another menu is not looked at.
          (put 'other-pre/menu 'transient--prefix t)
          (put 'other-pre/menu 'transient--layout '([1 transient-column nil ((1 transient-suffix (:key "a" :command test-pre-gone)))]))
          (should (equal (sort (+transient-preload-pending) #'string<) '(test-pre-gone test-pre-one)))
          (+transient--preload-step)
          (+transient--preload-step)
          (should-not (autoloadp (symbol-function 'test-pre-one)))
          (should (= (test-pre-one) 1))
          (should (autoloadp (symbol-function 'test-pre-gone)))
          (should-not (+transient-preload-pending))
          ;; It came again after each load, and not once nothing was left.
          (should (= scheduled 2))
          (+transient--preload-step)
          (should (= scheduled 2))
          ;; Switched off: nothing is pending.
          (let ((+transient-preload-menus nil) (+transient--preload-tried nil))
            (should-not (+transient-preload-pending))))
      (dolist (s '(test-pre-one test-pre-two test-pre-gone)) (fmakunbound s))
      (dolist (s '(test-pre/menu other-pre/menu)) (put s 'transient--prefix nil) (put s 'transient--layout nil))
      (delete-directory dir t))))

(ert-deftest transient/resume-reopens-what-closed-last ()
  (load (expand-file-name "+transient" test-lisp-dir) nil t)
  (let ((+transient--ring nil) (+minibuffer--ring '((:command x))) (+minibuffer--closed-at 100.0)
        (opened nil) (mini nil))
    (dlet ((transient--prefix 'stub))
      (cl-letf (((symbol-function 'eieio-oref) (lambda (_o _s) nil)))
        (+transient--record-a 'magit-log)
        (+transient--record-a 'well-formed-menu)
        (+transient--record-a 'magit-log)))
    (should (equal (mapcar (lambda (e) (plist-get e :prefix)) +transient--ring) '(magit-log well-formed-menu)))
    (cl-letf (((symbol-function 'call-interactively) (lambda (c &rest _) (setq opened c)))
              ((symbol-function '+minibuffer/resume) (lambda () (setq mini t))))
      ;; The menu opened after the minibuffer closed: the menu comes back.
      (+resume/last)
      (should (eq opened 'magit-log))
      ;; A minibuffer closed since: that comes back.
      (setq +minibuffer--closed-at (+ (float-time) 10))
      (+resume/last)
      (should mini))))

(ert-deftest completion/next-word-after-a-space ()
  ;; The words that followed the previous one (C-SPC after a space ranks them first).
  (with-temp-buffer
    (text-mode)
    (insert "The parser reads tokens. The parser builds trees. The parser reads input. The parser ")
    (should (equal (+completion--next-words "parser") '(("reads" . 2) ("builds" . 1))))))

(ert-deftest completion/paths-by-their-shape ()
  (let ((dir (make-temp-file "pathcomp" t)))
    (make-directory (expand-file-name "vault" dir))
    (dolist (case '("See =%s/va" "See ~/x %s/va" "[[file:%s/va" "Run %s/va"))
      (with-temp-buffer
        (insert (format case dir))
        (let ((r (+completion-path-capf)))
          (should r)
          (should (equal (all-completions (buffer-substring (nth 0 r) (nth 1 r)) (nth 2 r)) '("vault/"))))))
    (with-temp-buffer
      (insert "Plain words va")
      (should-not (+completion-path-capf)))
    (delete-directory dir t)))

(ert-deftest completion/popup-stands-before-a-hint ()
  ;; With an overlay's words at point Emacs gives the place behind them.
  (with-temp-buffer
    (insert "@model:")
    (let ((behind (list nil (point) '(900 . 20) 0)) (hint (make-overlay (point) (point))))
      (cl-letf (((symbol-function 'posn-at-point)
                 (lambda (at &rest _) (list nil at '(60 . 20) 0 nil at '(6 . 0) nil '(3 . 5) '(10 . 22)))))
        ;; No words there: corfu's own place stays.
        (should (equal (+corfu--before-words (list behind 'rest)) (list behind 'rest)))
        (overlay-put hint 'after-string "  C-r earlier prompts")
        (let ((args (+corfu--before-words (list behind 'rest))))
          (should (equal (posn-x-y (car args)) '(70 . 20)))
          (should (eq (cadr args) 'rest))
          ;; The caller's own list is not written to.
          (should (equal (posn-x-y behind) '(900 . 20))))
        ;; At the start of a line there is nothing before it.
        (insert "\n")
        (move-overlay hint (point) (point))
        (let ((args (list (list nil (point) '(900 . 20) 0))))
          (should (eq (+corfu--before-words args) args)))
        (should (equal (+corfu--before-words '(nil 1)) '(nil 1)))))))

(ert-deftest completion/popup-colors-come-from-the-theme ()
  ;; No color named for corfu's faces: they inherit the theme's tooltip and
  ;; selection (inbox: the blue tint clashed with doom-vibrant).  Faces are
  ;; shimmed away in batch, so this reads the forms in the file.
  (let ((forms (with-temp-buffer
                 (insert-file-contents (expand-file-name "+completion.el" test-lisp-dir))
                 (let (acc) (condition-case nil (while t (push (read (current-buffer)) acc))
                              (end-of-file)) acc)))
        corfu)
    (dolist (f forms)
      (when (and (eq (car-safe f) 'custom-set-faces!) (string-search "corfu" (format "%S" f)))
        (push f corfu)))
    (should corfu)
    (should-not (string-match-p "\"#[0-9a-fA-F]+\"\\|doom-color\\|doom-blend" (format "%S" corfu)))
    (should (string-search "(corfu-current :inherit vertico-current" (format "%S" corfu)))))

(ert-deftest org-links/state-and-description ()
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (let ((dir (make-temp-file "links" t)))
    (clrhash +org-links--exists)
    (should (eq (+org-links--exists-p dir) 'dir))
    (should (eq (+org-links--exists-p (expand-file-name "x.org" dir)) nil))
    (should (string-match-p "doesn't exist" (+org-links--describe "file" "~/nope.pdf" 'missing)))
    (should (null (+org-links--local-file "/ssh:host:/etc/hosts")))
    (should (equal (+org-links--local-file "/tmp/a.org::*Heading") "/tmp/a.org"))
    (delete-directory dir t)))

(ert-deftest org-links/a-clone-does-not-kill-the-base-buffers-markers ()
  ;; org-capture works in a clone of the target buffer.  The clone got the
  ;; base's (BEG . END) cons, let go of it and so killed the base's markers:
  ;; font-lock in the base then signalled at every redisplay.
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "see [[file:a.org][a]] and more\n")
    (setq +org-links--revealed (cons (copy-marker 5) (copy-marker 22 t)))
    (let* ((base (current-buffer))
           (clone (make-indirect-buffer base (generate-new-buffer-name "clone") t)))
      (unwind-protect
          (progn
            (with-current-buffer clone
              (should (eq +org-links--revealed (buffer-local-value '+org-links--revealed base)))
              (goto-char (point-max))
              (+org-links-reveal-h)
              (should-not +org-links--revealed))
            ;; the base's pair is alive and font-lock's advice runs clean
            (should (eq (marker-buffer (car +org-links--revealed)) base))
            (+org-links-keep-revealed-a 1 (point-max)))
        (kill-buffer clone)))
    ;; and a pair that did die (the old damage) is dropped, not compared
    (set-marker (car +org-links--revealed) nil)
    (+org-links-keep-revealed-a 1 (point-max))
    (should-not +org-links--revealed)))

(ert-deftest screenshot/take-shoots-the-dragged-region-and-links-it ()
  (load (expand-file-name "+screenshot" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "shots" t)))
         (+screenshot-dir dir)
         calls)
    (unwind-protect
        (cl-letf (((symbol-function 'call-process)
                   (lambda (program &rest args)
                     (push (cons program args) calls)
                     (when (equal program "grim")
                       (write-region "png" nil (car (last args)) nil 'silent))
                     0))
                  ((symbol-function 'executable-find) (lambda (&rest _) "/bin/true")))
          (let ((file (+screenshot--shoot "10,20 300x200" (+screenshot--new-file))))
            (should (string-match-p "/[0-9]\\{8\\}_[0-9]\\{6\\}\\.png\\'" file))
            (should (equal (last (assoc "grim" calls) 3) (list "-g" "10,20 300x200" file)))
            (should (assoc "wl-copy" calls))
            (with-temp-buffer
              (insert "ab")
              (+screenshot--took file (copy-marker 2))
              (should (equal (buffer-string) (format "a%sb" (abbreviate-file-name file)))))
            ;; a buffer that is gone, or read-only, gets no text
            (let ((marker (with-temp-buffer (point-marker))))
              (+screenshot--took file marker))
            (with-temp-buffer
              (setq buffer-read-only t)
              (+screenshot--took file (point-marker))
              (should (equal (buffer-string) "")))))
      (delete-directory dir t))))

(ert-deftest messages/times-and-colors-without-recursion ()
  (load (expand-file-name "+messages" test-lisp-dir) nil t)
  (with-current-buffer (messages-buffer) (+messages-setup-h))
  ;; *Messages* is read-only and stamping runs inside `message': this once
  ;; recursed forever (an error, reported by `message', stamped again).
  (message "[eglot] (warning) Use ‘find-file’ or C-x C-f")
  (message "plain")
  (message "plain")
  (with-current-buffer "*Messages*"
    (font-lock-ensure)
    (goto-char (point-max))
    (forward-line -2)
    (should (string-match-p "\\`[0-9:]+ \\'" (get-text-property (point) 'line-prefix)))
    (should (memq '+messages-tag (ensure-list (get-text-property (point) 'face))))
    (forward-line 1)
    (should (equal (buffer-substring-no-properties (line-beginning-position) (line-end-position)) "plain [2 times]"))
    (should (get-text-property (point) 'line-prefix))))

(ert-deftest org-subtree-edit/round-trip-at-its-level ()
  (load (expand-file-name "+org-subtree-edit" test-lisp-dir) nil t)
  (require 'org)
  (cl-letf (((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b))))
    (with-temp-buffer
      (let ((org-mode-hook nil)) (org-mode))
      (insert "* Top\n** Middle\n*** Deep\ntext\n**** Deeper\n** Next\n")
      (let ((src (current-buffer)))
        (goto-char (point-min)) (search-forward "*** Deep")
        (+org-subtree-edit)
        ;; Promoted: level 3 reads as level 1.
        (should (equal (buffer-string) "* Deep\ntext\n** Deeper\n"))
        (goto-char (point-max)) (insert "** Added\n")
        (cl-letf (((symbol-function 'quit-window) #'ignore))
          (+org-subtree-edit-finish))
        (with-current-buffer src
          (should (equal (buffer-string) "* Top\n** Middle\n*** Deep\ntext\n**** Deeper\n**** Added\n** Next\n")))))
    ;; The original changed meanwhile: refuses.
    (with-temp-buffer
      (let ((org-mode-hook nil)) (org-mode))
      (insert "* A\nbody\n* B\n")
      (let ((src (current-buffer)))
        (goto-char (point-min))
        (+org-subtree-edit)
        (let ((edit (current-buffer)))
          (with-current-buffer src (goto-char (point-min)) (forward-line 1) (insert "changed\n"))
          (set-buffer edit)
          (should-error (+org-subtree-edit-finish) :type 'user-error))))))

(ert-deftest org-vault/a-view-asks-about-its-link-only-when-you-store-one ()
  (load (expand-file-name "+org-vault" test-lisp-dir) nil t)
  (let ((this-command 'org-capture))
    (should-not (+org-vault--view-link-a (lambda (&rest _) 'stored))))
  (let ((this-command 'org-store-link))
    (should (eq (+org-vault--view-link-a (lambda (&rest _) 'stored)) 'stored))))

(defmacro test-capture-vault (files &rest body)
  "Run BODY in a vault made of FILES, ((NAME . TEXT) …), then throw it away."
  (declare (indent 1))
  `(progn
     (load (expand-file-name "+org-ai-capture" test-lisp-dir) nil t)
     (require 'org)
     (let* ((org-directory (file-name-as-directory (file-truename (make-temp-file "vault" t))))
            (org-inhibit-startup t)
            (org-todo-keywords '((sequence "TODO(t)" "IDEA(i)" "|" "DONE(d)"))))
       (cl-flet ((text (name) (with-current-buffer (find-file-noselect (expand-file-name name org-directory))
                                (buffer-substring-no-properties (point-min) (point-max))))
                 (disk (name) (with-temp-buffer (insert-file-contents (expand-file-name name org-directory)) (buffer-string))))
         (ignore #'text #'disk)
         (unwind-protect
             (progn
               (pcase-dolist (`(,name . ,text) ,files)
                 (let ((file (expand-file-name name org-directory)))
                   (make-directory (file-name-directory file) t)
                   (with-temp-file file (insert text))))
               (cl-letf (((symbol-function 'display-buffer) #'ignore)
                         ((symbol-function 'quit-window) (lambda (&rest _) (kill-buffer))))
                 ,@body))
           (dolist (buffer (buffer-list))
             (when (or (and (buffer-file-name buffer) (string-prefix-p org-directory (buffer-file-name buffer)))
                       (string-match-p "\\`\\*\\(?:capture →\\|Filed into\\)" (buffer-name buffer)))
               (with-current-buffer buffer (set-buffer-modified-p nil))
               (kill-buffer buffer)))
           (delete-directory org-directory t))))))

(defun test-capture-answer (&rest placements)
  "A `familiar-request' that answers with PLACEMENTS at once.
In them, a string for \"under\" or \"same\" is the title of a place."
  (lambda (prompt &rest args)
    (funcall (plist-get args :callback)
             (json-serialize
              (list :placements
                    (vconcat
                     (cl-loop for placement in placements for k from 1
                              collect (append (list :entry k)
                                              (cl-loop for (key value) on placement by #'cddr
                                                       append (list key (if (and (memq key '(:under :same)) (stringp value))
                                                                            (with-temp-buffer
                                                                              (insert prompt) (goto-char (point-min))
                                                                              (re-search-forward (format "\\[\\([0-9]+\\)\\] .*%s" (regexp-quote value)))
                                                                              (string-to-number (match-string 1)))
                                                                          value))))))))
             nil)))

(defun test-capture-write (text)
  "Write TEXT in the capture buffer and file it."
  (+vault/ai-capture)
  (insert text)
  (+org-ai-capture-finish))

(ert-deftest org-ai-capture/what-the-model-is-shown ()
  "Open headings only, of the files entries may go into; nothing is visited."
  (test-capture-vault '(("inbox.org" . "* TODO Open :emacs:\n** step\n* DONE Closed\n** under it\n* [#A] Prio\n**** too deep\n")
                        ("roam/movies.org" . "#+title: Movies\n#+filetags: :film:\n\n* Seen\n")
                        ("archive/old.org" . "* Old\n") ("agent/report.org" . "* Report\n") ("roam/daily/2026-12-25.org" . "* Day\n")
                        ("CLAUDE.md" . "# V\n\n## Tasks\n\nto the inbox\n\n## Code\n\nno\n\n## Places\n\nroam\n"))
    (let* ((before (length (buffer-list)))
           (+vault-capture-max-headings 3)
           (places (+vault-capture--places 'vault))
           (shown (+vault-capture--shown places)))
      (should (equal (mapcar #'+vault-item-title shown) '("inbox" "Open" "step" "Prio" "Movies" "Seen")))
      (should (equal (+vault-capture--tags shown) '(("emacs" . 1) ("film" . 1))))
      (should (equal (+vault-capture--rules) "## Tasks\n\nto the inbox\n\n## Places\n\nroam"))
      (let ((prompt (+vault-capture--prompt shown '("* A\nb") :tags '(("emacs" . 1)) :from "x.el" :hint "under Seen")))
        (should (string-search "[1] inbox.org: inbox\n  [2] TODO Open :emacs:\n    [3] step\n" prompt))
        (should (string-search "{1} * A\n    b\n" prompt))
        (should (string-search "that decides: under Seen" prompt)))
      ;; Looking things up.
      (should (string-prefix-p "[2] Open" (+vault-capture--search "OPEN todo" shown)))
      (should (equal (+vault-capture--search "nowhere" shown) "Nothing found."))
      (should (equal (+vault-capture--subtree-text (nth 1 shown)) "* TODO Open :emacs:\n** step\n"))
      (should (= before (length (buffer-list))))
      ;; Many headings side by side: the file only.
      (let ((+vault-capture-max-headings 0))
        (should (equal (mapcar #'+vault-item-title (+vault-capture--shown places))
                       '("inbox" "Open" "step" "Prio" "Movies")))))))

(ert-deftest org-ai-capture/entries-and-their-time ()
  (load (expand-file-name "+org-ai-capture" test-lisp-dir) nil t)
  (should (equal (+org-ai-capture--entries "** A\nbody\n*** sub\n** B") '("** A\nbody\n*** sub" "** B")))
  (should (equal (+org-ai-capture--entries "TODO Write report\n\nBuy milk\n* C\nd") '("* TODO Write report" "* Buy milk" "* C\nd")))
  (should-not (+org-ai-capture--entries " \n"))
  (let ((stamp "\\[[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9] [^]]+ [0-9][0-9]:[0-9][0-9]\\]"))
    (should (string-match-p (concat "\\`\\* A\n" stamp "\n\nbody\\'") (+org-ai-capture--stamp "* A\nbody")))
    (should (string-match-p (concat "\\`\\* A\n:PROPERTIES:\n:X: 1\n:END:\n" stamp "\\'")
                            (+org-ai-capture--stamp "* A\n:PROPERTIES:\n:X: 1\n:END:"))))
  (should (equal (+org-ai-capture--stamp "* A\n[2026-12-25 Fr 05:00]") "* A\n[2026-12-25 Fr 05:00]")))

(ert-deftest org-ai-capture/entries-go-where-the-answer-says ()
  (test-capture-vault '(("inbox.org" . "* TODO Fix the popup :emacs:\n") ("roam/movies.org" . "#+title: Movies\n\n* Seen\n** Alien\n* Other\n"))
    (cl-letf (((symbol-function 'familiar-request)
               (test-capture-answer '(:under "Seen" :same "Alien" :why "a film")
                                    '(:under "inbox" :state "TODO" :tags ["emacs" "invented"])
                                    '(:under "Movies" :heading "To see")
                                    '(:note (:name "../../Reading List" :title "Reading" :tags ["books"]))
                                    '(:under 999))))
      (test-capture-write "Aliens\nPopup flickers\nDune\nBooks\nUnplaced"))
    (should (string-match-p "^\\* Seen\n\\*\\* Alien\n\\*\\* Aliens\n\\[" (disk "roam/movies.org")))
    (should (string-match-p "^\\* To see\n\\*\\* Dune\n" (disk "roam/movies.org")))
    ;; A state and a tag in use; one that isn't is not taken.
    (should (string-match-p "^\\* TODO Popup flickers[ \t]+:emacs:\n\\[" (disk "inbox.org")))
    (should (string-match-p "^\\* Unplaced\n" (disk "inbox.org")))
    (should-not (string-match-p "Aliens\\|Dune\\|Books" (disk "inbox.org")))
    ;; A name can't lead out of the vault; a note has an ID.
    (should (string-match-p "\\`:PROPERTIES:\n:ID: +[^\n]+\n:END:\n#\\+title: Reading\n#\\+filetags: :books:\n\n\\* Books\n" (disk "roam/Reading-List.org")))
    (with-current-buffer +vault-capture--report-name
      (should (string-match-p "Aliens\n     → roam/movies.org › Seen   a film\n     ≈ there already: Alien" (buffer-string)))
      (should (string-match-p "TODO Popup flickers\n     stays in inbox.org   \\+ TODO :emacs:" (buffer-string)))
      ;; Changing it: out of there, into the inbox, taken out.
      (goto-char (point-min)) (search-forward "Aliens")
      (+vault-capture-report-inbox)
      (should (string-match-p "^\\* Aliens" (disk "inbox.org")))
      (should-not (string-match-p "Aliens" (disk "roam/movies.org")))
      (search-forward "Aliens" nil t)
      (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "roam/movies.org › Other")))
        (+vault-capture-report-move))
      (should (string-match-p "^\\* Other\n\\*\\* Aliens" (disk "roam/movies.org")))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (+vault-capture-report-remove))
      (should-not (string-match-p "Aliens" (disk "roam/movies.org")))
      (should (string-match-p "Aliens\n     taken out" (buffer-string))))))

(ert-deftest org-ai-capture/nothing-is-lost ()
  "An entry is in the inbox before anyone is asked, whatever comes back."
  (test-capture-vault '(("inbox.org" . "* One\n") ("b.org" . "* Home\n"))
    (dolist (answer (list nil 'abort "no JSON"))
      (cl-letf (((symbol-function 'familiar-request)
                 (lambda (_ &rest args)
                   (should (string-match-p "^\\* A thought\n" (disk "inbox.org")))
                   (funcall (plist-get args :callback) answer nil))))
        (test-capture-write "A thought"))
      (should (string-match-p "^\\* A thought\n" (disk "inbox.org")))
      (with-current-buffer +vault-capture--report-name
        (should (string-match-p " ! A thought\n     is in inbox.org" (buffer-string)))))
    ;; Being written on when the answer comes: it stays.
    (cl-letf (((symbol-function 'familiar-request)
               (lambda (prompt &rest args)
                 (with-current-buffer (find-file-noselect (expand-file-name "inbox.org" org-directory))
                   (goto-char (point-max)) (insert "more\n"))
                 (apply (test-capture-answer '(:under "Home")) prompt args))))
      (test-capture-write "Another"))
    (should (string-match-p "^\\* Another\n" (text "inbox.org")))
    (should (equal (text "b.org") "* Home\n"))))

(ert-deftest org-ai-capture/refile-moves-the-item-and-nothing-else ()
  (test-capture-vault '(("inbox.org" . "* First\n* Buy light bulbs\n** a child\n* Last\n") ("home.org" . "* Shopping\n"))
    (let ((inbox (find-file-noselect (expand-file-name "inbox.org" org-directory))) prompt kill-ring)
      (cl-letf (((symbol-function 'familiar-request)
                 (lambda (asked &rest args) (setq prompt asked) (apply (test-capture-answer '(:under "First")) asked args))))
        (with-current-buffer inbox
          (goto-char (point-min)) (search-forward "Buy light")
          (+vault/ai-refile))
        ;; It and its child are no places for itself.
        (should-not (string-match-p "\\[[0-9]+\\] \\(?:Buy light bulbs\\|a child\\)" prompt))
        ;; Put in right where it starts, it is not what is taken out.
        (should (equal (disk "inbox.org") "* First\n** Buy light bulbs\n*** a child\n* Last\n"))
        (should-not kill-ring))
      ;; A buffer with unsaved edits gets its entry and stays unsaved.
      (with-current-buffer (find-file-noselect (expand-file-name "home.org" org-directory))
        (goto-char (point-max)) (insert "mine\n"))
      (cl-letf (((symbol-function 'familiar-request) (test-capture-answer '(:under "Shopping"))))
        (with-current-buffer inbox
          (goto-char (point-min)) (search-forward "Buy light")
          (+vault/ai-refile)))
      (should (equal (disk "home.org") "* Shopping\n"))
      (should (string-match-p "mine\n\\*\\* Buy light bulbs\n\\*\\*\\* a child" (text "home.org"))))))

(ert-deftest org-ai-capture/taking-out-leaves-the-rest-as-it-was ()
  (test-capture-vault nil
    (dolist (text '("* A\n\n* B\n" "* A\n** b\n\n* C\n" "* A\n" "* A\n\n\n* B\n** c\n"))
      (dolist (where '(end "* A" "* B"))
        (with-temp-buffer
          (org-mode)
          (insert text)
          (goto-char (point-min))
          (when (or (eq where 'end) (search-forward where nil t))
            (let ((marker (+vault-capture--insert "* New\nbody" (if (eq where 'end) (current-buffer)
                                                                    (copy-marker (line-beginning-position))))))
              (should (string-search "* New\nbody\n" (buffer-string)))
              (should (string-suffix-p "* New\nbody" (+vault-capture--cut marker)))
              (should (equal (buffer-substring-no-properties (point-min) (point-max)) text)))))))))

(ert-deftest org-ai-capture/for-one-buffer ()
  (test-capture-vault nil
    (with-temp-buffer
      (rename-buffer "one-buffer" t)
      (org-mode)
      (insert "* Work\n** Reports\n* Home\n")
      (let ((buffer (current-buffer)))
        (cl-letf (((symbol-function 'familiar-request) (test-capture-answer '(:under "Reports") '(:under "one-buffer"))))
          (+org/ai-capture)
          (insert "* TODO Q4\n* Stray\n")
          (+org-ai-capture-finish))
        (should (equal (with-current-buffer buffer (buffer-substring-no-properties (point-min) (point-max)))
                       "* Work\n** Reports\n*** TODO Q4\n* Home\n\n* Stray\n"))))))

(ert-deftest attention/lag-finds-the-slow-hook-and-cleans-up ()
  (load (expand-file-name "+attention" test-lisp-dir) nil t)
  (let* ((+attention-dir (make-temp-file "attention" t))
         (file (expand-file-name "lag.txt" +attention-dir)))
    (defun attention-test-slow-h () (sleep-for 0.02))
    (defun attention-test-quick-h () nil)
    (add-hook 'post-command-hook #'attention-test-slow-h)
    (add-hook 'post-command-hook #'attention-test-quick-h)
    (unwind-protect
        (progn
          (should (string-match-p "measuring until" (+attention-measure-lag 0.5 file)))
          (dotimes (_ 5) (run-hooks 'post-command-hook))
          ;; Wait for the report itself, not for a fixed while: on a busy
          ;; machine it was now and then not written after 0.8 s.
          (let ((until (+ (float-time) 5.0)))
            (while (and (not (file-exists-p file)) (< (float-time) until))
              (sleep-for 0.05)))
          (let ((report (with-temp-buffer (insert-file-contents file) (buffer-string))))
            (should (string-match-p "^  attention-test-slow-h +[0-9.]+" report))
            ;; Slowest first.
            (should (< (string-search "attention-test-slow-h" report)
                       (or (string-search "attention-test-quick-h" report) most-positive-fixnum))))
          ;; No timing advice left behind.
          (should-not (advice-member-p '+attention 'attention-test-slow-h)))
      (remove-hook 'post-command-hook #'attention-test-slow-h)
      (remove-hook 'post-command-hook #'attention-test-quick-h)
      (delete-directory +attention-dir t))))

(ert-deftest attention/profile-text-ranks-functions ()
  (load (expand-file-name "+attention" test-lisp-dir) nil t)
  (let ((log (make-hash-table :test #'equal)))
    (puthash (vector 'leaf-a 'caller 'top) 30 log)
    (puthash (vector 'leaf-b 'caller 'top) 10 log)
    (let ((text (+attention--profile-text log)))
      (should (string-match-p "100\\.0%  caller" text))
      (should (string-match-p " 75\\.0%  leaf-a" text)))))

(ert-deftest info/highlights-resumes-and-counts ()
  (load (expand-file-name "+info" test-lisp-dir) nil t)
  (require 'info)
  (let* ((+info--progress nil)
         (+info-progress-file (make-temp-file "info-progress" nil ".eld")))
    (info "(elisp) Function Cells" "*info-test*")
    (unwind-protect
        (with-current-buffer "*info-test*"
          ;; Lisp examples get emacs-lisp-mode's colors.
          (goto-char (point-min))
          (re-search-forward "^ +(defun bar")
          (should (eq (get-text-property (+ (line-beginning-position) 11) 'font-lock-face) 'font-lock-keyword-face))
          ;; The header says how far, with a real percent sign.
          (should (string-match-p "· [0-9]+%% read (1 of [0-9]+ nodes)" header-line-format))
          ;; Opening the manual at Top again goes back where you were.
          (Info-goto-node "Symbol Components")
          (forward-line 6)
          (+info-moved-h)
          (let ((line (line-number-at-pos)))
            (setq +info--resumed nil)
            (Info-goto-node "Top")
            ;; The resume runs from a timer; other tests' timers can delay it.
            (with-timeout (2 nil)
              (while (not (and (equal Info-current-node "Symbol Components")
                               (= (line-number-at-pos) line)))
                (sit-for 0.02)))
            (should (equal Info-current-node "Symbol Components"))
            (should (= (line-number-at-pos) line))))
      (kill-buffer "*info-test*"))))

(ert-deftest format/c-ret-heading-gets-blank-lines ()
  ;; Doom's heading insertion, as +org--insert-item does it (stars by hand).
  (cl-letf (((symbol-function 'doom-insert-heading-stub)
             (lambda (direction)
               (let ((level (org-current-level)))
                 (pcase direction
                   ('below (goto-char (line-end-position)) (org-end-of-subtree)
                           (insert "\n" (make-string level ?*) " "))
                   ('above (org-back-to-heading) (insert (make-string level ?*) " ")
                           (save-excursion (insert "\n"))))))))
    (with-temp-buffer
      (let ((org-mode-hook nil)) (org-mode))
      (insert "* One\ntext\n\n* Two\n")
      (goto-char (point-min))
      (+format-org-heading-blank-a #'doom-insert-heading-stub 'below)
      (insert "New")
      (should (equal (buffer-string) "* One\ntext\n\n* New\n\n* Two\n"))
      (goto-char (point-max)) (forward-line -1)
      (+format-org-heading-blank-a #'doom-insert-heading-stub 'above)
      (insert "Above")
      (should (equal (buffer-string) "* One\ntext\n\n* New\n\n* Above\n\n* Two\n")))))

(ert-deftest format/org-tidies-tables-lists-cookies-blanks ()
  (let ((+format-org-style 'spacious))
  (with-temp-buffer
    (org-mode)
    (insert "* Tasks [/]   \n"
            "- [X] one\n- [ ] two\n\nSteps:\n"
            "1. a\n3. b\n7. c\n\n"
            "| x | longer |\n|-+-|\n| 1 | 2 |\n")
    (+format-org)
    (should (equal (buffer-string)
                   (concat "* Tasks [1/2]\n\n"
                           "- [X] one\n- [ ] two\n\nSteps:\n\n"
                           "1. a\n2. b\n3. c\n\n"
                           "| x | longer |\n|---+--------|\n| 1 |      2 |\n"))))))

(ert-deftest format/org-region-only ()
  (with-temp-buffer
    (org-mode)
    (insert "| a | bb |\n|-|\n\ntext   \n")
    (+format-org (point-min) 12)
    (should (string-prefix-p "| a | bb |\n|---+----|\n" (buffer-string)))
    ;; Outside the region: untouched.
    (should (string-suffix-p "text   \n" (buffer-string)))))

(ert-deftest format/org-canonical-round-trip ()
  (with-temp-buffer
    (org-mode)
    (insert "* H\n#+BEGIN_SRC sh\necho\n#+END_SRC\n")
    (should (equal (+format-org-canonical) "* H\n#+begin_src sh\necho\n#+end_src\n"))))

;;; +vocab

(load (expand-file-name "../lisp/+vocab" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(defconst test-vocab-results
  ;; The shape leo hands `leo--open-translation-buffer' (from a real lookup).
  '((("Verben"
      (((result . "to   hear  (sth.)   |heard, heard|")) ((result . "(etw. Akk. )  hören   |hörte, gehört|")))
      (((result . "to   listen")) ((result . "hören")))))
    (("Substantive"
      (((result . "hearing")) ((result . "das   Hören   kein Pl.")))))))

(ert-deftest vocab/org-fc-algorithms-built-without-the-obsolete-name ()
  (require 'eieio)
  (let ((ctor (+vocab--algo-constructor-a (lambda (&rest slots) slots))))
    (should (equal nil (funcall ctor nil)))   ; org-fc's (funcall CTOR ())
    (should (equal nil (funcall ctor)))
    (should (equal '(:a 1) (funcall ctor :a 1)))))

(ert-deftest vocab/translations-flatten-and-clean ()
  (let ((+vocab-max-translations 2))
    (should (equal (+vocab-translations test-vocab-results)
                   '("to hear (sth.) |heard, heard| — (etw. Akk. ) hören |hörte, gehört|  /Verben/"
                     "to listen — hören  /Verben/")))))

(ert-deftest vocab/record-creates-a-card-then-counts-lookups ()
  (let ((+vocab-file (make-temp-file "vocab" nil ".org")))
    (unwind-protect
        (progn
          (+vocab-record "hören" "en" (+vocab-translations test-vocab-results))
          (+vocab-record "hören" "en" (+vocab-translations test-vocab-results))
          (with-current-buffer (find-file-noselect +vocab-file)
            (revert-buffer t t)
            (goto-char (point-min))
            (should (= 1 (how-many "^\\* hören")))
            (should (search-forward "** Back\n- to hear (sth.)" nil t))
            (goto-char (point-min))
            (search-forward "* hören")
            (should (equal (org-entry-get nil "LEO_LOOKUPS") "2"))
            (should (equal (org-entry-get nil "LEO_LANG") "en"))
            (when (featurep 'org-fc)
              (should (equal (org-entry-get nil "FC_TYPE") "double"))
              (should (member "fc" (org-get-tags nil t))))
            (set-buffer-modified-p nil)
            (kill-buffer)))
      (delete-file +vocab-file))))

(ert-deftest usage/summary-ranks-and-describes ()
  (let ((+usage-file (make-temp-file "usage" nil ".eld"))
        (+usage--counts (make-hash-table :test #'eq)))
    (unwind-protect
        (progn
          (with-temp-file +usage-file
            (prin1 '((find-file ("SPC f f" . 3) ("M-x" . 1)) (magit-status ("M-x" . 9))) (current-buffer)))
          (let ((lines (split-string (+usage-summary) "\n")))
            (should (string-match-p "^ +9  magit-status  via M-x×9" (car lines)))
            (should (string-match-p "^ +4  find-file  via SPC f f×3, M-x×1" (cadr lines)))))
      (delete-file +usage-file))))

(ert-deftest usage/macros-are-not-counted ()
  (let ((+usage--counts (make-hash-table :test #'eq))
        (this-command 'forward-char) (real-this-command 'forward-char)
        (executing-kbd-macro "abc"))
    (+usage--record-h)
    (should (zerop (hash-table-count +usage--counts)))))

;;; +completion

(load (expand-file-name "../lisp/+completion" (file-name-directory (or load-file-name buffer-file-name))) nil t)

(ert-deftest completion/context-in-org ()
  (with-temp-buffer
    (org-mode)
    (insert "* Heading :wo")
    (should (eq (+completion-context) 'org-tag))
    (insert "\n#+TIT")
    (should (eq (+completion-context) 'org-keyword))
    (insert "\nSee [[id:ab")
    (should (eq (+completion-context) 'org-link))
    (insert "\nplain words hö")
    (should (eq (+completion-context) 'prose))
    (insert "\n#+begin_src emacs-lisp\n(mess")
    (save-excursion (insert "\n#+end_src\n"))
    (should (eq (+completion-context) 'org-src))))

(ert-deftest completion/context-in-code ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun f () \"a docstring wo")
    (should (eq (+completion-context) 'prose))
    (insert "\")\n(mess")
    (should (eq (+completion-context) 'code))))

(ert-deftest completion/prose-looks-up-what-was-typed ()
  ;; orderless asks the table with "": looking that up collected every
  ;; word of every Org buffer and froze Emacs for minutes.
  (let (asked)
    (cl-letf (((symbol-function '+completion--words)
               (lambda (input) (push input asked) (list "Word" "World"))))
      (with-temp-buffer
        (text-mode)
        (insert "Some text. W")
        (should-not (+completion-prose-capf))   ; one letter: nothing yet
        (insert "or")
        (let ((table (nth 2 (+completion-prose-capf))))
          (should (equal (all-completions "" table) '("Word" "World")))
          (should (equal (all-completions "Worl" table) '("World")))
          (insert "l")
          (all-completions "" table)
          (should (equal (reverse asked) '("Wor" "Worl"))))))))

(defvar cape-dabbrev-buffer-function)
(ert-deftest completion/prose-words-only ()
  ;; cape isn't in CI (Doom's packages aren't installed there).
  (skip-unless (require 'cape nil t))
  (cl-letf (((symbol-function 'cape--dabbrev-list)
             (lambda (_) (cons nil '("Work*" "WordMap" "Word" "API"))))
            ((symbol-function 'cape--dict-list)
             (lambda (_) (cons nil '("Word" "Wort" "Word's")))))
    (let ((cape-dabbrev-buffer-function #'ignore))
      (should (equal (+completion--words "Wo")
                     '("Word" "API" "Wort" "Word's"))))))

(defmacro test-usage--with-fresh (&rest body)
  `(let* ((+usage-file (make-temp-file "usage" nil ".eld"))
          (+usage-sequence-file (make-temp-file "useq" nil ".eld"))
          (+usage--counts (make-hash-table :test #'eq))
          (+usage--pairs (make-hash-table :test #'equal))
          (+usage--modes (make-hash-table :test #'equal))
          (+usage--last nil) (+usage--recent nil))
     (unwind-protect (progn ,@body)
       (delete-file +usage-file) (delete-file +usage-sequence-file))))

(defun test-usage--run (&rest cmds)
  "Record CMDS as if run in a row in `emacs-lisp-mode'."
  (with-temp-buffer
    (emacs-lisp-mode)
    (dolist (c cmds)
      (let ((this-command c) (real-this-command c) (executing-kbd-macro nil))
        (+usage--record-h)))))

(ert-deftest usage/anticipates-what-follows-the-last-command ()
  (test-usage--with-fresh
   ;; save-buffer is usually followed by dired; find-file is common here.
   (test-usage--run 'save-buffer 'dired 'save-buffer 'dired
                    'find-file 'find-file 'find-file 'save-buffer)
   (+usage--save-sequences)               ; and it survives a save
   (let ((rows (+usage-anticipations 'save-buffer 'emacs-lisp-mode)))
     (should (eq (car (car rows)) 'dired))
     (should (equal (cdr (assq 'dired rows)) '(8 2 2)))
     (should-not (assq 'save-buffer rows)))
   (should (equal (car +usage--recent) '(save-buffer . emacs-lisp-mode)))))

(ert-deftest perf/modeline-worktree-icon-substituted ()
  (should (equal (+perf-modeline-icon-a '("nf-cod-worktree" "⑆" "WT" face codicon))
                 '("nf-cod-repo_forked" "⑆" "WT" face codicon)))
  (should (equal (+perf-modeline-icon-a '("nf-dev-git_branch" "" "@" face))
                 '("nf-dev-git_branch" "" "@" face))))

(ert-deftest format/sentences-know-abbreviations-and-ordinals ()
  (should (equal (+format-sentences "Das ist z.B. gut. Am 3. Mai kam J. Doe!  Next one, e.g. this? Yes.")
                 '("Das ist z.B. gut." "Am 3. Mai kam J. Doe!" "Next one, e.g. this?" "Yes.")))
  (should (equal (+format-sentences "A quote: \"Done.\" Then *bold.* End")
                 '("A quote: \"Done.\"" "Then *bold.*" "End"))))

(ert-deftest format/sentence-lines-in-a-list-item ()
  (with-temp-buffer
    (org-mode)
    (insert "- One sentence here. Another one\n  wrapped. Third.\n")
    (goto-char 5)
    (+format/sentence-lines)
    (should (equal (buffer-string)
                   "- One sentence here.\n  Another one wrapped.\n  Third.\n"))))

(ert-deftest format/fill-then-unfill ()
  (with-temp-buffer
    (text-mode)
    (setq fill-column 20)
    (insert "one two three four five six seven eight")
    (goto-char 1)
    (let ((this-command '+format/fill-dwim) (last-command nil))
      (+format/fill-dwim))
    (should (string-match-p "\n" (buffer-string)))
    (let ((this-command '+format/fill-dwim) (last-command '+format/fill-dwim))
      (+format/fill-dwim))
    (should (equal (buffer-string) "one two three four five six seven eight"))))

(ert-deftest format/join-paragraphs ()
  (with-temp-buffer
    (text-mode)
    (insert "first part\nof it.\n\nsecond part.")
    (+format/join-paragraphs (point-min) (point-max))
    (should (equal (buffer-string) "first part of it. second part."))))

(ert-deftest format/split-paragraphs-applies-only-unchanged-words ()
  (dolist (case '(("One topic. Still it. Another topic now." . "One topic. Still it.\n\nAnother topic now.")
                  ("One topic. Still it. Another topic now." . "One topic. Still it.\n\nA different topic now.")))
    (with-temp-buffer
      (text-mode)
      (insert (car case))
      (goto-char 1)
      (cl-letf (((symbol-function 'familiar-request)
                 (lambda (_prompt &rest args) (funcall (plist-get args :callback) (cdr case) nil))))
        (+format/split-paragraphs))
      (should (equal (buffer-string)
                     (if (+format-same-words-p (car case) (cdr case))
                         "One topic. Still it.\n\nAnother topic now."
                       (car case)))))))

(ert-deftest usage/coach-names-bigger-steps-bound-here ()
  (with-temp-buffer
    (let ((map (make-sparse-keymap)))
      (define-key map "l" #'evil-forward-char)
      (define-key map "w" #'evil-forward-word-begin)
      (define-key map "s" #'evil-snipe-s)
      (use-local-map map)
      (let ((tip (substring-no-properties (+usage-coach-tip 'evil-forward-char 14))))
        (should (string-match-p "\\`l×14 → 14l counted · w word · s to 2 chars\\'" tip)))
      ;; Nothing bound: no tip rather than keys that don't work here.
      (use-local-map (make-sparse-keymap))
      (should-not (+usage-coach-tip 'vellumory-scroll-down 14)))))

(ert-deftest usage/coach-speaks-once-at-the-threshold-then-rests ()
  (test-usage--with-fresh
   (let ((+usage-coach t) (+usage-coach-after 3) (+usage--coached nil) (+usage--run 0) shown)
     (cl-letf (((symbol-function '+usage-coach-tip) (lambda (cmd n &rest _) (format "%s %d" cmd n)))
               ((symbol-function 'message) (lambda (_fmt s) (push s shown))))
       (apply #'test-usage--run (make-list 5 'next-line))
       (should (equal shown '("next-line 3")))
       (test-usage--run 'evil-undo 'next-line 'next-line 'next-line)
       (should (equal shown '("next-line 3")))))))

(ert-deftest perf/new-frames-collect-garbage-only-once-idle ()
  (let ((gc-cons-threshold 800000) (+perf--gc-restore nil) timers
        (gcmh-mode nil))
    (cl-letf (((symbol-function 'run-with-idle-timer)
               (lambda (_ _ f) (push f timers))))
      (+perf-frame-without-gc-a (lambda () (should (= gc-cons-threshold most-positive-fixnum))))
      ;; A second frame before idle doesn't take the raised value for normal.
      (+perf-frame-without-gc-a #'ignore)
      (should (= 1 (length timers)))
      (funcall (car timers))
      (should (= gc-cons-threshold 800000))
      (should-not +perf--gc-restore))))

(ert-deftest completion/minibuffer-resume-puts-the-input-back ()
  (let ((+minibuffer--ring nil) (+minibuffer--leaving nil) got)
    (defalias 'test-minibuffer--cmd (lambda () (interactive) (setq got (read-string "x: "))))
    (defalias 'test-minibuffer--other (lambda () (interactive) (read-string "y: ")))
    (cl-flet ((close (cmd text)
                (with-temp-buffer
                  (insert text)
                  (let ((current-minibuffer-command cmd)) (+minibuffer-remember-h)))))
      ;; Closing a minibuffer remembers its command and input.
      (close 'test-minibuffer--cmd "half a question")
      (should (equal (plist-get (car +minibuffer--ring) :input) "half a question"))
      ;; The resume itself isn't remembered as the thing to resume.
      (close '+minibuffer/resume "")
      (should (= (length +minibuffer--ring) 1))
      ;; Newest first, each once.
      (close 'test-minibuffer--other "b")
      (close 'test-minibuffer--other "c")
      (close 'test-minibuffer--other "b")
      (should (equal (mapcar (lambda (e) (plist-get e :input)) +minibuffer--ring)
                     '("b" "c" "half a question"))))
    ;; Reopened: the same command, its input back in place.  (Batch
    ;; read-string reads stdin: a stand-in runs the minibuffer setup.)
    (cl-letf (((symbol-function 'read-string)
               (lambda (&rest _)
                 (with-temp-buffer (insert "old")
                   (run-hooks 'minibuffer-setup-hook)
                   (buffer-string)))))
      (+minibuffer--open 2))
    (should (equal got "half a question"))
    ;; Vertico sessions go to vertico-repeat, with their session.
    (let (repeated)
      (cl-letf (((symbol-function 'vertico-repeat--run) (lambda (s) (setq repeated s))))
        (setq +minibuffer--ring '((:command find-file :input "~/x" :session (find-file "~/x"))))
        (+minibuffer/resume))
      (should (equal repeated '(find-file "~/x"))))))


(ert-deftest completion/inline-code-completes-elisp-names-commands-first ()
  ;; cape isn't in CI (Doom's packages aren't installed there).
  (skip-unless (require 'cape nil t))
  (cl-flet ((start-in (text)
              (with-temp-buffer
                (org-mode)
                (insert text)
                (+completion--inline-code-start))))
    ;; Typing inside ~code~ or =verbatim=, not closed yet.
    (should (= (start-in "use ~consult-li") 6))
    (should (= (start-in "use =find-fi") 6))
    (should (= (start-in "~(setq fill") 2))
    ;; Prose: closed, a lone tilde, an equation.
    (should-not (start-in "use ~foo~ and bar"))
    (should-not (start-in "takes ~ 5 min"))
    (should-not (start-in "x = 1 and y")))
  (with-temp-buffer
    (org-mode)
    (insert "run ~(save-some-buf")
    (should (eq (+completion-context) 'inline-code))
    (pcase-let ((`(,beg ,end ,table . ,props) (+completion-code-capf)))
      ;; The symbol only, not the paren.
      (should (equal (buffer-substring beg end) "save-some-buf"))
      (should (member "save-some-buffers" (all-completions "save-some-buf" table)))
      ;; Choosing one closes the code.
      (goto-char (point-max))
      (insert "fers")
      (funcall (plist-get props :exit-function) "save-some-buffers" 'finished)
      (should (equal (buffer-string) "run ~(save-some-buffers~"))))
  (should (equal (+completion--code-sort (list "fill-column" "car" "forward-word"))
                 '("forward-word" "car" "fill-column"))))

(ert-deftest format/org-blank-lines-by-convention ()
  "The spacious style ('+format-org-style' spacious)."
  (let ((+format-org-style 'spacious))
  (cl-flet ((fmt (text)
              (with-temp-buffer
                (org-mode)
                (insert text)
                (+format-org-blank-lines)
                (buffer-string))))
    ;; One blank line between headings and before a heading's text; the
    ;; heading's planning and drawer stay right under it.
    (should (equal (fmt "#+TITLE: x\n* A\nSCHEDULED: <2026-11-04 Wed>\n:PROPERTIES:\n:ID: 1\n:END:\ntext\n** B\n\n\n\n* C")
                   "#+title: x\n\n* A\nSCHEDULED: <2026-11-04 Wed>\n:PROPERTIES:\n:ID: 1\n:END:\n\ntext\n\n** B\n\n* C\n"))
    ;; Tables, lists and blocks set apart; text around them is not.
    (should (equal (fmt "* A\n\nintro\n- one\n- two\nafter\n| a |\nmore\nand more\n")
                   "* A\n\nintro\n\n- one\n- two\n\nafter\n\n| a |\n\nmore\nand more\n"))
    ;; Blank lines inside a block are its content; its delimiters lower case,
    ;; not what it contains.
    (should (equal (fmt "* A\n\n#+NAME: s\n#+BEGIN_SRC sh\necho\n\n\n#+TITLE: kept\n#+END_SRC\n\n\n\ntext\n")
                   "* A\n\n#+name: s\n#+begin_src sh\necho\n\n\n#+TITLE: kept\n#+end_src\n\ntext\n"))
    ;; Runs of blank lines between paragraphs: one (a whole run, however long).
    (should (equal (fmt "a\n\n\n\nb\n") "a\n\nb\n"))
    ;; A list item's own paragraphs aren't top-level: left alone.
    (should (equal (fmt "* A\n\n- item\n  more of it\n- next\n")
                   "* A\n\n- item\n  more of it\n- next\n")))
  ;; In a region, the end isn't the buffer's: no newline forced there.
  (with-temp-buffer
    (org-mode)
    (insert "* A\ntext\n* B\nrest")
    (save-restriction
      (narrow-to-region 1 10)
      (+format-org-blank-lines))
    (should (equal (buffer-string) "* A\n\ntext\n* B\nrest")))))

(load (expand-file-name "+org-lint" test-lisp-dir) nil t)

(ert-deftest org-lint/style-rules-find-what-they-say ()
  (require 'org-lint)
  (cl-flet ((lint (rule text)
              (with-temp-buffer
                (org-mode)
                (insert text)
                (goto-char (point-min))
                (mapcar #'cadr (funcall rule (org-element-parse-buffer))))))
    ;; Code in =verbatim=; keys and file names stay verbatim.
    (should (equal (lint #'+org-lint-verbatim-code
                         "Use =forward-word= or =(setq x 1)=, keys =C-c C-c= =SPC c f=, file =README.org=, =fill-column=.\n")
                   '("=forward-word= is code: Org writes code as ~forward-word~"
                     "=(setq x 1)= is code: Org writes code as ~(setq x 1)~"
                     "=fill-column= is code: Org writes code as ~fill-column~")))
    (should (equal (lint #'+org-lint-empty-heading "* TODO\n* Fine\n") '("Heading without a title")))
    (should (equal (lint #'+org-lint-heading-increment "* A\n*** C\n** B\n")
                   '("Heading level 3 under level 1: skips a level")))
    (should (equal (lint #'+org-lint-duplicate-sibling "* A\n** X\n** X\n* B\n** X\n")
                   '("Same heading as a sibling above: X")))
    (should (equal (lint #'+org-lint-heading-punctuation "* Done.\n* Why?\n* Tasks: [1/2]\n* More ...\n")
                   '("Heading ends in \".\"" "Heading ends in \":\"")))
    (should (equal (lint #'+org-lint-blank-lines "a\n\n\nb\n#+begin_src sh\n1\n\n\n2\n#+end_src\n")
                   '("More than one blank line")))
    (should (equal (lint #'+org-lint-trailing-whitespace "a \nb\n") '("Trailing whitespace")))
    (let ((+format-org-style 'spacious))
      (should (equal (lint #'+org-lint-missing-blank-line "* A\ntext\n\n* B\n")
                     '("No blank line before this (SPC c f adds it)"))))
    (let ((+format-org-style 'doom))
      (should-not (lint #'+org-lint-missing-blank-line "* A\ntext\n\n* B\n"))
      (should (equal (lint #'+org-lint-missing-blank-line "* A\n\ntext\n* B\n")
                     '("Blank line before this: Doom Docs have none here (SPC c f takes it out)"
                       "No blank line before this (SPC c f adds it)"))))
    (should (equal (lint #'+org-lint-keyword-case "#+TITLE: x\n#+begin_src sh\n#+TITLE: in code\n#+end_src\n")
                   '("#+TITLE:: Org writes it lower case")))
    (should (equal (lint #'+org-lint-list-bullets "- a\n+ b\n\n1. x\n2) y\n")
                   '("Bullet + in a list of -"))))
  ;; Registered with org-lint, in the style category.
  (should (seq-find (lambda (c) (eq (org-lint-checker-name c) '+org-lint-list-bullets))
                    org-lint--checkers)))

(ert-deftest org-lint/over-budget-waits-for-save ()
  "A lint over budget isn't redone while the buffer is modified: the last
findings stand, following the text; once saved it runs again."
  (require 'org-lint)
  (with-temp-buffer
    (org-mode)
    (insert "* A\n\n\n\ntext\n")
    (let ((+org-lint-budget 0) (runs 0))
      (cl-letf* ((orig (symbol-function '+org-lint-findings))
                 ((symbol-function '+org-lint-findings)
                  (lambda () (cl-incf runs) (funcall orig))))
        (+org-lint-current)                 ; first run: no cost known yet
        (should (= runs 1))
        (let ((pos (marker-position (car (car +org-lint--last)))))
          (goto-char (point-min)) (insert "#+title: x\n")
          (+org-lint-current)               ; modified, over budget: kept
          (should (= runs 1))
          (should (= (marker-position (car (car +org-lint--last))) (+ pos 11))))
        (set-buffer-modified-p nil)         ; as if saved
        (+org-lint-current)
        (should (= runs 2))
        ;; A key pressed meanwhile: abandoned, the findings stay.
        (let ((before +org-lint--last))
          ;; while-no-input's value when interrupted
          (cl-letf (((symbol-function '+org-lint-findings) (lambda () t)))
            (should (eq (+org-lint-current) before))))))))

(ert-deftest org-lint/markup-headings-languages-links ()
  (require 'org-lint)
  (cl-flet ((lint (rule text)
              (with-temp-buffer
                (org-mode)
                (insert text)
                (mapcar #'cadr (funcall rule (org-element-parse-buffer))))))
    (should (equal (lint #'+org-lint-mixed-markup "Run ~make~ and ~make~, then =make=; =other= stays.\n")
                   '("make is =make= here but ~make~ 2× elsewhere: pick one (~code~ for code, =verbatim= for literal text)")))
    (should (equal (lint #'+org-lint-emphasis-heading "*Setup*\n\nText with *bold* in it.\n\n- *item*\n")
                   '("Emphasis as a heading (MD036): make it a heading")))
    (should (equal (lint #'+org-lint-link-text "See [[https://a.b][here]] and [[https://c.d][the manual]].\n")
                   '("Link text \"here\" (MD059): say where it leads")))))

(ert-deftest org-lint/many-of-a-kind-shown-once-as-you-write ()
  (let ((+format-org-style 'spacious))   ; the text is laid out that way
  (with-temp-buffer
    (org-mode)
    (insert "* A\n\none \n\n* B\n\ntwo \n\n* C\n\nthree \n\n* D\n\nfour \n\n#+begin_src\n#+end_src\n")
    (let ((found (+org-lint-findings)))
      ;; Style: one finding with a count; Org's own checks (here: a src
      ;; block without a language) as warnings.
      (should (equal (seq-filter (lambda (f) (eq (nth 1 f) 'info)) found)
                     '((9 info "Trailing whitespace, and 3 more like it (M-x org-lint lists them)"))))
      (should (seq-find (lambda (f) (eq (nth 1 f) 'warning)) found))))))


(ert-deftest completion/tex-names-complete-to-unicode-shown-in-the-popup ()
  ;; cape isn't in CI (Doom's packages aren't installed there).
  (skip-unless (require 'cape nil t))
  (cl-flet ((capf-in (mode text)
              (with-temp-buffer
                (funcall mode)
                (insert text)
                (+completion-tex-capf))))
    (pcase-let ((`(,beg ,end ,table . ,props) (capf-in #'org-mode "the angle \\omeg")))
      (should (= (- end beg) 5))           ; \\omeg
      (should (member "\\omega" (all-completions "\\omeg" table)))
      ;; The character itself shows beside the name.
      (should (string-match-p "ω" (funcall (plist-get props :annotation-function) "\\omega"))))
    ;; Where \omega means \omega: Org math, LaTeX; and _/^ aren't triggers.
    (should-not (capf-in #'org-mode "math \\(\\omeg"))
    (should-not (capf-in #'latex-mode "\\omeg"))
    (should-not (capf-in #'org-mode "an _underlin"))))

(ert-deftest completion/unicode-picker-shows-the-character-first ()
  (let ((cands (+unicode--candidates)))
    (should (member "ω  GREEK SMALL LETTER OMEGA  U+03C9" cands))
    ;; Combining marks get a base to sit on.
    (should (member "◌́  COMBINING ACUTE ACCENT  U+0301" cands))
    (should (= (+unicode--char "ω  GREEK SMALL LETTER OMEGA  U+03C9") ?ω))
    (with-temp-buffer
      (+unicode/insert ?ω 3)
      (should (equal (buffer-string) "ωωω")))))

(load (expand-file-name "+org-slash" test-lisp-dir) nil t)

(ert-deftest org-slash/commands-come-before-words ()
  "Whichever hook ran first: corfu takes the first source that answers."
  (with-temp-buffer
    (add-hook 'completion-at-point-functions #'+completion-prose-roam-capf 19 t)
    (let ((org-mode-hook (list (car (seq-filter (lambda (f) (string-match-p "slash" (format "%s" f)))
                                                org-mode-hook)))))
      (run-hooks 'org-mode-hook))
    (should (memq '+completion-prose-roam-capf
                  (memq '+org-slash-capf completion-at-point-functions)))))

(ert-deftest org-slash/commands-complete-and-become-org ()
  (cl-flet ((run (text cand)
              (with-temp-buffer
                (org-mode)
                (insert text)
                (pcase-let ((`(,beg ,end ,table . ,props) (+org-slash-capf)))
                  (should (member cand (all-completions (buffer-substring beg end) table)))
                  (delete-region beg end)
                  (insert cand)
                  (funcall (plist-get props :exit-function) cand 'finished))
                (buffer-string))))
    (should (equal (run "* A\n/ta" "/table") "* A\n|   |   |   |\n|---+---+---|\n|   |   |   |\n"))
    ;; COLUMNSxROWS, as org-table-create asks.
    (should (equal (run "/table2x1" "/table2x1") "|   |   |\n"))
    (should (equal (run "notes /che" "/check") "notes - [ ] "))
    (should (string-match-p "\\`#\\+begin_quote\n" (run "/qu" "/quote")))
    (should (equal (run "* A\n** B\n/to" "/todo") "* A\n** B\n*** TODO ")))
  ;; Not inside words, paths, code or src blocks.
  (with-temp-buffer
    (org-mode)
    (insert "and/or")
    (should-not (+org-slash-capf))
    (erase-buffer)
    (insert "~/ta")
    (should-not (+org-slash-capf))
    (erase-buffer)
    (insert "#+begin_src sh\n/ta\n#+end_src")
    (goto-char (point-min))
    (forward-line 1)
    (end-of-line)
    (should-not (+org-slash-capf))))

(load (expand-file-name "+org-cheatsheet" test-lisp-dir) nil t)

(ert-deftest org-cheatsheet/every-example-is-org-and-names-a-real-node ()
  (require 'info)
  (let ((nodes (ignore-errors (mapcar #'car (Info-toc-nodes "org")))))
    (dolist (e +org-cheatsheet)
      ;; The manual node exists (when the manual is installed here).
      (when nodes (should (member (nth 2 e) nodes)))
      ;; Each example parses as Org without errors.
      (with-temp-buffer
        (org-mode)
        (insert (nth 1 e))
        (should (org-element-parse-buffer)))))
  ;; Picking shows it; i puts it where you were.
  (with-temp-buffer
    (set-window-buffer (selected-window) (current-buffer))
    (insert "x ")
    (cl-letf (((symbol-function 'pop-to-buffer) #'set-buffer)
              ((symbol-function 'quit-window) #'ignore))
      (+org/cheatsheet "Horizontal rule")
      (with-current-buffer "*Org by example*"
        (should (string-match-p "\\`-----\n\n# Manual: (org) Horizontal Rules" (buffer-string)))
        (+org-cheatsheet-insert))
      (should (equal (buffer-string) "x -----")))
    (kill-buffer "*Org by example*")))



(require 'transient)
(load (expand-file-name "+nix" test-lisp-dir) nil t)

(ert-deftest nix/develop-env-from-print-dev-env ()
  (let* ((process-environment (cons "PATH=/usr/bin" process-environment))
         (pairs (+nix-develop--pairs
                 "{\"variables\": {
                    \"PATH\": {\"type\": \"exported\", \"value\": \"/nix/store/x-zig/bin\"},
                    \"CC\": {\"type\": \"exported\", \"value\": \"gcc\"},
                    \"HOME\": {\"type\": \"exported\", \"value\": \"/homeless-shelter\"},
                    \"TMPDIR\": {\"type\": \"exported\", \"value\": \"/build\"},
                    \"buildInputs\": {\"type\": \"var\", \"value\": \"a b\"},
                    \"phases\": {\"type\": \"array\", \"value\": [\"x\"]}}}")))
    ;; Exported only; the sandbox's HOME/TMPDIR left out; its PATH in front.
    (should (equal (sort (mapcar #'car pairs) #'string<) '("CC" "PATH")))
    (should (equal (cdr (assoc "PATH" pairs)) "/nix/store/x-zig/bin:/usr/bin")))
  ;; A buffer without .envrc in a project whose dev shell is loaded gets it;
  ;; others go to envrc as before.
  (let* ((root (file-name-as-directory (make-temp-file "flake" t)))
         (+nix-develop--envs (make-hash-table :test #'equal))
         applied original)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "flake.nix" root) (insert "{}"))
          (puthash root '(("CC" . "gcc")) +nix-develop--envs)
          (cl-letf (((symbol-function 'envrc--find-env-dir) #'ignore)
                    ((symbol-function 'envrc--apply) (lambda (_buf env) (setq applied env))))
            (let ((default-directory root))
              (+nix-develop--envrc-a (lambda () (setq original t))))
            (should (equal applied '(("CC" . "gcc"))))
            (should-not original)
            (let ((default-directory temporary-file-directory))
              (+nix-develop--envrc-a (lambda () (setq original t))))
            (should original)))
      (delete-directory root t))))

(load (expand-file-name "+zoxide" test-lisp-dir) nil t)

(ert-deftest zoxide/ranking-in-emacs-and-visits-feed-it ()
  (let ((+zoxide-program "zoxide") (+zoxide--last-added nil) (noninteractive nil) started)
    (cl-letf (((symbol-function 'process-lines)
               (lambda (&rest _) '(" 274.0 /home/u/dotfiles" "   6.2 /home/u/dev/minaret")))
              ((symbol-function 'start-process)
               (lambda (&rest args) (push (last args) started))))
      ;; Best first, abbreviated, score shown.
      (let ((process-environment (cons "HOME=/home/u" process-environment)))
        (should (equal (mapcar #'cdr (+zoxide--candidates)) '("/home/u/dotfiles" "/home/u/dev/minaret"))))
      ;; Visits are added once each; remote ones not.
      (let ((default-directory "/tmp/"))
        (+zoxide-add-h) (+zoxide-add-h))
      (should (equal started '(("/tmp/"))))
      (let ((default-directory "/ssh:host:/srv/"))
        (+zoxide-add-h))
      (should (= (length started) 1))
      ;; Picking a directory opens find-file there.
      (let (dir)
        (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) (car (car (+zoxide--candidates)))))
                  ((symbol-function 'call-interactively) (lambda (&rest _) (setq dir default-directory))))
          (+zoxide/find))
        (should (equal dir "/home/u/dotfiles/"))))))

(ert-deftest usage/time-per-kind-and-cancellations ()
  (let* ((+usage-events-file (make-temp-file "usage-events" nil ".eld"))
         (+usage--time (make-hash-table :test #'equal))
         (+usage--cancelled (make-hash-table :test #'equal))
         (+usage--last-time nil) (+usage--last-kind nil)
         (clock 1000.0))
    (unwind-protect
        (cl-letf (((symbol-function 'float-time) (lambda (&rest _) clock)))
          (with-temp-buffer
            (org-mode)
            (let ((this-command 'next-line))
              (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () [?j])))
                (+usage--events-h)          ; starts the clock in org-mode
                (setq clock 1030.0)
                (+usage--events-h)          ; 30 s in org-mode
                (setq clock 2000.0)
                (+usage--events-h))))       ; 970 s: away, not counted
          (should (equal (gethash "org-mode" +usage--time) 30.0))
          ;; C-g after SPC f: that prefix abandoned.
          (let ((this-command 'keyboard-quit))
            (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () (kbd "SPC f C-g"))))
              (+usage--events-h)))
          (should (= (gethash '(prefix . "SPC f") +usage--cancelled) 1))
          ;; A prompt left with C-g: its command cancelled.
          (let ((this-command 'abort-minibuffers) (current-minibuffer-command 'find-file))
            (+usage--minibuffer-exit-h))
          (should (= (gethash '(minibuffer . "find-file") +usage--cancelled) 1))
          ;; Saved and merged across saves.
          (+usage-save-events)
          (puthash "org-mode" 10.0 +usage--time)
          (+usage-save-events)
          (should (equal (alist-get "org-mode" (plist-get (+usage--events-read) :time) nil nil #'equal) 40.0)))
      (delete-file +usage-events-file))))

(defvar vertico-sort-function nil)
(defvar vertico-sort-override-function nil)


(load (expand-file-name "+tailscale" test-lisp-dir) nil t)

(ert-deftest tailscale/peers-online-first-with-how-they-are-reached ()
  (cl-letf (((symbol-function '+tailscale--json)
             (lambda (&rest _)
               '(:Peer (:a (:HostName "zeta" :TailscaleIPs ("100.1.1.1") :OS "linux" :Online t
                            :CurAddr "65.1.1.1:41641" :ExitNodeOption t :ExitNode t)
                        :b (:HostName "alpha" :TailscaleIPs ("100.2.2.2") :OS "iOS" :Online nil
                            :LastSeen "2020-01-01T00:00:00Z")
                        :c (:HostName "mid" :TailscaleIPs ("100.3.3.3") :OS "linux" :Online t
                            :CurAddr "" :Relay "fra"))))))
    (let ((rows (mapcar (lambda (r) (append (cadr r) nil)) (+tailscale--rows))))
      ;; Online first, then by name; offline ones say when they were seen.
      (should (equal (mapcar #'car rows) '("mid" "zeta" "alpha")))
      (should (equal (nth 4 (nth 0 rows)) "relay fra"))
      (should (equal (nth 4 (nth 1 rows)) "direct 65.1.1.1:41641"))
      (should (equal (nth 5 (nth 1 rows)) "← in use"))
      (should (string-match-p "days ago" (nth 3 (nth 2 rows)))))))

(load (expand-file-name "+prose" test-lisp-dir) nil t)

(ert-deftest prose/review-is-the-well-formed-report ()
  ;; SPC P v: well-formed's report (its own tests are in lisp/well-formed/test).
  (require 'well-formed-report)
  (should (eq (indirect-function '+prose/review) (indirect-function 'well-formed-report)))
  (with-temp-buffer
    (text-mode)
    (insert "Short one.  " (mapconcat #'identity (make-list 35 "word") " ") ".  It is a apple.")
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (+prose/review))
    (with-current-buffer "*well-formed report*"
      (should (string-match-p "long-sentence +1" (buffer-string)))
      (should (string-match-p "article +1" (buffer-string)))
      (should (string-match-p "Flesch reading ease" (buffer-string))))
    (kill-buffer "*well-formed report*")))

(ert-deftest prose/improve-shows-the-change-and-applies-it ()
  (with-temp-buffer
    (text-mode)
    ;; One space after a sentence, as this config sets it.
    (setq-local sentence-end-double-space nil)
    (insert "First one. This are a sentense with errors. Last one.")
    (goto-char 15)
    (let (asked)
      (cl-letf (((symbol-function 'familiar-request)
                 (lambda (prompt &rest args)
                   (setq asked prompt)
                   (funcall (plist-get args :callback) "This is a sentence with errors." nil)))
                ((symbol-function 'display-buffer) #'ignore))
        (+prose/improve "fix grammar and spelling only"))
      ;; The sentence at point only, with the goal.
      (should (string-match-p "Goal: fix grammar.*\n\nText:\nThis are a sentense with errors\\.\\'" asked))
      (with-current-buffer "*prose improve*"
        (should (string-match-p "Before\nThis are a sentense with errors\\.\n\nAfter\nThis is a sentence with errors\\." (buffer-string)))
        ;; Changed words marked.
        (should (seq-some (lambda (o) (overlay-get o 'face)) (overlays-in (point-min) (point-max))))
        (+prose-improve-apply)))
    (should (equal (buffer-string) "First one. This is a sentence with errors. Last one."))))

(load (expand-file-name "+pide" test-lisp-dir) nil t)

(ert-deftest pide/outline-follows-point-and-caches-the-index ()
  (with-temp-buffer
    (emacs-lisp-mode)
    (insert "(defun alpha () 1)\n\n(defun beta () 2)\n\n(defvar gamma 3)\n")
    (goto-char (point-min))
    (search-forward "beta")
    (let ((+pide--index-cache nil) (calls 0))
      (cl-letf* ((real (symbol-function 'imenu--make-index-alist))
                 ((symbol-function 'imenu--make-index-alist)
                  (lambda (&rest a) (cl-incf calls) (apply real a))))
        (+pide--outline-refresh (current-buffer))
        (+pide--outline-refresh (current-buffer))
        ;; Built once while the text is the same.
        (should (= calls 1))
        (with-current-buffer "*pide outline*"
          (should (string-match-p "alpha" (buffer-string)))
          (should (string-match-p "gamma" (buffer-string)))
          ;; The entry point is in is highlighted.
          (goto-char (point-min))
          (search-forward "beta")
          (should (eq (get-text-property (1- (point)) 'face) 'highlight)))
        (goto-char (point-max))
        (insert "(defun delta () 4)\n")
        (+pide--outline-refresh (current-buffer))
        (should (= calls 2))
        (with-current-buffer "*pide outline*"
          (should (string-match-p "delta" (buffer-string))))))
    (kill-buffer "*pide outline*")))
(ert-deftest completion/minibuffer-cycles-like-popup-other ()
  (let ((+minibuffer--ring (list '(:command a :input "1") '(:command b :input "2")))
        (+minibuffer--leaving nil))
    (defalias 'test-minibuffer--cmd (lambda () (interactive)))
    (with-temp-buffer
      ;; A new minibuffer: remembered first, so C-' goes to the one before.
      (insert "typed")
      (let ((current-minibuffer-command 'test-minibuffer--cmd))
        (should (= (+minibuffer--swap-index 1) 1))
        (should (equal (plist-get (car +minibuffer--ring) :input) "typed"))
        (should-not (+minibuffer--swap-index -1))
        ;; Reopened from position 1: edits kept there, neighbours either side.
        (setq +minibuffer--index 1)
        (erase-buffer) (insert "edited")
        (should (= (+minibuffer--swap-index 1) 2))
        (should (equal (plist-get (nth 1 +minibuffer--ring) :input) "edited"))
        (should (= (+minibuffer--swap-index -1) 0))
        (setq +minibuffer--index 2)
        (should-not (+minibuffer--swap-index 1))))))

(ert-deftest perf/m-x-for-buffer-finds-bound-and-remapped-commands ()
  (let* ((map (make-sparse-keymap))
         (prefix (make-sparse-keymap)))
    (define-key map "a" #'forward-word)
    (define-key prefix "b" #'backward-word)
    (define-key map "c" prefix)
    (define-key map [remap kill-line] #'kill-whole-line)
    (define-key map "m" '(menu-item "x" upcase-word))
    (with-temp-buffer
      (use-local-map map)
      (let ((pred (+perf-command-for-buffer-a)) (buf (current-buffer)))
        (dolist (cmd '(forward-word backward-word kill-whole-line kill-line upcase-word))
          (should (funcall pred cmd buf)))
        (should-not (funcall pred 'downcase-region buf))))))

(ert-deftest persist/new-buffers-are-real ()
  ;; Doom's buffer cycling skipped them: *...* and no file read as unreal.
  (with-temp-buffer
    (rename-buffer "*new*<3>" t)
    (should (+persist-new-buffer-real-p (current-buffer))))
  (with-temp-buffer
    (rename-buffer "*Messages-like*" t)
    (should-not (+persist-new-buffer-real-p (current-buffer)))))

(ert-deftest gh-browse-parse-and-resolve ()
  "Targets parse as GitHub does; links in a file resolve within its repository."
  (load (expand-file-name "+gh-browse" test-lisp-dir) nil t)
  (let ((p (+gh-browse--parse "https://github.com/o/r/tree/v2/docs/#x")))
    (should (equal (list (+gh-place-owner p) (+gh-place-repo p) (+gh-place-ref p) (+gh-place-path p))
                   '("o" "r" "v2" "docs"))))
  (let ((p (+gh-browse--parse "o/r@dev:src/a.el")))
    (should (equal (list (+gh-place-ref p) (+gh-place-path p)) '("dev" "src/a.el"))))
  (should-not (+gh-browse--parse "../README.md" t))
  (let ((here (+gh-place-make :owner "o" :repo "r" :ref "main" :path "docs/guide.md")))
    (should (equal (+gh-place-path (+gh-browse--resolve here "../README.md")) "README.md"))
    (should (equal (+gh-place-path (+gh-browse--resolve here "img/x.png#y")) "docs/img/x.png"))
    (should (equal (+gh-place-path (+gh-browse--resolve here "/LICENSE")) "LICENSE"))
    (should (equal (+gh-place-repo (+gh-browse--resolve here "https://github.com/a/b")) "b"))
    (should (equal (+gh-browse--resolve here "https://github.com/a/b/issues/3") "https://github.com/a/b/issues/3"))
    (should-not (+gh-browse--resolve here "#top"))))

(defmacro test-merge--with-file (text &rest body)
  "Visit a temp file holding TEXT; BODY in its buffer, then clean up."
  (declare (indent 1))
  `(let* ((file (make-temp-file "merge-test" nil ".txt" ,text))
          (buf (find-file-noselect file)))
     (unwind-protect (with-current-buffer buf ,@body)
       (with-current-buffer buf (set-buffer-modified-p nil))
       (kill-buffer buf) (delete-file file))))

(defun test-merge--disk-write (file text)
  "Another program writes FILE (later modtime, so Emacs notices)."
  (let ((coding-system-for-write 'utf-8-unix)) (write-region text nil file nil 'silent))
  (set-file-times file (time-add nil 5)))

(ert-deftest merge/clean-three-way-keeps-both-sides ()
  "Your unsaved edit and the disk's change in other places both survive."
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (test-merge--with-file "one\ntwo\nthree\nfour\nfive\n"
    (goto-char (point-min)) (insert "MINE ")
    (test-merge--disk-write file "one\ntwo\nthree\nfour\nfive THEIRS\n")
    (should (+merge--stale-p))
    (should (+merge/disk-into-buffer t))
    (should (equal (buffer-string) "MINE one\ntwo\nthree\nfour\nfive THEIRS\n"))
    (should (buffer-modified-p))
    (should-not (+merge--stale-p))
    ;; Saving no longer asks; the ancestor is now what got saved.
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "asked"))))
      (save-buffer))
    (should (equal (+merge--disk-text file) (buffer-string)))
    (should (equal +merge--ancestor (buffer-string)))))

(ert-deftest merge/save-of-stale-buffer-merges-first ()
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (test-merge--with-file "a\nb\nc\nd\n"
    (goto-char (point-max)) (insert "e\n")
    (test-merge--disk-write file "A\nb\nc\nd\n")
    (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "asked"))))
      (save-buffer))
    (should (equal (+merge--disk-text file) "A\nb\nc\nd\ne\n"))))

(ert-deftest merge/first-edit-of-stale-buffer-doesnt-ask ()
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (test-merge--with-file "a\nb\nc\nd\n"
    (test-merge--disk-write file "a\nb\nc\nD\n")
    (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) (error "asked")))
              ((symbol-function 'run-at-time) (lambda (_ _ fn) (funcall fn))))
      (+merge-supersession-a #'ignore file)
      (goto-char (point-min)) (insert "X")
      (+merge/disk-into-buffer t))
    (should (equal (buffer-string) "Xa\nb\nc\nD\n"))))

(ert-deftest merge/overlap-goes-to-ediff ()
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (test-merge--with-file "a\nb\n"
    (goto-char (point-min)) (delete-char 1) (insert "MINE")
    (test-merge--disk-write file "THEIRS\nb\n")
    (let (called)
      (cl-letf (((symbol-function '+merge--ediff) (lambda (m th anc) (setq called (list m th anc)))))
        (should-not (+merge/disk-into-buffer t)))
      (should (equal called '("MINE\nb\n" "THEIRS\nb\n" "a\nb\n"))))))

(ert-deftest merge/edit-file-goes-through-the-buffer ()
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (test-merge--with-file "a\nb\n"
    (should (eq (+merge-edit-file file (lambda () (insert "agent\n"))) 'saved))
    (should (equal (+merge--disk-text file) "agent\na\nb\n"))
    (goto-char (point-max)) (insert "user\n")
    (should (eq (+merge-edit-file file (lambda () (goto-char (point-max)) (insert "agent2\n"))) 'in-buffer))
    (should (equal (buffer-string) "agent\na\nb\nuser\nagent2\n"))
    (should (equal (+merge--disk-text file) "agent\na\nb\n"))))

(ert-deftest merge/shown-buffer-follows-the-disk ()
  "Unedited and shown: the disk's text comes in, point stays.  Edited: untouched."
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (test-merge--with-file "a\nb\nc\n"
    (set-window-buffer (selected-window) (current-buffer))
    (goto-char (point-min)) (forward-line 2)
    (test-merge--disk-write file "a\nNEW\nb\nc\n")
    (+merge-watch-h)
    (should (equal (buffer-string) "a\nNEW\nb\nc\n"))
    (should (looking-at "c"))
    (should-not (buffer-modified-p))
    (should-not (+merge--stale-p))
    (insert "MINE ")
    (test-merge--disk-write file "a\nb\n")
    (+merge-watch-h)
    (should (equal (buffer-string) "a\nNEW\nb\nMINE c\n"))))

(ert-deftest suggest/no-space-when-the-suggestion-finishes-the-word ()
  ;; inbox 2026-12-24: "Fors" took " eeable future" and read "Fors eeable".
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (let ((+suggest-word-p-function
         (lambda (w) (member (downcase w) '("use" "to" "start" "in" "interesting" "the" "a")))))
    (cl-flet ((shown (before suggestion)
                (with-temp-buffer
                  (text-mode)
                  (insert before)
                  (car (car (+suggest-prose-space-a (list (list suggestion))))))))
      (should (equal (shown "future. Fors" "eeable future, since") "eeable future, since"))
      (should (equal (shown "auto comp" "letion works") "letion works"))
      (should (equal (shown "that is in" "teresting") "teresting")) ; "in" is a word, so is the whole
      (should (equal (shown "I want to" "start now") " start now"))
      (should (equal (shown "we use" "minuet for it") " minuet for it")) ; unknown word, not a rest
      (should (equal (shown "Done." "The next") " The next"))
      (should (equal (shown "open (" "the door") "the door"))))
  ;; No dictionary: a space, as it always was.
  (with-temp-buffer
    (text-mode)
    (insert "Fors")
    (should (equal (car (car (+suggest-prose-space-a (list (list "eeable"))))) " eeable"))))

(ert-deftest org-capture/ibuffer-shows-captures-in-a-group-on-top ()
  (require 'ibuf-ext)
  (with-temp-buffer
    (insert-file-contents (expand-file-name "+org-power.el" test-lisp-dir))
    (goto-char (point-min)) (search-forward "(defconst +org-capture-ibuffer-group") (beginning-of-line)
    (eval (read (current-buffer)) t) (eval (read (current-buffer)) t))
  (let ((ibuffer-filter-groups '(("vault" (name . "x")) ("Capture" (name . "stale"))))
        (updated 0))
    (cl-letf (((symbol-function 'ibuffer-update) (lambda (&rest _) (setq updated (1+ updated)))))
      (+org-capture-ibuffer-group-h))
    (should (= updated 1))
    (should (equal (mapcar #'car ibuffer-filter-groups) '("Capture" "vault")))
    (let ((qualifier (cadr (car ibuffer-filter-groups))))
      (dolist (name '("CAPTURE-inbox.org" "CAPTURE-2-inbox.org" "*capture → vault*"))
        (with-current-buffer (get-buffer-create name)
          (unwind-protect (should (ibuffer-included-in-filter-p (current-buffer) qualifier))
            (kill-buffer))))
      (with-temp-buffer (should-not (ibuffer-included-in-filter-p (current-buffer) qualifier))))))

(ert-deftest org-power/the-time-below-a-heading ()
  "Below planning and drawers, once; renewed only when asked; point stays."
  (defvar org-capture-templates)
  (unless (boundp 'org-capture-templates) (setq org-capture-templates nil))
  (load (expand-file-name "+org-power" test-lisp-dir) nil t)
  (require 'org)
  (let ((inhibit-message t) (now "\\[[0-9-]+ [^]]+ [0-9:]+\\]"))
    (with-temp-buffer
      (delay-mode-hooks (org-mode))
      (insert "* TODO Last")
      (+org/stamp-heading)
      (should (eq (point) 12))
      (should (string-match-p (concat "\\`\\* TODO Last\n" now "\n\\'") (buffer-string)))
      (erase-buffer)
      (insert "* A\nDEADLINE: <2026-12-31 Do>\n:PROPERTIES:\n:ID: x\n:END:\nText\n* B\n[2020-01-01 Mi 10:00]\n")
      (goto-char (point-min)) (search-forward "Text")
      (+org/stamp-heading)
      (should (looking-back "Text" (point-min)))
      (should (string-match-p (concat ":END:\n" now "\nText\n\\* B") (buffer-string)))
      (goto-char (point-max))
      (+org/stamp-heading)
      (should (string-suffix-p "* B\n[2020-01-01 Mi 10:00]\n" (buffer-string)))
      (+org/stamp-heading t)
      (should-not (string-search "2020-01-01" (buffer-string)))
      (erase-buffer)
      (insert "No heading")
      (should-error (+org/stamp-heading) :type 'user-error))))

(ert-deftest org-power/the-capture-menu-is-coloured ()
  "Keys, groups, remarks and rules stand out; the text is Org's."
  (defvar org-capture-templates)
  (unless (boundp 'org-capture-templates) (setq org-capture-templates nil))
  (load (expand-file-name "+org-power" test-lisp-dir) nil t)
  (should-not (assoc "q" +org-capture-templates)) ; q aborts
  (with-current-buffer (get-buffer-create "*Org Select*")
    (unwind-protect
        (let ((text "Select a capture template\n=====\n\n[t]     TODO\n[l]     Link (the URL)\n[p]...  Projects...\n-----\n[q]     Abort\n"))
          (insert text)
          (+org-select-colour)
          (should (equal (substring-no-properties (buffer-string)) text))
          (cl-flet ((face (what) (goto-char (point-min)) (search-forward what)
                      (get-text-property (match-beginning 0) 'face)))
            (should (face "Select"))
            (should (equal (face "t]") '(:inherit font-lock-constant-face :weight bold)))
            (should-not (face "TODO"))
            (should (eq (face "(the URL)") 'font-lock-comment-face))
            (should (eq (face "Projects") 'font-lock-keyword-face))
            (should (eq (face "Abort") 'shadow))
            (goto-char (point-min)) (search-forward "---")
            (should (get-text-property (match-beginning 0) 'display))))
      (kill-buffer))))

(ert-deftest suggest/drops-talking-and-stale-suggestions ()
  "Thinking aloud and marker echoes never show; nor replies to changed text."
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "Some prose here")
    (+suggest-ask-a)
    (should (equal (car (+suggest-sane-a
                         (list (list " and more." "Wait, the cursor sits right after \"here\"."
                                     "text <endCompletion>" "so the cursorPosition is"))))
                   '(" and more.")))
    ;; Saying that there is nothing to say (what came on 2026-12-25), while
    ;; a writer's own doubt stays.
    (should (equal (car (+suggest-sane-a
                         (list (list "I'm not sure what this is about yet, so I'll leave the rest of the heading open."
                                     "Actually, that goes beyond what I can infer."
                                     "there's no clear continuation to suggest."
                                     " but I'm not sure what this costs."
                                     " and I will leave the door open."))))
                   '(" but I'm not sure what this costs." " and I will leave the door open.")))
    ;; The same said in German or as a plain sentence (inbox 2026-12-25:
    ;; "Ich bin mir nicht sicher, was hier gemeint ist." behind a heading),
    ;; while a doubt the writer goes on with stays.
    (should (equal (car (+suggest-sane-a
                         (list (list "Ich bin mir nicht sicher, was hier gemeint ist."
                                     "I'm not sure what is meant here."
                                     "Unklar, was das werden soll."
                                     "Ohne mehr Kontext lässt sich das nicht sagen."
                                     " und ich bin mir nicht sicher, was das kostet."
                                     "I'm not sure what the roof will cost."))))
                   '(" und ich bin mir nicht sicher, was das kostet."
                     "I'm not sure what the roof will cost.")))
    ;; The buffer changed while point stayed (a revert, an agent's edit).
    (save-excursion (goto-char (point-min)) (insert "X") (delete-char -1))
    (should-not (car (+suggest-sane-a (list (list " and more."))))))
  ;; Behind the words of a heading, a sentence in the first person is the
  ;; model speaking, however it is worded; in the text below it may be the
  ;; writer's, and so may a title that goes on.
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert "* TODO shed plans ")
    (should (equal (car (+suggest-sane-a
                         (list (list "I would rather wait for more detail before adding to this."
                                     "Ich lasse das lieber offen."
                                     "Der Termin steht noch nicht, ich muss den Hausmeister fragen."
                                     "The heading is a TODO, so a short title follows. A short completion:\n\ndoor hinges"
                                     "-- Hmm, the user's heading is short."
                                     "for the north wall"
                                     "I. and II. floor"
                                     "before the trip in March."))))
                   '("for the north wall" "I. and II. floor" "before the trip in March.")))
    (insert "\nThe roof leaks. ")
    (should (equal (car (+suggest-sane-a (list (list "I would rather fix it before winter."))))
                   '("I would rather fix it before winter.")))
    ;; A line that stands there already is not offered once more.
    (insert "\nThe gutter is full of leaves.\n* TODO gutter ")
    (should (equal (car (+suggest-sane-a (list (list "The gutter is full of leaves." "cleaning in spring"))))
                   '("cleaning in spring")))))

(ert-deftest analytics-ask/a-long-question-moves-to-a-buffer ()
  "From the minibuffer the question goes on in a buffer; what is sent
there is the answer, and the buffer and the windows are as before."
  (load (expand-file-name "+analytics-ask" test-lisp-dir) nil t)
  ;; Typed and sent in the minibuffer: as it was.
  (cl-letf (((symbol-function 'read-from-minibuffer) (lambda (&rest _) "short one")))
    (should (equal (+analytics-ask-read "Ask: ") "short one")))
  ;; C-c ' there: the text so far is in the buffer, more is written, sent.
  (let (seen)
    (cl-letf (((symbol-function 'read-from-minibuffer)
               (lambda (&rest _) (setq +analytics-ask--moved "The start") ""))
              ((symbol-function 'recursive-edit)
               (lambda ()
                 (setq seen (list (buffer-string) +analytics-ask-compose-mode
                                  (key-binding (kbd "C-c C-c"))))
                 (goto-char (point-max))
                 (insert " and\na second line.  ")
                 (cl-letf (((symbol-function 'exit-recursive-edit) #'ignore))
                   (+analytics-ask/send)))))
      (should (equal (+analytics-ask-read "Ask: ") "The start and\na second line."))
      (should (equal seen '("The start" t +analytics-ask/send)))
      (should-not (seq-filter (lambda (b) (string-prefix-p "*question*" (buffer-name b)))
                              (buffer-list))))))

(ert-deftest asked/the-prompt-says-its-keys-when-they-are-wanted ()
  ;; In an empty prompt, and again when the question outgrows its line.
  (load (expand-file-name "+asked" test-lisp-dir) nil t)
  (should (string-search "earlier prompts" (+asked--prompt-hint-text "" 40)))
  (should (string-search "earlier prompts" (+asked--prompt-hint-text "@agent @web " 40)))
  (should-not (+asked--prompt-hint-text "a short question" 40))
  (should-not (+asked--prompt-hint-text "@agent a short question" 40))
  ;; inbox 2026-12-25: the cursor stood behind the hint, not where one types.
  (with-temp-buffer
    (cl-letf (((symbol-function 'minibuffer-contents-no-properties) #'buffer-string)
              ((symbol-function 'minibuffer-prompt-width) (lambda () 0)))
      (+asked--prompt-hint-h)
      (should (get-text-property 0 'cursor (overlay-get +asked--prompt-hint 'after-string)))))
  (dolist (long (list (make-string 40 ?x) "two\nlines"))
    (should (string-search "[familiar-ask-edit-prompt] go on in a buffer"
                           (+asked--prompt-hint-text long 40)))))

(ert-deftest analytics/a-page-records-no-undo ()
  ;; A page is drawn again and again; none of it is kept for undo.
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  (with-temp-buffer
    (special-mode)
    (buffer-enable-undo)
    (+analytics-keys-mode 1)
    (let ((inhibit-read-only t)) (insert "a page") (erase-buffer))
    (should (eq buffer-undo-list t))))

(ert-deftest analytics/one-set-of-keys-for-every-page ()
  "Each page is described once; a verb it lacks says so, and the top line
names the pages and the keys that work here."
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  ;; No key twice among the verbs and the pages, and none of a page's own
  ;; keys takes one of them.
  (let ((shared (append (mapcar #'cadr +analytics-verbs)
                        (mapcar (lambda (page) (plist-get (cdr page) :key)) +analytics-pages)
                        '("?" "q"))))
    (should (= (length shared) (length (delete-dups (copy-sequence shared)))))
    (dolist (page +analytics-pages)
      (dolist (more (plist-get (cdr page) :more))
        (should-not (member (car more) shared)))
      ;; One name for a page, +THING/analytics, and no second one: the
      ;; aliases +analytics/PAGE of 2026-12-24 only confused.
      (let ((name (+analytics--page-command page))
            (old (intern (format "+analytics/%s" (car page)))))
        (should (string-match-p "\\`\\+[a-z-]+/analytics\\'" (symbol-name name)))
        (should-not (fboundp old)))))
  ;; Opened by its own name a page behaves as from another page: in this
  ;; window when on a page, and remembered as the last.
  (let ((+analytics-last 'usage) how)
    (cl-letf (((symbol-function '+analytics--page) (lambda (&optional _) '(usage)))
              ((symbol-function 'test-analytics-open)
               (lambda () (setq how display-buffer-overriding-action))))
      (+analytics--open-page-a 'prompts #'test-analytics-open)
      (should (equal how '(display-buffer-same-window)))
      (should (eq +analytics-last 'prompts)))
    (cl-letf (((symbol-function '+analytics--page) (lambda (&optional _) nil)))
      (+analytics--open-page-a 'usage (lambda () (setq how display-buffer-overriding-action)))
      (should-not (equal how '(display-buffer-same-window)))))
  (dolist (page +analytics-pages)
    (should (advice-member-p (intern (format "+analytics-page-%s" (car page)))
                             (plist-get (cdr page) :command))))
  ;; evil-snipe would take s and f before the pages get them.
  (let ((evil-snipe-disabled-modes nil) (load-path (cons (make-temp-file "test-snipe" t) load-path)))
    (provide 'evil-snipe)
    (unwind-protect
        (progn
          (load (expand-file-name "+analytics" test-lisp-dir) nil t)
          (dolist (page +analytics-pages)
            (should (memq (plist-get (cdr page) :mode) evil-snipe-disabled-modes))))
      (setq features (delq 'evil-snipe features))))
  ;; q closes the window; it does not go back through the pages visited.
  (should (eq (lookup-key +analytics-keys-mode-map "q") '+analytics/close))
  (let ((one (generate-new-buffer "test-page-1")) (two (generate-new-buffer "test-page-2")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((win (split-window)))
            (set-window-buffer win one)
            (set-window-buffer win two)
            (cl-letf (((symbol-function '+analytics--page)
                       (lambda (&optional _) (and (memq (current-buffer) (list one two)) '(usage)))))
              (with-selected-window win (+analytics/close)))
            (should-not (memq (and (window-live-p win) (window-buffer win)) (list one two)))))
      (kill-buffer one)
      (kill-buffer two)))
  (define-derived-mode test-analytics-page-mode special-mode "Test page")
  (let* ((ranged nil)
         (+analytics-pages
          (append +analytics-pages
                  `((test :key "T" :name "Test" :what "a page for the test"
                          :command ignore :mode test-analytics-page-mode
                          :range ,(lambda () (interactive) (setq ranged t))
                          :more (("Z" "Zap it" ignore "zap") ("Y" "Only in the menu" ignore)))))))
    (with-temp-buffer
      (test-analytics-page-mode)
      (+analytics-keys-mode 1)
      (should (eq +analytics-last 'test))
      (+analytics/range)
      (should ranged)
      (should (string-match-p "Test has no scope"
                              (cadr (should-error (+analytics/scope) :type 'user-error))))
      (let ((line (substring-no-properties (+analytics--header))))
        (should (string-match-p "0 Overview  1 Usage  2 Data  3 Prompts  4 familiar  5 CLAUDE.md  6 Emacs  7 Prose  8 Session  9 Vault  - Strata  T Test" line))
        (should (string-match-p "│  \\? all keys · r range · e export · a ask · Z zap · q close" line))
        (should-not (string-match-p "scope" line)))
      ;; The page's own key is in its own map.
      (should (eq (lookup-key (current-local-map) "Z") 'ignore))
      ;; The menu: the verbs it has, its own, the pages.
      (let ((groups (+analytics--menu-groups)))
        (should (equal (mapcar (lambda (g) (aref g 0)) groups)
                       '("Test analytics" "Only here" "Pages")))
        (should (equal (mapcar #'car (cdr (append (car groups) nil))) '("r" "e" "a")))))
    (with-temp-buffer
      (should-error (+analytics/range) :type 'user-error))))

(ert-deftest analytics/the-top-line-can-be-clicked ()
  "Every page but the current one and every key is a button that does what
the key does, in the window that was clicked."
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  (define-derived-mode test-analytics-click-mode special-mode "Test page")
  (let* (went
         (+analytics-pages
          `((here :key "0" :name "Here" :what "this one" :command ignore
                  :mode test-analytics-click-mode)
            (there :key "1" :name "There" :what "the other one" :mode test-analytics-no-mode
                   :command ,(lambda () (interactive) (setq went (selected-window))))))
         (buffer (generate-new-buffer " *click*")))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (let ((page (split-window)) (other (selected-window)))
            (set-window-buffer page buffer)
            (with-current-buffer buffer
              (test-analytics-click-mode)
              (let ((line (+analytics--header)))
                (cl-flet ((at (text property)
                            (get-text-property (string-search text line) property line))
                          (click (text)
                            (+analytics/click
                             `(mouse-1 (,page header-line (0 . 0) 0
                                              (,line . ,(string-search text line)))))))
                  ;; The key and the name are one button; the current page is none.
                  (should (eq (at "1 There" 'mouse-face) '+analytics-tab-hover))
                  (should (= (next-single-property-change (string-search "1 There" line)
                                                          'mouse-face line)
                             (+ (string-search "1 There" line) (length "1 There"))))
                  (should (string-match-p "the other one\nmouse-1 or 1" (at "There" 'help-echo)))
                  (should-not (at "Here" 'mouse-face))
                  (should (string-match-p "you are on" (at "Here" 'help-echo)))
                  (should (eq (at "all keys" '+analytics-command) '+analytics/menu))
                  (should (eq (at "export" '+analytics-command) '+analytics/export))
                  (should (eq (at "close" '+analytics-command) '+analytics/close))
                  (should (eq (lookup-key (at "There" 'local-map) [header-line mouse-1])
                              '+analytics/click))
                  (select-window other)
                  (click "There")
                  (should (eq went page))
                  ;; Beside the buttons: nothing but the window.
                  (setq went nil)
                  (click "│")
                  (should-not went))))))
      (kill-buffer buffer))))

(ert-deftest suggest/a-question-in-a-note-is-not-answered ()
  "After a question of the writer's, a suggestion that answers it is dropped;
one that writes on is kept, and so is the same opening anywhere else."
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (with-temp-buffer
    (text-mode)
    (insert "* TODO Is it possible to limit the vault to the daemon? ")
    (let ((+suggest--asked nil) (+suggest--recalling nil))
      (should (equal (car (+suggest-sane-a
                           (list (list "Yes, you can do that with a systemd unit."
                                       "You could bind-mount it." "Ja, das geht."
                                       "Other processes should not see it."))))
                     '("Other processes should not see it."))))
    (erase-buffer)
    (insert "The answer was short. ")
    (should-not (+suggest-answering-p "Yes, it said, and nothing else.")))
  (with-temp-buffer
    (prog-mode)
    (insert "// does it work? ")
    (should-not (+suggest-answering-p "Yes")))
  ;; The examples are pairs of a writer's text and its continuation.
  (should (cl-evenp (length +suggest-prose-fewshots)))
  (should (string-match-p "<cursorPosition>" (plist-get (car +suggest-prose-fewshots) :content))))

(ert-deftest suggest/a-question-is-finished-not-answered ()
  "Nothing comes by itself after a question; one that finishes it stops there."
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (with-temp-buffer
    (org-mode)
    (insert "* How do I renew the certificate on the ")
    (should-not (+suggest-after-question-p))
    (let ((+suggest--asked nil) (+suggest--recalling nil))
      (should (equal (car (+suggest-sane-a
                           (list (list "web server? Running =certbot renew= should do it."
                                       "mail server?"
                                       "old server. Does that work?  Yes."))))
                     '("web server?" "mail server?" "old server. Does that work?  Yes."))))
    (should (equal (plist-get (plist-get (+suggest-prose-request '(:body (:max_tokens 256))) :body)
                              :thinking)
                   '(:type "disabled")))
    (insert "server?")
    (should (+suggest-after-question-p))
    (should-not (plist-get (plist-get (+suggest-prose-request '(:body (:max_tokens 256))) :body)
                           :thinking))
    (insert "\n\n")
    (should (+suggest-after-question-p))
    (insert "The old one")
    (should-not (+suggest-after-question-p))
    (insert "\n#+begin_src c\nx = a ?")
    (save-excursion (insert "\n#+end_src\n"))
    (should-not (+suggest-after-question-p))))

(ert-deftest suggest/the-minibuffer-suggests-only-where-text-is-free ()
  "Never at a password, not among candidates, nothing before something is typed."
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (cl-flet ((free (prompt &optional table hook)
              (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
                        ((symbol-function 'minibuffer-depth) (lambda () 1))
                        ((symbol-function 'minibuffer-prompt) (lambda () prompt)))
                (let ((minibuffer-completion-table table)
                      (post-command-hook hook))
                  (+suggest-minibuffer-p)))))
    (should (free "Rename buffer (to new name): "))
    (should (free "Ask (a model): "))
    (should-not (free "M-x " '("a")))
    (should-not (free ":"))
    (should-not (free "/"))
    (dolist (prompt '("Password for x: " "[sudo] Passwort: " "API key: " "Access token: " "PIN: "))
      (should-not (free prompt)))
    (should-not (free "Enter it: " nil '(read-passwd--hide-password)))
    (should (free "Pinned heading: ")))
  (with-temp-buffer
    (cl-letf (((symbol-function 'minibuffer-contents-no-properties) #'buffer-string))
      (should (+suggest-minibuffer-empty-p))
      (insert "a")
      (should-not (+suggest-minibuffer-empty-p)))))

(defvar jinx-mode)
(defvar jinx--dicts)
(ert-deftest suggest/the-minibuffer-borrows-a-dictionary ()
  "\"garden\" and \"for\" are two words, \"min\" and \"utes\" one, also in a prompt."
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (let ((prose (generate-new-buffer "prose")))
    (unwind-protect
        (progn
          (with-current-buffer prose
            (setq-local jinx-mode t jinx--dicts '(a)))
          (with-temp-buffer
            (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
                      ((symbol-function 'jinx--word-valid-p)
                       (lambda (w) (and (eq (current-buffer) prose)
                                        (member w '("garden" "for" "min" "minutes"))))))
              (insert "plan the garden")
              (should (equal (+suggest-prose-space-a '(("for next spring") 0)) '((" for next spring") 0)))
              (insert " min")
              (should (equal (+suggest-prose-space-a '(("utes") 0)) '(("utes") 0))))))
      (kill-buffer prose))))

(defvar familiar-ask-mode)
(ert-deftest suggest/in-a-conversation-the-roles-are-told ()
  "The assistant's answers are not the writer's text, and only the last goes along."
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (let (start)
    (cl-letf (((symbol-function 'familiar-ask--prompt-beginning) (lambda () start)))
      (with-temp-buffer
        (org-mode)
        (insert "** Which?\n\n" (make-string 3000 ?x) " I'd take the first.\n\n** ")
        (setq start (point))
        (insert "And how ")
        (should-not (string-search +suggest-asking-voice (+suggest-prose-system)))
        (should (equal (+suggest--asking-before (buffer-string)) (buffer-string)))
        (should-not (+suggest-answering-p "I'm not sure which repo you mean."))
        (setq-local familiar-ask-mode t)
        (should (+suggest-answering-p "I'm not sure which repo you mean."))
        (should-not (+suggest-answering-p "can you explain the second one?"))
        (should (string-search +suggest-asking-voice (+suggest-prose-system)))
        (let ((before (+suggest--asking-before (buffer-string))))
          (should (length< before 1700))
          (should-not (string-search "Which?" before))
          (should (string-suffix-p
                   "I'd take the first.\n[End.  The writer's new message to the assistant:]\nAnd how "
                   before)))))))

(ert-deftest suggest/drops-garbled-ones-and-writes-org-markup ()
  "One word over and over is no suggestion; Markdown in Org is put right."
  (should (+suggest-garbled-p "the the the the the the"))
  (should (+suggest-garbled-p " and so on and so on and so on"))
  (should-not (+suggest-garbled-p "the usage analytics, the datapass ones and the prompt analytics"))
  (should-not (+suggest-garbled-p "very very good"))
  (with-temp-buffer
    (org-mode)
    (insert "* A heading ")
    (let ((+suggest--asked nil) (+suggest--recalling nil))
      (should-not (car (+suggest-sane-a (list (list "the the the the the")))))
      (should (equal (car (+suggest-sane-a
                           (list (list "`SPC o l a` for the **dispatch**, or `M-x familiar-ask`"))))
                     '("=SPC o l a= for the *dispatch*, or =M-x familiar-ask="))))
    ;; In a src block a backtick is the language's.
    (insert "\n#+begin_src sh\necho ")
    (save-excursion (insert "\n#+end_src\n"))
    (should (equal (+suggest-org-markup "`date`") "`date`")))
  (with-temp-buffer
    (text-mode)
    (should (equal (+suggest-org-markup "`code` here") "`code` here"))))

(ert-deftest suggest/a-suggestion-that-went-away-comes-back-without-a-request ()
  ;; inbox: moved or typed by accident, the good suggestion was gone for good.
  (skip-unless (require 'minuet nil t))
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (with-temp-buffer
    (cl-letf (((symbol-function 'minuet-show-suggestion)
               (lambda () (error "Asked the model"))))
      (insert "Hello wor")
      (minuet--display-suggestion '("ld, again."))
      (should minuet--current-overlay)
      ;; An accidental motion: minuet removes it.
      (goto-char (point-min))
      (minuet--cleanup-suggestion)
      (should-not minuet--current-overlay)
      ;; M-p: back where it stood, the cursor too.
      (+suggest/previous)
      (should (= (point) (point-max)))
      (should (equal minuet--current-suggestions '("ld, again.")))
      ;; Kept once, though shown twice.
      (minuet--cleanup-suggestion)
      (should (= 1 (length +suggest--recall)))
      ;; Typed its start: the rest shows, where you are.
      (insert "ld")
      (+suggest/again)
      (should (equal minuet--current-suggestions '(", again.")))
      (should (= (point) (point-max)))
      ;; Taken: not kept.
      (let ((n (length +suggest--recall)))
        (minuet-accept-suggestion)
        (should (equal (buffer-string) "Hello world, again."))
        (should (= n (length +suggest--recall))))
      ;; The text before it changed: nothing to bring back.
      (erase-buffer)
      (insert "Bye wor")
      (setq +suggest--recall
            (seq-remove (lambda (e) (not (marker-position (plist-get e :marker)))) +suggest--recall))
      (should-error (+suggest/again) :type 'user-error))))

(ert-deftest suggest/older-ones-come-back-in-turn ()
  (skip-unless (require 'minuet nil t))
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "one ")
    (minuet--display-suggestion '("first"))
    (minuet--cleanup-suggestion)
    (insert "two ")
    (minuet--display-suggestion '("second"))
    (minuet--cleanup-suggestion)
    (let ((last-command nil))
      (+suggest/previous))
    (should (equal minuet--current-suggestions '("second")))
    (let ((last-command '+suggest/previous))
      (+suggest/previous))
    (should (equal minuet--current-suggestions '("first")))
    (should (= (point) 5))
    (let ((last-command '+suggest/previous))
      (+suggest/next))
    (should (equal minuet--current-suggestions '("second")))
    ;; A fresh one comes: M-p cycles it, no jump back to a kept one.
    (goto-char (point-max))
    (minuet--cleanup-suggestion)
    (minuet--display-suggestion '("third" "fourth"))
    (should-not +suggest--recalled)
    (let ((last-command '+suggest/previous))
      (+suggest/previous))
    (should (equal minuet--current-suggestions '("third" "fourth")))
    (should (= (point) (point-max)))))

(ert-deftest suggest/no-auto-suggestion-mid-line-in-prose ()
  (load (expand-file-name "+suggest" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "- [ ] If possible\n- [ ] If not")
    (goto-char (point-min)) (forward-line 1)
    (should (+suggest-prose-mid-line-p))          ; column 0 before text
    (goto-char (point-max))
    (should-not (+suggest-prose-mid-line-p))      ; end of line
    (insert ".)") (backward-char 2)
    (should-not (+suggest-prose-mid-line-p))))    ; only closing punctuation

(defmacro test-atuin--with-fake (calls &rest body)
  "BODY with `call-process'/`make-process' for atuin faked; CALLS gets each argv."
  (declare (indent 1))
  `(cl-letf* ((real-call (symbol-function 'call-process))
              ((symbol-function 'executable-find) (lambda (p &rest _) (and (equal p "atuin") "/bin/atuin")))
              ((symbol-function 'call-process)
               (lambda (prog &optional _in dest _disp &rest args)
                 (if (not (equal prog "atuin")) (apply real-call prog _in dest _disp args)
                   (push args ,calls)
                   (when dest
                     (with-current-buffer (if (bufferp dest) dest (current-buffer))
                       (insert (pcase (car args)
                                 ("search" (concat "2026-11-05 06:00:00\t0\t2s\t/tmp\tthinkpad\t1h\tmake test\0"
                                                   "2026-11-05 07:00:00\t2\t140ms\t/srv\tinari\t5m\tnrs\n--flag\0"))
                                 ("history" "01ID\n")
                                 ("uuid" "SESSION\n")
                                 (_ "")))))
                   0)))
              ((symbol-function 'make-process) (lambda (&rest plist) (push (plist-get plist :command) ,calls) nil)))
     ,@body))

(ert-deftest atuin/entries-newest-first-with-everything ()
  (load (expand-file-name "+atuin" test-lisp-dir) nil t)
  (let (calls)
    (test-atuin--with-fake calls
      (let ((entries (+atuin--entries)))
        (should (equal (mapcar (lambda (e) (plist-get e :command)) entries) '("nrs\n--flag" "make test")))
        (should (equal (plist-get (car entries) :exit) 2))
        (should (equal (plist-get (car entries) :host) "inari"))
        (let ((cand (+atuin--candidate (car entries))))
          (should (equal (substring-no-properties cand) "nrs ⏎ --flag"))
          (should (string-match-p "✘2.*140ms.*5m.*/srv.*@inari"
                                  (substring-no-properties (+atuin--annotate cand)))))))))

(ert-deftest atuin/emacs-runs-are-recorded ()
  "compile and M-! go into Atuin: start with the command, end with exit and duration."
  (load (expand-file-name "+atuin" test-lisp-dir) nil t)
  (let (calls (+atuin--session nil) (+atuin-record t) (default-directory "/tmp/"))
    (test-atuin--with-fake calls
      (let ((started (+atuin--start "make test")))
        (should (equal (car started) "01ID"))
        (+atuin--end started 3))
      (should (member '("history" "start" "--author" "emacs" "--" "make test") calls))
      (should (cl-find-if (lambda (c) (and (equal (seq-take c 5) '("atuin" "history" "end" "--exit" "3"))
                                           (equal (car (last c)) "01ID")))
                          calls))
      ;; Only what you typed: an internal shell-command isn't recorded.
      (setq calls nil)
      (let ((this-command 'some-command))
        (+atuin-shell-command-a #'ignore "true"))
      (should-not calls)
      (let ((this-command 'shell-command))
        (+atuin-shell-command-a (lambda (&rest _) 0) "true"))
      (should (member '("history" "start" "--author" "emacs" "--" "true") calls)))))

(ert-deftest atuin/delete-refuses-when-it-would-take-others ()
  (load (expand-file-name "+atuin" test-lisp-dir) nil t)
  (cl-letf (((symbol-function '+atuin--matches) (lambda (_) '("nrs" "nrs --fast")))
            ((symbol-function 'yes-or-no-p) (lambda (&rest _) (error "asked"))))
    (should-error (+atuin-embark-delete (propertize "nrs" '+atuin '(:command "nrs"))) :type 'user-error)))

(ert-deftest atuin/narrows-to-this-project ()
  (load (expand-file-name "+atuin" test-lisp-dir) nil t)
  (dlet ((consult--narrow ?p) (+atuin--project "/home/u/dev/turm/"))
    (should (+atuin--narrow-p (propertize "x" '+atuin '(:dir "/home/u/dev/turm/src" :exit 0))))
    (should (+atuin--narrow-p (propertize "x" '+atuin '(:dir "/home/u/dev/turm" :exit 0))))
    (should-not (+atuin--narrow-p (propertize "x" '+atuin '(:dir "/home/u/dev/turm2" :exit 0))))))

(ert-deftest diagnostics/tint-instead-of-squiggle ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (should (equal (+diagnostics--blend "#ffffff" "#000000" 0.5) "#7f7f7f"))
  (let ((+diagnostics-style 'tint) (+diagnostics-tint 0.25))
    (unless (facep 'flycheck-error) (make-face 'flycheck-error))
    (cl-letf (((symbol-function '+diagnostics--color)
               (lambda (face _attr fallback) (pcase face ('default "#000000") ('error "#ff0000") (_ fallback)))))
      (+diagnostics-apply-look-h))
    (should (equal (face-attribute (quote flycheck-error) :background) "#3f0000"))
    (should-not (face-attribute 'flycheck-error :underline))))

(ert-deftest diagnostics/calm-shows-suggestions-only-near-point ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "First paragraph here.\n\nSecond paragraph there.\n")
    ;; As flycheck does it: the face comes from the overlay's category.
    (let ((near (make-overlay 1 6)) (far (make-overlay 24 30))
          (old (get 'flycheck-info-overlay 'face)))
      (put 'flycheck-info-overlay 'face 'test-suggestion-face)
      (unwind-protect
          (progn
            (dolist (o (list near far)) (overlay-put o 'flycheck-overlay t) (overlay-put o 'category 'flycheck-info-overlay))
            (goto-char 3)
            (+diagnostics-calm-mode 1)
            ;; What shows is asked, not the property: a `face' of nil on the
            ;; overlay hid the category's face, here too.
            (should (eq (get-char-property 3 'face) 'test-suggestion-face))
            (should (eq (get-char-property 26 'face) '+diagnostics-calm))
            (goto-char 30) (+diagnostics-calm-update)
            (should (eq (get-char-property 3 'face) '+diagnostics-calm))
            (should (eq (get-char-property 26 'face) 'test-suggestion-face))
            ;; a check brings new overlays while point rests: calmed at once
            (let ((new (make-overlay 7 12)))
              (overlay-put new 'flycheck-overlay t)
              (overlay-put new 'category 'flycheck-info-overlay)
              (+diagnostics-calm-recheck-h)
              (should (eq (get-char-property 8 'face) '+diagnostics-calm)))
            (+diagnostics-calm-mode -1)
            (should (eq (get-char-property 3 'face) 'test-suggestion-face))
            (should (eq (get-char-property 26 'face) 'test-suggestion-face)))
        (put 'flycheck-info-overlay 'face old)))))

(ert-deftest diagnostics/misspelled-is-said-once-and-not-logged ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "a wrod here")
    (let ((ov (make-overlay 3 7)) (said 0) logged)
      (overlay-put ov 'category 'jinx-overlay)
      (cl-letf (((symbol-function '+diagnostics--diag-at)
                 (lambda (pos &rest _) (and (<= 3 pos) (< pos 7) ov)))
                ((symbol-function '+diagnostics--focus-show) #'ignore)
                ((symbol-function '+diagnostics--focus-clear) #'ignore)
                ((symbol-function 'message)
                 (lambda (&rest _) (setq said (1+ said) logged message-log-max))))
        (let ((+diagnostics--misspelled-said nil) (message-log-max 1000))
          (goto-char 4) (+diagnostics--focus-cursor-h)
          (goto-char 5) (+diagnostics--focus-cursor-h)
          (should (= said 1))
          (should-not logged)
          ;; away and back: said again
          (goto-char 9) (+diagnostics--focus-cursor-h)
          (goto-char 4) (+diagnostics--focus-cursor-h)
          (should (= said 2)))))))

(defvar test-diag-fake-mode nil)
(defun test-diag-fake-mode (arg) (setq-local test-diag-fake-mode (> arg 0)))

(ert-deftest diagnostics/pause-in-read-only-buffers ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (with-temp-buffer
    (let ((+diagnostics-pausable '(test-diag-fake-mode)))
      (test-diag-fake-mode 1)
      (setq buffer-read-only t) (+diagnostics-read-only-h)
      (should-not test-diag-fake-mode)
      (should (equal +diagnostics--paused '(test-diag-fake-mode)))
      (setq buffer-read-only nil) (+diagnostics-read-only-h)
      (should test-diag-fake-mode)
      (should-not +diagnostics--paused))))

(ert-deftest gh-fs/gh-runs-as-a-process-stdout-stderr-and-exit-apart ()
  ;; A fake gh: bytes on stdout, a warning on stderr, exit 3.
  (load (expand-file-name "+gh-fs" test-lisp-dir) nil t)
  (let* ((bin (make-temp-file "fakegh" t))
         (exec-path (cons bin exec-path)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "gh" bin)
            (insert "#!/bin/sh\nprintf 'out:%s\\377' \"$2\"\necho warn >&2\nexit 3\n"))
          (set-file-modes (expand-file-name "gh" bin) #o755)
          (with-temp-buffer
            (set-buffer-multibyte nil)
            (let ((coding-system-for-read 'binary))
              (should (equal (+gh-fs--run "api" "users/x") '(3 . "warn\n")))
              (should (equal (buffer-string) "out:users/x\377")))))
      (delete-directory bin t))))

(ert-deftest wait/says-what-it-waits-for-after-a-while-then-clears ()
  (load (expand-file-name "+wait" test-lisp-dir) nil t)
  (let ((+wait-after 0.3) said)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (and fmt (apply #'format fmt args)) said))))
      (should (eq 'done
                  (+wait-call "Connecting to pi"
                              (lambda ()
                                (let ((p (make-process :name "w" :command '("sleep" "1.3") :noquery t)))
                                  ;; Short timeouts: in the full suite a bare wait sometimes ran no
                                  ;; timers until the process ended (alone it always did).
                                  (while (process-live-p p) (accept-process-output p 0.05)))
                                'done)))))
    (should (seq-some (lambda (s) (and s (string-match-p "\\`Connecting to pi… [0-9] s (C-g stops it)\\'" s))) said))
    (should (null (car said)))          ; cleared at the end
    (should-not +wait--timer))
  ;; TRAMP's way: timers suspended, the wait loop polls.
  (let ((+wait-after 0.3) said)
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args) (push (and fmt (apply #'format fmt args)) said))))
      (+wait-call "Connecting to off"
                  (lambda () (let (timer-list timer-idle-list)
                               (dotimes (_ 10) (sleep-for 0.1) (+wait--poll))))))
    (should (member "Connecting to off… 1 s (C-g stops it)" said)))
  ;; Quick: nothing said, nothing left.
  (let ((said nil))
    (cl-letf (((symbol-function 'message) (lambda (&rest a) (push a said))))
      (+wait-call "Quick" #'ignore))
    (should-not said)
    (should-not +wait--timer)))

(defmacro test-ghfs--with-fake (&rest body)
  "BODY with GitHub faked: o/r on main holds README.md, src/a.el, src/b/."
  `(progn
     (load (expand-file-name "+gh-fs" test-lisp-dir) nil t)
     (let ((+gh-fs--memo (make-hash-table :test #'equal))
           (+gh-fs-cache-directory (make-temp-file "ghfs" t)))
       (cl-letf (((symbol-function '+gh-fs--api)
                  (lambda (path &optional raw-file)
                    (cond
                     (raw-file (make-directory (file-name-directory raw-file) t)
                               (with-temp-file raw-file (insert "(message \"hi\")\n")) raw-file)
                     ((equal path "repos/o/r") '(:default_branch "main" :size 10))
                     ((string-prefix-p "repos/o/r/git/trees/main" path)
                      '(:sha "t0" :tree ((:path "README.md" :type "blob" :size 5 :sha "s1" :mode "100644")
                                         (:path "src" :type "tree" :sha "t1" :mode "040000")
                                         (:path "src/a.el" :type "blob" :size 16 :sha "s2" :mode "100644")
                                         (:path "src/b" :type "tree" :sha "t2" :mode "040000"))))
                     ((string-prefix-p "repos/o/r/commits/" path) '(:commit (:committer (:date "2026-11-01T10:00:00Z"))))
                     (t nil)))))
         ,@body))))

(ert-deftest gh-fs/a-repository-is-a-read-only-directory ()
  (test-ghfs--with-fake
   (should (file-directory-p "/github/o/r"))
   (should (file-directory-p "/github/o/r/src/"))
   (should (file-regular-p "/github/o/r/src/a.el"))
   (should-not (file-exists-p "/github/o/r/nope"))
   (should-not (file-writable-p "/github/o/r/src/a.el"))
   (should (equal (directory-files "/github/o/r/src") '("." ".." "a.el" "b")))
   (should (equal (sort (file-name-all-completions "" "/github/o/r/") #'string<) '("README.md" "src/")))
   (should (= (file-attribute-size (file-attributes "/github/o/r/src/a.el")) 16))
   (should (equal (file-remote-p "/github/o/r/src/a.el" 'host) "o/r"))
   (should-error (write-region "x" nil "/github/o/r/new.txt") :type 'file-error)
   (with-temp-buffer
     (insert-file-contents "/github/o/r/src/a.el")
     (should (equal (buffer-string) "(message \"hi\")\n")))
   (let ((pr (project-current nil "/github/o/r/src/")))
     (should (equal (project-root pr) "/github/o/r/"))
     (should (equal (project-files pr) '("/github/o/r/README.md" "/github/o/r/src/a.el"))))
   ;; The same tree for a ref given explicitly.
   (should (file-regular-p "/github/o/r@main/README.md"))
   ;; TRAMP's spelling: /github:OWNER/REPO/…, the same file.
   (should (file-regular-p "/github:o/r/src/a.el"))
   (should (file-regular-p "/github:o/r@main/README.md"))
   (should (equal (directory-files "/github:o/r/src") '("." ".." "a.el" "b")))
   (should (equal (file-truename "/github:o/r/src/a.el") "/github/o/r/src/a.el"))
   (should (eq (find-file-name-handler "/github:o/r/x" 'file-exists-p) '+gh-fs-handler))))

(ert-deftest gh-browse/visits-and-report-counts ()
  (load (expand-file-name "+gh-browse" test-lisp-dir) nil t)
  (let ((+gh-browse-visits-file (make-temp-file "visits" nil ".eld")))
    (+gh-browse-note 'file :repo "o/r" :path "a.el")
    (+gh-browse-note 'file :repo "o/r" :path "b.el")
    (+gh-browse-note 'profile :user "u")
    (let ((v (+gh-browse--visits)))
      (should (= (length v) 3))
      (should (equal (car (+gh--count (lambda (x) (plist-get x :repo)) v)) '("o/r" . 2)))
      (should (equal (+gh--count (lambda (x) (file-name-extension (or (plist-get x :path) "")))  v) '(("el" . 2)))))
    (delete-file +gh-browse-visits-file)))

(ert-deftest org-babel/results-ending-in-a-blank-line-convert ()
  "Org's table conversion of output ending in a blank line (gh --help)."
  (require 'org)
  (load (expand-file-name "+org-babel" test-lisp-dir) nil t)
  (require 'org-table)
  (dolist (text '("A B\n\n" "A B\nC D\n\n" "Usage:  gh <command>\n\nCORE  auth\n\n\n" "A B\n" ""))
    (with-temp-buffer
      (insert text)
      (should-not (condition-case e (progn (org-table-convert-region (point-min) (point-max) 'babel-auto) nil)
                    (error e))))))

(ert-deftest gh-cli/commands-and-flags-come-from-gh-help ()
  (load (expand-file-name "+gh-browse" test-lisp-dir) nil t)
  (load (expand-file-name "+gh-cli" test-lisp-dir) nil t)
  (cl-letf (((symbol-function '+gh-cli--help-lines)
             (lambda (args)
               (split-string
                (pcase args
                  ('nil "CORE COMMANDS\n  issue:       Manage issues\n  pr:          Manage pull requests\n\nFLAGS\n  --help")
                  ('("issue") "GENERAL COMMANDS\n  create:     Create a new issue\n  list:       List issues\n\nFLAGS\n")
                  ('("pr") "AVAILABLE COMMANDS\n  merge:      Merge a pull request\n")
                  ('("issue" "create") "FLAGS\n  -t, --title string   Supply a title\n  -R, --repo [HOST/]OWNER/REPO   Select another repository\n      --web            Open the browser\n")
                  (_ ""))
                "\n"))))
    (should (equal (mapcar #'car (+gh-cli--commands-in nil)) '("issue" "pr")))
    (should (equal (+gh-cli--commands-in '("issue")) '(("create" . "Create a new issue") ("list" . "List issues"))))
    (should (equal (mapcar #'car (+gh-cli--flags "issue create")) '("--title" "--repo" "--web")))))

(ert-deftest gh-cli/compose-sends-title-and-body ()
  (load (expand-file-name "+gh-cli" test-lisp-dir) nil t)
  (let (sent)
    (save-window-excursion
      (with-current-buffer (+gh-compose "*test compose*" "Test" (lambda (title body) (setq sent (list title body))) t)
        (insert "The title\n\nFirst paragraph.\n")
        (+gh-compose-send)))
    (should (equal sent '("The title" "First paragraph.")))
    (should-not (get-buffer "*test compose*"))))

(ert-deftest hunks/unstage-only-the-hunk-at-point ()
  "Two staged changes; unstaging at the second leaves the first staged."
  (load (expand-file-name "+hunks" test-lisp-dir) nil t)
  (let* ((root (make-temp-file "hunks" t)) (default-directory root)
         (file (expand-file-name "f.txt" root)))
    (call-process "git" nil nil nil "init" "-q")
    (with-temp-file file (dotimes (i 20) (insert (format "line %d\n" i))))
    (call-process "git" nil nil nil "add" ".")
    (call-process "git" nil nil nil "-c" "user.email=x@y" "-c" "user.name=x" "commit" "-qm" "init")
    (with-temp-file file (dotimes (i 20) (insert (format "line %d%s\n" i (if (memq i '(2 15)) " CHANGED" "")))))
    (call-process "git" nil nil nil "add" ".")
    (with-current-buffer (find-file-noselect file)
      (goto-char (point-min)) (forward-line 15)
      (+hunks/unstage)
      (kill-buffer))
    (let ((staged (shell-command-to-string "git diff --cached -U0 | grep '^+line'"))
          (unstaged (shell-command-to-string "git diff -U0 | grep '^+line'")))
      (should (equal (string-trim staged) "+line 2 CHANGED"))
      (should (equal (string-trim unstaged) "+line 15 CHANGED")))
    (delete-directory root t)))

(ert-deftest gh-fs/completion-never-waits ()
  "In the minibuffer, owners and repositories come from the cache or arrive
in the background; nothing synchronous."
  (load (expand-file-name "+gh-fs" test-lisp-dir) nil t)
  (let ((+gh-fs--memo (make-hash-table :test #'equal))
        (+gh-fs--owners (make-hash-table :test #'equal))
        (+gh-fs--loading (make-hash-table :test #'equal))
        (+gh-fs-cache-directory (make-temp-file "ghfs" t))
        (pending nil))
    (puthash "cypl0x" 'you +gh-fs--owners)
    (puthash "sindresorhus" 'starred +gh-fs--owners)
    (cl-letf (((symbol-function 'minibufferp) (lambda (&rest _) t))
              ((symbol-function '+gh-fs--api) (lambda (&rest _) (error "Synchronous call in the minibuffer")))
              ((symbol-function '+gh-fs--async-api) (lambda (path cb) (push (cons path cb) pending))))
      (should (equal (+gh-fs--children "/github:") '("cypl0x" "sindresorhus")))
      (should (equal (file-name-all-completions "si" "/github:") '("sindresorhus/")))
      ;; Repositories: nothing yet, a request in flight …
      (should-not (+gh-fs--children "/github:sindresorhus/"))
      (should (string-match-p "users/sindresorhus/repos" (caar pending)))
      ;; … then they arrive.
      (funcall (cdar pending) '((:name "awesome") (:name "ky")))
      (should (equal (+gh-fs--children "/github:sindresorhus/") '("awesome" "ky")))
      (should (equal (file-name-all-completions "aw" "/github:sindresorhus/") '("awesome/"))))))

(ert-deftest gh-fs/github-completes-like-a-tramp-method ()
  "\"/gi\" offers \"/github:\" next to TRAMP's methods."
  (require 'tramp)
  (load (expand-file-name "+gh-fs" test-lisp-dir) nil t)
  (should (member "/github:" (tramp-get-completion-methods "gi")))
  (should-not (member "/github:" (tramp-get-completion-methods "ss")))
  (should (member "/ssh:" (tramp-get-completion-methods "ss"))))

(ert-deftest perf/old-kills-are-archived-not-lost ()
  (load (expand-file-name "+perf" test-lisp-dir) nil t)
  (let ((+perf-kill-keep 2)
        (+perf-kill-archive-file (make-temp-file "kills" nil ".eld"))
        (+perf--kill-archived nil))
    (should (equal (+perf-kills-to-persist '("e" "d" "c" "b" "a")) '("e" "d")))
    (should (equal (+perf--kill-archive-read) '("a" "b" "c")))
    ;; Saving again: nothing archived twice; newer overflow appended.
    (+perf-kills-to-persist '("f" "e" "d" "c" "b" "a"))
    (should (equal (+perf--kill-archive-read) '("a" "b" "c" "d")))
    (delete-file +perf-kill-archive-file)))

(ert-deftest dired/ages-read-like-speech ()
  (load (expand-file-name "+dired" test-lisp-dir) nil t)
  (let ((now (encode-time '(0 0 12 5 11 2026 nil nil 0))))
    (cl-flet ((ago (secs) (+dired-age-string (time-subtract now secs) now)))
      (should (equal (ago 30) "just now"))
      (should (equal (ago 600) "10min ago"))
      (should (equal (ago (+ 7200 780)) "2h 13min ago"))
      (should (equal (ago 7200) "2h ago"))
      (should (equal (ago (+ (* 3 86400) (* 4 3600))) "3d 4h ago"))
      (should (equal (ago (* 400 86400)) "1y 1mo ago"))
      (should (equal (ago -300) "in 5min")))))

(ert-deftest attention/reuses-an-idle-agent-or-asks ()
  (load (expand-file-name "+attention" test-lisp-dir) nil t)
  (let ((a (generate-new-buffer "agent a")) (b (generate-new-buffer "agent b")))
    (unwind-protect
        (progn
          (with-current-buffer a (setq-local shell-maker--busy nil))
          (with-current-buffer b (setq-local shell-maker--busy nil))
          ;; The last attention agent, idle: used without asking.
          (let ((+attention--agent a))
            (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) (error "asked"))))
              (should (eq (+attention--agent-for-job) a))))
          ;; Busy: another idle agent in ~/dotfiles, only if you say so.
          (with-current-buffer a (setq-local shell-maker--busy t))
          (let ((+attention--agent a))
            (cl-letf (((symbol-function 'agent-shell-project-buffers) (lambda (&rest _) (list a b)))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
              (should (eq (+attention--agent-for-job) b)))
            (cl-letf (((symbol-function 'agent-shell-project-buffers) (lambda (&rest _) (list a b)))
                      ((symbol-function 'y-or-n-p) (lambda (&rest _) nil)))
              (should-not (+attention--agent-for-job)))))
      (kill-buffer a) (kill-buffer b))))

(ert-deftest attention/last-freeze-goes-to-the-agent-with-its-profile ()
  (require 'profiler)
  (load (expand-file-name "+attention" test-lisp-dir) nil t)
  (let* ((+perf-freeze-dir (make-temp-file "freezes" t))
         (+attention-dir (make-temp-file "attention" t))
         (txt (expand-file-name "freeze-20261105-085231.txt" +perf-freeze-dir))
         handed)
    (with-temp-file txt (insert "Frozen for 85 s, recovered 2026-11-05 08:52:31\n\nLive processes:\n  gh api …\n"))
    (with-temp-file (concat (file-name-sans-extension txt) ".prof") (insert "profile"))
    (cl-letf (((symbol-function '+attention-profile-file-text) (lambda (_) "  41.8%  redisplay_internal\n"))
              ((symbol-function '+attention--hand-off) (lambda (complaint file) (setq handed (list complaint file)))))
      (+attention/last-freeze))
    (should (string-match-p "Frozen for 85 s" (car handed)))
    (with-temp-buffer
      (insert-file-contents (cadr handed))
      (should (search-forward "Live processes" nil t))
      (should (search-forward "CPU profile during the freeze" nil t)))))

(ert-deftest echo/ping-and-rule-explanations-fit-the-echo-area ()
  (load (expand-file-name "+tailscale" test-lisp-dir) nil t)
  (should (equal (+tailscale--ping-summary
                  "inari" "pong from inari (100.64.0.2) via DERP(fra) in 31ms\npong from inari (100.64.0.2) via 65.1.2.3:41641 in 9ms\npong from inari (100.64.0.2) via 65.1.2.3:41641 in 11ms\n")
                 "inari: direct (65.1.2.3:41641), 3 pongs, 9 / 17 / 31 ms (min/avg/max)"))
  (should (string-prefix-p "inari: no pong" (+tailscale--ping-summary "inari" "timeout\n")))
  (require 'well-formed)
  (let* ((rule (car well-formed--rules))
         (gist (substring-no-properties (well-formed--rule-gist rule))))
    (should (string-prefix-p (symbol-name (well-formed-rule-id rule)) gist))
    (should (<= (length (split-string gist "\n")) 5))))

(ert-deftest usage/records-the-command-that-ran-not-what-it-set ()
  "kill-region rewrites this-command; M-DEL must count as backward-kill-word."
  (load (expand-file-name "+usage" test-lisp-dir) nil t)
  (let ((+usage--counts (make-hash-table :test #'eq))
        (+usage--pairs (make-hash-table :test #'equal))
        (+usage--modes (make-hash-table :test #'equal))
        (+usage--last nil) (+usage--recent nil) (+usage-coach nil))
    (let ((real-this-command 'backward-kill-word) (this-command 'kill-region))
      (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () (kbd "M-DEL"))))
        (+usage--record-h)))
    (should (gethash 'backward-kill-word +usage--counts))
    (should-not (gethash 'kill-region +usage--counts))
    ;; Old data is moved over.
    (puthash 'kill-region (let ((h (make-hash-table :test #'equal))) (puthash "M-DEL" 1226 h) (puthash "C-w" 1 h) h)
             +usage--counts)
    (+usage-fix-kill-region-counts)
    (should (= (gethash "M-DEL" (gethash 'backward-kill-word +usage--counts)) 1227))
    (should (equal (gethash "C-w" (gethash 'kill-region +usage--counts)) 1))))

(ert-deftest org-lint/nine-more-rules-fire-and-stay-quiet ()
  (require 'org-lint)
  (load (expand-file-name "+org-lint" test-lisp-dir) nil t)
  (cl-flet ((n (rule text)
              (with-temp-buffer
                (org-mode) (insert text) (goto-char (point-min))
                (length (funcall rule (org-element-parse-buffer))))))
    (should (= 1 (n #'+org-lint-hard-tabs "a\tb\n")))
    (should (= 0 (n #'+org-lint-hard-tabs "#+begin_src makefile\nall:\n\tmake\n#+end_src\n")))
    (should (= 1 (n #'+org-lint-table-alignment "| a | b |\n| long cell | c |\n")))
    (should (= 0 (n #'+org-lint-table-alignment "| a         | b |\n| long cell | c |\n")))
    (should (= 1 (n #'+org-lint-ordered-delimiters "1. one\n2) two\n")))
    (should (= 0 (n #'+org-lint-ordered-delimiters "1. one\n2. two\n")))
    (should (= 1 (n #'+org-lint-bare-url "See https://example.org now.\n")))
    (should (= 0 (n #'+org-lint-bare-url "See [[https://example.org][the example]].\n")))
    (should (= 2 (n #'+org-lint-empty-link "[[]] and [[https://x.org][ ]]\n")))
    (should (= 0 (n #'+org-lint-empty-link "[[https://x.org][x]]\n")))
    (should (= 1 (n #'+org-lint-image-alt "[[file:a.png]]\n")))
    (should (= 0 (n #'+org-lint-image-alt "#+caption: A chart\n[[file:a.png]]\n")))
    (should (= 2 (n #'+org-lint-emphasis-spaces "Use = foo= and ~bar ~ here.\n")))
    (should (= 0 (n #'+org-lint-emphasis-spaces "Use =foo= and ~bar~; a = b and c ~ d.\n")))
    (should (= 1 (n #'+org-lint-final-newline "text")))
    (should (= 0 (n #'+org-lint-final-newline "text\n")))
    (should (= 1 (n #'+org-lint-several-titles "#+title: A\n#+title: B\n")))
    (should (= 0 (n #'+org-lint-several-titles "#+title: A\n")))))

(ert-deftest neomacs/shares-the-main-emacs-s-grammars ()
  (load (expand-file-name "+neomacs" test-lisp-dir) nil t)
  (let ((treesit-extra-load-path '("/own")))
    (+neomacs-share-grammars nil)
    (should (equal treesit-extra-load-path '("/own")))
    (+neomacs-share-grammars "/a:/b")
    (should (equal treesit-extra-load-path '("/own" "/a" "/b")))))

(ert-deftest neomacs/zoom-by-face-height ()
  (load (expand-file-name "+neomacs" test-lisp-dir) nil t)
  (let ((+neomacs--initial-height nil)
        (orig (face-attribute 'default :height)))
    (unwind-protect
        (progn
          (set-face-attribute 'default nil :height 140)
          (+neomacs-adjust-font-size-a #'ignore 2)
          (should (= (face-attribute 'default :height) 160))
          (+neomacs-adjust-font-size-a #'ignore 3)
          (should (= (face-attribute 'default :height) 190))
          (+neomacs-adjust-font-size-a #'ignore nil)
          (should (= (face-attribute 'default :height) 140))
          (+neomacs-adjust-font-size-a #'ignore 12 t)
          (should (= (face-attribute 'default :height) 120)))
      (set-face-attribute 'default nil :height orig))))

(ert-deftest system/views-read-this-machine ()
  "Each view's rows come from this machine (skipped where a tool is absent)."
  (load (expand-file-name "+system" test-lisp-dir) nil t)
  (when (file-directory-p "/sys/bus/usb/devices")
    (should (listp (+system--usb-rows))))
  (when (file-directory-p "/sys/class/hwmon")
    (dolist (row (+system--sensor-rows))
      (should (string-match-p "°C\\|rpm" (substring-no-properties (aref (cadr row) 2))))))
  (when (executable-find "lsmod")
    (should (cl-every (lambda (r) (stringp (car r))) (+system--module-rows))))
  (when (executable-find "getent")
    (should (assoc "root" (+system--user-rows))))
  (when (executable-find "ss")
    (should (listp (+system--port-rows)))))

(ert-deftest neomacs/one-gesture-one-scroll ()
  "Queued scroll events of one direction fold into the first; others wait."
  (load (expand-file-name "+neomacs" test-lisp-dir) nil t)
  (let* ((pos (list (selected-window) 1 '(0 . 0) 0))
         (ev (lambda (dir dy) (list dir pos 1 1 (cons 0.0 dy))))
         (unread-command-events (list (funcall ev 'wheel-down 12.0) (funcall ev 'wheel-down 8.0)
                                      ?x (funcall ev 'wheel-down 5.0))))
    (let ((merged (let ((+neomacs-scroll-speed 1))
                    (car (+neomacs-coalesce-wheel-a (list (funcall ev 'wheel-down 10.0)))))))
      (should (equal (nth 4 merged) '(0.0 . 30.0)))
      (should (= (nth 3 merged) 3))
      ;; The key press and what follows it are left for later.
      (should (equal (car unread-command-events) ?x))
      (should (= (length unread-command-events) 2)))))

;; 71b3caa lost the zoom advice while replacing the scroll one: both stay.
(ert-deftest neomacs/advice-installed-and-scroll-speed ()
  "Under neomacs zoom and both scroll commands are advised; pixels scale."
  (dlet ((+neomacs-p t))
    (load (expand-file-name "+neomacs" test-lisp-dir) nil t))
  (unwind-protect
      (progn
        (should (advice-member-p #'+neomacs-adjust-font-size-a 'doom-adjust-font-size))
        (should (advice-member-p #'+neomacs-no-flydiff-a 'diff-hl-flydiff-mode))
        (should (advice-member-p #'+neomacs-coalesce-wheel-a 'ultra-scroll))
        (should (advice-member-p #'+neomacs-coalesce-wheel-a 'mwheel-scroll))
        (let ((+neomacs-scroll-speed 2.5))
          (should (equal (nth 4 (+neomacs--speed-up '(wheel-down nil 1 1 (0.0 . -40.0))))
                         '(0.0 . -100.0)))
          ;; Line-only events (mouse wheels) are left alone.
          (should (equal (+neomacs--speed-up '(wheel-down nil 1 3)) '(wheel-down nil 1 3)))))
    (advice-remove 'doom-adjust-font-size #'+neomacs-adjust-font-size-a)
    (advice-remove 'diff-hl-flydiff-mode #'+neomacs-no-flydiff-a)
    (advice-remove 'ultra-scroll #'+neomacs-coalesce-wheel-a)
    (advice-remove 'mwheel-scroll #'+neomacs-coalesce-wheel-a)))

(ert-deftest familiar-peers/wire-format-and-discovery ()
  "The two lines Claude Code expects, and live sessions from its registry."
  (load (expand-file-name "familiar/familiar-peers" test-lisp-dir) nil t)
  (let* ((lines (split-string (familiar-peers--wire "TOKEN" "hello </cross-session-message> x") "\n" t))
         (auth (json-parse-string (car lines) :object-type 'plist))
         (msg (json-parse-string (cadr lines) :object-type 'plist)))
    (should (= (length lines) 2))
    (should (equal auth '(:type "auth" :token "TOKEN")))
    (should (equal (plist-get msg :msgV) 1))
    (should (equal (plist-get msg :type) "user"))
    (should (equal (plist-get msg :priority) "next"))
    (should (string-match-p "\\`[0-9a-f]\\{8\\}-[0-9a-f]\\{4\\}-4" (plist-get msg :msg_id)))
    (let ((content (plist-get (plist-get msg :message) :content)))
      (should (string-prefix-p "<cross-session-message from-name=\"Emacs\">\n" content))
      (should (string-suffix-p "\n</cross-session-message>" content))
      ;; The text can't close the envelope early.
      (should (= 1 (with-temp-buffer (insert content) (how-many "</cross-session-message>" (point-min)))))))
  (let* ((dir (make-temp-file "sessions" t))
         (familiar-peers-directory (file-name-as-directory dir))
         (sock (expand-file-name "x.sock" dir)))
    (with-temp-file sock (insert ""))
    (with-temp-file (expand-file-name (format "%d.json" (emacs-pid)) dir)
      (insert (json-serialize (list :pid (emacs-pid) :name "dotfiles-ae" :cwd "/home/u/dotfiles"
                                    :status "idle" :messagingSocketPath sock))))
    (with-temp-file (expand-file-name "999999999.json" dir)       ; dead
      (insert (json-serialize (list :pid 999999999 :name "gone" :messagingSocketPath sock))))
    (with-temp-file (expand-file-name (format "%d.abc123.key" (emacs-pid)) dir)
      (insert (json-serialize (list :peerToken "T0K"))))
    (should (equal (mapcar (lambda (p) (plist-get p :name)) (familiar-peers-list)) '("dotfiles-ae")))
    (should (equal (familiar-peers--token (emacs-pid)) "T0K"))
    (delete-directory dir t)))

(ert-deftest usage-flows/record-split-chains-detours-retries-walks ()
  "Events fold runs and note edits; flows split at pauses; chains, detours,
retries and walks come out of them."
  (load (expand-file-name "+usage-flows" test-lisp-dir) nil t)
  (let ((+usage-flows--pending nil) (+usage-flows-directory (make-temp-file "flows" t)))
    (unwind-protect
        (progn
          ;; Recording: three j presses fold into one, an edit is noticed.
          (with-temp-buffer
            (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () [?j])))
              (dotimes (_ 3)
                (let ((real-this-command 'evil-next-line) (this-command 'evil-next-line))
                  (+usage-flows--pre-h) (+usage-flows--post-h))))
            (let ((real-this-command 'self-insert-command) (this-command 'self-insert-command))
              (+usage-flows--pre-h) (insert "x") (+usage-flows--post-h)))
          (should (equal (mapcar (lambda (e) (list (nth 2 e) (nth 3 e) (nth 7 e))) (reverse +usage-flows--pending))
                         '((evil-next-line 3 nil) (self-insert-command 1 t))))
          (+usage-flows-save)
          (should (= (length (+usage-flows-events 1)) 2))
          ;; Analysis on synthetic events: (START END CMD N KEYS MODE PROJECT EDITED).
          (let* ((ev (lambda (time cmd &optional edited n) (list time time cmd (or n 1) nil 'org-mode nil edited)))
                 (events
                  (append
                   ;; The same chain five times, 20 s apart (five flows).
                   (cl-loop for k below 5 for t0 = (* k 20.0)
                            append (list (funcall ev t0 'magit-status) (funcall ev (+ t0 1) 'magit-stage)
                                         (funcall ev (+ t0 2) 'magit-commit-create)
                                         (funcall ev (+ t0 3) 'with-editor-finish t)))
                   ;; A detour: killed, then undone.
                   (list (funcall ev 200.0 'kill-line t) (funcall ev 200.5 'evil-undo t))
                   ;; A retry: find-file, cancelled, find-file again.
                   (list (funcall ev 300.0 'find-file) (funcall ev 301.0 'keyboard-quit) (funcall ev 303.0 'find-file))
                   ;; A walk: 20 moves, then an edit.
                   (list (funcall ev 400.0 'evil-next-line nil 20) (funcall ev 401.0 'evil-delete t))))
                 (flows (+usage-flows-split events)))
            (should (= (length flows) 8))
            (should (equal (car (car (+usage-flows-chains flows)))
                           '(magit-status magit-stage magit-commit-create with-editor-finish)))
            (should (= (nth 1 (car (+usage-flows-chains flows))) 5))
            (should (equal (car (+usage-flows-detours events)) '(kill-line . 1)))
            (should (equal (car (+usage-flows-retries events)) '(find-file . 1)))
            (should (= (car (car (+usage-flows-walks flows))) 20))
            (with-temp-buffer
              (cl-letf (((symbol-function '+usage-flows-events) (lambda (&optional _) events)))
                (+usage-flows-mode)
                (+usage-flows--render)
                (should (string-match-p "5×.*magit-status → magit-stage" (buffer-string)))
                (should (string-match-p "Long walks before an edit" (buffer-string)))
                (should (string-match-p "magit-status → magit-stage → magit-commit-create → with-editor-finish: 5 times"
                                        (+usage-flows-summary)))))))
      (delete-directory +usage-flows-directory t))))

(ert-deftest completion/files-newest-first-directories-first ()
  "File prompts list directories first, then newest first; remote ones
keep the default order; times are cached until a refresh."
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (let ((dir (file-name-as-directory (make-temp-file "ff" t))))
    (unwind-protect
        (progn
          (dolist (f '(("old.png" . 1000) ("new.png" . 3000) ("mid.png" . 2000)))
            (write-region "" nil (expand-file-name (car f) dir))
            (set-file-times (expand-file-name (car f) dir) (seconds-to-time (cdr f))))
          (make-directory (expand-file-name "sub" dir))
          (with-temp-buffer
            (cl-letf (((symbol-function 'minibuffer-contents-no-properties) (lambda () dir))
                      ((symbol-function 'vertico-sort-history-length-alpha) (lambda (l) (sort (copy-sequence l) #'string<))))
              (let ((minibuffer-completing-file-name t))
                (should (equal (+completion-sort-files-newest '("old.png" "../" "mid.png" "sub/" "new.png"))
                               '("sub/" "new.png" "mid.png" "old.png" "../")))
                ;; Cached: a newer time on disk doesn't reorder until refreshed.
                (set-file-times (expand-file-name "old.png" dir) (seconds-to-time 9000))
                (should (equal (car (+completion-sort-files-newest '("old.png" "new.png"))) "new.png"))
                (setq +completion--mtimes nil)
                (should (equal (car (+completion-sort-files-newest '("old.png" "new.png"))) "old.png")))
              ;; Remote: the default order.
              (cl-letf (((symbol-function 'minibuffer-contents-no-properties) (lambda () "/ssh:host:/tmp/")))
                (let ((minibuffer-completing-file-name t))
                  (should (equal (+completion-sort-files-newest '("b" "a")) '("a" "b")))))
              ;; /ssh: completes hosts in a local directory: their dates
              ;; are never asked for (that opened the connection).
              (cl-letf (((symbol-function 'minibuffer-contents-no-properties) (lambda () "/ssh:")))
                (let ((minibuffer-completing-file-name t) (+completion--mtimes nil) asked)
                  (require 'tramp)
                  (cl-letf* ((orig (symbol-function 'file-attributes))
                             ((symbol-function 'file-attributes)
                              (lambda (f &rest r) (when (file-remote-p f) (push f asked)) (apply orig f r))))
                    (+completion-sort-files-newest '("ssh:pi:" "ssh:inari:"))
                    (should-not asked)))))))
      (delete-directory dir t))))

(ert-deftest dired/newest-first-folders-first-not-for-github ()
  "Listings come newest first, folders first, sorted by ls; /github's
handler leaves -t out (a time per entry would be a call)."
  (load (expand-file-name "+gh-fs" test-lisp-dir) nil t)
  (should (equal (+gh-fs--without-t "-ahlt --group-directories-first") "-ahl --group-directories-first"))
  (should (equal (+gh-fs--without-t "-t -al") " -al"))
  (should (equal (+gh-fs--without-t '("-lt" "--time-style=iso")) '("-l" "--time-style=iso")))
  (require 'dired)
  (load (expand-file-name "+dired" test-lisp-dir) nil t)
  (should (equal dired-listing-switches "-ahlt --group-directories-first"))
  (let ((dir (file-name-as-directory (make-temp-file "dired" t))))
    (unwind-protect
        (progn
          (dolist (f '(("old.txt" . 1000) ("new.txt" . 3000)))
            (write-region "" nil (expand-file-name (car f) dir))
            (set-file-times (expand-file-name (car f) dir) (seconds-to-time (cdr f))))
          (make-directory (expand-file-name "zdir" dir))
          (set-file-times (expand-file-name "zdir" dir) (seconds-to-time 500))
          (with-current-buffer (dired-noselect dir)
            (unwind-protect
                (let ((names (save-excursion
                               (goto-char (point-min))
                               (cl-loop until (eobp)
                                        for f = (dired-get-filename 'no-dir t)
                                        when (and f (not (member f '("." ".."))))
                                        collect f
                                        do (forward-line 1)))))
                  (should (equal names '("zdir" "new.txt" "old.txt"))))
              (kill-buffer))))
      (delete-directory dir t))))

(ert-deftest themes/loading-one-disables-the-others ()
  "After theme A, loading theme B leaves only B enabled (A's faces gone)."
  (load (expand-file-name "+themes" test-lisp-dir) nil t)
  (let* ((dir (make-temp-file "themes" t))
         (custom-theme-load-path (list dir))
         (custom-enabled-themes custom-enabled-themes))
    (unwind-protect
        (progn
          (dolist (spec '(("claude-a" . "#000000") ("claude-b" . "#ffffff")))
            (with-temp-file (expand-file-name (concat (car spec) "-theme.el") dir)
              (insert (format "(deftheme %s)\n(custom-theme-set-faces '%s '(claude-test-face ((t :background %S))))\n(provide-theme '%s)\n"
                              (car spec) (car spec) (cdr spec) (car spec)))))
          (defface claude-test-face '((t)) "A face for this test.")
          (load-theme 'claude-a t)
          (load-theme 'claude-b t)
          (should (memq 'claude-b custom-enabled-themes))
          (should-not (memq 'claude-a custom-enabled-themes))
          (should (equal (face-attribute 'claude-test-face :background nil t) "#ffffff")))
      (mapc #'disable-theme (seq-filter (lambda (th) (memq th '(claude-a claude-b))) custom-enabled-themes))
      (delete-directory dir t))))

(ert-deftest org-links/complete-types-and-paths-newest-first ()
  "After [[ link types complete; in [[file: and bare file: links paths do,
relative to the Org file, folders first then newest first."
  (require 'org)
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "orglinks" t)))
         (org (expand-file-name "notes.org" dir)))
    (unwind-protect
        (progn
          (dolist (f '(("old.png" . 1000) ("new.png" . 3000) ("shots/a.png" . 2000) ("shots/b.png" . 4000)))
            (make-directory (file-name-directory (expand-file-name (car f) dir)) t)
            (write-region "" nil (expand-file-name (car f) dir))
            (set-file-times (expand-file-name (car f) dir) (seconds-to-time (cdr f))))
          (with-current-buffer (find-file-noselect org)
            (unwind-protect
                (cl-flet ((cands (text)
                            (erase-buffer) (insert text)
                            (pcase-let* ((`(,beg ,end ,table . ,_) (+org-links-capf))
                                         (str (buffer-substring-no-properties beg end))
                                         (all (all-completions str table))
                                         (sort (alist-get 'display-sort-function
                                                          (and (functionp table)
                                                               (cdr (funcall table str nil 'metadata))))))
                              (if sort (funcall sort all) all))))
                  (should (equal (seq-remove (lambda (c) (member c '("./" "../"))) (cands "See [[file:"))
                                 '("shots/" "new.png" "old.png")))
                  (should (equal (cands "Bare file:shots/") '("b.png" "a.png" "../")))
                  (should (member "file:" (cands "[[fi"))))
              (set-buffer-modified-p nil)
              (kill-buffer))))
      (delete-directory dir t))))

(ert-deftest themes/doom-colors-only-under-doom-themes-and-cursor-reset ()
  "doom-color specs apply only while a doom theme is on; loading a theme
forgets the frames' cursor color first."
  (load (expand-file-name "+themes" test-lisp-dir) nil t)
  (let ((custom-enabled-themes '(modus-operandi)))
    (should-not (+themes-doom-p)))
  (let ((custom-enabled-themes '(doom-modus-vibrant-light)))
    (should (+themes-doom-p)))
  (let ((custom-enabled-themes nil))
    (should-not (+themes-doom-p)))
  (set-face-attribute 'cursor (selected-frame) :background "#123456")
  (cl-letf (((symbol-function 'disable-theme) #'ignore))
    (+themes-only-one-a 'some-theme))
  (should (eq (face-attribute 'cursor :background (selected-frame)) 'unspecified))
  (should (memq #'+themes-cursor-h enable-theme-functions)))

(ert-deftest org-slash/c-spc-with-nothing-typed ()
  "With nothing typed C-SPC offers what fits: keywords after a heading's
stars, tags later in a heading, the /commands (without /) in prose."
  (require 'org)
  (load (expand-file-name "+org-slash" test-lisp-dir) nil t)
  (with-temp-buffer
    (org-mode)
    (insert "* Groceries :shop:\n* ")
    (pcase-let ((`(,_ ,_ ,cands . ,_) (+org-slash-empty-capf)))
      (should (member "TODO " cands)) (should (member "[#A] " cands)))
    (insert "Next thing ")
    (pcase-let ((`(,_ ,_ ,cands . ,_) (+org-slash-empty-capf)))
      (should (member ":shop:" cands)))
    (insert "\n\nSome text ")
    (pcase-let ((`(,beg ,_ ,cands . ,props) (+org-slash-empty-capf)))
      (should (member "check" cands))
      ;; Picking one inserts what it names, not the name.
      (goto-char beg) (insert "check")
      (funcall (plist-get props :exit-function) "check" 'finished)
      (should-not (string-match-p "Some text check" (buffer-string))))
    ;; Something typed: not this capf's turn.
    (insert "wor")
    (should-not (+org-slash-empty-capf))))

(ert-deftest completion/c-spc-with-nothing-typed-ranks-words-and-the-menu ()
  "inbox: C-SPC with no input offered only the / menu.  Now words that fit
come too: what followed the previous word first, then this section's
words, the menu after them mid-line (first on an empty line); among
equals, what was picked more often; the dictionaries as you type."
  (require 'org)
  (load (expand-file-name "+org-slash" test-lisp-dir) nil t)
  (skip-unless (require 'cape nil t))   ; not in CI's Emacs
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (let ((+completion--picks (make-hash-table :test #'equal))
        (+completion--picks-dirty nil)
        (dict (make-temp-file "dict")))
    (with-temp-file dict (insert "parsimony\nparser\nzebra\n"))
    (unwind-protect
        (with-temp-buffer
          (org-mode)
          (insert "* Notes\nThe parser reads tokens.  The parser builds trees.\nThe parser ")
          (pcase-let* ((`(,beg ,end ,table . ,props) (+completion-empty-capf))
                       (cands (all-completions "" table))
                       (pos (lambda (c) (seq-position cands c))))
            (should (= beg end (point)))
            ;; After "parser": what followed it, first.
            (should (equal (seq-take cands 2) '("reads" "builds")))
            ;; This section's words before the / menu mid-line.
            (should (< (funcall pos "tokens") (funcall pos "check")))
            (should (string-match-p "after “parser” ×1" (funcall (plist-get props :annotation-function) "reads")))
            ;; Picked often: first among equals.
            (dotimes (_ 3) (funcall (plist-get props :exit-function) "builds" 'finished))
            (should (= 3 (gethash "builds" +completion--picks))))
          (pcase-let* ((`(,_ ,_ ,table . ,props) (+completion-empty-capf)))
            (should (equal (seq-take (all-completions "" table) 2) '("builds" "reads")))
            (should (string-match-p "picked ×3" (funcall (plist-get props :annotation-function) "builds")))
            ;; Typed "pa": the dictionaries join, after the buffer's words.
            (let ((cape-dict-file dict))
              (should (equal (all-completions "pa" table) '("parser" "parsimony")))))
          ;; On an empty line the menu leads.
          (insert "\n\n")
          (pcase-let* ((`(,_ ,_ ,table . ,_) (+completion-empty-capf))
                       (cands (all-completions "" table)))
            (should (< (seq-position cands "check") (seq-position cands "tokens"))))
          ;; Mid-word: not this capf's turn.
          (insert "wor")
          (should-not (+completion-empty-capf)))
      (delete-file dict))))

(ert-deftest completion/file-preview-shows-follows-and-cleans-up ()
  "C-SPC in a file prompt shows the selected file in a side window and
follows the selection; closing it removes the window and the buffers it
opened (not ones already open)."
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "preview" t)))
         (a (expand-file-name "a.txt" dir)) (b (expand-file-name "b.txt" dir))
         (cand a))
    (write-region "first" nil a) (write-region "second" nil b)
    (unwind-protect
        (with-temp-buffer
          (cl-letf (((symbol-function 'vertico--candidate) (lambda (&optional _) cand)))
            (let ((minibuffer-completing-file-name t))
              (+completion/preview-dwim)
              (should +completion--preview)
              (should (window-live-p +completion--preview-window))
              (should (equal (with-current-buffer (window-buffer +completion--preview-window) (buffer-string)) "first"))
              ;; Following the selection.
              (setq cand b) (+completion--preview-follow-h)
              (should (equal (with-current-buffer (window-buffer +completion--preview-window) (buffer-string)) "second"))
              (let ((win +completion--preview-window))
                (+completion/preview-dwim)    ; off: cleaned up
                (should-not (window-live-p win)))
              (should-not (find-buffer-visiting a))
              (should-not (find-buffer-visiting b)))))
      (delete-directory dir t))))

(ert-deftest org-links/link-shown-as-written-while-point-is-on-it ()
  "A descriptive link shows its target while point is on it, and hides it
again once point has left."
  (require 'org)
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (with-temp-buffer
    (org-mode)
    (setq-local org-link-descriptive t)
    (insert "See [[https://example.org][Site]] here.")
    (font-lock-ensure)
    (let ((target (save-excursion (goto-char (point-min)) (search-forward "example") (1- (point)))))
      (should (invisible-p target))
      (goto-char (point-min)) (search-forward "Si")
      (+org-links-reveal-h)
      (should-not (invisible-p target))
      ;; Moving within the link: it stays shown.
      (goto-char target) (+org-links-reveal-h)
      (should-not (invisible-p target))
      ;; Leaving it: hidden again (once re-fontified).
      (goto-char (point-max)) (+org-links-reveal-h)
      (font-lock-ensure)
      (should (invisible-p target)))))

(ert-deftest org-links/ret-previews-described-image-links-too ()
  "On a link, Doom's region call to org-link-preview also previews links
with a description (C-u 1); elsewhere and with an argument nothing changes."
  (require 'org)
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (with-temp-buffer
    (org-mode)
    (insert "Text [[file:shot.png][a description]] and more.")
    (goto-char (point-min)) (search-forward "a desc")
    (should (equal (+org-links-preview-described-a '(nil 6 40)) '(1 6 40)))
    (should (equal (+org-links-preview-described-a '((4) 6 40)) '((4) 6 40)))
    (goto-char (point-max))
    (should (equal (+org-links-preview-described-a '(nil 6 40)) '(nil 6 40)))))

(ert-deftest themes/audit-finds-leftovers-and-unreadable-faces ()
  "The audit reports a face still at its pre-switch color though its spec
says otherwise, and faces under readable contrast; the dim and tint
helpers stop at 4.5:1."
  (load (expand-file-name "+themes" test-lisp-dir) nil t)
  (cl-letf (((symbol-function 'doom-blend)       ; linear, as doom-themes'
             (lambda (a b alpha)
               (apply #'format "#%02x%02x%02x"
                      (cl-mapcar (lambda (x y) (round (* 255 (+ (* alpha x) (* (- 1 alpha) y)))))
                                 (+themes--rgb a) (+themes--rgb b))))))
    (let ((dim (+themes-dim "#000000" "#ffffff")))
      (should (<= 4.5 (+themes-contrast dim "#ffffff") 5.2)))
    (let ((tint (+themes-tint "#0000ff" "#ffffff" "#000000" 0.9)))
      (should (>= (+themes-contrast "#000000" tint) 4.5))))
  (defface claude-audit-face '((t)) "A face for this test.")
  (set-face-attribute 'claude-audit-face (selected-frame) :foreground "#eeeeee" :background "#ffffff")
  (let ((+themes--before (make-hash-table :test #'eq))
        (+themes-audit-faces '(claude-audit-face))
        (custom-enabled-themes nil))
    (puthash 'claude-audit-face (cons "#eeeeee" "#ffffff") +themes--before)
    (cl-letf (((symbol-function '+themes--spec-attr)
               (lambda (face attr _frame) (and (eq face 'claude-audit-face) (eq attr :foreground) "#000000"))))
      (let ((found (+themes-audit-findings)))
        (should (cl-find "claude-audit-face :foreground" found :key #'cadr :test #'equal))
        (should (cl-find-if (lambda (f) (and (eq (car f) 'error) (equal (cadr f) "claude-audit-face"))) found))
        ;; Changed by the switch: not a leftover.
        (puthash 'claude-audit-face (cons "#111111" "#ffffff") +themes--before)
        (should-not (cl-find "claude-audit-face :foreground" (+themes-audit-findings) :key #'cadr :test #'equal))))))

(ert-deftest themes/audit-finds-colors-that-lost-their-meaning ()
  "A mark drawn in the text's color, or two marks of one group in the same
color, are reported (black diff-hl bars passed the contrast check)."
  (load (expand-file-name "+themes" test-lisp-dir) nil t)
  (defface claude-mark-a '((t)) "A face for this test.")
  (defface claude-mark-b '((t)) "A face for this test.")
  (defface claude-mark-c '((t)) "A face for this test.")
  (set-face-attribute 'default (selected-frame) :foreground "#000000" :background "#ffffff")
  (set-face-attribute 'claude-mark-a (selected-frame) :foreground "#000000")
  (set-face-attribute 'claude-mark-b (selected-frame) :foreground "#00aa00")
  (set-face-attribute 'claude-mark-c (selected-frame) :foreground "#00aa00")
  (let ((+themes-audit-meaning '((claude-mark-a claude-mark-b claude-mark-c)))
        (+themes-audit-faces nil) (+themes--before nil) (custom-enabled-themes nil))
    (let ((found (mapcar #'cadr (+themes-audit-findings))))
      (should (member "claude-mark-a" found))   ; the text's color
      (should (member "claude-mark-c" found))   ; same as b
      (should-not (member "claude-mark-b" found)))))

(ert-deftest org-links/markup-stays-shown-while-editing-it ()
  "Markers of =verbatim= and a link's target stay shown while point is in
them, also after typing there refontifies the line."
  (require 'org)
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (with-temp-buffer
    (org-mode)
    (setq-local org-hide-emphasis-markers t org-link-descriptive t)
    (insert "Text =verb= and [[https://example.org][Site]] end.")
    (font-lock-ensure)
    (let ((marker (save-excursion (goto-char (point-min)) (search-forward "=") (1- (point)))))
      (should (invisible-p marker))
      (goto-char (1+ (+ marker 2))) (+org-links-reveal-h)
      (should-not (invisible-p marker))
      ;; Typing inside: refontified, and still shown.
      (insert "x") (font-lock-flush) (font-lock-ensure)
      (should-not (invisible-p marker))
      ;; Into the link, editing its description.
      (search-forward "Si") (+org-links-reveal-h)
      (insert "y") (font-lock-flush) (font-lock-ensure)
      (should-not (invisible-p (save-excursion (search-backward "example"))))
      ;; The verbatim, left, is hidden again.
      (should (invisible-p marker)))))

(ert-deftest org-links/insert-ret-inside-a-link-acts-on-it ()
  "In insert state RET inside a link does what normal state's does; at the
link's end it breaks the line as before."
  (require 'org)
  (load (expand-file-name "+org-links" test-lisp-dir) nil t)
  (with-temp-buffer
    (org-mode)
    (insert "B [[file:x.png][a shot]] end")
    (let (acted)
      (cl-letf (((symbol-function '+org/dwim-at-point) (lambda (&rest _) (setq acted t))))
        (goto-char (point-min)) (search-forward "a sh")
        (+org-links-return-a (lambda () (insert "\n")))
        (should acted)
        (should-not (string-search "\n" (buffer-string)))
        (setq acted nil)
        (goto-char (point-max))
        (+org-links-return-a (lambda () (insert "\n")))
        (should-not acted)
        (should (string-suffix-p "end\n" (buffer-string)))))))

(ert-deftest completion/org-file-links-put-the-directory-first ()
  "In Org's file-link prompt ./ comes first (RET links the directory); a
directory taken that way loses its /./."
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (let ((dir (file-name-as-directory (make-temp-file "dirfirst" t))))
    (unwind-protect
        (progn
          (write-region "" nil (expand-file-name "newest.org" dir))
          (with-temp-buffer
            (cl-letf (((symbol-function 'minibuffer-contents-no-properties) (lambda () dir)))
              (let ((minibuffer-completing-file-name t))
                (should (equal (car (+completion-sort-files-newest '("newest.org" "./" "../"))) "newest.org"))
                (let ((+completion-directory-first t))
                  (should (equal (car (+completion-sort-files-newest '("newest.org" "./" "../"))) "./")))))))
      (delete-directory dir t)))
  (should (equal (+completion--directory-first-a (lambda () "file:~/Pictures/Screenshots/./")) "file:~/Pictures/Screenshots/"))
  (should (equal (+completion--directory-first-a (lambda () "file:./")) "file:./")))

(ert-deftest org-capture/one-template-per-key-into-the-inbox ()
  "Ours replace Doom's personal templates (t n j took two keys each), Doom's
project groups and packages' templates stay; ours go to the inbox, the
journal to the daily note."
  (require 'org)
  (with-temp-buffer
    (insert-file-contents (expand-file-name "+org-power.el" test-lisp-dir))
    (goto-char (point-min)) (search-forward "(defvar +org-capture-inbox") (beginning-of-line)
    (let ((end (save-excursion (search-forward "(defun +org-capture--merge") (forward-sexp) (point))))
      (while (< (point) end) (eval (read (current-buffer)) t))))
  (let* ((doom '(("t" "Personal todo") ("n" "Personal notes") ("j" "Journal")
                 ("p" "Templates for projects") ("pt" "Project-local todo") ("V" "Vellumory feedback")))
         (keys (mapcar #'car (+org-capture--merge doom))))
    (should (equal keys (delete-dups (copy-sequence keys))))
    (should (member "pt" keys)) (should (member "V" keys))
    (should (equal (nth 1 (assoc "t" (+org-capture--merge doom))) "TODO"))
    ;; One inbox for everything: no separate template for agents' tasks.
    (should-not (assoc "a" (+org-capture--merge doom)))
    ;; Text typed right before a tag swallows it.
    (should-not (cl-some (lambda (tp) (and (stringp (nth 4 tp)) (string-match-p "%\\? *:[a-z]+:" (nth 4 tp)))) +org-capture-templates))
    (should (cl-every (lambda (tp) (or (not (nth 3 tp)) (equal (nth 3 tp) '(file +org-capture-inbox))
                                       (equal (car tp) "j")))
                      +org-capture-templates))
    (let ((org-directory (file-name-as-directory (make-temp-file "vault" t))))
      (unwind-protect
          (let* ((file (+org-capture-daily-file))
                 (text (lambda () (with-temp-buffer (insert-file-contents file) (buffer-string))))
                 (first (funcall text)))
            (should (string-match-p "/roam/daily/[0-9-]+\\.org\\'" file))
            (should (string-match-p "\\`:PROPERTIES:\n:ID: .*\n:END:\n#\\+title: " first))
            ;; Made once: a second capture finds it as it is.
            (should (equal (+org-capture-daily-file) file))
            (should (equal (funcall text) first)))
        (delete-directory org-directory t)))))

(ert-deftest org-graph/a-graph-has-settings-of-its-own ()
  "`+vault/graph' opens by headings without changing what `+org/graph' shows."
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-graph-menu" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "graph-own" t)))
         (+org-graph-options-file (expand-file-name "options.eld" dir))
         (+org-graph-options nil))
    (unwind-protect
        (with-temp-buffer
          (should (eq 'notes (+org-graph-get 'level)))
          (setq +org-graph--own (list (cons 'level 'headings)))
          (should (eq 'headings (+org-graph-get 'level)))
          ;; Changed there, it is changed there only: nothing is remembered.
          (+org-graph-set 'level 'notes)
          (should (eq 'notes (+org-graph-get 'level)))
          (should (equal '((level . notes)) +org-graph--own))
          (should-not (assq 'level +org-graph-options))
          ;; Another graph has what was remembered.
          (with-temp-buffer
            (+org-graph-set 'level 'headings)
            (should (eq 'headings (+org-graph-get 'level))))
          (should (eq 'headings (cdr (assq 'level +org-graph-options))))
          (should (eq 'notes (+org-graph-get 'level)))
          (should (commandp '+vault/graph)))
      (delete-directory dir t))))

(ert-deftest org-graph/headings-are-nodes-of-their-own ()
  "Read by headings, a link leaves the heading it is written under and arrives
at the heading meant: by id, by *Heading, by #custom-id, by words, by roam:."
  (require 'org)
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-graph-menu" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "graph-headings" t)))
         (harbour (expand-file-name "harbour.org" dir)) (ropes (expand-file-name "ropes.org" dir))
         (org-todo-keywords '((sequence "TODO(t)" "|" "DONE(d)")))
         (+org-graph--scans (make-hash-table :test #'equal)) (+org-graph--heading-scans (make-hash-table :test #'equal))
         (+org-graph--named (make-hash-table :test #'equal)))
    (unwind-protect
        (progn
          (write-region (concat "#+title: Harbour\n#+filetags: :sea:\n\nIt has [[file:ropes.org][ropes]].\n\n"
                                "* TODO Mend the nets [1/2]   :work:\n:PROPERTIES:\n:ID: nets-1\n:END:\n"
                                "See [[file:ropes.org::*Splicing][how]] and [[*Tide table]] and [[file:chart.png]].\n"
                                "** DONE Buy twine\n[[id:knot-1][the bowline]], not [[https://example.org][the web]].\n"
                                "* Tide table\n:PROPERTIES:\n:CUSTOM_ID: tides\n:END:\nHigh water at six.\n"
                                "* Nothing here\nPlain words and [[file:chart.png][a chart]].\n")
                        nil harbour nil 'quiet)
          (write-region (concat "#+title: Ropes\n* Knots\n** Bowline\n:PROPERTIES:\n:ID: knot-1\n:END:\n"
                                "Back to [[file:harbour.org::#tides][the tides]] and [[roam:Harbour]].\n"
                                "* Splicing\nLong work. [[Knots]] first.\n")
                        nil ropes nil 'quiet)
          (cl-letf (((symbol-function '+org-graph--ids) (lambda () (make-hash-table :test #'equal))))
            (let* ((g (+org-graph-read-headings dir)) (nodes (car g))
                   (key (lambda (file what) (concat file "::" what)))
                   (nets (funcall key harbour "nets-1")) (twine (funcall key harbour "*Mend the nets / Buy twine"))
                   (tides (funcall key harbour "*Tide table")) (knots (funcall key ropes "*Knots"))
                   (bowline (funcall key ropes "knot-1")) (splicing (funcall key ropes "*Splicing")))
              ;; Each kind of link arrives at its heading.
              (dolist (edge (list (cons harbour ropes) (cons nets splicing) (cons nets tides) (cons twine bowline)
                                  (cons bowline tides) (cons bowline harbour) (cons splicing knots)))
                (should (member edge (cdr g))))
              ;; A heading with a picture only is no node; its note has the picture.
              (should-not (gethash (funcall key harbour "*Nothing here") nodes))
              (should (member (cons harbour (expand-file-name "chart.png" dir)) (cdr g)))
              (should (= 6 (cl-count 'heading (hash-table-values nodes) :key (lambda (n) (plist-get n :kind)))))
              ;; What a heading says of itself.
              (let ((node (gethash nets nodes)))
                (should (equal (plist-get node :title) "Mend the nets"))
                (should (equal (plist-get node :state) "TODO"))
                (should (equal (plist-get node :tags) '("work")))
                (should (equal (plist-get node :parent) harbour))
                (should (= 1 (plist-get node :open))))
              (should (equal (plist-get (gethash twine nodes) :parent) nets))
              (should (equal (plist-get (gethash twine nodes) :state) "DONE"))
              (should (equal (plist-get (gethash bowline nodes) :parent) knots))
              ;; Where one is, and what is around a heading.
              (should (equal (+org-graph-heading-at g harbour 11) twine))
              (should (equal (+org-graph-heading-at g harbour 18) harbour))
              (should (= 7 (hash-table-count (car (+org-graph-local g bowline 1)))))
              (should (gethash twine (car (+org-graph-local g nets 0))))
              ;; Only one kind of link to headings.
              (let ((by-id (cdr (+org-graph-read-headings dir 'id))) (by-text (cdr (+org-graph-read-headings dir 'text))))
                (should (member (cons twine bowline) by-id))
                (should-not (member (cons nets splicing) by-id))
                (should (member (cons nets splicing) by-text))
                (should-not (member (cons twine bowline) by-text)))
              ;; The picture: headings hang on what they are under, and count no link.
              (with-temp-buffer
                (let* ((+org-graph-options '((level . headings) (color . state))) (+org-graph-options-file (expand-file-name "options" dir))
                       (+org-graph--places (make-hash-table :test #'equal)) (easel-ways '(svg)) (+org-graph-directory dir)
                       (v (+org-graph--make-view :all g :whole t :mentions-known nil :picture (easel-insert 400 300))))
                  (setq +org-graph--view v)
                  (+org-graph--build v)
                  (should (= 8 (+gv-n v)))
                  (should (= 6 (cl-count t (append (+gv-tree v) nil))))
                  (let ((i (gethash nets (+gv-index v))))
                    (should (= 2 (aref (+gv-degree v) i)))
                    (should (string-match-p "TODO · in Harbour · #work · 3 links out, 0 in" (+org-graph--facts v i))))
                  (should (equal (mapcar #'cadr (+gv-legend v)) '("DONE" "TODO" "other")))
                  (dotimes (_ 30) (+org-graph--step v))
                  (+org-graph--look-at-all v) (+org-graph--project v) (+org-graph--choose-labels v) (+org-graph--draw v)
                  (should (string-match-p "2 notes, 6 headings, 7 links" (+org-graph--header v)))
                  ;; Words are found in the heading they stand under.
                  (should (equal (+org-graph--search v "high water") (list harbour tides)))
                  ;; A link from a heading goes to the end of its own text, to a heading by its ID.
                  (+org-graph-link tides bowline "Bowline")
                  (with-temp-buffer
                    (insert-file-contents harbour)
                    (should (string-match-p "High water at six\\.\n\nRelated: \\[\\[id:knot-1\\]\\[Bowline\\]\\]\n\\* Nothing here" (buffer-string))))
                  (with-current-buffer (find-file-noselect harbour) (revert-buffer t t) (org-mode))
                  (+org-graph-tag tides "moon")
                  (with-temp-buffer
                    (insert-file-contents harbour)
                    (should (string-match-p "^\\* Tide table[ \t]+:moon:$" (buffer-string))))
                  (easel-remove (+gv-picture v))))))
          (when-let* ((b (get-file-buffer harbour))) (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest org-graph/reads-links-cuts-locally-settles-and-draws ()
  "The vault's notes and file:/id: links; the neighbourhood of a note; the
notes settle apart; each is painted, found under the mouse and changed."
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-graph-menu" test-lisp-dir) nil t)
  (let ((dir (file-name-as-directory (make-temp-file "vault" t))))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "roam" dir))
          (write-region "#+title: Home\n[[file:a.org][A]] and [[file:roam/b.org]] and [[file:shot.png]]\n" nil (expand-file-name "home.org" dir))
          (write-region "#+title: A\n[[file:roam/b.org][B]]\n" nil (expand-file-name "a.org" dir))
          (write-region "#+title: B\nback to [[id:home-id][home]]\n" nil (expand-file-name "roam/b.org" dir))
          (write-region "#+title: Alone\nno links\n" nil (expand-file-name "alone.org" dir))
          (cl-letf (((symbol-function '+org-graph--ids)
                     (lambda () (let ((h (make-hash-table :test #'equal)))
                                  (puthash "home-id" (expand-file-name "home.org" dir) h) h))))
            (let* ((g (+org-graph-read dir))
                   (home (expand-file-name "home.org" dir)) (b (expand-file-name "roam/b.org" dir)))
              (should (= (hash-table-count (car g)) 5))            ; 4 notes + the png
              (should (equal (plist-get (gethash b (car g)) :group) "roam"))
              (should (member (cons b home) (cdr g)))             ; the id: link
              (let ((local (+org-graph-local g home 1)))
                (should (= (hash-table-count (car local)) 3))     ; home, a, b; not alone, not the png
                (should (= (hash-table-count (car (+org-graph-local g home 1 t))) 4)))
              (with-temp-buffer
                (let* ((+org-graph-options nil) (+org-graph--places (make-hash-table :test #'equal)) (easel-ways '(svg))
                       (v (+org-graph--make-view :all g :whole t :center home :mentions-known (+org-graph-mentions g)
                                                 :picture (easel-insert 400 300)))
                       (number (lambda (name) (gethash (expand-file-name name dir) (+gv-index v))))
                       ;; `setf' would need the structure when this file is read.
                       (put (lambda (slot value) (aset v (cl-struct-slot-offset '+org-graph-view slot) value))))
                  (setq +org-graph--view v)
                  (+org-graph--build v)
                  (should (= (+gv-n v) 4))                          ; files only when asked for
                  (dotimes (_ 200) (+org-graph--step v))
                  (+org-graph--look-at-all v)
                  (+org-graph--project v)
                  (dotimes (i 4)
                    (should (and (< 0 (aref (+gv-sx v) i) 1600) (< 0 (aref (+gv-sy v) i) 1200)))
                    ;; Nothing lies on another: the mouse finds each.
                    (should (eq i (+org-graph--at v (aref (+gv-sx v) i) (aref (+gv-sy v) i)))))
                  (+org-graph--choose-labels v)
                  (+org-graph--draw v)
                  (let ((svg (image-property (easel-picture-image (+gv-picture v)) :data)))
                    (dolist (name '("Home" "A" "B" "Alone")) (should (string-search (concat ">" name "</text>") svg))))
                  ;; B links back to Home: a way from A leads there.
                  (should (= 2 (length (+org-graph--way v (expand-file-name "a.org" dir) home))))
                  (should-not (+org-graph--way v (expand-file-name "alone.org" dir) home))
                  (should (funcall number "alone.org"))
                  ;; Two frames are never the same image to Emacs' cache.
                  (let ((before (easel-picture-image (+gv-picture v)))) (+org-graph--draw v) (should-not (eq before (easel-picture-image (+gv-picture v)))))
                  ;; As it was on a day before all notes: nothing yet.
                  (funcall put 'until 1) (+org-graph--build v) (should (= 0 (+gv-n v)))
                  (funcall put 'until nil) (+org-graph--build v) (should (= 4 (+gv-n v)))
                  ;; Without a picture it is a list, and choosing goes to the line.
                  (let ((picture (+gv-picture v)))
                    (funcall put 'picture nil)
                    (+org-graph--list v)
                    (+org-graph--choose v (funcall number "alone.org"))
                    (should (equal (+org-graph--listed) (expand-file-name "alone.org" dir)))
                    (funcall put 'picture picture))
                  ;; A tag, a second one, the same again; a link at the end, twice.
                  (let ((a (expand-file-name "a.org" dir)) (make-backup-files nil))
                    (+org-graph-tag a "x") (+org-graph-tag a "y") (+org-graph-tag a "y")
                    (+org-graph-link a home "Home") (+org-graph-link a b "B")
                    (should (equal (with-temp-buffer (insert-file-contents a) (buffer-string))
                                   "#+title: A\n#+filetags: :x:y:\n[[file:roam/b.org][B]]\n\nRelated: [[file:home.org][Home]], [[file:roam/b.org][B]]\n"))
                    (kill-buffer (find-buffer-visiting a))))))))
      (delete-directory dir t))))

(ert-deftest easel/paints-each-shape-and-refuses-nonsense ()
  "Every shape is there in the SVG, well formed; the module, where it is built,
paints a file of the right size and signals an error on a bad list."
  (load (expand-file-name "easel/easel" test-lisp-dir) nil t)
  (let ((s (easel-shapes)) (red #xffff0000))
    (easel-rect s 0 0 400 400 0 #xff000000)
    (easel-line s 0 0 40 40 4 red) (easel-dash s 0 40 40 0 4 red)
    (easel-circle s 200 200 20 #x80ff0000) (easel-ring s 200 200 40 4 red)
    (easel-text s 200 300 48 red 5 #xff000000 "<A & ü>") (easel-triangle s 0 0 40 0 40 40 red)
    (let ((svg (easel-svg s 100 100)))
      (dolist (part '("<rect" "<line" "stroke-dasharray" "<circle" "fill-opacity=\"0.50\"" "<text" "<path" "&lt;A &amp; "))
        (should (string-search part svg)))
      (when (libxml-available-p)
        (with-temp-buffer (insert svg) (should (eq 'svg (car (libxml-parse-xml-region (point-min) (point-max))))))))
    (when (memq 'ppm (list (easel--way)))
      (let ((file (make-temp-file "easel" nil ".ppm")))
        (unwind-protect
            (progn
              (easel--ppm file 100 100 (substring (easel-shapes-items s) 0 (easel-shapes-end s)))
              (should (< 30000 (file-attribute-size (file-attributes file)) 30100))
              (dolist (bad '([4 1] [99 1 2 3] [4 a b c d] [6 1 2 3 4 5 6 7]))
                (should-error (easel--ppm file 100 100 bad))))
          (delete-file file))))
    (easel-clear s)
    (should (= 0 (easel-shapes-end s)))))

(ert-deftest easel/stage-camera-and-hands ()
  "What is under the mouse stays there when the stage comes nearer, the limits
hold, all of it fits, and the nearer of two things is the one pointed at."
  (load (expand-file-name "easel/easel" test-lisp-dir) nil t)
  (load (expand-file-name "easel/easel-stage" test-lisp-dir) nil t)
  (with-temp-buffer
    (let* ((things (list (list 'a 0.0 0.0 10.0) (list 'b 100.0 50.0 10.0) (list 'dot 104.0 50.0 0.5)))
           (drawn 0)
           (stage (easel-stage-insert 400 300 :items (lambda (_) things)
                                      :draw (lambda (_stage _shapes) (cl-incf drawn))))
           (near (lambda (a b) (< (abs (- a b)) 1e-6))))
      (should (eq stage (get-text-property (point-min) 'easel-stage)))
      (goto-char (point-min))
      (should (eq stage (easel-stage--of)))
      ;; The place under a pixel is the same before and after.
      (easel-stage-zoom-by stage 2.0 0 0)
      (easel-stage-pan stage 30.0 -12.0)
      (let ((before (easel-stage-world stage 123 77)))
        (easel-stage-zoom-by stage 1.7 123 77)
        (let ((after (easel-stage-world stage 123 77)))
          (should (funcall near (car before) (car after)))
          (should (funcall near (cdr before) (cdr after))))
        (should (funcall near 3.4 (easel-stage-zoom stage))))
      ;; World to screen and back, in quarters of a pixel.
      (let ((w (easel-stage-world stage 200 100)))
        (should (= 800 (easel-stage-x stage (car w))))
        (should (= 400 (easel-stage-y stage (cdr w)))))
      (should (= 1 (easel-stage-length stage 0.0)))
      ;; No nearer than the most, no further than the least.
      (easel-stage-zoom-by stage 1e9)
      (should (funcall near (easel-stage-most stage) (easel-stage-zoom stage)))
      (easel-stage-zoom-by stage 1e-12)
      (should (funcall near (easel-stage-least stage) (easel-stage-zoom stage)))
      ;; All of it: every thing inside, the box in the middle.
      (should (equal '(-10.0 -10.0 110.0 60.0) (easel-stage-bounds stage)))
      (easel-stage-fit stage)
      (should (> drawn 0))
      (pcase-dolist (`(,_ ,x ,y ,r) things)
        (should (<= 0 (/ (easel-stage-x stage (- x r)) 4) (/ (easel-stage-x stage (+ x r)) 4) 400))
        (should (<= 0 (/ (easel-stage-y stage (- y r)) 4) (/ (easel-stage-y stage (+ y r)) 4) 300)))
      (let ((middle (easel-stage-world stage 200 150)))
        (should (funcall near 50.0 (car middle)))
        (should (funcall near 25.0 (cdr middle))))
      ;; Pointing: on a thing, beside all, and of two the nearer; a dot is as
      ;; wide as a fingertip.
      (let ((px (lambda (x) (/ (easel-stage-x stage x) 4.0))) (py (lambda (y) (/ (easel-stage-y stage y) 4.0))))
        (should (eq 'a (easel-stage-at stage (funcall px 2.0) (funcall py 1.0))))
        (should (eq 'b (easel-stage-at stage (funcall px 97.0) (funcall py 50.0))))
        (should (eq 'dot (easel-stage-at stage (funcall px 104.5) (funcall py 50.0))))
        (should (eq 'dot (easel-stage-at stage (+ 8 (funcall px 104.0)) (funcall py 50.0))))
        (should-not (easel-stage-at stage (funcall px 50.0) (funcall py -5.0))))
      ;; The view moved: the thing is where it went.
      (let ((x (easel-stage-x stage 0.0)))
        (easel-stage-pan stage 10 -5)
        (should (= (+ x 40) (easel-stage-x stage 0.0))))
      (easel-stage-centre stage 100.0 50.0)
      (should (= 800 (easel-stage-x stage 100.0)))
      (should (= 600 (easel-stage-y stage 50.0)))
      ;; The keys are there, and the mode's map knows them too.
      (should (eq #'easel-stage-wheel (lookup-key easel-stage-map [wheel-up])))
      (should (eq #'easel-stage-press (lookup-key easel-stage-mode-map [down-mouse-1]))))))

(ert-deftest org-vault/collect-copies-linked-files-and-fixes-the-links ()
  ;; inbox 2026-12-24: the vault should be self-contained, screenshots first.
  (require 'org)
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-vault" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "vault" t)))
         (shots (file-name-as-directory (make-temp-file "shots" t)))
         (+org-graph-directory dir)
         (+org-vault-collect-from (list shots))
         (note (expand-file-name "sub/note.org" dir))
         (shot (expand-file-name "a.png" shots))
         (find-file-hook nil) (org-mode-hook nil))
    (unwind-protect
        (progn
          (make-directory (file-name-directory note) t)
          (write-region "PNG-A" nil shot)
          (write-region "PNG-B" nil (expand-file-name "b.png" shots))
          (write-region (format "One [[file:%sa.png]] and again [[file:%sa.png][the same]].\nSearch [[file:%sb.png::7]].\nGone [[file:%sgone.png]]. Elsewhere [[file:/etc/hostname]] [[file:other.org]].\nBare [[%sb.png]] [[id:abc]] [[https://example.org/x.png]]\n"
                                shots shots shots shots shots)
                        nil note)
          (cl-letf (((symbol-function '+org-graph--ids) (lambda () (make-hash-table :test #'equal))))
            ;; Dry: counted, nothing touched.
            (let ((total (+org-vault/collect t)))
              (should (equal total '(:links 4 :copied 2 :bytes 10 :missing 1))))
            (should-not (file-exists-p (expand-file-name ".attach/screenshots/a.png" dir)))
            (let ((total (+org-vault/collect)))
              (should (= (plist-get total :links) 4))
              (should (= (plist-get total :copied) 2))) ; a.png once
            (should (equal (with-temp-buffer (insert-file-contents note) (buffer-string))
                           (format "One [[file:../.attach/screenshots/a.png]] and again [[file:../.attach/screenshots/a.png][the same]].\nSearch [[file:../.attach/screenshots/b.png::7]].\nGone [[file:%sgone.png]]. Elsewhere [[file:/etc/hostname]] [[file:other.org]].\nBare [[file:../.attach/screenshots/b.png]] [[id:abc]] [[https://example.org/x.png]]\n" shots)))
            (should (file-exists-p shot))   ; the original stays
            (should (equal (with-temp-buffer (insert-file-contents (expand-file-name ".attach/screenshots/a.png" dir)) (buffer-string)) "PNG-A"))
            ;; Again: nothing left to do.
            (should (= (plist-get (+org-vault/collect) :links) 0))
            ;; Another file of the same name gets its own.
            (write-region "PNG-OTHER" nil shot)
            (with-current-buffer (find-file-noselect note)
              (unwind-protect
                  (progn
                    (org-mode)
                    (goto-char (point-max))
                    (insert (format "New [[file:%sa.png]]\n" shots))
                    (save-buffer)       ; on save
                    (should (string-match-p "New \\[\\[file:\\.\\./\\.attach/screenshots/a-[0-9a-f]\\{8\\}\\.png\\]\\]"
                                            (buffer-string))))
                (set-buffer-modified-p nil)
                (kill-buffer)))
            ;; A note outside the vault is none of its business.
            (with-temp-buffer
              (setq buffer-file-name (expand-file-name "x.org" shots))
              (insert (format "[[file:%sb.png]]" shots))
              (should (= (plist-get (+org-vault-collect-buffer) :links) 0))
              (setq buffer-file-name nil))))
      (delete-directory dir t)
      (delete-directory shots t))))

(ert-deftest org-vault/one-heading-alone-edits-and-saves-the-file ()
  (require 'org)
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-vault" test-lisp-dir) nil t)
  (let* ((file (make-temp-file "focus" nil ".org" "* A\ntext a\n* TODO B\ntext b\n** child\n* C\n"))
         (base (find-file-noselect file))
         view)
    (unwind-protect
        (save-window-excursion
          (switch-to-buffer base)
          (goto-char (point-min))
          (search-forward "text b")
          (+org/focus-subtree)
          (setq view (current-buffer))
          (should (eq (buffer-base-buffer view) base))
          (should +org-focus-mode)
          ;; Only this heading and its child.
          (should (equal (buffer-string) "* TODO B\ntext b\n** child"))
          ;; A second one keeps the first.
          (switch-to-buffer base)
          (goto-char (point-min))
          (+org/focus-subtree)
          (should (buffer-live-p view))
          (let ((first (current-buffer)))
            (should (equal (buffer-string) "* A\ntext a"))
            (+org-focus/close)
            (should-not (buffer-live-p first)))
          ;; What is typed there is the file's, and saved from there.
          (switch-to-buffer view)
          (goto-char (point-max))
          (insert "\nmore")
          (+org-focus/done)
          (should-not (buffer-live-p view))
          (should-not (buffer-modified-p base))
          (should (equal (with-temp-buffer (insert-file-contents file) (buffer-string))
                         "* A\ntext a\n* TODO B\ntext b\n** child\nmore\n* C\n"))
          ;; Before the first heading there is nothing to show.
          (with-current-buffer base
            (goto-char (point-min)) (insert "preamble\n") (goto-char (point-min))
            (should-error (+org/focus-subtree) :type 'user-error)
            (set-buffer-modified-p nil)))
      (when (buffer-live-p base) (with-current-buffer base (set-buffer-modified-p nil)) (kill-buffer base))
      (delete-file file))))

(ert-deftest org-vault/preview-links-tags-properties-unique-note ()
  "A link's note previews in eldoc; the links panel has backlinks with their
line; tags and properties of the vault are found; a unique note is named
by the time."
  (require 'org)
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-vault" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "vault" t)))
         (+org-graph-directory dir)
         (home (expand-file-name "home.org" dir)) (a (expand-file-name "a.org" dir)))
    (unwind-protect
        (progn
          (write-region "#+title: Home\n#+filetags: :hub:\n* Plan :work:\n:PROPERTIES:\n:STATUS: open\n:END:\nSee [[file:a.org][A]] today.\n" nil home)
          (write-region "#+title: Alpha\nThe first line of A.\nThe second.\n" nil a)
          (cl-letf (((symbol-function '+org-graph--ids) (lambda () (make-hash-table :test #'equal))))
            (with-current-buffer (find-file-noselect home)
              (unwind-protect
                  (progn
                    (goto-char (point-min)) (search-forward "[[file:a")
                    (should (equal (+org-vault--link-target) a))
                    (let (doc) (+org-vault-eldoc (lambda (s) (setq doc s)))
                         (should (string-match-p "Alpha.*The first line of A" (substring-no-properties doc))))
                    (with-current-buffer (find-file-noselect a)
                      (save-window-excursion (+org-vault/links))
                      (kill-buffer))
                    (with-current-buffer "*note links*"
                      (should (string-match-p "Backlinks (1)" (buffer-string)))
                      (should (string-match-p "See \\[\\[file:a.org\\]\\[A\\]\\] today" (buffer-string)))))
                (kill-buffer)))
            (let ((tags (+org-vault-tags)))
              (should (= (length (gethash "hub" tags)) 1))
              (should (equal (nth 2 (car (gethash "work" tags))) "Plan")))
            (should (equal (nth 2 (car (gethash "STATUS" (+org-vault-properties)))) "open"))
            (save-window-excursion
              (+org-vault/unique-note)
              (should (string-match-p "\\`[0-9]\\{14\\}\\.org\\'" (file-name-nondirectory buffer-file-name)))
              (set-buffer-modified-p nil) (kill-buffer))))
      (when (get-buffer "*note links*") (kill-buffer "*note links*"))
      (delete-directory dir t))))

(ert-deftest org-vault/base-table-writes-back-in-place ()
  "A base lists headings by their properties; edited cells go back to the
right headings, two in one file included."
  (require 'org)
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-vault" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "vault" t)))
         (+org-graph-directory dir)
         (f (expand-file-name "tasks.org" dir)))
    (unwind-protect
        (progn
          (write-region "* Alpha\n:PROPERTIES:\n:STATUS: open\n:END:\n* Beta\n:PROPERTIES:\n:STATUS: done\n:END:\n" nil f)
          (save-window-excursion
            (+org-vault/base '("STATUS"))
            (with-current-buffer "*base*"
              (should (string-match-p "| Alpha +| open +|" (buffer-string)))
              (goto-char (point-min)) (search-forward "open") (replace-match "waiting")
              (search-forward "done") (replace-match "closed")
              (+org-vault-base-write)))
          (let ((text (with-temp-buffer (insert-file-contents f) (buffer-string))))
            (should (string-match-p "\\* Alpha\n:PROPERTIES:\n:STATUS: +waiting" text))
            (should (string-match-p "\\* Beta\n:PROPERTIES:\n:STATUS: +closed" text)))
          ;; Filtered.
          (save-window-excursion
            (+org-vault/base '("STATUS") '("STATUS" . "closed"))
            (with-current-buffer "*base*"
              (should (string-match-p "Beta" (buffer-string)))
              (should-not (string-match-p "Alpha" (buffer-string))))))
      (dolist (b (list "*base*" "tasks.org")) (when (get-buffer b) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b)))
      (delete-directory dir t))))

(ert-deftest org-canvas/cards-move-connect-delete-in-an-org-file ()
  "A canvas is an Org file: cards are headings placed by X/Y, arrows are :TO:;
moving, connecting and deleting write there; the board draws them."
  (require 'org)
  (load (expand-file-name "+org-graph" test-lisp-dir) nil t)
  (load (expand-file-name "+org-canvas" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "vault" t)))
         (+org-graph-directory dir)
         (file (expand-file-name "canvas/plan.org" dir)))
    (unwind-protect
        (save-window-excursion
          (+org/canvas "plan")
          (with-current-buffer "*canvas: plan*"
            (+org-canvas-new "First idea")
            (let ((first +org-canvas--selected))
              (+org-canvas-new "Second idea")
              (should (= (length (+org-canvas-cards file)) 2))
              (+org-canvas-right)
              (should (= (plist-get (+org-canvas--selected-card) :x) (+ 40 +org-canvas-step)))
              (cl-letf (((symbol-function 'completing-read) (lambda (&rest _) "First idea")))
                (+org-canvas-connect))
              (should (equal (plist-get (+org-canvas--selected-card) :to) (list first)))
              (let ((drawn (+org-canvas-svg (+org-canvas-cards file) nil '(0 . 0) 1.0 800 600)))
                (should (eq (car (car drawn)) 'svg))
                (should (= (length (cdr drawn)) 2)))
              ;; Deleting the first removes the arrow to it.
              (setq +org-canvas--selected first)
              (cl-letf (((symbol-function 'y-or-n-p) (lambda (&rest _) t)))
                (+org-canvas-delete))
              (let ((cards (+org-canvas-cards file)))
                (should (= (length cards) 1))
                (should (null (plist-get (car cards) :to)))))))
      (dolist (b (list "*canvas: plan*" "plan.org"))
        (when (get-buffer b) (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b)))
      (delete-directory dir t))))


;;; +nav: M-ö / M-ä

(require 'transient)
(load (expand-file-name "+nav" test-lisp-dir) nil t)

(ert-deftest nav/buffer-ring-walks-every-buffer ()
  "Info, popups, scratch, non-file buffers all come round; a run of presses
keeps its order, and the buffer stopped on is then the most recent."
  (let* ((bufs (mapcar #'get-buffer-create '("*Info*" "*scratch-t*" "notes" "*Popup-t*")))
         (hidden (get-buffer-create " *hidden-t*"))
         seen)
    (unwind-protect
        (save-window-excursion
          (dolist (b (reverse bufs)) (switch-to-buffer b))
          (let ((last-command nil))
            (dotimes (_ 3)
              (call-interactively #'+buffer/previous)
              (push (buffer-name) seen)
              (setq last-command '+buffer/previous))
            (should (equal (nreverse seen) '("*scratch-t*" "notes" "*Popup-t*")))
            (call-interactively #'+buffer/next)
            (should (equal (buffer-name) "notes")))
          (should-not (eq (car (buffer-list)) (get-buffer "notes")))
          (let ((this-command 'ignore)) (run-hooks 'pre-command-hook))
          (should (eq (car (buffer-list)) (get-buffer "notes")))
          (should-not (memq '+buffer-ring--done-h pre-command-hook))
          (should-not (memq hidden (+buffer-ring--buffers))))
      (mapc #'kill-buffer (cons hidden bufs)))))


;;; +discover: C-ß

(load (expand-file-name "+discover" test-lisp-dir) nil t)

(ert-deftest discover/your-words-match-emacs-words ()
  "copy finds kill-ring-save, image org-link-preview; other words: nothing
from this style (the others still match them literally)."
  (should (string-match-p (+discover-orderless-synonyms "Copy") "kill-ring-save"))
  (should (string-match-p (+discover-orderless-synonyms "image") "org-link-preview"))
  (should-not (+discover-orderless-synonyms "kill-ring-save")))

(ert-deftest discover/one-line-of-a-docstring ()
  "M-x shows a mode's first line without building the table of its keys."
  (defvar marginalia--advice-regexp)
  (defvar test-discover-map (make-sparse-keymap))
  (let ((marginalia--advice-regexp "\\`:around advice: .*\n\n") (tables 0))
    (cl-letf* (((symbol-function 'test-discover-mode)
                (lambda () "Read `things'.\n\\{test-discover-map}\nMore." (interactive)))
               ((symbol-function 'help--describe-map-tree) (lambda (&rest _) (cl-incf tables)))
               (text-quoting-style 'straight))
      (should (equal (+discover-function-doc-a #'ignore 'test-discover-mode) "Read 'things'."))
      (should (= tables 0))
      ;; Nothing to read: Marginalia's own way.
      (should (eq (+discover-function-doc-a (lambda (_) 'theirs) 'test-discover-no-such) 'theirs)))))

(ert-deftest discover/every-way-to-a-command ()
  "A command's keys are all named, shortest first, without the ones that
cannot be typed or only double another; and the way through a menu."
  (require 'transient)
  (defun test-discover-target () "Target." (interactive))
  (defun test-discover-other () "Other." (interactive))
  (transient-define-prefix test-discover-menu () "A menu."
    ["Group" ("?" "The target" test-discover-target)
     ("-s" "A switch" "--switch")])
  (let ((map (make-sparse-keymap))
        (+discover--menus nil))
    (define-key map (kbd "C-c t t t") #'test-discover-target)
    (define-key map (kbd "<f9>") #'test-discover-target)
    (define-key map (kbd "SPC z") #'test-discover-other)
    (define-key map (kbd "M-SPC z") #'test-discover-other)
    (define-key map (kbd "M-SPC y") #'test-discover-other)
    (define-key map [menu-bar test] (cons "Test" #'test-discover-target))
    (define-key map [mouse-9] #'test-discover-target)
    (define-key map [normal-state ?9] #'test-discover-target)
    (define-key map [open] #'test-discover-other)
    (define-key map (kbd "C-c m") #'test-discover-menu)
    (with-temp-buffer
      (use-local-map map)
      (should (equal (+discover-keys-of 'test-discover-target) '("<f9>" "C-c t t t")))
      (should (equal (+discover-keys-of 'test-discover-target 1) '("<f9>")))
      ;; M-SPC z doubles SPC z; M-SPC y stands alone and stays.
      ;; A key of old workstations is named only where there is no other.
      (should (equal (sort (+discover-keys-of 'test-discover-other) #'string<) '("M-SPC y" "SPC z")))
      (local-set-key [find] #'test-discover-menu)
      (local-unset-key (kbd "C-c m"))
      (should (equal (+discover-keys-of 'test-discover-menu) '("<find>")))
      (local-unset-key [find])
      (local-set-key (kbd "C-c m") #'test-discover-menu)
      ;; The menu's own key, then the entry's; a switch is not a command.
      (should (equal (+discover-menu-keys-of 'test-discover-target) '("C-c m ?")))
      (should (= (hash-table-count (+discover-menus))
                 (let ((n 0))
                   (maphash (lambda (cmd _) (when (commandp cmd) (cl-incf n))) (+discover-menus))
                   n)))
      ;; With room for two, the way through the menu is still one of them.
      (should (equal (+discover-ways-to 'test-discover-target 2) '("<f9>" "C-c m ?")))
      (should (equal (+discover-ways-to 'test-discover-target 3) '("<f9>" "C-c t t t" "C-c m ?")))
      (should (equal (substring-no-properties (+discover-annotate-binding-a "test-discover-target"))
                     " (<f9>, C-c t t t, C-c m ?)"))
      (should-not (+discover-annotate-binding-a "test-discover--no-such-command"))
      (should-not (+discover-key-line 'ignore-errors)))
    ;; A menu nobody can reach by a key gives no way.
    (with-temp-buffer
      (use-local-map (make-sparse-keymap))
      (should-not (+discover-menu-keys-of 'test-discover-target)))))

(ert-deftest discover/glossary-and-manuals-are-read ()
  (let ((+discover--glossary nil) (+discover--manuals nil))
    (should (string-prefix-p "The region is" (cdr (assoc "Region" (+discover-glossary)))))
    (should (> (length (+discover-glossary)) 100))
    (should (assoc "emacs" (+discover-manuals)))))

(ert-deftest discover/candidates-renamed-yours-and-embark ()
  "A renamed command is found by its old name and runs the new one; your
words offer the first defined command; embark sees the command behind."
  (defun test-discover--new () "New one." (interactive))
  (define-obsolete-function-alias 'test-discover-old #'test-discover--new "9.9")
  (defun test-discover-cmd () "Do the thing." (interactive))
  (let* ((+discover--table (make-hash-table :test #'equal))
         (+discover--used (make-hash-table :test #'eq))
         (+discover-yours '(("frobnicate" (no-such-command test-discover-cmd) "a note")
                            ("never" (no-such-command))))
         (cands (+discover--candidates))
         (old (seq-find (lambda (c) (string-prefix-p "test-discover-old " c)) cands))
         (yours (seq-find (lambda (c) (string-prefix-p "frobnicate " c)) cands)))
    (should (string-match-p "renamed: now test-discover--new (in 9.9)" old))
    (should (equal (gethash old +discover--table) '(command . test-discover--new)))
    (should (equal (gethash yours +discover--table) '(yours . test-discover-cmd)))
    (should (eq (car (gethash (car cands) +discover--table)) 'yours))
    (should-not (seq-find (lambda (c) (string-prefix-p "never " c)) cands))
    (should (equal (+discover--embark-target 'general yours) '(command . "test-discover-cmd")))
    (should (equal (+discover--group yours nil) "Your words → Emacs"))))

(ert-deftest discover/a-command-run-from-here-counts-as-itself ()
  "Usage records the command picked, by \"C-ß\", not the search."
  (test-lisp--with-usage
   (cl-letf (((symbol-function 'this-command-keys-vector) (lambda () [?\C-ß ?\C-ß])))
     (let ((this-command 'view-lossage) (real-this-command '+discover/anything))
       (+usage--record-h)))
   (should (equal (gethash "C-ß" (gethash 'view-lossage +usage--counts)) 1))
   (should-not (gethash '+discover/anything +usage--counts))))

(ert-deftest discover/manual-of-a-mode ()
  (should (equal (+discover--manual-of 'org-mode) "org"))
  (should (equal (+discover--manual-of 'emacs-lisp-mode) "elisp")))


(load (expand-file-name "+atuin" test-lisp-dir) nil t)

;;; +suggest: minuet's context in narrowed buffers

(defvar minuet-context-window)
(defvar minuet-context-ratio)

(ert-deftest suggest/context-stays-inside-a-narrowed-buffer ()
  "An Org capture far into its file: the context is what is visible, not
what lies before the narrowing (minuet's own went there: args-out-of-range)."
  (let ((minuet-context-window 8000) (minuet-context-ratio 0.75))
    (cl-letf (((symbol-function 'minuet--add-language-comment) (lambda () ""))
              ((symbol-function 'minuet--add-tab-comment) (lambda () "")))
      (unless (fboundp '+suggest--get-context)
        (load (expand-file-name "+suggest" test-lisp-dir) nil t))
      (with-temp-buffer
        (insert (make-string 14000 ?a) (make-string 300 ?b))
        (narrow-to-region 14001 14301)
        (goto-char (point-max))
        (let ((ctx (+suggest--get-context)))
          (should (equal (plist-get ctx :before-cursor) (make-string 300 ?b)))
          (should (equal (plist-get ctx :after-cursor) "")))))))


;;; +completion: the file prompt's refresh

(ert-deftest completion/refresh-only-in-a-live-vertico-session ()
  "A directory change after the prompt closed (its minibuffer reused,
no Vertico overlays) refreshes nothing: it raised overlayp nil."
  (unless (fboundp '+completion/refresh-files)
    (load (expand-file-name "+completion" test-lisp-dir) nil t))
  (let (exhibited)
    (cl-letf (((symbol-function 'vertico--exhibit) (lambda () (setq exhibited t))))
      (with-temp-buffer
        (setq-local vertico--input "old")
        (setq-local vertico--count-ov nil)
        (+completion/refresh-files)
        (should-not exhibited)))))

(ert-deftest nav/reopen-closed-file-where-you-were ()
  "SPC b U: the file closed last comes back at the same place; a file
still open or gone is skipped."
  (let* ((+buffer-closed nil)
         (file (make-temp-file "reopen" nil ".txt" "one\ntwo\nthree\n"))
         (gone (make-temp-file "gone")))
    (unwind-protect
        (save-window-excursion
          (find-file gone) (kill-buffer) (delete-file gone)
          (find-file file) (goto-char (point-min)) (forward-line 2)
          (kill-buffer)
          (should (equal (car (car +buffer-closed)) (abbreviate-file-name file)))
          (+buffer/reopen-closed)
          (should (equal buffer-file-name file))
          (should (= (line-number-at-pos) 3))
          ;; Open now, and the other one deleted: nothing left to reopen.
          (should-error (+buffer/reopen-closed) :type 'user-error)
          (kill-buffer))
      (delete-file file))))


;;; +watch: errors in the background

(load (expand-file-name "+watch" test-lisp-dir) nil t)

(ert-deftest watch/notices-catches-and-reports-a-background-error ()
  "An error line in *Messages*: noticed once, its next signal caught with
a backtrace, shown in the report."
  (let ((+watch--errors (make-hash-table :test #'equal))
        (+watch--armed nil) (+watch--pos nil) (said nil)
        (signal-hook-function nil))
    (cl-letf (((symbol-function '+usage-say-later) (lambda (text) (push text said))))
      (with-current-buffer (messages-buffer)
        (let ((inhibit-read-only t))
          (goto-char (point-max))
          (insert "Error running timer: (wrong-type-argument timerp nil) [3 times]\n")))
      (+watch--scan)
      (+watch--scan)                    ; seen once only
      (should (= (length said) 1))
      (should (string-match-p "timerp nil" (car said)))
      (should (eq signal-hook-function #'+watch--signal-h))
      (ignore-errors (cancel-timer nil))
      (should-not signal-hook-function)  ; disarmed after the catch
      (let ((e (car (hash-table-values +watch--errors))))
        (should (= (plist-get e :count) 3))
        (should (string-match-p "cancel-timer" (plist-get e :backtrace))))
      (save-window-excursion
        (+watch/errors)
        (with-current-buffer "*Background errors*"
          (should (string-match-p "3× .*Error running timer: (wrong-type-argument timerp nil)"
                                  (buffer-string)))
          (should (string-match-p "cancel-timer" (buffer-string))))))))

(ert-deftest usage/mx-corrects-a-typo-it-cannot-match ()
  "A word within a typo or two of a command's word becomes that word;
words that begin one, and short ones, stay."
  (defun test-usage-zzfrobnicate-thing () (interactive))
  (let ((+usage--mx-words nil))
    (should (equal (+usage-mx-correct "zzfrobnicte") "zzfrobnicate"))
    (should (equal (+usage-mx-correct "zzfrobincate thing") "zzfrobnicate thing"))
    (should-not (+usage-mx-correct "zzfrob"))          ; begins a word
    (should-not (+usage-mx-correct "zq"))              ; too short to guess
    (should-not (+usage-mx-correct "qqqqqqqqqqqq"))))  ; nothing close

(ert-deftest tldr/remembers-the-whole-line-and-explains-it ()
  "SPC h X on a shell line: the program's page, the line on top, e asks."
  (with-temp-buffer
    (insert "$ tar -czvf out.tgz src | wc -l")
    (should (equal (+tldr--line-at-point) "tar -czvf out.tgz src | wc -l"))
    (erase-buffer) (insert "tar")
    (should-not (+tldr--line-at-point)))      ; one word: nothing to explain
  (let (asked)
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function 'familiar-ask) (lambda (p &rest _) (setq asked p))))
      (+tldr/lookup "tar" "tar -czvf out.tgz src")
      (with-current-buffer "*tldr: tar*"
        (should (string-match-p "Your line: tar -czvf out.tgz src" (buffer-string)))
        (+tldr/explain))
      (should (string-match-p "part by part.*\ntar -czvf out.tgz src" asked))
      (kill-buffer "*tldr: tar*"))))

(ert-deftest discover/learns-words-that-found-a-command-by-its-doc ()
  "Words matching a command only through its doc or a synonym are learned
and offered first next time; words already in its name are not."
  (defun test-discover-link-preview () "Show images inline." (interactive))
  (let* ((+discover-learned-file (make-temp-file "discover-words" nil ".eld"))
         (+discover--learned nil)
         (+discover--table (make-hash-table :test #'equal))
         (+discover--used (make-hash-table :test #'eq))
         (+discover-yours nil))
    (delete-file +discover-learned-file)
    (unwind-protect
        (progn
          (setq +discover--input '(execute-extended-command . "inline image"))
          (let ((real-this-command 'execute-extended-command) (this-command 'test-discover-link-preview))
            (+discover--learn-h))
          (should-not +discover--input)
          (+discover-learn "test discover link" 'test-discover-link-preview) ; in its name: not learned
          (setq +discover--learned nil)                                       ; read back from the file
          (should (equal (car (+discover--learned)) '((("inline image" . test-discover-link-preview) . 1))))
          (let ((first (car (+discover--candidates))))
            (should (string-prefix-p "inline image " first))
            (should (equal (gethash first +discover--table) '(yours . test-discover-link-preview)))))
      (when (file-exists-p +discover-learned-file) (delete-file +discover-learned-file)))))


;;; +where: the header line

(load (expand-file-name "+where" test-lisp-dir) nil t)

(ert-deftest where/names-the-function-or-the-heading-path ()
  (let ((dir (make-temp-file "where" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.el" dir)
            (insert "(defun where-test-fn ()\n  (list 1\n        2))\n"))
          (with-current-buffer (find-file-noselect (expand-file-name "a.el" dir))
            (goto-char (point-min)) (search-forward "2")
            (should (string-match-p "a\\.el › where-test-fn" (+where-line)))
            (should (equal header-line-format '(:eval +where--text)))
            (kill-buffer))
          (with-temp-file (expand-file-name "n.org" dir)
            (insert "* Top\n** Inner\ntext\n"))
          (with-current-buffer (find-file-noselect (expand-file-name "n.org" dir))
            (goto-char (point-max))
            (should (string-match-p "n\\.org › Top › Inner" (+where-line)))
            (kill-buffer)))
      (delete-directory dir t))))


;;; +asked: made from your questions to the assistant

(load (expand-file-name "+asked" test-lisp-dir) nil t)

(ert-deftest asked/remove-a-tag-from-every-heading ()
  (with-temp-buffer
    (org-mode)
    (insert "* A :incomplete:x:\n* B :incomplete:\n** C :x:\n")
    (should (= (+org/remove-tag-everywhere "incomplete") 2))
    (should-not (string-match-p "incomplete" (buffer-string)))
    (should (string-match-p ":x:" (buffer-string)))))

(ert-deftest asked/tidy-sends-the-whole-buffer-without-a-region ()
  (let (bounds instruction)
    (cl-letf (((symbol-function 'familiar-fix)
               (lambda (i &rest _) (setq instruction i bounds (cons (region-beginning) (region-end))))))
      (with-temp-buffer
        (insert "some messy\ntext")
        (goto-char 3)
        (transient-mark-mode 1)
        (+org/ai-tidy)
        (should (equal bounds (cons (point-min) (point-max))))
        (should (string-match-p "nothing lost" instruction))))))

(ert-deftest asked/save-a-buffer-into-the-vault ()
  (let* ((org-directory (file-name-as-directory (make-temp-file "vault" t)))
         (file (expand-file-name "idea.org" org-directory)))
    (unwind-protect
        (with-temp-buffer
          (insert "* An idea\n")
          (+org-vault/save-into-vault file)
          (should (file-exists-p file))
          (should (derived-mode-p 'org-mode))
          (set-buffer-modified-p nil))
      (delete-directory org-directory t))))

(ert-deftest asked/key-notation-explains-shift ()
  (save-window-excursion
    (+discover/key-notation)
    (with-current-buffer "*Key notation*"
      (should (string-match-p "S-x +Shift" (buffer-string))))))

(ert-deftest format/org-doom-docs-style ()
  "The default style is Doom Docs': nothing between a heading and what it
holds, one blank line before a heading after text, a paragraph's src block
right under it, keyword values at column 12."
  (let ((+format-org-style 'doom))
    (with-temp-buffer
      (org-mode)
      (insert "#+title: X\n#+subtitle: Y\n\n\n* Description\n\nText here.\n"
              "** Sub\n\n\nMore text:\n\n#+begin_src elisp\n(foo)\n#+end_src\nAfter.\n"
              "- a\n- b\n* Empty\n** Child\nx\n")
      (+format-org)
      (should (equal (buffer-string)
                     (concat "#+title:    X\n#+subtitle: Y\n\n* Description\nText here.\n\n"
                             "** Sub\nMore text:\n#+begin_src elisp\n(foo)\n#+end_src\n\nAfter.\n\n"
                             "- a\n- b\n\n* Empty\n** Child\nx\n"))))))

(ert-deftest themes/too-dim-text-gets-just-readable-same-hue ()
  "A foreground below 4.5:1 moves in lightness only, just far enough:
lighter on a dark background, darker on a light one; readable ones stay."
  (load (expand-file-name "+themes" test-lisp-dir) nil t)
  (require 'color)
  (let* ((dark (+themes-readable-color "#62686E" "#242730" 4.5))
         (light (+themes-readable-color "#ff8c00" "#ffffff" 4.5))
         (hue (lambda (c) (car (apply #'color-rgb-to-hsl (+themes--rgb c))))))
    (should (>= (+themes-contrast dark "#242730") 4.5))
    (should (< (+themes-contrast dark "#242730") 4.8))           ; just far enough
    (should (> (+themes--luminance dark) (+themes--luminance "#62686E")))
    (should (< (abs (- (funcall hue dark) (funcall hue "#62686E"))) 0.02))
    (should (>= (+themes-contrast light "#ffffff") 4.5))
    (should (< (+themes--luminance light) (+themes--luminance "#ff8c00")))
    (should-not (+themes-readable-color "#ffffff" "#000000" 4.5))))

(ert-deftest keymaps/local-set-key-never-into-a-shared-map ()
  ;; `local-set-key' writes into the mode's keymap, shared by every buffer in
  ;; the mode: C-c C-c bound in one Org buffer was bound in all.
  (let (offenders)
    (dolist (file (directory-files-recursively test-lisp-dir "\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward "^[ \t]*(local-set-key" nil t)
          (unless (save-excursion
                    (forward-line 0)
                    (re-search-backward "(use-local-map (make-composed-keymap\\|(local-set-key"
                                        (line-beginning-position -5) t))
            (push (format "%s:%d" (file-name-nondirectory file) (line-number-at-pos)) offenders)))))
    (should-not offenders)))

(ert-deftest info/own-manuals-are-found-through-the-link ()
  (let ((link (make-temp-name (expand-file-name "lisp-link" temporary-file-directory))))
    (make-symbolic-link (directory-file-name (expand-file-name test-lisp-dir)) link)
    (unwind-protect
        (progn
          (load (expand-file-name "+info" link) nil t)
          ;; A manual that writes its own Org file is named by a function.
          (pcase-dolist (`(,_ ,org ,_) +info-own-manuals)
            (should (if (stringp org)
                        (file-exists-p (expand-file-name org +info--root))
                      (symbolp org)))))
      (delete-file link))))

(ert-deftest info/a-reference-is-read-from-the-package ()
  (load (expand-file-name "+info" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "info-ref" t)))
         (doom-cache-dir (expand-file-name "cache/" dir))
         (org (expand-file-name "guide.org" dir))
         (load-path (cons dir load-path)))
    (unwind-protect
        (progn
          (with-temp-file org (insert "#+title: Guide\n\nHow to.\n\n* First\n\nText.\n\n# REFERENCE pack\n"))
          (should (equal (+info--with-reference org) org)) ; not installed
          (with-temp-file (expand-file-name "pack.el" dir)
            (insert "(defun pack-start () \"Start `pack' now.\nMore.\" (interactive) 1)\n"
                    "(defun pack--inner () \"Hidden.\" (interactive) 1)\n"
                    "(defun pack-helper () \"No command.\" 1)\n"
                    "(defcustom pack-size 3 \"How large.\" :type 'integer)\n"))
          (let* ((copy (+info--with-reference org))
                 (text (with-temp-buffer (insert-file-contents copy) (buffer-string))))
            (should-not (equal copy org))
            (should (string-prefix-p "#+title: Guide\n\nHow to.\n\n* First\n\nText.\n\n* Every command" text))
            (should (string-search "#+findex: pack-start\n- =M-x pack-start= :: Start =pack= now.\n" text))
            (should (string-search "#+vindex: pack-size\n- =pack-size= :: How large.\n\n  : 3\n" text))
            (should-not (string-search "pack--inner" text))
            (should-not (string-search "pack-helper" text))
            ;; Written again only when a source is newer.
            (with-temp-file copy (insert "kept"))
            (+info--with-reference org)
            (should (equal "kept" (with-temp-buffer (insert-file-contents copy) (buffer-string))))
            (set-file-times (expand-file-name "pack.el" dir) (time-add nil 5))
            (+info--with-reference org)
            (should-not (equal "kept" (with-temp-buffer (insert-file-contents copy) (buffer-string))))))
      (delete-directory dir t))))

;;;; +next-task

(load (expand-file-name "+next-task" test-lisp-dir) nil t)

(defconst test-next-task-text "* Vault :notes:
** TODO [#A] Raspberry Pi image :nix:
[2026-12-01 Di 10:00] Build it with NixOS.
*** TODO Flash the card
DEADLINE: <2020-01-02 Do>
** DONE Old thing
*** TODO Child of a done one
** DONE Reviewed
- Done (Claude). All of it.
** WAIT Answer about calc-forward.el
** Just a note
")

(defun test-next-task-tasks ()
  "The tasks in `test-next-task-text'."
  (with-temp-buffer (insert test-next-task-text) (+next-task--parse "/v/inbox.org")))

(ert-deftest next-task/reads-open-tasks-only ()
  (let ((tasks (test-next-task-tasks)))
    (should (equal (mapcar (lambda (task) (plist-get task :title)) tasks)
                   '("Raspberry Pi image" "Flash the card" "Answer about calc-forward.el")))
    (let ((pi (car tasks)) (card (cadr tasks)))
      (should (equal (plist-get pi :priority) "A"))
      (should (equal (plist-get pi :tags) '("nix" "notes")))
      (should (equal (plist-get pi :line) 2))
      (should (equal (plist-get pi :created) "2026-12-01"))
      (should (equal (plist-get card :parent) "Raspberry Pi image"))
      (should (equal (plist-get card :deadline) "2020-01-02")))))

(ert-deftest next-task/what-you-ask-for-counts-more-than-where-you-are ()
  (let ((tasks (test-next-task-tasks)) (context '(("File" 2 "~/src/calc-forward.el"))))
    (dolist (task tasks) (plist-put task :deadline nil) (plist-put task :priority nil))
    (plist-put (nth 2 tasks) :state "TODO")
    (should (equal (plist-get (car (+next-task--rank tasks context)) :title) "Answer about calc-forward.el"))
    (should (string-match-p "about .*calc-forward" (plist-get (car (+next-task--rank tasks context)) :why)))
    (should (equal (plist-get (car (+next-task--rank tasks context "the raspberry")) :title) "Raspberry Pi image"))))

(ert-deftest next-task/an-overdue-task-says-so ()
  (let ((first (car (+next-task--rank (test-next-task-tasks) nil))))
    (should (equal (plist-get first :title) "Flash the card"))
    (should (string-search "overdue since 2020-01-02" (plist-get first :why)))))

(ert-deftest next-task/the-model-can-only-choose ()
  (let* ((tasks (test-next-task-tasks))
         (chosen (+next-task--chosen
                  "Here:\n```json\n{\"tasks\":[{\"n\":3,\"why\":\"fits\"},{\"n\":99,\"why\":\"x\"},{\"n\":3,\"why\":\"twice\"},{\"n\":0},{\"n\":1,\"why\":\"quick\"}]}\n```" tasks)))
    (should (equal (mapcar (lambda (task) (plist-get task :line)) chosen) '(10 2)))
    (should (equal (plist-get (car chosen) :why) "fits"))
    (should-not (+next-task--chosen "no idea" tasks))
    (should-not (+next-task--chosen nil tasks))))

(ert-deftest next-task/list-moves-drops-and-takes-the-answer ()
  (let ((+next-task--not-now nil) callback)
    (cl-letf (((symbol-function '+next-task--all) #'test-next-task-tasks)
              ((symbol-function 'familiar-request)
               (lambda (_prompt &rest args) (setq callback (plist-get args :callback)))))
      (with-temp-buffer
        (+next-task-mode)
        (setq +next-task--context '(("Buffer" 3 "x")))
        (+next-task--start)
        (should (equal (plist-get (+next-task--at-point) :title) "Flash the card"))
        (+next-task/next)
        (should (equal (plist-get (+next-task--at-point) :title) "Raspberry Pi image"))
        (should (looking-at-p "TODO"))
        (+next-task/previous)
        (should (equal (plist-get (+next-task--at-point) :title) "Flash the card"))
        (+next-task/not-now)
        (should-not (string-search "Flash the card" (buffer-string)))
        ;; An answer replaces the order, not what you took off.
        (funcall callback "{\"tasks\":[{\"n\":3,\"why\":\"small\"},{\"n\":1,\"why\":\"due\"}]}" nil)
        (should (string-search "the model chose" (buffer-string)))
        (should-not (string-search "Flash the card" (buffer-string)))
        (should (< (string-search "calc-forward" (buffer-string)) (string-search "Raspberry" (buffer-string))))
        ;; A late answer to an earlier question changes nothing.
        (let ((late callback)) (+next-task--start) (funcall late "{\"tasks\":[]}" nil))
        (should (string-search "asking the model" (buffer-string)))))))

;;;; +kill-ring

(load (expand-file-name "+kill-ring" test-lisp-dir) nil t)

(ert-deftest kill-ring/one-copy-of-each-newest-first ()
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil)
        (+kill-ring-times (make-hash-table :test #'equal)))
    (kill-new "a") (kill-new "b") (kill-new "a")
    (should (equal kill-ring '("a" "b")))
    (should (eq kill-ring-yank-pointer kill-ring))))

(ert-deftest kill-ring/annotation-shows-when-killed ()
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil)
        (+kill-ring-times (make-hash-table :test #'equal)))
    (should-not (+kill-ring-annotate "never killed"))
    (kill-new "hello")
    (should (string-match-p (format-time-string "%H:%M") (+kill-ring-annotate "hello")))
    ;; Properties don't matter, only the text.
    (should (+kill-ring-annotate (propertize "hello" 'face 'bold)))))

(ert-deftest kill-ring/age-format ()
  (let ((now (float-time)))
    (should (equal (+kill-ring--age (- now (* 3 86400))) (format-time-string "%a %H:%M" (- now (* 3 86400)))))
    (should (equal (+kill-ring--age (- now (* 30 86400))) (format-time-string "%F %H:%M" (- now (* 30 86400)))))))

(ert-deftest kill-ring/prune-forgets-text-gone-from-the-ring ()
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil)
        (+kill-ring-times (make-hash-table :test #'equal)))
    (kill-new "keep") (kill-new "drop")
    (setq kill-ring (list "keep"))
    (+kill-ring-prune)
    (should (= (hash-table-count +kill-ring-times) 1))
    (should (+kill-ring-annotate "keep"))))

(ert-deftest kill-ring/times-table-holds-no-text ()
  (let ((kill-ring nil) (kill-ring-yank-pointer nil) (interprogram-cut-function nil)
        (+kill-ring-times (make-hash-table :test #'equal)))
    (kill-new "secret sk-ant-something")
    (should-not (string-match-p "secret" (prin1-to-string +kill-ring-times)))))

;;;; +suggest: completions that talk about the task are dropped

;; +suggest.el needs Doom (use-package!, map!): only its filter is loaded.
(with-temp-buffer
  (insert-file-contents (expand-file-name "+suggest.el" test-lisp-dir))
  (goto-char (point-min))
  (while (re-search-forward "^(def\\(?:const\\|un\\) \\+suggest-\\(?:reasoning\\|drop\\)" nil t)
    (goto-char (match-beginning 0))
    (eval (read (current-buffer)) t)))

(ert-deftest suggest/drops-thinking-aloud ()
  (should (equal (+suggest-drop-reasoning-a
                  '("Looking at the context, the user is writing a note about"
                    " and then the rest of the sentence."
                    "I'll continue the list: third"
                    "<cursorPosition> x"
                    "Looking at the stars tonight, we saw three comets."
                    "The user manual says to restart."))
                 '(" and then the rest of the sentence."
                   "Looking at the stars tonight, we saw three comets."
                   "The user manual says to restart."))))

;;; +agent: the prompt box and the queue

(defun test-agent--load ()
  (require 'transient)
  (load (expand-file-name "+agent" test-lisp-dir) nil t))

(ert-deftest diagnostics/a-remark-over-lines-leaves-their-indents ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "- one\ntwo\n")
    (let ((one (make-overlay 1 6)) (whole-line (make-overlay 1 7)) (both (make-overlay 1 9)))
      (dolist (ov (list one whole-line both))
        (overlay-put ov 'wrap-prefix "  ")
        (+diagnostics--keep-indents-a nil ov))
      (should (equal (overlay-get one 'wrap-prefix) "  "))
      (should (equal (overlay-get whole-line 'wrap-prefix) "  "))
      (should-not (overlay-get both 'wrap-prefix))
      (delete-overlay both)
      (should-not (+diagnostics--keep-indents-a nil both)))))

(ert-deftest agent/wrapped-lines-align-while-composing ()
  (test-agent--load)
  (with-temp-buffer
    (setq-local line-prefix "  ")
    ;; Elsewhere nothing changes.
    (should (equal (+agent-compose-wrap-a "  ") "  "))
    (setq major-mode 'agent-shell-viewport-edit-mode)
    (should (equal (+agent-compose-wrap-a "  ") "    "))
    (should (equal (+agent-compose-wrap-a "") "  "))
    (+agent-compose-wrap-h)
    (pcase-dolist (`(,line . ,width) '(("- a dash" . 2) ("  12. a number" . 6) ("3) a" . 3) ("2026 was" . 0)))
      (erase-buffer)
      (insert line "\n")
      (should (= width (string-width (or (let ((paragraph-start "\\`\\'a")) (fill-context-prefix (point-min) (point-max))) "")))))))

(ert-deftest agent/header-menus-ask-in-the-minibuffer ()
  (test-agent--load)
  (let* (did asked
         (level (lambda ()
                  (let ((menu (make-sparse-keymap "Thought level")))
                    (define-key menu [high] `(menu-item "High" (lambda () (interactive) (setq did 'high)) :button (:toggle . t)))
                    (define-key menu [low] `(menu-item "Low" ,(lambda () (interactive) (setq did 'low)) :button (:toggle . nil)))
                    menu)))
         (whole (lambda ()
                  (let ((menu (make-sparse-keymap "Agent shell")))
                    (define-key menu [level] `(menu-item "Thought level" ,(+agent--menu-in-minibuffer-a level)))
                    menu)))
         (command (+agent--menu-in-minibuffer-a whole)))
    ;; A command, not a keymap: a click on that opens a native menu.
    (should (commandp command))
    (should-not (keymapp command))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (_prompt table &rest _)
                 (setq asked (all-completions "" table))
                 (let ((meta (cdr (funcall table "" nil 'metadata))))
                   (should (equal (funcall (alist-get 'annotation-function meta) "Thought level: High") "  ✓ now"))
                   (should-not (funcall (alist-get 'annotation-function meta) "Thought level: Low"))
                   (should (equal (funcall (alist-get 'group-function meta) "Thought level: Low" nil) "Thought level"))
                   (should (equal (funcall (alist-get 'group-function meta) "Thought level: Low" t) "Low")))
                 "Thought level: Low")))
      (call-interactively command))
    (should (equal asked '("Thought level: Low" "Thought level: High")))
    (should (eq did 'low))))

(ert-deftest agent/attention-dashboard-header-names-the-keys-that-work ()
  "Under evil the dashboard's header shows the keys bound for normal
state, not the package's own (RET, j and g do something else there)."
  (test-agent--load)
  (let ((own "Awaiting:0  Running:1  Idle:1   RET: visit  o: other window  j: ambient dir  D: kill session  g: refresh"))
    (dlet ((evil-mode t))
      (let ((new (+agent--attention-header-a own)))
        (should (string-prefix-p "Awaiting:0  Running:1  Idle:1   RET visit" new))
        (should (string-match-p "gr refresh" new))
        (should-not (string-match-p "j: ambient" new))))
    (dlet ((evil-mode nil))
      (should (equal (+agent--attention-header-a own) own)))
    ;; A header of another shape (a later version of the package) is left alone.
    (dlet ((evil-mode t))
      (should (equal (+agent--attention-header-a "Sessions: 2") "Sessions: 2")))))

(ert-deftest agent/prompt-box-hides-the-inline-prompt-while-open ()
  (test-agent--load)
  (let ((box (generate-new-buffer "box"))
        (window (selected-window))
        (old (window-buffer (selected-window))))
    (unwind-protect
        (with-temp-buffer
          (insert "output\n")
          (let ((beg (point-marker)))
            (insert "Claude> ")
            (setq-local comint-last-prompt (cons beg (point-marker))))
          (with-current-buffer box (+agent-prompt-box-mode 1))
          (set-window-buffer window box)
          ;; Open: the prompt and what follows it display nothing.
          (setq +agent--prompt-box window)
          (+agent--prompt-box-sync)
          (should (overlayp +agent--hidden-prompt))
          (should (equal (overlay-get +agent--hidden-prompt 'display) ""))
          (should (= (overlay-start +agent--hidden-prompt) 8))
          (should (= (overlay-end +agent--hidden-prompt) (point-max)))
          ;; Following aims at the output's end, not the hidden prompt.
          (should (= (+agent-follow--end) 7))
          ;; A turn ends: a new prompt further down, the overlay moves along.
          (goto-char (point-max))
          (insert "answer\n")
          (let ((beg (point-marker)))
            (insert "Claude> ")
            (setq-local comint-last-prompt (cons beg (point-marker))))
          (+agent--prompt-box-sync)
          (should (= (overlay-start +agent--hidden-prompt) (marker-position (car comint-last-prompt))))
          ;; Closed (window gone or showing something else): shown again.
          (set-window-buffer window old)
          (+agent--prompt-box-sync)
          (should-not +agent--hidden-prompt)
          (should (= (+agent-follow--end) (point-max))))
      (set-window-buffer window old)
      (kill-buffer box))))

(ert-deftest agent/queue-lists-every-prompt-and-removes-the-one-at-point ()
  (test-agent--load)
  (let ((shell (generate-new-buffer "shell"))
        (list (generate-new-buffer "queue")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--prompt-queue-migrate) #'ignore))
          (with-current-buffer shell
            (setq-local agent-shell--state (list (cons :pending-prompts (list "one\nmore lines" "two")))))
          (with-current-buffer list
            (+agent-queue-mode)
            (setq +agent--queue-shell shell)
            (+agent--queue-render)
            (should (string-match-p "2 queued" (buffer-string)))
            (should (string-match-p "more lines" (buffer-string))) ; in full, not the first line only
            (search-forward "two")
            (+agent/prompt-queue-remove-at-point)
            (should (equal (with-current-buffer shell (map-elt agent-shell--state :pending-prompts))
                           '("one\nmore lines")))
            (should (string-match-p "1 queued" (buffer-string)))))
      (kill-buffer shell)
      (kill-buffer list))))

(ert-deftest agent/queue-minibuffer-says-what-is-queued ()
  (test-agent--load)
  (let ((shell (generate-new-buffer "shell")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell--prompt-queue-migrate) #'ignore))
          (with-current-buffer shell
            (setq-local agent-shell--state (list (cons :pending-prompts (list "one\nmore lines" "two")))))
          (should (memq '+agent-queue-minibuffer-h agent-shell-prompt-queue-setup-minibuffer-functions))
          (with-temp-buffer
            (+agent-queue-minibuffer-h `((:shell-buffer . ,shell)))
            (let ((text (overlay-get (car (overlays-in (point-min) (point-max))) 'before-string)))
              (should (string-match-p "2 queued" text))
              (should (string-match-p "1  one\n" text)) ; first line only
              (should (string-match-p "2  two\n" text))))
          (should (string-match-p "Nothing queued" (+agent--queue-minibuffer-text nil))))
      (kill-buffer shell))))

(ert-deftest agent/compose-outside-the-box-is-plain-compose ()
  ;; The box and `g c' share the viewport buffer: shown in an ordinary
  ;; window, RET must not send and the legend must come back.
  (test-agent--load)
  (let ((viewport (generate-new-buffer "viewport"))
        (window (selected-window))
        (old (window-buffer (selected-window))))
    (unwind-protect
        (progn
          (set-window-buffer window viewport)
          (with-current-buffer viewport
            (+agent-prompt-box-mode 1)
            (should-not header-line-format)
            (set-window-dedicated-p window nil)
            (+agent--prompt-box-leave-a)
            (should-not +agent-prompt-box-mode)
            (should-not (local-variable-p 'header-line-format))
            ;; In the box (a dedicated window) it stays.
            (+agent-prompt-box-mode 1)
            (set-window-dedicated-p window t)
            (+agent--prompt-box-leave-a)
            (should +agent-prompt-box-mode)))
      (set-window-dedicated-p window nil)
      (set-window-buffer window old)
      (kill-buffer viewport))))

;;; +agent-notify: the desktop hears when a session needs you

;;; +agent-procs: the shells sessions are running

(ert-deftest agent-procs/lists-the-shells-below-a-session ()
  ;; inbox 2026-12-24: agent-shell show running background shells.
  (load (expand-file-name "+agent-procs" test-lisp-dir) nil t)
  (let* ((wrap (lambda (command)
                 (format "/bin/zsh -c source /home/u/.claude/shell-snapshots/snapshot-zsh-x.sh 2>/dev/null || true && eval '%s' < /dev/null && pwd -P >| /tmp/claude-ab12-cwd"
                         command)))
         (+agent-procs-table-function
          (lambda ()
            `((10 (ppid . 1) (args . "emacs --daemon"))
              (20 (ppid . 10) (args . "node claude-agent-acp"))
              (21 (ppid . 20) (args . "claude --resume"))
              (30 (ppid . 21) (args . ,(funcall wrap "npm run dev")) (etime . ,(seconds-to-time 4000)))
              (31 (ppid . 30) (args . "node vite"))
              (32 (ppid . 31) (args . "esbuild --service"))
              (40 (ppid . 21) (args . ,(funcall wrap "echo '\"'\"'hi'\"'\"'\nsleep 5")) (etime . ,(seconds-to-time 3)))
              (41 (ppid . 40) (args . "sleep 5"))
              (50 (ppid . 21) (args . "nixos-mcp serve")) ; an MCP server: no tool shell
              (60 (ppid . 1) (args . ,(funcall wrap "someone else's"))))))
         (+agent-procs-sessions-function
          (lambda () (list (list :buffer nil :name "Claude @ dotfiles: x" :pid 20 :busy t
                                 :running '("echo 'hi'\nsleep 5")))))
         (rows (+agent-procs-shells)))
    (should (equal (mapcar (lambda (r) (plist-get r :pid)) rows) '(30 40))) ; longest first
    (should (equal (plist-get (car rows) :command) "npm run dev"))
    (should (plist-get (car rows) :background))
    (should (equal (plist-get (car rows) :now) "node vite"))
    (should (equal (plist-get (car rows) :below) '(31 32)))
    ;; The turn's own command, quotes read back: not background.
    (should (equal (plist-get (cadr rows) :command) "echo 'hi'\nsleep 5"))
    (should-not (plist-get (cadr rows) :background))
    ;; An idle session: whatever still runs is background.
    (let ((+agent-procs-sessions-function
           (lambda () (list (list :buffer nil :name "s" :pid 20 :busy nil :running nil)))))
      (should (seq-every-p (lambda (r) (plist-get r :background)) (+agent-procs-shells))))
    ;; process-attributes escapes spaces and backslashes inside an argument.
    (should (equal (+agent-procs--unescape "zsh -c eval\\ 'a\\\\b\\ c'\\ <\\ /dev/null") "zsh -c eval 'a\\b c' < /dev/null"))
    (should (equal (+agent-procs--age 4000) "1h 06m"))
    (should (equal (+agent-procs--age 75) "1m 15s"))
    ;; The list itself.
    (with-temp-buffer
      (+agent-procs-mode)
      (unwind-protect
          (progn
            (tabulated-list-print t)
            (should (string-match-p "dotfiles: x +30 +1h 06m +background +npm run dev +node vite"
                                    (buffer-string)))
            (should (string-match-p "this turn +echo 'hi' ⏎ sleep 5" (buffer-string))))
        (+agent-procs--stop-timer)))))

;;; +agent-rate: the prompt rated while it is written

(ert-deftest agent-rate/rates-the-prompt-and-offers-a-rewrite ()
  ;; inbox 2026-12-23: agent-shell prompt rating and improvement(s).
  (load (expand-file-name "+agent-rate" test-lisp-dir) nil t)
  (let* (asked reply
         (+agent-rate-request-function
          (lambda (text session callback) (push (cons text session) asked) (funcall callback reply))))
    (with-temp-buffer
      (rename-buffer "Claude @ x" t)
      (+agent-rate-mode 1)
      (unwind-protect
          (cl-flet ((shown () (substring-no-properties
                               (or (overlay-get +agent-rate--overlay 'after-string) ""))))
            ;; Too short: not asked.
            (insert "fix it")
            (+agent-rate--run (current-buffer))
            (should-not asked)
            (erase-buffer)
            (insert "  make the tables in reading mode better somehow  ")
            (setq reply "```json\n{\"score\": 2, \"tip\": \"Say what better means\", \"better\": \"Line one\\nLine two\\nLine three\"}\n```")
            (+agent-rate--run (current-buffer))
            (should (equal (car asked) (cons "make the tables in reading mode better somehow" (buffer-name))))
            (should (string-match-p "★★☆☆☆ Say what better means\n↳ Line one\n  Line two …\n  C-c C-r takes it"
                                    (shown)))
            ;; The same text is not asked again.
            (+agent-rate--run (current-buffer))
            (should (= (length asked) 1))
            ;; Taking the rewrite: all of it, and it is not rated again.
            (+agent/rate-take)
            (should (equal (buffer-string) "Line one\nLine two\nLine three"))
            (should (equal (shown) ""))
            (+agent-rate--run (current-buffer))
            (should (= (length asked) 1))
            (should-error (+agent/rate-take) :type 'user-error)
            ;; Fine as it is: stars only; a rewrite equal to the prompt is none.
            (erase-buffer)
            (insert "A and B, the download is fine.")
            (setq reply "{\"score\": 5, \"tip\": \"\", \"better\": \"A and B, the download is fine.\"}")
            (+agent-rate--run (current-buffer))
            (should (equal (shown) "\n★★★★★"))
            (should-not +agent-rate--better)
            ;; An answer for a prompt that changed meanwhile is dropped.
            (erase-buffer)
            (insert "a first long enough prompt here")
            (let ((+agent-rate-request-function
                   (lambda (_text _session callback)
                     (insert " and more")
                     (funcall callback "{\"score\": 1, \"tip\": \"stale\"}"))))
              (+agent-rate--run (current-buffer)))
            (should (equal (shown) ""))
            ;; Nonsense from the model shows nothing.
            (erase-buffer)
            (insert "another prompt that is long enough")
            (setq reply "I think this prompt is fine.")
            (+agent-rate--run (current-buffer))
            (should (equal (shown) ""))
            ;; Off: nothing is asked.
            (let ((+agent-rate-live nil) (n (length asked)))
              (erase-buffer)
              (insert "yet another prompt that is long enough")
              (+agent-rate--run (current-buffer))
              (should (= (length asked) n))))
        (+agent-rate-mode -1)))))

(defmacro test-agent-notify--with (&rest body)
  "BODY in a session buffer, with sending recorded in `sent' and `closed'
instead of going to the desktop, and `watching' saying whether you look."
  (declare (indent 0))
  `(progn
     (load (expand-file-name "+agent-notify" test-lisp-dir) nil t)
     (let* ((sent nil) (closed nil) (watching nil) (n 0)
            (+agent-notify-kinds '(question permission error done))
            (+agent-notify-done-min-seconds 20)
            (+agent-notify-watching-function (lambda (_) watching))
            (+agent-notify-send-function
             (lambda (_buffer kind title body)
               (push (list kind title body) sent) (cl-incf n)))
            (+agent-notify-close-function (lambda (id) (push id closed))))
       (ignore watching)
       (with-current-buffer (generate-new-buffer "*Claude Code Agent @ dotfiles*")
         (unwind-protect (progn ,@body)
           (kill-buffer (current-buffer)))))))

(ert-deftest agent-notify/a-question-is-announced-and-closed-when-answered ()
  (test-agent-notify--with
    (+agent-notify--on-event '((:event . elicitation-request)
                               (:data . ((:request-id . 7) (:message . "Which\n  colour?")))))
    (should (equal sent '((question "Claude Code Agent @ dotfiles asks" "Which colour?"))))
    (should (equal +agent-notify--open '((question . 1))))
    (+agent-notify--on-event '((:event . elicitation-response) (:data . ((:request-id . 7)))))
    (should (equal closed '(1)))
    (should-not +agent-notify--open)))

(ert-deftest agent-notify/nothing-while-you-are-looking ()
  (test-agent-notify--with
    (setq watching t)
    (+agent-notify--on-event '((:event . permission-request)
                               (:data . ((:tool-call . ((:title . "rm -rf build")))))))
    (should-not sent)
    (setq watching nil)
    (+agent-notify--on-event '((:event . permission-request)
                               (:data . ((:tool-call . ((:title . "rm -rf build")))))))
    (should (equal (car sent) '(permission "Claude Code Agent @ dotfiles needs permission" "rm -rf build")))
    ;; Looking at it closes what is still showing.
    (setq watching t)
    (+agent-notify-seen-h)
    (should (equal closed '(1)))
    (should-not +agent-notify--open)))

(ert-deftest agent-notify/only-long-turns-are-announced-as-done ()
  (test-agent-notify--with
    ;; No turn of ours (a restored session): silent.
    (+agent-notify--on-event '((:event . turn-complete)))
    (should-not sent)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1000.0)))
      (+agent-notify--on-event '((:event . input-submitted))))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 1005.0)))
      (+agent-notify--on-event '((:event . turn-complete))))
    (should-not sent)
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 2000.0)))
      (+agent-notify--on-event '((:event . input-submitted))))
    (cl-letf (((symbol-function 'float-time) (lambda (&rest _) 2200.0)))
      (+agent-notify--on-event '((:event . turn-complete))))
    (should (equal sent '((done "Claude Code Agent @ dotfiles is waiting for you" "Finished after 3 min"))))
    ;; The next prompt takes it away.
    (+agent-notify--on-event '((:event . input-submitted)))
    (should (equal closed '(1)))))

(ert-deftest agent-notify/the-context-warning-names-the-session ()
  ;; The hook knows an id; with several sessions the notification must say which.
  (test-agent-notify--with
    (rename-buffer "*Claude @ dotfiles: A session with quite a long title to wrap*" t)
    (setq-local major-mode 'agent-shell-mode)
    (setq-local agent-shell--state '((:session . ((:id . "id-1")))))
    (let ((other (generate-new-buffer "*Claude @ vault: Another*")))
      (unwind-protect
          (progn
            (with-current-buffer other
              (setq-local major-mode 'agent-shell-mode)
              (setq-local agent-shell--state '((:session . ((:id . "id-2"))))))
            (should (eq (+agent-notify-session-buffer "id-2") other))
            ;; Sent although you look at it: what to do stands in no buffer yet.
            (setq watching t)
            (should (eq (+agent-notify-context "id-1" 12) t))
            (pcase-let ((`(,kind ,title ,body) (car sent)))
              (should (eq kind 'context))
              (should (equal title "Claude: 12% context left"))
              (should (<= (length title) 30))
              (should (string-prefix-p "Claude @ dotfiles: A session with quite a\nlong title to wrap\n" body))
              (should (string-search "/compact" body))
              ;; No line the notification daemon would cut.
              (should (seq-every-p (lambda (line) (<= (length line) 41)) (split-string body "\n"))))
            (should (equal +agent-notify--open '((context . 1))))
            ;; A second warning replaces the first.
            (+agent-notify-context "id-1" 8)
            (should (equal closed '(1)))
            (should (equal +agent-notify--open '((context . 2))))
            ;; A session that is not agent-shell's: the hook announces it itself.
            (should-not (+agent-notify-context "id-9" 12)))
        (kill-buffer other)))))

(ert-deftest agent-notify/one-of-a-kind-and-kinds-can-be-switched-off ()
  (test-agent-notify--with
    (+agent-notify--on-event '((:event . error) (:data . ((:message . "overloaded")))))
    (+agent-notify--on-event '((:event . error) (:data . ((:message . "overloaded again")))))
    (should (= (length sent) 2))
    (should (equal closed '(1)))        ; the first made way for the second
    (should (equal +agent-notify--open '((error . 2))))
    (let ((+agent-notify-kinds '(question)))
      (+agent-notify--on-event '((:event . error) (:data . ((:message . "third"))))))
    (should (= (length sent) 2))
    (should (equal (+agent-notify--duration 45) "45 s"))
    (should (equal (+agent-notify--duration 3900) "1 h 05 min"))))

(ert-deftest agent/compose-highlights-markdown ()
  (test-agent--load)
  (with-temp-buffer
    (text-mode)
    (insert "# Title\nsee `code` and **bold** in @file.el\n")
    (+agent-compose-font-lock-h)
    (font-lock-ensure)
    (should (eq (get-text-property 3 'face) 'markdown-header-face-1))
    (goto-char (point-min))
    (search-forward "`code")
    (should (eq (get-text-property (1- (point)) 'face) 'markdown-inline-code-face))
    (search-forward "@fi")
    (should (eq (get-text-property (1- (point)) 'face) 'font-lock-constant-face))))

;;; +completion: dismissing the popup

(ert-deftest completion/dismissed-popup-stays-away-until-the-word-ends ()
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "tog")
    (cl-letf (((symbol-function 'corfu-quit) #'ignore))
      (+corfu/dismiss))
    (insert "eth")                       ; same word: no popup
    (should (+corfu--still-dismissed-p 'tick))
    (insert " to")                       ; a new word: popups again
    (should-not (+corfu--still-dismissed-p 'tick))
    (should-not +corfu--dismissed)))

(ert-deftest completion/escape-keys-fall-back-without-a-popup ()
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (let ((filter (+corfu--dismiss-filter 'evil-escape)))
    (cl-letf (((symbol-function '+corfu--popup-p) (lambda () nil)))
      (should (eq (funcall filter nil) 'evil-escape)))
    (cl-letf (((symbol-function '+corfu--popup-p) (lambda () t)))
      (should (eq (funcall filter nil) '+corfu/dismiss)))))

;;; +desktop: datapass

(ert-deftest datapass/failed-fetch-marks-the-number-stale ()
  ;; datapass fails when the volume is used up (no figures on the page);
  ;; the old number must not keep claiming data left.
  (load (expand-file-name "+desktop" test-lisp-dir) nil t)
  (let* ((dir (make-temp-file "datapass" t))
         (exec-path (cons dir exec-path))
         (process-environment (cons (concat "PATH=" dir ":" (getenv "PATH")) process-environment))
         (+datapass--cache '((percentage . 40.0) (remaining_gb . 6.0)))
         (+datapass--error nil)
         (+datapass-history-file (expand-file-name "history.eld" dir)))
    (unwind-protect
        ;; Whatever network the tests run on.
        (cl-letf (((symbol-function '+datapass-network) (lambda () 'unknown)))
          (with-temp-file (expand-file-name "datapass" dir)
            (insert "#!/bin/sh\necho 'Error: Data not found in HTML: Could not find data usage information' >&2\nexit 1\n"))
          (set-file-modes (expand-file-name "datapass" dir) #o755)
          (+datapass--refresh)
          (with-timeout (5 (error "datapass stub didn't finish"))
            (while (not +datapass--error) (accept-process-output nil 0.05)))
          (should (string-match-p "Data not found" (cdr +datapass--error)))
          (let ((segment (+datapass-modeline)))
            (should (equal (substring-no-properties segment) " 6GB?"))
            (should (eq (get-text-property 1 'face segment) 'shadow))
            (should (string-match-p "Stale" (get-text-property 1 'help-echo segment))))
          ;; A good fetch clears it.
          (with-temp-file (expand-file-name "datapass" dir)
            (insert "#!/bin/sh\necho '{\"percentage\": 50.0, \"remaining_gb\": 5.0}'\n"))
          (+datapass--refresh)
          (with-timeout (5 (error "datapass stub didn't finish"))
            (while +datapass--error (accept-process-output nil 0.05)))
          (should (equal (substring-no-properties (+datapass-modeline)) " 5GB"))
          ;; From another network nothing is asked, and the figure stays good.
          (cl-letf (((symbol-function '+datapass-network) (lambda () "Elsewhere"))
                    ((symbol-function 'start-process) (lambda (&rest _) (error "Asked"))))
            (+datapass--refresh)
            (should-not +datapass--error))
          ;; A new session starts with the last reading.
          (setq +datapass--cache nil +datapass--fetched nil)
          (+datapass--recall)
          (should (equal (alist-get 'remaining_gb +datapass--cache) 5.0))
          (should (time-less-p (time-subtract nil +datapass--fetched) 60)))
      (delete-directory dir t))))

;;; +perf: undo history written when idle

(ert-deftest perf/undo-history-is-written-later-and-only-if-unchanged ()
  (load (expand-file-name "+perf" test-lisp-dir) nil t)
  (let ((writes 0))
    (cl-letf (((symbol-function 'undo-tree-save-history-from-hook)
               (lambda () (cl-incf writes) nil)))
      (advice-add 'undo-tree-save-history-from-hook :around #'+perf-undo-save-later-a)
      (unwind-protect
          (with-temp-buffer
            ;; At save: nothing written, a write pending, the file still written (nil).
            (should-not (undo-tree-save-history-from-hook))
            (should (= writes 0))
            (should (timerp +perf--undo-save-timer))
            ;; Idle, buffer as saved: written.
            (+perf--undo-save-now (current-buffer))
            (should (= writes 1))
            (should-not +perf--undo-save-timer)
            ;; Changed since the save: its hash wouldn't match the file; skipped.
            (undo-tree-save-history-from-hook)
            (insert "x")
            (+perf--undo-save-now (current-buffer))
            (should (= writes 1)))
        (advice-remove 'undo-tree-save-history-from-hook #'+perf-undo-save-later-a)))))

;;; +prose: reading mode

(ert-deftest prose/reading-mode-lays-out-and-restores-exactly ()
  (require 'org)                        ; alone, the let below would be first to bind its hook
  (load (expand-file-name "+prose" test-lisp-dir) nil t)
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (setq-local header-line-format "where")
    (display-line-numbers-mode 1)
    (+prose/reading-mode 1)
    (should-not display-line-numbers-mode)
    (should-not header-line-format)
    (should (equal line-spacing 0.25))
    (should org-hide-emphasis-markers)
    (should visual-line-mode)
    (+prose/reading-mode -1)
    (should display-line-numbers-mode)
    (should (equal header-line-format "where"))
    (should-not (local-variable-p 'line-spacing))
    (should-not (local-variable-p 'org-hide-emphasis-markers))
    (should-not visual-line-mode)))

(ert-deftest prose/reading-column-grows-to-the-widest-table ()
  (require 'org)
  (load (expand-file-name "+prose" test-lisp-dir) nil t)
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (insert "Some prose.\n")
    (should-not (+prose--reading-table-width))
    (should (= (+prose--reading-column) +prose-reading-width))
    ;; The row with a link is longer in the file than on screen: the rule is widest.
    (insert "| a | b |\n|" (make-string 98 ?-) "|\n"
            "| [[https://example.org/" (make-string 150 ?x) "][link]] | b |\n")
    (should (= (+prose--reading-table-width) 100))
    (should (= (+prose--reading-column) 101))
    (+prose/reading-mode 1)
    (should (= visual-fill-column-width 101))
    (+prose/reading-mode -1)
    (should-not (local-variable-p 'visual-fill-column-width)))
  ;; A row wider than its rule (a table not aligned yet) counts as well.
  (with-temp-buffer
    (let ((org-mode-hook nil)) (org-mode))
    (insert "|---|\n| " (make-string 90 ?y) " |\n")
    (should (= (+prose--reading-table-width) 94))))

;;; +usage-analytics

(ert-deftest usage-analytics/data ()
  "Active time, invocation kinds, days, the heatmap grid, keys to learn."
  (load (expand-file-name "+usage" test-lisp-dir) nil t)
  (load (expand-file-name "+usage-flows" test-lisp-dir) nil t)
  (load (expand-file-name "+usage-analytics" test-lisp-dir) nil t)
  (should (equal (mapcar #'+usage-analytics-invoked-by '(nil "M-x" "SPC f f" "<mouse-1>" "C-x C-s" "SPC"))
                 '("other" "M-x" "leader (SPC)" "mouse" "keys" "leader (SPC)")))
  ;; Older records hold the name as it was typed after M-x or SPC :.
  (should (equal (mapcar #'+usage-analytics-invoked-by
                         '("M-x + u s a g e / r e p o r t RET" "SPC : f o o RET" "SPC : " "M-x"))
                 '("M-x" "M-x" "leader (SPC)" "M-x")))
  ;; New ones say "M-x" whatever key the runner is on.
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "<f5> :") #'execute-extended-command)
    (define-key map (kbd "<f5> f") #'find-file)
    (with-temp-buffer
      (use-local-map map)
      (should (equal (+usage-run-by (kbd "<f5> : f o o RET")) "M-x"))
      (should-not (+usage-run-by (kbd "<f5> :")))      ; the runner itself
      (should-not (+usage-run-by (kbd "<f5> f")))
      (should-not (+usage-run-by (kbd "a")))
      (should-not (+usage-run-by []))))
  (let* ((t0 (float-time (encode-time (list 0 0 10 2 12 2026 nil -1 nil)))) ; Wed 10:00
         ;; (START END COMMAND COUNT KEYS MODE PROJECT EDITED)
         (events (list (list t0 t0 'find-file 1 "SPC f f" 'org-mode "vault" nil)
                       (list (+ t0 10) (+ t0 40) 'self-insert-command 30 "a" 'org-mode "vault" t)
                       (list (+ t0 1000) (+ t0 1000) 'save-buffer 1 "M-x" 'org-mode "vault" nil)
                       (list (+ t0 1010) (+ t0 1010) 'test-ua-unbound 3 "M-x" 'text-mode nil nil)
                       (list (+ t0 86400 86400) (+ t0 86400 86400) 'save-buffer 1 "C-x C-s" 'org-mode "x" nil)))
         (+usage-idle-gap 300)
         (active (+usage-analytics-active events)))
    ;; The pause before counts when under the gap: 10 s, then 30 s typing;
    ;; 960 s and two days are away.
    (should (equal (mapcar #'cdr active) '(0 40.0 0 10.0 0)))
    (should (equal (+usage-analytics-sum-by (lambda (e) (nth 5 e)) active)
                   '((org-mode . 40.0) (text-mode . 10.0))))
    ;; Days: the empty one between is filled in; typing is not a command.
    (should (equal (mapcar (lambda (d) (list (car d) (caddr d))) (+usage-analytics-days active))
                   '(("2026-12-02" 5) ("2026-12-03" 0) ("2026-12-04" 1))))
    (should (equal (mapcar #'+usage-analytics--n '(5 1234 252622 1234567)) '("5" "1 234" "252 622" "1 234 567")))
    ;; Wednesday 10:00 is row 2, column 10.
    (should (= (aref (+usage-analytics-grid active) (+ (* 24 2) 10)) 50.0))
    (cl-letf (((symbol-function 'where-is-internal)
               (lambda (cmd &rest _) (and (eq cmd 'save-buffer) [24 19]))))
      (should (equal (+usage-analytics-keys-to-learn events)
                     '(((save-buffer 1 "C-x C-s")) nil)))
      ;; An M-x left with C-g records M-x itself: not a key to learn.
      (should (equal (+usage-analytics-keys-to-learn
                      (list (list t0 t0 (quote execute-extended-command) 1 "M-x" (quote org-mode) nil nil)))
                     (quote (nil nil))))
      ;; Only one M-x of test-ua-unbound per event: under three is not worth a key.
      (setf (nth 3 (nth 3 events)) 1)
      (let ((events (append events (list (nth 3 events) (nth 3 events)))))
        (should (equal (cadr (+usage-analytics-keys-to-learn events)) '((test-ua-unbound 3 nil))))))))

(ert-deftest usage-analytics/renders-as-text ()
  "Without SVG (batch) every section renders as text."
  (load (expand-file-name "+usage-analytics" test-lisp-dir) nil t)
  (let ((t0 (- (float-time) 3600)))
    (cl-letf (((symbol-function '+usage-analytics--events)
               (lambda () (list (list t0 t0 'find-file 1 "SPC f f" 'org-mode "vault" nil)
                                (list (+ t0 5) (+ t0 9) 'self-insert-command 12 "a" 'org-mode "vault" t)
                                (list (+ t0 20) (+ t0 20) 'test-ua-x 1 "M-x" 'text-mode nil nil))))
              ((symbol-function '+usage--merged) (lambda () '((find-file ("SPC f f" . 5) ("C-x C-f" . 2)))))
              ((symbol-function '+usage--events-merged)
               (lambda () '(:time nil :cancelled (((prefix . "SPC g") . 4) ((minibuffer . "x") . 1))))))
      (with-temp-buffer
        (+usage-analytics--render)
        (let ((text (buffer-string)))
          (dolist (s '("Usage analytics" "Figures" "Per day" "When" "Invoked by" "Most used commands"
                       "SPC f f ×5" "modes" "projects" "no project" "Keys to learn" "SPC g"))
            (should (string-match-p (regexp-quote s) text))))))))

;;; +prompt-analytics-agents

(ert-deftest prompt-analytics-agents/cost-parse-dedup ()
  (load (expand-file-name "+prompt-analytics-agents" test-lisp-dir) nil t)
  ;; The longest prefix wins: opus-5-5 is not priced as opus-5.
  (should (equal (+prompt-analytics-agents-prices-for "claude-opus-5-5") '(4.0 20.0 0.20)))
  (should (equal (+prompt-analytics-agents-prices-for "claude-opus-4-6") '(5.0 25.0 0.50)))
  (should (equal (+prompt-analytics-agents-prices-for "claude-haiku-4-5-20251001") '(1.0 5.0 0.10)))
  (should-not (+prompt-analytics-agents-prices-for "gpt-9"))
  ;; 1M in + 1M out + 1M 5m-write + 1M 1h-write + 1M read on Opus 5.5:
  ;; 4 + 20 + 5 + 8 + 0.2.
  (should (< (abs (- (+prompt-analytics-agents-cost
                      (list "m" 0 "claude-opus-5-5" "terminal" 1e6 1e6 1e6 1e6 1e6))
                     37.2))
             1e-9))
  (let* ((dir (make-temp-file "proj" t))
         (a (expand-file-name "near/-home-wap-dotfiles/s1.jsonl" dir))
         (b (expand-file-name "near/-home-wap-dotfiles/s1/subagents/agent-x.jsonl" dir))
         (far (expand-file-name "far/-home-other-dotfiles/s9.jsonl" dir))
         (+agent-logs-roots `((nil . ,(expand-file-name "near" dir)) ("inari" . ,(expand-file-name "far" dir))))
         (+agent-logs-directory (expand-file-name "slim/" dir))
         (+prompt-analytics-agents-cache-file (expand-file-name "cache.eld" dir))
         (+prompt-analytics-agents-file (expand-file-name "sums.eld" dir))
         (+prompt-analytics-agents--cache nil)
         (answer (lambda (id time entrypoint in out)
                   (concat (json-serialize
                            `(:type "assistant" :timestamp ,time :entrypoint ,entrypoint
                              :message (:id ,id :model "claude-opus-5-5" :content []
                                        :usage (:input_tokens ,in :output_tokens ,out :cache_read_input_tokens 5
                                                :cache_creation (:ephemeral_5m_input_tokens 3 :ephemeral_1h_input_tokens 4)))))
                           "\n"))))
    (skip-unless (executable-find "jq"))
    (unwind-protect
        (progn
          (dolist (f (list a b far)) (make-directory (file-name-directory f) t))
          (let ((msg1 (funcall answer "msg1" "2026-12-04T08:12:36.204Z" "sdk-ts" 3 9)))
            ;; An answer is logged once a block, and again in a resumed session.
            (write-region (concat msg1 msg1 (funcall answer "msg2" "2026-12-04T08:50:00Z" "sdk-ts" 1 2)
                                  (funcall answer "msg3" "2026-12-04T09:00:00Z" "cli" 1 2))
                          nil a nil 'silent)
            (write-region (concat msg1 (funcall answer "msg4" "2026-12-04T08:55:00Z" "sdk-ts" 10 20)) nil b nil 'silent)
            (write-region (funcall answer "msg5" "2026-12-04T10:00:00Z" "cli" 7 7) nil far nil 'silent))
          (set-file-times a (time-subtract nil 100))
          (should (= (length (+prompt-analytics-agents-stale)) 3))
          (+prompt-analytics-agents-batch)
          (should-not (+prompt-analytics-agents-stale))
          (let ((rows (sort (+prompt-analytics-agents-rows) (lambda (x y) (< (nth 1 x) (nth 1 y))))))
            ;; Summed by hour, model and way in; a subagent's log belongs to its
            ;; session and project; another machine is named.
            (should (equal (mapcar (lambda (r) (cons (car r) (nthcdr 2 r))) rows)
                           '((3 "claude-opus-5-5" "agent-shell" 14 31 9 12 15 "s1" "dotfiles")
                             (1 "claude-opus-5-5" "terminal" 1 2 3 4 5 "s1" "dotfiles")
                             (1 "claude-opus-5-5" "terminal" 7 7 3 4 5 "s9" "inari:dotfiles"))))
            (should (= (nth 1 (car rows)) (float-time (date-to-time "2026-12-04T08:12:36.204Z")))))
          (should (= (length (+prompt-analytics-agents-rows (date-to-time "2026-12-04T08:55:00Z"))) 2))
          (cl-letf (((symbol-function '+prompt-analytics-agents-transcripts) #'ignore))
            (with-temp-buffer
              (+prompt-analytics-agents-insert (lambda (title) (insert title "\n")))
              (should (string-match-p "^  Machine " (buffer-string)))
              (should (string-match-p "^  inari +1 +1 " (buffer-string)))
              (should (string-search "2 sessions  ·  5 answers" (buffer-string)))))
          ;; A log that grew is read again; one that is gone stays known.
          (write-region (funcall answer "msg6" "2026-12-04T09:10:00Z" "cli" 1 1) nil a t 'silent)
          (delete-file far)
          (should (equal (mapcar #'car (+prompt-analytics-agents-stale)) (list a)))
          (+prompt-analytics-agents-batch)
          (should (= (apply #'+ (mapcar #'car (+prompt-analytics-agents-rows))) 6))
          (should-not (file-exists-p (+agent-logs-slim-file far))))
      (delete-directory dir t))))

(ert-deftest agent-logs/the-extract-grows-with-the-transcript ()
  "Only what was appended is read; a half line waits, a broken one is left
out, a rewritten or stopped one is put right."
  (skip-unless (executable-find "jq"))
  (load (expand-file-name "+agent-logs" test-lisp-dir) nil t)
  (let* ((dir (make-temp-file "agent-logs" t))
         (+agent-logs-roots `((nil . ,dir) ("inari" . ,(expand-file-name "copy" dir))))
         (+agent-logs-directory (expand-file-name "slim/" dir))
         (log (expand-file-name "-home-me-x/s.jsonl" dir))
         (line (lambda (text) (format "{\"type\":\"user\",\"timestamp\":\"T\",\"message\":{\"content\":\"%s\"}}\n" text)))
         (texts (lambda ()
                  (with-temp-buffer
                    (+agent-logs-jq log ".message.content")
                    (split-string (buffer-string) "[\"\n]+" t))))
         (append-to (lambda (text) (write-region text nil log t 'silent))))
    (unwind-protect
        (progn
          (make-directory (file-name-directory log) t)
          (funcall append-to (concat (funcall line "one") "{\"type\":\"api-request-blob\",\"x\":1}\n"
                                     "{\"type\":\"progress\"}\n" "{broken\n" (funcall line "zwei ü")
                                     (substring (funcall line "three") 0 20)))
          (should (equal (funcall texts) '("one" "zwei ü")))
          (should (= (file-modes (+agent-logs-slim-file log)) #o600))
          (funcall append-to (substring (funcall line "three") 20))
          ;; From the middle on: the start is not read again.
          (let ((+agent-logs--jq "fromjson | {message:{content:(\"new \"+.message.content)}}"))
            (should (equal (funcall texts) '("one" "zwei ü" "new three"))))
          ;; Pieces smaller than a line.
          (let ((+agent-logs-chunk 7))
            (funcall append-to (concat (funcall line "four") (funcall line "five")))
            (should (equal (funcall texts) '("one" "zwei ü" "new three" "four" "five"))))
          ;; A run that was stopped had added something and not noted it.
          (write-region "{\"message\":{\"content\":\"half" nil (+agent-logs-slim-file log) t 'silent)
          (funcall append-to (funcall line "six"))
          (should (equal (last (funcall texts) 2) '("five" "six")))
          ;; Another text at the same place: from the start.
          (write-region (mapconcat line '("a" "b" "c" "d" "e" "f" "g" "h" "i" "j")) nil log nil 'silent)
          (should (equal (funcall texts) '("a" "b" "c" "d" "e" "f" "g" "h" "i" "j")))
          ;; The same by a command, in an Emacs of its own.
          (funcall append-to (funcall line "k"))
          (with-temp-buffer
            (let ((command (append (+agent-logs-emacs (expand-file-name "+agent-logs.el" test-lisp-dir) '+agent-logs-batch)
                                   (list log))))
              (should (eq 0 (apply #'call-process (car command) nil nil nil (cdr command)))))
            (insert-file-contents (+agent-logs-slim-file log))
            (should (string-match-p "\"j\".*\n.*\"k\".*\n\\'" (buffer-string))))
          (should (equal (+agent-logs-project log) "x"))
          (should (equal (+agent-logs-project "/elsewhere/-home-me/s.jsonl") "~"))
          ;; Writing the file does not let the next Emacs in.
          (let ((file (expand-file-name "locked" dir)))
            (+agent-logs--with-lock file (lambda ()
                                           (write-region "x" nil file nil 'silent)
                                           (should (eq t (file-locked-p (concat file ".lock"))))))
            (should-not (file-locked-p (concat file ".lock"))))
          ;; The extract goes with its transcript.
          (delete-file log)
          (+agent-logs-prune)
          (should-not (directory-files +agent-logs-directory nil "jsonl")))
      (delete-directory dir t))))

(ert-deftest prompt-analytics-agents/calendar-and-section ()
  (load (expand-file-name "+prompt-analytics-agents" test-lisp-dir) nil t)
  (let* ((days (make-hash-table :test #'equal))
         (end (encode-time (list 0 0 12 3 12 2026 nil -1 nil))) ; a Thursday
         cal)
    (puthash "2026-12-01" 5.0 days)
    (setq cal (+prompt-analytics-agents-calendar days 2 end))
    (should (= (length (car cal)) 2))
    ;; Last week: Mon 11-30 … Thu 12-03, nothing after.
    (should (equal (nth 6 (car cal))  nil))
    (should (equal (mapcar #'car (delq nil (cadr (car cal)))) '("2026-11-30" "2026-12-01" "2026-12-02" "2026-12-03")))
    (should (equal (cdr (nth 1 (cadr (car cal)))) 5.0))
    (should (member "Nov" (mapcar #'cdr (cdr cal)))))
  (let ((now (float-time)) (+prompt-analytics-subscription-monthly 100))
    (cl-letf (((symbol-function '+prompt-analytics-agents-rows)
               (lambda (&optional _)
                 (list (list 1 (- now 100) "claude-opus-5-5" "agent-shell" 1e6 0 0 0 0 "s1" "dotfiles")
                       (list 1 (- now 50) "claude-fable-5-2" "terminal" 0 1e6 0 0 0 "s2" "vault"))))
              ((symbol-function '+prompt-analytics-agents-transcripts) (lambda () nil)))
      (with-temp-buffer
        (+prompt-analytics-agents-insert (lambda (title) (insert title "\n")))
        (let ((text (buffer-string)))
          (dolist (s '("Agent sessions" "2 sessions" "worth $44.00" "in these 1 day: saved $40.67" "agent-shell" "claude-fable-5-2" "vault"))
            (should (string-match-p (regexp-quote s) text))))))))

;;; +org-archive

(ert-deftest org-archive/old-finished-entries-move ()
  "Old finished entries are found (CLOSED or a note date) and archived;
recent, undated and half-done ones stay."
  (require 'org)
  (require 'org-archive)
  (load (expand-file-name "+org-archive" test-lisp-dir) nil t)
  (let* ((org-directory (file-name-as-directory (make-temp-file "vault" t)))
         (+org-archive-files '("backlog.org"))
         (org-todo-keywords '((sequence "TODO" "|" "DONE" "KILL")))
         (org-archive-location (concat (+org-archive-file) "::* From %s"))
         (file (expand-file-name "backlog.org" org-directory))
         (now (encode-time (list 0 0 12 5 12 2026 nil -1 nil))))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert "* TODO open\n"
                    "* DONE closed long ago\nCLOSED: [2026-10-01 Thu 10:00]\n"
                    "* DONE noted long ago\n*Done [2026-10-20 Tue 09:00]:* yes\n"
                    "* DONE recent\nCLOSED: [2026-12-01 Tue 10:00]\n"
                    "* DONE no date\n"
                    "* DONE parent with an open child\nCLOSED: [2026-10-01 Thu 10:00]\n** TODO child\n"
                    "* Section\n** KILL killed long ago\nCLOSED: [2026-09-01 Tue 10:00]\n*** DONE its child\n"))
          (let ((cands (+org-archive-candidates 30 now)))
            (should (equal (mapcar #'cadr cands) '("closed long ago" "noted long ago" "killed long ago"))))
          (cl-letf (((symbol-function 'yes-or-no-p) (lambda (&rest _) t))
                    ((symbol-function 'current-time) (lambda () now)))
            (+org/archive-old))
          (let ((left (with-temp-buffer (insert-file-contents file) (buffer-string)))
                (archive (with-temp-buffer (insert-file-contents (+org-archive-file)) (buffer-string))))
            (dolist (h '("open" "recent" "no date" "parent with an open child" "Section"))
              (should (string-match-p (regexp-quote h) left)))
            (dolist (h '("closed long ago" "noted long ago" "killed long ago" "its child"))
              (should-not (string-match-p (regexp-quote h) left))
              (should (string-match-p (regexp-quote h) archive)))
            (should (string-match-p "^\\* From .*backlog.org" archive))))
      (dolist (b (buffer-list))
        (when (and (buffer-file-name b) (string-prefix-p org-directory (buffer-file-name b)))
          (with-current-buffer b (set-buffer-modified-p nil)) (kill-buffer b)))
      (delete-directory org-directory t))))

(ert-deftest firefox/lz4-block-literals-matches-and-overlap ()
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  ;; "abc", then a match of 9 at offset 3 (it runs into itself), then "X"
  (should (equal (+firefox-lz4-block (unibyte-string #x35 ?a ?b ?c 3 0 #x10 ?X) 0)
                 "abcabcabcabcX"))
  ;; 20 literals (15 in the token, 5 more), a match that does not overlap
  (let ((text "0123456789abcdefghij"))
    (should (equal (+firefox-lz4-block
                    (concat (unibyte-string #xf0 5) text (unibyte-string 20 0 #x20 ?! ?!)) 0)
                   (concat text "0123" "!!"))))
  ;; an offset before the start is damage, not a crash
  (should-error (+firefox-lz4-block (unibyte-string #x10 ?a 9 0 #x10 ?X) 0))
  ;; the file form: magic, four bytes of size, the block; UTF-8 inside
  (let ((file (make-temp-file "session" nil ".jsonlz4")))
    (unwind-protect
        (let ((coding-system-for-write 'binary)
              (payload (encode-coding-string "{\"ä\":1}" 'utf-8)))
          (write-region (concat "mozLz40\0" (unibyte-string 0 0 0 0)
                                (unibyte-string (ash (length payload) 4)) payload)
                        nil file nil 'silent)
          (should (equal (+firefox-mozlz4-decode file) "{\"ä\":1}"))
          (write-region "nope" nil file nil 'silent)
          (should-error (+firefox-mozlz4-decode file)))
      (delete-file file))))

(ert-deftest firefox/session-tabs-current-page-newest-first ()
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (let ((tabs (+firefox-session-tabs
               "{\"windows\":[{\"tabs\":[
                  {\"index\":2,\"lastAccessed\":1000,
                   \"entries\":[{\"url\":\"https://a.example/1\",\"title\":\"A1\"},
                                {\"url\":\"https://a.example/2\",\"title\":\"A2\"}]},
                  {\"lastAccessed\":3000,\"entries\":[{\"url\":\"https://b.example/\",\"title\":\"\"}]},
                  {\"lastAccessed\":4000,\"entries\":[{\"url\":\"about:newtab\",\"title\":\"New Tab\"}]},
                  {\"lastAccessed\":5000,\"entries\":[]}]},
                 {\"tabs\":[{\"index\":9,\"lastAccessed\":2000,
                   \"entries\":[{\"url\":\"https://c.example/\",\"title\":\"C\"}]}]}]}")))
    (should (equal tabs '(("https://b.example/" "https://b.example/" 3000)
                          ("C" "https://c.example/" 2000)
                          ("A2" "https://a.example/2" 1000))))))

(ert-deftest firefox/an-open-tab-is-switched-to-when-brotab-answers ()
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (require 'browse-url)
  (let* ((dir (file-name-as-directory (make-temp-file "bt" t)))
         (log (expand-file-name "log" dir))
         (+firefox-brotab-program (expand-file-name "bt" dir))
         (+firefox-tab-backend 'brotab)
         (+firefox-focus-function nil)
         (tab (propertize (+firefox--candidate "Open" "https://example.org/open" nil) '+firefox-tab t))
         opened)
    (unwind-protect
        (cl-letf (((symbol-function 'browse-url-firefox) (lambda (url &rest _) (push url opened)))
                  ((symbol-function 'browse-url) (lambda (url &rest _) (push url opened))))
          (with-temp-file +firefox-brotab-program
            (insert "#!/bin/sh\nif [ \"$1\" = list ]; then\n"
                    "printf 'a.1.7\\tOther\\thttps://example.org/open/else\\n'\n"
                    "printf 'a.1.9\\tOpen\\thttps://example.org/open\\n'\n"
                    "else echo \"$@\" > " (shell-quote-argument log) "; fi\n"))
          (set-file-modes +firefox-brotab-program #o755)
          ;; The tab with exactly this URL, by its id; nothing is opened.
          (+firefox-open tab)
          (with-timeout (5) (while (not (file-exists-p log)) (sleep-for 0.05)))
          (should (equal (string-trim (with-temp-buffer (insert-file-contents log) (buffer-string)))
                         "activate --focused a.1.9"))
          (should-not opened)
          ;; A bookmark is opened, whatever tabs there are.
          (+firefox-open (+firefox--candidate "Open" "https://example.org/open" nil))
          (should (equal opened '("https://example.org/open")))
          ;; BroTab without a browser (no lines), or gone: the tab's page is opened.
          (with-temp-file +firefox-brotab-program (insert "#!/bin/sh\necho\n"))
          (+firefox-open tab)
          (should (= (length opened) 2))
          (let ((+firefox-brotab-program (expand-file-name "missing" dir)))
            (+firefox-open tab)
            (should (= (length opened) 3))))
      (delete-directory dir t))))

(ert-deftest firefox/engines-of-a-file-written-by-home-manager ()
  "There Firefox's own engines have an id and no name; ours have both."
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (let ((+firefox-known-engines '(("DuckDuckGo" "@ddg" "https://duckduckgo.com/?q={searchTerms}"))))
    (should (equal (+firefox--engines-from
                    (concat
                     "{\"metaData\":{\"defaultEngineId\":\"brave\",\"useSavedOrder\":true},\"engines\":["
                     "{\"id\":\"ddg\",\"_isAppProvided\":true,\"_metaData\":{\"order\":1}},"
                     "{\"id\":\"unknown\",\"_isAppProvided\":true,\"_metaData\":{\"order\":2}},"
                     "{\"id\":\"brave\",\"_name\":\"Brave\",\"_metaData\":{\"order\":3},"
                     "\"_urls\":[{\"template\":\"https://search.brave.com/search?q={searchTerms}\"}]},"
                     "{\"id\":\"github\",\"_name\":\"GitHub\",\"_definedAliases\":[\"@gh\"],\"_metaData\":{\"order\":4},"
                     "\"_urls\":[{\"template\":\"https://github.com/search?q={searchTerms}\"}]}]}"))
                   '(("Brave" nil "https://search.brave.com/search?q={searchTerms}")
                     ("DuckDuckGo" "@ddg" "https://duckduckgo.com/?q={searchTerms}")
                     ("GitHub" "@gh" "https://github.com/search?q={searchTerms}"))))))

(ert-deftest firefox/engines-of-the-profile-with-aliases-and-addresses ()
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (let* ((+firefox-known-engines '(("Google" "@google" "https://www.google.com/search?q={searchTerms}")))
         (engines
          (+firefox--engines-from
           (concat
            "{\"version\":13,\"metaData\":{\"defaultEngineId\":\"kagi-id\"},\"engines\":["
            "{\"id\":\"google\",\"_name\":\"Google\",\"_isConfigEngine\":true,\"_metaData\":{\"order\":1}},"
            "{\"id\":\"x\",\"_name\":\"Unknown\",\"_isConfigEngine\":true,\"_metaData\":{}},"
            "{\"id\":\"h\",\"_name\":\"Hidden\",\"_metaData\":{\"hidden\":true,\"order\":2}},"
            "{\"id\":\"gh\",\"_name\":\"GitHub\",\"_metaData\":{\"alias\":\"@gh\",\"order\":9},"
            "\"_urls\":[{\"params\":[],\"rels\":[],\"template\":\"https://github.com/search?q={searchTerms}\"}]},"
            "{\"id\":\"cr\",\"_name\":\"crates.io\",\"_metaData\":{\"alias\":\"crates\",\"order\":11},"
            "\"_urls\":[{\"params\":[{\"name\":\"q\",\"value\":\"{searchTerms}\"}],\"template\":\"https://crates.io/search\"}]},"
            "{\"id\":\"kagi-id\",\"_name\":\"Kagi\",\"_metaData\":{\"order\":8},\"_urls\":["
            "{\"template\":\"https://kagisuggest.com/api?q={searchTerms}\",\"type\":\"application/x-suggestions+json\"},"
            "{\"template\":\"https://kagi.com/search?q={searchTerms}\"}]}]}"))))
    ;; The default first, then Firefox's order; a hidden one is left out.
    (should (equal (mapcar #'car engines) '("Kagi" "Google" "GitHub" "crates.io" "Unknown")))
    ;; The results page, not the suggestions.
    (should (equal (nth 2 (assoc "Kagi" engines)) "https://kagi.com/search?q={searchTerms}"))
    ;; One of Firefox's own: alias and address from the table; none for an unknown one.
    (should (equal (cdr (assoc "Google" engines)) '("@google" "https://www.google.com/search?q={searchTerms}")))
    (should (equal (cdr (assoc "Unknown" engines)) '(nil nil)))
    ;; Parameters kept apart become the query string; the query is escaped.
    (should (equal (+firefox--engine-url (assoc "crates.io" engines) "serde json")
                   "https://crates.io/search?q=serde%20json"))
    (should (equal (+firefox--engine-url (assoc "GitHub" engines) "a&b c++")
                   "https://github.com/search?q=a%26b%20c%2B%2B"))
    (should-not (+firefox--engine-url (assoc "Unknown" engines) "x"))
    ;; An alias, with or without its @, and the rest is the query.
    (should (equal (+firefox--engine-for "gh consult  orderless" engines)
                   (cons (assoc "GitHub" engines) "consult  orderless")))
    (should (equal (car (+firefox--engine-for "@GH x" engines)) (assoc "GitHub" engines)))
    (should (equal (car (+firefox--engine-for "crates serde" engines)) (assoc "crates.io" engines)))
    (should-not (+firefox--engine-for "gh" engines))
    (should-not (+firefox--engine-for "github consult" engines))
    ;; What is typed and matches nothing.
    (let (opened)
      (cl-letf (((symbol-function '+firefox-engines) (lambda () engines))
                ((symbol-function '+firefox--browse) (lambda (url) (push url opened))))
        (+firefox-go "gh emacs")
        (+firefox-go "https://example.org/a b")
        (+firefox-go "about:config")
        (+firefox-go "example.org/path")
        (+firefox-go "what is a monad")
        (should (equal (reverse opened)
                       '("https://github.com/search?q=emacs"
                         "https://kagi.com/search?q=https%3A%2F%2Fexample.org%2Fa%20b"
                         "about:config"
                         "https://example.org/path"
                         "https://kagi.com/search?q=what%20is%20a%20monad")))))))

(ert-deftest firefox/bridge-asks-through-the-pipe-and-reads-the-answer ()
  (skip-unless (and (executable-find "mkfifo") (executable-find "timeout")))
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (let* ((dir (directory-file-name (make-temp-file "bridge" t)))
         (process-environment (cons (concat "EMACS_FIREFOX_BRIDGE_DIR=" dir) process-environment))
         (+firefox-tab-backend 'tridactyl)
         (+firefox-focus-function nil)
         (tab (propertize (+firefox--candidate "Open" "https://example.org/open" nil) '+firefox-tab t))
         opened reader)
    (unwind-protect
        (cl-letf (((symbol-function '+firefox--browse) (lambda (url) (push url opened))))
          ;; No bridge: nothing is asked, the page is opened.
          (should-not (+firefox-bridge-alive-p))
          (+firefox-open tab)
          (should (equal opened '("https://example.org/open")))
          ;; A bridge that waits, as the one in Firefox does: one request, answered by its id.
          (call-process "mkfifo" nil nil nil (expand-file-name "cmd" dir))
          (with-temp-file (expand-file-name "alive" dir))
          (setq reader
                (start-process
                 "bridge" nil "sh" "-c"
                 (concat "read -r line < \"$1/cmd\"; printf '%s' \"$line\" > \"$1/seen\"; "
                         "id=$(printf '%s' \"$line\" | sed 's/.*\"id\":\"\\([^\"]*\\)\".*/\\1/'); "
                         "printf '{\"ok\":true,\"found\":true}' > \"$1/reply-$id\"")
                 "sh" dir))
          (+firefox-open tab)
          (should (eq +firefox-last-switch 'tridactyl))
          (should (= (length opened) 1))
          (let ((seen (json-parse-string (with-temp-buffer (insert-file-contents (expand-file-name "seen" dir))
                                                          (buffer-string))
                                         :object-type 'alist)))
            (should (equal (alist-get 'op seen) "switch"))
            (should (equal (alist-get 'url seen) "https://example.org/open")))
          (should-not (directory-files dir nil "\\`reply-"))
          ;; A bridge that went quiet (nobody reads): given up on after a second, the page opened.
          (+firefox-open tab)
          (should (= (length opened) 2))
          (should-not +firefox-last-switch)
          ;; Its sign of life older than a minute: not asked at all.
          (set-file-times (expand-file-name "alive" dir) (time-subtract nil 120))
          (should-not (+firefox-bridge-alive-p)))
      (when (process-live-p reader) (delete-process reader))
      (delete-directory dir t))))

(ert-deftest firefox/the-window-showing-the-tab-is-the-one-focused ()
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (let ((clients '((:class "kitty" :title "Docs — Mozilla Firefox" :address "0x1" :focusHistoryID 0)
                   (:class "firefox" :title "News — Mozilla Firefox" :address "0x2" :focusHistoryID 3)
                   (:class "firefox" :title "Docs — Mozilla Firefox" :address "0x3" :focusHistoryID 5)
                   (:class "Firefox" :title "Mail — Mozilla Firefox" :address "0x4" :focusHistoryID 1))))
    ;; By the tab's title, among Firefox's windows only, wherever it is.
    (should (equal (plist-get (+firefox--window-for "Docs" clients) :address) "0x3"))
    ;; No window shows it (yet): the Firefox window used last.
    (should (equal (plist-get (+firefox--window-for "Gone" clients) :address) "0x4"))
    (should (equal (plist-get (+firefox--window-for "" clients) :address) "0x4"))
    (should-not (+firefox--window-for "Docs" '((:class "kitty" :title "Docs")))))
  ;; After a switch the focus function gets the tab's title.
  (let ((+firefox-tab-backend 'tridactyl) seen)
    (cl-letf (((symbol-function '+firefox--tridactyl-switch) (lambda (_url) "Docs")))
      (let ((+firefox-focus-function (lambda (title) (push title seen))))
        (should (eq (+firefox--switch "https://example.org/") 'tridactyl))
        (should (equal seen '("Docs")))))))

(ert-deftest hyprland/a-daemon-finds-the-hyprland-that-runs-now ()
  (load (expand-file-name "+hyprland" test-lisp-dir) nil t)
  (let* ((run (file-name-as-directory (make-temp-file "run" t)))
         (process-environment (append (list (concat "XDG_RUNTIME_DIR=" run)
                                            "HYPRLAND_INSTANCE_SIGNATURE=old_1")
                                      process-environment)))
    (unwind-protect
        (progn
          ;; No Hyprland at all: left alone.
          (should-not (+hyprland-ensure-env))
          (should (equal (getenv "HYPRLAND_INSTANCE_SIGNATURE") "old_1"))
          ;; The old one is gone (its directory may stay), a new one runs.
          (make-directory (concat run "hypr/old_1") t)
          (make-directory (concat run "hypr/new_2") t)
          (with-temp-file (concat run "hypr/new_2/.socket.sock"))
          (should (equal (+hyprland-ensure-env) "new_2"))
          (should (equal (getenv "HYPRLAND_INSTANCE_SIGNATURE") "new_2"))
          ;; One that still runs is kept, whatever else is there.
          (make-directory (concat run "hypr/other_3") t)
          (with-temp-file (concat run "hypr/other_3/.socket.sock"))
          (should (equal (+hyprland-ensure-env) "new_2")))
      (delete-directory run t))))

(ert-deftest org-power/agenda-group-headers-shadow-no-keys ()
  "org-super-agenda's header keymap must be empty, or j/k die on a header."
  (with-temp-buffer
    (insert-file-contents (expand-file-name "+org-power.el" test-lisp-dir))
    (should (search-forward "(setq org-super-agenda-header-map (make-sparse-keymap))" nil t))))

(ert-deftest hyprland/dispatchers-become-lua-calls ()
  "With the Lua config `hyprctl dispatch' takes hl.dsp.* calls, not hyprlang."
  (load (expand-file-name "+hyprland" test-lisp-dir) nil t)
  (should (equal (+hyprland--lua-expr "focuswindow" "address:0x5755c09ae0e0")
                 "hl.dsp.focus({ window = \"address:0x5755c09ae0e0\" })"))
  (should (equal (+hyprland--lua-expr "workspace" "name:web")
                 "hl.dsp.focus({ workspace = \"name:web\" })"))
  (should (equal (+hyprland--lua-expr "togglespecialworkspace" "term")
                 "hl.dsp.workspace.toggle_special(\"term\")"))
  (should (equal (+hyprland--lua-expr "movetoworkspacesilent" "4,address:0x1")
                 "hl.dsp.window.move({ workspace = \"4\", follow = false, window = \"address:0x1\" })"))
  (should (equal (+hyprland--lua-expr "togglefloating" "address:0x1")
                 "hl.dsp.window.float({ action = \"toggle\", window = \"address:0x1\" })"))
  (should (equal (+hyprland--lua-expr "pin" "address:0x1")
                 "hl.dsp.window.pin({ window = \"address:0x1\" })"))
  (should (equal (+hyprland--lua-expr "closewindow" "address:0x1")
                 "hl.dsp.window.close({ window = \"address:0x1\" })"))
  (should (equal (+hyprland--lua-expr "fullscreen" "0")
                 "hl.dsp.window.fullscreen({ mode = \"fullscreen\" })"))
  ;; A title in a selector cannot end the Lua string.
  (should (equal (+hyprland--lua-expr "focuswindow" "title:a \"b\" \\c")
                 "hl.dsp.focus({ window = \"title:a \\\"b\\\" \\\\c\" })"))
  (should-not (+hyprland--lua-expr "exit")))

(ert-deftest hyprland/dispatch-sends-the-form-the-config-takes ()
  (load (expand-file-name "+hyprland" test-lisp-dir) nil t)
  (let (sent (lua t) (answer "ok"))
    (cl-letf (((symbol-function '+hyprland-ensure-env) #'ignore)
              ((symbol-function '+hyprland-lua-p) (lambda () lua))
              ((symbol-function 'call-process)
               (lambda (_program _in _out _display &rest args) (setq sent args) (insert answer) 0))
              ((symbol-function 'message) #'ignore))
      (should (+hyprland--dispatch "focuswindow" "address:0x1"))
      (should (equal sent '("dispatch" "hl.dsp.focus({ window = \"address:0x1\" })")))
      ;; Unknown under Lua: nothing is sent.
      (setq sent nil)
      (should-not (+hyprland--dispatch "exit"))
      (should-not sent)
      ;; hyprlang: as given.  A refusal gives nil.
      (setq lua nil)
      (should (+hyprland--dispatch "focuswindow" "address:0x1"))
      (should (equal sent '("dispatch" "focuswindow" "address:0x1")))
      (setq answer "error: 3")
      (should-not (+hyprland--dispatch "focuswindow" "address:0x1")))))

(ert-deftest firefox/candidates-carry-the-url ()
  (load (expand-file-name "+firefox" test-lisp-dir) nil t)
  (let ((c (+firefox--candidate "A  page\nwith a break" "https://www.example.org/x?y=1" "3 h")))
    (should (string-prefix-p "A page with a break" c))
    (should (equal (+firefox--url c) "https://www.example.org/x?y=1"))
    ;; the URL is in the candidate, so typing part of it matches, but hidden
    (let ((at (string-search "https://" c)))
      (should (get-text-property at 'invisible c)))
    (should (string-search "www.example.org · 3 h" (+firefox--annotate c)))
    (should (equal (+firefox--url "https://plain.example/") "https://plain.example/")))
  ;; a copy is made when the database is newer, not otherwise
  (let* ((dir (file-name-as-directory (make-temp-file "ff" t)))
         (old (expand-file-name "old" dir)) (new (expand-file-name "new" dir)))
    (unwind-protect
        (progn
          (write-region "" nil old nil 'silent)
          (set-file-times old (time-subtract nil 100))
          (write-region "" nil new nil 'silent)
          (should (+firefox--newer-p new old))
          (should-not (+firefox--newer-p old new))
          (should (+firefox--newer-p new (expand-file-name "missing" dir)))
          (should-not (+firefox--newer-p (expand-file-name "missing" dir) old)))
      (delete-directory dir t))))

(ert-deftest gh-cli/what-you-wrote-survives-a-failing-gh ()
  ;; The compose buffer was killed as soon as gh started; offline or with a
  ;; rejected title only the echo area knew, and the text was gone.
  (load (expand-file-name "+gh-cli" test-lisp-dir) nil t)
  (let (calls sent buffer)
    (cl-letf (((symbol-function '+gh-cli-async)
               (lambda (args &optional done failed) (push (list args done failed) calls)))
              ((symbol-function 'pop-to-buffer) (lambda (b &rest _) (set-buffer b)))
              ((symbol-function 'quit-window) #'ignore)
              ((symbol-function 'evil-insert-state) #'ignore))
      (unwind-protect
          (progn
            (setq buffer
                  (+gh-compose "*test compose*" "New issue"
                               (lambda (title body)
                                 (setq sent (list title body))
                                 (+gh-cli--send (list "issue" "create" "--title" title) body))
                               t))
            (with-current-buffer buffer
              (insert "A title\n\nThe body\nof it")
              (+gh-compose-send))
            (should (equal sent '("A title" "The body\nof it")))
            ;; gh runs: the buffer is still there
            (should (buffer-live-p buffer))
            (let* ((call (car calls))
                   (file (car (last (car call)))))
              (should (equal (seq-take (car call) 4) '("issue" "create" "--title" "A title")))
              (should (file-exists-p file))
              ;; gh failed: the body file goes, the text stays
              (funcall (nth 2 call) "HTTP 422")
              (should-not (file-exists-p file))
              (should (buffer-live-p buffer))
              (should (string-search "The body" (with-current-buffer buffer (buffer-string)))))
            ;; again, and this time GitHub takes it
            (with-current-buffer buffer (+gh-compose-send))
            (let ((file (car (last (car (car calls))))))
              (funcall (nth 1 (car calls)) "https://github.com/o/r/issues/1")
              (should-not (file-exists-p file))
              (should-not (buffer-live-p buffer)))
            ;; a sender that does not go through gh in the background: as before
            (setq buffer (+gh-compose "*test compose 2*" "x" (lambda (_title _body) nil)))
            (with-current-buffer buffer (insert "text") (+gh-compose-send))
            (should-not (buffer-live-p buffer)))
        (dolist (name '("*test compose*" "*test compose 2*"))
          (when (get-buffer name)
            (with-current-buffer name (set-buffer-modified-p nil))
            (kill-buffer name)))))))

(ert-deftest gh-cli/preview-hook-is-one-and-goes-with-the-preview ()
  (load (expand-file-name "+gh-cli" test-lisp-dir) nil t)
  (let (rendered)
    (cl-letf (((symbol-function '+gh-cli--render-markdown)
               (lambda (_text _repo name) (push name rendered) (get-buffer-create name)))
              ((symbol-function '+gh--local-repo-dir) (lambda () (error "No repository"))))
      (with-temp-buffer
        (rename-buffer "preview-src" t)
        (insert "# hi")
        (+gh/preview)
        (+gh/preview)
        (let ((name (cdr +gh-preview--target)))
          (should (equal (seq-count (lambda (f) (eq f '+gh-preview-refresh-h)) after-save-hook) 1))
          (should (= (length rendered) 2))
          (run-hooks 'after-save-hook)
          (should (= (length rendered) 3))
          ;; the preview closed: the next save renders nothing and unhooks
          (kill-buffer name)
          (run-hooks 'after-save-hook)
          (should (= (length rendered) 3))
          (should-not (memq '+gh-preview-refresh-h after-save-hook)))))))

(ert-deftest merge/a-read-only-buffer-follows-its-file-too ()
  (load (expand-file-name "+merge" test-lisp-dir) nil t)
  (let ((file (make-temp-file "merge-ro" nil ".txt" "one\n")))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (unwind-protect
              (progn
                (setq buffer-read-only t)
                (write-region "one\ntwo\n" nil file nil 'silent)
                (+merge--follow-disk)
                (should (equal (buffer-string) "one\ntwo\n"))
                (should buffer-read-only)
                (should-not (buffer-modified-p)))
            (set-buffer-modified-p nil)
            (kill-buffer)))
      (delete-file file))))

(ert-deftest keys/no-leader-key-is-bound-twice ()
  "Every plain (map! :leader … \"keys\" #\\='command) of lisp/: one key, one command.
The file loaded last wins without a word; SPC n r C was two things."
  (let ((seen (make-hash-table :test 'equal)) clashes)
    (dolist (file (directory-files test-lisp-dir t "\\`\\+.*\\.el\\'"))
      (with-temp-buffer
        (insert-file-contents file)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (and (eq (car-safe form) 'map!) (eq (cadr form) :leader)
                           ;; plain ones: nested prefixes and maps are not read here
                           (not (seq-some (lambda (x)
                                            (and (consp x) (not (memq (car x) '(function quote)))))
                                          (cddr form)))
                           (not (cl-intersection (cddr form) '(:prefix :map :after :localleader :when :unless))))
                  (let ((rest (cddr form)))
                    (while rest
                      (cond ((eq (car rest) :desc) (setq rest (cddr rest)))
                            ((and (stringp (car rest)) (cdr rest))
                             (let* ((key (car rest))
                                    (command (format "%S" (cadr rest)))
                                    (old (gethash key seen)))
                               (if (and old (not (equal (car old) command)))
                                   (push (format "SPC %s: %s (%s) and %s (%s)" key (car old) (cdr old)
                                                 command (file-name-nondirectory file))
                                         clashes)
                                 (puthash key (cons command (file-name-nondirectory file)) seen)))
                             (setq rest (cddr rest)))
                            (t (setq rest (cdr rest)))))))))
          (end-of-file nil))))
    (should (> (hash-table-count seen) 40))   ; it does read them
    (should-not clashes)))

(ert-deftest watch/a-backtrace-is-of-the-error-that-was-reported ()
  ;; (error "…") has no head to know it by; any later `error' was taken for it.
  (load (expand-file-name "+watch" test-lisp-dir) nil t)
  (should (equal (+watch--said "(error \"Marker 12 gone\")") "Marker N gone"))
  (should-not (+watch--said "(wrong-type-argument timerp nil)"))
  (let ((+watch--errors (make-hash-table :test 'equal))
        (+watch--armed (list (list "k" 'error nil "Marker N gone")))
        (signal-hook-function nil))
    (puthash "k" (list :count 1) +watch--errors)
    (cl-letf (((symbol-function '+watch--arm) #'ignore)
              ((symbol-function '+watch--timer-values) #'ignore))
      ;; another error altogether: still armed, nothing filed
      (+watch--signal-h 'error '("Something else"))
      (should +watch--armed)
      (should-not (plist-get (gethash "k" +watch--errors) :backtrace))
      ;; the one reported, other numbers: caught
      (+watch--signal-h 'error '("Marker 99 gone"))
      (should-not +watch--armed)
      (should (stringp (plist-get (gethash "k" +watch--errors) :backtrace))))))

(ert-deftest journal/keeps-a-limit-and-shows-what-journalctl-says ()
  (load (expand-file-name "+systemd" test-lisp-dir) nil t)
  (with-temp-buffer
    (let* ((+journal-max-lines 3)
           (proc (make-pipe-process :name "fake-journal" :buffer (current-buffer) :noquery t)))
      (unwind-protect
          (cl-letf (((symbol-function '+journal--render)
                     (lambda (entry) (concat (plist-get entry :MESSAGE) "\n"))))
            (+journal--filter proc "{\"MESSAGE\":\"one\"}\n{\"MESSAGE\":\"two\"}\nFailed to parse timestamp: nope\n")
            (should (equal (buffer-string) "one\ntwo\nFailed to parse timestamp: nope\n"))
            (+journal--filter proc "{\"MESSAGE\":\"three\"}\n{\"MESSAGE\":\"four\"}\n{\"MESS")
            (should (equal (buffer-string) "Failed to parse timestamp: nope\nthree\nfour\n"))
            ;; half a line waits for its rest
            (+journal--filter proc "AGE\":\"five\"}\n")
            (should (equal (buffer-string) "three\nfour\nfive\n")))
        (delete-process proc)))))

(ert-deftest nav/closed-files-on-a-host-away-are-not-asked-for ()
  (load (expand-file-name "+nav" test-lisp-dir) nil t)
  (let* ((local (make-temp-file "closed"))
         (+buffer-closed (list (list local) (list "/ssh:nowhere.invalid:/etc/hosts")
                               (list "/nonexistent/file")))
         asked)
    (unwind-protect
        (cl-letf* ((exists (symbol-function 'file-exists-p))
                   ((symbol-function 'file-exists-p)
                    (lambda (f) (push f asked) (and (not (file-remote-p f)) (funcall exists f)))))
          (should (equal (mapcar #'car (+buffer--closed-open))
                         (list local "/ssh:nowhere.invalid:/etc/hosts")))
          (should-not (member "/ssh:nowhere.invalid:/etc/hosts" asked)))
      (delete-file local))))


;;; +claude-md: the instruction file against the session logs

(defconst test-claude-md--text
  "# Rules\n\n- Never `git stash`. To compare use `git show` or a\n  worktree.\n- Read the clock (`date`) before writing a time.\n\n## Facts\n\nThe notes live in `~/vault`.\n\n```\n- not a rule\n```\n")

(defun test-claude-md--load ()
  (load (expand-file-name "+claude-md-data" test-lisp-dir) nil t)
  (load (expand-file-name "+claude-md" test-lisp-dir) nil t))

(ert-deftest claude-md/file-is-taken-apart-into-rules ()
  (test-claude-md--load)
  (let ((rules (+claude-md-parse test-claude-md--text)))
    ;; A list item with its continuation line, a paragraph; no heading, no code.
    (should (equal (mapcar (lambda (r) (list (plist-get r :line) (plist-get r :end-line) (plist-get r :kind)))
                           rules)
                   '((3 4 prohibition) (5 5 obligation) (9 9 fact))))
    (should (equal (plist-get (nth 2 rules) :section) "Rules › Facts"))
    ;; On one line for reading, as it stands for replacing.
    (should (equal (plist-get (car rules) :text)
                   "- Never `git stash`. To compare use `git show` or a worktree."))
    (should (string-search "a\n  worktree." (plist-get (car rules) :raw)))
    ;; What it forbids and what it asks for instead.
    (should (equal (plist-get (car rules) :forbidden) '("git stash")))
    (should (equal (plist-get (car rules) :asked) '("git show")))
    (should (equal (plist-get (nth 1 rules) :asked) '("date")))
    ;; A path is no command.
    (should-not (plist-get (nth 2 rules) :asked))))

(ert-deftest claude-md/a-command-that-is-only-quoted-was-not-run ()
  (test-claude-md--load)
  (let ((re (+claude-md--command-regexp "git stash")))
    (should (string-match-p re (+claude-md--strip-quoted "cd x && git stash")))
    (should-not (string-match-p re (+claude-md--strip-quoted "git commit -m \"never git stash\"")))
    (should-not (string-match-p re (+claude-md--strip-quoted "cat <<'EOF'\ngit stash\nEOF")))
    (should-not (string-match-p re "legit stashing")))
  ;; A command with placeholders is found up to them.
  (should (string-match-p (+claude-md--command-regexp "notify-send -t 0 -a Claude \"TITLE\" \"BODY\"")
                          "notify-send -t 0 -a Claude \"Done\" \"try it\"")))

(ert-deftest claude-md/what-was-told-for-good-and-what-only-reads-like-it ()
  (test-claude-md--load)
  (should (equal (+claude-md-standing-sentences
                  (concat "Please always check the inbox first. This is always in the way. "
                          "Delete what is most likely never used again. "
                          "Please give it a timestamp as you always do. "
                          "Write that to your memory as well please. "
                          "Keep the tasks updated while you work."))
                 '("Please always check the inbox first." "Keep the tasks updated while you work.")))
  (should (equal (+claude-md-prompt-tags "No, that is wrong.") '(correction)))
  (should (equal (+claude-md-prompt-tags "SPC o w still just shows the red dot") '(correction)))
  (should-not (+claude-md-prompt-tags "Can we go public or would you still want to wait?"))
  ;; Typed by nobody.
  (should-not (+claude-md-typed-p '("P" "t" "s" "/p" "" "<command-name>/compact</command-name>" "" "cli")))
  (should (+claude-md-typed-p '("P" "t" "s" "/p" "" "Fix the test" "" "cli"))))

(ert-deftest claude-md/phrases-typed-in-several-sessions ()
  (test-claude-md--load)
  (should (equal (+claude-md-phrases
                  '(("a" "2026-01-01T00:00:00Z" "always research first never guess anything")
                    ("b" "2026-01-02T00:00:00Z" "ok. always research first never guess anything please")
                    ("c" "2026-01-03T00:00:00Z" "always research first never guess anything")))
                 '(("always research first never guess anything" 3 "2026-01-03T00:00:00Z"))))
  ;; Twice is not yet a habit, and a pasted comment line was not said.
  (should-not (+claude-md-phrases
               '(("a" "t1" "always research first never guess anything")
                 ("b" "t2" "always research first never guess anything")
                 ("c" "t3" ";; always research first never guess anything")))))

(ert-deftest claude-md/heavy-is-what-claude-code-calls-heavy ()
  "The size is measured as Claude Code's documentation does: 200 lines
recommended for one file, a warning at 40,000 characters."
  (test-claude-md--load)
  (should (= +claude-md-line-budget 200))
  (should (= +claude-md-char-limit 40000))
  (should (= (+claude-md-line-count "") 0))
  (should (= (+claude-md-line-count "a\nb\n") 2))
  (should (= (+claude-md-line-count "a\nb") 2))
  (cl-flet ((economy (lines chars)
              (plist-get (+claude-md-score (list :generated 0.0 :lines lines :chars chars :tokens 0))
                         :economy))
            (heavy (lines chars)
              (seq-find (lambda (s) (eq (plist-get s :kind) 'heavy))
                        (+claude-md-suggestions (list :generated 0.0 :lines lines :chars chars :tokens 0)))))
    ;; Full marks up to the limit, none at twice the limit.
    (should (= (economy 88 4551) 100.0))
    (should (= (economy 200 9000) 100.0))
    (should (= (economy 300 9000) 50.0))
    (should (= (economy 400 9000) 0.0))
    ;; Few lines, but very long ones: the characters count.
    (should (= (economy 20 60000) 50.0))
    (should-not (heavy 200 9000))
    (should (string-search "201 lines, over the 200" (plist-get (heavy 201 9000) :title)))
    (should (string-search "40000 characters" (plist-get (heavy 20 60000) :title)))
    ;; A result from before the characters were kept: the tokens stand in.
    (should (= (+claude-md-load '(:lines 10 :tokens 21622)) (/ (* 21622 3.7) 40000)))))

(ert-deftest claude-md/a-page-of-figures-is-not-offered-as-a-file ()
  "The prompt for the instruction file offers the buffer one is in only if
it is text."
  (test-claude-md--load)
  (cl-flet ((offered ()
              (let (seen)
                (cl-letf (((symbol-function 'completing-read)
                           (lambda (_prompt choices &rest _)
                             (setq seen (mapcar #'car choices))
                             (car (seq-find (lambda (c) (string-prefix-p "Global" (car c))) choices))))
                          ((symbol-function '+claude-md-chain) #'ignore))
                  (+claude-md--read-target))
                seen)))
    (with-temp-buffer
      (rename-buffer "draft" t)
      (text-mode)
      (should (seq-some (lambda (c) (string-prefix-p "This buffer" c)) (offered)))
      (special-mode)
      (should-not (seq-some (lambda (c) (string-prefix-p "This buffer" c)) (offered)))
      (should (seq-some (lambda (c) (string-prefix-p "Global" c)) (offered))))))

(ert-deftest claude-md/figures-and-suggestions-from-events ()
  (test-claude-md--load)
  (let* ((dir (make-temp-file "claude-md" t))
         (file (expand-file-name "CLAUDE.md" dir))
         (events '(("P" "2026-12-01T10:00:00Z" "s1" "/p" "" "Please never use tabs for indenting in the Python files." "" "cli")
                   ("T" "2026-12-01T10:01:00Z" "s1" "/p" "Bash" "git stash" "m1" "cli")
                   ("T" "2026-12-01T10:02:00Z" "s1" "/p" "Bash" "git commit -m \"git stash\"" "m1" "cli")
                   ("T" "2026-12-01T10:03:00Z" "s1" "/p" "Bash" "date" "m1" "cli")
                   ("P" "2026-12-02T10:00:00Z" "s2" "/p" "" "No, that is wrong. I said the other file." "" "cli")
                   ("P" "2026-12-02T10:05:00Z" "s2" "/p" "" "<command-name>/compact</command-name>" "" "cli"))))
    (unwind-protect
        (progn
          (write-region test-claude-md--text nil file nil 'silent)
          (let* ((result (+claude-md-analyse file test-claude-md--text nil events
                                             (float-time (date-to-time "2026-12-03T00:00:00Z"))))
                 (rules (plist-get result :rules))
                 (suggestions (+claude-md-suggestions result)))
            (should (= (plist-get result :prompts) 2))
            (should (= (plist-get result :sessions) 2))
            (should (= (plist-get result :calls) 3))
            (should (= (plist-get result :corrections-total) 1))
            ;; The forbidden command ran once; the commit message that names it does not count.
            (should (equal (seq-take (car (plist-get (car rules) :checks)) 3) '("git stash" 0 1)))
            (should (equal (seq-take (car (plist-get (nth 1 rules) :used)) 2) '("date" 1)))
            ;; Most worth it first: the broken rule, then what was told and stands nowhere.
            (should (equal (mapcar (lambda (s) (plist-get s :kind)) suggestions) '(broken say)))
            (should (equal (plist-get (nth 1 suggestions) :new)
                           "- Never use tabs for indenting in the Python files."))
            (should (eq (plist-get (nth 1 suggestions) :op) 'add))
            ;; The same suggestion keeps its name from run to run (dismissing rests on it).
            (should (equal (mapcar (lambda (s) (plist-get s :id)) suggestions)
                           (mapcar (lambda (s) (plist-get s :id)) (+claude-md-suggestions result))))
            ;; What a model is given.
            (let ((digest (+claude-md--digest result t)))
              (should (string-search "line 3, git stash: 0 / 1" digest))
              (should (string-search "nowhere: \"Please never use tabs" digest)))
            ;; And the buffer draws from it, without a display.
            (with-temp-buffer
              (+claude-md-mode)
              (setq +claude-md--target (list :file file :label "a test" :root nil)
                    +claude-md--result result)
              (let ((+claude-md-state-file (expand-file-name "state.eld" dir)))
                (+claude-md--render)
                (should (string-search "Line 3 was broken 1 time" (buffer-string)))
                (goto-char (point-min))
                (+claude-md/next-suggestion)
                (should (eq (plist-get (+claude-md--suggestion-at-point) :kind) 'broken))
                ;; Dismissed: gone, and it stays gone.
                (+claude-md/dismiss)
                (should-not (string-search "Line 3 was broken 1 time" (buffer-string)))
                (+claude-md/undismiss)
                (should (string-search "Line 3 was broken 1 time" (buffer-string)))))))
      (delete-directory dir t))))

(ert-deftest claude-md/a-suggestion-changes-the-text-exactly-once ()
  (test-claude-md--load)
  (with-temp-buffer
    (insert test-claude-md--text)
    (let ((buffers (list (current-buffer)))
          (apply-plan (lambda (plan)
                        (pcase-let ((`(,_ ,start ,end ,new) plan))
                          (goto-char start) (delete-region start end) (insert new)))))
      ;; Add after a rule: on the next line.
      (funcall apply-plan
               (+claude-md--plan (list :op 'add :new "- Ask before a download."
                                       :after "- Read the clock (`date`) before writing a time.")
                                 buffers))
      (should (string-search "writing a time.\n- Ask before a download.\n\n## Facts" (buffer-string)))
      ;; Add with no place named: at the end, one blank line before.
      (funcall apply-plan (+claude-md--plan (list :op 'add :new "- Last.") buffers))
      (should (string-suffix-p "```\n\n- Last.\n" (buffer-string)))
      ;; After a list item (here one of two lines) it goes on with the list.
      (funcall apply-plan (+claude-md--plan (list :op 'add :new "- Very last,\n  on two lines.") buffers))
      (funcall apply-plan (+claude-md--plan (list :op 'add :new "- And one more.") buffers))
      (should (string-suffix-p "- Last.\n- Very last,\n  on two lines.\n- And one more.\n" (buffer-string)))
      ;; Replace a rule that runs over two lines, as it stands in the file.
      (funcall apply-plan
               (+claude-md--plan (list :op 'replace
                                       :old "- Never `git stash`. To compare use `git show` or a\n  worktree."
                                       :new "- Never `git stash`.")
                                 buffers))
      (should (string-search "# Rules\n\n- Never `git stash`.\n- Read the clock" (buffer-string)))
      ;; Delete takes the line's end with it.
      (funcall apply-plan (+claude-md--plan (list :op 'delete :old "- Ask before a download.") buffers))
      (should (string-search "writing a time.\n\n## Facts" (buffer-string)))
      ;; Not there, or there twice: refused, nothing guessed.
      (should-error (+claude-md--plan (list :op 'delete :old "- No such line.") buffers) :type 'user-error)
      (goto-char (point-max)) (insert "- Last.\n")
      (should-error (+claude-md--plan (list :op 'replace :old "- Last." :new "x") buffers) :type 'user-error)
      (should-error (+claude-md--plan (list :op nil) buffers) :type 'user-error))))

(ert-deftest claude-md/a-models-review-is-read-and-checked-against-the-file ()
  (test-claude-md--load)
  (let* ((response (concat "Here it is:\n```json\n"
                           "{\"suggestions\": ["
                           "{\"title\": \"Cut the fact\", \"impact\": 70, \"evidence\": [\"never came up\"],"
                           " \"op\": \"delete\", \"old\": \"The notes live in `~/vault`.\"},"
                           "{\"title\": \"Sharpen\", \"impact\": 300, \"op\": \"replace\","
                           " \"old\": \"- Never stash anything.\", \"new\": \"- No stash.\"},"
                           "{\"title\": \"Say it\", \"op\": \"add\", \"new\": \"- Ask first.\", \"after\": \"\"}"
                           "]}\n```"))
         (found (+claude-md--parse-review response test-claude-md--text)))
    (should (equal (mapcar (lambda (s) (plist-get s :op)) found) '(delete nil add)))
    (should (equal (mapcar (lambda (s) (plist-get s :impact)) found) '(70 100 40)))
    ;; The one that misquotes the file says so and can't be applied by a key.
    (should (seq-some (lambda (line) (string-search "not in the file as quoted" line))
                      (plist-get (nth 1 found) :why)))
    (should (eq (plist-get (car found) :source) 'model)))
  (should-not (+claude-md--parse-review "I can't do that." test-claude-md--text)))


;;; +analytics-ask: a question about figures, with tools to check them

(ert-deftest analytics-ask/the-agent-is-told-where-the-data-is-and-gets-tools ()
  (load (expand-file-name "+analytics-ask" test-lisp-dir) nil t)
  (defvar familiar-ask-agent-builtin-tools)
  (defvar familiar-ask--buffer-name)
  (let ((conversation (generate-new-buffer " *analytics-ask-test*"))
        asked)
    (unwind-protect
        (let ((familiar-ask-agent-builtin-tools '("WebSearch"))
              (familiar-ask--buffer-name (buffer-name conversation))
              (+analytics-ask-agent-tools '("Read" "Grep")))
          (cl-letf (((symbol-function 'familiar-ask)
                     (lambda (prompt &optional fresh &rest _)
                       (setq asked (list prompt fresh familiar-ask-agent-builtin-tools)))))
            (with-temp-buffer
              (rename-buffer "*some analytics*" t)
              (+analytics-ask :title "the figures" :question " why so many? " :digest "42 of them\n"
                              :sources '(("the log" . "/var/log/x.jsonl"))
                              :elisp '(("(rows)" . "every row"))
                              :buffer (current-buffer))
              (let ((prompt (car asked)))
                (should (string-search "The question: why so many?" prompt))
                (should (string-search "42 of them" prompt))
                (should (string-search "- the log: /var/log/x.jsonl" prompt))
                (should (string-search "- in Emacs, (rows) gives every row" prompt))
                (should (string-search (format "buffer_text on \"%s\"" (buffer-name)) prompt))
                (should (string-search "Do not answer from the digest alone" prompt)))))
          ;; A fresh conversation, started with the reading tools next to the user's own …
          (should (eq (nth 1 asked) t))
          (should (equal (nth 2 asked) '("Read" "Grep" "WebSearch")))
          ;; … which it keeps for a later turn that starts its agent again,
          (should (equal (buffer-local-value 'familiar-ask-agent-builtin-tools conversation)
                         '("Read" "Grep" "WebSearch")))
          ;; while every other conversation has what it had.
          (should (equal familiar-ask-agent-builtin-tools '("WebSearch")))
          (should-error (cl-letf (((symbol-function 'familiar-ask) #'ignore))
                          (+analytics-ask :title "x" :question "  " :digest ""))
                        :type 'user-error))
      (kill-buffer conversation))))

(ert-deftest analytics-ask/the-usage-suggestions-go-through-it ()
  (load (expand-file-name "+usage" test-lisp-dir) nil t)
  (let (asked)
    (cl-letf (((symbol-function '+analytics-ask) (lambda (&rest args) (setq asked args)))
              ((symbol-function '+usage-evidence) (lambda () "  12  find-file  via M-x×12  bound to SPC .")))
      (+usage/suggest)
      (should (string-search "find-file" (plist-get asked :digest)))
      (should (string-search "check that it is free here" (plist-get asked :question)))
      (should (equal (cdar (plist-get asked :sources)) +usage-file))
      (should (assoc "(+usage--merged)" (plist-get asked :elisp))))))


;;; +perf: inline images are made smaller, never larger

(ert-deftest perf/an-inline-image-is-never-enlarged ()
  (load (expand-file-name "+perf" test-lisp-dir) nil t)
  (let ((file (make-temp-file "image" nil ".png")))
    (unwind-protect
        (cl-letf (((symbol-function '+perf-image-natural-width)
                   (lambda (image &optional _data) (if (equal image "small-data") 120 378))))
          ;; A screenshot of a notification, 378 px wide, under a cap of 800: as it is.
          (should (equal (+perf-org-inline-image-no-upscale-a (list file 800)) (list file 378)))
          ;; A wide one is still brought down to the cap, and "no width" stays that.
          (should (equal (+perf-org-inline-image-no-upscale-a (list file 300)) (list file 300)))
          (should (equal (+perf-org-inline-image-no-upscale-a (list file nil)) (list file nil)))
          ;; Not there, or elsewhere: nothing is read for it.
          (should (equal (+perf-org-inline-image-no-upscale-a (list "/nowhere/x.png" 800))
                         '("/nowhere/x.png" 800)))
          (should (equal (+perf-org-inline-image-no-upscale-a (list "/ssh:host:/x.png" 800))
                         '("/ssh:host:/x.png" 800)))
          ;; Image data (a base64 link) goes the same way.
          (should (= (+perf-image-no-upscale 800 "small-data" t) 120)))
      (delete-file file)))
  ;; No display to measure on (batch): the width asked for stands.
  (should (= (+perf-image-no-upscale 800 "/nowhere/x.png") 800)))

;;; +translate: sentences and paragraphs

(load (expand-file-name "+translate" test-lisp-dir) nil t)

(ert-deftest translate/the-direction-needs-no-asking ()
  "German goes into English and English into German; what is neither goes
into your own language."
  (let ((+translate-languages '("de" "en")))
    (should (equal (+translate-language-of "Das Wetter ist heute schön und wir gehen an den See.") "de"))
    (should (equal (+translate-language-of "The weather is fine and we walk to the lake.") "en"))
    (should-not (+translate-language-of "foo_bar(baz)"))
    (should (equal (+translate-target-for "Ich habe das noch nicht gelesen.") "en"))
    (should (equal (+translate-target-for "I have not read that yet.") "de"))
    (should (equal (+translate-target-for "foo_bar(baz)") "de"))))

(ert-deftest translate/what-is-taken ()
  "The region if there is one, else the paragraph; in Org a heading's
title without its stars, keyword and tags."
  (with-temp-buffer
    (insert "First paragraph,\nsecond line.\n\nSecond paragraph.\n")
    (goto-char 3)
    (pcase-let ((`(,beg . ,end) (+translate--bounds)))
      (should (equal (buffer-substring beg end) "First paragraph,\nsecond line.")))
    (transient-mark-mode 1)
    (set-mark 1) (goto-char 6) (activate-mark)
    (pcase-let ((`(,beg . ,end) (+translate--bounds)))
      (should (equal (buffer-substring beg end) "First"))))
  (with-temp-buffer
    (org-mode)
    (insert "* TODO Buy the bread :home:\nA paragraph of the note,\nin two lines.\n\n| a | table |\n")
    (goto-char 5)
    (pcase-let ((`(,beg . ,end) (+translate--bounds)))
      (should (equal (buffer-substring-no-properties beg end) "Buy the bread")))
    (search-forward "note")
    (pcase-let ((`(,beg . ,end) (+translate--bounds)))
      (should (equal (buffer-substring-no-properties beg end) "A paragraph of the note,\nin two lines.")))))

(ert-deftest translate/engines-and-their-answers ()
  "The first engine that can be used answers; DeepL needs a key.  What the
services send back is read as they document it."
  (cl-letf (((symbol-function '+translate--deepl-key) #'ignore)
            ((symbol-function '+translate-usable-p)
             (let ((real (symbol-function '+translate-usable-p)))
               (lambda (engine) (if (eq engine 'claude) nil (funcall real engine))))))
    (let ((+translate-engines '(claude deepl google)) (+translate-engine nil))
      (should (eq (+translate-engine) 'google))
      (let ((+translate-engine 'deepl))     ; chosen, but without a key
        (should (eq (+translate-engine) 'google)))))
  (with-temp-buffer
    (insert "{\"translations\":[{\"detected_source_language\":\"EN\",\"text\":\"Hallo, Welt!\"}]}")
    (goto-char (point-min))
    (should (equal (+translate--deepl-parse 200) "Hallo, Welt!"))
    (should (string-search "key" (cadr (should-error (+translate--deepl-parse 403)))))
    (should (string-search "used up" (cadr (should-error (+translate--deepl-parse 456))))))
  (with-temp-buffer
    (insert "[[[\"Das Wetter ist schön. \",\"The weather is fine. \",null,null,3],[\"Wir gehen.\",\"We walk.\",null,null,3],[null,null,\"x\"]],null,\"en\"]")
    (goto-char (point-min))
    (should (equal (+translate--google-parse 200) "Das Wetter ist schön. Wir gehen."))))

(ert-deftest translate/verbatim-parts-do-not-go-to-the-engine ()
  "Keys, commands and code come back as they were, whatever the engine does."
  (pcase-let ((`(,masked . ,parts)
               (+translate--protect "Press =SPC f s= to save, or run ~save-buffer~ and `git add`. a = b = c")))
    (should (equal masked "Press ⟦1⟧ to save, or run ⟦2⟧ and ⟦3⟧. a = b = c"))
    (should (equal parts '("=SPC f s=" "~save-buffer~" "`git add`")))
    (should (equal (+translate--restore "Drücke ⟦1⟧ zum Speichern, oder ⟦ 2 ⟧ und ⟦3⟧." parts)
                   "Drücke =SPC f s= zum Speichern, oder ~save-buffer~ und `git add`."))
    ;; A number the engine lost is not lost with it.
    (should (equal (+translate--restore "Drücke ⟦1⟧ zum Speichern." parts)
                   "Drücke =SPC f s= zum Speichern. ~save-buffer~ `git add`")))
  (let (sent)
    (cl-letf (((symbol-function '+translate-google)
               (lambda (text _target callback) (setq sent text) (funcall callback "Drücke ⟦1⟧." nil))))
      (+translate-run 'google "Press =C-c C-c=." "de"
                      (lambda (translation _) (should (equal translation "Drücke =C-c C-c=."))))
      (should (equal sent "Press ⟦1⟧.")))))

(ert-deftest translate/the-answer-replaces-the-original-once ()
  "Replacing is one change, undone in one; a changed original is not
overwritten.  The window shows original and translation, and the engine
can be changed there."
  (let ((asked nil) (answer nil))
    (cl-letf (((symbol-function '+translate-run)
               (lambda (engine text target callback)
                 (push (list engine text target) asked)
                 (setq answer callback)))
              ((symbol-function '+translate-usable-p) (lambda (_) t)))
      (let ((+translate-engines '(claude google)) (+translate-engine nil)
            (source (generate-new-buffer "translate-source")))
        (unwind-protect
            (with-current-buffer source
              (insert "Before.\n\nThe weather is fine and we walk to the lake.\n\nAfter.\n")
              (goto-char 15)
              (save-window-excursion
                (+translate/dwim)
                (should (equal (car asked) '(claude "The weather is fine and we walk to the lake." "de")))
                (with-current-buffer "*translation*"
                  (should (string-search "asking" (substring-no-properties header-line-format)))
                  (should-error (+translate/copy))
                  (funcall answer "Das Wetter ist schön und wir gehen an den See." nil)
                  (should (string-search "The weather is fine" (buffer-string)))
                  (should (string-search "Das Wetter ist schön" (buffer-string)))
                  (should (string-search "done" (substring-no-properties header-line-format)))
                  ;; Another engine, the other way: asked again with the same text.
                  (+translate/other-engine)
                  (should (eq (car (car asked)) 'google))
                  (funcall answer "Das Wetter ist gut." nil)
                  (+translate/replace-original)))
              (should (equal (buffer-string) "Before.\n\nDas Wetter ist gut.\n\nAfter.\n"))
              ;; A changed original is left alone.
              (goto-char 12)
              (+translate/replace)
              (should (equal (nth 2 (car asked)) "en"))
              (goto-char 10) (insert "X")
              (funcall answer "The weather is good." nil)
              (should (string-search "XDas Wetter" (buffer-string)))
              (should (equal (current-kill 0) "The weather is good.")))
          (kill-buffer source)
          (when (get-buffer "*translation*") (kill-buffer "*translation*")))))))

;;; +analytics-export: a page as a file

(ert-deftest analytics-export/every-page-in-every-format ()
  "A page exports as shown (org, markdown, text) and as data (csv, tsv,
json); a report cuts a long table and says so, the data formats do not.
A page without data still exports as shown."
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  (load (expand-file-name "+analytics-export" test-lisp-dir) nil t)
  (define-derived-mode test-analytics-export-mode special-mode "Test export")
  (define-derived-mode test-analytics-bare-mode special-mode "Test bare")
  (let* ((dir (make-temp-file "analytics-export" t))
         (rows (cl-loop for i from 1 to 5
                        collect (list (format "cmd-%d" i) (if (= i 2) "a, \"quoted\" | key" "SPC x") i
                                      (if (= i 3) nil (/ i 4.0)))))
         (+analytics-export-report-rows 3)
         (+analytics-pages
          (append +analytics-pages
                  `((test :key "0" :name "Test" :what "a page for the test"
                          :command ignore :mode test-analytics-export-mode
                          :tables ,(lambda () (list (list "commands" '("command" "how" "count" "share") rows)
                                                    (list "empty" '("a" "b") nil))))
                    (bare :key "8" :name "Bare" :what "a page without data"
                          :command ignore :mode test-analytics-bare-mode)))))
    (cl-flet ((read (file) (with-temp-buffer (insert-file-contents file) (buffer-string))))
      (unwind-protect
          (progn
            (with-temp-buffer
              (test-analytics-export-mode)
              (let ((inhibit-read-only t))
                (insert "Test analytics   \n* a line with a star\n  figures: 42\n"))
              ;; csv: one file for each table, every row, quoted where needed.
              (let ((files (+analytics-export-to "csv" (expand-file-name "t.csv" dir))))
                (should (equal (mapcar #'file-name-nondirectory files) '("t-commands.csv" "t-empty.csv")))
                (should (equal (read (car files))
                               (concat "command,how,count,share\n"
                                       "cmd-1,SPC x,1,0.25\n"
                                       "cmd-2,\"a, \"\"quoted\"\" | key\",2,0.5\n"
                                       "cmd-3,SPC x,3,\n"
                                       "cmd-4,SPC x,4,1\n"
                                       "cmd-5,SPC x,5,1.25\n")))
                (should (equal (read (cadr files)) "a,b\n")))
              (+analytics-export-to "tsv" (expand-file-name "t.tsv" dir))
              (should (string-search "cmd-2\ta, \"\"quoted\"\" | key\t2\t0.5\n"
                                     (string-replace "\"a, " "a, " (string-replace "key\"" "key" (read (expand-file-name "t-commands.tsv" dir))))))
              ;; json: all tables in one file, numbers as numbers, nothing as null.
              (+analytics-export-to "json" (expand-file-name "t.json" dir))
              (let* ((json (json-parse-string (read (expand-file-name "t.json" dir)) :object-type 'alist))
                     (commands (alist-get 'commands (alist-get 'tables json))))
                (should (equal (alist-get 'title json) "Test analytics"))
                (should (= (length commands) 5))
                (should (equal (alist-get 'count (aref commands 4)) 5))
                (should (eq (alist-get 'share (aref commands 2)) :null))
                (should (equal (alist-get 'empty (alist-get 'tables json)) [])))
              ;; org: the page as shown (a star cannot end the block), tables cut.
              (+analytics-export-to "org" (expand-file-name "t.org" dir))
              (let ((org (read (expand-file-name "t.org" dir))))
                (should (string-prefix-p "#+title: Test analytics\n" org))
                (should (string-search "#+begin_example\nTest analytics\n,* a line with a star\n  figures: 42\n#+end_example" org))
                (should (string-search "* Data: commands (5 rows)\n| command | how | count | share |\n|-\n| cmd-1 | SPC x | 1 | 0.25 |\n| cmd-2 | a, \"quoted\" / key | 2 | 0.5 |" org))
                (should (string-search "3 of 5 rows" org))
                (should-not (string-search "cmd-4" org)))
              (+analytics-export-to "markdown" (expand-file-name "t.md" dir))
              (let ((md (read (expand-file-name "t.md" dir))))
                (should (string-prefix-p "# Test analytics\n" md))
                (should (string-search "```\nTest analytics\n* a line with a star" md))
                (should (string-search "| command | how | count | share |\n| --- | --- | --- | --- |\n| cmd-1 |" md)))
              (+analytics-export-to "text" (expand-file-name "t.txt" dir))
              (should (equal (read (expand-file-name "t.txt" dir))
                             "Test analytics\n* a line with a star\n  figures: 42\n"))
              (should-error (+analytics-export-to "docx" (expand-file-name "t.docx" dir)) :type 'user-error))
            ;; A page that names no data: as shown yes, data no.
            (with-temp-buffer
              (test-analytics-bare-mode)
              (let ((inhibit-read-only t)) (insert "Bare page\n"))
              (+analytics-export-to "org" (expand-file-name "b.org" dir))
              (should (string-search "Bare page" (read (expand-file-name "b.org" dir))))
              (should (string-match-p "no data to export"
                                      (cadr (should-error (+analytics-export-to "csv" (expand-file-name "b.csv" dir))
                                                          :type 'user-error))))))
        (delete-directory dir t)))))

(ert-deftest analytics-export/the-pages-say-what-their-data-is ()
  "Every page of the layer names its data, and the usage page's is the
commands with the ways they were run."
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  (load (expand-file-name "+analytics-export" test-lisp-dir) nil t)
  (dolist (page '("+analytics-overview" "+vault-contained")) (load (expand-file-name page test-lisp-dir) nil t))
  (dolist (page +analytics-pages)
    (should (fboundp (plist-get (cdr page) :tables))))
  (cl-letf (((symbol-function '+usage--merged)
             (lambda () '((find-file ("SPC ." . 7) ("M-x" . 2)) (save-buffer ("SPC f s" . 30))))))
    (should (equal (car (+analytics-export-usage-tables))
                   '("commands" ("command" "how" "count")
                     (("save-buffer" "SPC f s" 30) ("find-file" "SPC ." 7) ("find-file" "M-x" 2)))))
    ;; The suggestions go with it: worth, seconds, title, evidence.
    (cl-letf (((symbol-function '+usage-analytics-suggestions)
               (lambda (&rest _) '((:impact 40 :seconds 40.2 :title "Give x a key" :why ("a" "b")))))
              ((symbol-function '+usage-analytics--events) #'ignore)
              ((symbol-function '+usage--events-merged) #'ignore))
      (should (equal (cadr (+analytics-export-usage-tables))
                     '("suggestions" ("worth" "seconds" "suggestion" "evidence")
                       ((40 40 "Give x a key" "a b"))))))))

(ert-deftest datapass/mb-are-not-taken-for-gb ()
  "Below 1 GB the site says MB and the program drops the unit."
  (load (expand-file-name "+desktop" test-lisp-dir) nil t)
  (let ((read (+datapass--parse "{\"remaining_gb\": 512, \"total_gb\": 1.5, \"used_gb\": -510.5, \"percentage\": -34000}")))
    (should (= (alist-get 'remaining_gb read) 0.5))
    (should (= (alist-get 'used_gb read) 1.0))
    (should (< 66 (alist-get 'percentage read) 67)))
  (should (= (alist-get 'remaining_gb (+datapass--parse "{\"remaining_gb\": 8.4, \"total_gb\": 20}")) 8.4))
  (should-not (+datapass--parse "no JSON")))

(ert-deftest overview/data-by-day-and-for-another-emacs ()
  "The data of a day is counted plan by plan; suggestions can be printed;
a page that fails says why."
  (load (expand-file-name "+analytics-overview-data" test-lisp-dir) nil t)
  (let ((reading (lambda (time used total) (cons time `((used_gb . ,used) (total_gb . ,total) (valid_until . "26. December 2026"))))))
    ;; A pass for the night between two readings of the plan; newest first.
    (should (equal (+overview-data-used-by-day
                    (list (funcall reading "2026-12-05T09:00:00" 14.0 80.0) (funcall reading "2026-12-05T01:00:00" 0.5 1.5)
                          (funcall reading "2026-12-04T20:00:00" 12.0 80.0) (funcall reading "2026-12-04T10:00:00" 10.0 80.0)))
                   '(("2026-12-04" . 2.0) ("2026-12-05" . 2.5)))))
  (let ((plain (+overview-data--plain (list (list :id "a" :impact 5 :title (propertize "T" 'face 'bold) :why '("w") :do (lambda () 1))))))
    (should (equal plain '((:id "a" :impact 5 :title "T" :why ("w")))))
    (should (equal (read (prin1-to-string plain)) plain)))
  (should (equal (mapcar (lambda (s) (list (plist-get s :id) (plist-get s :impact)))
                         (+overview-data--insights '((info "Nothing" "to do") (warning "Down 34% by 01:00" "x") (recommend "R" "y"))))
                 '(("Down #% by #" 60) ("R" 40))))
  (cl-letf (((symbol-function '+overview-data-vault) (lambda () (error "No vault here"))))
    (let ((record (+overview-data-record 'vault)))
      (should (eq (plist-get record :page) 'vault))
      (should (equal (plist-get record :error) "No vault here")))))

(ert-deftest overview/one-page-from-all ()
  "Figures with their change, what stands out, the days, one list of
suggestions; drawn again, point stays on its line."
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  (load (expand-file-name "+analytics-overview" test-lisp-dir) nil t)
  (let* ((dir (make-temp-file "test-overview" t)) (today (format-time-string "%F")) (old (format-time-string "%F" (- (float-time) (* 9 86400))))
         (+overview-file (expand-file-name "o.eld" dir)) (+overview-dismissed-file (expand-file-name "d.eld" dir))
         (+overview--state nil) (+overview-days 7) (+overview--processes nil) (hidden (expand-file-name "usage.eld" dir))
         (suggestion (lambda (id impact) (list :id id :impact impact :title (concat "do " id) :why '("because")))))
    (unwind-protect
        (progn
          (with-temp-file hidden (prin1 '("gone") (current-buffer)))
          (+overview--load)
          (+overview--put (list :page 'usage :time (float-time) :alerts '("The house is on fire") :dismissed hidden
                                :figures (list (list :id 'h :value 4.0 :text "4.0 h" :label "a day" :before 2.0)
                                               (list :id 'n :value 10 :text "10" :label "small" :before 1 :floor 50))
                                :rows `((h "Emacs" "h" ((,old . 2.0) (,today . 4.0))))
                                :suggestions (mapcar (lambda (n) (funcall suggestion (nth n '("a" "b" "c" "d" "gone")) (- 90 n))) '(0 1 2 3 4))))
          ;; A figure without a past: what was noted nine days ago is its past.
          (setq +overview--state (plist-put +overview--state :kept (list (list "vault/degree" "self-contained" "%" (cons old 50.0)))))
          (+overview--put (list :page 'vault :time (float-time)
                                :figures (list (list :id 'degree :value 60.0 :text "60 %" :label "inside" :points t :good 'up))
                                :keep '((degree "self-contained" "%" 60.0)) :suggestions (list (funcall suggestion "v" 99))))
          (should (equal (+overview--kept 'vault 'degree) `((,old . 50.0) (,today . 60.0))))
          (should (equal (seq-take (+overview--change 'vault '(:id degree :value 60.0 :points t :good up)) 2) '("+10 pt" success)))
          (should (equal (car (+overview--change 'usage '(:id n :value 10 :before 1 :floor 50))) "="))
          ;; The alert first, no second word on its page; the small change is not spoken of.
          (should (equal (mapcar #'car (+overview--notable)) '(usage vault)))
          ;; Three of one page at most, none dismissed on its page.
          (should (equal (mapcar (lambda (s) (plist-get s :id)) (+overview--suggestions)) '("vault/v" "usage/a" "usage/b" "usage/c")))
          ;; Failed later: the figures stay, with the reason.
          (+overview--put '(:page vault :time 1 :error "No vault"))
          (should (plist-get (+overview--record 'vault) :figures))
          (+overview--save)
          (let ((state +overview--state)) (setq +overview--state nil) (+overview--load) (should (equal state +overview--state)))
          (cl-letf (((symbol-function '+overview--update) #'ignore)) (+overview/analytics))
          (with-current-buffer "*overview*"
            (let ((text (buffer-string)))
              (dolist (part '("The house is on fire" "4.0 h  \\+100 %" "No vault" "vault: \\|Vault: do v" "not read yet" "usual day"))
                (should (string-match-p part text))))
            (goto-char (point-min))
            (search-forward "do b")
            (let ((column (current-column)))
              ;; Something new above the line.
              (+overview--put (list :page 'datapass :time 1 :figures (list (list :id 'l :value 1 :text "1 GB" :label "left" :before 9))))
              (+overview--redraw)
              (should (equal (plist-get (+analytics-suggest-at-point) :id) "usage/b"))
              (should (= column (current-column))))
            ;; Dismissed here: gone here, the next of that page comes up.
            (+analytics-suggest/dismiss)
            (should-not (string-match-p "do b" (buffer-string)))
            (should (string-match-p "do d" (buffer-string)))
            ;; RET: a day is told, a line leads to its page.
            (goto-char (point-min))
            (let (said gone)
              (while (not (equal (get-text-property (point) '+overview-day) today)) (forward-char 1))
              (cl-letf (((symbol-function 'message) (lambda (&rest args) (setq said (apply #'format args))))
                        ((symbol-function '+analytics/go) (lambda (page) (setq gone page))))
                (+overview-open)
                (should (string-match-p "Emacs 4 h · self-contained 60 %" said))
                (goto-char (text-property-any (point-min) (point-max) '+overview-page 'vault))
                (+overview-open)
                (should (eq gone 'vault)))))
          (should (equal (mapcar #'car (+overview-tables)) '("figures" "days" "suggestions"))))
      (when (get-buffer "*overview*") (kill-buffer "*overview*"))
      (delete-directory dir t))))

(ert-deftest analytics/export-and-ask-work-on-any-page-once-loaded ()
  "Long after the file was loaded (nothing says then where it came from),
`e' and `a' on a page without commands of its own still find their files."
  (load (expand-file-name "+analytics" test-lisp-dir) nil t)
  (load (expand-file-name "+analytics-export" test-lisp-dir) nil t)
  (load (expand-file-name "+analytics-ask" test-lisp-dir) nil t)
  (should (file-exists-p (expand-file-name "+analytics-export.el" +analytics--directory)))
  (define-derived-mode test-analytics-plain-mode special-mode "Test plain")
  (let ((+analytics-pages
         (append +analytics-pages
                 '((plain :key "7" :name "Plain" :what "a page with nothing of its own"
                          :command ignore :mode test-analytics-plain-mode))))
        (load-file-name nil) exported asked)
    (cl-letf (((symbol-function '+analytics-export)
               (lambda (&rest _) (interactive) (setq exported t)))
              ((symbol-function '+analytics-ask)
               (lambda (&rest args) (setq asked args))))
      (with-temp-buffer
        (test-analytics-plain-mode)
        (+analytics/export)
        (should exported)
        (+analytics/ask)
        (should (equal (plist-get asked :title) "Plain analytics"))))))

;;; +prompt-sessions

(ert-deftest prompt-sessions/index-suggest-and-draw ()
  "From transcripts to the page: only typed sessions, by project, with what helps."
  (skip-unless (executable-find "jq"))
  (load (expand-file-name "+prompt-analytics-agents" test-lisp-dir) nil t)
  (load (expand-file-name "+prompt-analytics" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (make-temp-file "prompt-sessions" t)))
         (+agent-logs-roots `((nil . ,dir) ("inari" . ,(expand-file-name "copy/" dir))))
         ;; Two levels down, or the extracts count as transcripts of a project.
         (+agent-logs-directory (expand-file-name "cache/slim/" dir))
         (+prompt-sessions-file (expand-file-name "index.eld" dir)) (+prompt-sessions--cache nil)
         (start (- (float-time) 7200))
         (stamp (lambda (s) (format-time-string "%FT%T.000Z" (+ start s) t)))
         (write (lambda (project name entrypoint texts)
                  (let ((file (expand-file-name (format "%s/%s.jsonl" project name) dir)) (at 0))
                    (make-directory (file-name-directory file) t)
                    (with-temp-file file
                      (dolist (text texts)
                        (insert (json-serialize `(:type "user" :timestamp ,(funcall stamp at) :entrypoint ,entrypoint :cwd "/x"
                                                  :message (:role "user" :content ,text))) "\n"
                                (json-serialize `(:type "assistant" :timestamp ,(funcall stamp (+ at 60)) :entrypoint ,entrypoint
                                                  :message (:id ,(format "%s-%d" name at) :model "claude-opus-5-6"
                                                            :usage (:input_tokens 1000000 :output_tokens 0)
                                                            :content [(:type "tool_use" :id "t" :name "Bash" :input (:command "ls"))]))) "\n")
                        ;; Three minutes in which nothing happens but you reading.
                        (setq at (+ at 240))))
                    file))))
    (unwind-protect
        (progn
          (funcall write "-home-me-dotfiles" "a" "sdk-ts"
                   '("Fix the window focus bug. Always send sticky desktop notifications afterwards please."
                     "No, that's wrong, it still fails" "What is a daemon?"))
          (funcall write "-home-me" "b" "cli" '("Always send sticky desktop notifications, also here."))
          (funcall write "-home-me-dotfiles" "c" "sdk-cli" '("Rate this text"))
          (funcall write "-tmp-lab" "d" "sdk-ts" '("A test"))
          (should (= (length (+prompt-sessions--stale (+prompt-sessions--index))) 3))
          (+prompt-sessions-batch)
          ;; What ran on another machine says so.
          (let ((copy (funcall write "copy/-home-other-dotfiles" "e" "cli" '("From afar"))))
            (+prompt-sessions-batch)
            (should (equal (mapcar (lambda (p) (plist-get p :text)) (+prompt-sessions-prompts nil '("inari:dotfiles")))
                           '("From afar")))
            (remhash copy (+prompt-sessions--index))
            (delete-file copy))
          (should-not (+prompt-sessions--stale (+prompt-sessions--index)))
          (let ((prompts (+prompt-sessions-prompts)))
            (should (= (length prompts) 4))
            (should (equal (sort (delete-dups (mapcar (lambda (p) (plist-get p :project)) prompts)) #'string<) '("dotfiles" "~")))
            (should (= (length (+prompt-sessions-prompts nil '("dotfiles"))) 3))
            (should (= (length (+prompt-sessions-prompts (+ start 200))) 2))
            ;; Work, not the pause before the next prompt.
            (should (equal (delete-dups (mapcar (lambda (p) (round (plist-get p :busy))) prompts)) '(60)))
            (should (equal (mapcar (lambda (p) (and (+prompt-sessions--corrected-p p) t))
                                   (+prompt-sessions-prompts nil '("dotfiles")))
                           '(t nil nil)))
            ;; Said in two sessions, once each.
            (let ((groups (+prompt-sessions--repeated prompts)))
              (should (= (length groups) 1))
              (should (= (length (car groups)) 2)))
            (should (seq-find (lambda (s) (string-search "2 times in 2 sessions" (plist-get s :title)))
                              (+prompt-sessions-suggestions prompts)))
            ;; The one tip: from all sessions, kept, not given twice, no secret in it.
            (let (asked (+prompt-tips-file (expand-file-name "tips.eld" dir)) (familiar-models '((smart . test-model))))
              (add-to-list 'load-path (expand-file-name "familiar" test-lisp-dir))
              (when (require 'familiar nil t)
                (plist-put (car (last prompts)) :text "Log in with GITHUB_TOKEN=ghp_abc then")
                (cl-letf (((symbol-function 'familiar-request)
                           (lambda (p &rest args) (setq asked p) (funcall (plist-get args :callback) " Name the file. " nil)))
                          ((symbol-function '+prompt-sessions-prompts) (lambda (&rest _) prompts))
                          ((symbol-function '+prompt-sessions-update) #'ignore))
                  (+prompt/tip)
                  (should (string-search "4 prompts in 2 sessions, 1 of them corrected" asked))
                  (should (string-search "then: “No, that's wrong" asked))
                  (should (string-search "GITHUB_TOKEN=«…»" asked))
                  (should-not (string-search "ghp_abc" asked))
                  (should (equal (mapcar #'cdr (+analytics-suggest-tips +prompt-tips-file)) '("Name the file.")))
                  (+prompt/tip)
                  (should (string-search "suggest something else:\n- Name the file." asked)))))
            (should (= (length (nth 2 (+prompt-sessions-table))) 4)))
          (cl-letf (((symbol-function '+prompt-analytics-agents-insert) #'ignore)
                    ((symbol-function '+prompt-analytics--turns) (lambda (&rest _) nil)))
            (with-temp-buffer
              (+prompt-analytics-mode)
              (setq +analytics-suggest-file (expand-file-name "dismissed.eld" dir))
              (+prompt-analytics--render)
              (should (eq (+prompt-analytics--view) 'sessions))
              (dolist (part '("on the subscription" "prompts of yours in 2 sessions" "Suggestions"
                              "What a length sets off" "names a file, key or command" "The latest"))
                (should (string-search part (buffer-string))))
              (goto-char (point-max))
              (forward-line -1)
              (should (plist-get (+analytics-suggest-at-point) :prompt))
              (+prompt-analytics-switch)
              (should (string-search "requests from Emacs (familiar, gptel)" (buffer-string))))))
      (delete-directory dir t))))

;;; +prompt-analytics: limited to projects

(ert-deftest prompt-analytics/limited-to-projects ()
  "The page can be limited to projects: the requests from Emacs, the agent
sessions and the transcripts are all filtered by the same names."
  (load (expand-file-name "+prompt-analytics-agents" test-lisp-dir) nil t)
  (load (expand-file-name "+prompt-analytics" test-lisp-dir) nil t)
  (let* ((now (current-time))
         (turns (list (+prompt-analytics--make-turn :time now :project "dotfiles" :task 'ask :cost 0.1
                                                    :tokens-in 10 :tokens-out 5 :tokens-cached 0
                                                    :prompt "one" :prompt-words 1)
                      (+prompt-analytics--make-turn :time now :project "vault" :task 'ask :cost 0.2
                                                    :tokens-in 10 :tokens-out 5 :tokens-cached 0
                                                    :prompt "two" :prompt-words 1)
                      (+prompt-analytics--make-turn :time (time-subtract now (* 40 86400)) :project nil
                                                    :task 'ask :cost 0.4 :tokens-in 10 :tokens-out 5
                                                    :tokens-cached 0 :prompt "three" :prompt-words 1)))
         (rows (list (list 1 (float-time now) "m" "cli" 1 1 0 0 0 "s1" "dotfiles")
                     (list 1 (float-time now) "m" "cli" 1 1 0 0 0 "s2" "dotfiles")
                     (list 1 (float-time now) "m" "cli" 1 1 0 0 0 "s3" "-tmp-x"))))
    (cl-letf (((symbol-function '+prompt-analytics--turns) (lambda (&rest _) turns))
              ((symbol-function '+prompt-analytics-agents-rows) (lambda (&rest _) rows))
              ((symbol-function '+prompt-analytics--render) #'ignore))
      (with-temp-buffer
        (should (= (length (+prompt-analytics-turns-shown)) 3))
        (should (equal (+prompt-analytics-project-counts)
                       '(("dotfiles" . 3) ("(no project)" . 1) ("-tmp-x" . 1) ("vault" . 1))))
        (+prompt-analytics-scope '("dotfiles" "" "dotfiles"))
        (should (equal +prompt-analytics--projects '("dotfiles")))
        (should (equal (mapcar #'+prompt-analytics-turn-prompt (+prompt-analytics-turns-shown)) '("one")))
        ;; What was asked outside any project has a name too; the range still counts.
        (+prompt-analytics-scope '("(no project)" "vault"))
        (should (equal (mapcar #'+prompt-analytics-turn-prompt (+prompt-analytics-turns-shown))
                       '("two" "three")))
        (setq +prompt-analytics--days 7)
        (should (equal (mapcar #'+prompt-analytics-turn-prompt (+prompt-analytics-turns-shown)) '("two")))
        (+prompt-analytics-scope nil)
        (should-not +prompt-analytics--projects)
        (should (= (length (+prompt-analytics-turns-shown)) 2)))))
  ;; A transcript belongs to the folder that holds its .agent-shell.
  (should (equal (+prompt-analytics-agents-transcript-project
                  "/home/someone/dev/thing/.agent-shell/transcripts/2026-12-01.md")
                 "thing"))
  (should (equal (+prompt-analytics-agents-transcript-project
                  (expand-file-name "~/.agent-shell/transcripts/x.md"))
                 "~"))
  ;; The agent section draws only the projects asked for.
  (let ((+prompt-analytics-agents--scan nil))
    (cl-letf (((symbol-function '+prompt-analytics-agents-rows)
               (lambda (&rest _) (list (list 1 (float-time) "claude-opus-5-5" "cli" 100 50 0 0 0 "s1" "dotfiles")
                                       (list 1 (float-time) "claude-opus-5-5" "cli" 100 50 0 0 0 "s3" "-tmp-x"))))
              ((symbol-function '+prompt-analytics-agents-transcripts) #'ignore))
      (with-temp-buffer
        (+prompt-analytics-agents-insert (lambda (title) (insert title "\n")) nil '("dotfiles"))
        (should (string-search "dotfiles" (buffer-string)))
        (should-not (string-search "-tmp-x" (buffer-string))))
      (with-temp-buffer
        (+prompt-analytics-agents-insert (lambda (title) (insert title "\n")) nil '("nothing"))
        (should (string-search "No agent sessions in this range and these projects" (buffer-string)))))))

;;; Menus: one way to name them

(ert-deftest menus/are-named-one-way ()
  "A transient menu of this configuration is +THING/menu (or
+THING/PART-menu); one of a package ends in -menu.  M-x \"menu\" then
lists them all, and the word says what opens.  The names they had are
kept as obsolete aliases."
  (let ((case-fold-search nil) names)
    (dolist (file (append (directory-files test-lisp-dir t "\\.el\\'")
                          (directory-files (expand-file-name "familiar" test-lisp-dir) t "\\.el\\'")
                          (directory-files (expand-file-name "well-formed" test-lisp-dir) t "\\.el\\'")))
      (with-temp-buffer
        (insert-file-contents file)
        (while (re-search-forward "^ *(\\(?:eval `(\\)?transient-define-prefix \\([^ \n]+\\)" nil t)
          (push (match-string 1) names))))
    (should (> (length names) 20))
    (dolist (name names)
      (should (string-match-p
               (if (string-prefix-p "+" name)
                   "\\`\\+[a-z-]+/\\(?:[a-z-]+-\\)?menu\\'\\|\\`\\+analytics--menu\\'"
                 "\\`[a-z-]+-menu\\'")
               name))))
  ;; The old names still open the menus.
  (load (expand-file-name "+hunks" test-lisp-dir) nil t)
  (should (eq (indirect-function '+hunks-menu) (indirect-function '+hunks/menu)))
  (should (get '+hunks-menu 'byte-obsolete-info)))

;;; +http-leftovers: requests that left their buffers behind

(load (expand-file-name "+http-leftovers" test-lisp-dir) nil t)

(defmacro test-http-leftovers--with-server (url-var answer &rest body)
  "Run BODY with URL-VAR bound to a local server's URL.
The server sends ANSWER (a whole HTTP response) to every request, or holds
the connection open and says nothing when ANSWER is nil."
  (declare (indent 2))
  (let ((server (make-symbol "server")))
    `(let* ((,server (make-network-process
                      :name "test-http" :server t :host "127.0.0.1" :service t
                      :family 'ipv4 :noquery t
                      :filter (lambda (connection _)
                                (when ,answer
                                  (process-send-string connection ,answer)
                                  (delete-process connection)))))
            (,url-var (format "http://127.0.0.1:%d/" (process-contact ,server :service))))
       (unwind-protect (progn ,@body)
         (delete-process ,server)))))

(defun test-http-leftovers--count ()
  "How many hidden HTTP buffers there are."
  (seq-count (lambda (buffer) (string-match-p +http-leftovers-names (buffer-name buffer)))
             (buffer-list)))

(ert-deftest http-leftovers/a-terminated-curl-is-a-killed-one ()
  (should (equal (+http-leftovers-plz-terminated-a '(proc "terminated\n")) '(proc "killed\n")))
  (should (equal (+http-leftovers-plz-terminated-a '(proc "finished\n")) '(proc "finished\n")))
  (should (equal (+http-leftovers-plz-terminated-a '(proc 15)) '(proc 15))))

(ert-deftest http-leftovers/plz-request-stopped-by-sigterm-leaves-nothing ()
  ;; minuet stops an outdated request with SIGTERM.  plz's sentinel did not
  ;; know "terminated": no callback ran and the buffer stayed.
  (skip-unless (and (executable-find "curl") (require 'plz nil t)))
  (test-http-leftovers--with-server url nil
    (let* ((before (test-http-leftovers--count))
           (said nil)
           (process (plz 'get url :as 'string
                      :then (lambda (_) (setq said 'then))
                      :else (lambda (_) (setq said 'else)))))
      (sleep-for 0.3)
      (signal-process process 'SIGTERM)
      (with-timeout (5) (while (not said) (accept-process-output nil 0.05)))
      (accept-process-output nil 0.2)
      (should (eq said 'else))
      (should (= (test-http-leftovers--count) before)))))

(ert-deftest http-leftovers/answers-read-are-killed ()
  (let ((answer "HTTP/1.1 200 OK\r\nContent-Length: 2\r\nConnection: close\r\n\r\nok")
        (url-show-status nil))
    (test-http-leftovers--with-server url answer
      (let ((before (test-http-leftovers--count)))
        ;; Synchronous: readable until the function returns, gone after.
        (should (equal (+http-leftovers-kill-after-a
                        (lambda ()
                          (with-current-buffer (url-retrieve-synchronously url t)
                            (goto-char (point-max))
                            (buffer-substring (- (point) 2) (point)))))
                       "ok"))
        (should (= (test-http-leftovers--count) before))
        ;; Asynchronous: the callback still reads it, then it is gone.
        (let ((read nil))
          (+http-leftovers-kill-after-a
           (lambda ()
             (url-retrieve url (lambda (&rest _)
                                 (goto-char (point-max))
                                 (setq read (buffer-substring (- (point) 2) (point))))
                           nil t)))
          (with-timeout (5) (while (not read) (accept-process-output nil 0.05)))
          (should (equal read "ok"))
          (should (= (test-http-leftovers--count) before)))
        ;; Outside the advice url.el is as it was.
        (let ((buffer (url-retrieve-synchronously url t)))
          (should (buffer-live-p buffer))
          (kill-buffer buffer))))))

(ert-deftest http-leftovers/sweep-spares-what-is-in-use ()
  (let ((done (generate-new-buffer " *http example.org:443*"))
        (curl (generate-new-buffer " *plz-request-curl*"))
        (busy (generate-new-buffer " *http example.net:443*"))
        (other (generate-new-buffer " *something else*")))
    (unwind-protect
        (let ((process (make-pipe-process :name "test-busy" :buffer busy :noquery t)))
          (should (equal (sort (mapcar #'buffer-name (+http-leftovers)) #'string<)
                         (sort (list (buffer-name done) (buffer-name curl)) #'string<)))
          (should (= (+http-leftovers/sweep) 2))
          (should-not (buffer-live-p done))
          (should-not (buffer-live-p curl))
          (should (buffer-live-p busy))
          (should (buffer-live-p other))
          (delete-process process))
      (mapc (lambda (b) (when (buffer-live-p b) (kill-buffer b))) (list done curl busy other)))))

(ert-deftest prose/leo-answer-does-not-stay ()
  (let ((answer (generate-new-buffer " *http dict.leo.org:443*")))
    (should (equal (+prose--leo-read answer (insert "x") (buffer-string)) "x"))
    (should-not (buffer-live-p answer)))
  ;; Also when the answer cannot be parsed.
  (let ((answer (generate-new-buffer " *http dict.leo.org:443*")))
    (should-error (+prose--leo-read answer (search-forward "\n\n")))
    (should-not (buffer-live-p answer))))

;;; +perf: the idle collection waits until it is worth it

(ert-deftest perf/idle-gc-waits-longer-the-less-there-is-to-collect ()
  (let ((+perf-idle-gc-min-fill 0.25)
        (+perf-idle-gc-wait '(60 . 4)))
    ;; Little allocated: no idle collection at all.
    (should-not (+perf-idle-gc-wait 0.0))
    (should-not (+perf-idle-gc-wait 0.2))
    ;; Just worth it: a long pause.  Nearly full and beyond: a short one.
    (should (= (+perf-idle-gc-wait 0.25) 60))
    (should (= (+perf-idle-gc-wait 0.9) 4))
    (should (= (+perf-idle-gc-wait 3.0) 4))
    ;; Between them it falls evenly.
    (should (< 4 (+perf-idle-gc-wait 0.7) (+perf-idle-gc-wait 0.4) 60))
    (should (< (abs (- (+perf-idle-gc-wait 0.575) 32)) 0.001))))

(ert-deftest perf/allocation-estimate-follows-what-is-allocated ()
  (let ((before (+perf-allocated))
        (kept (make-list 100000 nil)))
    ;; 100 000 conses are 1.6 MB; the test itself allocates a little more.
    (should (< 1.6e6 (- (+perf-allocated) before) 2.0e6))
    (should (= (length kept) 100000)))
  (let ((before (+perf-allocated))
        (kept (make-string 1000000 ?x)))
    (should (< 1.0e6 (- (+perf-allocated) before) 1.1e6))
    (should (= (length kept) 1000000)))
  ;; A collection sets the count back.
  (garbage-collect)
  (should (< (+perf-allocated-since-gc) 1.0e6)))

(defvar gcmh-high-cons-threshold)
(defvar gcmh-idle-timer)
(ert-deftest perf/idle-gc-runs-only-when-due ()
  (let* ((gcmh-high-cons-threshold 1000)
         (gcmh-idle-timer nil)
         (+perf-idle-gc-min-fill 0.25)
         (+perf-idle-gc-wait '(60 . 4))
         (+perf-idle-gc-counts (cons 0 0))
         (allocated 0) (idle 0) (ran 0)
         (collect (lambda () (cl-incf ran))))
    (cl-letf (((symbol-function '+perf-allocated-since-gc) (lambda () allocated))
              ((symbol-function 'current-idle-time) (lambda () (seconds-to-time idle)))
              ((symbol-function 'gcmh-idle-garbage-collect) #'ignore))
      (unwind-protect
          (cl-flet ((next-look () (and (timerp gcmh-idle-timer)
                                       (round (float-time (time-subtract (timer--time gcmh-idle-timer) nil))))))
            ;; A pause of 4 s with almost nothing allocated: put off, looked at again in 30 s.
            (setq allocated 50 idle 4)
            (+perf-idle-gc-when-worth-it-a collect)
            (should (= ran 0))
            (should (= (next-look) 30))
            ;; Half full after 4 s: not yet (about 39 s are needed), looked at again soon.
            (setq allocated 500)
            (+perf-idle-gc-when-worth-it-a collect)
            (should (= ran 0))
            (should (= (next-look) 10))
            ;; Half full and idle for a minute: now.
            (setq idle 60)
            (+perf-idle-gc-when-worth-it-a collect)
            (should (= ran 1))
            ;; Nearly full: after the short pause already.
            (setq allocated 950 idle 4)
            (+perf-idle-gc-when-worth-it-a collect)
            (should (= ran 2))
            (should (equal +perf-idle-gc-counts '(2 . 2))))
        (when (timerp gcmh-idle-timer) (cancel-timer gcmh-idle-timer))))))

;;; +perf: this configuration's Lisp is compiled in memory

(ert-deftest perf/interpreted-functions-are-compiled-where-they-are ()
  (skip-unless (fboundp 'interpreted-function-p))
  (let* ((root (file-name-as-directory (make-temp-file "perf-compile" t)))
         (elsewhere (file-name-as-directory (make-temp-file "perf-other" t)))
         (+perf-compile-roots (list root))
         (+perf-compile-counts (list 0 0 0))
         (+perf-compile--refused (make-hash-table :test #'eq))
         (+perf-compile--dirs (make-hash-table :test #'equal))
         (+perf-compile--queue nil)
         (doom-user-dir nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "mine.el" root)
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun test-perf-compile-plain (x) (list x (* 2 x)))\n"
                    "(defun test-perf-compile-early (x) (test-perf-compile-later x (1+ x)))\n"
                    "(defmacro test-perf-compile-macro (x) `(list ,x ,x))\n"
                    "(let ((kept 5)) (defun test-perf-compile-closure (x) (+ x kept)))\n"
                    "(defun test-perf-compile-debugged (x) x)\n"))
          (with-temp-file (expand-file-name "theirs.el" elsewhere)
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defun test-perf-compile-foreign (x) x)\n"))
          (load (expand-file-name "mine.el" root) nil t)
          (load (expand-file-name "theirs.el" elsewhere) nil t)
          (put 'test-perf-compile-debugged 'edebug t)
          (should (interpreted-function-p (symbol-function 'test-perf-compile-plain)))
          ;; What came from the root, and only that; not what is being debugged.
          (let ((candidates (+perf-compile--candidates)))
            (should (memq 'test-perf-compile-plain candidates))
            (should (memq 'test-perf-compile-macro candidates))
            (should-not (memq 'test-perf-compile-foreign candidates))
            (should-not (memq 'test-perf-compile-debugged candidates)))
          ;; A slice with no time at all still does one, and the round goes
          ;; on from there: the list is not made again for every slice.
          (let ((left (+perf-compile-some 0)))
            (should (= left (length (+perf-compile--candidates))))
            (cl-letf (((symbol-function '+perf-compile--candidates)
                       (lambda () (error "listed again within a round"))))
              (should (= (+perf-compile-some 0) (1- left)))
              (should (= (+perf-compile-some 5) 0))))
          (should (compiled-function-p (symbol-function 'test-perf-compile-plain)))
          (should (equal (test-perf-compile-plain 3) '(3 6)))
          (should (compiled-function-p (symbol-function 'test-perf-compile-closure)))
          (should (= (test-perf-compile-closure 1) 6))
          (should (compiled-function-p (cdr (symbol-function 'test-perf-compile-macro))))
          (should (equal (macroexpand '(test-perf-compile-macro a)) '(list a a)))
          (should (interpreted-function-p (symbol-function 'test-perf-compile-foreign)))
          (should (interpreted-function-p (symbol-function 'test-perf-compile-debugged)))
          ;; It calls something not defined yet, which turns out to be a macro:
          ;; compiled, it would have called a function of that name.
          (should (interpreted-function-p (symbol-function 'test-perf-compile-early)))
          (should (= (nth 1 +perf-compile-counts) 1))
          ;; Not tried over and over while nothing new was loaded.
          (+perf-compile-some 5)
          (should (= (nth 1 +perf-compile-counts) 1))
          (with-temp-file (expand-file-name "later.el" root)
            (insert ";;; -*- lexical-binding: t; -*-\n"
                    "(defmacro test-perf-compile-later (a b) `(list ,a ,b))\n"))
          (load (expand-file-name "later.el" root) nil t)
          (should (equal (test-perf-compile-early 1) '(1 2)))
          (+perf-compile-some 5)
          (should (compiled-function-p (symbol-function 'test-perf-compile-early)))
          (should (equal (test-perf-compile-early 1) '(1 2)))
          ;; Evaluated again (a live patch): interpreted, then compiled again.
          (eval '(defun test-perf-compile-plain (x) (list x)) t)
          (should (interpreted-function-p (symbol-function 'test-perf-compile-plain)))
          (+perf-compile-some 5)
          (should (compiled-function-p (symbol-function 'test-perf-compile-plain)))
          (should (equal (test-perf-compile-plain 3) '(3))))
      (dolist (s '(test-perf-compile-plain test-perf-compile-early test-perf-compile-macro
                   test-perf-compile-closure test-perf-compile-debugged
                   test-perf-compile-foreign test-perf-compile-later))
        (fmakunbound s))
      (put 'test-perf-compile-debugged 'edebug nil)
      (delete-directory root t)
      (delete-directory elsewhere t))))

(ert-deftest perf/a-function-the-compiler-refuses-opens-no-window ()
  ;; (lambda (t) ...) runs interpreted and cannot be compiled: the compiler's
  ;; log window came up in the middle of the work.
  (skip-unless (fboundp 'interpreted-function-p))
  (let ((+perf-compile-counts (list 0 0 0))
        (+perf-compile--refused (make-hash-table :test #'eq)))
    (unwind-protect
        (save-window-excursion
          (delete-other-windows)
          (eval '(defun test-perf-compile-refused (list) (mapcar (lambda (t) t) list)) t)
          (should (eq (+perf-compile--try 'test-perf-compile-refused) 'failed))
          (should (interpreted-function-p (symbol-function 'test-perf-compile-refused)))
          (should (equal (test-perf-compile-refused '(1 2)) '(1 2)))
          (should (= (length (window-list)) 1))
          (should-not (get-buffer-window "*Compile-Log*"))
          ;; Not tried again as long as it is the same definition.
          (should-not (+perf-compile--try 'test-perf-compile-refused))
          (should (= (nth 2 +perf-compile-counts) 1)))
      (fmakunbound 'test-perf-compile-refused))))

(ert-deftest diagnostics/a-resting-mouse-is-not-looked-up-again ()
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (with-temp-buffer
    (insert "some text here\n")
    (save-window-excursion
      (set-window-buffer (selected-window) (current-buffer))
      (let ((+diagnostics--mouse-point nil)
            (looked 0) (x 10))
        (cl-letf (((symbol-function 'mouse-pixel-position)
                   (lambda () (cons (selected-frame) (cons x 5))))
                  ((symbol-function 'window-at-x-y) (lambda (&rest _) (selected-window)))
                  ((symbol-function 'window-inside-pixel-edges) (lambda (&rest _) '(0 0 100 100)))
                  ((symbol-function 'posn-at-x-y)
                   (lambda (&rest _) (cl-incf looked) (list (selected-window) 3 '(0 . 0) 0))))
          (should (equal (+diagnostics--mouse-point) (cons (current-buffer) 3)))
          (should (equal (+diagnostics--mouse-point) (cons (current-buffer) 3)))
          (should (= looked 1))
          ;; The mouse moved, or the text under it changed: looked up again.
          (setq x 11)
          (+diagnostics--mouse-point)
          (should (= looked 2))
          (goto-char (point-min)) (insert "x")
          (+diagnostics--mouse-point)
          (should (= looked 3)))))))

;;; +popup-return: a closed popup gives back the one it replaced

(load (expand-file-name "+popup-return" test-lisp-dir) nil t)
(defvar +popup-buffer-mode nil)

(defmacro test-popup-return--with (&rest body)
  "Run BODY with popup buffers `a' and `b', a window `win' showing `a',
and `shown' collecting what `display-buffer' is asked for.
`test-popup-return--take' displays a buffer in `win' as a popup would."
  (declare (indent 0))
  `(let ((a (generate-new-buffer "test-popup-a"))
         (b (generate-new-buffer "test-popup-b"))
         shown)
     (unwind-protect
         (save-window-excursion
           (delete-other-windows)
           (let ((win (split-window)))
             (set-window-buffer win a)
             (dolist (buffer (list a b))
               (with-current-buffer buffer (setq-local +popup-buffer-mode t)))
             (cl-letf (((symbol-function '+popup-window-p) (lambda (&optional _) t))
                       ((symbol-function '+popup-windows) (lambda () (list win)))
                       ((symbol-function 'display-buffer)
                        (lambda (buffer &rest _) (push buffer shown) (selected-window))))
               ,@body)))
       (kill-buffer a)
       (kill-buffer b))))

(defun test-popup-return--take (window buffer)
  "Display BUFFER in WINDOW the way a popup rule with the same slot does."
  (+popup-return-note-a (lambda (buf &rest _) (set-window-buffer window buf) window) buffer))

(defun test-popup-return--close (window _force)
  (delete-window window)
  t)

(ert-deftest popup-return/the-popup-that-was-taken-over-comes-back ()
  (test-popup-return--with
    (test-popup-return--take win b)
    (should (equal (+popup-return--previous win) (list a)))
    (should (+popup-return-a #'test-popup-return--close win nil))
    (should (equal shown (list a)))))

(ert-deftest popup-return/a-buffer-switched-to-in-the-window-replaces-it ()
  ;; An analytics page switched to another one in its window: q closes,
  ;; and the page before does not come back.
  (test-popup-return--with
    (with-selected-window win
      (let ((display-buffer-overriding-action '(display-buffer-same-window)))
        (test-popup-return--take win b)))
    (should-not (+popup-return--previous win))
    (should (+popup-return-a #'test-popup-return--close win nil))
    (should-not shown)))

(ert-deftest popup-return/a-popup-in-a-window-of-its-own-gives-nothing-back ()
  (test-popup-return--with
    ;; The window was made for it: what an earlier window of that name
    ;; remembered does not count.
    (set-window-parameter win '+popup-return (list b))
    (cl-letf (((symbol-function '+popup-windows) (lambda () nil)))
      (test-popup-return--take win a))
    (should-not (window-parameter win '+popup-return))))

(ert-deftest popup-return/popups-taken-over-in-turn-come-back-in-turn ()
  (test-popup-return--with
    (let ((c (generate-new-buffer "test-popup-c")))
      (unwind-protect
          (progn
            (with-current-buffer c (setq-local +popup-buffer-mode t))
            (test-popup-return--take win b)
            (test-popup-return--take win c)
            (should (equal (+popup-return--previous win) (list b a)))
            ;; Closing c shows b, in a window that remembers a.
            (should (+popup-return-a #'test-popup-return--close win nil))
            (should (equal shown (list b)))
            (should (equal (window-parameter (selected-window) '+popup-return) (list a))))
        (kill-buffer c)))))

(ert-deftest popup-return/nothing-comes-back-that-should-not ()
  (test-popup-return--with
    (test-popup-return--take win b)
    ;; The popup refused to close (its :quit is nil).
    (should-not (+popup-return-a (lambda (&rest _) nil) win nil))
    (should-not shown)
    ;; No popup any more, or on screen elsewhere.
    (with-current-buffer a (setq-local +popup-buffer-mode nil))
    (should-not (+popup-return--previous win))
    (with-current-buffer a (setq-local +popup-buffer-mode t))
    (set-window-buffer (selected-window) a)
    (should-not (+popup-return--previous win))
    ;; Switched off.
    (set-window-buffer (selected-window) (get-buffer-create "*scratch*"))
    (let ((+popup-return nil))
      (should (+popup-return-a #'test-popup-return--close win nil))
      (should-not shown))))

;;; +org-roam: the database is brought up to date when idle

(load (expand-file-name "+org-roam" test-lisp-dir) nil t)
(defvar org-roam-db-update-on-save)

(defmacro test-org-roam--pending (&rest body)
  "Run BODY with nothing waiting, no timer left behind and `indexed'
collecting the files `org-roam-db-update-file' is asked for."
  (declare (indent 0))
  `(let ((+org-roam--pending nil) (+org-roam--pending-timer nil)
         (+org-roam-update-idle 2) (org-roam-db-update-on-save t)
         (file (make-temp-file "test-roam" nil ".org"))
         indexed)
     (unwind-protect
         (cl-letf (((symbol-function 'org-roam-db-update-file)
                    (lambda (&optional f) (push f indexed))))
           ,@body)
       (when (timerp +org-roam--pending-timer) (cancel-timer +org-roam--pending-timer))
       (delete-file file))))

(ert-deftest org-roam/a-saved-note-is-indexed-later-not-in-the-save ()
  (test-org-roam--pending
    (let ((inside 0))
      (with-temp-buffer
        (setq buffer-file-name file)
        (+org-roam-update-later-a (lambda () (cl-incf inside)))
        (+org-roam-update-later-a (lambda () (cl-incf inside))) ; saved twice: waits once
        (set-buffer-modified-p nil))
      (should (= inside 0))
      (should-not indexed)
      (should (equal +org-roam--pending (list file)))
      (should (timerp +org-roam--pending-timer))
      ;; The pause comes.
      (should (+org-roam-update-pending))
      (should (equal indexed (list file)))
      (should-not +org-roam--pending)
      (should-not +org-roam--pending-timer))))

(ert-deftest org-roam/a-query-sees-what-was-saved ()
  (test-org-roam--pending
    (setq +org-roam--pending (list file))
    (+org-roam-up-to-date-a [:select * :from nodes])
    (should (equal indexed (list file)))
    (should-not +org-roam--pending)
    ;; The queries of the indexing itself do not start it again.
    (setq +org-roam--pending (list file) indexed nil)
    (let ((+org-roam--updating t)) (+org-roam-up-to-date-a nil))
    (should-not indexed)))

(ert-deftest org-roam/indexing-inside-the-save-when-asked-for ()
  (test-org-roam--pending
    (let ((inside 0) (+org-roam-update-idle nil))
      (with-temp-buffer
        (setq buffer-file-name file)
        (+org-roam-update-later-a (lambda () (cl-incf inside)))
        (set-buffer-modified-p nil))
      (should (= inside 1))
      (should-not +org-roam--pending))))

(ert-deftest org-roam/a-file-that-is-gone-or-fails-does-not-wait-for-ever ()
  (test-org-roam--pending
    (setq +org-roam--pending (list "/nonexistent/test-roam-gone.org" file))
    (cl-letf (((symbol-function 'org-roam-db-update-file)
               (lambda (&optional _) (error "No such table"))))
      (let ((inhibit-message t)) (should (+org-roam-update-pending))))
    (should-not +org-roam--pending)))

(ert-deftest org-roam/a-key-leaves-the-rest-for-the-next-pause ()
  (test-org-roam--pending
    (setq +org-roam--pending (list file))
    ;; Input arrives while the file is indexed: `while-no-input' gives t.
    (cl-letf (((symbol-function 'org-roam-db-update-file)
               (lambda (&optional _) (throw throw-on-input t))))
      (should-not (+org-roam-update-pending t)))
    (should (equal +org-roam--pending (list file)))
    (should (timerp +org-roam--pending-timer))))

(ert-deftest org-roam/a-stopped-attempt-leaves-no-half-open-note ()
  "Org-roam opens a note nobody visits; a key in the middle of that left a
buffer with half of Org mode, and it was the note's from then on."
  (test-org-roam--pending
    (dolist (stop (list (lambda () (throw throw-on-input t)) (lambda () (error "Broken"))))
      (setq +org-roam--pending (list file))
      (cl-letf (((symbol-function 'org-roam-db-update-file)
                 (lambda (&optional f) (find-file-noselect f) (funcall stop))))
        (let ((inhibit-message t)) (+org-roam-update-pending t)))
      (should-not (find-buffer-visiting file))
      ;; One that was open before stays.
      (let ((mine (find-file-noselect file)))
        (unwind-protect
            (cl-letf (((symbol-function 'org-roam-db-update-file)
                       (lambda (&optional _) (funcall stop))))
              (setq +org-roam--pending (list file))
              (let ((inhibit-message t)) (+org-roam-update-pending t))
              (should (buffer-live-p mine)))
          (kill-buffer mine))))))

;;; +usage-analytics: suggestions from the records

(defun test-usage-analytics--events ()
  "Made-up flow events: (START END COMMAND COUNT KEYS MODE PROJECT EDITED)."
  (let ((t0 (float-time (encode-time (list 0 0 10 2 12 2026 nil -1 nil)))) (n 0) out)
    (cl-flet ((ev (command keys &optional edited)
                (push (list (+ t0 (* 5 n)) (+ t0 (* 5 n)) command 1 keys 'org-mode "vault" edited) out)
                (cl-incf n)))
      (dotimes (_ 20) (ev 'test-ua-bound "M-x"))
      (dotimes (_ 4) (ev 'test-ua-unbound "M-x"))
      (dotimes (_ 2) (ev 'test-ua-rare "M-x"))
      (ev 'save-buffer "SPC f s" t))
    (nreverse out)))

(ert-deftest usage-analytics/suggestions-most-worth-it-first ()
  (load (expand-file-name "+usage" test-lisp-dir) nil t)
  (load (expand-file-name "+usage-flows" test-lisp-dir) nil t)
  (load (expand-file-name "+usage-analytics" test-lisp-dir) nil t)
  (cl-letf (((symbol-function 'where-is-internal)
             (lambda (cmd &rest _) (and (eq cmd 'test-ua-bound) [24 19]))))
    (let* ((suggestions (+usage-analytics-suggestions
                         (test-usage-analytics--events)
                         '(((prefix . "SPC n r") . 12) ((prefix . "SPC x") . 2) ((command . foo) . 99))))
           (ids (mapcar (lambda (s) (plist-get s :id)) suggestions)))
      ;; 20 times M-x for a bound command (40 s), a prefix given up 12 times
      ;; (18 s), 4 times M-x for an unbound one (8 s).  Run with M-x twice
      ;; and unbound: below the three times that make a suggestion; a
      ;; prefix given up twice: no habit.
      (should (equal ids '("key:test-ua-bound" "prefix:SPC n r" "bind:test-ua-unbound")))
      (should (equal (plist-get (car suggestions) :title) "Press C-x C-s for test-ua-bound"))
      (should (eq (plist-get (car suggestions) :command) 'test-ua-bound))
      (should (= (plist-get (car suggestions) :impact) 40))
      (should (apply #'>= (mapcar (lambda (s) (plist-get s :impact)) suggestions)))
      (should (string-search "20 times" (car (plist-get (car suggestions) :why))))))
  ;; Chains: typing and correcting is no chain worth a command, and the
  ;; same commands in another order are one chain, the most frequent.
  (should (equal (+usage-analytics--chains-worth-a-command
                  '(((evil-append backward-kill-word evil-delete-backward-char-and-join) 159 951.0)
                    ((magit-status magit-stage-file magit-commit) 12 80.0)
                    ((magit-stage-file magit-status magit-commit) 9 60.0)
                    ((evil-append save-buffer evil-delete-char) 7 30.0)
                    ((save-buffer evil-append recompile) 6 20.0)
                    ((recompile evil-insert save-buffer evil-delete-char) 5 20.0)))
                 '(((magit-status magit-stage-file magit-commit) 12 80.0)
                   ((save-buffer evil-append recompile) 6 20.0))))
  (should (= (+usage-analytics-impact 0) 0))
  (should (= (+usage-analytics-impact 60) 50))
  (should (< (+usage-analytics-impact 100000) 101)))

(ert-deftest usage-analytics/a-dismissed-suggestion-stays-away ()
  (load (expand-file-name "+usage-analytics" test-lisp-dir) nil t)
  (let* ((+usage-analytics-suggestions-file (make-temp-file "test-usage-sug" nil ".eld"))
         (suggestions '((:id "a" :impact 70 :seconds 140 :title "First" :why ("because") :command car)
                        (:id "b" :impact 20 :seconds 15 :title "Second" :why ("why not")))))
    (unwind-protect
        (with-temp-buffer
          (+usage-analytics--insert-suggestions suggestions)
          (should (string-search "  1 " (buffer-string)))
          (should (string-search "First" (buffer-string)))
          (should (string-search "Second" (buffer-string)))
          (goto-char (point-min))
          (should (equal (plist-get (+usage-analytics--suggestion-at-point) :id) "a"))
          (+usage-analytics--move 1)
          (should (equal (plist-get (+usage-analytics--suggestion-at-point) :id) "b"))
          ;; Dismissed: kept in the file, not shown, counted.
          (+usage-analytics--dismissed-put '("a"))
          (erase-buffer)
          (+usage-analytics--insert-suggestions suggestions)
          (should-not (string-search "First" (buffer-string)))
          (should (string-search "1 dismissed are not shown" (buffer-string)))
          ;; All dismissed: the page says there is nothing, and how many hide.
          (+usage-analytics--dismissed-put '("a" "b"))
          (erase-buffer)
          (+usage-analytics--insert-suggestions suggestions)
          (should (string-search "Nothing the records can show" (buffer-string)))
          (should (string-search "2 dismissed" (buffer-string))))
      (delete-file +usage-analytics-suggestions-file))))

;;;; +prose-analytics: how a text, or many, reads

(defmacro test-prose-analytics--with (&rest body)
  "Run BODY in a directory `dir' with every file of the page in it."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "test-prose" t)))
          (process-environment (cons "GIT_CEILING_DIRECTORIES=/tmp" process-environment)))
     (add-to-list 'load-path (expand-file-name "well-formed" test-lisp-dir))
     (load (expand-file-name "+prose-analytics" test-lisp-dir) nil t)
     (let ((+prose-index-file (expand-file-name "cache/index.eld" dir))
           (+prose-analytics-history-file (expand-file-name "cache/history.eld" dir))
           (+prose-analytics-dismissed-file (expand-file-name "cache/dismissed.eld" dir))
           (+prose-tips-file (expand-file-name "cache/tips.eld" dir))
           (+prose-analytics--index nil)
           (+prose-analytics-vault (expand-file-name "vault" dir)))
       (make-directory +prose-analytics-vault)
       (unwind-protect (progn ,@body)
         (delete-directory dir t)))))

(defconst test-prose-analytics--long
  (concat "This sentence was written by a person who, in order to make a point that could have been "
          "made in a few words, went on and on about the thing that had been noticed by everybody "
          "else in the room a long time before the person had even started to speak about it. ")
  "A sentence that is too long, too hard and passive.")

(ert-deftest prose-analytics/one-text-says-what-to-do-first ()
  (test-prose-analytics--with
    (let ((file (expand-file-name "a.org" dir)))
      (with-temp-file file
        (insert "#+title: A\n\n* Easy\n\nThe cat sat down. It was a warm day and the sun was out. "
                "We ate.\n\n* Hard\n\n" test-prose-analytics--long test-prose-analytics--long "\n"))
      (let ((source (find-file-noselect file)))
        (unwind-protect
            (with-temp-buffer
              (+prose-analytics-mode)
              (setq +prose-analytics--source source)
              (+prose-analytics--render)
              (let* ((text (buffer-substring-no-properties (point-min) (point-max)))
                     (suggestions (plist-get +prose-analytics--data :suggestions))
                     (impacts (mapcar (lambda (s) (plist-get s :impact)) suggestions)))
                (dolist (part '("Figures" "Suggestions" "Sections compared" "Easy" "Hard"
                                "the score goes from" "Readability" "Sentence lengths"))
                  (should (string-search part text)))
                (should (equal impacts (sort (copy-sequence impacts) #'>)))
                ;; RET on a section goes to it in the text.
                (goto-char (point-min))
                (search-forward "Sections compared")
                (search-forward "Hard")
                (save-window-excursion
                  (+analytics-suggest/open)
                  (should (eq (window-buffer) source))
                  (should (equal (with-current-buffer source (buffer-substring (point) (line-end-position)))
                                 "* Hard")))
                ;; x hides one for good, U brings it back.
                (goto-char (point-min))
                (+analytics-suggest/next)
                (let ((title (plist-get (+analytics-suggest-at-point) :title)))
                  (+analytics-suggest/dismiss)
                  (should-not (string-search title (buffer-string)))
                  (should (string-search "1 dismissed are not shown" (buffer-string)))
                  (+analytics-suggest/undismiss)
                  (should (string-search title (buffer-string))))
                ;; The question's digest and the export hold them too.
                (should (string-search (plist-get (car suggestions) :title) (+prose-analytics--digest)))
                (load (expand-file-name "+analytics-export" test-lisp-dir) nil t)
                (should (equal (mapcar #'car (+analytics-export-prose-tables))
                               '("suggestions" "sections" "findings"))))
              ;; One line a day, however often one looks.
              (should (= (length (cdr (assoc file (+prose-analytics--history)))) 1))
              ;; A section alone.
              (setq +prose-analytics--scope 'section
                    +prose-analytics--place (with-current-buffer source
                                              (goto-char (point-min)) (search-forward "The cat") (point-marker)))
              (+prose-analytics--render)
              (should (string-search "a.org: Easy" (buffer-string)))
              (should (< (length (plist-get +prose-analytics--data :words)) 25)))
          (kill-buffer source))))))

(ert-deftest prose-analytics/many-texts-are-checked-by-another-emacs ()
  (test-prose-analytics--with
    (let ((default-directory +prose-analytics-vault))
      (write-region (concat "* A\n\n" test-prose-analytics--long test-prose-analytics--long "\n") nil "a.org")
      (make-directory "copy")
      (copy-file "a.org" "copy/a.org")
      (write-region "The cat sat down.  It was warm.\n" nil "b.txt")
      (write-region "#+title: Nothing else\n" nil "empty.org")
      (write-region "(not prose)" nil "c.el"))
    (with-temp-buffer
      (+prose-analytics-mode)
      (setq +prose-analytics--scope 'vault)
      (+prose-analytics--show)
      (should +prose-index-progress)
      (should (string-search "Checking in the background" (+prose-analytics--status +prose-analytics--data)))
      (let ((until (+ (float-time) 30)))
        (while (and +prose-index-progress (< (float-time) until)) (accept-process-output nil 0.05)))
      ;; Drawn again by itself; the copy counts once, the empty file not.
      (let ((sum (plist-get +prose-analytics--data :sum)))
        (should (= (length (plist-get +prose-analytics--data :files)) 4))
        (should (= (plist-get sum :files) 2))
        (should-not (plist-get +prose-analytics--data :stale))
        (should (assq 'long-sentence (plist-get sum :rules))))
      (dolist (part '("Every file is checked" "Texts that need work most" "a.org" "What comes up most"))
        (should (string-search part (buffer-string))))
      (should (= #o600 (file-modes +prose-index-file)))
      ;; A changed file, and only that, is asked about again.
      (write-region "Now it rains.\n" nil (expand-file-name "b.txt" +prose-analytics-vault))
      (set-file-times (expand-file-name "b.txt" +prose-analytics-vault) (time-add nil 60))
      (+prose-analytics-refresh)
      (should (equal (mapcar #'file-name-nondirectory (plist-get +prose-analytics--data :stale)) '("b.txt"))))))

(ert-deftest prose-index/in-a-repository-yours-is-what-you-committed ()
  (skip-unless (executable-find "git"))
  (load (expand-file-name "+prose-index" test-lisp-dir) nil t)
  (let* ((dir (file-name-as-directory (file-truename (make-temp-file "prose-own" t))))
         (+prose-index-own-file (expand-file-name "own.eld" dir))
         (+prose-index-not-yours (list (expand-file-name "got/" dir)))
         (process-environment (append '("GIT_CONFIG_GLOBAL=/dev/null" "GIT_CONFIG_SYSTEM=/dev/null") process-environment))
         (git (lambda (repo &rest args)
                (let ((default-directory (expand-file-name repo dir)))
                  (should (zerop (apply #'call-process "git" nil nil nil args))))))
         (put (lambda (repo name who)
                (write-region "Text.\n" nil (expand-file-name (concat repo name) dir) nil 'silent)
                (funcall git repo "add" ".")
                (funcall git repo "-c" (concat "user.name=" who) "-c" (concat "user.email=" who "@example.org")
                         "commit" "-qm" name)))
         files
         (names (lambda () (sort (mapcar (lambda (f) (file-relative-name f dir)) (car (+prose-index-own files))) #'string<)))
         (ask (lambda ()
                (let (done)
                  (+prose-index-own-update files (lambda (new) (setq done (list new))))
                  (with-timeout (20 (error "Git took too long")) (while (not done) (accept-process-output nil 0.02)))
                  (car done)))))
    (unwind-protect
        (progn
          (dolist (d '("fork/" "own/" "loose/" "got/")) (make-directory (expand-file-name d dir)))
          (dolist (repo '("fork/" "own/"))
            (funcall git repo "init" "-q")
            (funcall git repo "config" "user.name" "me")
            (funcall git repo "config" "user.email" "me@example.org"))
          (dolist (name '("a.md" "b.md" "c.md")) (funcall put "fork/" name "them"))
          (funcall put "fork/" "ä mine.md" "me")
          (funcall put "own/" "x.org" "me")
          (write-region "New.\n" nil (expand-file-name "own/new.org" dir) nil 'silent)
          (dolist (f '("loose/n.txt" "got/book.txt")) (write-region "T.\n" nil (expand-file-name f dir) nil 'silent))
          (setq files (mapcar (lambda (f) (expand-file-name f dir))
                              '("fork/a.md" "fork/b.md" "fork/c.md" "fork/ä mine.md" "own/x.org" "own/new.org"
                                "loose/n.txt" "got/book.txt")))
          ;; Unknown repositories are named, not guessed at.
          (should (equal (funcall names) '("loose/n.txt")))
          (should (= (length (cdr (+prose-index-own files))) 2))
          (should (funcall ask))
          (should (equal (funcall names) '("fork/ä mine.md" "loose/n.txt" "own/new.org" "own/x.org")))
          (should-not (cdr (+prose-index-own files)))
          ;; Asked again only where something was committed.
          (should-not (funcall ask))
          (funcall put "fork/" "a.md2" "them")
          (should (funcall ask)))
      (delete-directory dir t))))

(ert-deftest prose-analytics/the-tip-is-kept-and-not-given-twice ()
  (test-prose-analytics--with
    (let (prompt (familiar-models '((smart . test-model))))
      (add-to-list 'load-path (expand-file-name "familiar" test-lisp-dir))
      (skip-unless (require 'familiar nil t))
      (cl-letf (((symbol-function 'familiar-request)
                 (lambda (p &rest args) (setq prompt p) (funcall (plist-get args :callback) " Write shorter. " nil))))
        (with-temp-buffer
          (text-mode)
          (insert test-prose-analytics--long)
          (+prose/tip)
          (should (string-search "<text>" prompt))
          (should (equal (mapcar #'cdr (+analytics-suggest-tips +prose-tips-file)) '("Write shorter.")))
          (+prose/tip)
          (should (string-search "Not again what these said:\n- Write shorter." prompt)))
        (with-temp-buffer
          (text-mode)
          (insert "Too short.")
          (should-error (+prose/tip) :type 'user-error))))))

;;;; +session-analytics: one agent session

(defun test-session--transcript (file)
  "Write a small Claude Code transcript into FILE."
  (let ((n 0) (id 0))
    (with-temp-file file
      (cl-labels
          ((line (&rest object)
             (insert (json-serialize
                      (append (list :timestamp (format-time-string "%FT%T.000Z" (+ 1.7e9 (* 60 (cl-incf n))) t)
                                    :cwd "/nowhere")
                              object))
                     "\n"))
           (prompt (text) (line :type "user" :origin '(:kind "human")
                                :message (list :content (vector (list :type "text" :text text)))))
           (answer (&rest blocks)
             (cl-incf id)
             ;; One line a block, each with the usage of the whole answer.
             (dolist (block blocks)
               (line :type "assistant"
                     :message (list :id (format "m%d" id) :model "claude-opus-5-6" :content (vector block)
                                    :usage '(:input_tokens 10 :output_tokens 100 :cache_read_input_tokens 1000)))))
           (tool (key name input) (list :type "tool_use" :id key :name name :input input))
           (result (key &optional error)
             (line :type "user"
                   :message (list :content (vector (list :type "tool_result" :tool_use_id key
                                                         :is_error (if error t :false) :content (or error "fine")))))))
        (prompt "<context ref=\"file:///a/secret.txt\">zzz attached</context> Please make the red button in the toolbar blue")
        (answer '(:type "text" :text "I start.") (tool "t1" "Read" '(:file_path "/a/b.el")))
        (result "t1")
        (answer (tool "t2" "Edit" '(:file_path "/a/b.el")))
        (result "t2" "Exit code 1\nboom")
        (answer '(:type "text" :text "It is blue."))
        (prompt "The button is still not blue. Send a sticky desktop notification when finished")
        (answer '(:type "text" :text "Now it is."))
        (line :type "user" :origin '(:kind "task-notification") :message '(:content "<task-notification>x</task-notification>"))
        (line :type "user" :isMeta t :message '(:content "meta"))
        (line :type "system" :subtype "compact_boundary" :compactMetadata '(:trigger "auto" :preTokens 5000))
        (line :type "user" :isCompactSummary t :message '(:content "This session is being continued"))
        (prompt "Also add tests.  Send the sticky desktop notification once finished")
        (answer '(:type "text" :text "Tests added."))
        (line :type "user" :message '(:content [(:type "text" :text "[Request interrupted by user]")]))
        (line :type "ai-title" :aiTitle "Blue button"))
      ;; A live session: the last line is half there.
      (insert "{\"type\":\"assist"))))

(ert-deftest session-analytics/prompts-and-what-they-set-off ()
  (skip-unless (executable-find "jq"))
  (load (expand-file-name "+session-analytics" test-lisp-dir) nil t)
  (let* ((file (make-temp-file "test-session" nil ".jsonl"))
         (+session-analytics-dismissed-file (concat file ".dismissed"))
         (+agent-logs-directory (file-name-as-directory (concat file ".slim")))
         (+session-analytics--read nil))
    (unwind-protect
        (with-temp-buffer
          (test-session--transcript file)
          (+session-analytics-mode)
          (setq +session-analytics--file file)
          (+session-analytics-refresh)
          (let ((until (+ (float-time) 20)))
            (while (and (not +session-analytics--data) (< (float-time) until)) (accept-process-output nil 0.05)))
          (let* ((data +session-analytics--data) (prompts (plist-get data :prompts))
                 (first (car prompts)) (suggestions (plist-get data :suggestions))
                 (has (lambda (id) (seq-find (lambda (s) (string-prefix-p id (plist-get s :id))) suggestions))))
            (should (equal (plist-get data :title) "Blue button"))
            ;; Only what the user wrote, and not what was attached to it.
            (should (= (length prompts) 3))
            (should (equal (plist-get first :text) "[secret.txt] Please make the red button in the toolbar blue"))
            (should (= (plist-get first :ncalls) 2))
            (should (equal (plist-get first :errors) '(("Edit" "Exit code 1\nboom"))))
            (should (equal (plist-get first :files) '(("/a/b.el" . 1))))
            (should (= (plist-get first :before-edit) 1))
            (should (equal (plist-get first :last) "It is blue."))
            ;; An answer in two lines counts once.
            (should (= (plist-get first :out) 300))
            (should (plist-get (nth 2 prompts) :interrupted))
            (should (= (plist-get (nth 1 prompts) :compactions) 1))
            ;; The suggestions quote the user's own words.
            (should (string-search "still not blue" (string-join (plist-get (funcall has "corrections") :why) " ")))
            (should (string-search "sticky desktop notification" (plist-get (funcall has "again") :title)))
            (should (funcall has "interrupted"))
            (should (string-search "still not blue" (+session-analytics--digest)))
            (dolist (part '("Figures" "Suggestions" "Your prompts" "Tools" "Blue button"))
              (should (string-search part (buffer-string))))
            ;; RET on a prompt shows it whole.
            (goto-char (point-min))
            (search-forward "Your prompts")
            (forward-line 2)
            (save-window-excursion (+analytics-suggest/open))
            (with-current-buffer "*session prompt*"
              (should (string-search "I start." (buffer-string)))
              (should (string-search "Exit code 1" (buffer-string)))
              (kill-buffer))
            (load (expand-file-name "+analytics-export" test-lisp-dir) nil t)
            (should (= (length (nth 2 (assoc "prompts" (+analytics-export-session-tables)))) 3))))
      (delete-file file))))

;;;; +perf-analytics: how Emacs itself is doing

(ert-deftest perf-analytics/freezes-are-read-from-the-recorders-files ()
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (let ((dir (make-temp-file "test-freezes" t)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "freeze-20261223-181045.txt" dir)
            (insert "Frozen for 26 s, recovered 2026-12-23 18:10:45\n"
                    "Emacs computed 25.7 s of it (0.5 s collecting garbage): x\n"
                    "Your code in it: +foo (67%), +bar (12%)\n"))
          (with-temp-file (expand-file-name "freeze-20261224-090000.txt" dir)
            (insert "Frozen for 4 s, recovered 2026-12-24 09:00:00\nEmacs computed 1 s of it\n"))
          ;; Not a report: left alone.
          (with-temp-file (expand-file-name "freeze-20261224-090000.prof" dir) (insert "x"))
          (with-temp-file (expand-file-name "freeze-20261224-100000.txt" dir) (insert "torn"))
          (let ((freezes (+perf-analytics-freezes dir)))
            (should (equal (mapcar #'cadr freezes) '(4 26)))   ; newest first
            (should (null (nth 2 (car freezes))))
            (should (equal (nth 2 (cadr freezes)) "+foo (67%), +bar (12%)"))
            (should (string-suffix-p "freeze-20261223-181045.txt" (nth 3 (cadr freezes))))))
      (delete-directory dir t))))

(ert-deftest perf-analytics/suggestions-most-worth-it-first ()
  "What costs more stands higher; what is in order is not mentioned."
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (let* ((now (current-time))
         (quiet (list :uptime 7200.0 :gc-count 10 :gc-seconds 1.0 :freezes nil :slow nil
                      :buffers '(:count 10 :bytes 1000 :largest (("a" . 1000)) :http 0)
                      :memory '(:rss 500000 :swapped 0) :compiled '(5 0 0)
                      :timers '(("foo" . 2)) :processes 1
                      :notes '((1.0 1 1 1 1 1 1 1.0))))
         (busy (list :uptime 7200.0 :gc-count 4000 :gc-seconds 400.0
                     :freezes (list (list now 30 "+foo (80%)" "/tmp/freeze-a.txt")
                                    (list (time-subtract now 3600) 5 nil "/tmp/freeze-b.txt")
                                    ;; Older than a week: not this week's trouble.
                                    (list (time-subtract now (* 20 86400)) 900 nil "/tmp/freeze-c.txt"))
                     :slow '((+slow-one 12 6.0 2.1 (+culprit)) (+fast-one 1 0.3 0.3 nil))
                     :buffers '(:count 900 :bytes 9000000
                                :largest (("*transcript*" . 8000000) ("small" . 10)) :http 40)
                     :memory '(:rss 3000000 :swapped 2097152 :swap-total 8388608 :swap-free 4194304)
                     :compiled '(100 3 2)
                     :timers '(("+leaky-timer" . 30) ("other" . 1)) :processes 9 :notes nil
                     :frequent-timers '(("+busy" 0.1 nil) ("+when-idle" 0.2 t) ("+calm" 2 nil))
                     :process-list '(("agent" 600000 "claude") ("socket" nil nil))))
         (suggestions (+perf-analytics-suggestions busy))
         (ids (mapcar (lambda (s) (plist-get s :id)) suggestions))
         (impacts (mapcar (lambda (s) (plist-get s :impact)) suggestions)))
    (should (null (+perf-analytics-suggestions quiet)))
    (should (equal impacts (sort (copy-sequence impacts) #'>)))
    (dolist (id '("freezes" "slow:+slow-one" "gc" "buffer:*transcript*" "http"
                  "timers:+leaky-timer" "swapped" "compile" "watch" "frequent-timers"
                  "processes"))
      (should (member id ids)))
    ;; Of the timers only the one that fires on its own counts as frequent.
    (should (string-prefix-p "1 timer fires"
                             (plist-get (seq-find (lambda (s) (equal (plist-get s :id) "frequent-timers"))
                                                  suggestions)
                                        :title)))
    (should-not (member "slow:+fast-one" ids))
    (should-not (member "buffer:small" ids))
    (let ((freezes (seq-find (lambda (s) (equal (plist-get s :id) "freezes")) suggestions)))
      ;; Two of this week, 35 s; RET opens the report of the longest.
      (should (string-search "2 freezes in the last 7 days, 35 s" (plist-get freezes :title)))
      (should (equal (plist-get freezes :file) "/tmp/freeze-a.txt")))
    (should (eq (plist-get (seq-find (lambda (s) (equal (plist-get s :id) "http")) suggestions)
                           :command)
                '+http-leftovers/sweep))))

(ert-deftest perf-analytics/steady-growth-is-told-from-a-wobble ()
  "Watching: memory that climbs all the way is suggested as a leak, memory
that only goes up and down is not, and too few notes say nothing."
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (cl-flet ((notes (rss-of)
              ;; Two hours, a note a minute, newest first.
              (let (out)
                (dotimes (i 120)
                  (push (list (* 60.0 i) (funcall rss-of i) 100 1000 20 3 i (* 0.1 i)) out))
                out))
            (data (notes)
              (list :uptime 7200.0 :gc-count 1 :gc-seconds 0.1 :freezes nil :slow nil
                    :buffers '(:count 1 :bytes 1 :largest nil :http 0)
                    :memory '(:rss 1 :swapped 0) :compiled '(0 0 0) :timers nil :processes 0
                    :notes notes)))
    (let* ((leak (notes (lambda (i) (+ 1000000 (* i 2048)))))      ; 120 MB an hour
           (wobble (notes (lambda (i) (+ 1000000 (* 50000 (% i 7))))))
           (growth (+perf-analytics-growth leak 1)))
      (should (< (abs (- (/ (car growth) 1024.0) 120)) 3))
      (should (= (nth 4 growth) 1.0))
      (should (equal (mapcar (lambda (s) (plist-get s :id))
                             (+perf-analytics-suggestions (data leak)))
                     '("grows:rss")))
      (should (null (+perf-analytics-suggestions (data wobble))))
      (should (null (+perf-analytics-growth (seq-take leak 5) 1))))))

(ert-deftest perf-analytics/a-note-is-taken-and-old-ones-go ()
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (let ((+perf-analytics--notes nil)
        (+perf-analytics-watch-keep 3))
    (dotimes (_ 5) (+perf-analytics--note))
    (should (= (length +perf-analytics--notes) 3))
    (pcase-let ((`(,time ,rss ,buffers ,bytes ,timers ,processes ,gcs ,gc-seconds)
                 (car +perf-analytics--notes)))
      (should (floatp time))
      (should (and (integerp rss) (integerp bytes) (integerp timers) (integerp processes)))
      (should (>= buffers 1))
      (should (= gcs gcs-done))
      (should (numberp gc-seconds)))))

(ert-deftest perf-analytics/the-page-renders-and-a-dismissed-suggestion-stays-away ()
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (let* ((+perf-analytics-dismissed-file (make-temp-file "test-perf-sug" nil ".eld"))
         (+perf-freeze-dir (make-temp-file "test-freezes" t))
         (+perf-analytics--notes nil)
         (now (current-time))
         (data (list :uptime 7200.0 :gc-count 4000 :gc-seconds 400.0
                     :freezes (list (list now 30 "+foo (80%)" "/tmp/freeze-a.txt"))
                     :slow '((+slow-one 12 6.0 2.1 (+culprit)))
                     :buffers '(:count 9 :bytes 9000000 :largest (("*transcript*" . 8000000)) :http 0)
                     :memory '(:rss 3000000 :swapped 0 :total 16000000 :free 8000000
                               :swap-total 8388608 :swap-free 8388608)
                     :compiled '(100 3 0) :timers '(("foo" . 2)) :processes 9 :roam-pending 0
                     :gc-threshold 16777216
                     :notes '((120.0 2000 11 1000 5 1 3 0.3) (60.0 1500 10 1000 5 1 2 0.2)
                             (0.0 1000 10 1000 5 1 1 0.1)))))
    (unwind-protect
        (cl-letf (((symbol-function '+perf-analytics-data) (lambda () data)))
          (with-temp-buffer
            (+perf-analytics-mode)
            (+perf-analytics--render)
            (let ((text (buffer-substring-no-properties (point-min) (point-max))))
              (dolist (part '("Figures" "Suggestions" "Watching" "3 notes over 2 min"
                              "Freezes (30 days)" "Slow commands (7 days)" "+slow-one"
                              "Largest buffers" "*transcript*" "Timers" "Memory"
                              "Compiled in memory: 100 functions"))
                (should (string-search part text))))
            ;; The suggestions in order of worth; n goes to the first.
            (goto-char (point-min))
            (+perf-analytics/next-suggestion)
            (let ((first (plist-get (+perf-analytics--suggestion-at-point) :id)))
              (should (equal first "gc"))
              (+perf-analytics/dismiss)
              (should (equal (+perf-analytics--dismissed) '("gc")))
              (should (string-search "1 dismissed are not shown" (buffer-string)))
              (goto-char (point-min))
              (+perf-analytics/next-suggestion)
              (should-not (equal (plist-get (+perf-analytics--suggestion-at-point) :id) "gc"))
              (+perf-analytics/undismiss)
              (should-not (string-search "dismissed are not shown" (buffer-string))))
            ;; A line of a freeze carries its report.
            (goto-char (point-min))
            (search-forward "The latest")
            (forward-line 1)
            (should (equal (get-text-property (point) '+perf-analytics-file) "/tmp/freeze-a.txt"))))
      (delete-file +perf-analytics-dismissed-file)
      (delete-directory +perf-freeze-dir t))))

(ert-deftest perf-analytics/sparkline-and-export ()
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (load (expand-file-name "+analytics-export" test-lisp-dir) nil t)
  (should (equal (+perf-analytics--sparkline '(0 1 2 3 4 5 6 7) 8) "▁▂▃▄▅▆▇█"))
  (should (= (length (+perf-analytics--sparkline (number-sequence 1 500) 48)) 48))
  (should (equal (+perf-analytics--sparkline '(5 5 5) 48) "▁▁▁"))
  ;; Evidence longer than the page is wide is broken between words.
  (let ((lines (+perf-analytics--wrap (mapconcat #'identity (make-list 40 "word") " ") 30)))
    (should (> (length lines) 1))
    (should (seq-every-p (lambda (line) (<= (length line) 30)) lines)))
  (cl-letf (((symbol-function '+perf-analytics-data)
             (lambda ()
               (list :uptime 7200.0 :gc-count 1 :gc-seconds 0.1
                     :freezes (list (list (date-to-time "2026-12-23 18:10:45") 26 "+foo (67%)" "/x"))
                     :slow '((+slow-one 12 6.0 2.1 (+culprit)))
                     :buffers '(:count 1 :bytes 1 :largest ((" *hidden*" . 10)) :http 0)
                     :memory '(:rss 1 :swapped 0) :compiled '(0 0 0)
                     :timers '(("foo" . 2)) :processes 0
                     :process-list '(("agent" 2048 "claude") ("socket" nil nil))
                     :notes '((60.0 1500 10 1000 5 1 2 0.25))))))
    (let ((tables (+analytics-export-perf-tables)))
      (should (equal (mapcar #'car tables)
                     '("suggestions" "freezes" "slow_commands" "largest_buffers" "timers"
                       "processes" "watched")))
      (dolist (table tables)                 ; every row as wide as its header
        (dolist (row (nth 2 table))
          (should (= (length row) (length (nth 1 table))))))
      (should (equal (car (nth 2 (assoc "freezes" tables))) '("2026-12-23 18:10:45" 26 "+foo (67%)")))
      (should (equal (car (nth 2 (assoc "largest_buffers" tables))) '("*hidden*" 10))))))

(ert-deftest perf-analytics/frequent-timers-and-processes ()
  "A timer that repeats quickly is found, one that runs once or slowly is
not; a subprocess is listed with the memory it holds."
  (load (expand-file-name "+perf-analytics" test-lisp-dir) nil t)
  (let* ((fast (run-with-timer 100 0.2 #'ignore))
         (slow (run-with-timer 100 60 #'ignore))
         (once (run-with-timer 100 nil #'ignore))
         (idle (run-with-idle-timer 0.3 t #'test-perf-analytics-idle))
         (process (make-process :name "test-perf-analytics" :command '("sleep" "5") :noquery t)))
    (unwind-protect
        (let ((frequent (+perf-analytics--frequent-timers))
              (row (assoc "test-perf-analytics" (+perf-analytics--processes))))
          (should (member '("ignore" 0.2 nil) frequent))
          (should-not (seq-find (lambda (timer) (equal (nth 1 timer) 60)) frequent))
          (pcase-let ((`(,_ ,after ,when-idle) (assoc "test-perf-analytics-idle" frequent)))
            (should (< (abs (- after 0.3)) 0.001))
            (should when-idle))
          (should (integerp (nth 1 row)))
          (should (equal (nth 2 row) "sleep")))
      (mapc #'cancel-timer (list fast slow once idle))
      (delete-process process))))

(ert-deftest diagnostics/the-mouse-is-polled-only-while-emacs-has-the-focus ()
  "The 0.2 s timer stops when another program has the focus, comes back
with it, and is gone with the mode."
  (load (expand-file-name "+diagnostics" test-lisp-dir) nil t)
  (let ((+diagnostics-focus-mode nil) (+diagnostics--mouse-timer nil) (focused t)
        (after-focus-change-function after-focus-change-function)
        (post-command-hook nil))
    (cl-letf (((symbol-function '+diagnostics--emacs-focused-p) (lambda () focused)))
      (unwind-protect
          (progn
            (+diagnostics-focus-mode 1)
            (should (timerp +diagnostics--mouse-timer))
            (should (memq +diagnostics--mouse-timer timer-list))
            (let ((first +diagnostics--mouse-timer))
              ;; Focus stays: the same timer, not a second one.
              (funcall after-focus-change-function)
              (should (eq +diagnostics--mouse-timer first))
              (setq focused nil)
              (funcall after-focus-change-function)
              (should-not +diagnostics--mouse-timer)
              (should-not (memq first timer-list)))
            (setq focused t)
            (funcall after-focus-change-function)
            (should (memq +diagnostics--mouse-timer timer-list))
            (let ((last +diagnostics--mouse-timer))
              (+diagnostics-focus-mode -1)
              (should-not +diagnostics--mouse-timer)
              (should-not (memq last timer-list))
              ;; Off: the focus coming back starts nothing.
              (funcall after-focus-change-function)
              (should-not +diagnostics--mouse-timer)))
        (when (timerp +diagnostics--mouse-timer) (cancel-timer +diagnostics--mouse-timer))))))

(ert-deftest usage-flows/chains-inside-longer-ones-are-dropped-in-one-pass ()
  "A chain that lies in a longer one seen as often is dropped, one seen
more often than the longer one stays; and two thousand chains take no
seconds (comparing each with each did)."
  (load (expand-file-name "+usage-flows" test-lisp-dir) nil t)
  (cl-flet ((flow (&rest commands)
              (let ((time 0.0))
                (mapcar (lambda (command) (list (cl-incf time) (+ time 0.5) command 1)) commands))))
    ;; a b c d five times; b c d three times more on its own.
    (let* ((flows (append (make-list 5 (flow 'cmd-a 'cmd-b 'cmd-c 'cmd-d))
                          (make-list 3 (flow 'cmd-b 'cmd-c 'cmd-d))))
           (chains (+usage-flows-chains flows)))
      (should (equal (mapcar (lambda (c) (list (car c) (nth 1 c))) chains)
                     ;; By times × length: 8 × 3 before 5 × 4.
                     '(((cmd-b cmd-c cmd-d) 8) ((cmd-a cmd-b cmd-c cmd-d) 5))))
      ;; a b c lies in a b c d, as often: not listed.
      (should-not (assoc '(cmd-a cmd-b cmd-c) chains)))
    ;; Many different chains, each often enough to count.
    (let* ((flows (cl-loop for i below 700
                           append (make-list 4 (flow (intern (format "cmd-%d" i))
                                                     (intern (format "cmd-%d" (1+ i)))
                                                     (intern (format "cmd-%d" (+ 2 i)))
                                                     (intern (format "cmd-%d" (+ 3 i)))
                                                     (intern (format "cmd-%d" (+ 4 i)))))))
           (start (float-time))
           (chains (+usage-flows-chains flows)))
      (should (> (length chains) 600))
      ;; Interpreted here; each with each took about 20 times as long.
      (should (< (- (float-time) start) 2.0)))))

(ert-deftest usage-analytics/days-and-typing-are-worked-out-once ()
  "The day of an event comes out the same as asking for each event, also
across midnight and a month's end; what types is remembered on the symbol."
  (load (expand-file-name "+usage-analytics" test-lisp-dir) nil t)
  (let* ((times (mapcar (lambda (s) (float-time (date-to-time s)))
                        '("2026-11-30 23:59:58" "2026-11-30 23:59:59" "2026-12-01 00:00:00"
                          "2026-12-01 12:00:00" "2026-12-03 08:00:00")))
         (active (mapcar (lambda (time) (cons (list time (+ time 1) 'some-command 2) 3600)) times))
         (days (+usage-analytics-days active)))
    (should (equal (mapcar #'car days) '("2026-11-30" "2026-12-01" "2026-12-02" "2026-12-03")))
    (should (equal (mapcar (lambda (d) (round (nth 1 d))) days) '(2 2 0 1)))
    (should (equal (mapcar (lambda (d) (nth 2 d)) days) '(4 4 0 2))))
  (should (+usage-analytics-typing-p 'self-insert-command))
  (should (+usage-analytics-typing-p 'org-self-insert-command))
  (should-not (+usage-analytics-typing-p 'find-file))
  (should-not (+usage-analytics-typing-p nil))
  (should-not (+usage-analytics-typing-p "self-insert"))
  (should (eq (get 'find-file '+usage-analytics-typing) 'no))
  ;; Asked twice about the same list of events: worked out once.
  (let ((calls 0) (events (list (list 1.0 2.0 'find-file 1 "M-x"))))
    (cl-letf* ((real (symbol-function '+usage-analytics--keys-to-learn))
               ((symbol-function '+usage-analytics--keys-to-learn)
                (lambda (events) (cl-incf calls) (funcall real events))))
      (should (equal (+usage-analytics-keys-to-learn events) (+usage-analytics-keys-to-learn events)))
      (should (= calls 1))
      (+usage-analytics-keys-to-learn (copy-sequence events))
      (should (= calls 2)))))

(ert-deftest prompt-analytics-agents/prices-and-transcripts-are-looked-up-once ()
  "A model's price is remembered until the price table changes, also that
a model has none; a transcript is read again only when it has changed."
  (load (expand-file-name "+prompt-analytics-agents" test-lisp-dir) nil t)
  (let ((+prompt-analytics-agents--price-memo nil))
    (should (equal (+prompt-analytics-agents-prices-for "claude-opus-5-5") '(4.0 20.0 0.20)))
    (should-not (+prompt-analytics-agents-prices-for "gpt-9"))
    (should-not (+prompt-analytics-agents-prices-for "gpt-9"))
    (should (equal (+prompt-analytics-agents-prices-for "claude-opus-5-5") '(4.0 20.0 0.20)))
    (let ((+prompt-analytics-agents-prices '(("gpt" 1.0 2.0 0.1))))
      (should (equal (+prompt-analytics-agents-prices-for "gpt-9") '(1.0 2.0 0.1)))
      (should-not (+prompt-analytics-agents-prices-for "claude-opus-5-5"))))
  (let ((file (make-temp-file "transcript" nil ".md"))
        (+prompt-analytics-agents--prompt-times (make-hash-table :test #'equal))
        (reads 0))
    (unwind-protect
        (cl-letf* ((real (symbol-function 'insert-file-contents))
                   ((symbol-function 'insert-file-contents)
                    (lambda (&rest args) (cl-incf reads) (apply real args))))
          (with-temp-file file
            (insert "## User (2026-12-01 10:00:00)\nfirst\n\n## User (2026-12-20 10:00:00)\nsecond\n"))
          (setq reads 0)
          (should (= (length (+prompt-analytics-agents-prompt-times (list file))) 2))
          (should (= (length (+prompt-analytics-agents-prompt-times
                              (list file) (date-to-time "2026-12-10 00:00:00")))
                     1))
          (should (= reads 1))
          ;; It grew: read again.
          (with-temp-file file
            (insert "## User (2026-12-01 10:00:00)\nfirst\n\n## User (2026-12-20 10:00:00)\nsecond\n"
                    "\n## User (2026-12-24 10:00:00)\nthird\n"))
          (setq reads 0)
          (should (= (length (+prompt-analytics-agents-prompt-times (list file))) 3))
          (should (= reads 1)))
      (delete-file file))))

(ert-deftest org-lint/a-conversation-with-a-model-is-not-linted ()
  "Your own Org buffer is linted as you write; one that holds a
conversation (a minor mode of `+org-lint-not-in-modes' is on) is not, and
neither is one that is too large."
  (load (expand-file-name "+org-lint" test-lisp-dir) nil t)
  (defvar test-org-lint-conversation-mode nil)
  (with-temp-buffer
    (insert "** a prompt\n\nan answer\n")
    (let ((+org-lint-not-in-modes '(test-org-lint-conversation-mode a-mode-that-is-not-there))
          (+org-lint-max-size 1000))
      (should (+org-lint-wanted-p))
      (setq-local test-org-lint-conversation-mode t)
      (should-not (+org-lint-wanted-p))
      (setq-local test-org-lint-conversation-mode nil)
      (should (+org-lint-wanted-p))
      (insert (make-string 1000 ?x))
      (should-not (+org-lint-wanted-p))))
  (should (memq 'familiar-ask-mode (default-value '+org-lint-not-in-modes))))

;;;; +agent-replay ───────────────────────────────────────────────────────────

(defun test-replay--note (kind &rest fields)
  "A notification that updates KIND, with FIELDS (an alist) in it."
  `((method . "session/update")
    (params . ((update . ((sessionUpdate . ,kind) ,@fields))))))

(defun test-replay--text (kind text &optional id)
  "A chunk of KIND with TEXT, of the message ID."
  (test-replay--note kind (cons 'messageId id) `(content . ((type . "text") (text . ,text)))))

(defun test-replay--call (id) "The tool call ID." (test-replay--note "tool_call" (cons 'toolCallId id)))
(defun test-replay--done (id) "The end of the tool call ID."
       (test-replay--note "tool_call_update" (cons 'toolCallId id)))

(ert-deftest test-agent-replay/cuts-where-a-part-stands-alone ()
  ;; inbox 2026-12-25: replaying the full transcript might freeze Emacs.
  (load (expand-file-name "+agent-replay" test-lisp-dir) nil t)
  (let* ((q1 (test-replay--text "user_message_chunk" "q1"))
         (a1 (test-replay--text "agent_message_chunk" "a" "m1"))
         (a2 (test-replay--text "agent_message_chunk" "b" "m1"))
         (b1 (test-replay--text "agent_message_chunk" "c" "m2"))
         (t1 (test-replay--call "t1")) (d1 (test-replay--done "t1"))
         (q2 (test-replay--text "user_message_chunk" "q2")))
    ;; Not between a prompt and its answer, not inside one message.
    (should (equal (+agent-replay--cuts (list q1 a1 a2 t1 d1 b1 q2 t1))
                   (list (list q1 a1 a2 t1 d1) (list b1) (list q2 t1))))
    ;; An update long after its call goes back to the call's part.
    (should (equal (+agent-replay--home-updates (list q1 t1 b1 q2 d1))
                   (list q1 t1 d1 b1 q2)))
    ;; An update of an unknown call stays where it is.
    (should (equal (+agent-replay--home-updates (list q1 b1 d1)) (list q1 b1 d1)))
    (should-not (+agent-replay--cuts nil))
    ;; At least one piece, however large; the order is the session's.
    (should (equal (+agent-replay--take (list (list q2) (list b1) (list q1 a1)) 1)
                   (cons (list q2) (list (list b1) (list q1 a1)))))
    (should (equal (+agent-replay--take (list (list q2) (list q1 a1)) 1000000)
                   (cons (list q1 a1 q2) nil)))))

(ert-deftest test-agent-replay/keeps-the-newest-and-the-last-state ()
  (load (expand-file-name "+agent-replay" test-lisp-dir) nil t)
  (defvar agent-shell-session-restore-verbosity)
  (with-temp-buffer
    (let* ((agent-shell-session-restore-verbosity 'full)
           (+agent-replay-first-size 100)
           (u1 (test-replay--note "usage_update" '(used . 1)))
           (u2 (test-replay--note "usage_update" '(used . 2)))
           (old (list (test-replay--text "user_message_chunk" (make-string 300 ?x)) u1
                      (test-replay--text "agent_message_chunk" "old answer" "m1")))
           (new (list (test-replay--text "user_message_chunk" (make-string 120 ?y)) u2
                      (test-replay--text "agent_message_chunk" "new answer" "m2")))
           (kept (+agent-replay--trim-a (list old new))))
      (should (equal kept (list (list u2) (delq u2 (copy-sequence new)))))
      (should (equal (apply #'append +agent-replay--older) (delq u1 (copy-sequence old))))
      (should (string-match-p "1 prompt, 0 tool calls" (+agent-replay--label)))
      ;; A short session is drawn whole, as are the other verbosities.
      (let ((+agent-replay-first-size 100000))
        (should (equal (+agent-replay--trim-a (list old new)) (list old new)))
        (should-not +agent-replay--older))
      (let ((agent-shell-session-restore-verbosity 'last))
        (should (equal (+agent-replay--trim-a (list old new)) (list old new)))))))

(ert-deftest test-agent/a-working-agent-is-not-killed-unasked ()
  (test-agent--load)
  (with-temp-buffer
    (let ((busy t) (answer nil) (asked 0))
      (cl-letf (((symbol-function 'shell-maker-busy) (lambda () busy))
                ((symbol-function 'yes-or-no-p) (lambda (_) (setq asked (1+ asked)) answer)))
        (should (+agent-confirm-kill-p)) ; another mode: not our business
        (setq major-mode 'agent-shell-mode)
        (should-not (+agent-confirm-kill-p))
        (setq answer t)
        (should (+agent-confirm-kill-p))
        (setq busy nil answer nil)
        (should (+agent-confirm-kill-p))
        (should (= asked 2))
        (should (+agent-not-in-layout-p (current-buffer)))
        (setq major-mode 'fundamental-mode)
        (should-not (+agent-not-in-layout-p (current-buffer)))))))

;; Special here too where agent-shell is not installed (CI).
(defvar agent-shell--state)
(ert-deftest test-agent-replay/an-older-part-goes-above ()
  (load (expand-file-name "+agent-replay" test-lisp-dir) nil t)
  (with-temp-buffer
    (let ((agent-shell--state (list (cons :active-requests nil) (cons :last-entry-type "tool_call")
                                    (cons :last-agent-message-id "live") (cons :chunked-group-count 7)
                                    (cons :activity-group-count 5) (cons :expanded-activity-group 'live)
                                    (cons :last-activity-time 1)))
          (counts nil))
      (setq-local agent-shell--state agent-shell--state)
      (insert "head\n")
      (setq +agent-replay--older
            (list (list (test-replay--text "agent_message_chunk" "two"))
                  (list (test-replay--text "user_message_chunk" "one"))))
      (+agent-replay--mark-top)
      (goto-char (point-max))
      (insert "\n\nnewest")
      (cl-letf (((symbol-function 'agent-shell--on-notification)
                 (lambda (&rest args)
                   (push (map-elt agent-shell--state :chunked-group-count) counts)
                   (map-put! agent-shell--state :last-entry-type "x")
                   (goto-char (point-max))
                   (insert "\n\n" (map-nested-elt (plist-get args :acp-notification)
                                                  '(params update content text)))))
                ((symbol-function 'agent-shell--flush-stream-render) #'ignore)
                ((symbol-function 'agent-shell--collapse-expanded-activity-group) #'ignore)
                ((symbol-function 'agent-shell--emit-event) #'error)
                ((symbol-function 'agent-shell--cancel-idle-timer) #'error)
                ((symbol-function 'agent-shell-viewport--buffer) #'error)
                ((symbol-function 'agent-shell--render-deferred-markup) #'ignore))
        (goto-char (- (point-max) 3))
        (+agent-replay-more 1)
        (should (looking-at-p "est"))
        (should (equal (buffer-string) "head\n\n\n\ntwo\n\nnewest"))
        (should +agent-replay--line)
        (+agent-replay-more 1)
        (should (looking-at-p "est"))
        (should (equal (buffer-string) "head\n\n\none\n\ntwo\n\nnewest"))
        (should-not +agent-replay--line)
        (should-error (+agent-replay-more) :type 'user-error))
      ;; Numbers no live block has, and the live end as it was.
      (should (equal counts '(2000000 1000000)))
      (should (equal (mapcar (lambda (k) (map-elt agent-shell--state k))
                             '(:last-entry-type :last-agent-message-id :chunked-group-count
                               :activity-group-count :expanded-activity-group :active-requests))
                     '("tool_call" "live" 7 5 live nil))))))

(ert-deftest test-agent-replay/a-block-never-drawn-is-not-looked-for ()
  (load (expand-file-name "+agent-replay" test-lisp-dir) nil t)
  (with-temp-buffer
    (let ((model '((:namespace-id . 1) (:block-id . "a"))))
      ;; A buffer not watched from the start: always search.
      (should (equal (+agent-replay--update-a (list model :append t)) (list model :append t)))
      (should (+agent-replay--wanted-p :namespace-id 1 :block-id "a"))
      (+agent-replay--known-buffer-h)
      (should (plist-get (cdr (+agent-replay--update-a (list model :append t))) :create-new))
      (should-not (+agent-replay--wanted-p :namespace-id 1 :block-id "a"))
      (should-not (+agent-replay--header-wanted-p "1-a"))
      (+agent-replay--note-fragment-a model "1-a")
      (should-not (plist-get (cdr (+agent-replay--update-a (list model :append t))) :create-new))
      (should (+agent-replay--wanted-p :namespace-id 1 :block-id "a"))
      (+agent-replay--note-text-a :namespace-id 1 :block-id "b")
      (should (+agent-replay--wanted-p :namespace-id 1 :block-id "b")))
    ;; What is in the buffer already is known too.
    (insert "x" (propertize "y" 'agent-shell-ui-state '((:qualified-id . "9-z"))) "x")
    (+agent-replay--known-buffer-h)
    (should (+agent-replay--wanted-p :namespace-id 9 :block-id "z"))
    (should-not (+agent-replay--wanted-p :namespace-id 9 :block-id "y"))))

;;;; +datapass-traffic ─────────────────────────────────────────────────────

(ert-deftest test-datapass-traffic/counts-only-the-network-that-costs ()
  ;; inbox 2026-12-25: datapass analytics only measures on the phone's WiFi.
  (load (expand-file-name "+desktop" test-lisp-dir) nil t)
  (let* ((dir (make-temp-file "traffic" t))
         (+datapass-traffic-file (expand-file-name "t.eld" dir))
         (+datapass-networks '("Phone"))
         (+datapass-traffic--hours nil) (+datapass-traffic--last nil)
         (+datapass-traffic-since nil)
         (network "Phone") (bytes '(1000 . 100)) (boot "a"))
    (unwind-protect
        (cl-letf (((symbol-function '+datapass-network) (lambda () network))
                  ((symbol-function '+datapass--net-bytes) (lambda () bytes))
                  ((symbol-function '+datapass-traffic--boot) (lambda () boot)))
          (cl-flet ((sample (net rx tx) (setq network net bytes (cons rx tx))
                      (+datapass-traffic-sample) (+datapass-traffic-total)))
            ;; Nothing known of before: only from now on.
            (setq +datapass-traffic--last (list "a" "Phone" 1000 100))
            (should (equal (sample "Phone" 1500 200) '(500 . 100)))
            ;; What came until the change still was the phone's...
            (should (equal (sample "Home" 1600 200) '(600 . 100)))
            ;; ...what came at home is nobody's, up to the change back.
            (should (equal (sample "Home" 9000 900) '(600 . 100)))
            (should (equal (sample "Phone" 9100 900) '(600 . 100)))
            (should (equal (sample "Phone" 9110 900) '(610 . 100)))
            ;; NetworkManager silent: not counted from there on.
            (sample 'unknown 9120 900)
            (should (equal (sample 'unknown 9999 999) '(620 . 100)))
            ;; Another boot, counters from 0: of the network in use now.
            (setq boot "b")
            (should (equal (sample "Phone" 50 5) '(670 . 105)))
            (setq boot "c")
            (should (equal (sample "Home" 70 5) '(670 . 105))))
          ;; It is on disk, and read back the same.
          (setq +datapass-traffic--hours nil)
          (should (equal (+datapass-traffic-total) '(670 . 105)))
          (should (equal (+datapass-traffic-days 0)
                         (list (list (format-time-string "%F") 670 105))))
          (should (string-search "now on Home, not counted" (+datapass-traffic-note))))
      (delete-directory dir t))))

(ert-deftest test-datapass/forecast-of-the-current-plan ()
  ;; The readings came oldest first though said to be newest first, and the
  ;; forecast ran over a change of the plan.
  (load (expand-file-name "+desktop" test-lisp-dir) nil t)
  (let ((+datapass-history-file (make-temp-file "readings")))
    (unwind-protect
        (progn
          (with-temp-file +datapass-history-file
            (pcase-dolist (`(,time ,left ,until) '(("2026-12-01T10:00:00" 80.0 "17. December 2026")
                                                  ("2026-12-10T10:00:00" 1.0 "17. December 2026")
                                                  ("2026-12-20T10:00:00" 20.0 "17. January 2027")
                                                  ("2026-12-22T10:00:00" 16.0 "17. January 2027")))
              (prin1 `(,time (remaining_gb . ,left) (valid_until . ,until)) (current-buffer))
              (insert "\n")))
          (let ((history (+datapass--history)))
            (should (equal (caar history) "2026-12-22T10:00:00"))
            (should (equal (+datapass--forecast history)
                           '(:rate 2.0 :left 16.0 :days 8.0 :over 2.0 :readings 2)))
            (should-not (+datapass--forecast (last history)))
            (should-not (+datapass--forecast nil))))
      (delete-file +datapass-history-file))))

(ert-deftest test-completion/a-dead-mount-does-not-end-the-completion ()
  ;; inbox 2026-12-25: ~/.gvfs/, "Transport endpoint is not connected".
  (load (expand-file-name "+completion" test-lisp-dir) nil t)
  (let ((+completion--mtimes nil) (real (symbol-function 'file-attributes)))
    (cl-letf (((symbol-function '+completion--file-dir) (lambda () temporary-file-directory))
              ((symbol-function 'file-attributes)
               (lambda (file &rest args)
                 (if (string-search ".gvfs" file)
                     (signal 'file-error (list "Getting attributes" "Transport endpoint is not connected" file))
                   (if (string-search "sub" file)
                       '(t 1 0 0 (0 0) (26000 0) (26000 0) 0 "drwx" t 1 1)
                     (apply real file args))))))
      (should (equal (+completion-sort-files-newest '(".gvfs/" "sub/")) '("sub/" ".gvfs/"))))))

(ert-deftest test-usage/ask-reads-a-question-first ()
  ;; inbox 2026-12-25: `a' on the usage page sent a question of its own.
  (load (expand-file-name "+analytics-ask" test-lisp-dir) nil t)
  (load (expand-file-name "+usage" test-lisp-dir) nil t)
  (let ((typed "why so many M-x?") asked)
    (cl-letf (((symbol-function '+analytics-ask-read) (lambda (&rest _) typed))
              ((symbol-function '+usage-evidence) (lambda () "figures"))
              ((symbol-function '+analytics-ask)
               (lambda (&rest args) (push (plist-get args :question) asked))))
      (+usage/ask)
      (should (equal asked '("why so many M-x?")))
      (setq typed " ")
      (+usage/ask)
      (should (string-prefix-p "Suggest concrete improvements" (car asked))))))

;;; +modeline: every element answers the mouse

(ert-deftest test-modeline/the-chosen-item-gives-its-command ()
  "What `x-popup-menu' returns for an item leads to the item's command."
  (cl-letf (((symbol-function 'x-popup-menu)
             (lambda (_event map) (let (id) (map-keymap (lambda (key item) (when (equal "Bottom" (nth 1 item)) (setq id key))) map)
                                    (list id)))))
    (should (eq 'end-of-buffer
                (+modeline--popup nil "x" '(("Top" beginning-of-buffer) "--" ("Bottom" end-of-buffer)))))))

(defvar doom-modeline--fn-alist nil)
(load (expand-file-name "+modeline" test-lisp-dir) nil t)

(ert-deftest test-modeline/a-segment-is-marked-without-its-blanks ()
  "The text lights up, the blanks around it do not, and the given string stays."
  (let* ((given " main ") (marked (+modeline--mark 'vcs given)))
    (should (equal given (substring-no-properties marked)))
    (should-not (get-text-property 0 '+modeline-element marked))
    (should (eq 'vcs (get-text-property 1 '+modeline-element marked)))
    (should (get-text-property 1 'mouse-face marked))
    (should-not (get-text-property 5 'mouse-face marked))
    (should-not (text-properties-at 1 given))))

(ert-deftest test-modeline/parts-are-told-apart ()
  "Icon and name, the parts of the misc segment, size and place."
  (let ((info (+modeline--mark 'buffer-info " \U000F0F2E notes.org"))
        (misc (+modeline--mark 'misc-info (concat (propertize " 8GB" 'help-echo "Mobile data: 8 GB")
                                                  (propertize " x" 'help-echo "unheard of")))))
    (should (eq 'buffer-state (get-text-property 1 '+modeline-element info)))
    (should (eq 'buffer-name (get-text-property 3 '+modeline-element info)))
    (should (eq 'datapass (get-text-property 1 '+modeline-element misc)))
    (should (eq 'misc-info (get-text-property 5 '+modeline-element misc))))
  (should (eq 'buffer-size (get-text-property 0 '+modeline-element (+modeline--mark 'matches "%I"))))
  (should (eq 'position (plist-get (cddr (car (+modeline--mark 'buffer-position
                                                               '((:propertize (line-number-mode "%l") face bold)))))
                                   '+modeline-element))))

(ert-deftest test-modeline/an-own-click-stays ()
  "An element without a click of ours keeps its own, and gets the menu."
  (let* ((own (make-sparse-keymap)) (_ (define-key own [mode-line mouse-1] #'ignore))
         (map (+modeline--map-for 'major-mode own)))
    (should (eq #'ignore (lookup-key map [mode-line mouse-1])))
    (should (eq #'+modeline-menu (lookup-key map [mode-line down-mouse-3])))
    (should (eq map (+modeline--map-for 'major-mode own)))
    (should (eq #'+modeline-click (lookup-key (+modeline--map-for 'vcs own) [mode-line mouse-1])))))

(ert-deftest test-modeline/help-says-state-and-clicks ()
  "The help names the element once, its state without mouse hints, and clicks."
  (let* ((string (+modeline--mark 'misc-info (propertize "8GB" 'help-echo "Mobile data: 8 GB\nmouse-1: x")))
         (help (substring-no-properties (+modeline--help nil string 0))))
    (should (equal "Mobile data: 8 GB   click: details   right click: menu" help))))

(ert-deftest test-modeline/every-element-has-a-title-and-a-menu ()
  "Each menu can be built, and what does not exist here is left out."
  (maphash (lambda (_name plist)
             (should (stringp (plist-get plist :title)))
             (should (eq (null (plist-get plist :click)) (null (plist-get plist :does))))
             (with-temp-buffer
               (should (keymapp (+modeline--keymap "x" (funcall (plist-get plist :menu)) (lambda (_) (gensym)))))))
           +modeline--elements)
  (should (equal '(keymap "x") (+modeline--keymap "x" '(("Gone" no-such-command-here)) #'identity))))

;;;; strata's analytics: who wrote what, from lengths and places alone

(load (expand-file-name "+analytics" test-lisp-dir) nil t)
(load (expand-file-name "+strata-analytics" test-lisp-dir) nil t)

(defun test-strata-analytics--who ()
  "Invented authors: a table of number and plist."
  (let ((who (make-hash-table)))
    (puthash 1 '(:author user) who)
    (puthash 2 '(:author agent :model "model-a" :from "edit_file") who)
    (puthash 3 '(:author unknown) who)
    (puthash 4 '(:author agent :model "model-b") who)
    who))

(defun test-strata-analytics--names ()
  "Invented documents: a table of number and (NAME . FILE)."
  (let ((names (make-hash-table)))
    (puthash 1 '("one.org" . "/tmp/invented/one.org") names)
    (puthash 2 '("two.org" . "/tmp/invented/two.org") names)
    names))

(defmacro test-strata-analytics--with-record (&rest body)
  "Run BODY with `file', an invented record of two documents."
  (declare (indent 0))
  `(let* ((dir (make-temp-file "test-strata-analytics" t)) (file (expand-file-name "strata.sqlite" dir))
          (now (truncate (* 1000 (float-time)))) (db (sqlite-open file)))
     (unwind-protect
         (progn
           (sqlite-execute db "CREATE TABLE step (doc, seq, time, kind, pos, del, ins, who, hash, ref)")
           (sqlite-execute db "CREATE TABLE who (id, data)")
           (sqlite-execute db "CREATE TABLE doc (id, name, file, mode, time)")
           (sqlite-execute db "CREATE TABLE stat (time, data)")
           (maphash (lambda (id plist) (sqlite-execute db "INSERT INTO who VALUES (?, ?)" (list id (prin1-to-string plist))))
                    (test-strata-analytics--who))
           (sqlite-execute db "INSERT INTO doc VALUES (1, 'one.org', '/tmp/invented/a/one.org', 'org-mode', 0)")
           (sqlite-execute db "INSERT INTO doc VALUES (2, 'two.org', '/tmp/invented/b/two.org', 'org-mode', 0)")
           (pcase-dolist (`(,doc ,seq ,ago ,kind ,pos ,del ,ins ,who)
                          '((1 1 200000 "base" nil nil nil nil)
                            (1 2 190000 "edit" 1 "" "0123456789" 1) ; ten of yours, two days ago
                            (1 3 50 "edit" 1 "012" "abcdef" 2)      ; the agent writes over three of them
                            (1 4 40 "edit" 1 "ab" "" 1)             ; and you over two of its
                            (2 1 30 "edit" 1 "" "xyz" 3)))
             (sqlite-execute db "INSERT INTO step VALUES (?, ?, ?, ?, ?, ?, ?, ?, NULL, NULL)"
                             (list doc seq (- now (* 1000 ago)) kind pos del ins who)))
           (sqlite-execute db "INSERT INTO stat VALUES (?, ?)"
                           (list (- now 1000) "(:own t :worst 0.2 :stores ((sqlite 10 0.5) (files 10 0.1)) edit 4)"))
           (sqlite-close db) (setq db nil)
           ,@body)
       (when db (sqlite-close db))
       (delete-directory dir t))))

(ert-deftest test-strata-analytics/an-edit-says-whose-text-went ()
  "Pieces are cut where an edit falls, and what went is told by owner."
  (let ((pieces (list 'head)))
    (should-not (+strata-analytics-edit pieces 1 0 10 'a))
    (should (equal '((a . 3)) (+strata-analytics-edit pieces 4 3 2 'b)))
    (should (equal '(head (a . 3) (b . 2) (a . 4)) pieces))
    ;; Across pieces, and into what was there before the record.
    (should (equal '((before . 5) (a . 4) (b . 1)) (+strata-analytics-edit pieces 5 10 0 'c)))
    (should (equal '(head (a . 3) (b . 1)) pieces))
    ;; Beyond the end: what lies between was there before.
    (should-not (+strata-analytics-edit pieces 8 0 1 'a))
    (should (equal '(head (a . 3) (b . 1) (before . 3) (a . 1)) pieces))
    ;; An author who writes on at the end of a piece makes it longer.
    (should-not (+strata-analytics-edit pieces 9 0 2 'a))
    (should (equal '(a . 3) (car (last pieces))))))

(ert-deftest test-strata-analytics/what-was-written-is-followed ()
  "Still there, removed by the author, written over by another: counted."
  (let* ((rows '((1 1 1000 "edit" 1 0 10 1)      ; you: ten
                 (1 2 2000 "edit" 1 3 6 2)       ; model-a: over three of yours, six of its own
                 (1 3 3000 "edit" 1 2 0 1)       ; you: two of the agent's away
                 (1 4 4000 "edit" 4 1 0 2)       ; the agent: one of its own away
                 (2 1 5000 "edit" 1 0 4 3)))     ; nobody known, elsewhere
         (data (+strata-analytics-count rows (test-strata-analytics--who) (test-strata-analytics--names) 0))
         (of (lambda (key) (cdr (assoc key (plist-get data :authors))))))
    (should (= 5 (plist-get data :edits)))
    (should (= 20 (plist-get data :written)))
    (should (= 6 (plist-get data :removed)))
    (should (= 2 (plist-get data :count)))
    (should (= 7 (plist-get (funcall of '(user . "you")) :kept)))
    (should (= 3 (plist-get (funcall of '(user . "you")) :reworked)))
    (should (= 3 (plist-get (funcall of '(agent . "model-a")) :kept)))
    (should (= 2 (plist-get (funcall of '(agent . "model-a")) :reworked)))
    (should (= 1 (plist-get (funcall of '(agent . "model-a")) :own)))
    (should (= 4 (plist-get (funcall of '(unknown . "unknown")) :kept)))
    (should (member '((agent . "model-a") (user . "you") 3) (plist-get data :matrix)))
    (should (member '((user . "you") (agent . "model-a") 2) (plist-get data :matrix)))
    (should (equal '("one.org" . "/tmp/invented/one.org") (car (car (plist-get data :documents)))))
    (should (equal '("edit_file" agent 2) (car (plist-get data :commands))))
    ;; Each author's text adds up.
    (pcase-dolist (`(,_ . ,plist) (plist-get data :authors))
      (should (= (plist-get plist :written)
                 (+ (plist-get plist :kept) (plist-get plist :own) (plist-get plist :reworked)))))))

(ert-deftest test-strata-analytics/before-the-range-is-played-not-counted ()
  "An edit before the range puts text there that is nobody's of the range."
  (let* ((rows '((1 1 1000 "edit" 1 0 10 1) (1 2 9000 "edit" 1 4 2 2)))
         (data (+strata-analytics-count rows (test-strata-analytics--who) (test-strata-analytics--names) 5000)))
    (should (= 1 (plist-get data :edits)))
    (should (equal '((agent . "model-a")) (mapcar #'car (plist-get data :authors))))
    (should-not (plist-get data :matrix))
    (should (= 2 (plist-get (cdar (plist-get data :authors)) :kept)))))

(ert-deftest test-strata-analytics/the-record-is-read-without-its-text ()
  "From a database: the range, the scope, and what the recorder noted."
  (skip-unless (fboundp 'sqlite-open))
  (test-strata-analytics--with-record
    (let ((data (+strata-analytics-read file 1)))
      (should (= 3 (plist-get data :edits)))
      (should (= 9 (plist-get data :written)))
      ;; The ten characters of long ago are there to be written over, and nobody's.
      (should-not (assoc '(user . "you") (seq-filter (lambda (a) (> (plist-get (cdr a) :written) 0)) (plist-get data :authors))))
      (should (member '((user . "you") (agent . "model-a") 2) (plist-get data :matrix)))
      (should (= 0.2 (plist-get data :worst)))
      (should (equal '((sqlite 10 0.5) (files 10 0.1)) (plist-get data :stores)))
      (should (> (plist-get data :bytes) 0)))
    (should (= 4 (plist-get (+strata-analytics-read file nil) :edits)))
    (should (= 1 (plist-get (+strata-analytics-read file 1 "/tmp/invented/b/") :edits)))
    (should (= 2 (plist-get (+strata-analytics-read file 1 "/tmp/invented/a/one.org") :edits)))
    ;; As the page asks for it: one plist on a line.
    (let ((+strata-analytics-request (list file 1 nil)))
      (should (string-match-p "\\`(:from [0-9]+ .*:edits 3 "
                              (with-output-to-string (+strata-analytics-batch)))))
    (let ((+strata-analytics-request (list (expand-file-name "none.sqlite" dir) 1 nil)))
      (should (string-match-p "\\`(:error " (with-output-to-string (+strata-analytics-batch)))))))

(defun test-strata-analytics--data ()
  "Invented figures with something to say."
  (list :from 1000 :to 9000 :hourly t :edits 200 :written 9000 :removed 2600 :taken 1 :turns 7 :count 2
        :authors '(((user . "you") :edits 150 :written 3000 :removed 400 :kept 2200 :reworked 500 :own 300 :turns 4 :taken 0)
                   ((agent . "model-a") :edits 30 :written 5000 :removed 2000 :kept 2900 :reworked 2000 :own 100 :turns 2 :taken 1)
                   ((unknown . "unknown") :edits 20 :written 1000 :removed 200 :kept 1000 :reworked 0 :own 0 :turns 1 :taken 0))
        :matrix '(((user . "you") (agent . "model-a") 2000) ((agent . "model-a") (user . "you") 500)
                  ((user . "you") (user . "you") 300))
        :stream '((3600.0 ((user . "you") . 900)) (10800.0 ((agent . "model-a") . 5000) ((user . "you") . 60)))
        :rhythm (list (let ((grid (make-vector 168 0))) (aset grid 10 150) grid) (let ((grid (make-vector 168 0))) (aset grid 11 30) grid))
        :sizes (list [0 1 1 2 0 0 0 0 0] [0 0 0 0 0 1 1 0 0])
        :commands '(("self-insert-command" user 120) ("edit_file" agent 30))
        :largest '((5000 (agent . "model-a") 9000 ("one.org" . "/tmp/invented/one.org")))
        :documents '((("one.org" . "/tmp/invented/one.org") :user 3000 :agent 2500 :other 1000 :removed 2600 :edits 190 :last 9000)
                     (("two.org" . "/tmp/invented/two.org") :user 0 :agent 2500 :other 0 :removed 0 :edits 10 :last 8000))
        :bytes 4000000 :since 1000 :worst 0.4 :stores '((sqlite 100 0.5))))

(ert-deftest test-strata-analytics/suggestions-are-the-most-worth-first ()
  "What stands out in the figures is said, each with its numbers."
  (let* ((suggestions (+analytics-suggest-sort (+strata-analytics-suggestions (test-strata-analytics--data))))
         (ids (mapcar (lambda (s) (plist-get s :id)) suggestions)))
    (should (equal "unknown" (car ids)))
    (dolist (id '("reworked:model-a" "yours-removed" "largest:model-a:9000" "agents-only:/tmp/invented/two.org" "slow-write"))
      (should (member id ids)))
    (should (string-match-p "10 % of the edits" (plist-get (car suggestions) :title)))
    (should (string-match-p "40 % of what it wrote"
                            (plist-get (seq-find (lambda (s) (equal "reworked:model-a" (plist-get s :id))) suggestions) :title)))
    (dolist (s suggestions)
      (should (<= 1 (plist-get s :impact) 100))
      (should (plist-get s :why))))
  ;; A record within its limits asks for nothing.
  (should-not (+strata-analytics-suggestions
               (list :edits 100 :authors '(((user . "you") :edits 100 :written 500 :removed 0 :kept 500 :reworked 0 :own 0 :turns 1 :taken 0))
                     :bytes 1000 :since 1000 :worst 0.01))))

(ert-deftest test-strata-analytics/the-page-shows-it-as-text-too ()
  "Without pictures every section is there in words and blocks."
  (let ((+strata-analytics-dismissed-file (make-temp-file "test-strata-dismissed")))
    (unwind-protect
        (with-temp-buffer
          (+strata-analytics-mode)
          (setq +strata-analytics--data (test-strata-analytics--data))
          (+strata-analytics-redraw)
          (dolist (heading '("Suggestions" "Who wrote when" "When" "Authors, and what became of their text" "Who removed whose"
                             "Documents" "Turns" "By what" "The record"))
            (goto-char (point-min))
            (should (re-search-forward (format "^%s$" (regexp-quote heading)) nil t)))
          (goto-char (point-min))
          (should (search-forward "200  edits in 7 turns, in 2 documents" nil t))
          (should (search-forward "68 %  of what was written is still there" nil t))
          ;; A document can be gone to, a suggestion dismissed.
          (goto-char (point-min))
          (re-search-forward "^  one\\.org")
          (should (button-at (- (point) 3)))
          (should (equal '("one.org" . "/tmp/invented/one.org")
                         (get-text-property (line-beginning-position) '+strata-analytics-place)))
          (should (eq '+strata-analytics-open (plist-get (alist-get 'strata +analytics-pages) :act)))
          (goto-char (point-min))
          (search-forward "no author is known")
          (should (equal "unknown" (plist-get (+analytics-suggest-at-point) :id)))
          (+analytics-suggest/dismiss)
          (goto-char (point-min))
          (should-not (search-forward "no author is known" nil t))
          (should (equal '("authors" "removed" "course" "documents" "commands" "suggestions")
                         (mapcar #'car (+strata-analytics-tables))))
          (should (= 3 (length (nth 2 (assoc "course" (+strata-analytics-tables)))))))
      (delete-file +strata-analytics-dismissed-file)))
  ;; Before the figures came, and when there are none.
  (with-temp-buffer
    (+strata-analytics-mode)
    (setq +strata-analytics--state "Reading the record…")
    (+strata-analytics-redraw)
    (should (string-match-p "Reading the record" (buffer-string)))
    (setq +strata-analytics--data '(:edits 0 :authors nil))
    (+strata-analytics-redraw)
    (should (string-match-p "No edit is recorded" (buffer-string)))))

(ert-deftest test-strata-analytics/it-is-a-page-like-the-others ()
  "The page has a key, the shared verbs, and a place on the overview."
  (let ((page (alist-get 'strata +analytics-pages)))
    (should (eq '+strata/analytics (lookup-key +analytics-keys-mode-map (plist-get page :key))))
    (dolist (verb '(:act :range :scope :refresh :tables))
      (should (fboundp (plist-get page verb))))
    (with-temp-buffer
      (+strata-analytics-mode)
      (should (eq 'strata (car (+analytics--page))))
      (should +analytics-keys-mode)
      (should (string-match-p "- Strata" (substring-no-properties (+analytics--header))))))
  ;; Every key of the pages is one of its own.
  (let ((keys (mapcar (lambda (page) (plist-get (cdr page) :key)) +analytics-pages)))
    (should (equal keys (delete-dups (copy-sequence keys))))))

(ert-deftest test-strata-analytics/the-days-have-no-gap ()
  "An hour or a day without an edit still has its place in the course."
  (let* ((day (+strata-analytics--bucket (float-time) nil))
         (third (+strata-analytics--bucket (+ day (* 2.5 86400)) nil))
         (slots (+strata-analytics--slots (list :hourly nil :stream (list (list day '((user . "you") . 1)) (list third '((user . "you") . 2)))))))
    (should (= 3 (length slots)))
    (should-not (cdr (nth 1 slots)))
    (should (equal third (car (nth 2 slots))))))

;;;; +summary: the keys that matter here, in one line

(load (expand-file-name "+summary" test-lisp-dir) nil t)

(defvar test-summary-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map "a" #'test-summary/alpha)
    (define-key map (kbd "C-c C-b") #'test-summary/beta-thing)
    (define-key map [mouse-1] #'test-summary/gamma)
    (define-key map [menu-bar test] #'test-summary/gamma)
    (define-key map [normal-state ?J] #'test-summary/delta)
    (define-key map [insert-state ?x] #'test-summary/epsilon)
    map))
(define-derived-mode test-summary-mode special-mode "Test-Summary" "A mode to make summaries of.")
(dolist (name '(alpha beta-thing gamma delta epsilon))
  (defalias (intern (format "test-summary/%s" name)) (lambda () (interactive)) "A command of the test."))

(defmacro test-summary--with (&rest body)
  "Run BODY with a table of summaries of its own and no counts of use."
  (declare (indent 0) (debug t))
  `(let ((+summary-table nil) (+summary--usage (cons (float-time) nil)) (+summary--last nil))
     (unwind-protect (progn ,@body)
       (dolist (name '(test-summary-one test-summary-two))
         (fmakunbound (intern (format "%s-summary" name)))
         (put (intern (format "%s-summary" name)) '+summary nil)))))

(ert-deftest test-summary/a-key-is-one-that-can-be-typed ()
  "No mouse, no menu, no remapping; Evil's state is taken off."
  (should (equal [?a] (+summary--plain-key [?a])))
  (should (equal [?J] (+summary--plain-key [normal-state ?J])))
  (should-not (+summary--plain-key [insert-state ?x]))
  (should-not (+summary--plain-key [mouse-1]))
  (should-not (+summary--plain-key [menu-bar test]))
  (should-not (+summary--plain-key [remap kill-line]))
  (should-not (+summary--plain-key [normal-state]))
  (should (< (+summary--key-score "J") (+summary--key-score "C-c C-b")))
  (should (< (+summary--key-score "SPC m t") (+summary--key-score "<f5>"))))

(ert-deftest test-summary/keys-are-looked-up-not-written ()
  "The key shown is the one bound: here in the buffer's maps, else in the maps named."
  (should (equal "a" (+summary-key 'test-summary/alpha '(test-summary-mode-map) nil)))
  (should (equal "C-c C-b" (+summary-key 'test-summary/beta-thing '(test-summary-mode-map) nil)))
  (should-not (+summary-key 'test-summary/gamma '(test-summary-mode-map) nil))
  (should (equal "J" (+summary-key 'test-summary/delta '(test-summary-mode-map) nil)))
  (should-not (+summary-key 'test-summary/epsilon '(test-summary-mode-map) nil))
  (should-not (+summary-key 'test-summary/alpha '(test-summary-no-such-map) nil))
  (with-temp-buffer
    (test-summary-mode)
    (should (equal "a" (+summary-key 'test-summary/alpha nil t)))
    ;; A rebinding is seen at once.
    (let ((map (copy-keymap test-summary-mode-map)))
      (define-key map "a" nil) (define-key map "z" #'test-summary/alpha)
      (use-local-map map)
      (should (equal "z" (+summary-key 'test-summary/alpha nil t))))))

(ert-deftest test-summary/a-summary-has-a-command-and-its-items ()
  "Written items in order, without those that are no commands; then those by prefix."
  (test-summary--with
    (+summary-define 'test-summary-one "One"
      :modes '(test-summary-mode) :prefix "\\`test-summary/"
      :items '((test-summary/beta-thing . "second") (test-summary/no-such . "never") (test-summary/alpha . "first")))
    (should (commandp 'test-summary-one-summary))
    (should (equal '((test-summary/beta-thing . "second") (test-summary/alpha . "first")
                     (test-summary/delta . "delta") (test-summary/epsilon . "epsilon") (test-summary/gamma . "gamma"))
                   (+summary-items 'test-summary-one)))
    ;; Defined again it keeps its place and takes the new items.
    (+summary-define 'test-summary-two "Two" :always t :rank 1 :items '((test-summary/alpha . "a")))
    (+summary-define 'test-summary-one "One" :modes '(test-summary-mode) :items '((test-summary/alpha . "only")))
    (should (equal '(test-summary-one test-summary-two) (mapcar #'car +summary-table)))
    (should (equal '((test-summary/alpha . "only")) (+summary-items 'test-summary-one)))))

(ert-deftest test-summary/words-come-from-the-name ()
  (should (equal "beta thing" (+summary--words 'test-summary/beta-thing "\\`test-summary/")))
  (should (equal "ping" (+summary--words '+tailscale/ping "\\`\\+tailscale\\(?:[/:-]\\|\\'\\)")))
  (should (equal "toggle marks" (+summary--words 'dired-toggle-marks (+summary--mode-strip 'dired-mode))))
  (should (equal "refresh" (+summary--words '+gh-page-refresh (+summary--mode-strip '+gh-page-mode))))
  (should (equal "quit-window" (+summary--words 'quit-window "\\`quit-window"))))

(ert-deftest test-summary/the-nearest-one-is-shown ()
  "A mode's own summary before what holds everywhere; a mode without one gets its keymap."
  (test-summary--with
    (+summary-define 'test-summary-two "Everywhere" :always t :rank 1 :items '((test-summary/alpha . "a")))
    (with-temp-buffer
      (test-summary-mode)
      (should (equal '(test-summary-mode test-summary-two) (+summary-here)))
      (pcase-let ((`(,title . ,entries) (+summary--entries 'test-summary-mode)))
        (should (equal "Test Summary" title))
        (should (member '("a" "alpha" test-summary/alpha) entries))
        (should (member '("C-c C-b" "beta thing" test-summary/beta-thing) entries))
        (should-not (cl-find 'self-insert-command entries :key #'caddr)))
      (+summary-define 'test-summary-one "One" :modes '(test-summary-mode) :items '((test-summary/alpha . "first")))
      (should (equal '(test-summary-one test-summary-two) (+summary-here)))
      (should (equal '("One" ("a" "first" test-summary/alpha)) (+summary--entries 'test-summary-one))))
    (with-temp-buffer
      (should (equal '(fundamental-mode test-summary-two) (+summary-here))))))

(ert-deftest test-summary/the-line-fits-and-says-what-is-left ()
  (pcase-let ((`(,line ,shown ,left)
               (+summary--line "T" '(("a" "one" x) (nil "no key" y) ("b" "two" z) ("c" "three" w)) 18)))
    (should (equal "T  a one · b two" (substring-no-properties line)))
    (should (= 2 shown))
    (should (= 1 left))
    (should (eq 'help-key-binding (get-text-property 3 'face line))))
  ;; A second line begins between two entries, and keeps room at its end.
  (pcase-let ((`(,line ,shown ,left)
               (+summary--line "T" '(("a" "one" x) ("b" "two" z) ("c" "three" w) ("d" "four" v)) 18 2 8)))
    (should (equal "T  a one · b two\nc three" (substring-no-properties line)))
    (should (= 3 shown))
    (should (= 1 left))))

(ert-deftest test-summary/shown-in-the-echo-area-and-whole-on-asking-again ()
  (test-summary--with
    (+summary-define 'test-summary-one "One"
      :modes '(test-summary-mode) :items '((test-summary/alpha . "first") (test-summary/gamma . "third")))
    (with-temp-buffer
      (test-summary-mode)
      (let ((this-command '+summary) (last-command 'ignore) said)
        (cl-letf (((symbol-function 'message) (lambda (format &rest args) (setq said (apply #'format format args)))))
          (+summary)
          (should (string-match-p "\\`One  a first " (substring-no-properties said)))
          (should-not (string-match-p "third" said))
          (save-window-excursion
            (let ((last-command '+summary))
              (+summary)
              (with-current-buffer "*summary*"
                (should (derived-mode-p '+summary-mode))
                (should (string-match-p "^One\n  a +first +test-summary/alpha\n  M-x +third +test-summary/gamma$" (buffer-string))))
              (kill-buffer "*summary*"))))))))

(ert-deftest test-summary/another-s-command-of-that-name-is-replaced ()
  (test-summary--with
    ;; A function that is no command keeps its name.
    (defalias 'test-summary-one-summary (lambda (n) (* 2 n)))
    (+summary-define 'test-summary-one "One" :items '((test-summary/alpha . "a")))
    (should (= 4 (test-summary-one-summary 2)))
    (should (commandp 'test-summary-one-keys-summary))
    (fmakunbound 'test-summary-one-keys-summary)
    (defalias 'test-summary-two-summary (lambda () (interactive) 'theirs))
    (unwind-protect
        (progn
          (+summary-define 'test-summary-two "Two" :items '((test-summary/alpha . "a")))
          (should (advice-member-p '+summary 'test-summary-two-summary))
          (cl-letf (((symbol-function '+summary-show) (lambda (name) (list 'ours name))))
            (should (equal '(ours test-summary-two) (test-summary-two-summary)))))
      (advice-remove 'test-summary-two-summary '+summary))))

(ert-deftest test-summary/every-file-of-the-configuration-has-one ()
  "Each +NAME.el has +NAME-summary; what is written names commands once."
  (dolist (file (directory-files test-lisp-dir nil "\\`\\+[a-z0-9-]+\\.el\\'"))
    (unless (equal file "+summary.el")
      (ert-info (file) (should (commandp (+summary-command (intern (file-name-sans-extension file))))))))
  ;; A function of that name that programs call is still itself.
  (should (equal '+usage-keys-summary (+summary-command '+usage)))
  (should-not (commandp '+usage-summary))
  (should-not (advice-member-p '+summary '+usage-summary))
  (dolist (name '(org magit dired vertico corfu Info help eww ibuffer proced markdown elisp code agent-shell vellumory
                      familiar terminal strata strata-machine analytics evil window workspace buffer search))
    (ert-info ((symbol-name name))
      (should (commandp (intern (format "%s-summary" name))))
      (let ((commands (mapcar #'car (plist-get (alist-get name +summary-table) :items))))
        (should commands)
        (should (equal commands (delete-dups (copy-sequence commands)))))
      (dolist (item (plist-get (alist-get name +summary-table) :items))
        (should (< (length (cdr item)) 28))))))
