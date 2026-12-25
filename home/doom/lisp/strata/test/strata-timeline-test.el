;;; strata-timeline-test.el --- Tests for the timeline -*- lexical-binding: t; -*-

;;; Code:

(require 'ert)
(require 'strata-test (expand-file-name "strata-test.el" (file-name-directory (or load-file-name buffer-file-name))))
(require 'strata-timeline)

(defmacro strata-timeline-test--in (&rest body)
  "Run BODY in the timeline of a document that you and two agents wrote.
Its buffer is bound to `document'."
  (declare (indent 0) (debug t))
  `(strata-test--recording
     (let* ((clock 1.8e12) (document (find-file-noselect (concat work "a.org"))) (strata-timeline-interval 1000))
       (cl-letf (((symbol-function 'strata--now) (lambda () (truncate clock))))
         (cl-flet ((at (minute who text)
                     (setq clock (+ 1.8e12 (* 60000 minute)))
                     (with-current-buffer document
                       (let ((strata-author-functions (list (lambda () who))))
                         (goto-char (point-max)) (insert text)))))
           (let ((you '(:author user :command "self-insert-command"))
                 (one '(:author agent :name "One" :session "1" :model "claude-opus-5-6" :version "2.1"))
                 (two '(:author agent :name "Two" :session "2" :model "claude-haiku-5-5")))
             (at 0 you "* Top\n") (at 10 one "one starts\n") (at 11 you "you meanwhile\n") (at 12 one "one ends\n")
             (at 200 two "* Low\ntwo\n") (at 210 you "end\n")))
         (save-window-excursion
           (switch-to-buffer document)
           (strata-timeline)
           (unwind-protect (progn ,@body)
             (kill-buffer "*strata timeline*")
             (with-current-buffer document (set-buffer-modified-p nil))))))))

(ert-deftest strata/timeline-model ()
  "Models are named as one says them."
  (should (equal '("Opus 5.6" "Fable 5" "Haiku 4.5" "gpt-x" nil)
                 (mapcar #'strata-timeline-model
                         '("claude-opus-5-6" "claude-fable-5" "claude-haiku-4-5-20251001" "gpt-x" nil)))))

(ert-deftest strata/timeline-rows ()
  "What was done at the same time stands side by side, with pauses between."
  (strata-timeline-test--in
    (let ((rows (cl-remove-if (lambda (row) (plist-get row :day)) strata-timeline--rows)))
      (should (= 4 (length (cl-remove-if (lambda (row) (plist-get row :gap)) rows))))
      (should (cl-find-if (lambda (row) (and (plist-get row :left) (plist-get row :right))) rows))
      (should (cl-find-if (lambda (row) (plist-get row :gap)) rows)))
    ;; Each agent has a colour of its own, and its model.
    (let ((agents (cl-remove 'user strata-timeline--agents :key #'car)))
      (should (equal '("claude-opus-5-6" "claude-haiku-5-5")
                     (mapcar (lambda (entry) (plist-get (nth 2 entry) :model)) agents)))
      (should-not (equal (nth 3 (car agents)) (nth 3 (cadr agents)))))))

(ert-deftest strata/timeline-rests ()
  "While the wheel turns nothing is chosen; then the card that is there is."
  (strata-timeline-test--in
    (let ((row (lambda () (get-text-property (line-beginning-position) 'strata-row)))
          (first (car strata-timeline--chosen)))
      (goto-char (point-max))
      (setq this-command 'mwheel-scroll)
      (strata-timeline--moved)
      (should (timerp strata--rest))
      (should (equal first (car strata-timeline--chosen)))
      ;; Nor is it worked out what taking it back would do.
      (cl-letf (((symbol-function 'strata--compute) (lambda (&rest _) (error "Not now"))))
        (strata--moved))
      ;; A command that asks for the chosen one gets the one point is at.
      (setq this-command 'strata-timeline-take-back)
      (strata-timeline--rest-now)
      (should-not strata--rest)
      (should (equal (funcall row) (car strata-timeline--chosen)))
      (should-not (equal first (car strata-timeline--chosen)))
      ;; And when nothing follows, it is chosen by itself.
      (goto-char (point-min))
      (setq this-command 'ultra-scroll)
      (strata-timeline--moved)
      (cancel-timer strata--rest)
      (strata-timeline--rested (current-buffer))
      (should-not strata--rest)
      (should (equal first (car strata-timeline--chosen)))
      (setq this-command nil))))

(ert-deftest strata/timeline-background ()
  "The rows have the background of their buffer, if it has one of its own."
  (with-temp-buffer
    (should-not (strata-timeline--background))
    (setq-local face-remapping-alist '((hl-line shadow) (default (:background "#123456") default)))
    (should (equal "#123456" (strata-timeline--background)))
    (should (equal "#123456" (plist-get (cdr (strata-timeline--image "" 10 10)) :background)))))

(ert-deftest strata/timeline-act ()
  "A turn is taken back, brought back, and the text made what it was."
  (strata-timeline-test--in
    (let ((before (with-current-buffer document (buffer-string)))
          (turn (lambda (name) (cl-find name strata--turns :test #'equal
                                        :key (lambda (turn) (plist-get (strata-turn-who turn) :name))))))
      (strata-timeline--to-turn (funcall turn "One"))
      (strata-timeline-take-back)
      (should-not (string-search "one" (with-current-buffer document (buffer-string))))
      (strata-timeline--to-turn (funcall turn "One"))
      (strata-timeline-take-back)
      (should (equal before (with-current-buffer document (buffer-string))))
      (strata-timeline--to-turn (funcall turn "One"))
      (cl-letf (((symbol-function 'y-or-n-p) #'always)) (strata-timeline-restore))
      (should (equal "* Top\none starts\nyou meanwhile\none ends\n" (with-current-buffer document (buffer-string)))))))

(ert-deftest strata/timeline-filter ()
  "Words and authors narrow what is shown."
  (strata-timeline-test--in
    (let ((all (length strata--turns)))
      (strata-timeline-search "haiku")
      (should (= 1 (length strata--turns)))
      (strata-timeline-search "")
      (strata-timeline--toggle 'user)
      (should (cl-every #'strata-timeline--agent-p strata--turns))
      (strata-timeline--toggle 'user)
      (should (= all (length strata--turns))))))

(ert-deftest strata/mouse-says-what-is-there ()
  "Cards, buttons, authors, pauses and lines say what they are, in one line."
  (strata-timeline-test--in
    (let ((one (cl-find "One" strata--turns :test #'equal :key (lambda (turn) (plist-get (strata-turn-who turn) :name)))))
      (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 200)))
        (let ((text (strata-mouse--about-card one)))
          (dolist (part '("One" "Opus 5.6" "version 2.1" "in 2 edits" "§ Top" "right: menu")) (should (string-search part text)))
          (should-not (string-search "\n" text)))
        (let ((text (strata-mouse--about-button 'strata-timeline-restore one)))
          (dolist (part '("Restore" "M-x strata-timeline-restore" "click or r")) (should (string-search part text))))
        (should (string-search "claude-opus-5-6" (strata-mouse--about-author (strata-timeline--key one))))
        (should (string-search "without an edit" (strata-mouse--about-gap (cl-find-if (lambda (row) (and (plist-get row :gap) (not (plist-get row :day)))) strata-timeline--rows))))
        (strata-timeline--to-turn one)
        (strata-timeline-take-back)
        (strata-timeline--to-turn (cl-find-if (lambda (turn) (equal (strata-turn-begin turn) (strata-turn-begin one))) strata--turns))
        (let ((turn (strata--turn)))
          (should (string-search "taken back" (strata-mouse--about-card turn)))
          (should (string-search "Bring back" (strata-mouse--about-button 'strata-timeline-take-back turn)))))
      ;; However narrow, it stays one line that fits.
      (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 100)))
        (should (<= (string-width (strata-mouse--about-card one)) 100)))
      ;; Where the timeline is of all files, the card names the file instead
      ;; of the place in it.
      (cl-letf (((symbol-function 'frame-width) (lambda (&rest _) 200)))
        (let* ((strata--everywhere t) (text (strata-mouse--about-card one)))
          (should (string-search (strata-timeline--files one) text))
          (should-not (string-search "§" text))))
      (with-current-buffer document
        (strata)
        (should (string-search "right: menu" (strata-mouse-help-line nil (current-buffer) (point))))
        (should (eq #'strata-mouse-list-menu (lookup-key strata-list-mode-map [down-mouse-3])))
        (strata-quit)))))

(ert-deftest strata/timeline-sizes ()
  "Zooming goes through all sizes and stops at both ends."
  (strata-timeline-test--in
    (should-error (dotimes (_ 9) (strata-timeline-smaller)) :type 'user-error)
    (should strata-timeline--compact)
    (let ((small (strata-timeline--font-size)))
      (should-error (dotimes (_ 9) (strata-timeline-larger)) :type 'user-error)
      (should-not strata-timeline--compact)
      (should (> (strata-timeline--font-size) small)))
    (strata-timeline-zoom)
    (should (= 1.0 strata-timeline--factor))))

(ert-deftest strata/timeline-only-one ()
  "Only one author is shown, then all again."
  (strata-timeline-test--in
    (let ((all (length strata--turns)))
      (strata-mouse--only 'user)
      (should (cl-notany #'strata-timeline--agent-p strata--turns))
      (strata-mouse--only 'user)
      (should (= all (length strata--turns)))
      (strata-timeline-search "haiku")
      (strata-mouse-all)
      (should (= all (length strata--turns))))))

(ert-deftest strata/timeline-colours ()
  "The colours are ones SVG knows, in the dark and in the light."
  (dolist (dark '(t nil))
    (cl-letf (((symbol-function 'strata-timeline--dark-p) (lambda () dark)))
      (dotimes (n 30)
        (should (string-match-p "\\`#[0-9a-f]\\{6\\}\\'" (strata-timeline--colour n)))))))

(ert-deftest strata/manual ()
  "The manual names every command, key and option there is, and no other."
  (require 'strata-forget)
  (require 'strata-blame)
  (require 'strata-evil)
  (require 'strata-menu)
  (require 'strata-machine)
  (let ((text (with-temp-buffer
                (insert-file-contents (expand-file-name "doc/strata.org" (file-name-directory (locate-library "strata"))))
                (buffer-string)))
        told (start 0))
    ;; COMMAND (KEY) before the "::" of a list.
    ;; A key may be the closing parenthesis itself.
    (while (string-match "\\_<\\(strata-[a-z-]+\\) (\\()\\|[^)\n ]+\\))" text start)
      (setq start (match-end 0))
      (push (cons (intern (match-string 1 text)) (match-string 2 text)) told))
    (pcase-dolist (`(,command . ,key) told)
      (ert-info ((format "%s on %s" command key))
        (should (cl-some (lambda (map) (eq command (lookup-key map (kbd key))))
                         (list strata-list-mode-map strata-timeline-mode-map strata-commit-mode-map
                               strata-view-mode-map strata-blame-card-map strata-machine-mode-map
                               strata-machine-folder-mode-map)))))
    (dolist (map (list strata-list-mode-map strata-timeline-mode-map strata-commit-mode-map strata-view-mode-map strata-blame-card-map
                       strata-machine-mode-map strata-machine-folder-mode-map))
      (map-keymap (lambda (_ command)
                    (when (and (symbolp command) (string-prefix-p "strata-" (symbol-name command))
                               (not (string-prefix-p "strata-mouse-" (symbol-name command)))
                               (not (memq command '(strata-timeline-click strata-timeline-click-go))))
                      (ert-info ((format "%s has a key" command)) (should (assq command told)))))
                  map))
    (mapatoms (lambda (symbol)
                (when (and (string-prefix-p "strata-" (symbol-name symbol)) (custom-variable-p symbol)
                           (not (string-match-p "-mode\\(-hook\\)?\\'" (symbol-name symbol))))
                  (ert-info ((format "The option %s" symbol))
                    (should (string-match-p (format "^- %s ::" symbol) text))))))
    (with-temp-buffer
      (insert text) (goto-char (point-min))
      (while (re-search-forward "[= ]\\(strata-[a-z-]+[a-z]\\)[= ]" nil t)
        (let ((symbol (intern (match-string 1))))
          (ert-info ((format "%s exists" symbol)) (should (or (fboundp symbol) (boundp symbol)))))))))

;;; strata-timeline-test.el ends here

(ert-deftest strata-evil/keys-are-sound ()
  "Each key is given once, to a command there is, and hides none that begins with it."
  (require 'strata-evil) (require 'strata-commit) (require 'strata-timeline) (require 'strata-mouse)
  (require 'strata-machine)
  (pcase-dolist (`(,_ ,mode ,map . ,keys) strata-evil-keys)
    (ert-info ((symbol-name mode))
      (should (keymapp (symbol-value map)))
      (should (equal (mapcar #'car keys) (delete-dups (mapcar #'car keys))))
      ;; Evil's prefixes stay prefixes.
      (dolist (prefix '("g" "z" "Z" "[" "]" "y")) (should-not (assoc prefix keys)))
      (dolist (evils '("gg" "G" "zz" "zt" "zb" ":")) (should-not (assoc evils keys)))
      (let ((made (make-sparse-keymap)))
        (pcase-dolist (`(,key . ,command) keys)
          (ert-info (key)
            (should (commandp command))
            (define-key made (kbd (strata-evil--spaced key)) command)))))))

(ert-deftest strata-menu/keys-are-those-of-the-views ()
  "The menu teaches keys that work without it."
  (require 'strata-menu) (require 'strata-timeline)
  (dolist (suffix (transient-suffixes 'strata-menu))
    (let ((key (oref suffix key)) (command (oref suffix command)))
      (unless (or (member key '("h" "=" "Q" "u" "m")) (string-prefix-p "transient-" (symbol-name command)))
        (ert-info ((format "%s %s" key command))
          (should (cl-some (lambda (map) (eq command (lookup-key map (kbd key))))
                           (list strata-list-mode-map strata-timeline-mode-map))))))))

(ert-deftest strata-timeline/colours-stay-when-older-ones-come ()
  "An older agent gets a colour of its own, the others keep theirs."
  (cl-flet ((turn (id) (strata-turn--make :who (list :author 'agent :id id :name id) :count 2)))
    (with-temp-buffer
      (let ((newer (list (turn "b") (turn "a"))))
        (strata-timeline--collect newer)
        (let ((before (mapcar (lambda (entry) (cons (car entry) (nth 3 entry))) strata-timeline--agents)))
          (strata-timeline--collect (append newer (list (turn "a") (turn "old"))) strata-timeline--agents)
          (pcase-dolist (`(,key . ,colour) before)
            (should (equal colour (nth 3 (assoc key strata-timeline--agents)))))
          (should (= 3 (length strata-timeline--agents)))
          (should (equal '(4 2 2) (mapcar #'cadr strata-timeline--agents)))
          (should-not (member (nth 3 (car (last strata-timeline--agents))) (mapcar #'cdr before))))))))

(ert-deftest strata-timeline/the-end-is-near-only-at-the-end ()
  "At the top of many rows no older steps are read, at the last rows they are."
  (save-window-excursion
    (with-temp-buffer
      (switch-to-buffer (current-buffer))
      (dotimes (_ 200) (insert "row\n"))
      (cl-letf (((symbol-function 'window-end) (lambda (&rest _) (point-min))))
        (goto-char (point-min))
        (should-not (strata-timeline--near-end-p (selected-window)))
        (goto-char (point-max))
        (should (strata-timeline--near-end-p (selected-window)))))))

(ert-deftest strata-timeline/older-steps-are-read-in-parts ()
  "Read in parts, the rows are those of one reading, and the view stays."
  (strata-timeline-test--in
    (let* ((shape (lambda () (mapcar (lambda (row) (list (plist-get row :gap)
                                                         (mapcar (lambda (side) (when-let* ((turn (plist-get row side)))
                                                                                  (list (strata-turn-begin turn) (strata-turn-end turn)
                                                                                        (strata-turn-count turn) (strata-turn-parts turn)
                                                                                        (strata-turn-gone turn) (strata-turn-new turn))))
                                                                 '(:left :right))
                                                         (length (plist-get row :through)) (length (plist-get row :links))))
                                     strata-timeline--rows)))
           (whole (funcall shape)) (moves strata-timeline--moves) (strata-timeline--part 4) (strata-timeline--piece 2) (reads 0))
      (should (equal "The record begins here" (plist-get (aref strata-timeline--rows (1- (length strata-timeline--rows))) :gap)))
      (setq strata--most 2)
      (cl-letf (((symbol-function 'strata-timeline--read-older-soon) #'ignore))
        (strata-timeline--refresh)
        (should strata-timeline--older)
        (should (< (length strata-timeline--rows) (length whole)))
        (let ((line (line-number-at-pos)))
          (while (and strata-timeline--older (< (cl-incf reads) 200))
            (strata-timeline--read-older (current-buffer))
            (while strata-timeline--reading
              (let ((timer strata-timeline--reading))
                (cancel-timer timer)
                (apply (timer--function timer) (timer--args timer)))))
          (should (= line (line-number-at-pos)))))
      (should (> reads 1))
      (should (equal whole (funcall shape)))
      (should (equal moves strata-timeline--moves))
      (should (= (length whole) (count-lines (point-min) (point-max)))))))

(ert-deftest strata-timeline/the-author-under-the-mouse-lights-up ()
  "The head is drawn anew once per author under the mouse, not per movement."
  (with-temp-buffer
    (let ((drawn 0))
      (cl-letf (((symbol-function 'strata-timeline--set-head) (lambda () (cl-incf drawn))))
        (strata-mouse--light-author '("a" "m"))
        (strata-mouse--light-author (list "a" "m"))
        (should (equal '("a" "m") strata-timeline--chip))
        (should (= 1 drawn))
        (strata-mouse--light-author nil)
        (should-not strata-timeline--chip)
        (should (= 2 drawn))))))

(provide 'strata-timeline-test)
