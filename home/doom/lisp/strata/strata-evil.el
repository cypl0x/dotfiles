;;; strata-evil.el --- Strata's keys for Evil -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; Optional: (with-eval-after-load 'evil (require 'strata-evil) (strata-evil-setup))
;;
;; Strata's own letters work in normal state, and what Evil begins with g, z, Z,
;; [ and ] stays: gg, G, zz, zt, C-d and the like move as everywhere.  Where a
;; letter of strata would hide one of these prefixes, the keys follow
;; evil-collection: gr reads again, gj and gk, ]] and [[ go to the next or
;; previous of the same kind, za, zo and zc open and close the cards, ZZ and ZQ
;; close.  Evil itself is not needed to compile or to load this.

;;; Code:

(declare-function evil-define-key* "ext:evil-core" (state keymap key def &rest bindings))
(declare-function evil-set-initial-state "ext:evil-core" (mode state))
(declare-function evil-normalize-keymaps "ext:evil-core" (&optional state))
(declare-function strata-timeline-zoom "strata-timeline")
(defvar evil-snipe-disabled-modes)
(defvar strata-timeline--compact)

(defun strata-evil-cards ()
  "Show each turn as a card."
  (interactive)
  (when strata-timeline--compact (strata-timeline-zoom)))

(defun strata-evil-lines ()
  "Show each turn as one line."
  (interactive)
  (unless strata-timeline--compact (strata-timeline-zoom)))

(defconst strata-evil--common
  '(("gr" . strata-refresh) ("RET" . strata-go) ("gd" . strata-go)
    ("n" . strata-next-place) ("N" . strata-previous-place) ("p" . strata-previous-place)
    ("TAB" . strata-next-place) ("<tab>" . strata-next-place) ("<backtab>" . strata-previous-place)
    ("U" . strata-take-back-since) ("x" . strata-take-back-place) ("s" . strata-take-back-section)
    ("t" . strata-as-it-was) ("d" . strata-diff) ("yy" . strata-mouse-copy)
    ("M" . strata-time-machine) ("a" . strata-everywhere) ("v" . strata-versions) ("c" . strata-list-commit) ("+" . strata-more)
    ("?" . strata-help) ("g?" . strata-help) ("i" . strata-info)
    ("q" . strata-quit) ("ZZ" . strata-quit) ("ZQ" . strata-quit))
  "Keys of the list and of the timeline.")

(defconst strata-evil-keys
  `((strata strata-list-mode strata-list-mode-map
            ,@strata-evil--common
            ("u" . strata-take-back) ("m" . strata-mark) ("T" . strata-list-timeline))
    (strata strata-view-mode strata-view-mode-map
            ("q" . strata-view-quit) ("ZZ" . strata-view-quit) ("ZQ" . strata-view-quit) ("r" . strata-view-restore))
    (strata-timeline strata-timeline-mode strata-timeline-mode-map
                     ,@strata-evil--common
                     ("j" . strata-timeline-next) ("k" . strata-timeline-previous)
                     ("<down>" . strata-timeline-next) ("<up>" . strata-timeline-previous)
                     ("h" . strata-timeline-left) ("l" . strata-timeline-right)
                     ("<left>" . strata-timeline-left) ("<right>" . strata-timeline-right)
                     ("J" . strata-timeline-next-same) ("K" . strata-timeline-previous-same)
                     ("gj" . strata-timeline-next-same) ("gk" . strata-timeline-previous-same)
                     ("]]" . strata-timeline-next-same) ("[[" . strata-timeline-previous-same)
                     ("u" . strata-timeline-take-back) ("r" . strata-timeline-restore)
                     ("m" . strata-timeline-mark) ("o" . strata-timeline-session) ("P" . strata-timeline-play)
                     ("/" . strata-timeline-search) ("f" . strata-timeline-filter)
                     ("za" . strata-timeline-zoom) ("zo" . strata-evil-cards) ("zc" . strata-evil-lines)
                     ("L" . strata-timeline-to-list) ("T" . strata-list-timeline))
    ;; The text is there to be read: h, j, k, l, w, v and y stay Evil's.
    (strata-machine strata-machine-mode strata-machine-mode-map
                    ("J" . strata-machine-older) ("K" . strata-machine-newer)
                    ("gj" . strata-machine-older-same) ("gk" . strata-machine-newer-same)
                    ("," . strata-machine-older-edit) ("." . strata-machine-newer-edit)
                    ("(" . strata-machine-day-back) (")" . strata-machine-day-forward)
                    ("<" . strata-machine-beginning) (">" . strata-machine-now)
                    ("t" . strata-machine-to-time) ("g/" . strata-machine-search)
                    ("TAB" . strata-machine-place) ("<tab>" . strata-machine-place)
                    ("x" . strata-machine-play) ("m" . strata-machine-mark) ("=" . strata-machine-diff)
                    ("r" . strata-machine-restore) ("s" . strata-machine-restore-section)
                    ("RET" . strata-machine-here-now) ("T" . strata-machine-timeline)
                    ("gr" . strata-machine-refresh) ("?" . strata-machine-menu) ("g?" . strata-machine-menu)
                    ("gd" . strata-machine-folder)
                    ("q" . strata-machine-quit) ("ZZ" . strata-machine-quit) ("ZQ" . strata-machine-quit))
    (strata-machine strata-machine-folder-mode strata-machine-folder-mode-map
                    ("RET" . strata-machine-folder-open) ("r" . strata-machine-folder-restore)
                    ("=" . strata-machine-folder-diff)
                    ("(" . strata-machine-folder-day-back) (")" . strata-machine-folder-day-forward)
                    ("t" . strata-machine-folder-to-time) (">" . strata-machine-folder-now)
                    ("gr" . strata-machine-folder-refresh)
                    ("q" . quit-window) ("ZZ" . quit-window) ("ZQ" . quit-window))
    (strata-commit strata-commit-mode strata-commit-mode-map
                   ("TAB" . strata-commit-show) ("<tab>" . strata-commit-show) ("RET" . strata-commit-go)
                   ("gj" . strata-commit-next) ("gk" . strata-commit-previous)
                   ("]]" . strata-commit-next) ("[[" . strata-commit-previous)
                   ("n" . strata-commit-next) ("p" . strata-commit-previous)
                   ("e" . strata-commit-edit-message) ("m" . strata-commit-move) ("s" . strata-commit-split)
                   ("J" . strata-commit-join) ("x" . strata-commit-leave-out) ("f" . strata-commit-by-rule)
                   ("c" . strata-commit-do) ("?" . describe-mode) ("g?" . describe-mode)
                   ("q" . quit-window) ("ZZ" . quit-window) ("ZQ" . quit-window)))
  "Strata's keys in Evil's normal state: (FILE MODE MAP (KEY . COMMAND)...).")

;;;###autoload
(defun strata-evil-setup ()
  "Give strata's views their keys in Evil's normal state."
  (pcase-dolist (`(,file ,mode ,map . ,keys) strata-evil-keys)
    (evil-set-initial-state mode 'normal)
    (with-eval-after-load file
      (pcase-dolist (`(,key . ,command) keys)
        (evil-define-key* 'normal (symbol-value map) (kbd (strata-evil--spaced key)) command)))
    ;; It takes s, f and t.
    (with-eval-after-load 'evil-snipe
      (add-to-list 'evil-snipe-disabled-modes mode)))
  ;; A region is restored with the same key as all of it.
  (with-eval-after-load 'strata-machine
    (evil-define-key* 'visual (symbol-value 'strata-machine-mode-map) "r" 'strata-machine-restore))
  ;; A minor mode's keys count only once Evil has looked again.
  (add-hook 'strata-view-mode-hook #'evil-normalize-keymaps)
  (add-hook 'strata-machine-mode-hook #'evil-normalize-keymaps))

(defun strata-evil--spaced (key)
  "Return KEY, such as gr or <tab>, as `kbd' wants it."
  (if (string-match-p "\\`\\(<.*>\\|RET\\|TAB\\)\\'" key) key
    (mapconcat #'char-to-string key " ")))

(provide 'strata-evil)
;;; strata-evil.el ends here
