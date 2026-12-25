;;; strata-menu.el --- Everything strata can do, by its keys -*- lexical-binding: t; -*-

;; SPDX-License-Identifier: GPL-3.0-or-later

;;; Commentary:

;; `?' in the list and in the timeline: what there is, in groups, each with its
;; key.  The keys are those that work without the menu, so it teaches them.

;;; Code:

(require 'transient)
(require 'strata)

(declare-function strata-list-timeline "strata-timeline")
(declare-function strata-timeline-filter "strata-timeline")
(declare-function strata-timeline-larger "strata-timeline")
(declare-function strata-timeline-next "strata-timeline")
(declare-function strata-timeline-next-same "strata-timeline")
(declare-function strata-timeline-only "strata-timeline")
(declare-function strata-timeline-play "strata-timeline")
(declare-function strata-timeline-previous "strata-timeline")
(declare-function strata-timeline-previous-same "strata-timeline")
(declare-function strata-timeline-restore "strata-timeline")
(declare-function strata-timeline-search "strata-timeline")
(declare-function strata-timeline-session "strata-timeline")
(declare-function strata-timeline-smaller "strata-timeline")
(declare-function strata-timeline-take-back "strata-timeline")
(declare-function strata-timeline-to-list "strata-timeline")
(declare-function strata-timeline-zoom "strata-timeline")
(declare-function strata-mouse-all "strata-mouse")
(declare-function strata-mouse-copy "strata-mouse")

(defun strata-menu--timeline-p ()
  "Non-nil in the timeline."
  (derived-mode-p 'strata-timeline-mode))

(defun strata-menu-take-back ()
  "Take back this turn, the way the present view does it."
  (interactive)
  (call-interactively (if (strata-menu--timeline-p) #'strata-timeline-take-back #'strata-take-back)))

;;;###autoload (autoload 'strata-menu "strata-menu" nil t)
(transient-define-prefix strata-menu ()
  "What can be done with the turn chosen, and with the view."
  [["Take back"
    ("u" "this turn, or the marked" strata-menu-take-back)
    ("x" "only the place shown" strata-take-back-place)
    ("s" "only this section" strata-take-back-section)
    ("U" "this author's, since then" strata-take-back-since)
    ("r" "make it like this again" strata-timeline-restore :if strata-menu--timeline-p)
    ("m" "mark" strata-mark :transient t)]
   ["Look"
    ("RET" "go there" strata-go)
    ("d" "diff" strata-diff)
    ("t" "as it was then" strata-as-it-was)
    ("w" "copy what it wrote" strata-mouse-copy)
    ("o" "conversation" strata-timeline-session :if strata-menu--timeline-p)
    ("P" "play from here to now" strata-timeline-play :if strata-menu--timeline-p)]
   ["Move"
    :if strata-menu--timeline-p
    ("j" "older" strata-timeline-next :transient t)
    ("k" "newer" strata-timeline-previous :transient t)
    ("J" "older, same author" strata-timeline-next-same :transient t)
    ("K" "newer, same author" strata-timeline-previous-same :transient t)
    ("TAB" "next place it changed" strata-next-place :transient t)
    ("<backtab>" "previous place" strata-previous-place :transient t)]]
  [["Show"
    ("a" "all documents, or this one" strata-everywhere)
    ("+" "look further back" strata-more)
    ("f" "whose turns" strata-timeline-filter :if strata-menu--timeline-p)
    ("/" "with these words" strata-timeline-search :if strata-menu--timeline-p)
    ("=" "all again" strata-mouse-all :if strata-menu--timeline-p)]
   ["View"
    ("z" "cards, or one line each" strata-timeline-zoom :if strata-menu--timeline-p)
    ("C-+" "larger" strata-timeline-larger :if strata-menu--timeline-p :transient t)
    ("C--" "smaller" strata-timeline-smaller :if strata-menu--timeline-p :transient t)
    ("L" "plain list" strata-timeline-to-list :if strata-menu--timeline-p)
    ("T" "timeline" strata-list-timeline :if-not strata-menu--timeline-p)]
   ["More"
    ("v" "versions of the project" strata-versions)
    ("c" "sort into commits" strata-list-commit)
    ("i" "manual" strata-info)
    ("h" "all keys" describe-mode)
    ("Q" "close strata" strata-quit)]])

(provide 'strata-menu)
;;; strata-menu.el ends here
