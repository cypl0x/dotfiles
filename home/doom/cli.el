;;; cli.el --- For bin/doom only -*- lexical-binding: t; -*-
;;
;; Emacs 32 starts a batch session with `trusted-content' set to :all.
;; Doom's core (lisp/doom-emacs.el) does `add-to-list' on it, which wants a
;; list: "doom doctor" died there with (wrong-type-argument listp :all)
;; before it had looked at anything of ours.  A list again, for the CLI
;; only; Doom then adds its own two directories.

(when (and (boundp 'trusted-content) (not (listp trusted-content)))
  (setq trusted-content nil))
