;;; lisp/+http-leftovers.el --- HTTP requests clean up after themselves -*- lexical-binding: t; -*-
;;
;;; Commentary:
;;
;; Every HTTP request in Emacs has a hidden buffer for the answer.  Three
;; packages here forgot theirs, and in a daemon that runs for weeks the
;; buffers add up to hundreds (each one is walked by everything that maps
;; over `buffer-list'):
;;
;; - plz (minuet's suggestions): its sentinel knows a curl that "finished",
;;   was "killed" or "interrupt"ed, but not one that was "terminated".
;;   minuet stops an outdated request with SIGTERM, so every suggestion
;;   overtaken by typing left " *plz-request-curl*" behind, and the
;;   request's callbacks never ran.  The sentinel is told "killed" instead.
;; - powerthesaurus: reads the answer in the buffer `url-retrieve' made and
;;   leaves it.  Its request function gets the buffers killed after use.
;; - leo: the same, see `+prose--leo-parse-xml-a' in +prose.el, which
;;   replaces leo's function anyway.
;;
;; `+http-leftovers/sweep' removes what is already there (and whatever a
;; package not known here leaves): hidden HTTP buffers whose connection has
;; ended.
;;
;;; Code:

(require 'cl-lib)

;;;; plz ───────────────────────────────────────────────────────────────────────

(defun +http-leftovers-plz-terminated-a (args)
  "Filter for `plz--sentinel' ARGS: a terminated curl is a killed one.
plz answers only the process events it knows by name; for \"terminated\"
\(SIGTERM) it does nothing at all, so neither the request's ELSE and
FINALLY run nor is its buffer killed."
  (if (equal (cadr args) "terminated\n")
      (list (car args) "killed\n")
    args))

(with-eval-after-load 'plz
  (advice-add 'plz--sentinel :filter-args #'+http-leftovers-plz-terminated-a))

;;;; url.el callers ────────────────────────────────────────────────────────────

(defun +http-leftovers--kill (buffer)
  "Kill BUFFER without questions, if it is still there."
  (when (buffer-live-p buffer)
    (let ((kill-buffer-query-functions nil))
      (kill-buffer buffer))))

(defun +http-leftovers-kill-after-a (fn &rest args)
  "Around advice: call FN with ARGS; its `url-retrieve' buffers do not stay.
An asynchronous request's buffer is killed when its callback has returned,
a synchronous one's when FN returns.  For functions that read the answer
and are done with it."
  (let ((retrieve (symbol-function 'url-retrieve))
        (retrieve-sync (symbol-function 'url-retrieve-synchronously))
        (mine nil))
    (cl-letf (((symbol-function 'url-retrieve)
               (lambda (url callback &rest more)
                 (apply retrieve url
                        (lambda (&rest status)
                          (let ((answer (current-buffer)))
                            (unwind-protect (apply callback status)
                              (+http-leftovers--kill answer))))
                        more)))
              ((symbol-function 'url-retrieve-synchronously)
               (lambda (&rest more)
                 ;; It calls `url-retrieve' itself and hands the buffer out
                 ;; afterwards: that one must not be killed in the callback.
                 (let ((answer (cl-letf (((symbol-function 'url-retrieve) retrieve))
                                 (apply retrieve-sync more))))
                   (when answer (push answer mine))
                   answer))))
      (unwind-protect (apply fn args)
        (mapc #'+http-leftovers--kill mine)))))

(with-eval-after-load 'powerthesaurus
  (advice-add 'powerthesaurus--query-impl :around #'+http-leftovers-kill-after-a))

;;;; What is already there ─────────────────────────────────────────────────────

(defconst +http-leftovers-names
  (rx bos " *" (or "http " "plz-request-curl"))
  "What the hidden buffers of HTTP requests are called (url.el, plz).")

(defun +http-leftovers ()
  "The hidden HTTP buffers whose request has ended.
One with a live process is still being filled, one shown in a window is
being looked at; neither counts."
  (cl-remove-if-not
   (lambda (buffer)
     (and (string-match-p +http-leftovers-names (buffer-name buffer))
          (not (process-live-p (get-buffer-process buffer)))
          (not (get-buffer-window buffer t))))
   (buffer-list)))

(defun +http-leftovers/sweep ()
  "Kill the hidden HTTP buffers whose request has ended; say how many."
  (interactive)
  (let ((buffers (+http-leftovers)))
    (mapc #'+http-leftovers--kill buffers)
    (message "%d leftover HTTP buffer%s killed"
             (length buffers) (if (= (length buffers) 1) "" "s"))
    (length buffers)))

(provide '+http-leftovers)
;;; +http-leftovers.el ends here
