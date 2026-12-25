;;; lisp/+datapass-traffic.el --- Traffic over the mobile connection only -*- lexical-binding: t; -*-
;;
;; The mobile data page counted what the wireless card sent and received,
;; whatever network it was on (vnstat knows interfaces, not networks).  Only
;; one of them costs data: the phone's.  So the count is kept here, by the
;; hour, and only while that network is the one in use.
;;
;; The kernel's counters are read every five minutes and at each change of
;; network, which NetworkManager announces on D-Bus: what came since the last
;; reading belongs to the network in use since then.  Nothing polls a
;; program.  Traffic while Emacs was not running is counted at its next
;; start, when the machine has been up and on that network all along.
;;
;; Nothing is taken over from vnstat: its days before are of every network,
;; the one at home included.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)

(defvar +datapass-net-interface)
(declare-function +datapass--net-bytes "+desktop" ())
(declare-function dbus-get-property "dbus" (bus service path interface property))
(declare-function dbus-register-signal "dbus" (bus service path interface signal handler &rest args))
(declare-function dbus-unregister-object "dbus" (object))

(defcustom +datapass-networks '("iPhone 15 Pro Max")
  "Names of the connections (NetworkManager's, usually the SSID) that cost data."
  :type '(repeat string) :group 'tools)

(defvar +datapass-traffic-file
  (expand-file-name "datapass-traffic.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "What was sent and received over `+datapass-networks', by the hour.")

(defvar +datapass-traffic--hours nil
  "Hash: (DATE . HOUR) → (RX . TX) in bytes.")
(defvar +datapass-traffic--last nil
  "The last reading: (BOOT NETWORK RX TX), or nil.")
(defvar +datapass-traffic-since nil
  "The day the count began.")

;;;; Which network

(defun +datapass-network ()
  "The connection in use, by name; `unknown' when NetworkManager can't say."
  (condition-case nil
      (let* ((inhibit-interaction nil) ; D-Bus waits for its answer by reading events
             (nm "org.freedesktop.NetworkManager")
             (path (progn (require 'dbus)
                          (dbus-get-property :system nm "/org/freedesktop/NetworkManager"
                                             nm "PrimaryConnection"))))
        (cond ((not (stringp path)) 'unknown)
              ((equal path "/") nil)
              (t (or (dbus-get-property :system nm path (concat nm ".Connection.Active") "Id")
                     'unknown))))
    (error 'unknown)))

(defun +datapass-costs-p (network)
  "Non-nil when NETWORK (see `+datapass-network') is one that costs data."
  (and (stringp network) (member network +datapass-networks) t))

;;;; The record

(defun +datapass-traffic--boot ()
  "What tells this boot from another."
  (ignore-errors
    (with-temp-buffer
      (insert-file-contents "/proc/sys/kernel/random/boot_id")
      (string-trim (buffer-string)))))

(defun +datapass-traffic--add (date hour rx tx)
  "Count RX and TX bytes in HOUR of DATE."
  (let ((cell (gethash (cons date hour) +datapass-traffic--hours)))
    (puthash (cons date hour)
             (cons (+ rx (or (car cell) 0)) (+ tx (or (cdr cell) 0)))
             +datapass-traffic--hours)))

(defun +datapass-traffic--load ()
  "Read the record, once."
  (unless +datapass-traffic--hours
    (setq +datapass-traffic--hours (make-hash-table :test 'equal))
    (when (file-readable-p +datapass-traffic-file)
      (let ((data (with-temp-buffer
                    (insert-file-contents +datapass-traffic-file)
                    (read (current-buffer)))))
        (setq +datapass-traffic--last (plist-get data :last)
              +datapass-traffic-since (plist-get data :since))
        (pcase-dolist (`(,date ,hour ,rx ,tx) (plist-get data :hours))
          (puthash (cons date hour) (cons rx tx) +datapass-traffic--hours))))))

(defun +datapass-traffic--save ()
  "Write the record, all or nothing."
  (let ((print-length nil) (print-level nil) (rows nil)
        (coding-system-for-write 'utf-8)
        (new (concat +datapass-traffic-file ".new")))
    (maphash (lambda (k v) (push (list (car k) (cdr k) (car v) (cdr v)) rows))
             +datapass-traffic--hours)
    (make-directory (file-name-directory +datapass-traffic-file) t)
    (with-temp-buffer
      (prin1 (list :last +datapass-traffic--last :since +datapass-traffic-since :hours rows)
             (current-buffer))
      (write-region nil nil new nil 'silent))
    (rename-file new +datapass-traffic-file t)))

(defun +datapass-traffic-sample (&rest _)
  "Read the counters; what came since the last time is the network's then in use."
  (+datapass-traffic--load)
  (when-let* ((now (+datapass--net-bytes)))
    (let* ((boot (+datapass-traffic--boot))
           (network (+datapass-network))
           (last +datapass-traffic--last)
           (same (and last (equal (car last) boot)
                      (>= (car now) (nth 2 last)) (>= (cdr now) (nth 3 last))))
           ;; After a boot the counters start at 0, and all of it is of the
           ;; network in use when Emacs comes up.
           (rx (- (car now) (if same (nth 2 last) 0)))
           (tx (- (cdr now) (if same (nth 3 last) 0)))
           (cost (+datapass-costs-p (cond (same (nth 1 last)) (last network)))))
      (when (and cost (> (+ rx tx) 0))
        (+datapass-traffic--add (format-time-string "%F") (string-to-number (format-time-string "%H"))
                                rx tx))
      (unless +datapass-traffic-since (setq +datapass-traffic-since (format-time-string "%F")))
      (setq +datapass-traffic--last (list boot network (car now) (cdr now)))
      (+datapass-traffic--save))))

;;;; Reading it

(defun +datapass-traffic-days (&optional days)
  "Traffic by day: list of (DATE RX TX), newest first.
DAYS: only that many days back; 0 today."
  (+datapass-traffic--load)
  (let ((sums (make-hash-table :test 'equal)) (rows nil)
        (from (and days (format-time-string "%F" (time-subtract nil (days-to-time days))))))
    (maphash (lambda (k v)
               (when (or (null from) (not (string< (car k) from)))
                 (let ((sum (gethash (car k) sums '(0 . 0))))
                   (puthash (car k) (cons (+ (car sum) (car v)) (+ (cdr sum) (cdr v))) sums))))
             +datapass-traffic--hours)
    (maphash (lambda (date v) (push (list date (car v) (cdr v)) rows)) sums)
    (sort rows (lambda (a b) (string> (car a) (car b))))))

(defun +datapass-traffic-hours (&optional days)
  "Traffic by hour: list of (DATE HOUR RX TX), newest first; DAYS as for the days."
  (+datapass-traffic--load)
  (let ((rows nil)
        (from (and days (format-time-string "%F" (time-subtract nil (days-to-time days))))))
    (maphash (lambda (k v)
               (when (or (null from) (not (string< (car k) from)))
                 (push (list (car k) (cdr k) (car v) (cdr v)) rows)))
             +datapass-traffic--hours)
    (sort rows (lambda (a b) (if (equal (car a) (car b)) (> (nth 1 a) (nth 1 b))
                               (string> (car a) (car b)))))))

(defun +datapass-traffic-total (&optional days)
  "(RX . TX) of all that was counted, or of the last DAYS."
  (let ((rows (+datapass-traffic-days days)))
    (cons (apply #'+ (mapcar #'cadr rows)) (apply #'+ (mapcar #'caddr rows)))))

(defun +datapass-traffic-note ()
  "What is counted, and whether it is now."
  (let ((network (+datapass-network)))
    (concat (format "only %s" (string-join +datapass-networks ", "))
            (cond ((+datapass-costs-p network) ", in use now")
                  ((eq network 'unknown) "; can't tell what is in use now")
                  (network (format "; now on %s, not counted" network))
                  (t "; offline now"))
            (if +datapass-traffic-since
                (format "; since %s" +datapass-traffic-since)
              ""))))

;;;; Counting

(defvar +datapass-traffic--timer nil)
(defvar +datapass-traffic--signal nil)

(defun +datapass-traffic-start ()
  "Count from now on; safe to call again."
  (+datapass-traffic-stop)
  (+datapass-traffic-sample)
  (let ((inhibit-interaction nil))
    (setq +datapass-traffic--timer (run-with-timer 300 300 #'+datapass-traffic-sample)
          +datapass-traffic--signal
          (ignore-errors
            (require 'dbus)
            (dbus-register-signal
             :system "org.freedesktop.NetworkManager" "/org/freedesktop/NetworkManager"
             "org.freedesktop.DBus.Properties" "PropertiesChanged"
             (lambda (_interface changed &rest _)
               (when (assoc "PrimaryConnection" changed)
		 (+datapass-traffic-sample))))))))

(defun +datapass-traffic-stop ()
  "Stop counting."
  (when (timerp +datapass-traffic--timer) (cancel-timer +datapass-traffic--timer))
  (when +datapass-traffic--signal (ignore-errors (dbus-unregister-object +datapass-traffic--signal)))
  (setq +datapass-traffic--timer nil +datapass-traffic--signal nil))

(provide '+datapass-traffic)
;;; +datapass-traffic.el ends here
