;;; lisp/+desktop.el --- Network, Bluetooth, audio, disks, NixOS generations, power -*- lexical-binding: t; -*-
;;
;; SPC o y   the system menu; each list below in proced's style (g refreshes)
;;   n  network (NetworkManager): connections and Wi-Fi in reach
;;        RET connect (known: up; new: asks the password)  d disconnect
;;   b  Bluetooth devices          RET connect / disconnect   p power on/off
;;   a  audio (PipeWire)           RET make default   + / - volume   m mute
;;   d  disks                      RET mount / unmount (udisks, no sudo)
;;   g  NixOS generations          RET what changed since it (diff-closures)
;;                                  R roll back to it (asks; sudo)
;;   p  power: battery, charge, AC
;; With systemd (SPC o s), the journal (SPC o j), processes (SPC o k),
;; Tailscale (SPC o n) and Hyprland (SPC o h) these are the machine.
;;
;;; Code:

(require 'cl-lib)
(require 'subr-x)
(require 'tabulated-list)
(require 'transient)
(require 'ansi-color)

(declare-function evil-make-overriding-map "ext:evil" (keymap &optional state copy))
(declare-function evil-define-key* "ext:evil" (state keymap key def &rest bindings))
(declare-function evil-set-initial-state "ext:evil" (mode state))

(defun +desktop--lines (program &rest args)
  (with-temp-buffer
    (apply #'call-process program nil t nil args)
    (split-string (buffer-string) "\n" t)))

(defun +desktop--run (program &rest args)
  "Run PROGRAM ARGS; say what it said; refresh the list.
Return non-nil if it succeeded."
  (let (ok)
    (with-temp-buffer
      (let ((status (apply #'call-process program nil t nil args)))
        (setq ok (eql status 0))
        (message "%s: %s" (file-name-nondirectory program)
                 (let ((out (string-trim (buffer-string))))
                   (if (string-empty-p out) (if ok "done" "failed") out)))))
    (when (derived-mode-p 'tabulated-list-mode) (revert-buffer))
    ok))

(defmacro +desktop-define-list (name title format rows &rest keys)
  "A tabulated list NAME (command +desktop/NAME) with FORMAT and ROWS (a
function), and KEYS: (KEY COMMAND) pairs."
  (declare (indent 2))
  (let ((mode (intern (format "+desktop-%s-mode" name)))
        (cmd (intern (format "+desktop/%s" name)))
        (buf (format "*%s*" title)))
    `(progn
       (define-derived-mode ,mode tabulated-list-mode ,title
         ,(format "%s." title)
         (setq tabulated-list-format ,format
               tabulated-list-entries ,rows)
         (tabulated-list-init-header))
       ,@(cl-loop for (k c) in keys collect `(define-key ,(intern (format "%s-map" mode)) (kbd ,k) ,c))
       (with-eval-after-load 'evil (evil-make-overriding-map ,(intern (format "%s-map" mode)) 'normal))
       (defun ,cmd ()
         ,(format "%s." title)
         (interactive)
         (with-current-buffer (get-buffer-create ,buf)
           (,mode)
           (tabulated-list-print)
           (pop-to-buffer (current-buffer)))))))

;;;; Network

(defun +desktop--network-rows ()
  (let ((active (mapcar (lambda (l) (car (split-string l ":")))
                        (+desktop--lines "nmcli" "-t" "-f" "NAME" "connection" "show" "--active")))
        (known (mapcar (lambda (l) (car (split-string l ":")))
                       (+desktop--lines "nmcli" "-t" "-f" "NAME,TYPE" "connection" "show"))))
    (append
     (cl-loop for l in (+desktop--lines "nmcli" "-t" "-f" "IN-USE,SSID,SIGNAL,SECURITY" "device" "wifi" "list")
              for f = (split-string l ":")
              for ssid = (nth 1 f)
              unless (string-empty-p ssid)
              collect (list (list 'wifi ssid)
                            (vector (propertize ssid 'face (if (equal (car f) "*") 'success 'default))
                                    "wifi" (concat (nth 2 f) "%") (or (nth 3 f) "")
                                    (cond ((equal (car f) "*") "connected") ((member ssid known) "known") (t "")))))
     (cl-loop for name in known
              unless (cl-find-if (lambda (l) (string-prefix-p (concat name ":") l))
                                 (+desktop--lines "nmcli" "-t" "-f" "NAME,TYPE" "connection" "show" "--active"))
              collect (list (list 'connection name)
                            (vector name "saved" "" "" "")))
     (cl-loop for name in active
              collect (list (list 'connection name)
                            (vector (propertize name 'face 'success) "active" "" "" "connected"))))))

(defun +desktop-network-connect ()
  "Connect: a known connection comes up; a new Wi-Fi asks its password."
  (interactive)
  (pcase-let ((`(,kind ,name) (or (tabulated-list-get-id) (user-error "Nothing here"))))
    (if (or (eq kind 'connection)
            (member name (mapcar (lambda (l) (car (split-string l ":")))
                                 (+desktop--lines "nmcli" "-t" "-f" "NAME" "connection" "show"))))
        (+desktop--run "nmcli" "connection" "up" name)
      (let ((pw (read-passwd (format "Password for %s (empty if open): " name))))
        (if (string-empty-p pw)
            (+desktop--run "nmcli" "device" "wifi" "connect" name)
          ;; Not on the command line (other processes can read that): a
          ;; connection without the secret, then up with a passwd-file
          ;; only you can read, removed at once.
          (let ((file (make-temp-file "nm-psk")))
            (unwind-protect
                (progn
                  (set-file-modes file #o600)
                  (with-temp-file file (insert "802-11-wireless-security.psk:" pw "\n"))
                  (when (+desktop--run "nmcli" "connection" "add" "type" "wifi" "ifname" "*"
                                       "con-name" name "ssid" name "wifi-sec.key-mgmt" "wpa-psk")
                    ;; A wrong password must not leave the connection
                    ;; behind: known by name, it was only brought "up" from
                    ;; then on, failing each time without asking again.
                    (unless (+desktop--run "nmcli" "connection" "up" name "passwd-file" file)
                      (let ((said (current-message)))
                        (+desktop--run "nmcli" "connection" "delete" name)
                        (message "%s  (not kept: RET asks for the password again)"
                                 (or said "Could not connect"))))))
              (delete-file file))))
        (clear-string pw)))))

(defun +desktop-network-disconnect ()
  "Take the connection down."
  (interactive)
  (pcase-let ((`(,_ ,name) (or (tabulated-list-get-id) (user-error "Nothing here"))))
    (+desktop--run "nmcli" "connection" "down" name)))

(+desktop-define-list network "Network"
  [("Name" 32 t) ("Type" 10 t) ("Signal" 8 t) ("Security" 16 nil) ("State" 0 nil)]
  #'+desktop--network-rows
  ("RET" #'+desktop-network-connect) ("d" #'+desktop-network-disconnect) ("g" #'revert-buffer))

;;;; Bluetooth

(defun +desktop--bt-rows ()
  (cl-loop for l in (+desktop--lines "bluetoothctl" "devices")
           when (string-match "^Device \\([0-9A-F:]+\\) \\(.*\\)$" l)
           collect (let* ((mac (match-string 1 l)) (name (match-string 2 l))
                          (info (string-join (+desktop--lines "bluetoothctl" "info" mac) "\n"))
                          (connected (string-match-p "Connected: yes" info)))
                     (list mac (vector (propertize name 'face (if connected 'success 'default)) mac
                                       (if connected "connected" "")
                                       (if (string-match-p "Paired: yes" info) "paired" "")
                                       (if (string-match "Battery Percentage: [^(]*(\\([0-9]+\\))" info)
                                           (concat (match-string 1 info) "%") ""))))))

(defun +desktop-bt-toggle ()
  "Connect or disconnect the device."
  (interactive)
  (let* ((mac (or (tabulated-list-get-id) (user-error "No device here")))
         (connected (string-match-p "Connected: yes" (string-join (+desktop--lines "bluetoothctl" "info" mac) "\n"))))
    (+desktop--run "bluetoothctl" (if connected "disconnect" "connect") mac)))

(defun +desktop-bt-power ()
  "Turn the Bluetooth controller on or off."
  (interactive)
  (let ((on (cl-some (lambda (l) (string-match-p "Powered: yes" l)) (+desktop--lines "bluetoothctl" "show"))))
    (+desktop--run "bluetoothctl" "power" (if on "off" "on"))))

(+desktop-define-list bluetooth "Bluetooth"
  [("Device" 32 t) ("Address" 20 nil) ("State" 12 t) ("Paired" 8 t) ("Battery" 0 nil)]
  #'+desktop--bt-rows
  ("RET" #'+desktop-bt-toggle) ("p" #'+desktop-bt-power) ("g" #'revert-buffer))

;;;; Audio

(defun +desktop--audio-rows ()
  (let (section out)
    (dolist (l (+desktop--lines "wpctl" "status"))
      (cond ((string-match "\\(Sinks\\|Sources\\):" l) (setq section (match-string 1 l)))
            ((string-match "\\(Filters\\|Streams\\|Devices\\|Clients\\):" l) (setq section nil))
            ((string-match "^Video" l) (setq section nil))
            ((and section (string-match "\\(\\*\\)? *\\([0-9]+\\)\\. \\(.*?\\) *\\[vol: \\([0-9.]+\\)\\( MUTED\\)?\\]" l))
             (push (list (string-to-number (match-string 2 l))
                         (vector (propertize (match-string 3 l) 'face (if (match-string 1 l) 'success 'default))
                                 (if (equal section "Sinks") "output" "input")
                                 (format "%d%%" (round (* 100 (string-to-number (match-string 4 l)))))
                                 (if (match-string 5 l) "muted" "")
                                 (if (match-string 1 l) "default" "")))
                   out))))
    (nreverse out)))

(defun +desktop--audio-id () (number-to-string (or (tabulated-list-get-id) (user-error "No device here"))))
(defun +desktop-audio-default () "Make it the default." (interactive) (+desktop--run "wpctl" "set-default" (+desktop--audio-id)))
(defun +desktop-audio-up () "5% louder." (interactive) (+desktop--run "wpctl" "set-volume" "-l" "1.5" (+desktop--audio-id) "5%+"))
(defun +desktop-audio-down () "5% quieter." (interactive) (+desktop--run "wpctl" "set-volume" (+desktop--audio-id) "5%-"))
(defun +desktop-audio-mute () "Mute or unmute." (interactive) (+desktop--run "wpctl" "set-mute" (+desktop--audio-id) "toggle"))

(+desktop-define-list audio "Audio"
  [("Device" 44 t) ("Kind" 8 t) ("Volume" 8 nil) ("Muted" 7 nil) ("" 0 nil)]
  #'+desktop--audio-rows
  ("RET" #'+desktop-audio-default) ("+" #'+desktop-audio-up) ("-" #'+desktop-audio-down)
  ("=" #'+desktop-audio-up) ("m" #'+desktop-audio-mute) ("g" #'revert-buffer))

;;;; Disks

(defun +desktop--disk-rows ()
  (let ((json (with-temp-buffer
                (call-process "lsblk" nil t nil "-J" "-o" "NAME,PATH,SIZE,TYPE,MOUNTPOINTS,LABEL,FSTYPE,RM")
                (goto-char (point-min))
                (json-parse-buffer :object-type 'plist :array-type 'list :null-object nil :false-object nil)))
        out)
    (cl-labels ((walk (devs depth)
                  (dolist (d devs)
                    (let ((mounts (delq nil (plist-get d :mountpoints))))
                      (push (list (plist-get d :path)
                                  (vector (concat (make-string (* 2 depth) ?\s) (plist-get d :name))
                                          (or (plist-get d :size) "") (or (plist-get d :type) "")
                                          (or (plist-get d :fstype) "") (or (plist-get d :label) "")
                                          (propertize (string-join mounts " ") 'face (if mounts 'success 'shadow))))
                            out))
                    (walk (plist-get d :children) (1+ depth)))))
      (walk (plist-get json :blockdevices) 0))
    (nreverse out)))

(defun +desktop-disk-toggle ()
  "Mount or unmount the filesystem (udisks: your removable ones, no sudo)."
  (interactive)
  (let* ((path (or (tabulated-list-get-id) (user-error "No device here")))
         (mounted (not (string-empty-p (string-trim (aref (tabulated-list-get-entry) 5))))))
    (+desktop--run "udisksctl" (if mounted "unmount" "mount") "-b" path)))

(+desktop-define-list disks "Disks"
  [("Device" 22 t) ("Size" 8 t) ("Type" 6 t) ("Filesystem" 10 t) ("Label" 16 t) ("Mounted at" 0 nil)]
  #'+desktop--disk-rows
  ("RET" #'+desktop-disk-toggle) ("g" #'revert-buffer))

;;;; NixOS generations

(defun +desktop--generation-rows ()
  (let ((gens (with-temp-buffer
                (call-process "nixos-rebuild" nil t nil "list-generations" "--json")
                (goto-char (point-min))
                (ignore-errors (json-parse-buffer :object-type 'plist :array-type 'list :null-object nil :false-object nil)))))
    (mapcar (lambda (g)
              (list (plist-get g :generation)
                    (vector (propertize (number-to-string (plist-get g :generation))
                                        'face (if (plist-get g :current) 'success 'default))
                            (or (plist-get g :date) "") (or (plist-get g :nixosVersion) "")
                            (or (plist-get g :kernelVersion) "") (if (plist-get g :current) "current" ""))))
            gens)))

(defun +desktop--generation-link (n) (format "/nix/var/nix/profiles/system-%d-link" n))

(defun +desktop-generation-diff ()
  "What changed between this generation and the running system."
  (interactive)
  (let* ((n (or (tabulated-list-get-id) (user-error "No generation here")))
         (buf (get-buffer-create (format "*generation %d → current*" n))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "nix store diff-closures generation %d → the running system\n\n" n))
        (call-process "nix" nil t nil "store" "diff-closures" (+desktop--generation-link n) "/run/current-system")
        (ansi-color-apply-on-region (point-min) (point-max))
        (goto-char (point-min))
        (special-mode)))
    (display-buffer buf)))

(defun +desktop-generation-rollback ()
  "Switch the system to this generation (asks; sudo -n, so no password prompt)."
  (interactive)
  (let ((n (or (tabulated-list-get-id) (user-error "No generation here"))))
    (when (yes-or-no-p (format "Switch the running system to generation %d? " n))
      (+desktop--run "sudo" "-n" (concat (+desktop--generation-link n) "/bin/switch-to-configuration") "switch"))))

(+desktop-define-list generations "NixOS generations"
  [("Gen" 6 t) ("Built" 20 t) ("NixOS" 26 t) ("Kernel" 10 t) ("" 0 nil)]
  #'+desktop--generation-rows
  ("RET" #'+desktop-generation-diff) ("R" #'+desktop-generation-rollback) ("g" #'revert-buffer))

;;;; Power

(defun +desktop--read (file) (and (file-readable-p file) (string-trim (with-temp-buffer (insert-file-contents file) (buffer-string)))))

;;;###autoload
(defun +desktop/power ()
  "Batteries and AC, from /sys/class/power_supply."
  (interactive)
  (with-current-buffer (get-buffer-create "*Power*")
    (let ((inhibit-read-only t))
      (erase-buffer)
      (dolist (dir (directory-files "/sys/class/power_supply" t "\\`[^.]"))
        (let ((type (+desktop--read (expand-file-name "type" dir))))
          (insert (propertize (file-name-nondirectory dir) 'face 'bold) (format "  %s\n" type))
          (pcase type
            ("Battery"
             (let ((cap (+desktop--read (expand-file-name "capacity" dir)))
                   (status (+desktop--read (expand-file-name "status" dir)))
                   (full (+desktop--read (expand-file-name "energy_full" dir)))
                   (design (+desktop--read (expand-file-name "energy_full_design" dir)))
                   (now (+desktop--read (expand-file-name "power_now" dir))))
               (insert (format "  %s%%, %s" cap status)
                       (if (and full design) (format ", health %d%%" (round (* 100.0 (/ (string-to-number full) (float (max 1 (string-to-number design))))))) "")
                       (if (and now (> (string-to-number now) 0)) (format ", drawing %.1f W" (/ (string-to-number now) 1e6)) "")
                       "\n\n")))
            ("Mains" (insert (format "  %s\n\n" (if (equal (+desktop--read (expand-file-name "online" dir)) "1") "connected" "unplugged"))))
            (_ (insert "\n")))))
      (special-mode))
    ;; A keymap of its own: the mode's is shared by every buffer in it.
    (use-local-map (make-composed-keymap nil (current-local-map)))
    (local-set-key "g" #'+desktop/power)
    (pop-to-buffer (current-buffer))))

;;;; The menu

(transient-define-prefix +desktop/menu ()
  "The machine: network, Bluetooth, audio, disks, generations, power, and more."
  [["Devices"
    ("n" "network" +desktop/network) ("b" "Bluetooth" +desktop/bluetooth) ("a" "audio" +desktop/audio)
    ("d" "disks" +desktop/disks) ("p" "power" +desktop/power)]
   ["System"
    ("g" "NixOS generations" +desktop/generations) ("s" "systemd units" +systemd/units)
    ("j" "journal" +journal) ("k" "processes" proced)]
   ["Desktop"
    ("h" "Hyprland windows" +hyprland/windows) ("t" "Tailscale" +tailscale/peers)
    ("m" "mobile data (datapass)" +datapass/dashboard)
    ("M" "mobile data analytics" +datapass/analytics)]])
(define-obsolete-function-alias '+desktop-menu #'+desktop/menu "2026-12-24")

(map! :leader :desc "System" "o y" #'+desktop/menu)


;;;; datapass — mobile data usage in the modeline ─────────────────────────────

(defvar +datapass--cache nil "Full JSON alist from last `datapass' fetch.")
(defvar +datapass--timer nil)
(defvar +datapass--last-remaining nil "Previous remaining GB, for jump detection.")
(defvar +datapass--error nil "(TIME . REASON) of the last failed fetch; nil after a good one.")
(defvar +datapass--fetched nil "When `+datapass--cache' was fetched.")
(defvar +datapass-history-file
  (expand-file-name "datapass-history.eld" (or (bound-and-true-p doom-cache-dir) user-emacs-directory))
  "Append-only history: one (TIMESTAMP . JSON-ALIST) per line.")

(defvar +datapass-net-interface "wlp2s0"
  "Network interface to read rx/tx bytes from /sys/class/net/.")

(require '+datapass-traffic
         (expand-file-name "+datapass-traffic"
                           (file-name-directory (or (bound-and-true-p byte-compile-current-file) load-file-name
                                                    buffer-file-name default-directory))))

(defun +datapass--in-gb (data)
  "DATA, a reading, with what is left in GB.
Below 1 GB datapass.de gives it in MB, and the program `datapass' (0.1.0)
drops the unit: 998 MB of a pass of 1.5 GB were 998 GB left, -996 GB used."
  (let ((left (alist-get 'remaining_gb data)) (total (alist-get 'total_gb data)))
    (if (not (and (numberp left) (numberp total) (> total 0) (> left total))) data
      (let ((data (copy-alist data)) (left (/ left 1024.0)))
        (setf (alist-get 'remaining_gb data) left
              (alist-get 'used_gb data) (- total left)
              (alist-get 'percentage data) (* 100 (/ (- total left) total)))
        data))))

(defun +datapass--parse (output)
  "Parse `datapass' JSON OUTPUT → alist or nil."
  (condition-case nil
      (+datapass--in-gb (json-parse-string output :object-type 'alist))
    (error nil)))

(defun +datapass--save (data)
  "Append DATA (alist) with timestamp to history."
  (let ((entry (cons (format-time-string "%FT%T") data))
        (print-length nil) (print-level nil))
    (make-directory (file-name-directory +datapass-history-file) t)
    (with-temp-buffer
      (prin1 entry (current-buffer))
      (insert "\n")
      (write-region nil nil +datapass-history-file 'append 'silent))))

(defun +datapass--history ()
  "Read history → list of (TIMESTAMP . ALIST), newest first."
  (when (file-readable-p +datapass-history-file)
    (with-temp-buffer
      (insert-file-contents +datapass-history-file)
      (let (out)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (let ((entry (read (current-buffer)))) (push (cons (car entry) (+datapass--in-gb (cdr entry))) out)))
          (end-of-file nil))
        out))))

(defun +datapass--forecast (history)
  "How fast the plan in use is used up, from its readings in HISTORY.
A plist: :rate in GB a day, :left in GB, :days until nothing is left (nil:
not in sight), :over how many days of how many :readings.  Nil when there
is too little to say.  Readings of an earlier plan don't count."
  (let* ((until (alist-get 'valid_until (cdar history)))
         (plan (seq-take-while (lambda (e) (equal (alist-get 'valid_until (cdr e)) until)) history))
         (time (lambda (e) (float-time (encode-time (parse-time-string
                                                     (string-replace "T" " " (car e))))))))
    (when (cdr plan)
      (let* ((new (car plan)) (old (car (last plan)))
             (over (/ (- (funcall time new) (funcall time old)) 86400.0))
             (left (or (alist-get 'remaining_gb (cdr new)) 0)))
        (when (> over 0.01)
          (let ((rate (/ (- (or (alist-get 'remaining_gb (cdr old)) 0) left) over)))
            (list :rate rate :left left :days (and (> rate 0.01) (/ left rate))
                  :over over :readings (length plan))))))))

(defun +datapass--recall ()
  "Without a fetch in this session, take the last reading of an earlier one."
  (unless +datapass--cache
    (when-let* ((last (car (+datapass--history))))
      (setq +datapass--cache (cdr last)
            +datapass--fetched (ignore-errors (encode-time (parse-time-string
                                                            (string-replace "T" " " (car last)))))))))

(defun +datapass--forecast-text (forecast)
  "FORECAST (see `+datapass--forecast') as a line of text."
  (let ((rate (plist-get forecast :rate)) (days (plist-get forecast :days)))
    (concat (format "  %.2f GB/day  ·  %.0f MB/hour  ·  " rate (* 1000 (/ rate 24.0)))
            (if days
                (propertize (format "%.1f GB last ~%.0f more days (%s)" (plist-get forecast :left) days
                                    (format-time-string "%F" (time-add nil (* days 86400))))
                            'face (cond ((< days 7) 'error) ((< days 14) 'warning) (t 'success)))
              (format "%.1f GB left, hardly any used" (plist-get forecast :left)))
            (format "  ·  %d readings over %.0f days\n"
                    (plist-get forecast :readings) (plist-get forecast :over)))))

(defun +datapass--reachable-p ()
  "Non-nil unless the connection in use is known not to be the mobile one.
datapass.de answers for the connection that asks: from another network it
knows nothing of the plan, and the failure would mark good figures stale."
  (let ((network (+datapass-network)))
    (or (eq network 'unknown) (+datapass-costs-p network))))

(defun +datapass--refresh (&optional then)
  "Fetch data usage asynchronously and update cache + history.
A failed fetch (datapass exits with an error, or prints no data) keeps the
last good numbers but marks them stale: see `+datapass--error'.
THEN is called without arguments when the fetch is over.  On another
network than the mobile one nothing is fetched and THEN isn't called."
  (when (and (executable-find "datapass") (+datapass--reachable-p))
    (let ((buf (generate-new-buffer " *datapass*")))
      (set-process-sentinel
       (start-process "datapass" buf "datapass" "-f" "json")
       (lambda (proc _event)
         (when (memq (process-status proc) '(exit signal))
           (let* ((output (with-current-buffer (process-buffer proc) (buffer-string)))
                  (data (and (zerop (process-exit-status proc)) (+datapass--parse output))))
             (kill-buffer (process-buffer proc))
             (let-alist data
               (if (not (and .percentage .remaining_gb))
                   (+datapass--failed output)
                 (setq +datapass--error nil)
                 ;; Warn on large jump (>2 GB since last check)
                 (when (and +datapass--last-remaining
                            (> (- +datapass--last-remaining .remaining_gb) 2.0))
                   (require '+notify nil t)
                   (when (fboundp '+notify)
                     (+notify "Data usage jump"
                              (format "%.1f GB consumed since last check (%.1f GB remaining)"
                                      (- +datapass--last-remaining .remaining_gb) .remaining_gb)
                              :urgency 'critical)))
                 (setq +datapass--last-remaining .remaining_gb
                       +datapass--cache data
                       +datapass--fetched (current-time))
                 (+datapass--save data)))
             (force-mode-line-update t)
             (when then (funcall then)))))))))

(defun +datapass--failed (output)
  "Remember that the last fetch failed, with OUTPUT's first line as the reason."
  (setq +datapass--error
        (cons (current-time)
              (or (car (split-string (string-trim output) "\n" t)) "no output"))))

(defun +datapass-modeline ()
  "Modeline segment: remaining mobile data.
After a failed fetch the last good number is shown dimmed with a \"?\":
datapass.de's page has no usage figures when the volume is used up, and
datapass then fails, so the old number would otherwise claim data left."
  (let ((err +datapass--error))
    (cond
     ((and +datapass--cache (alist-get 'remaining_gb +datapass--cache))
      (let-alist +datapass--cache
        (let ((face (cond (err 'shadow)
                          ((> .percentage 90) 'error)
                          ((> .percentage 75) 'warning)
                          (t 'success))))
          (propertize (format " %.0fGB%s" .remaining_gb (if err "?" "")) 'face face
                      'help-echo
                      (concat (format "Mobile data: %.1f%% used, %.1f GB remaining"
                                      .percentage .remaining_gb)
                              (when +datapass--fetched
                                (format-time-string " (as of %F %H:%M)" +datapass--fetched))
                              (when err
                                (format "\nStale: the fetch at %s failed: %s"
                                        (format-time-string "%H:%M" (car err)) (cdr err))))))))
     (err (propertize " ?GB" 'face 'shadow
                      'help-echo (format "datapass failed at %s: %s"
                                         (format-time-string "%H:%M" (car err)) (cdr err)))))))

;;;###autoload
(defun +datapass/show ()
  "Show data usage in echo area."
  (interactive)
  (if (not (+datapass--reachable-p))
      (+datapass--say)
    (message "Asking datapass.de…")
    (+datapass--refresh #'+datapass--say)))

(defun +datapass--say ()
  "The last figures of the plan in the echo area."
      (cond
       (+datapass--error
        (message "datapass failed: %s%s" (cdr +datapass--error)
                 (if +datapass--cache
                     (let-alist +datapass--cache
                       (format " (last good: %.1f GB remaining)" .remaining_gb))
                   "")))
       (+datapass--cache
        (let-alist +datapass--cache
          (message "Mobile data: %.1f%% used, %.1f GB remaining (%s, valid until %s)%s"
                   .percentage .remaining_gb .plan_name .valid_until
                   (if (and +datapass--fetched (not (+datapass--reachable-p)))
                       (format-time-string ", as of %F %H:%M" +datapass--fetched)
                     ""))))
       (t (message "datapass: no data yet"))))

;;;; Network interface stats ──────────────────────────────────────────────────

(defun +datapass--net-bytes ()
  "Current (RX . TX) bytes from the network interface, or nil."
  (let ((dir (format "/sys/class/net/%s/statistics" +datapass-net-interface)))
    (when (file-directory-p dir)
      (cons (string-to-number
             (with-temp-buffer (insert-file-contents (expand-file-name "rx_bytes" dir))
                               (string-trim (buffer-string))))
            (string-to-number
             (with-temp-buffer (insert-file-contents (expand-file-name "tx_bytes" dir))
                               (string-trim (buffer-string))))))))

(defun +datapass--human-bytes (bytes)
  "Format BYTES as human-readable string."
  (cond ((>= bytes (* 1024 1024 1024)) (format "%.1f GB" (/ bytes (* 1024.0 1024 1024))))
        ((>= bytes (* 1024 1024))      (format "%.1f MB" (/ bytes (* 1024.0 1024))))
        ((>= bytes 1024)               (format "%.1f KB" (/ bytes 1024.0)))
        (t                             (format "%d B" bytes))))

;;;; Sparklines and bars ──────────────────────────────────────────────────────

(defun +datapass--spark (values)
  "Sparkline string from VALUES (numbers)."
  (let ((mx (apply #'max 1e-9 values)))
    (mapconcat (lambda (v) (string (aref "▁▂▃▄▅▆▇█" (min 7 (floor (* 7.99 (/ (float v) mx)))))))
               values "")))

(defun +datapass--bar (fraction width &optional face)
  "Bar of FRACTION (0–1) of WIDTH columns."
  (let* ((eighths (round (* 8 width (max 0 (min 1 fraction)))))
         (full (/ eighths 8)) (part (% eighths 8)))
    (propertize (concat (make-string full ?█)
                        (if (> part 0) (string (aref " ▏▎▍▌▋▊▉" part)) "")
                        (make-string (max 0 (- width full (if (> part 0) 1 0))) ?\s))
                'face (or face 'success))))

;;;; The dashboard ────────────────────────────────────────────────────────────

(require 'svg)
(defvar +datapass-svg-p nil
  "Whether SVG charts can be rendered, as of the page being drawn.")

(defun +datapass--svg-check ()
  "Find out whether charts can be drawn here.
Not while this file loads: a daemon has no frame then, and the pages had no
charts for as long as it ran."
  (setq +datapass-svg-p (and (display-graphic-p) (image-type-available-p 'svg))))

(defun +datapass--chart-width ()
  "Width for SVG charts, based on window."
  (min 720 (max 400 (* 7 (- (window-width) 4)))))

(defun +datapass--palette ()
  "Theme-aware colors."
  (let ((dark (eq (frame-parameter nil 'background-mode) 'dark)))
    (list :bg (if dark "#1e1e2e" "#fafafa")
          :fg (if dark "#cdd6f4" "#333")
          :a (if dark "#89b4fa" "#1e66f5")
          :b (if dark "#a6e3a1" "#40a02b")
          :c (if dark "#f38ba8" "#d20f39")
          :d (if dark "#fab387" "#fe640b")
          :dim (if dark "#585b70" "#9ca0b0")
          :grid (if dark "#313244" "#e6e9ef"))))

(defun +datapass--insert-svg (svg alt)
  "Insert SVG image with ALT text fallback."
  (insert-image (svg-image svg :ascent 'center) alt)
  (insert "\n"))

(defun +datapass--usage-chart (history)
  "SVG chart: data remaining over time from HISTORY."
  (when (and +datapass-svg-p (>= (length history) 2))
    (let* ((p (+datapass--palette))
           (w (+datapass--chart-width)) (h 180) (left 50) (bottom 24) (top 20)
           (entries (reverse (seq-take history 60)))
           (vals (mapcar (lambda (e) (or (alist-get 'remaining_gb (cdr e)) 0)) entries))
           (total (or (alist-get 'total_gb (cdar history)) 80))
           (plot-h (- h top bottom))
           (n (length vals))
           (bw (/ (float (- w left 10)) (max 1 n)))
           (svg (svg-create w h)))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      ;; Grid lines
      (dolist (frac '(0.25 0.5 0.75))
        (let ((y (- h bottom (* plot-h frac))))
          (svg-line svg left y (- w 5) y :stroke (plist-get p :grid) :stroke-dasharray "2,4")
          (svg-text svg (format "%.0f" (* total frac)) :x 2 :y (+ y 4)
                    :fill (plist-get p :dim) :font-size 10)))
      ;; Area + line
      (let ((points (cl-loop for v in vals for i from 0
                             collect (cons (+ left (* (+ i 0.5) bw))
                                           (- h bottom (* plot-h (/ v total)))))))
        (svg-polygon svg (append (list (cons left (- h bottom)))
                                 points
                                 (list (cons (+ left (* n bw)) (- h bottom))))
                     :fill (plist-get p :a) :fill-opacity 0.2)
        (svg-polyline svg points :fill "none" :stroke (plist-get p :a) :stroke-width 2))
      ;; Labels
      (svg-text svg "GB remaining" :x 2 :y 14 :fill (plist-get p :dim) :font-size 11)
      (svg-text svg (format "%.0fGB" total) :x 2 :y (+ top 4) :fill (plist-get p :dim) :font-size 10)
      (svg-text svg (car (car entries)) :x left :y (- h 4) :fill (plist-get p :dim) :font-size 10)
      (svg-text svg (car (car (last entries))) :x (- w 100) :y (- h 4) :fill (plist-get p :dim) :font-size 10)
      (+datapass--insert-svg svg "[data remaining over time]"))))

(defun +datapass--consumption-chart (history)
  "SVG chart: GB consumed between consecutive readings."
  (when (and +datapass-svg-p (>= (length history) 3))
    (let* ((p (+datapass--palette))
           (w (+datapass--chart-width)) (h 140) (left 50) (bottom 24) (top 20)
           (entries (reverse (seq-take history 60)))
           (deltas (cl-loop for (a b) on entries while b
                            collect (let ((ra (or (alist-get 'remaining_gb (cdr a)) 0))
                                         (rb (or (alist-get 'remaining_gb (cdr b)) 0)))
                                      (max 0 (- ra rb)))))
           (n (length deltas))
           (mx (apply #'max 0.1 deltas))
           (bw (/ (float (- w left 10)) (max 1 n)))
           (plot-h (- h top bottom))
           (svg (svg-create w h)))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      (cl-loop for d in deltas for i from 0
               do (let ((bh (* plot-h (/ d mx))))
                    (svg-rectangle svg (+ left (* i bw) 1) (- h bottom bh) (max 1 (- bw 2)) bh
                                   :fill (if (> d 2) (plist-get p :c) (plist-get p :b))
                                   :fill-opacity 0.8)))
      (svg-text svg "GB consumed per reading (red > 2GB)" :x 2 :y 14 :fill (plist-get p :dim) :font-size 11)
      (svg-text svg (format "max %.1f" mx) :x 2 :y (+ top 4) :fill (plist-get p :dim) :font-size 10)
      (+datapass--insert-svg svg "[consumption per reading]"))))

;;;###autoload
(defun +datapass/dashboard ()
  "Full data usage dashboard: plan, charts, projections, network stats."
  (interactive)
  (+datapass--render-dashboard)
  (pop-to-buffer "*datapass*")
  (+datapass--refresh (lambda ()
                        (when (get-buffer "*datapass*") (+datapass--render-dashboard)))))

(defun +datapass--usage-strip (data)
  "SVG strip: used (left, colored) vs remaining (right, dim)."
  (when +datapass-svg-p
    (let-alist data
      (let* ((p (+datapass--palette))
             (w (+datapass--chart-width)) (h 54)
             (frac (/ .percentage 100.0))
             (used-w (* (- w 2) frac))
             (rem-w (- w 2 used-w))
             (color (cond ((> .percentage 90) (plist-get p :c))
                          ((> .percentage 75) (plist-get p :d))
                          (t (plist-get p :a))))
             (svg (svg-create w h)))
        (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
        ;; Used segment
        (svg-rectangle svg 1 4 (max 1 used-w) 26 :fill color :fill-opacity 0.85 :rx 3)
        (when (> used-w 120)
          (svg-text svg (format "Used %.1f GB (%.0f%%)" .used_gb .percentage)
                    :x 8 :y 22 :fill (plist-get p :bg) :font-size 12 :font-weight "bold"))
        ;; Remaining segment
        (svg-rectangle svg (+ 1 used-w) 4 (max 1 rem-w) 26 :fill (plist-get p :b) :fill-opacity 0.5 :rx 3)
        (when (> rem-w 100)
          (svg-text svg (format "%.1f GB left" .remaining_gb)
                    :x (+ used-w 8) :y 22 :fill (plist-get p :b) :font-size 12 :font-weight "bold"))
        ;; Legend
        (svg-rectangle svg 2 40 10 10 :fill color :rx 2)
        (svg-text svg (format "used %.1f GB" .used_gb) :x 16 :y 49 :fill (plist-get p :dim) :font-size 11)
        (svg-rectangle svg 140 40 10 10 :fill (plist-get p :b) :rx 2)
        (svg-text svg (format "remaining %.1f GB of %.0f GB" .remaining_gb .total_gb)
                  :x 154 :y 49 :fill (plist-get p :dim) :font-size 11)
        (+datapass--insert-svg svg "[used vs remaining]")))))

(defun +datapass--net-strip (net baseline)
  "SVG strip: RX vs TX proportions."
  (when (and +datapass-svg-p net)
    (let* ((p (+datapass--palette))
           (rx (car net)) (tx (cdr net))
           (total (max 1 (+ rx tx)))
           (w (+datapass--chart-width)) (h 54)
           (rx-w (* (- w 2) (/ (float rx) total)))
           (svg (svg-create w h)))
      (svg-rectangle svg 0 0 w h :fill (plist-get p :bg))
      (svg-rectangle svg 1 4 (max 1 rx-w) 26 :fill (plist-get p :b) :fill-opacity 0.8 :rx 3)
      (when (> rx-w 80)
        (svg-text svg (format "↓ RX %s" (+datapass--human-bytes rx))
                  :x 8 :y 22 :fill (plist-get p :bg) :font-size 12 :font-weight "bold"))
      (svg-rectangle svg (+ 1 rx-w) 4 (max 1 (- w 2 rx-w)) 26 :fill (plist-get p :d) :fill-opacity 0.8 :rx 3)
      (when (> (- w rx-w) 80)
        (svg-text svg (format "↑ TX %s" (+datapass--human-bytes tx))
                  :x (+ rx-w 8) :y 22 :fill (plist-get p :bg) :font-size 12 :font-weight "bold"))
      ;; Legend + session rates
      (let ((lx 2))
        (svg-rectangle svg lx 40 10 10 :fill (plist-get p :b) :rx 2)
        (svg-text svg (format "RX %s (%.0f%%)" (+datapass--human-bytes rx) (* 100 (/ (float rx) total)))
                  :x (+ lx 14) :y 49 :fill (plist-get p :dim) :font-size 11)
        (setq lx 180)
        (svg-rectangle svg lx 40 10 10 :fill (plist-get p :d) :rx 2)
        (svg-text svg (format "TX %s (%.0f%%)" (+datapass--human-bytes tx) (* 100 (/ (float tx) total)))
                  :x (+ lx 14) :y 49 :fill (plist-get p :dim) :font-size 11)
        (when baseline
          (setq lx 380)
          (let ((dt (max 1 (- (float-time) (car baseline)))))
            (svg-text svg (format "session: %s/s ↓  %s/s ↑  (%.0f min)"
                                  (+datapass--human-bytes (round (/ (- rx (nth 1 baseline)) dt)))
                                  (+datapass--human-bytes (round (/ (- tx (nth 2 baseline)) dt)))
                                  (/ dt 60.0))
                      :x lx :y 49 :fill (plist-get p :dim) :font-size 11))))
      (+datapass--insert-svg svg "[network RX vs TX]"))))

(defun +datapass--render-dashboard ()
  "Render the datapass dashboard buffer."
  (+datapass--svg-check)
  (let* ((data +datapass--cache)
         (history (+datapass--history))
         (net (+datapass-traffic-total)))
    (with-current-buffer (get-buffer-create "*datapass*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        ;; Title header (like familiar-analytics)
        (insert (propertize "datapass" 'face '(:weight bold :height 1.4 :foreground "#89b4fa"))
                (propertize "  gr refresh · q close" 'face 'shadow)
                "\n\n")

        ;; ── Figures ──
        (if data
            (let-alist data
              (insert (propertize "Figures\n" 'face '(:weight bold :height 1.2))
                      (format "  %s  ·  valid until %s  ·  %.1f of %.0f GB used  ·  "
                              (or .plan_name "?") (or .valid_until "?") .used_gb .total_gb)
                      (propertize (format "%.1f GB remaining" .remaining_gb)
                                  'face (cond ((> .percentage 90) 'error)
                                              ((> .percentage 75) 'warning)
                                              (t 'success)))
                      "\n\n")

              ;; ── Usage strip ──
              (insert (propertize "Plan usage\n" 'face '(:weight bold :height 1.2)))
              (+datapass--usage-strip data)

              ;; ── Projections ──
              (when-let* (((not (eq .is_unlimited t)))
                          (forecast (+datapass--forecast history)))
                (insert "\n" (propertize "Projections\n" 'face '(:weight bold :height 1.2))
                        (+datapass--forecast-text forecast))))
          (insert "  No data yet. Waiting for datapass...\n"))

        ;; ── Network ──
        (insert "\n" (propertize "Traffic over the mobile connection" 'face '(:weight bold :height 1.2))
                (propertize (concat "  " (+datapass-traffic-note)) 'face 'shadow) "\n")
        (+datapass--net-strip net nil)

        ;; ── Charts ──
        (when (>= (length history) 2)
          (insert "\n" (propertize "Data remaining over time\n" 'face '(:weight bold :height 1.2)))
          (+datapass--usage-chart history))
        (when (>= (length history) 3)
          (insert "\n" (propertize "Consumption per reading\n" 'face '(:weight bold :height 1.2)))
          (+datapass--consumption-chart history))

        ;; ── Sparkline ──
        (when (>= (length history) 3)
          (let ((vals (mapcar (lambda (e) (or (alist-get 'remaining_gb (cdr e)) 0))
                              (reverse (seq-take history 40)))))
            (insert "\n  remaining: " (+datapass--spark vals)
                    (format "  (%.1f → %.1f GB, %d readings)\n"
                            (car vals) (car (last vals)) (length vals)))))

        ;; ── History table ──
        (when history
          (insert "\n" (propertize "Recent readings\n" 'face '(:weight bold :height 1.2)))
          (insert "  Timestamp            Used GB   Rem. GB   %Used\n")
          (insert "  ───────────────────  ────────  ────────  ─────\n")
          (dolist (entry (seq-take history 10))
            (let-alist (cdr entry)
              (insert (format "  %-19s  %7.2f   %7.2f   %5.1f%%\n"
                              (car entry) (or .used_gb 0) (or .remaining_gb 0) (or .percentage 0)))))))
      (goto-char (point-min))
      (+datapass-dashboard-mode))))

(defvar +datapass-dashboard-mode-map (make-sparse-keymap))

(define-derived-mode +datapass-dashboard-mode special-mode "Datapass"
  "Mode for the datapass quick dashboard."
  :interactive nil
  (setq buffer-read-only t))

(when (fboundp 'evil-set-initial-state)
  (evil-set-initial-state '+datapass-dashboard-mode 'normal)
  ;; The function, not the macro: this file compiles without evil.
  (evil-define-key* 'normal +datapass-dashboard-mode-map
    "gr" (lambda () (interactive) (+datapass/dashboard))
    "q" #'quit-window))

;; Refresh every 30 min; first fetch at once.  Not in batch (the tests):
;; the real fetch went out to the network from there, and when it came back
;; with figures it cleared the error a test had just provoked (the test
;; then failed on machines where datapass works, and only there).
(when (daemonp)
  ;; One Emacs counts: a second one would count the same bytes again.
  (run-with-idle-timer 5 nil #'+datapass-traffic-start))
(when (and (not noninteractive) (executable-find "datapass"))
  (when (timerp +datapass--timer) (cancel-timer +datapass--timer))
  (+datapass--recall)
  (+datapass--refresh)
  (setq +datapass--timer (run-with-timer 1800 1800 #'+datapass--refresh))
  (unless (member '(:eval (+datapass-modeline)) global-mode-string)
    (push '(:eval (+datapass-modeline)) global-mode-string)))

(autoload '+datapass/analytics (expand-file-name "lisp/+datapass-analytics" doom-user-dir) nil t)
(autoload '+prompt/analytics (expand-file-name "lisp/+prompt-analytics" doom-user-dir) nil t)
(autoload '+prompt/tip (expand-file-name "lisp/+prompt-sessions" doom-user-dir) nil t)
(map! :leader :desc "Prompt analytics" "o l p" #'+prompt/analytics)
;; The instruction file against what the sessions show.  Capital C: "o l c"
;; is the coding agent's menu.
(autoload '+claude-md/analytics (expand-file-name "lisp/+claude-md" doom-user-dir) nil t)
(autoload '+analytics-ask (expand-file-name "lisp/+analytics-ask" doom-user-dir))
(map! :leader :desc "CLAUDE.md analytics" "o l C" #'+claude-md/analytics)
;; Every analytics page behind one key, with the same keys on each (+analytics.el).
(load (expand-file-name "+analytics" (file-name-directory (or load-file-name buffer-file-name))) nil t)
(map! :leader :desc "Analytics: all pages" "o l $" #'+analytics)
;; "analytics" is the illustrated kind (charts, figures), "report" the plain one.
(define-obsolete-function-alias '+datapass/report #'+datapass/analytics "2026-12-05")
(define-obsolete-function-alias '+prompt-analytics/report #'+prompt/analytics "2026-12-05")

(provide '+desktop)
;;; +desktop.el ends here
