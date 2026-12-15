;;; decknix-perf-hitch.el --- Background hitch profiler -*- lexical-binding: t -*-

;; Author: decknix
;; Maintainer: decknix
;; Package-Requires: ((emacs "29.1"))
;; Keywords: decknix, performance, profiling

;;; Commentary:
;;
;; A lightweight, always-on "hitch" profiler.  As decknix/deckmacs grows,
;; a single slow timer or command can freeze the single-threaded editor
;; for hundreds of ms to seconds (a real example: a header-line counter
;; that did a synchronous filesystem scan on a 2s timer, freezing Emacs
;; for 21s).  This watches for exactly that: it times every `timer-event-
;; handler' invocation and every interactive command, and logs any that
;; exceed `decknix-perf-hitch-threshold' to `*decknix-hitches*' with the
;; responsible function's name.  `decknix-perf-hitch-report' then tallies
;; the log into the worst offenders, so a performance-inhibiting function
;; is named rather than guessed at.
;;
;; Default-on (`decknix-perf-hitch-enable') but cheap -- it only records
;; on the slow tail, and never serializes a closure's captured state
;; (that once produced multi-KB log lines): function labels are bounded.
;; Toggle at runtime with `decknix-perf-hitch-toggle'.

;;; Code:

(require 'cl-lib)

(defgroup decknix-perf-hitch nil
  "Background hitch profiler for decknix."
  :group 'decknix)

(defcustom decknix-perf-hitch-enable t
  "When non-nil, run the background hitch profiler.
Set to nil (and reload / restart) to disable, or toggle at runtime with
`decknix-perf-hitch-toggle'."
  :type 'boolean
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-threshold 0.05
  "Log timers/commands that take at least this many seconds.
Low enough to catch a felt hitch (~50ms), high enough that ordinary
work is not recorded."
  :type 'number
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-keep-lines 800
  "Trim `*decknix-hitches*' back to about this many lines when it grows."
  :type 'integer
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-sleep-wall-ms 15000
  "Wall-clock duration (ms) above which a timer/command is checked for OS sleep."
  :type 'integer
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-sleep-max-cpu-ms 500
  "Maximum CPU run-time (ms) for a long wall-clock jump to count as OS sleep."
  :type 'integer
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-persist-file
  (expand-file-name "~/.local/state/decknix/perf-hitches.jsonl")
  "JSONL file where severe hitches persist across Emacs restarts.
Set to nil to disable disk persistence."
  :type '(choice (const :tag "Disabled" nil) file)
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-persist-threshold-ms 500
  "Minimum hitch duration (ms) to append to `decknix-perf-hitch-persist-file'."
  :type 'integer
  :group 'decknix-perf-hitch)

(defcustom decknix-perf-hitch-persist-max-bytes (* 2 1024 1024)
  "Rotate `decknix-perf-hitch-persist-file' to `.1' when it exceeds this size."
  :type 'integer
  :group 'decknix-perf-hitch)

(defvar decknix--perf-hitch-cmd-start nil)
(defvar decknix--perf-hitch-cmd-cpu-start nil)
(defvar decknix--perf-hitch-cmd-gc-start nil)
(defvar decknix--perf-hitch-cmd-gcs-start nil)
(defvar decknix--perf-hitch-active nil
  "Non-nil while the profiler's advice/hooks are installed.")

(defun decknix--perf-hitch-sleep-jump-p (wall-ms cpu-ms)
  "Return non-nil when WALL-MS is an OS sleep jump rather than an Emacs hitch.
A timer or command on the stack across macOS lid-close sleep sees wall-clock
jump by minutes while Emacs consumed almost no CPU time (`get-internal-run-time').
Pure."
  (and (>= wall-ms decknix-perf-hitch-sleep-wall-ms)
       (numberp cpu-ms)
       (< cpu-ms decknix-perf-hitch-sleep-max-cpu-ms)))

(defun decknix--perf-hitch-fn-label (fn)
  "Return a compact, SAFE label for FN (never serialises a closure).
A symbol yields its name; anything else is printed with `print-length'
and `print-level' bound low and truncated, so a timer whose function is
a closure capturing large state cannot produce a multi-KB log line."
  (cond ((null fn) "nil")
        ((symbolp fn) (symbol-name fn))
        (t (let ((print-length 3) (print-level 2))
             (truncate-string-to-width
              (condition-case nil (format "%S" fn) (error "closure"))
              70 nil nil "…")))))

(defun decknix--perf-hitch-timer-label (timer)
  "Return a bounded human-readable label for TIMER, hinting args for closures."
  (let* ((fn (ignore-errors (timer--function timer)))
         (base (decknix--perf-hitch-fn-label fn)))
    (if (symbolp fn)
        base
      (let* ((targs (ignore-errors (timer--args timer)))
             (hint (cl-loop for a in targs
                            when (and (bufferp a) (buffer-live-p a))
                            return (format "buf:%s" (buffer-name a))
                            when (and (symbolp a) a (not (booleanp a)))
                            return (symbol-name a))))
        (if hint
            (truncate-string-to-width (format "%s (%s)" base hint) 78 nil nil "…")
          base)))))

(defun decknix--perf-hitch-persist (label ms cpu-ms gc-ms gcs)
  "Append one JSONL record for a severe hitch to `decknix-perf-hitch-persist-file'.
Never signals or blocks Emacs if the filesystem is unavailable."
  (when (and decknix-perf-hitch-persist-file
             (>= ms decknix-perf-hitch-persist-threshold-ms))
    (ignore-errors
      (let ((dir (file-name-directory decknix-perf-hitch-persist-file)))
        (when (and dir (not (file-directory-p dir)))
          (make-directory dir t)))
      (when (file-exists-p decknix-perf-hitch-persist-file)
        (let ((sz (file-attribute-size (file-attributes decknix-perf-hitch-persist-file))))
          (when (and (integerp sz) (>= sz decknix-perf-hitch-persist-max-bytes))
            (rename-file decknix-perf-hitch-persist-file
                         (concat decknix-perf-hitch-persist-file ".1") t))))
      (let ((line (concat
                   (json-serialize
                    `((ts . ,(format-time-string "%Y-%m-%dT%H:%M:%S%z"))
                      (ms . ,(round ms))
                      (cpu_ms . ,(if (numberp cpu-ms) (round cpu-ms) 0))
                      (gc_ms . ,(if (numberp gc-ms) (round gc-ms) 0))
                      (gcs . ,(or gcs 0))
                      (label . ,label)
                      (buf . ,(buffer-name (current-buffer)))))
                   "\n"))
            (write-region-inhibit-fsync t))
        (write-region line nil decknix-perf-hitch-persist-file t 'silent)))))

(defun decknix--perf-hitch-log (label ms &optional cpu-ms gc-ms gcs)
  "Append a hitch of MS milliseconds for LABEL to `*decknix-hitches*'.
When GC-MS >= 20ms, appends an inline `[gc Xms/N]' suffix (stripped during
tally grouping) and persists severe hitches to `decknix-perf-hitch-persist-file'."
  (let ((gc-note (if (and (numberp gc-ms) (>= gc-ms 20))
                     (format " [gc %.0fms/%d]" gc-ms (or gcs 0))
                   "")))
    (with-current-buffer (get-buffer-create "*decknix-hitches*")
      (goto-char (point-max))
      (insert (format "%s %6.0fms  %s%s\n"
                      (format-time-string "%H:%M:%S.%3N") ms label gc-note))
      (when (> (line-number-at-pos) (+ decknix-perf-hitch-keep-lines 200))
        (goto-char (point-min))
        (forward-line 200)
        (delete-region (point-min) (point))))
    (decknix--perf-hitch-persist label ms cpu-ms gc-ms gcs)))

(defun decknix--perf-hitch-timer-advice (orig &rest args)
  "Around-advice for `timer-event-handler' that logs slow timers."
  (let ((t0 (float-time))
        (cpu0 (get-internal-run-time))
        (gc0 gc-elapsed)
        (gcs0 gcs-done))
    (unwind-protect (apply orig args)
      (let ((ms (* 1000 (- (float-time) t0)))
            (cpu-ms (* 1000 (float-time (time-subtract (get-internal-run-time) cpu0))))
            (gc-ms (* 1000 (- gc-elapsed gc0)))
            (gcs (- gcs-done gcs0)))
        (when (and (>= ms (* 1000 decknix-perf-hitch-threshold))
                   (not (decknix--perf-hitch-sleep-jump-p ms cpu-ms)))
          (decknix--perf-hitch-log
           (format "TIMER %s" (decknix--perf-hitch-timer-label (car args)))
           ms cpu-ms gc-ms gcs))))))

(defun decknix--perf-hitch-pre ()
  (setq decknix--perf-hitch-cmd-start (float-time)
        decknix--perf-hitch-cmd-cpu-start (get-internal-run-time)
        decknix--perf-hitch-cmd-gc-start gc-elapsed
        decknix--perf-hitch-cmd-gcs-start gcs-done))

(defun decknix--perf-hitch-post ()
  (when (and decknix--perf-hitch-cmd-start this-command)
    (let ((ms (* 1000 (- (float-time) decknix--perf-hitch-cmd-start)))
          (cpu-ms (and decknix--perf-hitch-cmd-cpu-start
                       (* 1000 (float-time
                                (time-subtract (get-internal-run-time)
                                               decknix--perf-hitch-cmd-cpu-start)))))
          (gc-ms (and decknix--perf-hitch-cmd-gc-start
                      (* 1000 (- gc-elapsed decknix--perf-hitch-cmd-gc-start))))
          (gcs (and decknix--perf-hitch-cmd-gcs-start
                    (- gcs-done decknix--perf-hitch-cmd-gcs-start))))
      (when (and (>= ms (* 1000 decknix-perf-hitch-threshold))
                 (not (decknix--perf-hitch-sleep-jump-p ms cpu-ms)))
        (decknix--perf-hitch-log
         (format "CMD %s" (decknix--perf-hitch-fn-label this-command))
         ms cpu-ms gc-ms gcs)))))

(defun decknix-perf-hitch-start ()
  "Start the background hitch profiler (idempotent)."
  (interactive)
  (unless decknix--perf-hitch-active
    (advice-add 'timer-event-handler :around #'decknix--perf-hitch-timer-advice)
    (add-hook 'pre-command-hook #'decknix--perf-hitch-pre)
    (add-hook 'post-command-hook #'decknix--perf-hitch-post)
    (setq decknix--perf-hitch-active t))
  (when (called-interactively-p 'interactive)
    (message "decknix hitch profiler ON (threshold %.0fms → *decknix-hitches*)"
             (* 1000 decknix-perf-hitch-threshold))))

(defun decknix-perf-hitch-stop ()
  "Stop the background hitch profiler."
  (interactive)
  (advice-remove 'timer-event-handler #'decknix--perf-hitch-timer-advice)
  (remove-hook 'pre-command-hook #'decknix--perf-hitch-pre)
  (remove-hook 'post-command-hook #'decknix--perf-hitch-post)
  (setq decknix--perf-hitch-active nil)
  (when (called-interactively-p 'interactive)
    (message "decknix hitch profiler OFF")))

(defun decknix-perf-hitch-toggle ()
  "Toggle the background hitch profiler."
  (interactive)
  (if decknix--perf-hitch-active
      (decknix-perf-hitch-stop)
    (decknix-perf-hitch-start))
  (message "decknix hitch profiler %s" (if decknix--perf-hitch-active "ON" "OFF")))

(defun decknix--perf-hitch-tally ()
  "Return an alist (LABEL . (COUNT TOTAL-MS MAX-MS)) from the hitch log."
  (let ((counts (make-hash-table :test 'equal)))
    (when (get-buffer "*decknix-hitches*")
      (with-current-buffer "*decknix-hitches*"
        (save-excursion
          (goto-char (point-min))
          (while (not (eobp))
            (let ((l (buffer-substring-no-properties
                      (line-beginning-position) (line-end-position))))
              (when (string-match "\\([0-9]+\\)ms  \\(.*\\)\\'" l)
                (let* ((ms (string-to-number (match-string 1 l)))
                       (raw-k (match-string 2 l))
                       (k (replace-regexp-in-string " \\[gc [0-9]+ms/[0-9]+\\]\\'" "" raw-k))
                       (v (gethash k counts (list 0 0 0))))
                  (puthash k (list (1+ (nth 0 v))
                                   (+ (nth 1 v) ms)
                                   (max (nth 2 v) ms))
                           counts))))
            (forward-line 1)))))
    (let (rows)
      (maphash (lambda (k v) (push (cons k v) rows)) counts)
      rows)))

(defun decknix-perf-hitch-report ()
  "Show the worst hitches (by total time) in `*decknix-hitch-report*'."
  (interactive)
  (let ((rows (sort (decknix--perf-hitch-tally)
                    (lambda (a b) (> (nth 1 (cdr a)) (nth 1 (cdr b)))))))
    (with-current-buffer (get-buffer-create "*decknix-hitch-report*")
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "%-8s %-5s %-8s  %s\n" "total" "n" "max" "function")
                (format "%-8s %-5s %-8s  %s\n" "-----" "-" "---" "--------"))
        (if (null rows)
            (insert "(no hitches recorded yet)\n")
          (dolist (r rows)
            (insert (format "%-6dms %-5d %-6dms  %s\n"
                            (nth 1 (cdr r)) (nth 0 (cdr r)) (nth 2 (cdr r))
                            (car r))))))
      (special-mode)
      (display-buffer (current-buffer)))))

(provide 'decknix-perf-hitch)
;;; decknix-perf-hitch.el ends here
