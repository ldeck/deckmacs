;;; deckmacs-flake-inputs.el --- Sidebar Inputs footer & *Flake Inputs* view -*- lexical-binding: t; -*-

;;; Commentary:
;; Pure, mtime-cached reader of `~/.config/decknix/hub/flake-inputs.json'
;; (written atomically by `decknix inputs status' / `org.nixos.decknix-flake-status').
;; Renders a compact 1-line `Inputs' footer in `*Agent Sidebar*' (zero
;; subprocesses on paint) and provides an interactive `*Flake Inputs*' buffer
;; (`M-x deckmacs-flake-inputs') for inspecting pinned vs upstream drift and
;; running async `decknix inputs status|update' commands.

;;; Code:

(require 'json)
(require 'subr-x)

(defgroup deckmacs-flake-inputs nil
  "Flake input drift footer and workbench."
  :group 'tools)

(defcustom deckmacs-flake-inputs-file
  (expand-file-name "~/.config/decknix/hub/flake-inputs.json")
  "Path to the flake inputs status JSON feed."
  :type 'file
  :group 'deckmacs-flake-inputs)

(defvar deckmacs-flake-inputs--cache-mtime nil)
(defvar deckmacs-flake-inputs--cache-data nil)

(defun deckmacs-flake-inputs--read (&optional path)
  "Return parsed JSON alist from PATH (default `deckmacs-flake-inputs-file').
Cached by file mtime so sidebar repaints do zero parsing unless updated."
  (let* ((file (or path deckmacs-flake-inputs-file))
         (attrs (and (file-exists-p file) (file-attributes file)))
         (mt (and attrs (file-attribute-modification-time attrs))))
    (cond
     ((null mt)
      (when (equal file deckmacs-flake-inputs-file)
        (setq deckmacs-flake-inputs--cache-mtime nil
              deckmacs-flake-inputs--cache-data nil))
      nil)
     ((and (equal file deckmacs-flake-inputs-file)
           (equal mt deckmacs-flake-inputs--cache-mtime))
      deckmacs-flake-inputs--cache-data)
     (t
      (let ((data (condition-case nil
                      (let ((json-object-type 'alist)
                            (json-array-type 'list)
                            (json-key-type 'symbol))
                        (json-read-file file))
                    (error nil))))
        (when (equal file deckmacs-flake-inputs-file)
          (setq deckmacs-flake-inputs--cache-mtime mt
                deckmacs-flake-inputs--cache-data data))
        data)))))

(defun deckmacs-flake-inputs--summarize (data)
  "Summarize parsed flake-inputs DATA into a plist.
Keys: :total :behind :live-behind :scheduled-behind :updated :behind-names."
  (when (listp data)
    (let* ((items (alist-get 'items data))
           (total (or (alist-get 'total data) (length items)))
           (behind 0)
           (live-behind 0)
           (sched-behind 0)
           (names nil))
      (dolist (it items)
        (let ((state (alist-get 'state it))
              (policy (alist-get 'policy it))
              (name (alist-get 'name it))
              (flake (alist-get 'flake it)))
          (when (equal state "behind")
            (setq behind (1+ behind))
            (cond
             ((equal policy "live") (setq live-behind (1+ live-behind)))
             ((equal policy "scheduled") (setq sched-behind (1+ sched-behind))))
            (push (format "%s/%s (%s)" (or flake "?") (or name "?") (or policy "notify")) names))))
      (list :total total
            :behind behind
            :live-behind live-behind
            :scheduled-behind sched-behind
            :updated (or (alist-get 'updated data) "")
            :behind-names (nreverse names)))))

(defvar deckmacs-flake-inputs--footer-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'deckmacs-flake-inputs)
    (define-key map [mouse-1] #'deckmacs-flake-inputs)
    map)
  "Keymap on the sidebar Inputs footer line.")

(defun deckmacs-flake-inputs-format-footer (data width)
  "Format a compact 1-line Inputs status string from DATA for WIDTH."
  (when-let* ((sum (deckmacs-flake-inputs--summarize data))
              (total (plist-get sum :total)))
    (when (> total 0)
      (let* ((behind (plist-get sum :behind))
             (live-b (plist-get sum :live-behind))
             (sched-b (plist-get sum :scheduled-behind))
             (avail-w (max 24 (or width 48)))
             (lead "  Inputs")
             (detail (cond
                      ((and (> live-b 0) (> sched-b 0))
                       (format " (%d live, %d sched)" live-b sched-b))
                      ((> live-b 0)
                       (format " (%d live)" live-b))
                      ((> sched-b 0)
                       (format " (%d sched)" sched-b))
                      (t "")))
             (right (if (= behind 0)
                        (format "✓ %d current" total)
                      (format "%d behind%s" behind detail)))
             (face (cond
                    ((= behind 0) 'success)
                    ((or (> live-b 0) (> sched-b 0)) 'warning)
                    (t 'font-lock-comment-face)))
             (pad (max 1 (- avail-w (string-width lead) (string-width right))))
             (names (plist-get sum :behind-names))
             (tip (concat
                   (format "Flake inputs: %d/%d behind upstream (updated %s)\n"
                           behind total (plist-get sum :updated))
                   (if names
                       (concat (mapconcat #'identity (seq-take names 8) "\n")
                               (if (> (length names) 8)
                                   (format "\n… +%d more" (- (length names) 8))
                                 "")
                               "\n")
                     "All inputs current.\n")
                   "Click or press RET to open *Flake Inputs*.")))
        (propertize
         (concat (propertize lead 'face 'font-lock-comment-face)
                 (make-string pad ?\s)
                 (propertize right 'face face))
         'mouse-face 'highlight
         'keymap deckmacs-flake-inputs--footer-map
         'deckmacs-flake-inputs-footer t
         'help-echo tip)))))

(defun deckmacs-flake-inputs--short-comp (name)
  "Compact sidebar abbreviation for system component NAME."
  (pcase name
    ("decknix" "dnx")
    ("deckmacs" "dmc")
    ("nc-config" "nc")
    (_ name)))

(defun deckmacs-flake-inputs-format-system-footer (data width)
  "Format a compact 1-line active `decknix'/`deckmacs' version & pending-switch footer.
Accounts for local `[switch.overrides]' pending commits and dirty working trees.  Pure."
  (let ((comps (and (listp data) (alist-get 'active_system data))))
    (when (and (listp comps) (> (length comps) 0))
      (let* ((avail-w (max 24 (or width 48)))
             (lead "  System")
             (any-pending nil)
             (parts nil)
             (tip-lines nil))
        (dolist (c comps)
          (let* ((name (or (alist-get 'name c) "?"))
                 (mode (or (alist-get 'mode c) "locked"))
                 (active (or (alist-get 'active_rev c) "?"))
                 (target (or (alist-get 'target_rev c) active))
                 (pend (or (alist-get 'pending_commits c) 0))
                 (dirty (or (alist-get 'dirty_files c) 0))
                 (behind-orig (or (alist-get 'behind_origin c) 0))
                 (needed (or (eq (alist-get 'switch_needed c) t) (> pend 0) (> dirty 0)))
                 (short-name (deckmacs-flake-inputs--short-comp name))
                 (delta (cond
                         ((and (> pend 0) (> dirty 0)) (format " (+%d*)" pend))
                         ((> pend 0) (format " (+%d)" pend))
                         ((> dirty 0) " (*)")
                         (t ""))))
            (when needed (setq any-pending t))
            (when (or (member name '("decknix" "deckmacs")) needed)
              (push (format "%s %s%s" short-name active delta) parts))
            (push (format "  %-10s [%s] active %s -> %s%s%s%s"
                          name mode active target
                          (if (> pend 0) (format " · +%d pending switch" pend) "")
                          (if (> dirty 0) (format " · %d dirty" dirty) "")
                          (if (> behind-orig 0) (format " · %d behind origin" behind-orig) ""))
                  tip-lines)))
        (let* ((right (concat (mapconcat #'identity (nreverse parts) " · ")
                              (if any-pending "" " ✓")))
               (face (if any-pending 'warning 'success))
               (max-right (max 12 (- avail-w (string-width lead) 1)))
               (right-fit (truncate-string-to-width right max-right nil nil "…"))
               (pad (max 1 (- avail-w (string-width lead) (string-width right-fit))))
               (tip (concat
                     (if any-pending
                         "Pending system changes (run `decknix switch --restart-emacs'):\n"
                       "Active system matches configured checkouts/pins:\n")
                     (mapconcat #'identity (nreverse tip-lines) "\n")
                     "\nClick or press RET to open *Flake Inputs*.")))
          (propertize
           (concat (propertize lead 'face 'font-lock-comment-face)
                   (make-string pad ?\s)
                   (propertize right-fit 'face face))
           'mouse-face 'highlight
           'keymap deckmacs-flake-inputs--footer-map
           'deckmacs-system-version-footer t
           'help-echo tip))))))

(defun deckmacs-flake-inputs-format-workbench-footer (data)
  "Format a clickable 1-line System version & pending-updates footer for custom workbenches.
Shows active `deckmacs' and `decknix' revisions, pending local override/switch
changes (`+N', `*'), and upstream flake input drift (`N inputs behind').  Pure."
  (when (listp data)
    (let* ((comps (alist-get 'active_system data))
           (sum (deckmacs-flake-inputs--summarize data))
           (behind (or (plist-get sum :behind) 0))
           (total (or (plist-get sum :total) 0))
           (any-pending nil)
           (comp-parts nil)
           (tip-lines nil))
      (dolist (c comps)
        (let* ((name (or (alist-get 'name c) "?"))
               (mode (or (alist-get 'mode c) "locked"))
               (active (or (alist-get 'active_rev c) "?"))
               (target (or (alist-get 'target_rev c) active))
               (pend (or (alist-get 'pending_commits c) 0))
               (dirty (or (alist-get 'dirty_files c) 0))
               (behind-o (or (alist-get 'behind_origin c) 0))
               (needed (or (eq (alist-get 'switch_needed c) t) (> pend 0) (> dirty 0)))
               (delta (cond
                       ((and (> pend 0) (> dirty 0)) (format " (+%d*)" pend))
                       ((> pend 0) (format " (+%d)" pend))
                       ((> dirty 0) " (*)")
                       (t ""))))
          (when needed (setq any-pending t))
          (when (or (member name '("deckmacs" "decknix")) needed)
            (push (format "%s %s%s" name active delta) comp-parts))
          (push (format "  %-10s [%s] active %s -> %s%s%s%s"
                        name mode active target
                        (if (> pend 0) (format " · +%d pending switch" pend) "")
                        (if (> dirty 0) (format " · %d dirty" dirty) "")
                        (if (> behind-o 0) (format " · %d behind origin" behind-o) ""))
                tip-lines)))
      (when (or comp-parts (> total 0))
        (let* ((ver-str (if comp-parts
                            (mapconcat #'identity (nreverse comp-parts) " · ")
                          "system"))
               (upd-str (cond
                         ((and any-pending (> behind 0))
                          (format " · %d input%s behind" behind (if (= behind 1) "" "s")))
                         ((> behind 0)
                          (format " · %d input%s behind" behind (if (= behind 1) "" "s")))
                         (any-pending " · switch pending")
                         (t " ✓ · all inputs current")))
               (face (cond
                      (any-pending 'warning)
                      ((> behind 0) 'font-lock-comment-face)
                      (t 'success)))
               (line (concat (propertize "  System: " 'face 'font-lock-comment-face)
                             (propertize (concat ver-str upd-str) 'face face)
                             (propertize "   [RET: *Flake Inputs*]" 'face 'font-lock-comment-face)))
               (tip (concat
                     "Active system & flake input status:\n"
                     (if tip-lines (concat (mapconcat #'identity (nreverse tip-lines) "\n") "\n") "")
                     (format "Upstream flake inputs: %d/%d behind\n" behind total)
                     "Click or press RET on this line to open *Flake Inputs*.")))
          (propertize line
                      'mouse-face 'highlight
                      'keymap deckmacs-flake-inputs--footer-map
                      'deckmacs-workbench-version-footer t
                      'help-echo tip))))))

(defun deckmacs-flake-inputs-insert-workbench-footer ()
  "Insert the clickable System version & updates footer at point (zero subprocesses)."
  (when-let* ((data (deckmacs-flake-inputs--read))
              (line (deckmacs-flake-inputs-format-workbench-footer data)))
    (insert "\n"
            (propertize "────────────────────────────────────────────────────────────────────────\n"
                        'face 'font-lock-comment-face)
            line "\n")))

(defun deckmacs-flake-inputs-render-footer (line-num width)
  "Insert compact System version and Flake Inputs footer lines for WIDTH.  Return LINE-NUM."
  (when-let* ((data (deckmacs-flake-inputs--read)))
    (when-let* ((sys-line (deckmacs-flake-inputs-format-system-footer data width)))
      (insert sys-line "\n")
      (setq line-num (1+ line-num)))
    (when-let* ((line (deckmacs-flake-inputs-format-footer data width)))
      (insert line "\n")
      (setq line-num (1+ line-num))))
  line-num)

(defun deckmacs-flake-inputs--format-status-cell (item)
  "Return (TEXT . FACE) for an input ITEM's status column."
  (let ((state (or (alist-get 'state item) "unknown"))
        (commits (alist-get 'commits_behind item))
        (days (alist-get 'days_behind item))
        (policy (or (alist-get 'policy item) "notify"))
        (note (alist-get 'note item)))
    (cond
     ((equal state "current") (cons "✓ current" 'success))
     ((equal state "offline") (cons (or note "offline") 'font-lock-comment-face))
     ((equal state "error") (cons (or note "error") 'error))
     ((equal state "behind")
      (let* ((txt (cond
                   ((and commits days)
                    (format "+%d commits, %dd behind" commits days))
                   (commits (format "+%d commits" commits))
                   (days (format "%dd behind" days))
                   (t "update available")))
             (txt (if (equal policy "pinned") (concat txt " [pinned]") txt))
             (face (cond
                    ((equal policy "pinned") 'font-lock-comment-face)
                    ((or (equal policy "live") (equal policy "scheduled")) 'warning)
                    (t 'default))))
        (cons txt face)))
     (t (cons (or note state) 'font-lock-comment-face)))))

(defun deckmacs-flake-inputs--run-async (label args)
  "Run `decknix' with ARGS asynchronously; refresh *Flake Inputs* on exit."
  (let ((exe (or (executable-find "decknix") "decknix"))
        (out-buf (get-buffer-create "*decknix-inputs-output*")))
    (with-current-buffer out-buf
      (let ((inhibit-read-only t))
        (erase-buffer)))
    (message "decknix inputs: %s…" label)
    (make-process
     :name (format "decknix-inputs-%s" label)
     :buffer out-buf
     :command (cons exe args)
     :noquery t
     :sentinel
     (lambda (proc _event)
       (when (memq (process-status proc) '(exit signal))
         (setq deckmacs-flake-inputs--cache-mtime nil)
         (when-let* ((buf (get-buffer "*Flake Inputs*")))
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (deckmacs-flake-inputs-refresh-buffer))))
         (if (= (process-exit-status proc) 0)
             (message "decknix inputs: %s complete." label)
           (message "decknix inputs: %s failed (see *decknix-inputs-output*)." label)))))))

(defun deckmacs-flake-inputs-refresh ()
  "Run `decknix inputs status' asynchronously to probe upstream drift."
  (interactive)
  (deckmacs-flake-inputs--run-async "status" '("inputs" "status")))

(defun deckmacs-flake-inputs-update-at-point ()
  "Update the flake input on the current line asynchronously."
  (interactive)
  (let ((flake (get-text-property (point) 'deckmacs-input-flake))
        (name (get-text-property (point) 'deckmacs-input-name))
        (policy (get-text-property (point) 'deckmacs-input-policy)))
    (unless (and flake name)
      (user-error "Move point to an input row first"))
    (when (yes-or-no-p (format "Update %s/%s (%s)?" flake name (or policy "notify")))
      (let ((args (list "inputs" "update" name "--flake" flake)))
        (when (equal policy "live")
          (setq args (append args '("--apply-live"))))
        (deckmacs-flake-inputs--run-async (format "update-%s" name) args)))))

(defun deckmacs-flake-inputs-update-live ()
  "Update all `live' inputs in-place and pre-warm the switch cache."
  (interactive)
  (when (yes-or-no-p "Update all `live' flake inputs in-place and warm switch cache?")
    (deckmacs-flake-inputs--run-async
     "update-live"
     '("inputs" "update" "--policy" "live" "--apply-live" "--warm"))))

(defvar deckmacs-flake-inputs-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'deckmacs-flake-inputs-refresh)
    (define-key map (kbd "u") #'deckmacs-flake-inputs-update-at-point)
    (define-key map (kbd "L") #'deckmacs-flake-inputs-update-live)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `deckmacs-flake-inputs-mode'.")

(define-derived-mode deckmacs-flake-inputs-mode special-mode "Flake-Inputs"
  "Major mode for inspecting and updating Decknix flake inputs."
  (setq truncate-lines t))

(defun deckmacs-flake-inputs-refresh-buffer ()
  "Re-render `*Flake Inputs*' from `deckmacs-flake-inputs-file'."
  (let ((inhibit-read-only t)
        (pt (point))
        (data (deckmacs-flake-inputs--read)))
    (erase-buffer)
    (insert (propertize "Flake Inputs Status" 'face 'bold) "\n")
    (insert (propertize "Keys: [g] refresh upstream   [u] update input at point   [L] update all live   [q] quit"
                        'face 'font-lock-comment-face)
            "\n\n")
    (if (null data)
        (insert (propertize "No flake-inputs.json feed found yet. Press `g' to run `decknix inputs status'.\n"
                            'face 'warning))
      (let* ((items (alist-get 'items data))
             (sum (deckmacs-flake-inputs--summarize data))
             (by-flake (make-hash-table :test 'equal))
             (flake-order nil))
        (insert (format "Updated: %s   Total: %d   Behind: %d\n"
                        (plist-get sum :updated)
                        (plist-get sum :total)
                        (plist-get sum :behind)))
        (when-let* ((comps (alist-get 'active_system data)))
          (insert "\n"
                  (propertize "=== Active System (switch status) ===" 'face 'bold)
                  "\n")
          (insert (propertize
                   (format "  %-14s %-10s %-10s %-10s %s\n"
                           "COMPONENT" "MODE" "ACTIVE" "TARGET" "STATUS")
                   'face 'font-lock-comment-face))
          (dolist (c comps)
            (let* ((name (or (alist-get 'name c) "?"))
                   (mode (or (alist-get 'mode c) "locked"))
                   (active (or (alist-get 'active_rev c) "?"))
                   (target (or (alist-get 'target_rev c) active))
                   (pend (or (alist-get 'pending_commits c) 0))
                   (dirty (or (alist-get 'dirty_files c) 0))
                   (behind-o (or (alist-get 'behind_origin c) 0))
                   (needed (or (eq (alist-get 'switch_needed c) t) (> pend 0) (> dirty 0)))
                   (st-txt (cond
                            ((and (> pend 0) (> dirty 0))
                             (format "+%d commit(s), %d dirty (switch pending)" pend dirty))
                            ((> pend 0)
                             (format "+%d commit(s) pending switch" pend))
                            ((> dirty 0)
                             (format "%d dirty file(s) pending switch" dirty))
                            ((> behind-o 0)
                             (format "✓ active (%d behind origin)" behind-o))
                            (t "✓ active")))
                   (st-face (if needed 'warning 'success)))
              (insert (format "  %-14s %-10s %-10s %-10s " name mode active target))
              (insert (propertize st-txt 'face st-face) "\n"))))
        (dolist (it items)
          (let ((fl (or (alist-get 'flake it) "unknown")))
            (unless (gethash fl by-flake)
              (push fl flake-order))
            (puthash fl (append (gethash fl by-flake) (list it)) by-flake)))
        (dolist (fl (nreverse flake-order))
          (let* ((group (gethash fl by-flake))
                 (fpath (or (alist-get 'flake_path (car group)) "")))
            (insert "\n"
                    (propertize (format "=== %s (%s) ===" fl fpath) 'face 'bold)
                    "\n")
            (insert (propertize
                     (format "  %-24s %-10s %-22s %-22s %s\n"
                             "INPUT" "POLICY" "PINNED" "UPSTREAM" "STATUS")
                     'face 'font-lock-comment-face))
            (dolist (it group)
              (let* ((name (or (alist-get 'name it) "?"))
                     (policy (or (alist-get 'policy it) "notify"))
                     (pinned (string-trim (format "%s %s"
                                                  (or (alist-get 'pinned_date it) "?")
                                                  (or (alist-get 'pinned_rev it) ""))))
                     (upstream (string-trim (format "%s %s"
                                                    (or (alist-get 'upstream_date it) "?")
                                                    (or (alist-get 'upstream_rev it) ""))))
                     (st (deckmacs-flake-inputs--format-status-cell it))
                     (beg (point)))
                (insert (format "  %-24s %-10s %-22s %-22s "
                                name policy pinned upstream))
                (insert (propertize (car st) 'face (cdr st)) "\n")
                (add-text-properties
                 beg (point)
                 (list 'deckmacs-input-flake fl
                       'deckmacs-input-name name
                       'deckmacs-input-policy policy))))))))
    (goto-char (min pt (point-max)))))

;;;###autoload
(defun deckmacs-flake-inputs ()
  "Open the `*Flake Inputs*' status and update workbench."
  (interactive)
  (let ((buf (get-buffer-create "*Flake Inputs*")))
    (with-current-buffer buf
      (deckmacs-flake-inputs-mode)
      (deckmacs-flake-inputs-refresh-buffer))
    (pop-to-buffer buf)))

(provide 'deckmacs-flake-inputs)
;;; deckmacs-flake-inputs.el ends here
