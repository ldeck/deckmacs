;;; deckmacs-agent-coordinator.el --- Coordinator & Engine-Pool Modes, Lane Drill-down, and Message Log -*- lexical-binding: t; -*-

;; Author: deckmacs
;; Maintainer: deckmacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: agent, coordinator, lanes, engine, dispatch

;;; Commentary:
;;
;; Makes any interactive `agent-shell' session toggleable into a Coordinator
;; (`deckmacs-coordinator-mode', `C-c s M' or `C-c s C m'), accompanied by an
;; Engine Pool configuration (`deckmacs-coordinator-engine-mode', `C-c s E' or
;; `C-c s C e') that defines which engine tiers (`v8', `vtx', `v12', `v6',
;; `cdx', `loc') and how many cylinders / lanes (`:max-lanes', `:warm-lanes')
;; the coordinator drives.
;;
;; Visual & interactive capabilities:
;;   1. Header-line badges (`deckmacs-coordinator-header-badge'):
;;      - Coordinator sessions show `👑 COORD [active/max cyl · engines]'
;;      - Coordinated lane sessions show `⛓ LANE NN → <coordinator>'
;;   2. Drilling into underlying engine lanes from a coordinator:
;;      - `C-c s J' / `C-c s C l' (`deckmacs-coordinator-jump-to-lane'):
;;        completion picker over the coordinator's lanes (showing slot, engine
;;        badge, status, and tags) to jump straight to a lane.
;;      - `C-c s T' / `C-c s C t' (`deckmacs-coordinator-tile-lanes'):
;;        split/tile the frame into a grid of the coordinator's live lanes
;;        (toggle back to the coordinator alone when already tiled or with `C-u').
;;      - `C-c s ^' / `C-c s C ^' (`deckmacs-coordinator-up-to-coordinator'):
;;        from any lane under coordination, jump back to its parent coordinator.
;;   3. Message Queue & Log viewer (`*Coordinator Messages*', `C-c s m' / `C-c s C q'):
;;      - Displays pending/inflight dispatch requests, per-buffer held compose
;;        queues, and recent dispatch receipts + answered tails between the
;;        coordinator and its lanes, with `f' to filter to a specific lane,
;;        `RET' to inspect full reply tail, and `j' to jump to the lane.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defgroup deckmacs-coordinator nil
  "Coordinator mode, engine-pool configuration, and lane drill-down."
  :group 'tools)

(defface deckmacs-coordinator-badge-face
  '((t :foreground "#e0af68" :weight bold))
  "Face for the `👑 COORD' badge in a coordinator session's header-line."
  :group 'deckmacs-coordinator)

(defface deckmacs-coordinator-lane-badge-face
  '((t :foreground "#7dcfff" :weight bold))
  "Face for the `⛓ LANE' badge in a coordinated lane session's header-line."
  :group 'deckmacs-coordinator)

(defcustom deckmacs-coordinator-default-engines '("v8" "vtx")
  "Default engine tiers available to a coordinator's lane pool.
Common tiers:
  `v12'  Claude Opus 5.5 (deep architecture / review)
  `v10'  Claude Fable 5.2
  `v8'   Claude Sonnet 5.5 (workhorse implementation)
  `v6'   Claude Haiku 5.5 (fast triage)
  `vtx'  Gemini 4 Neon on Vertex AI (uncapped ADC pool)
  `cdx'  OpenAI Codex
  `loc'  Local llama-server (:11480)"
  :type '(repeat string)
  :group 'deckmacs-coordinator)

(defcustom deckmacs-coordinator-default-max-lanes 8
  "Default maximum number of concurrent lane cylinders for a coordinator.
Nil means unbounded dynamic scaling."
  :type '(choice integer (const :tag "Unbounded" nil))
  :group 'deckmacs-coordinator)

(defcustom deckmacs-coordinator-default-warm-lanes 4
  "Default number of warm idle lanes retained before idle reaping."
  :type 'integer
  :group 'deckmacs-coordinator)

(defconst deckmacs-coordinator-engine-presets
  '(("v8 (Sonnet workhorse)"            . ("v8"))
    ("v8+vtx (Sonnet + Vertex Neon)"    . ("v8" "vtx"))
    ("v12+v8 (Opus + Sonnet)"           . ("v12" "v8"))
    ("vtx (Vertex Neon uncapped)"       . ("vtx"))
    ("v8+vtx+loc (Hybrid cloud+local)"  . ("v8" "vtx" "loc"))
    ("all (v12, v8, v6, vtx, cdx, loc)" . ("v12" "v8" "v6" "vtx" "cdx" "loc")))
  "Named presets for `deckmacs-coordinator-engine-configure'.")

(defvar-local deckmacs-coordinator--engine-spec nil
  "Buffer-local engine pool plist for a coordinator buffer:
`(:engines LIST :max-lanes INT-OR-NIL :warm-lanes INT)'.")

(defcustom deckmacs-coordinator-state-file
  (expand-file-name "decknix/coordinators.json"
                    (or (getenv "XDG_STATE_HOME")
                        (expand-file-name ".local/state" "~")))
  "JSON file persisting per-conversation coordinator mode and engine pool specs across restarts."
  :type '(choice file (const :tag "Disable persistence" nil))
  :group 'deckmacs-coordinator)

(defvar deckmacs-coordinator--state-cache nil
  "Cons `(MTIME . ALIST)' cached from `deckmacs-coordinator-state-file'.")

(defvar-local deckmacs-coordinator--saved-window-config nil
  "Saved window configuration before `deckmacs-coordinator-tile-lanes'.")

(defvar-local deckmacs-coordinator--explicitly-disabled nil
  "Non-nil when `deckmacs-coordinator-mode' was explicitly turned off in this buffer.")

;; Forward declarations
(defvar shell-maker--busy)
(defvar decknix--agent-turn-automated-sender)
(defvar decknix--agent-turn-auto-updates-count)
(defvar decknix--agent-conv-key)
(defvar decknix-agent-dispatch-warm-lanes)
(declare-function agent-shell-buffers "agent-shell" ())
(declare-function decknix--agent-tags-for-buffer "decknix-agent-tags-read" (buffer))
(declare-function decknix--agent-buffer-session-id "decknix-agent-session-broker" (buffer))
(declare-function decknix-agent-dispatch-last-delivered "decknix-agent-dispatch" (sid))
(declare-function decknix--header-update "decknix-agent-header" ())
(declare-function decknix--hub-paint-sidebar "decknix-hub-sidebar-paint" (&optional force))

;; ── Per-Coordinator State Persistence ────────────────────────────────

(defun deckmacs-coordinator--state-key (buf)
  "Return persistence key for BUF (conversation key if known, else nil for temp buffers)."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (or (and (boundp 'decknix--agent-conv-key)
               (stringp decknix--agent-conv-key)
               (not (string-empty-p decknix--agent-conv-key))
               decknix--agent-conv-key)
          (let ((name (buffer-name buf)))
            (when (and (stringp name) (string-prefix-p "*" name) (not (string-prefix-p " *" name)))
              name))))))

(defun deckmacs-coordinator--read-state-store ()
  "Return parsed hash-table from `deckmacs-coordinator-state-file', mtime-cached."
  (when (and deckmacs-coordinator-state-file
             (file-readable-p deckmacs-coordinator-state-file))
    (let* ((attrs (file-attributes deckmacs-coordinator-state-file))
           (mtime (and attrs (file-attribute-modification-time attrs))))
      (if (and deckmacs-coordinator--state-cache
               (equal mtime (car deckmacs-coordinator--state-cache)))
          (cdr deckmacs-coordinator--state-cache)
        (let ((parsed (ignore-errors
                        (with-temp-buffer
                          (insert-file-contents deckmacs-coordinator-state-file)
                          (json-parse-buffer :object-type 'hash-table :array-type 'array
                                             :null-object :null :false-object :false)))))
          (setq deckmacs-coordinator--state-cache (cons mtime parsed))
          parsed)))))

(defun deckmacs-coordinator--save-state (&optional buffer)
  "Persist coordinator mode and engine pool spec for BUFFER atomically."
  (let* ((buf (or buffer (current-buffer)))
         (key (and deckmacs-coordinator-state-file
                   (deckmacs-coordinator--state-key buf))))
    (when key
      (let* ((prev (deckmacs-coordinator--read-state-store))
             (store (if (hash-table-p prev)
                        (copy-hash-table prev)
                      (make-hash-table :test 'equal)))
             (enabled (with-current-buffer buf
                        (and (bound-and-true-p deckmacs-coordinator-mode) t)))
             (spec (deckmacs-coordinator-engine-spec buf))
             (entry (make-hash-table :test 'equal)))
        (puthash "enabled" (if enabled t :false) entry)
        (puthash "engines" (vconcat (or (plist-get spec :engines) '("v8"))) entry)
        (puthash "max_lanes" (or (plist-get spec :max-lanes) :null) entry)
        (puthash "warm_lanes" (or (plist-get spec :warm-lanes)
                                  deckmacs-coordinator-default-warm-lanes)
                 entry)
        (puthash key entry store)
        (ignore-errors
          (make-directory (file-name-directory deckmacs-coordinator-state-file) t)
          (let ((tmp (concat deckmacs-coordinator-state-file ".tmp")))
            (with-temp-file tmp
              (insert (json-serialize store :null-object :null :false-object :false) "\n"))
            (rename-file tmp deckmacs-coordinator-state-file t)
            (setq deckmacs-coordinator--state-cache nil)))))))

(defun deckmacs-coordinator--sync-global-warm-lanes ()
  "Sync global `decknix-agent-dispatch-warm-lanes' to the sum of active coordinators' warm pools."
  (when (boundp 'decknix-agent-dispatch-warm-lanes)
    (let* ((all-bufs (if (fboundp 'agent-shell-buffers)
                         (agent-shell-buffers)
                       (buffer-list)))
           (coords (seq-filter (lambda (b)
                                 (and (buffer-live-p b)
                                      (buffer-local-value 'deckmacs-coordinator-mode b)))
                               all-bufs))
           (total (apply #'+
                         (mapcar (lambda (b)
                                   (or (plist-get (deckmacs-coordinator-engine-spec b) :warm-lanes)
                                       deckmacs-coordinator-default-warm-lanes))
                                 coords))))
      (when (> total 0)
        (setq decknix-agent-dispatch-warm-lanes
              (max deckmacs-coordinator-default-warm-lanes total))))))

;; ── Engine Pool Mode & Configuration ─────────────────────────────────

(defun deckmacs-coordinator-engine-spec (&optional buffer)
  "Return the engine pool spec plist for BUFFER (default `current-buffer')."
  (with-current-buffer (or buffer (current-buffer))
    (or deckmacs-coordinator--engine-spec
        (list :engines deckmacs-coordinator-default-engines
              :max-lanes deckmacs-coordinator-default-max-lanes
              :warm-lanes deckmacs-coordinator-default-warm-lanes))))

(defun deckmacs-coordinator-engine-summary (&optional buffer active-count)
  "Return a compact summary string like `6/8 cyl · v8+vtx' for BUFFER.  Pure."
  (let* ((spec (deckmacs-coordinator-engine-spec buffer))
         (engines (or (plist-get spec :engines) '("v8")))
         (max-l (plist-get spec :max-lanes))
         (eng-str (string-join engines "+"))
         (cyl-str (cond
                   ((and (numberp active-count) (numberp max-l))
                    (format "%d/%d cyl" active-count max-l))
                   ((numberp active-count)
                    (format "%d cyl" active-count))
                   ((numberp max-l)
                    (format "≤%d cyl" max-l))
                   (t "dyn cyl"))))
    (format "%s · %s" cyl-str eng-str)))

;;;###autoload
(define-minor-mode deckmacs-coordinator-engine-mode
  "Accompanying minor mode governing a coordinator's engine pool and cylinder cap."
  :lighter nil
  (when (and deckmacs-coordinator-engine-mode
             (null deckmacs-coordinator--engine-spec))
    (setq deckmacs-coordinator--engine-spec
          (list :engines deckmacs-coordinator-default-engines
                :max-lanes deckmacs-coordinator-default-max-lanes
                :warm-lanes deckmacs-coordinator-default-warm-lanes))))

;;;###autoload
(defun deckmacs-coordinator-engine-configure (&optional engines max-lanes warm-lanes)
  "Configure the engine pool (ENGINES, MAX-LANES cylinders, WARM-LANES) for the current coordinator."
  (interactive
   (let* ((preset-choice (completing-read
                          "Engine pool preset (or type comma-separated tiers): "
                          (mapcar #'car deckmacs-coordinator-engine-presets)
                          nil nil))
          (preset (cdr (assoc preset-choice deckmacs-coordinator-engine-presets)))
          (engs (or preset
                    (split-string preset-choice "[, +]+" t "[ \t]+")))
          (max-str (read-string
                    (format "Max concurrent lanes/cylinders (blank for unbounded, default %s): "
                            (or deckmacs-coordinator-default-max-lanes "unbounded"))
                    (if deckmacs-coordinator-default-max-lanes
                        (number-to-string deckmacs-coordinator-default-max-lanes)
                      "")))
          (max-l (if (string-empty-p (string-trim max-str))
                     nil
                   (max 1 (string-to-number max-str))))
          (warm (read-number "Warm idle lanes to retain: "
                             (or deckmacs-coordinator-default-warm-lanes 4))))
     (list engs max-l warm)))
  (setq deckmacs-coordinator--engine-spec
        (list :engines (or engines '("v8"))
              :max-lanes max-lanes
              :warm-lanes (or warm-lanes 4)))
  (deckmacs-coordinator-engine-mode 1)
  (unless (bound-and-true-p deckmacs-coordinator-mode)
    (deckmacs-coordinator-mode 1))
  (deckmacs-coordinator--sync-global-warm-lanes)
  (deckmacs-coordinator--save-state (current-buffer))
  (when (fboundp 'decknix--header-update)
    (ignore-errors (decknix--header-update)))
  (when (fboundp 'decknix--hub-paint-sidebar)
    (ignore-errors (decknix--hub-paint-sidebar t)))
  (message "Coordinator engine pool: %s"
           (deckmacs-coordinator-engine-summary (current-buffer))))

;; ── Coordinator Minor Mode & Lane Discovery ──────────────────────────

(defun deckmacs-coordinator--tagged-p (&optional buffer)
  "Return non-nil when BUFFER carries the `coordinator' tag or buffer name."
  (let ((buf (or buffer (current-buffer))))
    (and (buffer-live-p buf)
         (with-current-buffer buf
           (or (let ((tags (and (fboundp 'decknix--agent-tags-for-buffer)
                                (ignore-errors (decknix--agent-tags-for-buffer buf)))))
                 (and (member "coordinator" tags) t))
               (and (string-match-p "\\bcoordinator\\b" (buffer-name buf)) t))))))

(defun deckmacs-coordinator-maybe-auto-enable (&optional buffer)
  "Auto-enable `deckmacs-coordinator-mode' on BUFFER from persisted state or `coordinator' tag."
  (let ((buf (or buffer (current-buffer))))
    (when (and (buffer-live-p buf)
               (with-current-buffer buf
                 (and (not (bound-and-true-p deckmacs-coordinator-mode))
                      (not deckmacs-coordinator--explicitly-disabled))))
      (let* ((key (deckmacs-coordinator--state-key buf))
             (store (and key (deckmacs-coordinator--read-state-store)))
             (saved (and (hash-table-p store) (gethash key store)))
             (saved-enabled (and (hash-table-p saved) (gethash "enabled" saved))))
        (cond
         ((eq saved-enabled :false)
          (with-current-buffer buf
            (setq deckmacs-coordinator--explicitly-disabled t)))
         ((or (eq saved-enabled t)
              (deckmacs-coordinator--tagged-p buf))
          (with-current-buffer buf
            (when (hash-table-p saved)
              (let ((engs (gethash "engines" saved))
                    (maxl (gethash "max_lanes" saved))
                    (warm (gethash "warm_lanes" saved)))
                (setq deckmacs-coordinator--engine-spec
                      (list :engines (or (and engs (append engs nil))
                                         deckmacs-coordinator-default-engines)
                            :max-lanes (and (numberp maxl) maxl)
                            :warm-lanes (or (and (numberp warm) warm)
                                            deckmacs-coordinator-default-warm-lanes)))))
            (setq deckmacs-coordinator-mode t
                  deckmacs-coordinator-quiet-mode deckmacs-coordinator-quiet-default)
            (deckmacs-coordinator-engine-mode 1)
            (deckmacs-coordinator--sync-global-warm-lanes)
            (run-with-idle-timer 0 nil #'deckmacs-coordinator-quiet-refresh buf))))))))

(defun deckmacs-coordinator-buffer-p (&optional buffer)
  "Return non-nil when `deckmacs-coordinator-mode' is active in BUFFER.
Auto-enables the mode first if BUFFER is tagged `coordinator' and was not
explicitly disabled by the user."
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (deckmacs-coordinator-maybe-auto-enable buf)
      (with-current-buffer buf
        (bound-and-true-p deckmacs-coordinator-mode)))))

(defun deckmacs-coordinator-sidebar-label (short-name &optional buffer)
  "Format SHORT-NAME for `*Agent Sidebar*'.
When `deckmacs-coordinator-mode' is active in BUFFER, replaces the
`coordinator' tag segment with `👑 ' (e.g. `coordinator/hx/us' -> `👑 hx/us').
When inactive, returns SHORT-NAME with the `coordinator' tag preserved."
  (if (and buffer (deckmacs-coordinator-buffer-p buffer))
      (let* ((segs (split-string (or short-name "") "/" t))
             (rest (seq-remove (lambda (s) (equal (downcase s) "coordinator")) segs))
             (crown (propertize "👑" 'face 'deckmacs-coordinator-badge-face)))
        (if rest
            (concat crown " " (string-join rest "/"))
          crown))
    short-name))

(defun deckmacs-coordinator--lane-code-from-tags-or-name (tags name)
  "Extract short lane code (e.g. \"05\") from TAGS or buffer NAME, or nil.  Pure."
  (let ((tag-hit (seq-find (lambda (tg)
                             (and (stringp tg)
                                  (string-match "\\`lane-0*\\([0-9]+\\)\\'" tg)))
                           tags)))
    (cond
     (tag-hit
      (string-match "\\`lane-0*\\([0-9]+\\)\\'" tag-hit)
      (format "%02d" (string-to-number (match-string 1 tag-hit))))
     ((and (stringp name)
           (string-match "\\blane-0*\\([0-9]+\\)\\b" name))
      (format "%02d" (string-to-number (match-string 1 name))))
     (t nil))))

(defun deckmacs-coordinator--scope-tags (buf)
  "Return non-role scope tags for BUF (excluding `coordinator' and `lane-*')."
  (let ((tags (and (fboundp 'decknix--agent-tags-for-buffer)
                   (ignore-errors (decknix--agent-tags-for-buffer buf)))))
    (seq-remove (lambda (tg)
                  (or (equal tg "coordinator")
                      (string-match-p "\\`lane-[0-9]+\\'" tg)))
                tags)))

(defun deckmacs-coordinator--observed-owner (lane-buf coords)
  "Return the coordinator in COORDS that last dispatched a message to LANE-BUF, or nil."
  (when (and (fboundp 'decknix--agent-buffer-session-id)
             (fboundp 'decknix-agent-dispatch-last-delivered))
    (when-let* ((lsid (ignore-errors (decknix--agent-buffer-session-id lane-buf)))
                (last (ignore-errors (decknix-agent-dispatch-last-delivered lsid)))
                (from-id (plist-get last :from)))
      (seq-find (lambda (c)
                  (equal from-id (ignore-errors (decknix--agent-buffer-session-id c))))
                coords))))

(defun deckmacs-coordinator--best-owner-for (lane-buf coords)
  "Return the single coordinator in COORDS owning LANE-BUF, or nil.
Precedence:
  1. Observed last dispatch sender in COORDS.
  2. Unique coordinator in COORDS with highest non-zero scope-tag overlap.
  3. Only when there is a single coordinator and either side has no scope tags,
     match by shared workspace (never steals tagged lanes across distinct scopes)."
  (when (and (buffer-live-p lane-buf) coords)
    (or (deckmacs-coordinator--observed-owner lane-buf coords)
        (let* ((lscope (deckmacs-coordinator--scope-tags lane-buf))
               (lws (with-current-buffer lane-buf
                      (and (boundp 'decknix--agent-session-workspace)
                           decknix--agent-session-workspace)))
               (scored
                (delq nil
                      (mapcar (lambda (c)
                                (let* ((cscope (deckmacs-coordinator--scope-tags c))
                                       (overlap (length (seq-intersection lscope cscope))))
                                  (when (> overlap 0)
                                    (cons c overlap))))
                              coords)))
               (best (if scored (apply #'max (mapcar #'cdr scored)) 0))
               (top (and (> best 0)
                         (seq-filter (lambda (x) (= (cdr x) best)) scored))))
          (cond
           ((= (length top) 1) (caar top))
           ((and (= (length coords) 1)
                 (or (null lscope)
                     (null (deckmacs-coordinator--scope-tags (car coords)))))
            (let ((cws (with-current-buffer (car coords)
                         (and (boundp 'decknix--agent-session-workspace)
                              decknix--agent-session-workspace))))
              (when (or (null lws) (null cws)
                        (equal (directory-file-name lws) (directory-file-name cws)))
                (car coords))))
           (t nil))))))

(defun deckmacs-coordinator-lanes-for (&optional coord-buffer)
  "Return a sorted list of live lane plists belonging strictly to COORD-BUFFER.
Each entry is `(:buffer BUF :name STR :code STR :status STR :engine STR :tags LIST)'."
  (let* ((cbuf (or coord-buffer (current-buffer)))
         (all-bufs (if (fboundp 'agent-shell-buffers)
                       (agent-shell-buffers)
                     (seq-filter (lambda (b)
                                   (with-current-buffer b
                                     (derived-mode-p 'agent-shell-mode)))
                                 (buffer-list))))
         (coords (cl-adjoin cbuf (seq-filter #'deckmacs-coordinator-buffer-p all-bufs)))
         (lanes nil))
    (dolist (b all-bufs)
      (when (and (buffer-live-p b)
                 (not (eq b cbuf))
                 (not (deckmacs-coordinator-buffer-p b)))
        (let* ((tags (and (fboundp 'decknix--agent-tags-for-buffer)
                          (ignore-errors (decknix--agent-tags-for-buffer b))))
               (code (deckmacs-coordinator--lane-code-from-tags-or-name tags (buffer-name b))))
          (when (and code (eq cbuf (deckmacs-coordinator--best-owner-for b coords)))
            (let ((status (with-current-buffer b
                            (if (fboundp 'decknix--header-detect-status)
                                (ignore-errors (decknix--header-detect-status))
                              "ready")))
                  (eng (if (fboundp 'decknix--layout-session-engine-badge)
                           (ignore-errors
                             (decknix--layout-session-engine-badge
                              (list (buffer-name b) tags)))
                         nil)))
              (push (list :buffer b
                          :name (buffer-name b)
                          :code code
                          :status (or status "ready")
                          :engine (or eng "v8")
                          :tags tags)
                    lanes))))))
    (sort lanes (lambda (a b)
                  (string< (or (plist-get a :code) "99")
                           (or (plist-get b :code) "99"))))))

(defun deckmacs-coordinator-parent-for (&optional lane-buffer)
  "Return the parent coordinator buffer for LANE-BUFFER, or nil."
  (let* ((lbuf (or lane-buffer (current-buffer)))
         (tags (and (fboundp 'decknix--agent-tags-for-buffer)
                    (ignore-errors (decknix--agent-tags-for-buffer lbuf))))
         (code (deckmacs-coordinator--lane-code-from-tags-or-name tags (buffer-name lbuf))))
    (when code
      (let* ((all-bufs (if (fboundp 'agent-shell-buffers)
                           (agent-shell-buffers)
                         (buffer-list)))
             (coords (seq-filter #'deckmacs-coordinator-buffer-p all-bufs)))
        (deckmacs-coordinator--best-owner-for lbuf coords)))))

(defun deckmacs-coordinator--short-buffer-label (buf)
  "Return short label for BUF without `*Claude: ' wrapper."
  (let ((n (buffer-name buf)))
    (replace-regexp-in-string
     "\\`\\*\\(?:Claude\\|Pi\\|Auggie\\): \\|\\*\\'" "" n)))

(defun deckmacs-coordinator-header-badge (&optional buffer)
  "Return a propertized header-line badge for BUFFER when it is a coordinator or coordinated lane."
  (let ((buf (or buffer (current-buffer))))
    (cond
     ((deckmacs-coordinator-buffer-p buf)
      (let* ((lanes (deckmacs-coordinator-lanes-for buf))
             (summary (deckmacs-coordinator-engine-summary buf (length lanes)))
             (auto-in-flight (and (boundp 'decknix--agent-turn-automated-sender)
                                  (buffer-local-value 'decknix--agent-turn-automated-sender buf)))
             (auto-count (or (and (boundp 'decknix--agent-turn-auto-updates-count)
                                  (buffer-local-value 'decknix--agent-turn-auto-updates-count buf))
                             0))
             (quiet-on (buffer-local-value 'deckmacs-coordinator-quiet-mode buf))
             (activity
              (cond
               (auto-in-flight
                (propertize (format " · ⛓ %s…" auto-in-flight)
                            'face '(:foreground "#7dcfff" :weight bold)))
               ((> auto-count 0)
                (propertize (format " · ⛓ %d auto%s"
                                    auto-count
                                    (if quiet-on " (C-c s z)" ""))
                            'face 'font-lock-comment-face))
               (t ""))))
        (concat
         (propertize (format "👑 COORD [%s]" summary)
                     'face 'deckmacs-coordinator-badge-face
                     'help-echo "Coordinator mode active (C-c s M toggle · C-c s z quiet fold · C-c s J jump lane · C-c s T tile lanes · C-c s E engine pool · C-c s m message log)")
         activity)))
     (t
      (let* ((tags (and (fboundp 'decknix--agent-tags-for-buffer)
                        (ignore-errors (decknix--agent-tags-for-buffer buf))))
             (code (deckmacs-coordinator--lane-code-from-tags-or-name tags (buffer-name buf)))
             (parent (and code (deckmacs-coordinator-parent-for buf))))
        (when code
          (propertize
           (format "⛓ LANE %s%s"
                   code
                   (if parent
                       (format " → %s" (deckmacs-coordinator--short-buffer-label parent))
                     ""))
           'face 'deckmacs-coordinator-lane-badge-face
           'help-echo "Coordinated lane (C-c s ^ jump to parent coordinator · C-c s m message log)")))))))

;; ── Interactive Lane Drill-Down & Tiling Commands ────────────────────

;;;###autoload
(defun deckmacs-coordinator-jump-to-lane ()
  "Prompt for a lane belonging to this coordinator (or the parent coordinator) and jump to it."
  (interactive)
  (let* ((coord (if (deckmacs-coordinator-buffer-p (current-buffer))
                    (current-buffer)
                  (or (deckmacs-coordinator-parent-for (current-buffer))
                      (current-buffer))))
         (lanes (deckmacs-coordinator-lanes-for coord)))
    (unless lanes
      (user-error "No live lanes found for %s" (buffer-name coord)))
    (let* ((cands
            (mapcar
             (lambda (l)
               (cons (format "[%s] %-4s %-9s %s"
                             (plist-get l :code)
                             (or (plist-get l :engine) "v8")
                             (or (plist-get l :status) "ready")
                             (deckmacs-coordinator--short-buffer-label (plist-get l :buffer)))
                     (plist-get l :buffer)))
             lanes))
           (choice (completing-read
                    (format "Jump to lane (%s): " (deckmacs-coordinator--short-buffer-label coord))
                    (mapcar #'car cands) nil t))
           (target (cdr (assoc choice cands))))
      (when (and target (buffer-live-p target))
        (pop-to-buffer-same-window target)))))

;;;###autoload
(defun deckmacs-coordinator-up-to-coordinator ()
  "Jump from a coordinated lane buffer back to its parent coordinator buffer."
  (interactive)
  (if-let* ((parent (deckmacs-coordinator-parent-for (current-buffer))))
      (pop-to-buffer-same-window parent)
    (let ((coords (seq-filter #'deckmacs-coordinator-buffer-p (buffer-list))))
      (cond
       ((= 1 (length coords))
        (pop-to-buffer-same-window (car coords)))
       ((> (length coords) 1)
        (let* ((names (mapcar #'buffer-name coords))
               (pick (completing-read "Coordinator buffer: " names nil t)))
          (pop-to-buffer-same-window (get-buffer pick))))
       (t (user-error "No live coordinator buffer found"))))))

;;;###autoload
(defun deckmacs-coordinator-tile-lanes (&optional restore)
  "Split the current frame to display all live lanes of this coordinator side-by-side.
When called again while tiled (or with prefix arg RESTORE), restores the single coordinator window."
  (interactive "P")
  (let* ((coord (if (deckmacs-coordinator-buffer-p (current-buffer))
                    (current-buffer)
                  (or (deckmacs-coordinator-parent-for (current-buffer))
                      (current-buffer))))
         (lanes (deckmacs-coordinator-lanes-for coord)))
    (if (or restore
            (with-current-buffer coord deckmacs-coordinator--saved-window-config))
        (let ((saved (with-current-buffer coord deckmacs-coordinator--saved-window-config)))
          (with-current-buffer coord
            (setq deckmacs-coordinator--saved-window-config nil))
          (if (window-configuration-p saved)
              (set-window-configuration saved)
            (delete-other-windows)
            (switch-to-buffer coord))
          (message "Restored coordinator view"))
      (unless lanes
        (user-error "No live lanes to tile for %s" (buffer-name coord)))
      (with-current-buffer coord
        (setq deckmacs-coordinator--saved-window-config (current-window-configuration)))
      (delete-other-windows)
      (switch-to-buffer coord)
      (let* ((shown (seq-take lanes 6))
             (wins (list (selected-window))))
        (dolist (lane shown)
          (let ((new-win (split-window (car (last wins)) nil 'below)))
            (set-window-buffer new-win (plist-get lane :buffer))
            (setq wins (append wins (list new-win)))))
        (balance-windows)
        (message "Tiled coordinator + %d lane%s (press C-c s T again to restore)"
                 (length shown) (if (= (length shown) 1) "" "s"))))))

;; ── Coordinator <-> Lane Message Log & Queue Viewer ──────────────────

(defvar-local deckmacs-coordinator-messages--coord-buffer nil
  "Coordinator buffer associated with `*Coordinator Messages*'.")

(defvar-local deckmacs-coordinator-messages--lane-filter nil
  "Optional lane code filter (e.g. \"05\") in `*Coordinator Messages*'.")

(defun deckmacs-coordinator--read-json-file (path)
  "Read JSON file at PATH as an alist, or nil on error."
  (when (file-readable-p path)
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents path)
        (json-parse-buffer :object-type 'alist :array-type 'list
                           :null-object nil :false-object nil)))))

(defun deckmacs-coordinator-collect-messages (&optional coord-buffer lane-filter max-receipts)
  "Collect queued and recent dispatch messages for COORD-BUFFER and its lanes.
Returns `(:queued LIST :history LIST)'."
  (let* ((cbuf (or coord-buffer (current-buffer)))
         (lanes (and (buffer-live-p cbuf) (deckmacs-coordinator-lanes-for cbuf)))
         (relevant-names
          (cons (buffer-name cbuf)
                (mapcar (lambda (l) (plist-get l :name)) lanes)))
         (dispatch-dir (if (boundp 'decknix-agent-dispatch-dir)
                           decknix-agent-dispatch-dir
                         (expand-file-name "decknix/agent-dispatch"
                                           (or (getenv "XDG_STATE_HOME") "~/.local/state"))))
         (queued nil)
         (history nil))
    ;; 1. In-buffer held compose queues across coordinator + lanes
    (dolist (b (cons cbuf (mapcar (lambda (l) (plist-get l :buffer)) lanes)))
      (when (buffer-live-p b)
        (let ((q (with-current-buffer b
                   (bound-and-true-p decknix--compose-queued-prompt)))
              (held (with-current-buffer b
                      (bound-and-true-p decknix--compose-queue-held))))
          (when (and (stringp q) (not (string-empty-p (string-trim q))))
            (push (list :stage (if held "held" "queued")
                        :target (buffer-name b)
                        :summary (truncate-string-to-width
                                  (replace-regexp-in-string "[\n\t]+" " " (string-trim q))
                                  72 nil nil "…")
                        :full q)
                  queued)))))
    ;; 2. Pending & inflight files in agent-dispatch
    (dolist (sub '("pending" "inflight"))
      (let ((dir (expand-file-name sub dispatch-dir)))
        (when (file-directory-p dir)
          (dolist (f (directory-files dir t "\\.json\\'"))
            (when-let* ((data (deckmacs-coordinator--read-json-file f)))
              (let ((prompt (or (alist-get 'prompt data) ""))
                    (from (or (alist-get 'from_name data) (alist-get 'from data) "cli"))
                    (kind (or (alist-get 'kind data) (alist-get 'when data) "send")))
                (push (list :stage sub
                            :from from
                            :kind kind
                            :target (or (alist-get 'expect_buffer data)
                                        (alist-get 'session_id data)
                                        "?")
                            :summary (truncate-string-to-width
                                      (replace-regexp-in-string "[\n\t]+" " " (string-trim prompt))
                                      72 nil nil "…")
                            :full prompt)
                      queued)))))))
    ;; 3. Recent receipts + answered tails
    (let ((rdir (expand-file-name "receipts" dispatch-dir)))
      (when (file-directory-p rdir)
        (let* ((files (seq-remove
                       (lambda (f)
                         (or (string-suffix-p ".answered.json" f)
                             (string-suffix-p ".spawned.json" f)))
                       (directory-files rdir t "\\.json\\'")))
               (sorted (seq-take
                        (sort files
                              (lambda (a b)
                                (time-less-p
                                 (file-attribute-modification-time (file-attributes b))
                                 (file-attribute-modification-time (file-attributes a)))))
                        (or max-receipts 40))))
          (dolist (f sorted)
            (when-let* ((rec (deckmacs-coordinator--read-json-file f)))
              (let* ((id (alist-get 'id rec))
                     (target (or (alist-get 'buffer rec)
                                 (alist-get 'session_id rec)
                                 "?"))
                     (ans-file (and id (expand-file-name (concat id ".answered.json") rdir)))
                     (ans (and ans-file (deckmacs-coordinator--read-json-file ans-file)))
                     (tail (and ans (alist-get 'tail ans)))
                     (at (or (alist-get 'at rec) 0))
                     (state (if ans "answered" (or (alist-get 'state rec) "?")))
                     (code (deckmacs-coordinator--lane-code-from-tags-or-name nil target)))
                (when (and (or (null relevant-names)
                               (member target relevant-names)
                               (string-match-p "lane-\\|coordinator" target))
                           (or (null lane-filter)
                               (equal code lane-filter)))
                  (push (list :id id
                              :at at
                              :target target
                              :code code
                              :state state
                              :prompt-len (alist-get 'prompt_len rec)
                              :tail tail)
                        history))))))))
    (list :queued (nreverse queued)
          :history (nreverse history))))

(defun deckmacs-coordinator-messages-render (coord-name data &optional lane-filter)
  "Render `*Coordinator Messages*' buffer text for COORD-NAME and DATA.  Pure."
  (let ((queued (plist-get data :queued))
        (history (plist-get data :history)))
    (concat
     (propertize (format "Coordinator Message Queue & Log: %s%s\n\n"
                         coord-name
                         (if lane-filter (format "  [filter: lane-%s]" lane-filter) ""))
                 'face '(:weight bold :height 1.05))
     (propertize "━━ Queued / In-Flight (" 'face '(:inherit font-lock-keyword-face :weight bold))
     (propertize (number-to-string (length queued)) 'face 'bold)
     (propertize ")\n" 'face '(:inherit font-lock-keyword-face :weight bold))
     (if (null queued)
         "  (no messages queued or in flight)\n\n"
       (concat
        (mapconcat
         (lambda (q)
           (format "  %-9s %-28s %s\n"
                   (propertize (format "[%s]" (plist-get q :stage)) 'face 'warning)
                   (or (plist-get q :target) "?")
                   (or (plist-get q :summary) "")))
         queued "")
        "\n"))
     (propertize "━━ Recent Dispatches & Replies (" 'face '(:inherit font-lock-keyword-face :weight bold))
     (propertize (number-to-string (length history)) 'face 'bold)
     (propertize ")\n" 'face '(:inherit font-lock-keyword-face :weight bold))
     (if (null history)
         "  (no matching dispatch receipts)\n"
       (mapconcat
        (lambda (h)
          (let* ((ts (format-time-string "%H:%M:%S" (seconds-to-time (or (plist-get h :at) 0))))
                 (st (or (plist-get h :state) "?"))
                 (st-face (pcase st
                            ("answered" 'success)
                            ("accepted" 'font-lock-function-name-face)
                            ((or "rejected" "expired") 'error)
                            (_ 'shadow)))
                 (target (replace-regexp-in-string
                          "\\`\\*\\(?:Claude\\|Pi\\|Auggie\\): \\|\\*\\'" ""
                          (or (plist-get h :target) "?")))
                 (tail (string-trim (or (plist-get h :tail) "")))
                 (first-line (if (string-empty-p tail)
                                 (format "(%s chars dispatched)" (or (plist-get h :prompt-len) 0))
                               (truncate-string-to-width
                                (replace-regexp-in-string "[\n\t]+" " " tail)
                                68 nil nil "…"))))
            (propertize
             (format "  %s  %-10s %-22s %s\n"
                     (propertize ts 'face 'font-lock-comment-face)
                     (propertize st 'face st-face)
                     (propertize target 'face 'bold)
                     (propertize first-line 'face 'shadow))
             'deckmacs-coord-msg h)))
        history "")))))

(defun deckmacs-coordinator-messages-refresh ()
  "Refresh `*Coordinator Messages*' buffer."
  (interactive)
  (let* ((cbuf (or deckmacs-coordinator-messages--coord-buffer (current-buffer)))
         (filter deckmacs-coordinator-messages--lane-filter)
         (data (deckmacs-coordinator-collect-messages cbuf filter))
         (inhibit-read-only t)
         (line (line-number-at-pos)))
    (erase-buffer)
    (insert (deckmacs-coordinator-messages-render
             (deckmacs-coordinator--short-buffer-label cbuf)
             data
             filter))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun deckmacs-coordinator-messages-filter-lane ()
  "Toggle or set a lane code filter (e.g. \"05\") in `*Coordinator Messages*'."
  (interactive)
  (if deckmacs-coordinator-messages--lane-filter
      (progn
        (setq deckmacs-coordinator-messages--lane-filter nil)
        (deckmacs-coordinator-messages-refresh)
        (message "Cleared lane filter"))
    (let ((code (read-string "Filter by lane number (e.g. 05, blank for all): ")))
      (setq deckmacs-coordinator-messages--lane-filter
            (if (string-empty-p (string-trim code))
                nil
              (format "%02d" (string-to-number code))))
      (deckmacs-coordinator-messages-refresh))))

(defun deckmacs-coordinator-messages-inspect-at-point ()
  "Show the full reply tail for the message row at point, or jump to its target buffer."
  (interactive)
  (if-let* ((msg (get-text-property (line-beginning-position) 'deckmacs-coord-msg)))
      (let ((tail (plist-get msg :tail))
            (target (plist-get msg :target)))
        (if (and tail (not (string-empty-p (string-trim tail))))
            (let ((buf (get-buffer-create "*Coordinator Message Detail*")))
              (with-current-buffer buf
                (let ((inhibit-read-only t))
                  (erase-buffer)
                  (insert (propertize (format "Target: %s\nState:  %s\n\n"
                                              target (plist-get msg :state))
                                      'face 'bold)
                          tail "\n")
                  (goto-char (point-min))
                  (special-mode)))
              (pop-to-buffer buf))
          (when-let ((tbuf (get-buffer target)))
            (pop-to-buffer tbuf))))
    (user-error "No message row at point")))

(defun deckmacs-coordinator-messages-jump-target ()
  "Jump to the target lane buffer for the message row at point."
  (interactive)
  (if-let* ((msg (get-text-property (line-beginning-position) 'deckmacs-coord-msg))
            (target (plist-get msg :target))
            (tbuf (get-buffer target)))
      (pop-to-buffer tbuf)
    (user-error "Target buffer is not live")))

(defvar deckmacs-coordinator-messages-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'deckmacs-coordinator-messages-inspect-at-point)
    (define-key map (kbd "j") #'deckmacs-coordinator-messages-jump-target)
    (define-key map (kbd "f") #'deckmacs-coordinator-messages-filter-lane)
    (define-key map (kbd "g") #'deckmacs-coordinator-messages-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `deckmacs-coordinator-messages-mode'.")

(define-derived-mode deckmacs-coordinator-messages-mode special-mode "CoordMsgs"
  "Major mode for viewing coordinator <-> lane message queues and logs.
\\{deckmacs-coordinator-messages-mode-map}"
  (setq truncate-lines t
        header-line-format
        " Coordinator Messages   RET inspect reply · j jump to lane · f filter lane · g refresh · q quit")
  (buffer-disable-undo))

;;;###autoload
(defun deckmacs-coordinator-messages ()
  "Open `*Coordinator Messages*' for the current coordinator (or parent coordinator)."
  (interactive)
  (let* ((coord (if (deckmacs-coordinator-buffer-p (current-buffer))
                    (current-buffer)
                  (or (deckmacs-coordinator-parent-for (current-buffer))
                      (current-buffer))))
         (buf (get-buffer-create
               (format "*Coordinator Messages: %s*"
                       (deckmacs-coordinator--short-buffer-label coord)))))
    (with-current-buffer buf
      (unless (derived-mode-p 'deckmacs-coordinator-messages-mode)
        (deckmacs-coordinator-messages-mode))
      (setq deckmacs-coordinator-messages--coord-buffer coord)
      (deckmacs-coordinator-messages-refresh))
    (pop-to-buffer buf)
    buf))

;; ── Quiet Coordinator Mode: In-Buffer Folding of Automated Chatter ───

(defface deckmacs-coordinator-auto-fold-face
  '((t :inherit font-lock-comment-face :box (:line-width (-1 . -1) :color "#3b4261")))
  "Face for folded automated inter-agent turn chips in a coordinator buffer."
  :group 'deckmacs-coordinator)

(defface deckmacs-coordinator-auto-escalated-face
  '((t :foreground "#e0af68" :weight semi-bold))
  "Face for the folded trigger prefix above an escalated human-facing summary."
  :group 'deckmacs-coordinator)

(defcustom deckmacs-coordinator-quiet-default t
  "When non-nil, enable quiet folding of automated lane/router turns in coordinator buffers."
  :type 'boolean
  :group 'deckmacs-coordinator)

(defvar-local deckmacs-coordinator-quiet-mode nil
  "When non-nil, automated inter-agent turns in this coordinator buffer are folded.")

(defvar-local deckmacs-coordinator--expanded-ids nil
  "List of automated turn/cluster keys manually expanded by the user.")

(defconst deckmacs-coordinator--prompt-regexp
  "^[A-Za-z0-9._-]+> "
  "Regexp matching the start of any agent-shell prompt line.")

(defconst deckmacs-coordinator--auto-prompt-regexp
  "^[A-Za-z0-9._-]+> \\[decknix \\(?:message\\|spawn\\) \\([0-9a-f]+\\) from \\([^];\n]+\\)"
  "Regexp matching the start of an automated `[decknix message/spawn ...]' turn.")

(defun deckmacs-coordinator--clean-sender (raw)
  "Normalise RAW sender from `[decknix message ... from RAW]' into a short label.  Pure."
  (let ((s (string-trim (or raw "auto"))))
    (cond
     ((string-match "\\(lane-[0-9]+\\)" s) (match-string 1 s))
     ((string-match-p "outside process" s) "router")
     (t (replace-regexp-in-string "\\`\\*\\(?:Claude\\|Pi\\|Auggie\\): \\|\\*\\'" "" s)))))

(defun deckmacs-coordinator--turn-significant-p (text)
  "Return non-nil when automated turn TEXT escalates a decision/question to the human.  Pure."
  (let ((case-fold-search t))
    (and (not (string-match-p "\\[auto-handled\\]" text))
         (or (string-match-p "^CHOOSE ONE\\b" text)
             (string-match-p "\\bNEEDS YOU\\b" text)
             (string-match-p "Reply with the number" text)
             (string-match-p "awaiting human approval" text))
         t)))

(defun deckmacs-coordinator--extract-summary (text sender)
  "Extract a compact 1-line digest from automated turn TEXT sent by SENDER.  Pure."
  (let ((clean
         (cond
          ((string-match "\\[auto-handled\\][ \t]*\\([^\n]+\\)" text)
           (match-string 1 text))
          ((string-match "\\[router:[ \t]*\\([^]\n]+\\)\\][ \t]*\\([^\n]+\\)" text)
           (format "%s: %s" (match-string 1 text) (match-string 2 text)))
          ((string-match "\\[decknix lane receipt\\][ \t]*\\([^\n]+\\)" text)
           (match-string 1 text))
          ((string-match "^\\[decknix [^]\n]+\\]\n\\([^\n]+\\)" text)
           (match-string 1 text))
          (t (format "update from %s" sender)))))
    (truncate-string-to-width (string-trim (replace-regexp-in-string "[ \t\n]+" " " clean))
                              54 nil nil "…")))

(defun deckmacs-coordinator--significant-body-start (start end)
  "Find buffer position where the coordinator's human-facing reply begins inside START..END.
Returns position right after the last fenced/tool block (or incoming prompt), or nil."
  (save-excursion
    (goto-char end)
    (let ((last-fence (and (re-search-backward "^```[ \t]*$" start t)
                           (line-end-position)))
          (choose-pos (progn
                        (goto-char start)
                        (when (re-search-forward "^CHOOSE ONE\\b\\|\\bNEEDS YOU\\b" end t)
                          (match-beginning 0)))))
      (cond
       ((and last-fence (< last-fence end)
             (or (null choose-pos) (< last-fence choose-pos)))
        (goto-char last-fence)
        (forward-line 1)
        (skip-chars-forward " \t\n")
        (and (< (point) end) (point)))
       (t
        ;; Skip past the incoming `[decknix message ...]' paragraph
        (goto-char start)
        (if (re-search-forward "\n\n" end t)
            (progn (skip-chars-forward " \t\n") (and (< (point) end) (point)))
          nil))))))

(defun deckmacs-coordinator--scan-auto-turns (&optional buffer)
  "Scan BUFFER for completed automated turns.
Returns a list of plists `(:id :sender :start :end :body-start :tools :significant :summary)'."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (goto-char (point-min))
      (let ((turns nil))
        (while (re-search-forward deckmacs-coordinator--auto-prompt-regexp nil t)
          (let* ((tstart (line-beginning-position))
                 (id (match-string-no-properties 1))
                 (sender (deckmacs-coordinator--clean-sender (match-string-no-properties 2)))
                 (search-from (line-end-position))
                 (next-prompt (save-excursion
                                (goto-char search-from)
                                (when (re-search-forward deckmacs-coordinator--prompt-regexp nil t)
                                  (line-beginning-position))))
                 (tend (or next-prompt (point-max))))
            ;; Only fold completed turns (or if a subsequent prompt exists, or idle)
            (when (or next-prompt (not (bound-and-true-p shell-maker--busy)))
              (let* ((txt (buffer-substring-no-properties tstart tend))
                     (tools (let ((cnt 0) (pos 0))
                              (while (string-match "^▶ " txt pos)
                                (setq cnt (1+ cnt) pos (match-end 0)))
                              cnt))
                     (sig (deckmacs-coordinator--turn-significant-p txt))
                     (bstart (and sig (deckmacs-coordinator--significant-body-start tstart tend)))
                     (summary (deckmacs-coordinator--extract-summary txt sender)))
                (push (list :id id
                            :sender sender
                            :start tstart
                            :end tend
                            :body-start bstart
                            :tools tools
                            :significant sig
                            :summary summary)
                      turns)))
            (goto-char (max (1+ search-from) tend))))
        (nreverse turns)))))

(defun deckmacs-coordinator--cluster-auto-turns (turns)
  "Group consecutive routine turns in TURNS into clusters; keep significant turns standalone.  Pure."
  (let ((out nil)
        (cur-routine nil))
    (cl-flet ((flush-routine ()
                (when cur-routine
                  (let ((group (nreverse cur-routine)))
                    (push (list :kind 'routine
                                :id (plist-get (car group) :id)
                                :start (plist-get (car group) :start)
                                :end (plist-get (car (last group)) :end)
                                :turns group)
                          out))
                  (setq cur-routine nil))))
      (dolist (tk turns)
        (let* ((prev-end (and cur-routine (plist-get (car cur-routine) :end)))
               (adjacent (and prev-end (<= (abs (- (plist-get tk :start) prev-end)) 2))))
          (if (plist-get tk :significant)
              (progn
                (flush-routine)
                (push (list :kind 'significant
                            :id (plist-get tk :id)
                            :start (plist-get tk :start)
                            :end (or (plist-get tk :body-start) (plist-get tk :end))
                            :turns (list tk))
                      out))
            (unless adjacent
              (flush-routine))
            (push tk cur-routine))))
      (flush-routine))
    (nreverse out)))

(defun deckmacs-coordinator--fold-label (cluster)
  "Return the compact 1-line display string for folded CLUSTER.  Pure."
  (let* ((kind (plist-get cluster :kind))
         (turns (plist-get cluster :turns))
         (n (length turns))
         (tools (apply #'+ (mapcar (lambda (tk) (or (plist-get tk :tools) 0)) turns)))
         (tool-str (if (> tools 0) (format " · %d tool%s" tools (if (= tools 1) "" "s")) "")))
    (cond
     ((eq kind 'significant)
      (let* ((tk (car turns))
             (sender (plist-get tk :sender))
             (sum (plist-get tk :summary)))
        (propertize
         (format "▸ ⛓ triggered by %s (%s%s)  [TAB details]\n" sender sum tool-str)
         'face 'deckmacs-coordinator-auto-escalated-face)))
     ((= n 1)
      (let* ((tk (car turns))
             (sender (plist-get tk :sender))
             (sum (plist-get tk :summary)))
        (propertize
         (format "▸ ⛓ %s → coord: %s%s  [TAB expand]\n" sender sum tool-str)
         'face 'deckmacs-coordinator-auto-fold-face)))
     (t
      (let ((senders (delete-dups (mapcar (lambda (tk) (plist-get tk :sender)) turns))))
        (propertize
         (format "▸ ⛓ %d automated turns (%s%s)  [TAB expand · C-c s m log]\n"
                 n (string-join (seq-take senders 4) ", ") tool-str)
         'face 'deckmacs-coordinator-auto-fold-face))))))

(defun deckmacs-coordinator--clear-quiet-overlays (&optional buffer)
  "Remove all quiet-folding overlays in BUFFER."
  (with-current-buffer (or buffer (current-buffer))
    (remove-overlays (point-min) (point-max) 'deckmacs-coordinator-fold t)))

(defun deckmacs-coordinator--apply-overlay-state (ov expanded)
  "Show or hide overlay OV according to EXPANDED."
  (let ((label (overlay-get ov 'deckmacs-fold-label)))
    (overlay-put ov 'deckmacs-expanded expanded)
    (if expanded
        (progn
          (overlay-put ov 'display nil)
          (overlay-put ov 'before-string
                       (propertize "▾ ⛓ automated turn (TAB to collapse)\n"
                                   'face 'font-lock-comment-face)))
      (overlay-put ov 'before-string nil)
      (overlay-put ov 'display label))))

(defvar deckmacs-coordinator-fold-overlay-map
  (let ((map (make-sparse-keymap)))
    (define-key map [mouse-1] #'deckmacs-coordinator-quiet-toggle-at-mouse)
    (define-key map (kbd "RET") #'deckmacs-coordinator-quiet-toggle-at-point)
    map)
  "Keymap active on folded automated-turn overlays.")

(defun deckmacs-coordinator-quiet-toggle-at-mouse (event)
  "Toggle the folded automated-turn overlay clicked by mouse EVENT."
  (interactive "e")
  (mouse-set-point event)
  (deckmacs-coordinator-quiet-toggle-at-point))

;;;###autoload
(defun deckmacs-coordinator-quiet-toggle-at-point ()
  "Toggle expansion of any coordinator automated-turn overlay at point.
Returns non-nil if an overlay was toggled, nil otherwise."
  (interactive)
  (let ((ov (seq-find (lambda (o) (overlay-get o 'deckmacs-coordinator-fold))
                      (overlays-at (point)))))
    (when ov
      (let* ((id (overlay-get ov 'deckmacs-fold-id))
             (now-exp (not (overlay-get ov 'deckmacs-expanded))))
        (if now-exp
            (cl-pushnew id deckmacs-coordinator--expanded-ids :test #'equal)
          (setq deckmacs-coordinator--expanded-ids
                (delete id deckmacs-coordinator--expanded-ids)))
        (deckmacs-coordinator--apply-overlay-state ov now-exp)
        t))))

;;;###autoload
(defun deckmacs-coordinator-quiet-refresh (&optional buffer)
  "Apply or clear quiet automated-turn folding overlays in coordinator BUFFER."
  (interactive)
  (let ((buf (or buffer (current-buffer))))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (deckmacs-coordinator--clear-quiet-overlays buf)
        (when (and deckmacs-coordinator-quiet-mode
                   (deckmacs-coordinator-buffer-p buf))
          (let* ((turns (deckmacs-coordinator--scan-auto-turns buf))
                 (clusters (deckmacs-coordinator--cluster-auto-turns turns)))
            (dolist (cl clusters)
              (let ((s (plist-get cl :start))
                    (e (plist-get cl :end))
                    (id (plist-get cl :id)))
                (when (and s e (< s e))
                  (let ((ov (make-overlay s e buf t nil))
                        (label (deckmacs-coordinator--fold-label cl))
                        (exp (member id deckmacs-coordinator--expanded-ids)))
                    (overlay-put ov 'deckmacs-coordinator-fold t)
                    (overlay-put ov 'deckmacs-fold-id id)
                    (overlay-put ov 'deckmacs-fold-label label)
                    (overlay-put ov 'keymap deckmacs-coordinator-fold-overlay-map)
                    (overlay-put ov 'mouse-face 'highlight)
                    (overlay-put ov 'help-echo "TAB or click to expand/collapse automated coordinator turn; C-c s z toggles all; C-c s m opens message log")
                    (deckmacs-coordinator--apply-overlay-state ov exp)))))))))))

;;;###autoload
(defun deckmacs-coordinator-toggle-quiet ()
  "Toggle quiet folding of automated lane/router turns in this coordinator buffer."
  (interactive)
  (setq deckmacs-coordinator-quiet-mode (not deckmacs-coordinator-quiet-mode))
  (deckmacs-coordinator-quiet-refresh (current-buffer))
  (when (fboundp 'decknix--header-update)
    (ignore-errors (decknix--header-update)))
  (message "Coordinator quiet mode: %s"
           (if deckmacs-coordinator-quiet-mode "ON (automated turns folded)" "OFF (showing all turns)")))

(defun deckmacs-coordinator--on-turn-settled ()
  "Hook for `decknix-agent-turn-settled-hook': refresh quiet folding & header in coordinators."
  (when (deckmacs-coordinator-buffer-p (current-buffer))
    (deckmacs-coordinator-quiet-refresh (current-buffer))
    (when (fboundp 'decknix--header-update)
      (ignore-errors (decknix--header-update)))))

(add-hook 'decknix-agent-turn-settled-hook #'deckmacs-coordinator--on-turn-settled)

;; ── Coordinator Minor Mode Definition ────────────────────────────────

(defvar deckmacs-coordinator-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c s M") #'deckmacs-coordinator-mode)
    (define-key map (kbd "C-c s z") #'deckmacs-coordinator-toggle-quiet)
    (define-key map (kbd "C-c s J") #'deckmacs-coordinator-jump-to-lane)
    (define-key map (kbd "C-c s T") #'deckmacs-coordinator-tile-lanes)
    (define-key map (kbd "C-c s E") #'deckmacs-coordinator-engine-configure)
    (define-key map (kbd "C-c s m") #'deckmacs-coordinator-messages)
    (define-key map (kbd "C-c s ^") #'deckmacs-coordinator-up-to-coordinator)
    map)
  "Keymap active when `deckmacs-coordinator-mode' is enabled.")

;;;###autoload
(define-minor-mode deckmacs-coordinator-mode
  "Toggle Coordinator mode on the current `agent-shell' session buffer.
When enabled, this session acts as a coordinator in the sidebar and header
line, with an accompanying `deckmacs-coordinator-engine-mode' governing its
engine pool and cylinder cap, and quiet folding of automated lane chatter."
  :lighter " Coord"
  :keymap deckmacs-coordinator-mode-map
  (if deckmacs-coordinator-mode
      (progn
        (setq deckmacs-coordinator--explicitly-disabled nil)
        (setq deckmacs-coordinator-quiet-mode deckmacs-coordinator-quiet-default)
        (deckmacs-coordinator-engine-mode 1)
        (deckmacs-coordinator-quiet-refresh (current-buffer)))
    (setq deckmacs-coordinator--explicitly-disabled t)
    (setq deckmacs-coordinator-quiet-mode nil)
    (deckmacs-coordinator--clear-quiet-overlays (current-buffer))
    (deckmacs-coordinator-engine-mode -1))
  (deckmacs-coordinator--sync-global-warm-lanes)
  (deckmacs-coordinator--save-state (current-buffer))
  (when (fboundp 'decknix--header-update)
    (ignore-errors (decknix--header-update)))
  (when (fboundp 'agent-shell-workspace-sidebar-refresh)
    (ignore-errors (agent-shell-workspace-sidebar-refresh)))
  (when (fboundp 'decknix--hub-paint-sidebar)
    (ignore-errors (decknix--hub-paint-sidebar t))))

(provide 'deckmacs-agent-coordinator)
;;; deckmacs-agent-coordinator.el ends here
