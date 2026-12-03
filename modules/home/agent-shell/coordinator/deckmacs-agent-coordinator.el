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
  `vtx'  Gemini 4 Argon on Vertex AI (uncapped ADC pool)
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
    ("v8+vtx (Sonnet + Vertex Argon)"   . ("v8" "vtx"))
    ("v12+v8 (Opus + Sonnet)"           . ("v12" "v8"))
    ("vtx (Vertex Argon uncapped)"      . ("vtx"))
    ("v8+vtx+loc (Hybrid cloud+local)"  . ("v8" "vtx" "loc"))
    ("all (v12, v8, v6, vtx, cdx, loc)" . ("v12" "v8" "v6" "vtx" "cdx" "loc")))
  "Named presets for `deckmacs-coordinator-engine-configure'.")

(defvar-local deckmacs-coordinator--engine-spec nil
  "Buffer-local engine pool plist for a coordinator buffer:
`(:engines LIST :max-lanes INT-OR-NIL :warm-lanes INT)'.")

(defvar-local deckmacs-coordinator--saved-window-config nil
  "Saved window configuration before `deckmacs-coordinator-tile-lanes'.")

(defvar-local deckmacs-coordinator--explicitly-disabled nil
  "Non-nil when `deckmacs-coordinator-mode' was explicitly turned off in this buffer.")

;; Forward declarations
(declare-function agent-shell-buffers "agent-shell" ())
(declare-function decknix--agent-tags-for-buffer "decknix-agent-tags-read" (buffer))
(declare-function decknix--header-update "decknix-agent-header" ())
(declare-function decknix--hub-paint-sidebar "decknix-hub-sidebar-paint" (&optional force))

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
  (when (and (numberp warm-lanes) (boundp 'decknix-agent-dispatch-warm-lanes))
    (setq decknix-agent-dispatch-warm-lanes warm-lanes))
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
  "Auto-enable `deckmacs-coordinator-mode' on BUFFER if tagged `coordinator' and not explicitly disabled."
  (let ((buf (or buffer (current-buffer))))
    (when (and (buffer-live-p buf)
               (with-current-buffer buf
                 (and (not (bound-and-true-p deckmacs-coordinator-mode))
                      (not deckmacs-coordinator--explicitly-disabled)
                      (deckmacs-coordinator--tagged-p buf))))
      (with-current-buffer buf
        (setq deckmacs-coordinator-mode t)
        (deckmacs-coordinator-engine-mode 1)))))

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

(defun deckmacs-coordinator-lanes-for (&optional coord-buffer)
  "Return a sorted list of live lane plists belonging to COORD-BUFFER.
Each entry is `(:buffer BUF :name STR :code STR :status STR :engine STR :tags LIST)'."
  (let* ((cbuf (or coord-buffer (current-buffer)))
         (cscope (deckmacs-coordinator--scope-tags cbuf))
         (cws (with-current-buffer cbuf
                (and (boundp 'decknix--agent-session-workspace)
                     decknix--agent-session-workspace)))
         (all-bufs (if (fboundp 'agent-shell-buffers)
                       (agent-shell-buffers)
                     (seq-filter (lambda (b)
                                   (with-current-buffer b
                                     (derived-mode-p 'agent-shell-mode)))
                                 (buffer-list))))
         (lanes nil))
    (dolist (b all-bufs)
      (when (and (buffer-live-p b)
                 (not (eq b cbuf))
                 (not (deckmacs-coordinator-buffer-p b)))
        (let* ((tags (and (fboundp 'decknix--agent-tags-for-buffer)
                          (ignore-errors (decknix--agent-tags-for-buffer b))))
               (code (deckmacs-coordinator--lane-code-from-tags-or-name tags (buffer-name b)))
               (bws (with-current-buffer b
                      (and (boundp 'decknix--agent-session-workspace)
                           decknix--agent-session-workspace)))
               (shared-scope (and cscope tags (seq-intersection cscope tags)))
               (same-ws (and cws bws (equal (directory-file-name cws)
                                            (directory-file-name bws)))))
          (when (and code (or shared-scope same-ws (null cscope)))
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
      (let* ((lscope (deckmacs-coordinator--scope-tags lbuf))
             (all-bufs (if (fboundp 'agent-shell-buffers)
                           (agent-shell-buffers)
                         (buffer-list)))
             (coords (seq-filter #'deckmacs-coordinator-buffer-p all-bufs)))
        (or (seq-find (lambda (c)
                        (and lscope
                             (seq-intersection lscope (deckmacs-coordinator--scope-tags c))))
                      coords)
            (car coords))))))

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
             (summary (deckmacs-coordinator-engine-summary buf (length lanes))))
        (propertize (format "👑 COORD [%s]" summary)
                    'face 'deckmacs-coordinator-badge-face
                    'help-echo "Coordinator mode active (C-c s M toggle · C-c s J jump lane · C-c s T tile lanes · C-c s E engine pool · C-c s m message log)")))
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

;; ── Coordinator Minor Mode Definition ────────────────────────────────

(defvar deckmacs-coordinator-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c s M") #'deckmacs-coordinator-mode)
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
engine pool and cylinder cap."
  :lighter " Coord"
  :keymap deckmacs-coordinator-mode-map
  (if deckmacs-coordinator-mode
      (progn
        (setq deckmacs-coordinator--explicitly-disabled nil)
        (deckmacs-coordinator-engine-mode 1))
    (setq deckmacs-coordinator--explicitly-disabled t)
    (deckmacs-coordinator-engine-mode -1))
  (when (fboundp 'decknix--header-update)
    (ignore-errors (decknix--header-update)))
  (when (fboundp 'agent-shell-workspace-sidebar-refresh)
    (ignore-errors (agent-shell-workspace-sidebar-refresh)))
  (when (fboundp 'decknix--hub-paint-sidebar)
    (ignore-errors (decknix--hub-paint-sidebar t))))

(provide 'deckmacs-agent-coordinator)
;;; deckmacs-agent-coordinator.el ends here
