;;; deckmacs-sidebar-pipeline.el --- Sidebar Pipeline section over ~/.config/decknix/hub/pipeline.json -*- lexical-binding: t; -*-

;; Author: deckmacs
;; Maintainer: deckmacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: agent, sidebar, pipeline, router, lanes

;;; Commentary:
;;
;; Renders the `Pipeline' section in `*Agent Sidebar*' from the atomic feed
;; `~/.config/decknix/hub/pipeline.json' written by `decknix router tick'.
;;
;; Pure cache-driven rendering:
;;   - Reads `pipeline.json' only when its mtime changes; zero subprocess or
;;     network calls on the paint path.
;;   - Degrades gracefully on a missing file (renders nothing) or corrupt JSON
;;     (renders a single inline `⚠ Pipeline feed unreadable' notice without
;;     raising an error).
;;   - Displays all 8 ordered stages (`detected', `queued', `claimed',
;;     `processing', `waiting-human', `shipping', `done', `blocked') with
;;     distinct glyphs and faces, stage-transition trails (`prev→stage'), a
;;     60-second `✦' recent-transition flash, stuck/risk markers, a role/lane
;;     utilisation strip, and a 1-line summary visible even when folded.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defgroup deckmacs-sidebar-pipeline nil
  "Sidebar Pipeline section for role-specialised lanes and event routing."
  :group 'tools)

(defcustom deckmacs-sidebar-pipeline-file
  (expand-file-name "~/.config/decknix/hub/pipeline.json")
  "Path to `pipeline.json' written atomically by `decknix router tick'."
  :type 'file
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-router-config-file
  (expand-file-name "~/.config/decknix/router.json")
  "Path to `router.json' for pausing/resuming router rules."
  :type 'file
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-flash-secs 60
  "Seconds after a stage transition during which an item shows the `✦' flash marker."
  :type 'integer
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-queued-stuck-secs 900
  "Seconds in `queued' stage before an item is flagged as stuck."
  :type 'integer
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-max-done-items 5
  "Maximum number of `done' items shown inline before collapsing the remainder."
  :type 'integer
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-max-active-items 8
  "Maximum number of active pipeline items shown before collapsing the remainder."
  :type 'integer
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-show-lanes-strip nil
  "When non-nil, render the `lanes: ...' utilisation strip inside `Pipeline'.
Off by default: the coordinator row and `Pipeline' header already summarise
their configurations, and active/blocked items identify their role/lane on
their own row."
  :type 'boolean
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-show-passive-prs nil
  "When non-nil, include passive `pr.awaiting_review' PRs in `Pipeline'.
Off by default so `Pipeline' focuses on items actively moving through or
blocked in the event router (`WIP' already lists open PRs awaiting review)."
  :type 'boolean
  :group 'deckmacs-sidebar-pipeline)

(defcustom deckmacs-sidebar-pipeline-nudge-template
  "[pipeline nudge] %s (%s) has been in stage `%s` for %s (%s). Please re-check live state and proceed or report what is blocking."
  "Format string `(KEY REPO#NUM STAGE AGE NEXT-ACTION)' for `deckmacs-sidebar-pipeline-nudge-lane'."
  :type 'string
  :group 'deckmacs-sidebar-pipeline)

(defconst deckmacs-sidebar-pipeline-stages
  '(("detected"      :short "det"  :glyph "◌" :face (:foreground "#7aa2f7"))
    ("queued"        :short "q"    :glyph "⏳" :face warning)
    ("claimed"       :short "clm"  :glyph "◈" :face (:foreground "#7dcfff"))
    ("processing"    :short "proc" :glyph "◐" :face (:foreground "#7aa2f7"))
    ("waiting-human" :short "⚑"    :glyph "⚑" :face (:foreground "#e0af68" :weight bold))
    ("shipping"      :short "ship" :glyph "⇢" :face (:foreground "#73daca"))
    ("done"          :short "✓"    :glyph "✓" :face success)
    ("blocked"       :short "✗"    :glyph "✗" :face error))
  "Ordered pipeline stages with short counter labels, glyphs, and faces.")

(defvar deckmacs-sidebar-pipeline--cache nil
  "Cons `(MTIME . PARSED-FEED)' from the last read of `deckmacs-sidebar-pipeline-file'.")

(defvar deckmacs-sidebar-pipeline-send-function
  #'deckmacs-sidebar-pipeline--default-send
  "Function `(LANE-TAG MESSAGE)' used by `deckmacs-sidebar-pipeline-nudge-lane'.
Replaceable in ERT tests so tests never invoke external processes.")

(defvar deckmacs-sidebar-pipeline-buffers-function
  (lambda ()
    (if (fboundp 'agent-shell-buffers)
        (agent-shell-buffers)
      (cl-remove-if-not
       (lambda (b)
         (with-current-buffer b
           (derived-mode-p 'agent-shell-mode)))
       (buffer-list))))
  "Zero-arg function returning live agent-shell buffers.  Replaceable in tests.")

(declare-function agent-shell-buffers "ext:agent-shell")
(declare-function decknix-sidebar-goto-buffer "decknix-agent-shell-workspace" (buf))
(declare-function decknix--agent-tags-for-buffer "decknix-agent-tags-read" (buf))
(declare-function decknix-pr-review-view-open "decknix-pr-review-view"
                  (owner repo number &optional url))

;; ── Pure Parsing & Formatting ────────────────────────────────────────

(defun deckmacs-sidebar-pipeline-parse-json (raw)
  "Parse RAW JSON string into a pipeline feed alist, or `(:corrupt t)' on error.  Pure."
  (if (or (null raw) (string-empty-p (string-trim raw)))
      '(:corrupt t)
    (condition-case nil
        (let ((parsed (json-parse-string raw :object-type 'alist :array-type 'list
                                         :null-object nil :false-object nil)))
          (if (and (listp parsed) (alist-get 'updated parsed))
              parsed
            '(:corrupt t)))
      (error '(:corrupt t)))))

(defun deckmacs-sidebar-pipeline-read-feed (&optional file)
  "Read and cache pipeline feed from FILE (default `deckmacs-sidebar-pipeline-file').
Returns nil when FILE does not exist, `(:corrupt t)' when invalid JSON, or the alist."
  (let ((path (or file deckmacs-sidebar-pipeline-file)))
    (when (file-readable-p path)
      (let* ((attrs (file-attributes path))
             (mtime (and attrs (file-attribute-modification-time attrs))))
        (if (and deckmacs-sidebar-pipeline--cache
                 (equal mtime (car deckmacs-sidebar-pipeline--cache)))
            (cdr deckmacs-sidebar-pipeline--cache)
          (let ((parsed (condition-case nil
                            (with-temp-buffer
                              (insert-file-contents path)
                              (deckmacs-sidebar-pipeline-parse-json (buffer-string)))
                          (error '(:corrupt t)))))
            (setq deckmacs-sidebar-pipeline--cache (cons mtime parsed))
            parsed))))))

(defun deckmacs-sidebar-pipeline--iso-epoch (iso)
  "Convert ISO-8601 timestamp string to float epoch seconds, or nil.  Pure."
  (and (stringp iso)
       (not (string-empty-p iso))
       (ignore-errors (float-time (date-to-time iso)))))

(defun deckmacs-sidebar-pipeline--format-age (secs)
  "Format SECS as a compact age string (`45s', `12m', `3h', `2d').  Pure."
  (let ((s (max 0 (floor (or secs 0)))))
    (cond
     ((< s 60)    (format "%ds" s))
     ((< s 3600)  (format "%dm" (/ s 60)))
     ((< s 86400) (format "%dh" (/ s 3600)))
     (t           (format "%dd" (/ s 86400))))))

(defun deckmacs-sidebar-pipeline-stage-spec (stage)
  "Return the plist for STAGE from `deckmacs-sidebar-pipeline-stages'.  Pure."
  (or (cdr (assoc stage deckmacs-sidebar-pipeline-stages))
      '(:short "?" :glyph "·" :face shadow)))

(defun deckmacs-sidebar-pipeline-stage-glyph (stage)
  "Return the propertized glyph for STAGE.  Pure."
  (let ((spec (deckmacs-sidebar-pipeline-stage-spec stage)))
    (propertize (plist-get spec :glyph) 'face (plist-get spec :face))))

(defun deckmacs-sidebar-pipeline-summary-counts (items)
  "Return compact summary string of non-zero stage counts for ITEMS.  Pure."
  (let ((parts nil))
    (dolist (entry deckmacs-sidebar-pipeline-stages)
      (let* ((st (car entry))
             (short (plist-get (cdr entry) :short))
             (n (seq-count (lambda (i) (equal (alist-get 'stage i) st)) items)))
        (when (> n 0)
          (push (format "%s:%d" short n) parts))))
    (string-join (nreverse parts) " ")))

(defun deckmacs-sidebar-pipeline--visible-items (items)
  "Filter ITEMS for display in `Pipeline'.  Pure."
  (if deckmacs-sidebar-pipeline-show-passive-prs
      items
    (seq-remove (lambda (it)
                  (and (equal (alist-get 'stage it) "waiting-human")
                       (equal (alist-get 'last_event it) "pr.awaiting_review")))
                items)))

(defun deckmacs-sidebar-pipeline-header (feed now)
  "Return `(HEADER-TEXT . STALE-P)' for FEED at epoch NOW.  Pure."
  (let* ((updated (deckmacs-sidebar-pipeline--iso-epoch (alist-get 'updated feed)))
         (interval (or (alist-get 'interval_secs feed) 120))
         (age (and updated (max 0 (- now updated))))
         (stale (or (null age) (> age (* 2 interval))))
         (items (deckmacs-sidebar-pipeline--visible-items (alist-get 'items feed)))
         (counts-str (deckmacs-sidebar-pipeline-summary-counts items))
         (base (format "Pipeline (%d%s)"
                       (length items)
                       (if (string-empty-p counts-str) "" (concat " · " counts-str))))
         (text (if stale
                   (format "%s · stale %s" base (if age (deckmacs-sidebar-pipeline--format-age age) "?"))
                 base)))
    (cons (propertize text 'face (if stale 'warning 'bold)) stale)))

(defun deckmacs-sidebar-pipeline-transition-trail (item)
  "Return `prev→cur' transition string when ITEM's `history' has >= 2 stages, else nil.  Pure."
  (let ((hist (alist-get 'history item)))
    (when (>= (length hist) 2)
      (let* (( tail2 (seq-drop hist (- (length hist) 2)))
             (prev (alist-get 'stage (nth 0 tail2)))
             (cur  (alist-get 'stage (nth 1 tail2))))
        (when (and prev cur (not (equal prev cur)))
          (let ((pshort (plist-get (deckmacs-sidebar-pipeline-stage-spec prev) :short))
                (cshort (plist-get (deckmacs-sidebar-pipeline-stage-spec cur) :short)))
            (format "%s→%s" pshort cshort)))))))

(defun deckmacs-sidebar-pipeline-recent-transition-p (item now)
  "Return non-nil when ITEM changed stage within `deckmacs-sidebar-pipeline-flash-secs' of NOW.  Pure."
  (let ((hist (alist-get 'history item))
        (entered (deckmacs-sidebar-pipeline--iso-epoch (alist-get 'entered_stage_at item))))
    (and (>= (length hist) 2)
         entered
         (<= (max 0 (- now entered)) deckmacs-sidebar-pipeline-flash-secs))))

(defun deckmacs-sidebar-pipeline-stuck-note (item now)
  "Return stuck/risk reason for ITEM at epoch NOW, or nil.  Pure."
  (let* ((stage (alist-get 'stage item))
         (entered (deckmacs-sidebar-pipeline--iso-epoch (alist-get 'entered_stage_at item)))
         (age (and entered (max 0 (- now entered)))))
    (or (alist-get 'stuck_reason item)
        (alist-get 'blocked_reason item)
        (and (equal stage "queued")
             age
             (>= age deckmacs-sidebar-pipeline-queued-stuck-secs)
             (format "stuck queued %s" (deckmacs-sidebar-pipeline--format-age age))))))

(defun deckmacs-sidebar-pipeline-lanes-strip (lanes width)
  "Return compact utilisation strip for LANES fitted to WIDTH.  Pure."
  (when lanes
    (let* ((chips
            (mapcar
             (lambda (l)
               (let* ((raw-tag (replace-regexp-in-string "\\`lane-" "" (or (alist-get 'tag l) "?")))
                      (raw-role (or (alist-get 'role l) "builder"))
                      (role (pcase raw-role
                              ("builder"     "bldr")
                              ("shipper"     "ship")
                              ("shepherd"    "shep")
                              ("verifier"    "vrfy")
                              ("researcher"  "rsch")
                              ("coordinator" "coord")
                              (_ (substring raw-role 0 (min 4 (length raw-role))))))
                      (label (if (equal raw-tag raw-role)
                                 role
                               (format "%s:%s" raw-tag role)))
                      (state (or (alist-get 'state l) "idle"))
                      (q (or (alist-get 'queued l) 0))
                      (sglyph (pcase state
                                ("working" "◐")
                                ("asking"  "⚑")
                                ((or "killed" "dead" "netfail") "✗")
                                (_ "●")))
                      (sface (pcase state
                               ("working" '(:foreground "#7aa2f7"))
                               ("asking"  'warning)
                               ((or "killed" "dead" "netfail") 'error)
                               (_ 'success))))
                 (concat (propertize label 'face 'font-lock-comment-face)
                         (propertize sglyph 'face sface)
                         (if (> q 0) (propertize (format "(+%d)" q) 'face 'warning) ""))))
             lanes))
           (line (concat "  lanes: " (string-join chips " "))))
      (truncate-string-to-width line (max 24 (or width 48)) nil nil "…"))))

(defun deckmacs-sidebar-pipeline--event-short (item)
  "Return a compact action/reason tag for ITEM's `last_event', or nil.  Pure."
  (pcase (alist-get 'last_event item)
    ("kargo.prd_ready"          "prd⇢")
    ("kargo.pr_open"            "pr-open")
    ("kargo.promoting"          "kargo")
    ("kargo.build_failed"       "build✗")
    ("kargo.dev_stg_reverify"   "reverify")
    ("kargo.stage_failed"       "kargo✗")
    ("pr.merge_ready"           "merge")
    ("pr.changes_requested"     "changes")
    ("pr.approved_with_comments" "threads")
    ("pr.ci_red"                "ci✗")
    ("pr.conflict"              "conflict")
    (_ nil)))

(defun deckmacs-sidebar-pipeline--fit-ident (ident max-width)
  "Fit IDENT (`repo#123' or key) to MAX-WIDTH, always preserving `#123' suffix.  Pure."
  (if (<= (string-width ident) max-width)
      ident
    (if (string-match "\\`\\(.*\\)\\(#[0-9]+\\)\\'" ident)
        (let* ((repo (match-string 1 ident))
               (num  (match-string 2 ident))
               (room (max 2 (- max-width (string-width num) 1))))
          (concat (truncate-string-to-width repo room) "…" num))
      (concat (truncate-string-to-width ident (max 1 (1- max-width))) "…"))))

(defun deckmacs-sidebar-pipeline-format-item-row (item now width)
  "Render ITEM as 1 or 2 sidebar lines at epoch NOW fitted to WIDTH.  Pure."
  (let* ((stage (or (alist-get 'stage item) "detected"))
         (spec (deckmacs-sidebar-pipeline-stage-spec stage))
         (glyph (deckmacs-sidebar-pipeline-stage-glyph stage))
         (flash (deckmacs-sidebar-pipeline-recent-transition-p item now))
         (flash-str (if flash
                        (propertize "✦" 'face '(:foreground "#e0af68" :weight bold))
                      " "))
         (repo-short (car (last (split-string (or (alist-get 'repo item) "") "/"))))
         (num (alist-get 'number item))
         (key (or (alist-get 'key item) ""))
         (ident (cond
                 ((and (not (string-empty-p repo-short)) num)
                  (format "%s#%s" repo-short num))
                 ((not (string-empty-p key)) key)
                 (t (or (alist-get 'id item) "?"))))
         (role (or (alist-get 'role item) "?"))
         (lane (alist-get 'lane item))
         (role-lane (if lane
                        (format "%s/%s" role (replace-regexp-in-string "\\`lane-" "" lane))
                      role))
         (entered (deckmacs-sidebar-pipeline--iso-epoch (alist-get 'entered_stage_at item)))
         (age (if entered (deckmacs-sidebar-pipeline--format-age (- now entered)) "?"))
         (trail (or (deckmacs-sidebar-pipeline-transition-trail item)
                    (deckmacs-sidebar-pipeline--event-short item)))
         (right (concat (if trail (concat trail " ") "")
                        role-lane " " age))
         (avail (max 24 (or width 48)))
         (lead (format " %s%s " flash-str glyph))
         (max-ident (max 8 (- avail (string-width lead) (string-width right) 1)))
         (ident-trunc (deckmacs-sidebar-pipeline--fit-ident ident max-ident))
         (pad (max 1 (- avail (string-width lead) (string-width ident-trunc) (string-width right))))
         (row-face (if (equal stage "done") 'font-lock-comment-face (plist-get spec :face)))
         (main (concat lead
                       (propertize ident-trunc 'face (if (equal stage "done") 'font-lock-comment-face 'bold))
                       (make-string pad ?\s)
                       (propertize right 'face row-face)))
         (stuck (deckmacs-sidebar-pipeline-stuck-note item now))
         (sub (when stuck
                (propertize
                 (truncate-string-to-width (concat "     ⚠ " stuck) avail nil nil "…")
                 'face (if (equal stage "blocked") 'error 'warning)))))
    (delq nil (list main sub))))

(defun deckmacs-sidebar-pipeline-render-section (feed now width &optional collapsed done-expanded active-expanded)
  "Render the complete `Pipeline' section string for FEED at NOW and WIDTH.  Pure."
  (cond
   ((null feed) "")
   ((eq (plist-get feed :corrupt) t)
    (concat (propertize " Pipeline\n" 'face 'warning)
            (propertize "  ⚠ Pipeline feed corrupt or unreadable\n" 'face 'error)))
   (t
    (let* ((hdr (deckmacs-sidebar-pipeline-header feed now))
           (arrow (if collapsed "▸" "▾"))
           (hdr-line (propertize (format " %s %s\n" arrow (car hdr))
                                 'decknix-layout-expand-key "section:pipeline"
                                 'help-echo "TAB to fold/unfold Pipeline section"))
           (kargo-warn (alist-get 'kargo_warning feed))
           (lanes-line (and (not collapsed)
                            deckmacs-sidebar-pipeline-show-lanes-strip
                            (deckmacs-sidebar-pipeline-lanes-strip
                             (alist-get 'lanes feed) width)))
           (items (deckmacs-sidebar-pipeline--visible-items (alist-get 'items feed)))
           (active-items (seq-remove (lambda (i) (equal (alist-get 'stage i) "done")) items))
           (active-shown (if (or active-expanded
                                 (<= (length active-items) deckmacs-sidebar-pipeline-max-active-items))
                             active-items
                           (seq-take active-items deckmacs-sidebar-pipeline-max-active-items)))
           (active-hidden (- (length active-items) (length active-shown)))
           (done-items (seq-filter (lambda (i) (equal (alist-get 'stage i) "done")) items))
           (done-count (length done-items))
           (fold-done (and (> done-count 1) (not done-expanded)))
           (avail (max 24 (or width 48)))
           (body-lines nil))
      (unless collapsed
        (when (and (stringp kargo-warn) (not (string-empty-p kargo-warn)))
          (push (propertize
                 (concat (truncate-string-to-width (concat "  ⚠ " kargo-warn) avail nil nil "…") "\n")
                 'face 'warning
                 'help-echo kargo-warn)
                body-lines))
        (when lanes-line
          (push (concat lanes-line "\n") body-lines))
        (dolist (item active-shown)
          (dolist (line (deckmacs-sidebar-pipeline-format-item-row item now width))
            (push (concat (propertize line
                                      'deckmacs-pipeline-item item
                                      'decknix-hub-url (alist-get 'url (alist-get 'links item))
                                      'help-echo (format "%s\nstage: %s (%s)\nnext: %s\nRET action menu (jump/history/nudge/ack/review) · M-RET open URL"
                                                         (or (alist-get 'title item) "")
                                                         (or (alist-get 'stage item) "")
                                                         (or (alist-get 'last_event item) "")
                                                         (or (alist-get 'next_action item) "")))
                          "\n")
                  body-lines)))
        (when (> active-hidden 0)
          (push (propertize (format "  ▸ +%d more active in pipeline\n" active-hidden)
                            'face 'font-lock-comment-face
                            'decknix-layout-expand-key "pipeline:active"
                            'help-echo "TAB to show all active pipeline items")
                body-lines))
        (cond
         (fold-done
          (push (propertize (format "  ▸ ✓ %d shipped (24h)\n" done-count)
                            'face 'font-lock-comment-face
                            'decknix-layout-expand-key "pipeline:done"
                            'help-echo "TAB to expand shipped items from the last 24h")
                body-lines))
         ((> done-count 0)
          (when (> done-count 1)
            (push (propertize (format "  ▾ ✓ %d shipped (24h)\n" done-count)
                              'face 'font-lock-comment-face
                              'decknix-layout-expand-key "pipeline:done"
                              'help-echo "TAB to fold shipped items")
                  body-lines))
          (let ((shown (seq-take done-items deckmacs-sidebar-pipeline-max-done-items))
                (hidden (max 0 (- done-count deckmacs-sidebar-pipeline-max-done-items))))
            (dolist (item shown)
              (dolist (line (deckmacs-sidebar-pipeline-format-item-row item now width))
                (push (concat (propertize line
                                          'deckmacs-pipeline-item item
                                          'decknix-hub-url (alist-get 'url (alist-get 'links item))
                                          'help-echo (format "%s\nstage: %s (%s)\nnext: %s\nRET action menu (jump/history/nudge/ack/review) · M-RET open URL"
                                                             (or (alist-get 'title item) "")
                                                             (or (alist-get 'stage item) "")
                                                             (or (alist-get 'last_event item) "")
                                                             (or (alist-get 'next_action item) "")))
                              "\n")
                      body-lines)))
            (when (> hidden 0)
              (push (propertize (format "    … +%d more done (24h)\n" hidden)
                                'face 'font-lock-comment-face)
                    body-lines))))))
      (concat hdr-line (string-join (nreverse body-lines) ""))))))

;; ── Interactive Row Actions ──────────────────────────────────────────

(defun deckmacs-sidebar-pipeline--default-send (lane-tag message)
  "Send MESSAGE to LANE-TAG via `decknix session send --notify'."
  (let ((code (call-process "decknix" nil nil nil
                            "session" "send" lane-tag "--when" "idle" "--notify"
                            "--reason" "pipeline-nudge" "-m" message)))
    (eql code 0)))

(defun deckmacs-sidebar-pipeline-item-at-point ()
  "Return the pipeline item alist at point, or signal user-error."
  (or (get-text-property (line-beginning-position) 'deckmacs-pipeline-item)
      (get-text-property (point) 'deckmacs-pipeline-item)
      (user-error "No pipeline item on this line")))

;;;###autoload
(defun deckmacs-sidebar-pipeline-inspect-history (&optional item)
  "Open `*Pipeline Item: <id>*' showing ITEM's stage transition history."
  (interactive)
  (let* ((it (or item (deckmacs-sidebar-pipeline-item-at-point)))
         (id (or (alist-get 'id it) "?"))
         (buf (get-buffer-create (format "*Pipeline Item: %s*" id))))
    (with-current-buffer buf
      (let ((inhibit-read-only t)
            (hist (alist-get 'history it)))
        (erase-buffer)
        (insert (propertize (format "%s\n" (or (alist-get 'title it) id)) 'face 'bold)
                (format "ID:          %s\n" id)
                (format "Stage:       %s (role: %s, lane: %s)\n"
                        (or (alist-get 'stage it) "?")
                        (or (alist-get 'role it) "?")
                        (or (alist-get 'lane it) "unassigned"))
                (format "Last event:  %s\n" (or (alist-get 'last_event it) "-"))
                (format "Next action: %s\n" (or (alist-get 'next_action it) "-"))
                (if-let* ((br (alist-get 'blocked_reason it)))
                    (propertize (format "Blocked:     %s\n" br) 'face 'error)
                  "")
                "\n"
                (propertize "━━ Stage Transition History\n" 'face 'bold)
                (if (null hist)
                    "  (no history entries)\n"
                  (mapconcat
                   (lambda (h)
                     (format "  %-18s %-24s by %s\n"
                             (propertize (or (alist-get 'stage h) "?") 'face 'bold)
                             (or (alist-get 'at h) "?")
                             (or (alist-get 'by h) "?")))
                   hist "")))
        (goto-char (point-min))
        (special-mode)))
    (pop-to-buffer buf)
    buf))

;;;###autoload
(defun deckmacs-sidebar-pipeline-nudge-lane (&optional item now)
  "Confirm and send a nudge message to ITEM's role/lane."
  (interactive)
  (let* ((it (or item (deckmacs-sidebar-pipeline-item-at-point)))
         (target (or (alist-get 'lane it) (alist-get 'role it) "coordinator"))
         (stage (or (alist-get 'stage it) "?"))
         (entered (deckmacs-sidebar-pipeline--iso-epoch (alist-get 'entered_stage_at it)))
         (age (if entered
                  (deckmacs-sidebar-pipeline--format-age (- (or now (float-time)) entered))
                "?"))
         (repo-num (format "%s#%s" (or (alist-get 'repo it) "") (or (alist-get 'number it) "")))
         (key (or (alist-get 'key it) repo-num))
         (next (or (alist-get 'next_action it) "proceed"))
         (msg (format deckmacs-sidebar-pipeline-nudge-template
                      key repo-num stage age next)))
    (when (yes-or-no-p (format "Nudge `%s` with: %s? " target msg))
      (if (funcall deckmacs-sidebar-pipeline-send-function target msg)
          (message "Nudged %s" target)
        (message "Failed to nudge %s" target)))))

;;;###autoload
(defun deckmacs-sidebar-pipeline-toggle-rule (rule-name &optional config-file)
  "Toggle router RULE-NAME in CONFIG-FILE (`~/.config/decknix/router.json')."
  (interactive
   (list (completing-read
          "Toggle router rule: "
          '("pr.merge_ready" "pr.approved_with_comments" "pr.ci_red"
            "pr.changes_requested" "pr.approval_dismissed"
            "kargo.build_failed" "kargo.dev_stg_reverify" "kargo.stage_failed" "kargo.prd_ready"
            "lane.blocked_turn" "lane.dead_with_work")
          nil t)))
  (let* ((path (or config-file deckmacs-sidebar-pipeline-router-config-file))
         (cfg (if (file-readable-p path)
                  (condition-case nil
                      (with-temp-buffer
                        (insert-file-contents path)
                        (json-parse-buffer :object-type 'alist :array-type 'list
                                           :null-object nil :false-object :false))
                    (error nil))
                nil))
         (disabled (alist-get 'disabled_rules cfg))
         (now-disabled (if (member rule-name disabled)
                           (remove rule-name disabled)
                         (cons rule-name disabled))))
    (setf (alist-get 'disabled_rules cfg) (vconcat now-disabled))
    (make-directory (file-name-directory path) t)
    (with-temp-file path
      (insert (json-serialize cfg :null-object nil :false-object :false) "\n"))
    (message "Router rule `%s' %s"
             rule-name
             (if (member rule-name now-disabled) "PAUSED" "RESUMED"))
    (not (member rule-name now-disabled))))

(defun deckmacs-sidebar-pipeline--extract-kargo-stage (item)
  "Extract the Kargo stage name from ITEM's `blocked_reason' or `next_action', or nil."
  (let ((reason (or (alist-get 'blocked_reason item) ""))
        (next (or (alist-get 'next_action item) "")))
    (cond
     ((string-match "Kargo failed:[ \t]*\\([a-z0-9-]+\\)" reason)
      (match-string 1 reason))
     ((string-match "\\b\\([a-z]+-\\(?:dev\\|stg\\|prd\\)\\)\\b" reason)
      (match-string 1 reason))
     ((string-match "\\b\\([a-z]+-\\(?:dev\\|stg\\|prd\\)\\)\\b" next)
      (match-string 1 next))
     (t nil))))

(defun deckmacs-sidebar-pipeline--buffer-tags (buf)
  "Return lowercase tag list for BUF."
  (mapcar #'downcase
          (cond
           ((fboundp 'decknix--agent-tags-for-buffer)
            (or (decknix--agent-tags-for-buffer buf) nil))
           ((buffer-live-p buf)
            (with-current-buffer buf
              (if (boundp 'decknix--agent-tags) decknix--agent-tags nil)))
           (t nil))))

(defun deckmacs-sidebar-pipeline-find-session-buffers (item &optional buffers)
  "Return ordered live session buffers responsible for pipeline ITEM.
Priority: (1) explicit `item.lane', (2) sessions matching PR `#number',
ticket `key', or repo slug, (3) live coordinator sessions."
  (let* ((bufs (or buffers (funcall deckmacs-sidebar-pipeline-buffers-function)))
         (lane (alist-get 'lane item))
         (lane-low (and (stringp lane) (not (string-empty-p lane)) (downcase lane)))
         (role (alist-get 'role item))
         (role-low (and (stringp role) (not (string-empty-p role)) (downcase role)))
         (key (alist-get 'key item))
         (key-low (and (stringp key) (not (string-empty-p key)) (downcase key)))
         (num (alist-get 'number item))
         (num-tag (and num (format "#%s" num)))
         (repo-full (or (alist-get 'repo item) ""))
         (repo-short (downcase (if (string-match "/\\([^/]+\\)\\'" repo-full)
                                   (match-string 1 repo-full)
                                 repo-full)))
         (exact nil)
         (related nil)
         (coords nil))
    (dolist (b bufs)
      (when (buffer-live-p b)
        (let* ((bname (downcase (buffer-name b)))
               (tags (deckmacs-sidebar-pipeline--buffer-tags b))
               (is-coord (or (member "coordinator" tags)
                             (string-match-p "coordinator" bname)
                             (with-current-buffer b
                               (bound-and-true-p deckmacs-coordinator-mode)))))
          (cond
           ((and lane-low (or (member lane-low tags)
                              (string-match-p (regexp-quote lane-low) bname)))
            (push b exact))
           ((or (and num-tag (or (member num-tag tags)
                                 (string-match-p (regexp-quote num-tag) bname)))
                (and key-low (or (member key-low tags)
                                 (string-match-p (regexp-quote key-low) bname)))
                (and (not (string-empty-p repo-short))
                     (or (member repo-short tags)
                         (string-match-p (regexp-quote repo-short) bname)))
                (and role-low (member role-low tags)))
            (push b related))
           (is-coord
            (push b coords))))))
    (delete-dups (append (nreverse exact) (nreverse related) (nreverse coords)))))

;;;###autoload
(defun deckmacs-sidebar-pipeline-jump-to-session (&optional item)
  "Jump to the live session responsible for pipeline ITEM (or prompt if several)."
  (interactive)
  (let* ((it (or item (deckmacs-sidebar-pipeline-item-at-point)))
         (matches (deckmacs-sidebar-pipeline-find-session-buffers it)))
    (cond
     ((null matches)
      (user-error "No live session or coordinator found for %s"
                  (or (alist-get 'id it) "this item")))
     ((= (length matches) 1)
      (let ((buf (car matches)))
        (if (fboundp 'decknix-sidebar-goto-buffer)
            (decknix-sidebar-goto-buffer buf)
          (pop-to-buffer buf))))
     (t
      (let* ((choices (mapcar (lambda (b) (cons (buffer-name b) b)) matches))
             (pick (completing-read "Jump to session: " (mapcar #'car choices) nil t))
             (buf (cdr (assoc pick choices))))
        (when (buffer-live-p buf)
          (if (fboundp 'decknix-sidebar-goto-buffer)
              (decknix-sidebar-goto-buffer buf)
            (pop-to-buffer buf))))))))

;;;###autoload
(defun deckmacs-sidebar-pipeline-open-pr-review (&optional item)
  "Open `*PR Review*' workbench for pipeline ITEM."
  (interactive)
  (let* ((it (or item (deckmacs-sidebar-pipeline-item-at-point)))
         (repo-full (or (alist-get 'repo it) ""))
         (num (alist-get 'number it))
         (url (alist-get 'url (alist-get 'links it))))
    (unless (and (string-match "\\`\\([^/]+\\)/\\([^/]+\\)\\'" repo-full) num)
      (user-error "Pipeline item has no owner/repo#number"))
    (unless (fboundp 'decknix-pr-review-view-open)
      (user-error "PR review view is not loaded"))
    (decknix-pr-review-view-open (match-string 1 repo-full)
                                 (match-string 2 repo-full)
                                 num url)))

;;;###autoload
(defun deckmacs-sidebar-pipeline-ack-item (&optional item)
  "Acknowledge / snooze pipeline ITEM via `decknix router ack' asynchronously."
  (interactive)
  (let* ((it (or item (deckmacs-sidebar-pipeline-item-at-point)))
         (repo (or (alist-get 'repo it) ""))
         (num (alist-get 'number it))
         (subject (if (and (not (string-empty-p repo)) num)
                      (format "%s#%s" repo num)
                    (or (alist-get 'id it) "")))
         (stage (deckmacs-sidebar-pipeline--extract-kargo-stage it))
         (rule (alist-get 'last_event it))
         (reason (read-string (format "Ack reason for %s%s: "
                                      subject
                                      (if stage (format " (stage %s)" stage) ""))
                              (if stage (format "acknowledged %s alert" stage) "acknowledged"))))
    (when (string-empty-p (string-trim reason))
      (user-error "Ack reason cannot be empty"))
    (let* ((exe (or (executable-find "decknix") "decknix"))
           (args (append (list "router" "ack" subject)
                         (when stage (list "--stage" stage))
                         (when (and (not stage) (stringp rule) (not (string-empty-p rule)))
                           (list "--rule" rule))
                         (list "--reason" reason))))
      (make-process
       :name "decknix-router-ack"
       :buffer (get-buffer-create " *decknix-router-ack*")
       :command (cons exe args)
       :noquery t
       :sentinel
       (lambda (proc _ev)
         (when (memq (process-status proc) '(exit signal))
           (if (= (process-exit-status proc) 0)
               (progn
                 (make-process
                  :name "decknix-router-tick-after-ack"
                  :command (list exe "router" "tick")
                  :noquery t)
                 (message "Acknowledged %s%s; refreshing pipeline..."
                          subject (if stage (format " (%s)" stage) "")))
             (message "decknix router ack failed (see *decknix-router-ack*)"))))))))

(provide 'deckmacs-sidebar-pipeline)
;;; deckmacs-sidebar-pipeline.el ends here
