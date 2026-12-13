;;; deckmacs-guide.el --- Optional Training Wheels mode for Conductor & PR Review -*- lexical-binding: t; -*-

;;; Commentary:
;; Optional context-aware "Training Wheels" guidance mode (`deckmacs-guide-mode')
;; for `*Conductor*', `*Conductor: Overview*', `*Decisions*', and `*PR Review*'.
;;
;; When enabled, each workbench renders a compact, state-aware hint box telling
;; you the most useful next action(s) for the exact item currently in view
;; (stale PR review, bot/ops auto-draft, destructive human gate, recommended
;; DecisionCard choice, empty queue, etc.).
;;
;; Toggle anytime with `H' inside any supported workbench or `M-x deckmacs-guide-toggle'.

;;; Code:

(require 'seq)
(require 'subr-x)

(defgroup deckmacs-guide nil
  "Optional training wheels guidance for Conductor and PR Review workbenches."
  :group 'tools)

(defcustom deckmacs-guide-mode t
  "When non-nil, display context-aware Training Wheels guidance boxes in Conductor and PR Review buffers.
Toggle interactively with `H' inside any workbench or `M-x deckmacs-guide-toggle'."
  :type 'boolean
  :group 'deckmacs-guide)

(defface deckmacs-guide-box
  '((t :inherit font-lock-doc-face))
  "Face for Training Wheels guidance lines."
  :group 'deckmacs-guide)

(defface deckmacs-guide-badge
  '((t :inherit warning :weight bold))
  "Face for the Training Wheels heading badge."
  :group 'deckmacs-guide)

(defun deckmacs-guide--format-box (heading lines)
  "Format HEADING and LINES into a compact Training Wheels guidance block.  Pure."
  (when (and deckmacs-guide-mode lines)
    (concat
     (propertize (format "  💡 GUIDE (%s)  [H: hide training wheels]\n" heading)
                 'face 'deckmacs-guide-badge)
     (mapconcat (lambda (ln)
                  (propertize (concat "     " ln "\n") 'face 'deckmacs-guide-box))
                lines "")
     "\n")))

(defun deckmacs-guide-conductor-detail (card)
  "Return context-aware guidance block for CARD in `*Conductor: Detail*', or nil.  Pure."
  (when deckmacs-guide-mode
    (if (null card)
        (deckmacs-guide--format-box
         "Queue Clear"
         '("Press `c' to compose a new Directive into any #channel (optionally starting a Pipeline DAG)."
           "Press `M' for the visual 2x PNG Mermaid Portfolio Overview, or `+' to add a channel."))
      (let* ((payload (alist-get 'payload card))
             (opts (alist-get 'options payload))
             (rec-idx nil)
             (has-destr nil)
             (idx 0))
        (dolist (o opts)
          (setq idx (1+ idx))
          (when (and (null rec-idx) (eq (alist-get 'recommended o) t))
            (setq rec-idx idx))
          (when (eq (alist-get 'destructive o) t)
            (setq has-destr t)))
        (let ((lines nil))
          (cond
           (has-destr
            (push "Contains a [confirm] / irreversible action: check context (`m' Phase DAG, `v' PR Review) before choosing." lines))
           (rec-idx
            (push (format "Recommended option is [%d]: press `%d' to dispatch ONLY this card immediately (no batching)."
                          rec-idx rec-idx)
                  lines))
           (t
            (push "Press `1'-`9' (or `a' custom reply, `e' edit text) to dispatch ONLY this card immediately." lines)))
          (push "Not ready yet? `d'/`z' snoozes just this card; `!' pins it to top; `l' tails worker log; `A' attaches session." lines)
          (deckmacs-guide--format-box "DecisionCard" (nreverse lines)))))))

(defun deckmacs-guide-conductor-channels ()
  "Return compact guidance for `*Conductor: Channels*', or nil.  Pure."
  (when deckmacs-guide-mode
    (concat
     "\n"
     (propertize "  💡 GUIDE [H hide]\n" 'face 'deckmacs-guide-badge)
     (propertize "  j/k pick channel\n  TAB -> Queue/Detail\n  c compose directive\n  M visual map\n"
                 'face 'deckmacs-guide-box))))

(defun deckmacs-guide-conductor-queue ()
  "Return compact guidance for `*Conductor: Queue*', or nil.  Pure."
  (when deckmacs-guide-mode
    (deckmacs-guide--format-box
     "Priority Queue"
     '("Cards sort P0 -> P3 (★ pinned first). `j'/`k' previews on right; `1'-`9' decides right here."
       "`/' filters (e.g. P0, ships); `C' clears; `!' pins; `d' defers; `c' composes; `M' opens visual map."))))

(defun deckmacs-guide-conductor-overview (is-single-mission has-dags)
  "Return context-aware guidance for `*Conductor: Overview*', or nil.  Pure."
  (when deckmacs-guide-mode
    (deckmacs-guide--format-box
     (if is-single-mission "Mission Phase DAG" "Portfolio Visual Overview")
     (delq nil
           (list
            "Node colours: Green = Done · Blue = Active · Amber = Waiting on You (0 tokens) · Red = Blocked."
            (if is-single-mission
                "Press `p' to return to the full Portfolio Overview, or `V' to zoom/pan in browser Canvas."
              "Press `V' to open an interactive zoomable HTML Canvas in your browser; `g' refreshes live feeds.")
            (unless has-dags
              "Tip: start a tracked DAG anytime with `c' in *Conductor* (choose a Template) or `decknix pipeline start <id>'."))))))

(defun deckmacs-guide-decisions (card-count)
  "Return context-aware guidance for `*Decisions*' flat inbox, or nil.  Pure."
  (when deckmacs-guide-mode
    (deckmacs-guide--format-box
     "Immediate Per-Card Inbox"
     (if (= card-count 0)
         '("All caught up! Press `g' to refresh or open 3-pane *Conductor* anytime with `C-c A d'.")
       '("Move with `n'/`p', then press `1'-`9' to answer ONLY the card under cursor immediately."
         "Use `e' to edit a draft/note before sending, `d'/`z' to defer one card, or `j' to jump to its session.")))))

(defun deckmacs-guide-pr-review (pr plan stale)
  "Return context-aware guidance for `*PR Review*' given PR, PLAN, and STALE.  Pure."
  (when (and deckmacs-guide-mode pr)
    (let* ((auto-draft (and plan (alist-get 'auto_draft plan)))
           (inline (and plan (alist-get 'inline_comments plan)))
           (heading (cond
                     (stale "Stale Review")
                     (auto-draft "Bot / Ops PR")
                     (plan "Staged Review Plan")
                     (t "Manual PR Review")))
           (lines
            (cond
             (stale
              '("Author pushed new commits since your last review."
                "Press `R' to view ONLY the incremental diff since your review (`C-u R' dispatches agent re-review)."
                "Adjust verdict (`v') or inline comments (`e'/`a'/`k'), then `C-c C-c' submits atomically."))
             (auto-draft
              '("Auto-draft plan ready for this bot/ops PR."
                "Press `D' to sanity-check the unified diff, then `S' to ship (`/ship' or approve+merge) or `C-c C-c' to submit review only."))
             (plan
              (list
               (format "Plan ready (%d inline comment%s). Press `n'/`p' to walk threads, `D' for diff, `f' to open file locally."
                       (length inline) (if (= (length inline) 1) "" "s"))
               "Edit body or inline comment with `e', cycle verdict with `v', drop with `k', then `C-c C-c' submits everything atomically."))
             (t
              '("No saved agent plan yet. Press `D' to inspect the diff (`c'/`a' inside diff adds inline comments on that line)."
                "Set verdict with `v', edit review body with `e', then `C-c C-c' submits with all inline comments intact.")))))
      (deckmacs-guide--format-box heading lines))))

;;;###autoload
(defun deckmacs-guide-toggle ()
  "Toggle Training Wheels mode (`deckmacs-guide-mode') and repaint open workbenches."
  (interactive)
  (setq deckmacs-guide-mode (not deckmacs-guide-mode))
  (when (fboundp 'deckmacs-conductor-render-all)
    (when (or (get-buffer "*Conductor: Queue*") (get-buffer "*Conductor: Detail*"))
      (ignore-errors (deckmacs-conductor-render-all))))
  (when-let* ((obuf (get-buffer "*Conductor: Overview*")))
    (when (and (buffer-live-p obuf) (fboundp 'deckmacs-conductor-overview-repaint))
      (with-current-buffer obuf (ignore-errors (deckmacs-conductor-overview-repaint)))))
  (when-let* ((dbuf (get-buffer "*Decisions*")))
    (when (and (buffer-live-p dbuf) (fboundp 'deckmacs-decisions-refresh-buffer))
      (with-current-buffer dbuf (ignore-errors (deckmacs-decisions-refresh-buffer)))))
  (dolist (b (buffer-list))
    (when (and (buffer-live-p b)
               (with-current-buffer b (derived-mode-p 'decknix-pr-review-view-mode))
               (fboundp 'decknix-pr-review-view--paint))
      (with-current-buffer b (ignore-errors (decknix-pr-review-view--paint)))))
  (message "Training Wheels guidance %s (press `H' anytime to toggle)."
           (if deckmacs-guide-mode "ON" "OFF")))

(provide 'deckmacs-guide)
;;; deckmacs-guide.el ends here
