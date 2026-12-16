;;; deckmacs-conductor.el --- 3-pane *Conductor* Emacs workbench (C-c A C) -*- lexical-binding: t; -*-

;;; Commentary:
;; Agent Conductor Slice 3: Discord-style keyboard-first 3-pane Emacs
;; workbench toggled globally with `C-c A C' (`M-x deckmacs-conductor'):
;;
;;   Left   (*Conductor: Channels*)  Channels/topics + unread & P0/P1 counts
;;   Middle (*Conductor: Queue*)     Priority-ranked DecisionCards (P0..P3, pin, filter)
;;   Right  (*Conductor: Detail*)    Selected card context, options, instant 1-9 dispatch
;;
;; Zero subprocesses on paint: all three panes render from the mtime-cached
;; `~/.config/decknix/hub/conductor-summary.json' read via `deckmacs-decisions'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'deckmacs-decisions nil t)
(require 'deckmacs-guide nil t)
(declare-function deckmacs-guide-conductor-channels "deckmacs-guide" ())
(declare-function deckmacs-guide-conductor-queue "deckmacs-guide" ())
(declare-function deckmacs-guide-conductor-detail "deckmacs-guide" (card))
(declare-function deckmacs-guide-toggle "deckmacs-guide" ())

(defgroup deckmacs-conductor nil
  "3-pane Agent Conductor workbench."
  :group 'tools)

(defconst deckmacs-conductor-channels-buffer "*Conductor: Channels*")
(defconst deckmacs-conductor-queue-buffer    "*Conductor: Queue*")
(defconst deckmacs-conductor-detail-buffer   "*Conductor: Detail*")

(defvar deckmacs-conductor--saved-wconf nil
  "Window configuration saved before entering `*Conductor*'.")

(defvar deckmacs-conductor--active-channel nil
  "Currently selected channel name, or nil for All Decisions.")

(defvar deckmacs-conductor--selected-card-id nil
  "Currently selected DecisionCard ID in the Queue/Detail panes.")

(defvar deckmacs-conductor--filter ""
  "Active substring/priority/tag filter for the Queue pane.")

(declare-function decknix-pr-review-view-open "decknix-pr-review-view"
                  (owner repo number &optional url))
(declare-function decknix-sidebar-goto-buffer "decknix-agent-shell-workspace" (buf))
(declare-function deckmacs-conductor-overview "deckmacs-conductor-overview" (&optional mission-id))

(defun deckmacs-conductor--all-decisions (data)
  "Return list of open DecisionCard alists from summary DATA."
  (and (listp data) (alist-get 'decisions data)))

(defun deckmacs-conductor--filtered-decisions (data &optional channel filter)
  "Return open decisions from DATA matching CHANNEL (nil = all) and FILTER."
  (let* ((cards (deckmacs-conductor--all-decisions data))
         (ch (if (eq channel :use-current) deckmacs-conductor--active-channel channel))
         (flt (downcase (string-trim (or filter deckmacs-conductor--filter "")))))
    (seq-filter
     (lambda (c)
       (and (or (null ch) (equal ch (alist-get 'channel c)))
            (or (string-empty-p flt)
                (let* ((prio (format "p%d" (or (alist-get 'priority c) 2)))
                       (hay (downcase
                             (format "%s %s %s %s %s"
                                     prio
                                     (or (alist-get 'channel c) "")
                                     (or (alist-get 'mission_id c) "")
                                     (or (alist-get 'title c) "")
                                     (or (alist-get 'context (alist-get 'payload c)) "")))))
                  (string-match-p (regexp-quote flt) hay)))))
     cards)))

(defun deckmacs-conductor--selected-card (data)
  "Return the currently selected DecisionCard alist from DATA (falling back to first)."
  (let ((visible (deckmacs-conductor--filtered-decisions data :use-current)))
    (or (and deckmacs-conductor--selected-card-id
             (seq-find (lambda (c)
                         (equal (alist-get 'card_id c)
                                deckmacs-conductor--selected-card-id))
                       visible))
        (car visible))))

(defun deckmacs-conductor--format-age (epoch &optional now)
  "Return compact relative age string for unix timestamp EPOCH."
  (if (not (numberp epoch))
      ""
    (let ((secs (max 0 (- (or now (truncate (float-time))) epoch))))
      (cond
       ((< secs 60) (format "%ds" secs))
       ((< secs 3600) (format "%dm" (/ secs 60)))
       ((< secs 86400) (format "%dh" (/ secs 3600)))
       (t (format "%dd" (/ secs 86400)))))))

;; ── Pane Rendering (Pure / Zero-Subprocess) ────────────────────────────────

(defun deckmacs-conductor-render-channels (data)
  "Render the Left Channels rail buffer from DATA."
  (let ((buf (get-buffer-create deckmacs-conductor-channels-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'deckmacs-conductor-channels-mode)
        (deckmacs-conductor-channels-mode))
      (let ((inhibit-read-only t)
            (open (or (and (listp data) (alist-get 'open_decisions data)) 0))
            (p0 (or (and (listp data) (alist-get 'p0_count data)) 0))
            (p1 (or (and (listp data) (alist-get 'p1_count data)) 0))
            (channels (and (listp data) (alist-get 'channels data)))
            (target-pos nil))
        (erase-buffer)
        (insert (propertize "CHANNELS" 'face 'bold) "\n")
        (insert (propertize "──────────────────────" 'face 'font-lock-comment-face) "\n")
        (let* ((sel (null deckmacs-conductor--active-channel))
               (beg (point))
               (badge (cond
                       ((> p0 0) (propertize (format " %d (P0:%d)" open p0) 'face '(:inherit error :weight bold)))
                       ((> p1 0) (propertize (format " %d (P1:%d)" open p1) 'face '(:inherit warning :weight bold)))
                       (t (propertize (format " %d" open) 'face 'font-lock-comment-face)))))
          (when sel (setq target-pos beg))
          (insert (propertize (if sel "▸ ⚑ All" "  ⚑ All")
                              'face (if sel '(:weight bold :inherit highlight) 'bold))
                  badge "\n")
          (add-text-properties beg (point) (list 'deckmacs-conductor-channel :all)))
        (dolist (ch channels)
          (let* ((name (or (alist-get 'name ch) "?"))
                 (cnt (or (alist-get 'open_decisions ch) 0))
                 (cp0 (or (alist-get 'p0_count ch) 0))
                 (cp1 (or (alist-get 'p1_count ch) 0))
                 (pinned (eq (alist-get 'pinned ch) t))
                 (sel (equal name deckmacs-conductor--active-channel))
                 (beg (point))
                 (lead (format "%s%s#%s" (if sel "▸ " "  ") (if pinned "★" "") name))
                 (cnt-str (cond
                           ((> cp0 0) (propertize (format " %d!" cnt) 'face '(:inherit error :weight bold)))
                           ((> cp1 0) (propertize (format " %d" cnt) 'face '(:inherit warning :weight bold)))
                           ((> cnt 0) (propertize (format " %d" cnt) 'face 'default))
                           (t (propertize " 0" 'face 'font-lock-comment-face)))))
            (when sel (setq target-pos beg))
            (insert (propertize (truncate-string-to-width lead 17 nil ?\s "…")
                                'face (if sel '(:weight bold :inherit highlight) 'default))
                    cnt-str "\n")
            (add-text-properties beg (point) (list 'deckmacs-conductor-channel name))))
        (insert "\n"
                (propertize "  [+] new channel\n  [TAB] next pane\n  [H] guide on/off\n  [q] close"
                            'face 'font-lock-comment-face))
        (when-let* ((g (deckmacs-guide-conductor-channels)))
          (insert g))
        (goto-char (or target-pos (point-min)))))
    buf))

(defun deckmacs-conductor-render-queue (data &optional now)
  "Render the Middle Priority Queue buffer from DATA."
  (let ((buf (get-buffer-create deckmacs-conductor-queue-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'deckmacs-conductor-queue-mode)
        (deckmacs-conductor-queue-mode))
      (let* ((inhibit-read-only t)
             (cards (deckmacs-conductor--filtered-decisions data :use-current))
             (selected (deckmacs-conductor--selected-card data))
             (sel-id (and selected (alist-get 'card_id selected)))
             (heading (format "QUEUE · %s%s (%d)"
                              (if deckmacs-conductor--active-channel
                                  (concat "#" deckmacs-conductor--active-channel)
                                "All Decisions")
                              (if (string-empty-p deckmacs-conductor--filter)
                                  ""
                                (format " [/%s]" deckmacs-conductor--filter))
                              (length cards)))
             (target-pos nil))
        (when sel-id
          (setq deckmacs-conductor--selected-card-id sel-id))
        (erase-buffer)
        (insert (propertize heading 'face 'bold) "\n")
        (insert (propertize "────────────────────────────────────────" 'face 'font-lock-comment-face) "\n")
        (when-let* ((g (deckmacs-guide-conductor-queue)))
          (insert g))
        (if (null cards)
            (insert (propertize "  ✓ No open cards in this view.\n" 'face 'success))
          (dolist (c cards)
            (let* ((beg (point))
                   (cid (or (alist-get 'card_id c) "?"))
                   (prio (or (alist-get 'priority c) 2))
                   (pinned (eq (alist-get 'pinned c) t))
                   (sel (equal cid sel-id))
                   (title (or (alist-get 'title c) "(untitled)"))
                   (ch (or (alist-get 'channel c) ""))
                   (mission (or (alist-get 'mission_id c) ""))
                   (age (deckmacs-conductor--format-age (alist-get 'created_at c) now)))
              (when sel (setq target-pos beg))
              (insert (if sel (propertize "▸ " 'face 'bold) "  ")
                      (if pinned (propertize "★" 'face '(:inherit warning :weight bold)) "")
                      (propertize (format "[P%d]" prio)
                                  'face (deckmacs-decisions--priority-face prio))
                      " "
                      (propertize (truncate-string-to-width title 34 nil nil "…")
                                  'face (if sel '(:weight bold :inherit highlight) 'bold))
                      "\n")
              (insert (propertize (format "      %s · #%s · %s\n" age ch mission)
                                  'face 'font-lock-comment-face))
              (add-text-properties beg (point)
                                   (list 'deckmacs-conductor-card-id cid
                                         'deckmacs-decision-card c)))))
        ;; Recent answered Q&A trail on this channel (or all) so inbox zero stays informative.
        (let* ((all-ans (let ((raw (alist-get 'recent_answers data)))
                          (if (vectorp raw) (append raw nil) raw)))
               (ch-filter deckmacs-conductor--active-channel)
               (ans (seq-take
                     (seq-filter (lambda (a)
                                   (or (null ch-filter)
                                       (equal (alist-get 'channel a) ch-filter)))
                                 all-ans)
                     6)))
          (when ans
            (insert "\n"
                    (propertize "RECENT Q&A" 'face '(:inherit font-lock-comment-face :weight bold))
                    "\n"
                    (propertize "────────────────────────────────────────" 'face 'font-lock-comment-face)
                    "\n")
            (dolist (a ans)
              (let ((choice (or (alist-get 'choice a) "ok"))
                    (title (or (alist-get 'title a) "(decision)"))
                    (ch (or (alist-get 'channel a) ""))
                    (age (deckmacs-conductor--format-age (alist-get 'answered_at a) now)))
                (insert (propertize "  ✓ " 'face 'success)
                        (propertize (format "[%s] " choice) 'face 'font-lock-constant-face)
                        (propertize (truncate-string-to-width title 28 nil nil "…")
                                    'face 'font-lock-comment-face)
                        (propertize (format " %s #%s\n" age ch) 'face 'shadow))))))
        (goto-char (or target-pos (point-min)))))
    buf))

(defun deckmacs-conductor-render-detail (data)
  "Render the Right Detail / DecisionCard buffer from DATA."
  (let ((buf (get-buffer-create deckmacs-conductor-detail-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'deckmacs-conductor-detail-mode)
        (deckmacs-conductor-detail-mode))
      (let* ((inhibit-read-only t)
             (card (deckmacs-conductor--selected-card data)))
        (erase-buffer)
        (if (null card)
            (progn
              (insert (propertize "Agent Conductor\n\n" 'face 'bold)
                      (propertize "No open DecisionCard selected.\nPress `g' to refresh or `q' to return to your workspace.\n\n"
                                  'face 'font-lock-comment-face))
              (when-let* ((g (deckmacs-guide-conductor-detail nil)))
                (insert g)))
          (let* ((prio (or (alist-get 'priority card) 2))
                 (pinned (eq (alist-get 'pinned card) t))
                 (score (or (alist-get 'priority_score card) 0))
                 (cid (or (alist-get 'card_id card) "?"))
                 (ch (or (alist-get 'channel card) "decisions"))
                 (mission (or (alist-get 'mission_id card) ""))
                 (title (or (alist-get 'title card) "(untitled)"))
                 (payload (alist-get 'payload card))
                 (ctx (string-trim (or (alist-get 'context payload) "")))
                 (opts (alist-get 'options payload))
                 (idx 0)
                 (beg (point)))
            (insert (if pinned (propertize "★ " 'face 'warning) "")
                    (propertize (format "[P%d]" prio)
                                'face (deckmacs-decisions--priority-face prio))
                    " "
                    (propertize title 'face '(:weight bold :height 1.08))
                    "\n")
            (insert (propertize (format "Channel: #%s   Mission: %s   Card: %s   Score: %d\n"
                                        ch mission cid score)
                                'face 'font-lock-comment-face))
            (when-let* ((dags (and (listp data) (alist-get 'pipelines data)))
                        (dag (seq-find (lambda (p) (equal (alist-get 'mission_id p) mission)) dags))
                        (bar (alist-get 'phase_bar dag)))
              (insert (propertize "Pipeline: " 'face 'bold)
                      (propertize bar 'face 'font-lock-keyword-face)
                      "\n"))
            (insert (propertize "────────────────────────────────────────────────────────\n\n"
                                'face 'font-lock-comment-face))
            (insert (propertize "Context\n" 'face 'bold))
            (if (string-empty-p ctx)
                (insert (propertize "  (no additional context)\n\n" 'face 'font-lock-comment-face))
              (dolist (ln (split-string ctx "\n"))
                (insert "  " ln "\n"))
              (insert "\n"))
            (insert (propertize "Options (press 1-9 to dispatch immediately)\n" 'face 'bold))
            (dolist (o opts)
              (setq idx (1+ idx))
              (let ((k (format "%s" (or (alist-get 'key o) idx)))
                    (lbl (or (alist-get 'label o) ""))
                    (rec (eq (alist-get 'recommended o) t))
                    (destr (eq (alist-get 'destructive o) t)))
                (insert (format "  [%d] %-12s %s%s%s\n"
                                idx k lbl
                                (if rec (propertize "  [recommended]" 'face 'success) "")
                                (if destr (propertize "  [confirm]" 'face 'error) "")))))
            (insert "\n"
                    (propertize "Keys: 1-9 decide · a reply · e edit · c compose · T topic-ctx · d/z defer · ! pin · M map · m DAG · l log · A attach · H guide · q quit\n\n"
                                'face 'font-lock-comment-face))
            (when-let* ((g (deckmacs-guide-conductor-detail card)))
              (insert g))
            (add-text-properties beg (point) (list 'deckmacs-decision-card card))))
        (when (fboundp 'deckmacs-flake-inputs-insert-workbench-footer)
          (deckmacs-flake-inputs-insert-workbench-footer))
        (goto-char (point-min))))
    buf))

(defun deckmacs-conductor-render-all (&optional data now)
  "Render all three `*Conductor*' panes from DATA (or cached `conductor-summary.json')."
  (let ((d (or data (deckmacs-decisions--read))))
    (deckmacs-conductor-render-channels d)
    (deckmacs-conductor-render-queue d now)
    (deckmacs-conductor-render-detail d)
    d))

;; ── Interactive Commands ───────────────────────────────────────────────────

(defun deckmacs-conductor--active-card ()
  "Return the currently selected DecisionCard alist."
  (or (deckmacs-conductor--selected-card (deckmacs-decisions--read))
      (user-error "No DecisionCard selected")))

(defun deckmacs-conductor-cycle-pane (&optional reverse)
  "Cycle focus across the 3 `*Conductor*' panes (backwards when REVERSE)."
  (interactive "P")
  (let* ((order (list deckmacs-conductor-channels-buffer
                      deckmacs-conductor-queue-buffer
                      deckmacs-conductor-detail-buffer))
         (ring (if reverse (reverse order) order))
         (cur (buffer-name (current-buffer)))
         (idx (or (cl-position cur ring :test #'equal) -1))
         (next-name (nth (mod (1+ idx) (length ring)) ring))
         (win (and next-name (get-buffer-window next-name))))
    (when win (select-window win))))

(defun deckmacs-conductor-cycle-pane-back ()
  "Cycle focus backwards across the 3 `*Conductor*' panes."
  (interactive)
  (deckmacs-conductor-cycle-pane t))

(defun deckmacs-conductor-channel-move (delta)
  "Move DELTA lines in Channels rail and update Queue + Detail panes."
  (forward-line delta)
  (when-let* ((ch (get-text-property (line-beginning-position) 'deckmacs-conductor-channel)))
    (setq deckmacs-conductor--active-channel (if (eq ch :all) nil ch)
          deckmacs-conductor--selected-card-id nil)
    (deckmacs-conductor-render-all)))

(defun deckmacs-conductor-channel-next ()
  "Select the next channel."
  (interactive)
  (deckmacs-conductor-channel-move 1))

(defun deckmacs-conductor-channel-prev ()
  "Select the previous channel."
  (interactive)
  (deckmacs-conductor-channel-move -1))

(defun deckmacs-conductor-queue-move (dir)
  "Move to next (DIR > 0) or previous (DIR < 0) card in Queue and update Detail."
  (let* ((data (deckmacs-decisions--read))
         (cards (deckmacs-conductor--filtered-decisions data :use-current))
         (ids (mapcar (lambda (c) (alist-get 'card_id c)) cards))
         (cur (or (cl-position deckmacs-conductor--selected-card-id ids :test #'equal) 0))
         (next-idx (max 0 (min (1- (length ids)) (+ cur dir)))))
    (when ids
      (setq deckmacs-conductor--selected-card-id (nth next-idx ids))
      (deckmacs-conductor-render-queue data)
      (deckmacs-conductor-render-detail data))))

(defun deckmacs-conductor-queue-next ()
  "Select next DecisionCard in Queue."
  (interactive)
  (deckmacs-conductor-queue-move 1))

(defun deckmacs-conductor-queue-prev ()
  "Select previous DecisionCard in Queue."
  (interactive)
  (deckmacs-conductor-queue-move -1))

(defun deckmacs-conductor-answer-digit ()
  "Immediately answer the active DecisionCard using pressed digit `1'-`9'."
  (interactive)
  (let* ((ev last-command-event)
         (digit (and (characterp ev) (char-to-string ev)))
         (card (deckmacs-conductor--active-card))
         (opts (alist-get 'options (alist-get 'payload card)))
         (idx (and digit (1- (string-to-number digit))))
         (by-key (and digit (deckmacs-decisions--option-for-key card digit)))
         (by-pos (and idx (< idx (length opts)) (nth idx opts)))
         (choice (or (and by-key (alist-get 'key by-key))
                     (and by-pos (alist-get 'key by-pos))
                     digit))
         (cid (alist-get 'card_id card))
         (destr (and (or by-key by-pos)
                     (eq (alist-get 'destructive (or by-key by-pos)) t))))
    (when (and destr
               (not (yes-or-no-p
                     (format "Destructive/irreversible choice `%s' on %s. Proceed? "
                             choice (or (alist-get 'title card) cid)))))
      (user-error "Cancelled"))
    (funcall deckmacs-decisions-command-runner
             (format "answer-%s" cid)
             (list "bus" "answer" cid "--choice" (format "%s" choice)))))

(defun deckmacs-conductor-toggle-pin ()
  "Toggle priority pin (`!') on the active DecisionCard."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (cid (alist-get 'card_id card))
         (pinned (eq (alist-get 'pinned card) t)))
    (funcall deckmacs-decisions-command-runner
             (format "pin-%s" cid)
             (append (list "bus" "pin" cid) (when pinned (list "--unpin"))))))

(defun deckmacs-conductor-defer ()
  "Defer / snooze the active DecisionCard."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (cid (alist-get 'card_id card))
         (dur (completing-read "Defer for: " '("30m" "2h" "4h" "1d") nil nil nil nil "2h")))
    (funcall deckmacs-decisions-command-runner
             (format "defer-%s" cid)
             (list "bus" "defer" cid "--until" dur))))

(defun deckmacs-conductor-answer-prompt ()
  "Prompt for a choice/reply and answer the active DecisionCard immediately."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (cid (alist-get 'card_id card))
         (opts (alist-get 'options (alist-get 'payload card)))
         (keys (mapcar (lambda (o) (format "%s" (alist-get 'key o))) opts))
         (choice (completing-read "Choice / reply: " keys nil nil)))
    (when (string-empty-p (string-trim choice))
      (user-error "Choice cannot be empty"))
    (funcall deckmacs-decisions-command-runner
             (format "answer-%s" cid)
             (list "bus" "answer" cid "--choice" choice))))

(defun deckmacs-conductor-edit-and-answer ()
  "Edit text/note and answer the active DecisionCard immediately."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (cid (alist-get 'card_id card))
         (text (read-string "Message / edited draft: ")))
    (when (string-empty-p (string-trim text))
      (user-error "Message cannot be empty"))
    (funcall deckmacs-decisions-command-runner
             (format "answer-%s" cid)
             (list "bus" "answer" cid "--choice" "reply" "--edit" text))))

(defun deckmacs-conductor-create-channel ()
  "Create a new Conductor channel asynchronously."
  (interactive)
  (let* ((name (string-trim (read-string "New channel name (without #): ")))
         (desc (read-string "Description: ")))
    (when (string-empty-p name)
      (user-error "Channel name cannot be empty"))
    (funcall deckmacs-decisions-command-runner
             (format "ch-%s" name)
             (list "bus" "channels" "create" name "--description" desc))))

(defun deckmacs-conductor-filter ()
  "Filter the Queue pane by text, tag, or priority (e.g. `P0', `ships')."
  (interactive)
  (setq deckmacs-conductor--filter
        (read-string "Filter queue (blank clears): " deckmacs-conductor--filter)
        deckmacs-conductor--selected-card-id nil)
  (deckmacs-conductor-render-all))

(defun deckmacs-conductor-clear-filter ()
  "Clear active Queue filter."
  (interactive)
  (setq deckmacs-conductor--filter "")
  (deckmacs-conductor-render-all))

(defun deckmacs-conductor-open-pr-review ()
  "Open `*PR Review*' for the active card if its mission/subject is `owner/repo#N'."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (subj (or (alist-get 'subject (alist-get 'payload card))
                   (alist-get 'mission_id card) "")))
    (unless (string-match "\\`\\([^/]+\\)/\\([^#]+\\)#\\([0-9]+\\)\\'" subj)
      (user-error "Selected card (%s) is not a GitHub PR" subj))
    (unless (fboundp 'decknix-pr-review-view-open)
      (user-error "PR review view is not loaded"))
    (decknix-pr-review-view-open (match-string 1 subj)
                                 (match-string 2 subj)
                                 (string-to-number (match-string 3 subj)))))

(defun deckmacs-conductor-jump-session ()
  "Jump to the originating live `agent-shell' session for the active card."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (bname (alist-get 'buffer (alist-get 'payload card)))
         (target (and (stringp bname) (get-buffer bname))))
    (unless (buffer-live-p target)
      (user-error "No live session buffer found for this card"))
    (deckmacs-conductor-quit)
    (if (fboundp 'decknix-sidebar-goto-buffer)
        (decknix-sidebar-goto-buffer target)
      (pop-to-buffer target))))

(defun deckmacs-conductor-mission-dag ()
  "Open `*Conductor: Overview*' showing the active card's single-mission Phase DAG."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (mission (or (alist-get 'mission_id card) "")))
    (unless (fboundp 'deckmacs-conductor-overview)
      (user-error "Conductor overview module is not loaded"))
    (deckmacs-conductor-overview (if (string-empty-p mission) nil mission))))

(defconst deckmacs-conductor-compose-buffer "*Conductor Compose*")

(defvar deckmacs-conductor-compose-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'deckmacs-conductor-compose-submit)
    (define-key map (kbd "C-c C-k") #'deckmacs-conductor-compose-cancel)
    map)
  "Keymap for `deckmacs-conductor-compose-mode'.")

(define-derived-mode deckmacs-conductor-compose-mode text-mode "Conductor-Compose"
  "Lightweight directive composer for `*Conductor*' (`C-c C-c' publish, `C-c C-k' cancel)."
  (setq header-line-format
        " Conductor Compose   C-c C-c publish directive immediately · C-c C-k cancel"))

(defun deckmacs-conductor--parse-compose-buffer (raw)
  "Parse RAW `*Conductor Compose*' buffer into plist (:channel :key :template :priority :text).  Pure."
  (let ((lines (split-string (or raw "") "\n"))
        (ch "decisions")
        (key "")
        (tpl "")
        (prio "2")
        (in-body nil)
        (body nil))
    (dolist (ln lines)
      (cond
       (in-body (push ln body))
       ((string-match "\\`#.*" ln) nil)
       ((string-match "\\`Channel:[ \t]*\\(.*\\)\\'" ln)
        (setq ch (string-trim (replace-regexp-in-string "\\`#" "" (match-string 1 ln)))))
       ((string-match "\\`Key:[ \t]*\\(.*\\)\\'" ln)
        (setq key (string-trim (match-string 1 ln))))
       ((string-match "\\`Template:[ \t]*\\(.*\\)\\'" ln)
        (setq tpl (string-trim (match-string 1 ln))))
       ((string-match "\\`Priority:[ \t]*P?\\([0-3]\\)\\'" ln)
        (setq prio (match-string 1 ln)))
       ((string-match "\\`---" ln)
        (setq in-body t))
       (t nil)))
    (list :channel (if (string-empty-p ch) "decisions" ch)
          :key key
          :template (if (member tpl '("" "none")) nil tpl)
          :priority prio
          :text (string-trim (mapconcat #'identity (nreverse body) "\n")))))

(defun deckmacs-conductor-compose-submit ()
  "Publish the directive in `*Conductor Compose*' immediately via `decknix conductor compose'."
  (interactive)
  (let* ((parsed (deckmacs-conductor--parse-compose-buffer (buffer-string)))
         (ch (plist-get parsed :channel))
         (key (plist-get parsed :key))
         (tpl (plist-get parsed :template))
         (prio (plist-get parsed :priority))
         (text (plist-get parsed :text)))
    (when (string-empty-p text)
      (user-error "Directive body cannot be empty"))
    (let* ((mission-key (if (string-empty-p key)
                            (format "%s-%d" ch (truncate (float-time)))
                          key))
           (args (append (list "conductor" "compose"
                               "--channel" ch
                               "--key" mission-key
                               "--priority" prio
                               "--text" text)
                         (when tpl (list "--template" tpl)))))
      (funcall deckmacs-decisions-command-runner (format "compose-%s" mission-key) args)
      (quit-window t))))

(defun deckmacs-conductor-compose-cancel ()
  "Abort directive composition."
  (interactive)
  (quit-window t)
  (message "Directive cancelled."))

;;;###autoload
(defun deckmacs-conductor-compose ()
  "Open `*Conductor Compose*' to push a Directive packet without waiting for any agent."
  (interactive)
  (let ((ch (or deckmacs-conductor--active-channel "decisions"))
        (buf (get-buffer-create deckmacs-conductor-compose-buffer)))
    (with-current-buffer buf
      (deckmacs-conductor-compose-mode)
      (erase-buffer)
      (insert (format "Channel:  %s\n" ch)
              "Key:      \n"
              "Template: none\n"
              "Priority: P2\n"
              "# Templates: none | pr-delivery | bot-pr-ship | multi-model-review | multi-repo-rollout\n"
              "---\n"))
    (pop-to-buffer buf)
    (goto-char (point-max))))

(defun deckmacs-conductor-tail-log ()
  "Open the live worker log file (`auto-revert-tail-mode') for the active card."
  (interactive)
  (let* ((card (deckmacs-conductor--active-card))
         (payload (alist-get 'payload card))
         (mission (or (alist-get 'mission_id card) ""))
         (explicit (alist-get 'log_path payload))
         (safe (replace-regexp-in-string "[^A-Za-z0-9]" "_" mission))
         (logs-dir (expand-file-name "~/.local/state/decknix/conductor/logs"))
         (found (or (and (stringp explicit) (file-readable-p explicit) explicit)
                    (and (file-directory-p logs-dir)
                         (car (directory-files logs-dir t (concat "\\`" (regexp-quote safe) "-.*\\.log\\'")))))) )
    (unless found
      (user-error "No worker log file found yet for %s (run `decknix conductor tick')" mission))
    (let ((buf (find-file-other-window found)))
      (with-current-buffer buf
        (read-only-mode 1)
        (auto-revert-tail-mode 1)
        (goto-char (point-max)))
      buf)))

(defun deckmacs-conductor-topic-context (&optional add-note)
  "Inspect the active channel's Shared Topic Context (`decknix conductor context').
With prefix argument ADD-NOTE (`C-u T'), prompt to append a durable note line
to the topic's shared context first."
  (interactive "P")
  (let* ((ch (or deckmacs-conductor--active-channel "decisions"))
         (note (when add-note
                 (string-trim (read-string (format "Add durable note to #%s: " ch)))))
         (args (if (and note (not (string-empty-p note)))
                   (list "conductor" "context" ch "--add-note" note)
                 (list "conductor" "context" ch)))
         (buf (get-buffer-create (format "*Conductor Context: #%s*" ch))))
    (with-current-buffer buf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (propertize (format "Loading Shared Topic Context for #%s...\n" ch)
                            'face 'font-lock-comment-face))
        (special-mode)))
    (pop-to-buffer buf)
    (make-process
     :name (format "decknix-topic-ctx-%s" ch)
     :buffer nil
     :command (cons deckmacs-decisions-cli args)
     :noquery t
     :filter (lambda (_proc chunk)
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (let ((inhibit-read-only t))
                     (when (string-prefix-p "Loading Shared Topic Context" (buffer-string))
                       (erase-buffer))
                     (goto-char (point-max))
                     (insert chunk)))))
     :sentinel (lambda (_proc _ev)
                 (when (buffer-live-p buf)
                   (with-current-buffer buf
                     (goto-char (point-min))))))))

(defun deckmacs-conductor-refresh ()
  "Refresh summary from `decknix bus export-summary' and re-render all 3 panes."
  (interactive)
  (setq deckmacs-decisions--cache-mtime nil)
  (deckmacs-conductor-render-all)
  (funcall deckmacs-decisions-command-runner "refresh" '("bus" "export-summary")))

(defun deckmacs-conductor-quit ()
  "Close the 3-pane `*Conductor*' workbench and restore previous window layout."
  (interactive)
  (when (window-configuration-p deckmacs-conductor--saved-wconf)
    (set-window-configuration deckmacs-conductor--saved-wconf)
    (setq deckmacs-conductor--saved-wconf nil)))

;; ── Keymaps & Major Modes ──────────────────────────────────────────────────

(defun deckmacs-conductor--bind-shared-keys (map)
  "Bind shared Conductor keys on MAP."
  (define-key map (kbd "TAB") #'deckmacs-conductor-cycle-pane)
  (define-key map (kbd "<backtab>") #'deckmacs-conductor-cycle-pane-back)
  (define-key map (kbd "+") #'deckmacs-conductor-create-channel)
  (define-key map (kbd "N") #'deckmacs-conductor-create-channel)
  (define-key map (kbd "c") #'deckmacs-conductor-compose)
  (define-key map (kbd "/") #'deckmacs-conductor-filter)
  (define-key map (kbd "C") #'deckmacs-conductor-clear-filter)
  (define-key map (kbd "a") #'deckmacs-conductor-answer-prompt)
  (define-key map (kbd "A") #'deckmacs-conductor-jump-session)
  (define-key map (kbd "l") #'deckmacs-conductor-tail-log)
  (define-key map (kbd "e") #'deckmacs-conductor-edit-and-answer)
  (define-key map (kbd "d") #'deckmacs-conductor-defer)
  (define-key map (kbd "z") #'deckmacs-conductor-defer)
  (define-key map (kbd "!") #'deckmacs-conductor-toggle-pin)
  (define-key map (kbd "M") #'deckmacs-conductor-overview)
  (define-key map (kbd "m") #'deckmacs-conductor-mission-dag)
  (define-key map (kbd "T") #'deckmacs-conductor-topic-context)
  (define-key map (kbd "v") #'deckmacs-conductor-open-pr-review)
  (define-key map (kbd "J") #'deckmacs-conductor-jump-session)
  (define-key map (kbd "H") #'deckmacs-guide-toggle)
  (define-key map (kbd "g") #'deckmacs-conductor-refresh)
  (define-key map (kbd "q") #'deckmacs-conductor-quit)
  (dotimes (i 9)
    (define-key map (kbd (number-to-string (1+ i))) #'deckmacs-conductor-answer-digit))
  map)

(defvar deckmacs-conductor-channels-mode-map
  (let ((map (deckmacs-conductor--bind-shared-keys (make-sparse-keymap))))
    (define-key map (kbd "j") #'deckmacs-conductor-channel-next)
    (define-key map (kbd "n") #'deckmacs-conductor-channel-next)
    (define-key map (kbd "k") #'deckmacs-conductor-channel-prev)
    (define-key map (kbd "p") #'deckmacs-conductor-channel-prev)
    (define-key map (kbd "RET") #'deckmacs-conductor-cycle-pane)
    map))

(defvar deckmacs-conductor-queue-mode-map
  (let ((map (deckmacs-conductor--bind-shared-keys (make-sparse-keymap))))
    (define-key map (kbd "j") #'deckmacs-conductor-queue-next)
    (define-key map (kbd "n") #'deckmacs-conductor-queue-next)
    (define-key map (kbd "k") #'deckmacs-conductor-queue-prev)
    (define-key map (kbd "p") #'deckmacs-conductor-queue-prev)
    (define-key map (kbd "RET") #'deckmacs-conductor-cycle-pane)
    map))

(defvar deckmacs-conductor-detail-mode-map
  (deckmacs-conductor--bind-shared-keys (make-sparse-keymap)))

(define-derived-mode deckmacs-conductor-channels-mode special-mode "Conductor-Ch"
  "Left Channels pane of `*Conductor*'."
  (setq truncate-lines t))

(define-derived-mode deckmacs-conductor-queue-mode special-mode "Conductor-Q"
  "Middle Queue pane of `*Conductor*'."
  (setq truncate-lines t))

(define-derived-mode deckmacs-conductor-detail-mode special-mode "Conductor-Detail"
  "Right Detail pane of `*Conductor*'."
  (setq truncate-lines nil))

(defun deckmacs-conductor--active-p ()
  "Non-nil when the current frame is displaying the 3-pane `*Conductor*'."
  (and (get-buffer-window deckmacs-conductor-queue-buffer)
       (get-buffer-window deckmacs-conductor-detail-buffer)))

;;;###autoload
(defun deckmacs-conductor ()
  "Toggle the 3-pane `*Conductor*' workbench (`C-c A C')."
  (interactive)
  (if (deckmacs-conductor--active-p)
      (deckmacs-conductor-quit)
    (setq deckmacs-conductor--saved-wconf (current-window-configuration))
    (deckmacs-conductor-render-all)
    (delete-other-windows)
    (let* ((w-ch (selected-window))
           (w-q (split-window-right 25))
           (w-det (with-selected-window w-q (split-window-right 44))))
      (set-window-buffer w-ch deckmacs-conductor-channels-buffer)
      (set-window-buffer w-q deckmacs-conductor-queue-buffer)
      (set-window-buffer w-det deckmacs-conductor-detail-buffer)
      (select-window w-q))))

(provide 'deckmacs-conductor)
;;; deckmacs-conductor.el ends here
