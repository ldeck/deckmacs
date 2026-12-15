;;; deckmacs-decisions.el --- Unified DecisionCard inbox & sidebar badge -*- lexical-binding: t; -*-

;;; Commentary:
;; Agent Conductor Slice 2: pure, mtime-cached reader of
;; `~/.config/decknix/hub/conductor-summary.json' (written atomically by
;; `decknix bus' and `decknix router tick').
;;
;; - Renders a compact 1-line `Decisions' badge in `*Agent Sidebar*' (zero
;;   subprocesses on paint; click or RET opens `*Decisions*').
;; - Provides the `*Decisions*' immediate-dispatch inbox (`M-x deckmacs-decisions'):
;;   press `1'-`9' to answer a single card immediately (dispatching its
;;   `on_answer' action asynchronously without batching), `e' to edit a draft or
;;   add a note, `d'/`z' to defer/snooze one card without blocking others, `j'
;;   to jump to the originating live session, and `g' to refresh.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'deckmacs-guide nil t)
(declare-function deckmacs-guide-decisions "deckmacs-guide" (card-count))
(declare-function deckmacs-guide-toggle "deckmacs-guide" ())

(defgroup deckmacs-decisions nil
  "Agent Conductor DecisionCard inbox and sidebar badge."
  :group 'tools)

(defcustom deckmacs-decisions-summary-file
  (expand-file-name "~/.config/decknix/hub/conductor-summary.json")
  "Path to the atomic Conductor summary JSON feed."
  :type 'file
  :group 'deckmacs-decisions)

(defvar deckmacs-decisions--cache-mtime nil)
(defvar deckmacs-decisions--cache-data nil)

(defvar deckmacs-decisions-command-runner #'deckmacs-decisions--default-run-async
  "Function `(LABEL ARGS)' executing `decknix' asynchronously.  Replaceable in tests.")

(declare-function agent-shell-buffers "ext:agent-shell")
(declare-function decknix-sidebar-goto-buffer "decknix-agent-shell-workspace" (buf))

(defun deckmacs-decisions--read (&optional path)
  "Return parsed JSON alist from PATH (default `deckmacs-decisions-summary-file').
Cached by file mtime so sidebar repaints do zero parsing unless updated."
  (let* ((file (or path deckmacs-decisions-summary-file))
         (attrs (and (file-exists-p file) (file-attributes file)))
         (mt (and attrs (file-attribute-modification-time attrs))))
    (cond
     ((null mt)
      (when (equal file deckmacs-decisions-summary-file)
        (setq deckmacs-decisions--cache-mtime nil
              deckmacs-decisions--cache-data nil))
      nil)
     ((and (equal file deckmacs-decisions-summary-file)
           (equal mt deckmacs-decisions--cache-mtime))
      deckmacs-decisions--cache-data)
     (t
      (let ((data (condition-case nil
                      (let ((json-object-type 'alist)
                            (json-array-type 'list)
                            (json-key-type 'symbol))
                        (json-read-file file))
                    (error nil))))
        (when (equal file deckmacs-decisions-summary-file)
          (setq deckmacs-decisions--cache-mtime mt
                deckmacs-decisions--cache-data data))
        data)))))

(defvar deckmacs-decisions--footer-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'deckmacs-decisions)
    (define-key map [mouse-1] #'deckmacs-decisions)
    map)
  "Keymap on the sidebar Decisions badge line.")

(defun deckmacs-decisions-format-footer (data width)
  "Format a compact 1-line Decisions badge from DATA for WIDTH.
Returns nil when DATA is nil or has zero open decisions."
  (when (listp data)
    (let* ((open (or (alist-get 'open_decisions data) 0))
           (p0 (or (alist-get 'p0_count data) 0))
           (p1 (or (alist-get 'p1_count data) 0)))
      (when (> open 0)
        (let* ((avail-w (max 24 (or width 48)))
               (lead "  ⚑ Decisions")
               (detail (cond
                        ((and (> p0 0) (> p1 0)) (format " (%d P0 · %d P1)" p0 p1))
                        ((> p0 0) (format " (%d P0)" p0))
                        ((> p1 0) (format " (%d P1)" p1))
                        (t "")))
               (right (format "%d open%s" open detail))
               (face (cond
                      ((> p0 0) '(:inherit error :weight bold))
                      ((> p1 0) '(:inherit warning :weight bold))
                      (t 'font-lock-keyword-face)))
               (pad (max 1 (- avail-w (string-width lead) (string-width right)))))
          (propertize
           (concat (propertize lead 'face face)
                   (make-string pad ?\s)
                   (propertize right 'face face))
           'mouse-face 'highlight
           'keymap deckmacs-decisions--footer-map
           'deckmacs-decisions-footer t
           'help-echo (format "Agent Conductor: %d open DecisionCard(s) (%d P0, %d P1)\nClick or press RET to open *Decisions* and answer individually."
                              open p0 p1)))))))

(defun deckmacs-decisions-render-footer (line-num width)
  "Insert a 1-line Decisions badge at point for WIDTH when open decisions exist."
  (when-let* ((data (deckmacs-decisions--read))
              (line (deckmacs-decisions-format-footer data width)))
    (insert line "\n")
    (setq line-num (1+ line-num)))
  line-num)

(defun deckmacs-decisions--default-run-async (label args)
  "Run `decknix' with ARGS asynchronously; refresh `*Decisions*' on completion."
  (let ((exe (or (executable-find "decknix") "decknix"))
        (out-buf (get-buffer-create " *decknix-decisions-out*")))
    (with-current-buffer out-buf
      (let ((inhibit-read-only t))
        (erase-buffer)))
    (make-process
     :name (format "decknix-decisions-%s" label)
     :buffer out-buf
     :command (cons exe args)
     :noquery t
     :sentinel
     (lambda (proc _ev)
       (when (memq (process-status proc) '(exit signal))
         (setq deckmacs-decisions--cache-mtime nil)
         (when-let* ((buf (get-buffer "*Decisions*")))
           (when (buffer-live-p buf)
             (with-current-buffer buf
               (deckmacs-decisions-refresh-buffer))))
         (if (= (process-exit-status proc) 0)
             (message "Decision %s complete." label)
           (message "Decision %s failed: %s"
                    label
                    (with-current-buffer out-buf (string-trim (buffer-string))))))))))

(defun deckmacs-decisions--card-at-point ()
  "Return the DecisionCard alist at point, or signal user-error."
  (or (get-text-property (point) 'deckmacs-decision-card)
      (get-text-property (line-beginning-position) 'deckmacs-decision-card)
      (user-error "Move point onto a DecisionCard first")))

(defun deckmacs-decisions--option-for-key (card key)
  "Return the option alist matching KEY on CARD, or nil."
  (let* ((payload (alist-get 'payload card))
         (opts (alist-get 'options payload)))
    (seq-find (lambda (o)
                (string-equal-ignore-case (format "%s" (or (alist-get 'key o) "")) key))
              opts)))

(defun deckmacs-decisions-answer-choice (choice &optional edit note)
  "Immediately answer the DecisionCard at point with CHOICE (and optional EDIT/NOTE)."
  (let* ((card (deckmacs-decisions--card-at-point))
         (cid (alist-get 'card_id card))
         (title (or (alist-get 'title card) cid))
         (opt (deckmacs-decisions--option-for-key card choice))
         (destructive (and opt (eq (alist-get 'destructive opt) t))))
    (when (and destructive
               (not (yes-or-no-p
                     (format "Destructive/irreversible choice `%s' on %s. Proceed? "
                             choice title))))
      (user-error "Cancelled"))
    (let ((args (append (list "bus" "answer" cid "--choice" choice)
                        (when (and (stringp edit) (not (string-empty-p edit)))
                          (list "--edit" edit))
                        (when (and (stringp note) (not (string-empty-p note)))
                          (list "--note" note)))))
      (funcall deckmacs-decisions-command-runner (format "answer-%s" cid) args))))

(defun deckmacs-decisions-answer-digit ()
  "Answer the DecisionCard at point using the pressed digit key (`1'-`9')."
  (interactive)
  (let* ((ev last-command-event)
         (digit (and (characterp ev) (char-to-string ev))))
    (unless (and digit (string-match-p "\\`[1-9]\\'" digit))
      (user-error "Not a digit choice"))
    (let* ((card (deckmacs-decisions--card-at-point))
           (opts (alist-get 'options (alist-get 'payload card)))
           (idx (1- (string-to-number digit)))
           (by-key (deckmacs-decisions--option-for-key card digit))
           (by-pos (and (< idx (length opts)) (nth idx opts)))
           (choice (or (and by-key (alist-get 'key by-key))
                       (and by-pos (alist-get 'key by-pos))
                       digit)))
      (deckmacs-decisions-answer-choice (format "%s" choice)))))

(defun deckmacs-decisions-answer-prompt ()
  "Prompt for a choice key or custom reply and immediately answer card at point."
  (interactive)
  (let* ((card (deckmacs-decisions--card-at-point))
         (opts (alist-get 'options (alist-get 'payload card)))
         (keys (mapcar (lambda (o) (format "%s" (alist-get 'key o))) opts))
         (choice (completing-read "Choice / reply: " keys nil nil)))
    (when (string-empty-p (string-trim choice))
      (user-error "Choice cannot be empty"))
    (deckmacs-decisions-answer-choice choice)))

(defun deckmacs-decisions-edit-and-answer ()
  "Edit response text / add a note and immediately dispatch answer for card at point."
  (interactive)
  (let* ((card (deckmacs-decisions--card-at-point))
         (opts (alist-get 'options (alist-get 'payload card)))
         (keys (mapcar (lambda (o) (format "%s" (alist-get 'key o))) opts))
         (choice (if keys (completing-read "Choice: " keys nil nil nil nil (car keys)) "reply"))
         (text (read-string "Edited text / message: ")))
    (deckmacs-decisions-answer-choice choice text nil)))

(defun deckmacs-decisions-defer ()
  "Defer / snooze the DecisionCard at point without affecting any other card."
  (interactive)
  (let* ((card (deckmacs-decisions--card-at-point))
         (cid (alist-get 'card_id card))
         (dur (completing-read "Defer for: " '("30m" "2h" "4h" "1d") nil nil nil nil "2h")))
    (funcall deckmacs-decisions-command-runner
             (format "defer-%s" cid)
             (list "bus" "defer" cid "--until" dur))))

(defun deckmacs-decisions-jump-session ()
  "Jump to the live session buffer associated with the DecisionCard at point."
  (interactive)
  (let* ((card (deckmacs-decisions--card-at-point))
         (payload (alist-get 'payload card))
         (buf-name (alist-get 'buffer payload))
         (target (and (stringp buf-name) (get-buffer buf-name))))
    (unless (buffer-live-p target)
      (user-error "No live session buffer found for this card"))
    (if (fboundp 'decknix-sidebar-goto-buffer)
        (decknix-sidebar-goto-buffer target)
      (pop-to-buffer target))))

(defun deckmacs-decisions-refresh ()
  "Run `decknix bus export-summary' asynchronously and repaint `*Decisions*'."
  (interactive)
  (funcall deckmacs-decisions-command-runner "refresh" '("bus" "export-summary")))

(defun deckmacs-decisions-next-card ()
  "Move point to the next DecisionCard heading."
  (interactive)
  (let ((next (next-single-property-change (point) 'deckmacs-decision-card-start)))
    (when next
      (let ((start (if (get-text-property next 'deckmacs-decision-card-start)
                       next
                     (next-single-property-change next 'deckmacs-decision-card-start))))
        (when start (goto-char start))))))

(defun deckmacs-decisions-prev-card ()
  "Move point to the previous DecisionCard heading."
  (interactive)
  (let ((prev (previous-single-property-change (point) 'deckmacs-decision-card-start)))
    (when prev
      (let ((start (if (get-text-property prev 'deckmacs-decision-card-start)
                       prev
                     (previous-single-property-change prev 'deckmacs-decision-card-start))))
        (when start (goto-char start))))))

(defvar deckmacs-decisions-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'deckmacs-decisions-next-card)
    (define-key map (kbd "p") #'deckmacs-decisions-prev-card)
    (define-key map (kbd "a") #'deckmacs-decisions-answer-prompt)
    (define-key map (kbd "e") #'deckmacs-decisions-edit-and-answer)
    (define-key map (kbd "d") #'deckmacs-decisions-defer)
    (define-key map (kbd "z") #'deckmacs-decisions-defer)
    (define-key map (kbd "j") #'deckmacs-decisions-jump-session)
    (define-key map (kbd "H") #'deckmacs-guide-toggle)
    (define-key map (kbd "g") #'deckmacs-decisions-refresh)
    (define-key map (kbd "q") #'quit-window)
    (dotimes (i 9)
      (define-key map (kbd (number-to-string (1+ i))) #'deckmacs-decisions-answer-digit))
    map)
  "Keymap for `deckmacs-decisions-mode'.")

(define-derived-mode deckmacs-decisions-mode special-mode "Decisions"
  "Major mode for the Agent Conductor unified DecisionCard inbox."
  (setq truncate-lines nil
        header-line-format
        " Decisions   1-9 decide immediately · a reply · e edit · d/z defer · j session · H guide · g refresh · q quit"))

(defun deckmacs-decisions--priority-face (prio)
  "Return display face for numeric priority PRIO (0..3)."
  (pcase prio
    (0 '(:inherit error :weight bold))
    (1 '(:inherit warning :weight bold))
    (2 'font-lock-keyword-face)
    (_ 'font-lock-comment-face)))

(defun deckmacs-decisions-refresh-buffer ()
  "Re-render `*Decisions*' from `deckmacs-decisions-summary-file'."
  (let ((inhibit-read-only t)
        (pt (point))
        (data (deckmacs-decisions--read)))
    (erase-buffer)
    (insert (propertize "Agent Conductor: DecisionCard Inbox" 'face 'bold) "\n")
    (insert (propertize "Answer any card individually (`1'-`9', `a', `e') for immediate dispatch, or `d'/`z' to defer.\n\n"
                        'face 'font-lock-comment-face))
    (let ((cards (and (listp data) (alist-get 'decisions data))))
      (when-let* ((g (deckmacs-guide-decisions (length cards))))
        (insert g))
      (if (null cards)
          (insert (propertize "✓ No open decisions waiting on you.\n" 'face 'success))
        (insert (format "Open: %d  (P0: %d · P1: %d)  ·  updated %s\n\n"
                        (or (alist-get 'open_decisions data) (length cards))
                        (or (alist-get 'p0_count data) 0)
                        (or (alist-get 'p1_count data) 0)
                        (or (alist-get 'updated data) "")))
        (dolist (card cards)
          (let* ((beg (point))
                 (prio (or (alist-get 'priority card) 2))
                 (cid (or (alist-get 'card_id card) "?"))
                 (ch (or (alist-get 'channel card) "decisions"))
                 (mission (or (alist-get 'mission_id card) ""))
                 (title (or (alist-get 'title card) "(untitled)"))
                 (payload (alist-get 'payload card))
                 (ctx (or (alist-get 'context payload) ""))
                 (opts (alist-get 'options payload))
                 (idx 0))
            (insert (propertize (format "[P%d]" prio) 'face (deckmacs-decisions--priority-face prio))
                    " "
                    (propertize title 'face 'bold)
                    (propertize (format "   #%s · %s · %s\n" ch mission cid)
                                'face 'font-lock-comment-face))
            (put-text-property beg (1+ beg) 'deckmacs-decision-card-start t)
            (when (not (string-empty-p (string-trim ctx)))
              (dolist (ln (seq-take (split-string (string-trim ctx) "\n") 6))
                (insert "    " ln "\n")))
            (when opts
              (dolist (o opts)
                (setq idx (1+ idx))
                (let ((k (or (alist-get 'key o) (number-to-string idx)))
                      (lbl (or (alist-get 'label o) ""))
                      (rec (eq (alist-get 'recommended o) t))
                      (destr (eq (alist-get 'destructive o) t)))
                  (insert (format "    [%d] %-10s %s%s%s\n"
                                  idx
                                  (format "%s" k)
                                  lbl
                                  (if rec (propertize "  [recommended]" 'face 'success) "")
                                  (if destr (propertize "  [confirm]" 'face 'error) ""))))))
            (insert "\n")
            (add-text-properties beg (point) (list 'deckmacs-decision-card card))))))
    (when (fboundp 'deckmacs-flake-inputs-insert-workbench-footer)
      (deckmacs-flake-inputs-insert-workbench-footer))
    (goto-char (min pt (point-max)))))

;;;###autoload
(defun deckmacs-decisions ()
  "Open the `*Decisions*' unified DecisionCard inbox."
  (interactive)
  (let ((buf (get-buffer-create "*Decisions*")))
    (with-current-buffer buf
      (deckmacs-decisions-mode)
      (deckmacs-decisions-refresh-buffer))
    (pop-to-buffer buf)))

(provide 'deckmacs-decisions)
;;; deckmacs-decisions.el ends here
