;;; deckmacs-conductor-overview.el --- Visual Mermaid Overview for *Conductor* -*- lexical-binding: t; -*-

;;; Commentary:
;; Agent Conductor Slice 4 visual layer:
;;   - `M' inside `*Conductor*' (`M-x deckmacs-conductor-overview') opens
;;     `*Conductor: Overview*' showing:
;;       1. Compact Portfolio Summary Strip (active pipelines, open P0/P1
;;          decisions, router stage counts, and 24h local-LLM token offload).
;;       2. Live 2x PNG Mermaid Portfolio Flowchart (rendered asynchronously
;;          via `mmdc -s 2 -b white' into a content-hashed cache so Emacs
;;          never blocks and Mermaid v11 labels never drop).
;;       3. Instant inline ASCII Phase Bars for every active pipeline mission.
;;   - `m' inside `*Conductor*' (`deckmacs-conductor-mission-dag') renders a
;;     single mission's Phase DAG Mermaid flowchart (fan-out, quorum joins,
;;     retry loops, human gates, and cross-mission barriers).
;;   - `V' opens an interactive HTML canvas in the browser for zooming large
;;     multi-repo flowcharts.

;;; Code:

(require 'json)
(require 'seq)
(require 'subr-x)
(require 'deckmacs-decisions nil t)
(require 'deckmacs-guide nil t)
(declare-function deckmacs-guide-conductor-overview "deckmacs-guide" (is-single-mission has-dags))
(declare-function deckmacs-guide-toggle "deckmacs-guide" ())

(defgroup deckmacs-conductor-overview nil
  "Visual Mermaid overview for the Agent Conductor."
  :group 'tools)

(defconst deckmacs-conductor-overview-buffer "*Conductor: Overview*")

(defcustom deckmacs-conductor-overview-pipeline-file
  (expand-file-name "~/.config/decknix/hub/pipeline.json")
  "Path to the router `pipeline.json' feed for stage counts."
  :type 'file
  :group 'deckmacs-conductor-overview)

(defcustom deckmacs-conductor-overview-llm-file
  (expand-file-name "~/.config/decknix/hub/llm-confidence.json")
  "Path to `llm-confidence.json' for the local-LLM offload metric."
  :type 'file
  :group 'deckmacs-conductor-overview)

(defvar deckmacs-conductor-overview--inflight (make-hash-table :test 'equal)
  "Content hashes of Mermaid diagrams currently rendering via `mmdc'.")

(defvar-local deckmacs-conductor-overview--mermaid-src nil
  "Mermaid source currently displayed in `*Conductor: Overview*'.")

(defvar-local deckmacs-conductor-overview--title nil
  "Heading title currently displayed in `*Conductor: Overview*'.")

(defvar-local deckmacs-conductor-overview--mission-id nil
  "Mission ID when viewing a single-mission DAG, or nil for full portfolio.")

(defun deckmacs-conductor-overview--chromium ()
  "Return a local Chromium/Chrome executable for `mmdc' Puppeteer, or nil."
  (or (getenv "PUPPETEER_EXECUTABLE_PATH")
      (seq-find #'file-executable-p
                (list "/Applications/Chromium.app/Contents/MacOS/Chromium"
                      (expand-file-name "~/Applications/Nix Apps/Chromium.app/Contents/MacOS/Chromium")
                      (expand-file-name "~/Applications/Home Manager Apps/Chromium.app/Contents/MacOS/Chromium")
                      "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"))))

(defun deckmacs-conductor-overview--mermaid-png (source &optional buf)
  "Return cached 2x PNG path for Mermaid SOURCE, or start async `mmdc' and return nil."
  (when (and (stringp source) (not (string-empty-p (string-trim source))))
    (let* ((cache-dir (expand-file-name "deckmacs-conductor-mermaid" temporary-file-directory))
           (hash (secure-hash 'sha256 source))
           (png-file (expand-file-name (concat hash ".png") cache-dir))
           (mmd-file (expand-file-name (concat hash ".mmd") cache-dir))
           (cfg-file (expand-file-name "puppeteer.json" cache-dir)))
      (cond
       ((and (file-readable-p png-file)
             (> (or (file-attribute-size (file-attributes png-file)) 0) 0))
        png-file)
       ((gethash hash deckmacs-conductor-overview--inflight)
        nil)
       ((executable-find "mmdc")
        (make-directory cache-dir t)
        (with-temp-file mmd-file (insert source))
        (let* ((chrome (deckmacs-conductor-overview--chromium))
               (args (list "-i" mmd-file "-o" png-file "-s" "2" "-b" "white")))
          (when chrome
            (with-temp-file cfg-file
              (insert (json-serialize `((executablePath . ,chrome)
                                        (args . ["--no-sandbox" "--disable-setuid-sandbox"])))))
            (setq args (append args (list "-p" cfg-file))))
          (puthash hash t deckmacs-conductor-overview--inflight)
          (make-process
           :name (format "conductor-mmdc-%s" (substring hash 0 8))
           :command (cons (executable-find "mmdc") args)
           :noquery t
           :sentinel
           (lambda (proc _ev)
             (when (memq (process-status proc) '(exit signal))
               (remhash hash deckmacs-conductor-overview--inflight)
               (when (and (= (process-exit-status proc) 0)
                          (buffer-live-p buf))
                 (with-current-buffer buf
                   (deckmacs-conductor-overview-repaint))))))
          nil))
       (t nil)))))

(defun deckmacs-conductor-overview--read-json-safe (path)
  "Return parsed JSON alist from PATH, or nil."
  (when (and path (file-readable-p path))
    (condition-case nil
        (let ((json-object-type 'alist)
              (json-array-type 'list)
              (json-key-type 'symbol))
          (json-read-file path))
      (error nil))))

(defun deckmacs-conductor-overview-summary-strip (conductor-data &optional pipeline-data llm-data)
  "Format the compact 1-line Portfolio Summary Strip.  Pure."
  (let* ((open-dec (or (and (listp conductor-data) (alist-get 'open_decisions conductor-data)) 0))
         (p0 (or (and (listp conductor-data) (alist-get 'p0_count conductor-data)) 0))
         (p1 (or (and (listp conductor-data) (alist-get 'p1_count conductor-data)) 0))
         (dags (and (listp conductor-data) (alist-get 'pipelines conductor-data)))
         (dag-n (length dags))
         (ritems (and (listp pipeline-data) (alist-get 'items pipeline-data)))
         (blocked (cl-count-if (lambda (it) (equal (alist-get 'stage it) "blocked")) ritems))
         (shipping (cl-count-if (lambda (it) (equal (alist-get 'stage it) "shipping")) ritems))
         (done-n (cl-count-if (lambda (it) (equal (alist-get 'stage it) "done")) ritems))
         (tok-24h (or (and (listp llm-data) (alist-get 'tokens_offloaded_24h llm-data)) 0)))
    (format "DAGs: %d active  ·  Router: %d shipping · %d blocked · %d done  ·  Decisions: %d (%d P0 / %d P1)  ·  Local LLM 24h: %d tok"
            dag-n shipping blocked done-n open-dec p0 p1 tok-24h)))

(defun deckmacs-conductor-overview-canvas-html (title mermaid-src)
  "Return a self-contained HTML page rendering MERMAID-SRC with TITLE.  Pure."
  (let ((esc-title (replace-regexp-in-string "<" "&lt;" (or title "Conductor Overview")))
        (esc-src (replace-regexp-in-string "<" "&lt;" (or mermaid-src ""))))
    (concat
     "<!doctype html><html><head><meta charset='utf-8'><title>" esc-title "</title>"
     "<style>body{font-family:-apple-system,system-ui,sans-serif;margin:24px;background:#0f172a;color:#e2e8f0;}"
     ".card{background:#fff;border-radius:12px;padding:24px;overflow:auto;}</style>"
     "<script type='module'>import mermaid from 'https://cdn.jsdelivr.net/npm/mermaid@11/dist/mermaid.esm.min.mjs';"
     "mermaid.initialize({startOnLoad:true,theme:'default'});</script></head><body>"
     "<h2>" esc-title "</h2><div class='card'><pre class='mermaid'>"
     esc-src
     "</pre></div></body></html>")))

(defun deckmacs-conductor-overview-open-canvas ()
  "Open the current Mermaid diagram as an interactive HTML canvas in the browser."
  (interactive)
  (unless (and (stringp deckmacs-conductor-overview--mermaid-src)
               (not (string-empty-p deckmacs-conductor-overview--mermaid-src)))
    (user-error "No Mermaid diagram loaded"))
  (let* ((dir (expand-file-name "deckmacs-conductor-mermaid" temporary-file-directory))
         (html-file (expand-file-name "overview.html" dir)))
    (make-directory dir t)
    (with-temp-file html-file
      (insert (deckmacs-conductor-overview-canvas-html
               deckmacs-conductor-overview--title
               deckmacs-conductor-overview--mermaid-src)))
    (browse-url (concat "file://" html-file))
    (message "Opened Conductor Canvas: %s" html-file)))

(defun deckmacs-conductor-overview-repaint (&optional data)
  "Re-render `*Conductor: Overview*' cleanly from DATA (or cached JSON feeds)."
  (let* ((d (or data (deckmacs-decisions--read)))
         (pdata (deckmacs-conductor-overview--read-json-safe deckmacs-conductor-overview-pipeline-file))
         (ldata (deckmacs-conductor-overview--read-json-safe deckmacs-conductor-overview-llm-file))
         (dags (and (listp d) (alist-get 'pipelines d)))
         (mid deckmacs-conductor-overview--mission-id)
         (single (and mid (seq-find (lambda (p) (equal (alist-get 'mission_id p) mid)) dags)))
         (title (if single
                    (format "Mission Phase DAG: %s (%s)"
                            (alist-get 'mission_id single)
                            (alist-get 'template single))
                  "Agent Conductor: Portfolio Flow Overview"))
         (mmd (cond
               (single (alist-get 'mermaid single))
               ((and (listp d) (stringp (alist-get 'portfolio_mermaid d))
                     (not (string-empty-p (alist-get 'portfolio_mermaid d))))
                (alist-get 'portfolio_mermaid d))
               (t "flowchart LR\n  idle[\"No active pipelines in flight\"]\n")))
         (inhibit-read-only t))
    (setq deckmacs-conductor-overview--title title
          deckmacs-conductor-overview--mermaid-src mmd)
    (erase-buffer)
    (insert (propertize title 'face '(:weight bold :height 1.12)) "\n")
    (insert (propertize (deckmacs-conductor-overview-summary-strip d pdata ldata)
                        'face 'font-lock-keyword-face)
            "\n")
    (insert (propertize "Keys: [V] open HTML canvas   [p] portfolio view   [H] guide on/off   [g] refresh   [q] close\n\n"
                        'face 'font-lock-comment-face))
    (when-let* ((g (deckmacs-guide-conductor-overview (not (null single)) (not (null dags)))))
      (insert g))
    ;; Visual 2x PNG Mermaid flowchart (non-blocking async render on cache miss)
    (let ((png (deckmacs-conductor-overview--mermaid-png mmd (current-buffer))))
      (cond
       ((and png (display-graphic-p) (fboundp 'create-image))
        (insert-image (create-image png 'png nil :max-width 1100))
        (insert "\n\n"))
       (png
        (insert (propertize (format "[Mermaid PNG rendered at %s; press V for browser canvas]\n\n" png)
                            'face 'font-lock-comment-face)))
       (t
        (insert (propertize "Rendering 2x Mermaid flowchart asynchronously via mmdc…\n"
                            'face 'font-lock-comment-face))
        (insert (propertize mmd 'face 'font-lock-comment-face) "\n\n"))))
    ;; Instant ASCII Phase Bars for every active mission DAG
    (insert (propertize "Active Pipeline Phase Bars\n" 'face 'bold))
    (insert (propertize "────────────────────────────────────────────────────────\n"
                        'face 'font-lock-comment-face))
    (if (null dags)
        (insert (propertize "  (none started yet; start one with: decknix pipeline start <mission_id>)\n"
                            'face 'font-lock-comment-face))
      (dolist (p dags)
        (let ((st (or (alist-get 'state p) "running")))
          (insert (format "  %-20s [%s]  %s\n"
                          (or (alist-get 'mission_id p) "?")
                          (propertize st 'face (cond ((equal st "completed") 'success)
                                                     ((equal st "waiting_human") 'warning)
                                                     ((equal st "blocked") 'error)
                                                     (t 'font-lock-keyword-face)))
                          (or (alist-get 'phase_bar p) ""))))))
    (when (fboundp 'deckmacs-flake-inputs-insert-workbench-footer)
      (deckmacs-flake-inputs-insert-workbench-footer))
    (goto-char (point-min))))

(defun deckmacs-conductor-overview-show-portfolio ()
  "Switch `*Conductor: Overview*' back to the full portfolio flowchart."
  (interactive)
  (setq deckmacs-conductor-overview--mission-id nil)
  (deckmacs-conductor-overview-repaint))

(defun deckmacs-conductor-overview-refresh ()
  "Refresh summary feeds and repaint `*Conductor: Overview*'."
  (interactive)
  (setq deckmacs-decisions--cache-mtime nil)
  (deckmacs-conductor-overview-repaint)
  (funcall deckmacs-decisions-command-runner "overview-refresh" '("bus" "export-summary")))

(defvar deckmacs-conductor-overview-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "V") #'deckmacs-conductor-overview-open-canvas)
    (define-key map (kbd "p") #'deckmacs-conductor-overview-show-portfolio)
    (define-key map (kbd "H") #'deckmacs-guide-toggle)
    (define-key map (kbd "g") #'deckmacs-conductor-overview-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `deckmacs-conductor-overview-mode'.")

(define-derived-mode deckmacs-conductor-overview-mode special-mode "Conductor-Map"
  "Major mode for `*Conductor: Overview*' visual Mermaid progress flowcharts."
  (setq truncate-lines nil))

;;;###autoload
(defun deckmacs-conductor-overview (&optional mission-id)
  "Open `*Conductor: Overview*' showing portfolio (or MISSION-ID) Mermaid DAG."
  (interactive)
  (let ((buf (get-buffer-create deckmacs-conductor-overview-buffer)))
    (with-current-buffer buf
      (unless (derived-mode-p 'deckmacs-conductor-overview-mode)
        (deckmacs-conductor-overview-mode))
      (setq deckmacs-conductor-overview--mission-id mission-id)
      (deckmacs-conductor-overview-repaint))
    (pop-to-buffer buf)
    buf))

(provide 'deckmacs-conductor-overview)
;;; deckmacs-conductor-overview.el ends here
