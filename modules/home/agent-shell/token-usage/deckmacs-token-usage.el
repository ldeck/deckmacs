;;; deckmacs-token-usage.el --- Provider icons, multi-agent token breakdown, and *Token Usage* view -*- lexical-binding: t; -*-

;; Author: deckmacs
;; Maintainer: deckmacs
;; Package-Requires: ((emacs "29.1"))
;; Keywords: agent, tokens, quota, usage, vertex, codex, claude

;;; Commentary:
;;
;; Enriches the sidebar `Tokens' section and provides `M-x deckmacs-token-usage'
;; (`RET' on any `Tokens' row, `TAB' to expand inline breakdown sub-rows):
;;   1. Provider Nerd Font icons (`󰚩' Claude, `' Codex, `' Vertex/Google,
;;      `' Antigravity, `' Local) instead of generic bullets.
;;   2. Account plan & harness attribution derived from the accounts and live
;;      session logs (including Google Vertex AI via Pi and Antigravity Ultra).
;;   3. Asynchronous, non-blocking JSONL usage scanner (`~/.pi/agent/sessions'
;;      and `~/.claude/projects') breaking down 24h and 7d usage by:
;;        provider -> agent harness (`claude', `pi') -> model -> thinking level -> mode.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'map)
(require 'seq)
(require 'subr-x)

(defgroup deckmacs-token-usage nil
  "Multi-agent token usage breakdown and provider icons."
  :group 'tools)

(defcustom deckmacs-token-usage-cache-file
  (expand-file-name "~/.cache/decknix/token-usage-breakdown.json")
  "Cache file where async JSONL token breakdown is written."
  :type 'file
  :group 'deckmacs-token-usage)

(defcustom deckmacs-token-usage-llm-confidence-file
  (expand-file-name "~/.config/decknix/hub/llm-confidence.json")
  "Feed file written atomically by `decknix llm harvest | eval-record'."
  :type 'file
  :group 'deckmacs-token-usage)

(defcustom deckmacs-token-usage-ttl 300
  "Seconds before the cached token breakdown is refreshed in the background."
  :type 'integer
  :group 'deckmacs-token-usage)

(defvar deckmacs-token-usage--cache nil
  "In-memory parsed plist from `deckmacs-token-usage-cache-file'.")

(defvar deckmacs-token-usage--llm-cache nil
  "Cons `(MTIME . PARSED)' for `deckmacs-token-usage-llm-confidence-file'.")

(defvar deckmacs-token-usage--last-fetch 0.0
  "`float-time' when the breakdown cache was last read or refreshed.")

(defvar deckmacs-token-usage--proc nil
  "Running background process refreshing `deckmacs-token-usage-cache-file'.")

;; ── Provider Icons & Plan Normalization (pure) ───────────────────────

(defun deckmacs-token-usage-provider-icon (label-or-provider &optional face-override)
  "Return a propertized provider icon for LABEL-OR-PROVIDER.  Pure."
  (let* ((k (downcase (or label-or-provider "")))
         (spec (cond
                ((or (string-match-p "claude\\|anthropic" k))
                 (cons #x273b "#d97757")) ; ✻ Claude starburst in terracotta
                ((string-match-p "codex\\|openai" k)
                 (cons #xf121 "#73daca")) ;  code/Codex
                ((string-match-p "vertex\\|gemini\\|google\\|gcloud" k)
                 (cons #xf1a0 "#7aa2f7")) ;  Google/Vertex
                ((string-match-p "antigravity\\|agy" k)
                 (cons #xf135 "#bb9af7")) ;  rocket/Antigravity
                ((string-match-p "decknix\\|local\\|llama\\|ollama" k)
                 (cons #xf233 "#9ece6a")) ;  server/Local LLM
                (t
                 (cons #x273b "#7dcfff"))))
         (ch (string (car spec)))
         (color (cdr spec)))
    (propertize ch 'face (or face-override
                             (list :family "JetBrainsMono Nerd Font Mono"
                                   :foreground color
                                   :weight 'bold)))))

(defun deckmacs-token-usage-normalize-plan (label plan)
  "Normalize PLAN display string for account LABEL.  Pure."
  (let ((l (downcase (or label "")))
        (p (string-trim (or plan ""))))
    (cond
     ((and (string-match-p "antigravity" l) (string-empty-p p))
      "ultra")
     ((string-match-p "\\`max 20x\\'" (downcase p))
      "max 20x")
     ((string-match-p "\\`plus\\'" (downcase p))
      (if (string-match-p "codex" l) "plus · pi" p))
     ((and (string-match-p "vertex" l) (string-empty-p p))
      "adc · pi")
     ((and (string-match-p "decknix\\|local" l) (string-empty-p p))
      "local · v0")
     (t p))))

(defun deckmacs-token-usage-format-tokens (n)
  "Format token count N compactly (`937M', `420k', `850').  Pure."
  (let ((num (or n 0)))
    (cond
     ((>= num 1000000000) (format "%.1fB" (/ num 1000000000.0)))
     ((>= num 1000000)    (format "%.1fM" (/ num 1000000.0)))
     ((>= num 1000)       (format "%dk" (round (/ num 1000.0))))
     (t                   (format "%d" num)))))

(defun deckmacs-token-usage-short-model (model)
  "Abbreviate MODEL name for compact sidebar sub-rows.  Pure."
  (let ((m (or model "?")))
    (replace-regexp-in-string
     "\\`claude-\\|\\`google-vertex/\\|\\`openai-codex/" "" m)))

;; ── Breakdown Cache & Async Collector ────────────────────────────────

(defconst deckmacs-token-usage--collector-py
  "import json, os, time
from datetime import datetime, timezone

now = time.time()
day_ago = now - 86400
week_ago = now - 7 * 86400

def parse_ts(s):
    if not s or not isinstance(s, str):
        return None
    try:
        return datetime.fromisoformat(s.replace('Z', '+00:00')).timestamp()
    except Exception:
        return None

rows = {}

pi_root = os.path.expanduser('~/.pi/agent/sessions')
if os.path.isdir(pi_root):
    for root, _, files in os.walk(pi_root):
        for f in files:
            if not f.endswith('.jsonl'): continue
            p = os.path.join(root, f)
            try:
                mtime = os.path.getmtime(p)
                if mtime < week_ago: continue
                cur_think = 'default'
                with open(p, 'r', encoding='utf-8', errors='ignore') as fh:
                    for line in fh:
                        if 'thinking_level_change' in line:
                            try:
                                cur_think = json.loads(line).get('thinkingLevel') or cur_think
                            except Exception:
                                pass
                        if '\"assistant\"' not in line: continue
                        obj = json.loads(line)
                        if obj.get('type') != 'message': continue
                        msg = obj.get('message') or {}
                        if msg.get('role') != 'assistant': continue
                        ts = parse_ts(obj.get('timestamp')) or mtime
                        if ts < week_ago: continue
                        prov = msg.get('provider') or 'unknown'
                        label = 'vertex' if 'vertex' in prov else ('codex' if 'codex' in prov else ('claude' if 'anthropic' in prov else prov))
                        model = msg.get('model') or 'unknown'
                        think = str(msg.get('thinkingLevel') or cur_think)
                        usage = msg.get('usage') or {}
                        tok = usage.get('totalTokens') or ((usage.get('input') or 0) + (usage.get('output') or 0) + (usage.get('cacheRead') or 0) + (usage.get('cacheWrite') or 0))
                        cost = float(((usage.get('cost') or {}).get('total')) or 0.0)
                        key = (label, 'pi', model, think, 'pi')
                        r = rows.setdefault(key, {'t24':0,'tok24':0,'c24':0.0,'t7':0,'tok7':0,'c7':0.0})
                        r['t7'] += 1; r['tok7'] += int(tok); r['c7'] += cost
                        if ts >= day_ago:
                            r['t24'] += 1; r['tok24'] += int(tok); r['c24'] += cost
            except Exception:
                pass

claude_root = os.path.expanduser('~/.claude/projects')
if os.path.isdir(claude_root):
    cfiles = []
    for root, _, files in os.walk(claude_root):
        for f in files:
            if not f.endswith('.jsonl'): continue
            p = os.path.join(root, f)
            try:
                mt = os.path.getmtime(p)
                if mt >= week_ago: cfiles.append((mt, p))
            except Exception:
                pass
    cfiles.sort(reverse=True)
    for mtime, p in cfiles[:150]:
        seen = {}
        try:
            with open(p, 'r', encoding='utf-8', errors='ignore') as fh:
                for line in fh:
                    if '\"assistant\"' not in line: continue
                    obj = json.loads(line)
                    if obj.get('type') != 'assistant': continue
                    msg = obj.get('message') or {}
                    mid = msg.get('id') or line[:32]
                    seen[mid] = (parse_ts(obj.get('timestamp')) or mtime, msg)
            for ts, msg in seen.values():
                if ts < week_ago: continue
                model = msg.get('model') or 'unknown'
                if model == '<synthetic>': continue
                usage = msg.get('usage') or {}
                inp = (usage.get('input_tokens') or 0) + (usage.get('cache_creation_input_tokens') or 0) + (usage.get('cache_read_input_tokens') or 0)
                out = usage.get('output_tokens') or 0
                think_tok = ((usage.get('output_tokens_details') or {}).get('thinking_tokens')) or 0
                think = 'thinking' if think_tok > 0 else 'standard'
                mode = str(usage.get('service_tier') or 'standard')
                tok = int(inp + out)
                key = ('claude', 'claude', model, think, mode)
                r = rows.setdefault(key, {'t24':0,'tok24':0,'c24':0.0,'t7':0,'tok7':0,'c7':0.0})
                r['t7'] += 1; r['tok7'] += tok
                if ts >= day_ago:
                    r['t24'] += 1; r['tok24'] += tok
        except Exception:
            pass

items = []
for (label, harness, model, think, mode), v in sorted(rows.items(), key=lambda x: (-x[1]['tok24'], -x[1]['tok7'])):
    items.append({
        'label': label,
        'harness': harness,
        'model': model,
        'thinking': think,
        'mode': mode,
        'turns_24h': v['t24'],
        'tokens_24h': v['tok24'],
        'cost_24h': round(v['c24'], 2),
        'turns_7d': v['t7'],
        'tokens_7d': v['tok7'],
        'cost_7d': round(v['c7'], 2),
    })

out_path = os.path.expanduser('~/.cache/decknix/token-usage-breakdown.json')
os.makedirs(os.path.dirname(out_path), exist_ok=True)
tmp_path = out_path + '.tmp'
with open(tmp_path, 'w', encoding='utf-8') as f:
    json.dump({'updated': int(now), 'items': items}, f)
os.replace(tmp_path, out_path)
"
  "Python script to aggregate 24h and 7d token usage by account, harness, model, thinking level, and mode.")

(defun deckmacs-token-usage-read-cache ()
  "Read cached token usage breakdown from disk if available."
  (when (file-readable-p deckmacs-token-usage-cache-file)
    (ignore-errors
      (with-temp-buffer
        (insert-file-contents deckmacs-token-usage-cache-file)
        (setq deckmacs-token-usage--cache
              (json-parse-buffer :object-type 'alist :array-type 'list
                                 :null-object nil :false-object nil))
        deckmacs-token-usage--cache))))

(defun deckmacs-token-usage-refresh-async (&optional force)
  "Spawn a background child process to refresh `deckmacs-token-usage-cache-file'."
  (let ((now (float-time)))
    (when (and (or force
                   (null deckmacs-token-usage--cache)
                   (> (- now deckmacs-token-usage--last-fetch) deckmacs-token-usage-ttl))
               (not (and deckmacs-token-usage--proc
                         (process-live-p deckmacs-token-usage--proc)))
               (executable-find "python3"))
      (setq deckmacs-token-usage--last-fetch now)
      (setq deckmacs-token-usage--proc
            (make-process
             :name "deckmacs-token-usage"
             :buffer nil
             :command (list "python3" "-c" deckmacs-token-usage--collector-py)
             :noquery t
             :sentinel
             (lambda (proc _ev)
               (unless (process-live-p proc)
                 (when (eql 0 (process-exit-status proc))
                   (deckmacs-token-usage-read-cache)
                   (when (fboundp 'decknix--hub-paint-sidebar)
                     (ignore-errors (decknix--hub-paint-sidebar t)))))))))))

(defun deckmacs-token-usage-items (&optional label)
  "Return cached breakdown items, optionally filtered to account LABEL."
  (unless deckmacs-token-usage--cache
    (deckmacs-token-usage-read-cache))
  (deckmacs-token-usage-refresh-async)
  (let ((items (alist-get 'items deckmacs-token-usage--cache)))
    (if label
        (seq-filter (lambda (i)
                      (string-equal-ignore-case (or (alist-get 'label i) "") label))
                    items)
      items)))

(defun deckmacs-token-usage-read-llm-confidence (&optional file)
  "Read and mtime-cache `~/.config/decknix/hub/llm-confidence.json', or nil."
  (let ((path (or file deckmacs-token-usage-llm-confidence-file)))
    (when (file-readable-p path)
      (let* ((attrs (file-attributes path))
             (mtime (and attrs (file-attribute-modification-time attrs))))
        (if (and deckmacs-token-usage--llm-cache
                 (equal mtime (car deckmacs-token-usage--llm-cache)))
            (cdr deckmacs-token-usage--llm-cache)
          (let ((parsed (ignore-errors
                          (with-temp-buffer
                            (insert-file-contents path)
                            (json-parse-buffer :object-type 'alist :array-type 'list
                                               :null-object nil :false-object nil)))))
            (setq deckmacs-token-usage--llm-cache (cons mtime parsed))
            parsed))))))

(defun deckmacs-token-usage-llm-summary-string (llm-feed)
  "Format right-hand sidebar summary string for LLM-FEED.  Pure."
  (let* ((tok24 (or (alist-get 'tokens_offloaded_24h llm-feed) 0))
         (corpus (alist-get 'corpus llm-feed))
         (total-ex (or (alist-get 'total_examples corpus) 0))
         (tasks (alist-get 'tasks llm-feed))
         (confs (delq nil (mapcar (lambda (t0) (alist-get 'confidence_pct t0)) tasks)))
         (avg-conf (when confs (/ (apply #'+ confs) (float (length confs)))))
         (ready-n (seq-count (lambda (t0) (member (alist-get 'mode t0) '("ready" "active"))) tasks)))
    (cond
     ((and (> tok24 0) avg-conf)
      (format "24h %s · %.0f%% conf" (deckmacs-token-usage-format-tokens tok24) avg-conf))
     (avg-conf
      (format "%d ex · %.0f%% conf%s"
              total-ex avg-conf
              (if (> ready-n 0) (format " (%d ready)" ready-n) "")))
     (t
      (format "%d ex · shadow" total-ex)))))

(defun deckmacs-token-usage-augment-accounts (accounts &optional llm-feed)
  "Ensure ACCOUNTS includes `vertex' and `decknix' local LLM entries when present."
  (let* ((has-vertex (seq-some (lambda (a)
                                 (string-equal-ignore-case (or (alist-get 'label a) "") "vertex"))
                               accounts))
         (vertex-items (deckmacs-token-usage-items "vertex"))
         (out (if (or has-vertex (null vertex-items))
                  accounts
                (let* ((tok24 (apply #'+ (mapcar (lambda (i) (or (alist-get 'tokens_24h i) 0)) vertex-items)))
                       (tok7  (apply #'+ (mapcar (lambda (i) (or (alist-get 'tokens_7d i) 0)) vertex-items)))
                       (synthetic
                        `((provider . "google-vertex")
                          (label . "vertex")
                          (plan . "adc · pi")
                          (synthetic_summary . ,(format "24h %s · 7d %s"
                                                        (deckmacs-token-usage-format-tokens tok24)
                                                        (deckmacs-token-usage-format-tokens tok7)))
                          (windows . nil)
                          (limit_reached . nil))))
                  (append accounts (list synthetic)))))
         (has-local (seq-some (lambda (a)
                                (string-equal-ignore-case (or (alist-get 'label a) "") "decknix"))
                              out))
         (llm (or llm-feed (deckmacs-token-usage-read-llm-confidence))))
    (if (or has-local (null llm))
        out
      (append out
              (list `((provider . "local-llm")
                      (label . "decknix")
                      (plan . "local · v0")
                      (synthetic_summary . ,(deckmacs-token-usage-llm-summary-string llm))
                      (windows . nil)
                      (limit_reached . nil)))))))

(defun deckmacs-token-usage-sidebar-subrows (label width &optional llm-feed)
  "Return compact indented breakdown lines for account LABEL fitted to WIDTH.  Pure on cache."
  (if (string-equal-ignore-case (or label "") "decknix")
      (let* ((llm (or llm-feed (deckmacs-token-usage-read-llm-confidence)))
             (tasks (alist-get 'tasks llm))
             (avail (max 24 (or width 48))))
        (if (null tasks)
            (list (propertize "     ↳ run `decknix llm harvest' to seed corpus" 'face 'font-lock-comment-face))
          (mapcar
           (lambda (tk)
             (let* ((name (or (alist-get 'name tk) "?"))
                    (mode (or (alist-get 'mode tk) "shadow"))
                    (ex (or (alist-get 'examples tk) 0))
                    (conf (alist-get 'confidence_pct tk))
                    (samp (or (alist-get 'samples tk) 0))
                    (left (format "     ↳ %s [%s]" name mode))
                    (right (if conf
                               (format "%.0f%% (%d) · %d ex" conf samp ex)
                             (format "%d ex" ex)))
                    (pad (max 1 (- avail (string-width left) (string-width right)))))
               (propertize (concat left (make-string pad ?\s) right)
                           'face (if (member mode '("ready" "active")) 'success 'font-lock-comment-face))))
           tasks)))
    (let ((items (deckmacs-token-usage-items label)))
      (if (null items)
          (list (propertize "     ↳ (no recent local turns recorded)" 'face 'font-lock-comment-face))
        (mapcar
         (lambda (i)
           (let* ((harness (or (alist-get 'harness i) "?"))
                  (model (deckmacs-token-usage-short-model (alist-get 'model i)))
                  (think (or (alist-get 'thinking i) "std"))
                  (t24 (or (alist-get 'turns_24h i) 0))
                  (tok24 (or (alist-get 'tokens_24h i) 0))
                  (t7 (or (alist-get 'turns_7d i) 0))
                  (tok7 (or (alist-get 'tokens_7d i) 0))
                  (left (format "     ↳ %s · %s (%s)"
                                harness model
                                (if (equal think "standard") "std" think)))
                  (right (if (> tok24 0)
                             (format "24h %dt %s" t24 (deckmacs-token-usage-format-tokens tok24))
                           (format "7d %dt %s" t7 (deckmacs-token-usage-format-tokens tok7))))
                  (avail (max 24 (or width 48)))
                  (max-left (max 10 (- avail (string-width right) 1)))
                  (ltrunc (if (> (string-width left) max-left)
                              (concat (truncate-string-to-width left (1- max-left)) "…")
                            left))
                  (pad (max 1 (- avail (string-width ltrunc) (string-width right)))))
             (propertize (concat ltrunc (make-string pad ?\s) right)
                         'face 'font-lock-comment-face)))
         (seq-take items 5))))))

;; ── Interactive `*Token Usage*' Buffer ───────────────────────────────

(defun deckmacs-token-usage-render (accounts items)
  "Render full `*Token Usage*' buffer text for ACCOUNTS and breakdown ITEMS.  Pure."
  (concat
   (propertize "Token Quotas & Multi-Agent Usage Breakdown\n\n"
               'face '(:weight bold :height 1.1))
   (propertize "━━ Account Quotas\n" 'face '(:inherit font-lock-keyword-face :weight bold))
   (if (null accounts)
       "  (no account quota data loaded)\n\n"
     (concat
      (mapconcat
       (lambda (a)
         (let* ((label (or (alist-get 'label a) "?"))
                (icon (deckmacs-token-usage-provider-icon label))
                (plan (deckmacs-token-usage-normalize-plan label (alist-get 'plan a)))
                (wins (mapconcat
                       (lambda (w)
                         (format "%s %d%%"
                                 (alist-get 'name w)
                                 (round (or (alist-get 'used_percent w) 0))))
                       (alist-get 'windows a) "  "))
                (syn (alist-get 'synthetic_summary a))
                (note (or (alist-get 'error a) (alist-get 'note a))))
           (concat
            (format "  %s  %-12s %-16s %s\n"
                    icon
                    (propertize label 'face 'bold)
                    (propertize plan 'face 'font-lock-constant-face)
                    (or (and (not (string-empty-p wins)) wins) syn ""))
            (if note
                (propertize (format "       note: %s\n" note) 'face 'font-lock-comment-face)
              ""))))
       accounts "")
      "\n"))
   (propertize "━━ Usage by Provider, Harness, Model, Thinking & Mode\n"
               'face '(:inherit font-lock-keyword-face :weight bold))
   (format "  %-10s %-8s %-24s %-10s %-10s %-18s %s\n"
           "ACCOUNT" "HARNESS" "MODEL" "THINKING" "MODE" "LAST 24H" "LAST 7D")
   (format "  %-10s %-8s %-24s %-10s %-10s %-18s %s\n"
           "----------" "--------" "------------------------" "----------" "----------"
           "------------------" "------------------")
   (if (null items)
       "  (computing usage breakdown... press `g' to refresh)\n"
     (mapconcat
      (lambda (i)
        (let ((c24 (or (alist-get 'cost_24h i) 0.0))
              (c7  (or (alist-get 'cost_7d i) 0.0)))
          (format "  %-10s %-8s %-24s %-10s %-10s %-18s %s\n"
                  (propertize (or (alist-get 'label i) "?") 'face 'bold)
                  (or (alist-get 'harness i) "?")
                  (propertize (or (alist-get 'model i) "?") 'face 'font-lock-function-name-face)
                  (or (alist-get 'thinking i) "std")
                  (or (alist-get 'mode i) "std")
                  (format "%4dt · %6s%s"
                          (or (alist-get 'turns_24h i) 0)
                          (deckmacs-token-usage-format-tokens (alist-get 'tokens_24h i))
                          (if (> c24 0) (format " ($%.0f)" c24) ""))
                  (format "%4dt · %6s%s"
                          (or (alist-get 'turns_7d i) 0)
                          (deckmacs-token-usage-format-tokens (alist-get 'tokens_7d i))
                          (if (> c7 0) (format " ($%.0f)" c7) "")))))
      items ""))))

(defun deckmacs-token-usage-refresh ()
  "Refresh `*Token Usage*' buffer."
  (interactive)
  (deckmacs-token-usage-read-cache)
  (deckmacs-token-usage-refresh-async t)
  (let* ((raw-accounts (and (boundp 'decknix--hub-token-quotas)
                            (alist-get 'accounts decknix--hub-token-quotas)))
         (accounts (deckmacs-token-usage-augment-accounts raw-accounts))
         (items (deckmacs-token-usage-items))
         (inhibit-read-only t))
    (erase-buffer)
    (insert (deckmacs-token-usage-render accounts items))
    (when (fboundp 'deckmacs-flake-inputs-insert-workbench-footer)
      (deckmacs-flake-inputs-insert-workbench-footer))
    (goto-char (point-min))))

(defvar deckmacs-token-usage-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "g") #'deckmacs-token-usage-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `deckmacs-token-usage-mode'.")

(define-derived-mode deckmacs-token-usage-mode special-mode "TokenUsage"
  "Major mode for inspecting multi-agent token quotas and usage breakdown.
\\{deckmacs-token-usage-mode-map}"
  (setq truncate-lines t
        header-line-format
        " Token Usage   g refresh · q quit")
  (buffer-disable-undo))

;;;###autoload
(defun deckmacs-token-usage ()
  "Open `*Token Usage*' workbench."
  (interactive)
  (let ((buf (get-buffer-create "*Token Usage*")))
    (with-current-buffer buf
      (unless (derived-mode-p 'deckmacs-token-usage-mode)
        (deckmacs-token-usage-mode))
      (deckmacs-token-usage-refresh))
    (pop-to-buffer buf)
    buf))

(provide 'deckmacs-token-usage)
;;; deckmacs-token-usage.el ends here
