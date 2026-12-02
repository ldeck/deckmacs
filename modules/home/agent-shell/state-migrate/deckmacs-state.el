;;; deckmacs-state.el --- State & config directory resolution and migration -*- lexical-binding: t; -*-

;;; Commentary:
;; Implements Slice 9(d) state path separation and idempotent migration:
;;   - `deckmacs-config-directory' (default ~/.config/deckmacs)
;;   - `deckmacs-state-directory'  (default $XDG_STATE_HOME/deckmacs)
;;   - `deckmacs-migrated-config-files': Emacs-only state/config files moved out
;;     of ~/.config/decknix/ while shared CLI/hub contract files remain in place.
;;   - `deckmacs-resolve-config-file': prefers `deckmacs-config-directory' when
;;     present or migrated, falling back to `deckmacs-legacy-config-directory'
;;     during the two-release compatibility window (Spec Decision 8).
;;   - `deckmacs-migrate-state': idempotent one-time move (with dry-run mode)
;;     that writes `.migrated-from-decknix' and never touches shared files.

;;; Code:

(require 'cl-lib)
(require 'json)

(defgroup deckmacs-state nil
  "State and configuration directories for deckmacs."
  :group 'emacs)

(defcustom deckmacs-config-directory
  (expand-file-name "deckmacs" (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Directory for Emacs-only deckmacs configuration and UI state files."
  :type 'directory
  :group 'deckmacs-state)

(defcustom deckmacs-state-directory
  (expand-file-name "deckmacs" (or (getenv "XDG_STATE_HOME") "~/.local/state"))
  "Directory for transient Emacs-only deckmacs runtime state."
  :type 'directory
  :group 'deckmacs-state)

(defcustom deckmacs-legacy-config-directory
  (expand-file-name "decknix" (or (getenv "XDG_CONFIG_HOME") "~/.config"))
  "Legacy directory (`~/.config/decknix') used before the deckmacs split."
  :type 'directory
  :group 'deckmacs-state)

(defconst deckmacs-migrated-config-files
  '("sidebar-state.el"
    "previous-sessions.json"
    "previous-sessions-history.jsonl"
    "live-sessions.json"
    "dismissed-sessions.json"
    "progress.json"
    "session-watches.json"
    "layout.el"
    "layout-groups.json"
    "session-prs.json"
    "review-drafts"
    "review-followups"
    "logs")
  "Emacs-only files and directories eligible for migration to `deckmacs-config-directory'.")

(defconst deckmacs-shared-contract-files
  '("agent-sessions.json"
    "repo-sync.json"
    "hub"
    "boards"
    "logins.json"
    "extensions.json"
    "post-switch-hooks.json")
  "Files shared with the `decknix' CLI and `decknix-hub' that must NEVER be moved.")

(defconst deckmacs-migration-marker-file ".migrated-from-decknix"
  "Marker file written inside `deckmacs-config-directory' once migration completes.")

(defun deckmacs-migration-marker-path (&optional config-dir)
  "Return the path to `.migrated-from-decknix' inside CONFIG-DIR."
  (expand-file-name deckmacs-migration-marker-file
                    (or config-dir deckmacs-config-directory)))

(defun deckmacs-state-migrated-p (&optional config-dir)
  "Return non-nil when CONFIG-DIR has already completed migration."
  (file-exists-p (deckmacs-migration-marker-path config-dir)))

(defun deckmacs-resolve-config-file (rel-path &optional config-dir legacy-dir)
  "Resolve REL-PATH across CONFIG-DIR (`~/.config/deckmacs') and LEGACY-DIR.
Shared contract files in `deckmacs-shared-contract-files' always resolve in
LEGACY-DIR (`~/.config/decknix').  For Emacs-only files:
  1. If the file exists in CONFIG-DIR, return that path.
  2. Otherwise, if the file exists in LEGACY-DIR, return the fallback path.
  3. Otherwise, return the path in CONFIG-DIR if migration has run, else LEGACY-DIR."
  (let* ((cfg (or config-dir deckmacs-config-directory))
         (leg (or legacy-dir deckmacs-legacy-config-directory))
         (top (car (split-string rel-path "/" t)))
         (new-path (expand-file-name rel-path cfg))
         (old-path (expand-file-name rel-path leg)))
    (cond
     ((member top deckmacs-shared-contract-files)
      old-path)
     ((file-exists-p new-path)
      new-path)
     ((file-exists-p old-path)
      old-path)
     ((deckmacs-state-migrated-p cfg)
      new-path)
     (t
      old-path))))

(defun deckmacs-migrate-state-plan (&optional config-dir legacy-dir)
  "Compute the migration plan from LEGACY-DIR to CONFIG-DIR without touching disk.
Returns a plist `(:config-dir DIR :legacy-dir DIR :already-migrated BOOL :actions LIST)'
where each item in `:actions' is `(:rel REL :action move|skip-exists|skip-missing :from OLD :to NEW)'."
  (let* ((cfg (expand-file-name (or config-dir deckmacs-config-directory)))
         (leg (expand-file-name (or legacy-dir deckmacs-legacy-config-directory)))
         (actions nil))
    (dolist (rel deckmacs-migrated-config-files)
      (unless (member rel deckmacs-shared-contract-files)
        (let ((from (expand-file-name rel leg))
              (to (expand-file-name rel cfg)))
          (cond
           ((and (file-exists-p from) (not (file-exists-p to)))
            (push (list :rel rel :action 'move :from from :to to) actions))
           ((file-exists-p to)
            (push (list :rel rel :action 'skip-exists :from from :to to) actions))
           (t
            (push (list :rel rel :action 'skip-missing :from from :to to) actions))))))
    (list :config-dir cfg
          :legacy-dir leg
          :already-migrated (deckmacs-state-migrated-p cfg)
          :actions (nreverse actions))))

(defun deckmacs-migrate-state (&optional dry-run config-dir legacy-dir)
  "Migrate Emacs-only state files from LEGACY-DIR to CONFIG-DIR.
When DRY-RUN is non-nil (or interactively with \\[universal-argument]), only
compute and report the plan without modifying any files on disk.
Returns the migration result plist `(:dry-run BOOL :moved LIST :skipped LIST :marker PATH)'."
  (interactive "P")
  (let* ((plan (deckmacs-migrate-state-plan config-dir legacy-dir))
         (cfg (plist-get plan :config-dir))
         (actions (plist-get plan :actions))
         (marker (deckmacs-migration-marker-path cfg))
         (moved nil)
         (skipped nil))
    (if dry-run
        (progn
          (dolist (item actions)
            (if (eq (plist-get item :action) 'move)
                (push (plist-get item :rel) moved)
              (push (plist-get item :rel) skipped)))
          (setq moved (nreverse moved)
                skipped (nreverse skipped))
          (when (called-interactively-p 'any)
            (message "Deckmacs migrate (dry-run): would move %d item(s) to %s (%s)"
                     (length moved) cfg
                     (if moved (string-join moved ", ") "none")))
          (list :dry-run t :moved moved :skipped skipped :marker marker :actions actions))
      (make-directory cfg t)
      (set-file-modes cfg #o700)
      (dolist (item actions)
        (let ((act (plist-get item :action))
              (rel (plist-get item :rel))
              (from (plist-get item :from))
              (to (plist-get item :to)))
          (if (eq act 'move)
              (progn
                (make-directory (file-name-directory to) t)
                (rename-file from to)
                (push rel moved))
            (push rel skipped))))
      (setq moved (nreverse moved)
            skipped (nreverse skipped))
      (unless (file-exists-p marker)
        (with-temp-file marker
          (insert (json-encode
                   `((migratedAt . ,(format-time-string "%Y-%m-%dT%H:%M:%SZ" nil t))
                     (from . ,(plist-get plan :legacy-dir))
                     (moved . ,(vconcat moved))))
                  "\n")))
      (when (called-interactively-p 'any)
        (message "Deckmacs migrate: moved %d item(s) to %s" (length moved) cfg))
      (list :dry-run nil :moved moved :skipped skipped :marker marker :actions actions))))

(provide 'deckmacs-state)
;;; deckmacs-state.el ends here
