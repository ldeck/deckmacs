;;; deckmacs-state-test.el --- ERT tests for deckmacs-state -*- lexical-binding: t; -*-

(require 'ert)
(require 'deckmacs-state)

(ert-deftest deckmacs-state-test-shared-contract-files-stay-in-legacy ()
  "Shared CLI/hub contract files must always resolve in the legacy decknix directory."
  (let ((tmp (make-temp-file "deckmacs-state-test-" t)))
    (unwind-protect
        (let ((cfg (expand-file-name "deckmacs" tmp))
              (leg (expand-file-name "decknix" tmp)))
          (make-directory cfg t)
          (make-directory leg t)
          (dolist (shared '("agent-sessions.json" "repo-sync.json" "hub/prs.json" "boards/main.json"))
            (should (equal (deckmacs-resolve-config-file shared cfg leg)
                           (expand-file-name shared leg)))))
      (delete-directory tmp t))))

(ert-deftest deckmacs-state-test-fallback-and-prefer-new ()
  "Emacs-only files resolve from legacy until migrated, and prefer new when present."
  (let ((tmp (make-temp-file "deckmacs-state-test-" t)))
    (unwind-protect
        (let* ((cfg (expand-file-name "deckmacs" tmp))
               (leg (expand-file-name "decknix" tmp))
               (old-file (expand-file-name "sidebar-state.el" leg))
               (new-file (expand-file-name "sidebar-state.el" cfg)))
          (make-directory leg t)
          (with-temp-file old-file (insert "(old)"))
          ;; Before migration: falls back to existing legacy file
          (should (equal (deckmacs-resolve-config-file "sidebar-state.el" cfg leg)
                         old-file))
          ;; When new file also exists: prefers new file
          (make-directory cfg t)
          (with-temp-file new-file (insert "(new)"))
          (should (equal (deckmacs-resolve-config-file "sidebar-state.el" cfg leg)
                         new-file)))
      (delete-directory tmp t))))

(ert-deftest deckmacs-state-test-dry-run-and-idempotent-migrate ()
  "Dry-run leaves disk untouched; live migration moves Emacs-only files, leaves shared files, and is idempotent."
  (let ((tmp (make-temp-file "deckmacs-state-test-" t)))
    (unwind-protect
        (let* ((cfg (expand-file-name "deckmacs" tmp))
               (leg (expand-file-name "decknix" tmp))
               (old-sidebar (expand-file-name "sidebar-state.el" leg))
               (old-progress (expand-file-name "progress.json" leg))
               (old-shared (expand-file-name "agent-sessions.json" leg)))
          (make-directory leg t)
          (with-temp-file old-sidebar (insert "(:width 42)"))
          (with-temp-file old-progress (insert "{\"tasks\":[]}"))
          (with-temp-file old-shared (insert "{\"conversations\":{}}"))

          ;; 1. Dry-run makes no changes on disk
          (let ((dry (deckmacs-migrate-state t cfg leg)))
            (should (eq (plist-get dry :dry-run) t))
            (should (equal (sort (copy-sequence (plist-get dry :moved)) #'string<)
                           '("progress.json" "sidebar-state.el")))
            (should (file-exists-p old-sidebar))
            (should-not (file-exists-p cfg)))

          ;; 2. Live migration moves Emacs-only files, leaves shared files, writes marker
          (let ((res (deckmacs-migrate-state nil cfg leg)))
            (should-not (plist-get res :dry-run))
            (should (equal (sort (copy-sequence (plist-get res :moved)) #'string<)
                           '("progress.json" "sidebar-state.el")))
            (should-not (file-exists-p old-sidebar))
            (should (file-exists-p (expand-file-name "sidebar-state.el" cfg)))
            (should (equal (with-temp-buffer
                             (insert-file-contents (expand-file-name "sidebar-state.el" cfg))
                             (buffer-string))
                           "(:width 42)"))
            ;; Shared file is untouched
            (should (file-exists-p old-shared))
            ;; Marker exists
            (should (deckmacs-state-migrated-p cfg)))

          ;; 3. Re-running migration is idempotent (0 moved, existing files preserved)
          (let ((again (deckmacs-migrate-state nil cfg leg)))
            (should (null (plist-get again :moved)))
            (should (file-exists-p (expand-file-name "sidebar-state.el" cfg)))))
      (delete-directory tmp t))))

(ert-deftest deckmacs-compat-test-aliases ()
  "Verify deckmacs-compat bridges public functions, variables, and faces."
  (require 'deckmacs-compat)
  (should (> (plist-get deckmacs-compat-summary :functions) 600))
  (should (> (plist-get deckmacs-compat-summary :variables) 250))
  (should (> (plist-get deckmacs-compat-summary :faces) 15))
  (should (eq (symbol-function 'deckmacs-plan-review) 'decknix-plan-review))
  (should (eq (symbol-function 'deckmacs-task-journey) 'decknix-task-journey))
  (should (eq (get 'deckmacs-sidebar-active-group 'face-alias) 'decknix-sidebar-active-group)))

(ert-deftest deckmacs-contract-test-validates-constants-and-rejects-breaking-major ()
  "Verify `deckmacs-validate-contract' accepts v1.x and rejects major/constant drift."
  (let ((valid '((contractVersion . "1.0.0")
                 (constants . ((convKeyCanonicalLength . 200)
                               (convKeyHexLength . 16)
                               (canonicalKeyVersion . 1)
                               (auggieScanCap . 400)))
                 (paths . ((agentSessions . "~/.config/decknix/agent-sessions.json")
                           (repoSync . "~/.config/decknix/repo-sync.json")
                           (hubDir . "~/.config/decknix/hub")
                           (boardsDir . "~/.config/decknix/boards")))))
        (bad-major '((contractVersion . "2.0.0")
                     (constants . ((convKeyCanonicalLength . 200)
                                   (canonicalKeyVersion . 1)))
                     (paths . ((agentSessions . "~/.config/decknix/agent-sessions.json")
                               (repoSync . "~/.config/decknix/repo-sync.json")))))
        (bad-len '((contractVersion . "1.0.0")
                   (constants . ((convKeyCanonicalLength . 128)
                                 (canonicalKeyVersion . 1)))
                   (paths . ((agentSessions . "~/.config/decknix/agent-sessions.json")
                             (repoSync . "~/.config/decknix/repo-sync.json"))))))
    (should (eq t (deckmacs-validate-contract valid)))
    (should-error (deckmacs-validate-contract bad-major))
    (should-error (deckmacs-validate-contract bad-len))))

(provide 'deckmacs-state-test)
;;; deckmacs-state-test.el ends here
