;;; decknix-pr-review-view-test.el --- PR review view -*- lexical-binding: t -*-

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'decknix-pr-review-view)

(defun decknix-prv-test--thread (id)
  "One thread node with a single comment, ID its line and comment id / 100."
  (list (cons 'id (format "T%s" id)) (cons 'isResolved :false) (cons 'isOutdated :false)
        (cons 'path "src/a.kt") (cons 'line id) (cons 'originalLine id)
        (cons 'diffSide "RIGHT")
        (cons 'comments
              (list (cons 'nodes
                          (vector (list (cons 'databaseId (* 100 id))
                                        (cons 'author (list (cons 'login "jo")))
                                        (cons 'body (format "comment %s" id))
                                        (cons 'createdAt "2026-11-24T00:00:00Z"))))))))

(defun decknix-prv-test--page (ids has-next cursor)
  "A GraphQL threads page with one thread per ID, as `gh api' prints it."
  (json-serialize
   (list (cons 'data
               (list (cons 'repository
                           (list (cons 'pullRequest
                                       (list (cons 'reviewThreads
                                                   (list (cons 'pageInfo
                                                               (list (cons 'hasNextPage (if has-next t :false))
                                                                     (cons 'endCursor (or cursor :null))))
                                                         (cons 'nodes (vconcat (mapcar #'decknix-prv-test--thread ids))))))))))))))

(ert-deftest decknix-prv--threads-follow-every-page ()
  "Two pages are read whole, the second asked for with the first's cursor."
  (let* ((calls nil)
         (decknix-pr-review-view-gh-function
          (lambda (args callback)
            (push args calls)
            (if (member "after=C1" args)
                (funcall callback t (decknix-prv-test--page '(3) nil nil))
              (funcall callback t (decknix-prv-test--page '(1 2) t "C1")))))
         (result :none))
    (decknix-pr-review-view-fetch-threads "o" "r" 7 (lambda (threads &optional _err)
                                                     (setq result threads)))
    (should (= 2 (length calls)))
    (should (member "pr=7" (car (last calls))))
    (should (equal '(1 2 3) (mapcar (lambda (th) (plist-get th :line)) result)))))

(ert-deftest decknix-prv--a-failed-page-is-an-error-not-no-threads ()
  (let ((decknix-pr-review-view-gh-function
         (lambda (_args callback) (funcall callback nil "HTTP 401: Bad credentials\n")))
        (err nil) (threads :none))
    (decknix-pr-review-view-fetch-threads "o" "r" 7 (lambda (th &optional e)
                                                     (setq threads th err e)))
    (should-not threads)
    (should (equal "HTTP 401: Bad credentials" err))))

(ert-deftest decknix-prv--state-dir-is-per-pr ()
  (let ((decknix-pr-review-view-state-root "/state/reviews/"))
    (should (equal "/state/reviews/my-org/svc/12/"
                   (decknix-pr-review-view-state-dir "my-org" "svc" 12)))))

(ert-deftest decknix-prv--plan-is-read-from-the-state-dir ()
  (let ((dir (make-temp-file "prv" t)))
    (unwind-protect
        (progn
          (should-not (decknix-pr-review-view-read-plan dir))
          (with-temp-file (expand-file-name "plan.json" dir)
            (insert "{\"verdict\":\"APPROVE\",\"body\":\"LGTM\",\"inline_comments\":[{\"path\":\"a.kt\",\"line\":3,\"body\":\"nit: name\"}]}"))
          (let* ((plan (decknix-pr-review-view-read-plan dir))
                 (text (decknix-pr-review-view-render-plan plan "P")))
            (should (equal "APPROVE" (alist-get 'verdict plan)))
            (should (string-match-p "verdict  APPROVE" text))
            (should (string-match-p "a.kt:3  nit: name" text))))
      (delete-directory dir t))))

(ert-deftest decknix-prv--render-shows-every-section ()
  (let* ((threads (car (decknix-review-threads-parse-page
                        (decknix-pr-review-view--parse (decknix-prv-test--page '(4) nil nil)))))
         (text (decknix-pr-review-view-render
                (list :pr '((title . "Fix it") (state . "OPEN") (author (login . "jo"))
                            (body . "Because.") (reviewDecision . "REVIEW_REQUIRED")
                            (statusCheckRollup ((name . "build") (conclusion . "FAILURE"))
                                               ((name . "lint") (conclusion . "SUCCESS")))
                            (reviews ((author (login . "sam")) (state . "COMMENTED") (body . "hm"))))
                      :threads threads))))
    (dolist (want '("Fix it" "Description" "Because." "CI" "FAILURE   build"
                    "Reviews" "sam" "Threads  1 open" "src/a.kt" "comment 4"
                    "Agent's plan"))
      (should (string-match-p (regexp-quote want) text)))
    (should (< (string-match "build" text) (string-match "lint" text)))))

(ert-deftest decknix-prv--loading-and-errors-say-so ()
  (let ((text (decknix-pr-review-view-render '(:threads-loading t))))
    (should (string-match-p "Loading the PR" text))
    (should (string-match-p "Threads\n  Loading" text)))
  (should (string-match-p "Could not read the threads: nope"
                          (decknix-pr-review-view-render '(:threads-error "nope")))))

(ert-deftest decknix-prv--thread-url-anchors-its-first-comment ()
  (should (equal "https://github.com/o/r/pull/7#discussion_r400"
                 (decknix-pr-review-view-thread-url "o" "r" 7 '(:comments ((:id 400)))))))

(ert-deftest decknix-prv--ret-opens-the-thread-at-point ()
  (let ((decknix-pr-review-view-gh-function
         (lambda (args callback)
           (if (equal (car args) "api")
               (funcall callback t (decknix-prv-test--page '(9) nil nil))
             (funcall callback t "{\"title\":\"T\"}"))))
        (decknix-pr-review-view-state-root (make-temp-file "prv" t))
        (opened nil))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
              ((symbol-function 'browse-url) (lambda (u &rest _) (setq opened u))))
      (let ((buf (decknix-pr-review-view-open "o" "r" 7)))
        (unwind-protect
            (with-current-buffer buf
              (goto-char (point-min))
              (search-forward "L9")
              (decknix-pr-review-view-open-thread)
              (should (equal "https://github.com/o/r/pull/7#discussion_r900" opened)))
          (kill-buffer buf))))))

(ert-deftest decknix-prv--a-stale-reply-is-ignored ()
  "A fetch from before a refresh must not paint over the newer one."
  (let* ((pending nil)
         (decknix-pr-review-view-gh-function (lambda (_args cb) (push cb pending)))
        (decknix-pr-review-view-state-root (make-temp-file "prv" t)))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (let ((buf (decknix-pr-review-view-open "o" "r" 7)))
        (unwind-protect
            (with-current-buffer buf
              (let ((old (car (last pending))))
                (decknix-pr-review-view-refresh)
                (funcall old t "{\"title\":\"STALE\"}")
                (should-not (string-match-p "STALE" (buffer-string)))))
          (kill-buffer buf))))))

(ert-deftest decknix-prv--cycle-verdict-and-edit-inline-comments ()
  "Inline comments and verdict can be edited in place and written back to plan.json."
  (let ((decknix-pr-review-view-gh-function #'ignore)
        (decknix-pr-review-view-state-root (make-temp-file "prv" t)))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (let ((buf (decknix-pr-review-view-open "o" "r" 7)))
        (unwind-protect
            (with-current-buffer buf
              (decknix-pr-review-view-add-inline-comment "src/Foo.kt" 42 "nit: rename x")
              (should (string-match-p "src/Foo.kt:42  nit: rename x" (buffer-string)))
              (should (string-match-p "LGTM \\+ 1 inline comment" (buffer-string)))
              (decknix-pr-review-view-cycle-verdict)
              (should (string-match-p "verdict  COMMENT" (buffer-string)))
              (goto-char (point-min))
              (search-forward "src/Foo.kt:42")
              (decknix-pr-review-view-delete-inline-comment)
              (should-not (string-match-p "src/Foo.kt:42" (buffer-string)))
              (should (string-match-p "Before (What)"
                                      (decknix-pr-review-view-canvas-html
                                       '((title . "T"))
                                       (plist-get decknix-pr-review-view--data :plan)
                                       nil)))
              (should (eq #'decknix-pr-review-view-cancel
                          (lookup-key decknix-pr-review-view-mode-map (kbd "C-c C-k")))))
          (kill-buffer buf))))))

(ert-deftest decknix-prv--diff-location-and-comment-at-point ()
  "Stepping through `*PR Diff*' computes the exact target file and line and adds comments to plan.json."
  (let ((decknix-pr-review-view-gh-function #'ignore)
        (decknix-pr-review-view-state-root (make-temp-file "prv" t)))
    (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
      (let ((vbuf (decknix-pr-review-view-open "o" "r" 7)))
        (unwind-protect
            (with-temp-buffer
              (insert "diff --git a/src/Bar.kt b/src/Bar.kt\n"
                      "--- a/src/Bar.kt\n"
                      "+++ b/src/Bar.kt\n"
                      "@@ -10,4 +20,5 @@\n"
                      " context-20\n"
                      "-removed-old\n"
                      "+added-21\n"
                      "+added-22\n")
              (setq decknix-pr-review-diff--view-buffer vbuf)
              (goto-char (point-min))
              (search-forward "+added-22")
              (should (equal '("src/Bar.kt" . 22)
                             (decknix-pr-review-diff-location-at-point)))
              (decknix-pr-review-diff-add-comment-at-point "fix: guard null")
              (with-current-buffer vbuf
                (should (string-match-p "src/Bar.kt:22  fix: guard null"
                                        (buffer-string)))))
          (kill-buffer vbuf))))))

(ert-deftest decknix-prv--mark-submitted-stands-down-review-session ()
  "Submitting from `*PR Review*' clears the session's asking state, stands down, and only arms auto-close on clean APPROVE."
  (let ((sbuf (generate-new-buffer "*Claude: pr-upside-22541*"))
        (sent nil)
        (armed 0))
    (unwind-protect
        (cl-letf (((symbol-function 'derived-mode-p)
                   (lambda (&rest modes) (memq 'agent-shell-mode modes)))
                  ((symbol-function 'decknix--compose-submit-after-wait)
                   (lambda (target input) (push (cons target input) sent)))
                  ((symbol-function 'decknix-agent-arm-auto-close)
                   (lambda () (setq armed (1+ armed)))))
          ;; 1. COMMENT verdict with 1 inline question must NOT arm auto-close
          (decknix-pr-review-view--mark-submitted "UpsideRealty" "upside" 22541 "COMMENT" 1)
          (should (= 0 armed))
          ;; 2. APPROVE with 1 inline question must NOT arm auto-close
          (decknix-pr-review-view--mark-submitted "UpsideRealty" "upside" 22541 "APPROVE" 1)
          (should (= 0 armed))
          ;; 3. Clean APPROVE with 0 inline comments DOES arm auto-close
          (with-current-buffer sbuf
            (setq-local decknix--agent-turn-closing-text "Ready to proceed?")
            (setq-local decknix--agent-turn-ask-memo '("Ready to proceed?" . (:verdict "APPROVE"))))
          (decknix-pr-review-view--mark-submitted "UpsideRealty" "upside" 22541 "APPROVE" 0)
          (should (= 1 armed))
          (with-current-buffer sbuf
            (should (equal "APPROVE" decknix-pr-review-view--submitted))
            (should-not decknix--agent-turn-closing-text)
            (should-not decknix--agent-turn-ask-memo))
          (should (= 3 (length sent)))
          (should (eq sbuf (caar sent)))
          (should (string-match-p "stand down" (cdar sent))))
      (kill-buffer sbuf))))

(ert-deftest decknix-prv--bot-and-ops-auto-draft-plan ()
  "Dependabot/ops PRs without plan.json get an editable auto-draft plan."
  (let* ((bot-green '((title . "Bump gson from 2.10 to 2.11")
                      (state . "OPEN")
                      (isDraft . :false)
                      (author (login . "dependabot[bot]"))
                      (headRefName . "dependabot/gradle/gson-2.11")
                      (additions . 2) (deletions . 2) (changedFiles . 1)
                      (statusCheckRollup ((name . "build") (conclusion . "SUCCESS")))))
         (bot-red '((title . "Bump netty")
                    (state . "OPEN")
                    (isDraft . :false)
                    (author (login . "renovate[bot]"))
                    (statusCheckRollup ((name . "build") (conclusion . "FAILURE")))))
         (human '((title . "Refactor widget service")
                  (state . "OPEN")
                  (author (login . "alice"))
                  (headRefName . "feat/widgets")))
         (p-green (decknix-pr-review-view-default-plan-for-pr bot-green))
         (p-red (decknix-pr-review-view-default-plan-for-pr bot-red)))
    (should (decknix-pr-review-view-bot-author-p bot-green))
    (should (equal "APPROVE" (alist-get 'verdict p-green)))
    (should (equal "LGTM." (alist-get 'body p-green)))
    (should (eq t (alist-get 'auto_draft p-green)))
    (should-not (assq 'auto_draft (decknix-pr-review-view--plan-for-json p-green)))
    (should (equal "COMMENT" (alist-get 'verdict p-red)))
    (should (string-match-p "failing" (alist-get 'body p-red)))
    (should-not (decknix-pr-review-view-default-plan-for-pr human))
    (let ((rendered (decknix-pr-review-view-render (list :pr bot-green))))
      (should (string-match-p "auto-draft for bot/ops PR" rendered))
      (should (string-match-p "verdict  APPROVE" rendered)))))

(ert-deftest decknix-prv--stale-review-detection-and-incremental-diff ()
  "Stale reviews show a banner and `R' fetches the compare diff since my_review_sha."
  (let* ((hub '((items . (((repo . "acme/widgets")
                           (number . 42)
                           (my_review . "CHANGES_REQUESTED")
                           (my_review_sha . "1111111aaaaaaa")
                           (head_sha . "2222222bbbbbbb")
                           (changes_since_review . ((commits . (((sha . "2222222")))))))))))
         (pr '((title . "Update handler")
               (state . "OPEN")
               (author (login . "alice"))
               (headRefOid . "2222222bbbbbbb")))
         (stale (decknix-pr-review-view-stale-info "acme" "widgets" 42 pr hub))
         (banner (decknix-pr-review-view-render-stale-banner stale))
         (gh-calls nil))
    (should (plist-get stale :stale))
    (should (equal "1111111aaaaaaa" (plist-get stale :my-sha)))
    (should (string-match-p "STALE REVIEW" banner))
    (should (string-match-p "1111111 -> 2222222" banner))
    ;; Equal SHAs are not stale
    (should-not (decknix-pr-review-view-stale-info
                 "acme" "widgets" 42
                 '((headRefOid . "1111111aaaaaaa"))
                 '((items . (((repo . "acme/widgets") (number . 42)
                              (my_review . "APPROVED")
                              (my_review_sha . "1111111aaaaaaa")))))))
    ;; `R' invokes gh api compare/OLD...NEW
    (with-temp-buffer
      (decknix-pr-review-view-mode)
      (setq decknix-pr-review-view--pr '("acme" "widgets" 42 nil)
            decknix-pr-review-view--data (list :pr pr :stale stale))
      (let ((decknix-pr-review-view-gh-function
             (lambda (args cb)
               (push args gh-calls)
               (funcall cb t "diff --git a/a.kt b/a.kt\n+val x = 1\n"))))
        (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
          (decknix-pr-review-view-rereview)))
      (should (= 1 (length gh-calls)))
      (should (member "repos/acme/widgets/compare/1111111aaaaaaa...2222222bbbbbbb"
                      (car gh-calls)))
      (when-let* ((dbuf (get-buffer "*PR Diff (since 1111111): widgets#42*")))
        (kill-buffer dbuf)))))

(ert-deftest decknix-prv--ship-bot-pr-approves-and-merges ()
  "`S' on an unapproved bot PR approves and runs `gh pr merge --squash --auto'."
  (let ((gh-calls nil)
        (pr '((title . "Bump deps")
              (state . "OPEN")
              (isDraft . :false)
              (reviewDecision . "REVIEW_REQUIRED")
              (author (login . "dependabot[bot]"))
              (statusCheckRollup ((name . "ci") (conclusion . "SUCCESS"))))))
    (should (eq #'decknix-pr-review-view-ship-bot-pr
                (lookup-key decknix-pr-review-view-mode-map (kbd "S"))))
    (with-temp-buffer
      (decknix-pr-review-view-mode)
      (setq decknix-pr-review-view--pr '("acme" "widgets" 91 nil)
            decknix-pr-review-view--data (list :pr pr))
      (let ((decknix-pr-review-view-gh-function
             (lambda (args cb)
               (push args gh-calls)
               (funcall cb t ""))))
        (cl-letf (((symbol-function 'read-char-choice) (lambda (&rest _) ?a))
                  ((symbol-function 'decknix-pr-review-view--mark-submitted) #'ignore)
                  ((symbol-function 'decknix-pr-review-view-refresh) #'ignore))
          (decknix-pr-review-view-ship-bot-pr)))
      (let ((ordered (nreverse gh-calls)))
        (should (= 2 (length ordered)))
        (should (equal '("pr" "review" "91" "-R" "acme/widgets" "--approve" "-b" "LGTM.")
                       (nth 0 ordered)))
        (should (equal '("pr" "merge" "91" "-R" "acme/widgets" "--squash" "--auto")
                       (nth 1 ordered)))))))

(ert-deftest decknix-prv--resolve-execute-command-and-gh-api-preserves-inline ()
  "Auto-detects workspace pr-review-execute; gh fallback posts inline comments via REST API."
  (let* ((tmp-ws (make-temp-file "prv-ws-" t))
         (bin-dir (expand-file-name ".nc-tools/bin" tmp-ws))
         (fake-exec (expand-file-name "pr-review-execute" bin-dir))
         (tmp-state (make-temp-file "prv-state-" t))
         (decknix-pr-review-view-state-root (file-name-as-directory tmp-state))
         (decknix-pr-review-view-execute-command nil)
         (decknix-agent-workspace-root tmp-ws)
         (captured-args nil)
         (captured-payload nil))
    (unwind-protect
        (progn
          ;; 1. Auto-detects .nc-tools/bin/pr-review-execute under workspace root
          (make-directory bin-dir t)
          (with-temp-file fake-exec (insert "#!/bin/sh\nexit 0\n"))
          (set-file-modes fake-exec #o755)
          (should (equal fake-exec (decknix-pr-review-view--resolve-execute-command tmp-ws)))
          ;; 2. When ctx.json / executor unavailable, fallback posts inline comments via gh api
          (let ((decknix-pr-review-view-execute-command "/nonexistent/pr-review-execute")
                (decknix-agent-workspace-root "/nonexistent")
                (plan '((verdict . "APPROVE")
                        (body . "LGTM + 2 inline comments")
                        (inline_comments
                         ((path . "src/A.kt") (line . 47) (body . "question: intended?"))
                         ((path . "src/B.kt") (line . 27) (body . "nit: roman numerals")))
                        (bot_reactions . nil))))
            (with-temp-buffer
              (decknix-pr-review-view-mode)
              (setq decknix-pr-review-view--pr '("acme" "widgets" 22678 nil)
                    decknix-pr-review-view--data (list :plan plan
                                                       :plan-path (expand-file-name "plan.json" tmp-state)))
              (let ((decknix-pr-review-view-gh-function
                     (lambda (args cb)
                       (setq captured-args args)
                       (let ((idx (cl-position "--input" args :test #'equal)))
                         (when idx
                           (setq captured-payload
                                 (json-parse-string
                                  (with-temp-buffer
                                    (insert-file-contents (nth (1+ idx) args))
                                    (buffer-string))
                                  :object-type 'alist :array-type 'list))))
                       (funcall cb t "{}"))))
                (cl-letf (((symbol-function 'yes-or-no-p) (lambda (_) t))
                          ((symbol-function 'executable-find) (lambda (_) nil))
                          ((symbol-function 'decknix-pr-review-view--mark-submitted) #'ignore)
                          ((symbol-function 'decknix-pr-review-view-refresh) #'ignore))
                  (decknix-pr-review-view-submit))))
            (should (equal "api" (nth 0 captured-args)))
            (should (equal "repos/acme/widgets/pulls/22678/reviews" (nth 1 captured-args)))
            (should (equal "APPROVE" (alist-get 'event captured-payload)))
            (should (= 2 (length (alist-get 'comments captured-payload))))
            (should (equal "src/A.kt" (alist-get 'path (nth 0 (alist-get 'comments captured-payload)))))
            (should (equal 47 (alist-get 'line (nth 0 (alist-get 'comments captured-payload)))))))
      (ignore-errors (delete-directory tmp-ws t))
      (ignore-errors (delete-directory tmp-state t)))))

(ert-deftest decknix-pr-review-view--summary-shows-requested-reviewers ()
  "PR summary renders requested user & team reviewers cleanly."
  (let* ((pr '((title . "Fix auth")
               (state . "OPEN")
               (reviewRequests . (((login . "fabiogm"))
                                  ((slug . "connect"))))))
         (out (decknix-pr-review-view-render-summary pr)))
    (should (string-match-p "reviewers" out))
    (should (string-match-p "@fabiogm" out))
    (should (string-match-p "@connect" out))))

(ert-deftest decknix-pr-review-diff--line-numbers-and-inline-comments-overlay-and-edit ()
  "Diff decoration overlays old/new line numbers and renders/edits inline comments."
  (let ((vbuf (generate-new-buffer " *test-pr-view*"))
        (dbuf (generate-new-buffer " *test-pr-diff*")))
    (unwind-protect
        (progn
          (with-current-buffer vbuf
            (setq decknix-pr-review-view--pr '("acme" "widgets" 42 "https://github.com/acme/widgets/pull/42")
                  decknix-pr-review-view--data
                  (list :threads (list (list :path "src/Foo.kt" :line 11 :resolved nil
                                             :comments (list (list :author "alice" :body "nit: rename x"))))
                        :plan '((verdict . "APPROVE")
                                (body . "LGTM.")
                                (inline_comments . (((path . "src/Foo.kt") (line . 11) (body . "fix: null check"))))))))
          (with-current-buffer dbuf
            (insert "diff --git a/src/Foo.kt b/src/Foo.kt\n"
                    "--- a/src/Foo.kt\n"
                    "+++ b/src/Foo.kt\n"
                    "@@ -10,2 +10,2 @@\n"
                    " val a = 1\n"
                    "-val b = old()\n"
                    "+val b = new()\n")
            (setq decknix-pr-review-diff--view-buffer vbuf)
            (decknix-pr-review-diff-decorate)
            (let* ((ovs (overlays-in (point-min) (point-max)))
                   (before-strs (delq nil (mapcar (lambda (o) (overlay-get o 'before-string)) ovs)))
                   (after-strs (delq nil (mapcar (lambda (o) (overlay-get o 'after-string)) ovs))))
              (should (seq-some (lambda (s) (string-match-p "10   10 │" s)) before-strs))
              (should (seq-some (lambda (s) (string-match-p "11    · │" s)) before-strs))
              (should (seq-some (lambda (s) (string-match-p "·   11 │" s)) before-strs))
              (should (seq-some (lambda (s) (string-match-p "💬 @alice: nit: rename x" s)) after-strs))
              (should (seq-some (lambda (s) (string-match-p "✎ DRAFT \\[#1\\]: fix: null check" s)) after-strs)))
            ;; Edit the draft inline comment directly from the diff line
            (goto-char (point-min))
            (search-forward "+val b = new()")
            (beginning-of-line)
            (cl-letf (((symbol-function 'decknix-pr-review-view--save-and-paint)
                       (lambda (p) (setq decknix-pr-review-view--data
                                         (plist-put decknix-pr-review-view--data :plan p)))))
              (decknix-pr-review-diff-edit-comment-at-point "fix: guard null b"))
            (let* ((plan (with-current-buffer vbuf (plist-get decknix-pr-review-view--data :plan)))
                   (c0 (car (alist-get 'inline_comments plan))))
              (should (equal "fix: guard null b" (alist-get 'body c0))))))
      (kill-buffer vbuf)
      (kill-buffer dbuf))))

(provide 'decknix-pr-review-view-test)
;;; decknix-pr-review-view-test.el ends here
