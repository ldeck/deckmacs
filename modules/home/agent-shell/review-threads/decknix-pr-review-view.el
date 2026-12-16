;;; decknix-pr-review-view.el --- Read a PR's review in Emacs -*- lexical-binding: t -*-

;; Author: decknix
;; Maintainer: decknix
;; Package-Requires: ((emacs "29.1"))
;; Keywords: agent, hub, github, pr, review

;;; Commentary:
;;
;; Steps 4 and 5 of `specs/pr-review-in-emacs.md', read-only: one buffer
;; per PR, `*PR Review: repo#N*', showing its description, CI, the reviews
;; so far, every review thread grouped by file (paginated, so a large PR
;; is never silently truncated), and the plan the review agent composed,
;; when `/review-service-pr' saved one under
;; ~/.local/state/decknix/reviews/<owner>/<repo>/<n>/plan.json.
;;
;; Every `gh' call runs in a child process; the buffer opens at once and
;; each section fills in as its data arrives.  RET on a thread opens it on
;; GitHub; replying and resolving are later steps.
;;
;; Rendering is pure (data in, text out) and tested; the process plumbing
;; is a small layer around `decknix-pr-review-view-gh-function'.

;;; Code:

(require 'cl-lib)
(require 'map)
(require 'seq)
(require 'subr-x)
(require 'decknix-review-threads)

(defgroup decknix-pr-review-view nil
  "Read a PR's review in Emacs." :group 'decknix)

(defcustom decknix-pr-review-view-state-root
  (expand-file-name "~/.local/state/decknix/reviews/")
  "Where review sessions keep each PR's `ctx.json' and `plan.json'."
  :type 'directory :group 'decknix-pr-review-view)

(defvar decknix-pr-review-view-gh-function #'decknix-pr-review-view--gh
  "Runs `gh' with ARGS and calls CALLBACK with (OK OUTPUT).  Tests replace it.")

(defconst decknix-pr-review-view-pr-fields
  "title,author,body,state,isDraft,reviewDecision,reviewRequests,statusCheckRollup,reviews,headRefName,headRefOid,baseRefName,additions,deletions,changedFiles,createdAt,updatedAt,url"
  "The `gh pr view --json' fields the view shows.")

(defcustom decknix-pr-review-view-bot-ship-command "/ship"
  "Slash command dispatched when shipping a bot-authored PR via an agent."
  :type 'string :group 'decknix-pr-review-view)

(declare-function decknix--hub-bot-author-p "decknix-hub-mention-bot" (author))
(declare-function decknix--agent-pr-detect-workspace "decknix-agent-shell-workspace" (buf repo))
(declare-function decknix--agent-quickaction-start "decknix-quickaction-window"
                  (name tags cwd prompt &optional model permission-mode mode-arg background))
(declare-function decknix--nav-hub-start-review "decknix-agent-shell-workspace" (url &optional background))
(declare-function deckmacs-guide-pr-review "deckmacs-guide" (pr plan stale))
(declare-function deckmacs-guide-toggle "deckmacs-guide" ())

(defvar-local decknix-pr-review-view--pr nil
  "(OWNER REPO NUMBER URL) of the PR in this buffer.")

(defvar-local decknix-pr-review-view--data nil
  "What has arrived so far, a plist: `:pr', `:pr-error', `:threads',
`:threads-error', `:threads-loading', `:plan', `:plan-path'.")

(defvar-local decknix-pr-review-view--generation 0
  "Bumped on each refresh, so a reply to an earlier fetch is ignored.")

;; ── paths ────────────────────────────────────────────────────────────

(defun decknix-pr-review-view-state-dir (owner repo number)
  "Return the directory a review session keeps OWNER/REPO#NUMBER's files in."
  (file-name-as-directory
   (expand-file-name (format "%s/%s/%s" owner repo number)
                     decknix-pr-review-view-state-root)))

(defun decknix-pr-review-view-read-plan (dir)
  "Return DIR's `plan.json' parsed, or nil when absent or unreadable."
  (let ((file (expand-file-name "plan.json" dir)))
    (when (file-readable-p file)
      (ignore-errors
        (with-temp-buffer
          (insert-file-contents file)
          (json-parse-buffer :object-type 'alist :array-type 'list
                             :null-object nil :false-object nil))))))

(defun decknix-pr-review-view-thread-url (owner repo number thread)
  "Return THREAD's URL on GitHub: its first comment's discussion anchor."
  (let ((id (plist-get (car (plist-get thread :comments)) :id)))
    (format "https://github.com/%s/%s/pull/%s%s" owner repo number
            (if id (format "#discussion_r%s" id) "/files"))))

;; ── rendering (pure) ─────────────────────────────────────────────────

(defvar-local decknix-pr-review-view--submitted nil
  "Non-nil on an agent-shell review buffer whose review was submitted via `C-c C-c' in `*PR Review*'.")

(defvar decknix-pr-review-view--submitted-prs (make-hash-table :test 'equal)
  "Map `repo#number' -> `(HEAD-SHA . TIMESTAMP)' for reviews submitted via `C-c C-c'.
Prevents `*Review Board*' from misclassifying a just-submitted review as
`Re-review' before `decknix-hub' refreshes `github-reviews.json'.")

(defun decknix-pr-review-view--heading (text)
  "Return TEXT as a styled section heading line."
  (concat (propertize (concat "━━ " text) 'face '(:inherit font-lock-keyword-face :weight bold))
          "\n"))

(defun decknix-pr-review-view--indent (text prefix)
  "Return TEXT with every line prefixed by PREFIX."
  (mapconcat (lambda (l) (concat prefix l)) (split-string (or text "") "\n") "\n"))

(defun decknix-pr-review-view--pill (text face)
  "Return a bracketed badge `[TEXT]' in FACE."
  (propertize (format "[%s]" text) 'face face))

(defun decknix-pr-review-view--verdict-face (verdict)
  "Return the face for review VERDICT / decision."
  (pcase verdict
    ((or "APPROVE" "APPROVED") '(:inherit success :weight bold))
    ((or "REQUEST_CHANGES" "CHANGES_REQUESTED") '(:inherit error :weight bold))
    ((or "COMMENT" "COMMENTED") '(:inherit font-lock-function-name-face :weight bold))
    (_ '(:inherit warning :weight bold))))

(defun decknix-pr-review-view--extract-reviewers (pr &optional hub-item)
  "Return a deduplicated list of requested reviewer strings from PR or HUB-ITEM."
  (let* ((raw (alist-get 'reviewRequests pr))
         (reqs (if (vectorp raw) (append raw nil) raw))
         (from-pr
          (delq nil
                (mapcar (lambda (r)
                          (or (when-let* ((login (alist-get 'login r)))
                                (concat "@" login))
                              (when-let* ((slug (or (alist-get 'slug r) (alist-get 'name r))))
                                (concat "@" slug))))
                        reqs)))
         (raw-hub (and (null from-pr) hub-item (alist-get 'requested_reviewers hub-item)))
         (from-hub
          (mapcar (lambda (r)
                    (if (string-prefix-p "team:" r)
                        (concat "@" (substring r 5))
                      (concat "@" r)))
                  (if (vectorp raw-hub) (append raw-hub nil) raw-hub))))
    (delete-dups (seq-filter #'stringp (or from-pr from-hub)))))

(defun decknix-pr-review-view-render-summary (pr &optional hub-item)
  "Return the title block for PR (`gh pr view' JSON as an alist).  Pure."
  (let* ((state (or (alist-get 'state pr) "OPEN"))
         (draft (eq (alist-get 'isDraft pr) t))
         (decision (or (alist-get 'reviewDecision pr) "-"))
         (reviewers (decknix-pr-review-view--extract-reviewers pr hub-item))
         (state-face (cond (draft 'shadow)
                           ((equal state "OPEN") 'success)
                           ((equal state "MERGED") 'font-lock-keyword-face)
                           (t 'error))))
    (concat
     (propertize (or (alist-get 'title pr) "") 'face '(:weight bold :height 1.1)) "\n"
     "  "
     (decknix-pr-review-view--pill (if draft "DRAFT" state) state-face) " "
     (decknix-pr-review-view--pill (format "decision %s" decision)
                                   (decknix-pr-review-view--verdict-face decision))
     (format "  by %s   %s -> %s   +%s/-%s in %s files%s   updated %s\n"
             (propertize (or (alist-get 'login (alist-get 'author pr)) "?") 'face 'bold)
             (propertize (or (alist-get 'headRefName pr) "?") 'face 'font-lock-variable-name-face)
             (propertize (or (alist-get 'baseRefName pr) "?") 'face 'font-lock-variable-name-face)
             (or (alist-get 'additions pr) 0)
             (or (alist-get 'deletions pr) 0)
             (or (alist-get 'changedFiles pr) 0)
             (if draft "  (draft)" "")
             (or (alist-get 'updatedAt pr) "?"))
     (if reviewers
         (concat "  "
                 (propertize "reviewers  " 'face 'font-lock-comment-face)
                 (propertize (string-join reviewers " · ") 'face 'font-lock-constant-face)
                 "\n")
       ""))))

(defun decknix-pr-review-view--chromium-executable ()
  "Locate a local Chromium/Chrome binary for Puppeteer (`mmdc')."
  (or (getenv "PUPPETEER_EXECUTABLE_PATH")
      (seq-find #'file-executable-p
                (list "/Applications/Chromium.app/Contents/MacOS/Chromium"
                      (expand-file-name "~/Applications/Nix Apps/Chromium.app/Contents/MacOS/Chromium")
                      (expand-file-name "~/Applications/Home Manager Apps/Chromium.app/Contents/MacOS/Chromium")
                      "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome"))))

(defvar decknix-pr-review-view--mermaid-inflight (make-hash-table :test 'equal)
  "Hashes of Mermaid diagrams currently rendering asynchronously via `mmdc'.")

(defun decknix-pr-review-view--mermaid-png (source &optional buf)
  "Return cached 2x PNG path for Mermaid SOURCE, or schedule async `mmdc' render for BUF.
Uses PNG rather than SVG for Emacs buffers because Mermaid v11 emits node and
edge labels inside XHTML `<foreignObject>' tags, which Emacs's `librsvg'
ignores (rendering blank boxes with no text).  Never blocks the Emacs main
thread: if the PNG is not yet cached, spawns `mmdc' via `make-process' and
repaints BUF on completion."
  (when (and (stringp source) (not (string-empty-p (string-trim source))))
    (let* ((hash (substring (secure-hash 'sha256 source) 0 16))
           (dir (expand-file-name "~/.cache/decknix/pr-diagrams"))
           (in-file (expand-file-name (concat hash ".mmd") dir))
           (out-png (expand-file-name (concat hash ".png") dir))
           (target-buf (or buf (current-buffer))))
      (cond
       ((file-readable-p out-png)
        out-png)
       ((and (not (gethash hash decknix-pr-review-view--mermaid-inflight))
             (executable-find "mmdc"))
        (puthash hash t decknix-pr-review-view--mermaid-inflight)
        (ignore-errors
          (make-directory dir t)
          (with-temp-file in-file (insert source "\n"))
          (let* ((chrome (decknix-pr-review-view--chromium-executable))
                 (process-environment
                  (if (and chrome (not (getenv "PUPPETEER_EXECUTABLE_PATH")))
                      (cons (concat "PUPPETEER_EXECUTABLE_PATH=" chrome) process-environment)
                    process-environment)))
            (make-process
             :name (concat "mmdc-png-" hash)
             :buffer nil
             :command (list "mmdc" "-i" in-file "-o" out-png "-s" "2" "-b" "white")
             :noquery t
             :sentinel
             (lambda (proc _ev)
               (unless (process-live-p proc)
                 (remhash hash decknix-pr-review-view--mermaid-inflight)
                 (when (and (eql 0 (process-exit-status proc))
                            (file-readable-p out-png)
                            (buffer-live-p target-buf))
                   (with-current-buffer target-buf
                     (when (derived-mode-p 'decknix-pr-review-view-mode)
                       (decknix-pr-review-view--paint)))))))))
        nil)
       (t nil)))))

(defun decknix-pr-review-view--mermaid-svg (source)
  "Render Mermaid SOURCE string to an SVG file path (cached by SHA-256), or nil."
  (when (and (stringp source) (not (string-empty-p (string-trim source)))
             (executable-find "mmdc"))
    (let* ((hash (substring (secure-hash 'sha256 source) 0 16))
           (dir (expand-file-name "~/.cache/decknix/pr-diagrams"))
           (in-file (expand-file-name (concat hash ".mmd") dir))
           (out-svg (expand-file-name (concat hash ".svg") dir)))
      (unless (file-readable-p out-svg)
        (ignore-errors
          (make-directory dir t)
          (with-temp-file in-file (insert source "\n"))
          (let* ((chrome (decknix-pr-review-view--chromium-executable))
                 (process-environment
                  (if (and chrome (not (getenv "PUPPETEER_EXECUTABLE_PATH")))
                      (cons (concat "PUPPETEER_EXECUTABLE_PATH=" chrome) process-environment)
                    process-environment)))
            (call-process "mmdc" nil nil nil "-i" in-file "-o" out-svg))))
      (and (file-readable-p out-svg) out-svg))))

(defun decknix-pr-review-view--style-markdown-line (line)
  "Apply lightweight faces to a single Markdown LINE.  Pure."
  (cond
   ((string-match "^\\(##+\\)[ \t]+\\(.+\\)$" line)
    (concat "  " (propertize (match-string 2 line)
                             'face '(:inherit font-lock-function-name-face :weight bold))))
   ((string-match "^[ \t]*[-*][ \t]+\\(.+\\)$" line)
    (concat "    • " (match-string 1 line)))
   ((string-match "^[ \t]*\\([0-9]+\\.\\)[ \t]+\\(.+\\)$" line)
    (concat "    " (propertize (match-string 1 line) 'face 'bold) " " (match-string 2 line)))
   (t (concat "  " line))))

(defun decknix-pr-review-view-render-description (pr)
  "Return PR's description section with styled Markdown, folded <details>, and Mermaid diagrams."
  (let ((body (string-trim (or (alist-get 'body pr) ""))))
    (concat
     (decknix-pr-review-view--heading "Description")
     (if (string-empty-p body)
         "  (none)\n"
       (let ((lines (split-string body "\n"))
             (in-details nil)
             (in-fence nil)
             (fence-lang nil)
             (fence-lines nil)
             (out nil))
         (dolist (line lines)
           (cond
            (in-details
             (when (string-match-p "</details>" line)
               (setq in-details nil)))
            ((string-match-p "<details\\b" line)
             (setq in-details t)
             (push (propertize "  ▸ (collapsed <details> section)" 'face 'font-lock-comment-face) out))
            (in-fence
             (if (string-match-p "^[ \t]*```[ \t]*$" line)
                 (let ((code (string-join (nreverse fence-lines) "\n")))
                   (if (and (equal (downcase (or fence-lang "")) "mermaid")
                            (display-graphic-p)
                            (fboundp 'image-type-available-p)
                            (image-type-available-p 'png))
                       (let ((png (decknix-pr-review-view--mermaid-png code)))
                         (if png
                             (push (concat "  "
                                           (propertize "[mermaid diagram]"
                                                       'display (create-image png 'png nil :max-width 680)))
                                   out)
                           (push (propertize (decknix-pr-review-view--indent code "    │ ")
                                             'face 'font-lock-doc-face)
                                 out)))
                     (push (propertize (decknix-pr-review-view--indent code "    │ ")
                                       'face 'font-lock-doc-face)
                           out))
                   (setq in-fence nil fence-lang nil fence-lines nil))
               (push line fence-lines)))
            ((string-match "^[ \t]*```[ \t]*\\([a-zA-Z0-9_-]*\\)[ \t]*$" line)
             (setq in-fence t
                   fence-lang (match-string 1 line)
                   fence-lines nil))
            (t
             (push (decknix-pr-review-view--style-markdown-line line) out))))
         (concat (string-join (nreverse out) "\n") "\n"))))))

(defun decknix-pr-review-view--check-result (check)
  "Return CHECK's outcome word: its conclusion, else its state or status."
  (let ((r (or (alist-get 'conclusion check) (alist-get 'state check)
               (alist-get 'status check))))
    (if (or (null r) (equal r "")) "PENDING" r)))

(defun decknix-pr-review-view-render-ci (pr)
  "Return PR's CI section, compacting passing checks unless failures exist.  Pure."
  (let* ((checks (alist-get 'statusCheckRollup pr))
         (bad '("FAILURE" "ERROR" "TIMED_OUT" "CANCELLED" "ACTION_REQUIRED"))
         (ok '("SUCCESS" "NEUTRAL" "SKIPPED"))
         (bad-Or-pending
          (seq-remove (lambda (c) (member (decknix-pr-review-view--check-result c) ok))
                      checks))
         (pass-count (seq-count (lambda (c) (equal (decknix-pr-review-view--check-result c) "SUCCESS"))
                                checks))
         (skip-count (seq-count (lambda (c) (member (decknix-pr-review-view--check-result c) '("SKIPPED" "NEUTRAL")))
                                checks))
         (sorted (sort (copy-sequence checks)
                       (lambda (a b)
                         (and (member (decknix-pr-review-view--check-result a) bad)
                              (not (member (decknix-pr-review-view--check-result b) bad)))))))
    (concat
     (decknix-pr-review-view--heading "CI")
     (cond
      ((null checks) "  (no checks)\n")
      ((null bad-Or-pending)
       (concat
        (format "  %s  %d passed%s\n"
                (propertize "✓ All checks passing" 'face 'success)
                pass-count
                (if (> skip-count 0) (format " · %d skipped" skip-count) ""))
        (mapconcat (lambda (c)
                     (let ((result (decknix-pr-review-view--check-result c)))
                       (format "  %-9s %s\n"
                               (propertize result 'face 'font-lock-comment-face)
                               (propertize (or (alist-get 'name c) (alist-get 'context c) "?")
                                           'face 'font-lock-comment-face))))
                   (seq-take sorted 5) "")
        (if (> (length sorted) 5)
            (propertize (format "  … +%d more passing checks\n" (- (length sorted) 5))
                        'face 'font-lock-comment-face)
          "")))
      (t
       (mapconcat (lambda (c)
                    (let ((result (decknix-pr-review-view--check-result c)))
                      (format "  %-9s %s\n"
                              (propertize result 'face
                                          (cond ((member result bad) 'error)
                                                ((member result ok) 'success)
                                                (t 'warning)))
                              (or (alist-get 'name c) (alist-get 'context c) "?"))))
                  sorted ""))))))

(defun decknix-pr-review-view-render-reviews (pr)
  "Return PR's reviews section, oldest first.  Pure."
  (let ((reviews (alist-get 'reviews pr)))
    (concat (decknix-pr-review-view--heading "Reviews")
            (if (null reviews)
                "  (none yet)\n"
              (mapconcat
               (lambda (r)
                 (let ((body (string-trim (or (alist-get 'body r) ""))))
                   (format "  %-18s %-17s %s\n"
                           (or (alist-get 'login (alist-get 'author r)) "?")
                           (or (alist-get 'state r) "?")
                           (truncate-string-to-width
                            (car (split-string body "\n")) 70 nil nil "…"))))
               reviews "")))))

(defun decknix-pr-review-view--thread-flag (thread)
  "Return THREAD's disposition word."
  (cond ((plist-get thread :resolved) "resolved")
        ((plist-get thread :outdated) "outdated")
        (t "open")))

(defun decknix-pr-review-view-render-threads (threads)
  "Return the threads section for THREADS, grouped by file.  Pure.
Each thread line carries the text property `decknix-pr-review-thread'
with the thread plist, which RET reads."
  (let ((summary (decknix-review-threads-summary threads)))
    (concat
     (decknix-pr-review-view--heading
      (format "Threads  %d open, %d resolved, %d outdated"
              (plist-get summary :actionable) (plist-get summary :resolved)
              (plist-get summary :outdated)))
     (if (null threads)
         "  (none)\n"
       (mapconcat
        (lambda (file)
          (concat
           (propertize (concat "  " (if (string-empty-p (car file)) "(no file)" (car file)))
                       'face 'font-lock-function-name-face)
           "\n"
           (mapconcat
            (lambda (thread)
              (let* ((open (decknix-review-threads-actionable-p thread))
                     (head (format "    L%-5s %-8s %s\n"
                                   (or (plist-get thread :line) "?")
                                   (decknix-pr-review-view--thread-flag thread)
                                   (string-join (plist-get thread :authors) ", ")))
                     (comments
                      (mapconcat
                       (lambda (c)
                         (concat (format "      %s: " (or (plist-get c :author) "?"))
                                 (string-trim
                                  (decknix-pr-review-view--indent
                                   (string-trim (plist-get c :body)) "        "))
                                 "\n"))
                       (plist-get thread :comments) "")))
                (propertize (concat (propertize head 'face (if open 'warning 'font-lock-comment-face))
                                    (if open comments ""))
                            'decknix-pr-review-thread thread)))
            (cdr file) "")))
        (decknix-review-threads-group-by-file threads) "")))))

(defun decknix-pr-review-view-bot-author-p (pr)
  "Non-nil when PR's author is a known dependency/ops bot."
  (let* ((login (or (alist-get 'login (alist-get 'author pr)) ""))
         (low (downcase login)))
    (and (not (string-empty-p low))
         (or (and (fboundp 'decknix--hub-bot-author-p)
                  (decknix--hub-bot-author-p login))
             (string-suffix-p "[bot]" low)
             (string-prefix-p "app/" low)
             (member low '("dependabot" "renovate" "github-actions" "kargo" "snyk-bot"))))))

(defun decknix-pr-review-view-ops-pr-p (pr)
  "Non-nil when PR looks like a dependency bump or ops/GitOps change."
  (or (decknix-pr-review-view-bot-author-p pr)
      (let ((title (downcase (or (alist-get 'title pr) "")))
            (branch (downcase (or (alist-get 'headRefName pr) ""))))
        (or (string-prefix-p "dependabot/" branch)
            (string-prefix-p "renovate/" branch)
            (string-prefix-p "kargo/" branch)
            (string-match-p "\\`\\(chore(deps[^)]*)\\|build(deps[^)]*)\\|bump \\)" title)))))

(defun decknix-pr-review-view--ci-summary (pr)
  "Return `(STATUS . DETAIL)' for PR's `statusCheckRollup'.  Pure.
STATUS is one of `green', `failing', `pending', or `none'."
  (let ((checks (alist-get 'statusCheckRollup pr))
        (total 0) (fail 0) (pend 0))
    (dolist (c (if (vectorp checks) (append checks nil) checks))
      (setq total (1+ total))
      (let ((res (decknix-pr-review-view--check-result c)))
        (cond
         ((member res '("FAILURE" "ERROR" "TIMED_OUT" "CANCELLED" "ACTION_REQUIRED"))
          (setq fail (1+ fail)))
         ((member res '("PENDING" "IN_PROGRESS" "QUEUED" "EXPECTED" ""))
          (setq pend (1+ pend))))))
    (cond
     ((= total 0) (cons 'none "no checks"))
     ((> fail 0) (cons 'failing (format "%d/%d failing" fail total)))
     ((> pend 0) (cons 'pending (format "%d/%d pending" pend total)))
     (t (cons 'green (format "%d/%d passing" total total))))))

(defun decknix-pr-review-view-default-plan-for-pr (pr)
  "Synthesise an editable auto-draft plan for a bot/ops PR when no plan.json exists.
Returns nil for non-bot, non-ops PRs."
  (when (and pr (decknix-pr-review-view-ops-pr-p pr))
    (let* ((state (or (alist-get 'state pr) "OPEN"))
           (draft (eq (alist-get 'isDraft pr) t))
           (author (or (alist-get 'login (alist-get 'author pr)) "bot"))
           (ci (decknix-pr-review-view--ci-summary pr))
           (ci-st (car ci))
           (ci-det (cdr ci))
           (can-approve (and (equal state "OPEN")
                             (not draft)
                             (memq ci-st '(green none))))
           (verdict (if can-approve "APPROVE" "COMMENT"))
           (body (cond
                  (can-approve "LGTM.")
                  ((eq ci-st 'failing) (format "Holding approval: CI %s." ci-det))
                  ((eq ci-st 'pending) (format "Holding approval while CI is %s." ci-det))
                  (draft "PR is still a draft.")
                  (t (format "PR state is %s." state))))
           (summary (format "%s PR by %s: +%s/-%s across %s file(s); CI %s."
                            (if (decknix-pr-review-view-bot-author-p pr) "Bot" "Ops")
                            author
                            (or (alist-get 'additions pr) 0)
                            (or (alist-get 'deletions pr) 0)
                            (or (alist-get 'changedFiles pr) 0)
                            ci-det)))
      (list (cons 'verdict verdict)
            (cons 'body body)
            (cons 'inline_comments nil)
            (cons 'bot_reactions nil)
            (cons 'auto_draft t)
            (cons 'walkthrough (list (cons 'summary summary)))))))

(defun decknix-pr-review-view--hub-item-for (owner repo number &optional hub-reviews)
  "Find the hub review item for OWNER/REPO#NUMBER in HUB-REVIEWS (or `decknix--hub-reviews')."
  (let* ((feed (or hub-reviews (and (boundp 'decknix--hub-reviews) decknix--hub-reviews)))
         (items (and (listp feed) (alist-get 'items feed)))
         (full (format "%s/%s" owner repo))
         (num (if (numberp number) number (string-to-number (format "%s" number)))))
    (seq-find (lambda (it)
                (and (eql (alist-get 'number it) num)
                     (let ((r (or (alist-get 'repo it) "")))
                       (or (string-equal-ignore-case r full)
                           (string-equal-ignore-case r repo)))))
              (if (vectorp items) (append items nil) items))))

(defun decknix-pr-review-view--sha-prefix-equal-p (a b)
  "Non-nil when SHAs A and B share a prefix of at least 7 hex chars."
  (and (stringp a) (stringp b)
       (>= (length a) 7) (>= (length b) 7)
       (let ((n (min (length a) (length b))))
         (string-equal-ignore-case (substring a 0 n) (substring b 0 n)))))

(defun decknix-pr-review-view-stale-info (owner repo number pr &optional hub-reviews)
  "Return a plist describing whether the viewer's prior review on OWNER/REPO#NUMBER is stale.
Returns nil when there is no prior review or the prior review covers HEAD."
  (let* ((item (decknix-pr-review-view--hub-item-for owner repo number hub-reviews))
         (my-state (and item (alist-get 'my_review item)))
         (my-sha (and item (alist-get 'my_review_sha item)))
         (since (and item (alist-get 'changes_since_review item)))
         (commits-raw (and since (alist-get 'commits since)))
         (commits (if (vectorp commits-raw) (append commits-raw nil) commits-raw))
         (head-sha (or (and pr (alist-get 'headRefOid pr))
                       (and item (alist-get 'head_sha item))))
         (sha-moved (and (stringp my-sha) (not (string-empty-p my-sha))
                         (stringp head-sha) (not (string-empty-p head-sha))
                         (not (decknix-pr-review-view--sha-prefix-equal-p my-sha head-sha))))
         (dismissed (equal my-state "DISMISSED"))
         (has-commits (and (listp commits) (> (length commits) 0))))
    (when (and my-state (not (equal my-state "PENDING"))
               (or sha-moved dismissed has-commits))
      (list :stale t
            :my-state my-state
            :my-sha my-sha
            :head-sha head-sha
            :commits (length commits)
            :reason (cond
                     (dismissed "review dismissed after push")
                     (has-commits (format "+%d commit%s since review"
                                          (length commits)
                                          (if (= (length commits) 1) "" "s")))
                     (t "head moved since review"))))))

(defun decknix-pr-review-view-render-stale-banner (stale)
  "Render the amber stale-review banner for STALE plist, or empty string."
  (if (null stale)
      ""
    (let* ((state (or (plist-get stale :my-state) "REVIEWED"))
           (old (plist-get stale :my-sha))
           (new (plist-get stale :head-sha))
           (range (if (and (stringp old) (>= (length old) 7)
                           (stringp new) (>= (length new) 7))
                      (format "  %s -> %s" (substring old 0 7) (substring new 0 7))
                    ""))
           (reason (or (plist-get stale :reason) "updated since review")))
      (concat
       "  "
       (propertize (format "⚑ STALE REVIEW (%s%s · %s)" state range reason)
                   'face '(:inherit warning :weight bold))
       (propertize "   [R] incremental diff   [C-u R] agent re-review\n"
                   'face 'font-lock-comment-face)))))

(defun decknix-pr-review-view--plan-for-json (plan)
  "Return a copy of PLAN with array fields coerced to vectors for `json-serialize'."
  (mapcar (lambda (cell)
            (if (memq (car cell) '(inline_comments bot_reactions))
                (cons (car cell) (vconcat (cdr cell)))
              cell))
          (cl-remove-if (lambda (cell) (eq (car cell) 'auto_draft)) plan)))

(defun decknix-pr-review-view-write-plan (path plan)
  "Write PLAN alist as JSON to PATH."
  (when (and path (stringp path))
    (make-directory (file-name-directory path) t)
    (with-temp-file path
      (insert (json-serialize (decknix-pr-review-view--plan-for-json plan)
                              :null-object nil
                              :false-object :false)
              "\n"))))

(defun decknix-pr-review-view-canonical-approve-body (inline-count thumbs-up-count)
  "Return the canonicalExampleCloud approve body for INLINE-COUNT and THUMBS-UP-COUNT.  Pure."
  (let ((parts nil))
    (when (> inline-count 0)
      (push (format "%d inline %s" inline-count
                    (if (= inline-count 1) "comment" "comments"))
            parts))
    (when (> thumbs-up-count 0)
      (push (format "thumbs up to %d bot %s" thumbs-up-count
                    (if (= thumbs-up-count 1) "comment" "comments"))
            parts))
    (if parts
        (concat "LGTM + " (string-join (nreverse parts) " + "))
      "LGTM.")))

(defun decknix-pr-review-view--sync-approve-body (plan)
  "If PLAN's verdict is APPROVE, update its body to match canonical counts.  Pure."
  (if (not (equal (alist-get 'verdict plan) "APPROVE"))
      plan
    (let* ((inline (alist-get 'inline_comments plan))
           (reactions (alist-get 'bot_reactions plan))
           (thumbs (seq-count (lambda (r)
                                (member (alist-get 'reaction r) '("+" "+1" "thumbs_up" "👍")))
                              reactions))
           (body (decknix-pr-review-view-canonical-approve-body (length inline) thumbs))
           (out (copy-sequence plan)))
      (setf (alist-get 'body out) body)
      out)))

(defun decknix-pr-review-view-render-walkthrough (walkthrough)
  "Render WALKTHROUGH (`before_what', `after_what', `before_why', `after_why', `steps', `glossary').  Pure."
  (if (null walkthrough)
      ""
    (let ((bg (alist-get 'background walkthrough))
          (bw (alist-get 'before_what walkthrough))
          (aw (alist-get 'after_what walkthrough))
          (by (alist-get 'before_why walkthrough))
          (ay (alist-get 'after_why walkthrough))
          (steps (alist-get 'steps walkthrough))
          (glossary (alist-get 'glossary walkthrough)))
      (concat
       (decknix-pr-review-view--heading "Walkthrough (Before / After & Call Order)")
       (if (and bg (not (string-empty-p bg)))
           (concat (decknix-pr-review-view--indent bg "  ") "\n\n")
         "")
       (if (or bw aw)
           (concat "  WHAT (Before): " (or bw "-") "\n"
                   "  WHAT (After):  " (or aw "-") "\n")
         "")
       (if (or by ay)
           (concat "  WHY  (Before): " (or by "-") "\n"
                   "  WHY  (After):  " (or ay "-") "\n")
         "")
       (if steps
           (concat "\n  Call-order steps\n"
                   (mapconcat
                    (lambda (s)
                      (format "    %s. %s (%s)\n"
                              (or (alist-get 'step s) "?")
                              (or (alist-get 'title s) "?")
                              (or (alist-get 'target s) "?")))
                    steps ""))
         "")
       (if glossary
           (concat "\n  Glossary\n"
                   (mapconcat
                    (lambda (g)
                      (format "    %s: %s\n"
                              (propertize (or (alist-get 'term g) "?") 'face 'bold)
                              (or (alist-get 'definition g) "")))
                    glossary ""))
         "")
       "\n"))))

(defun decknix-pr-review-view-render-plan (plan path)
  "Return the agent's plan section for PLAN read from PATH.  Pure.
Tags verdict, body, and each inline comment with text properties so `v', `e',
`a', `k' and `C-c C-c' can edit and submit the review directly from Emacs."
  (concat
   (decknix-pr-review-view--heading
    (if (alist-get 'auto_draft plan)
        "Review plan (auto-draft for bot/ops PR)"
      "Agent's plan"))
   (if (null plan)
       (concat
        (format "  (none saved%s)\n" (if path (format " at %s" path) ""))
        (propertize "  Press v (verdict), e (edit body), a (inline comment), or C-c C-c (submit).\n"
                    'face 'font-lock-comment-face))
     (let* ((verdict (or (alist-get 'verdict plan) "APPROVE"))
            (inline (alist-get 'inline_comments plan))
            (reactions (alist-get 'bot_reactions plan))
            (auto-draft (alist-get 'auto_draft plan))
            (idx 0))
       (concat
        (propertize (format "  verdict  %s%s\n\n"
                            (propertize verdict 'face (decknix-pr-review-view--verdict-face verdict))
                            (if auto-draft
                                (propertize "   (auto-draft · v verdict · e edit · C-c C-c submit · S ship)"
                                            'face 'font-lock-comment-face)
                              ""))
                    'decknix-pr-review-plan-field 'verdict)
        (propertize (concat (decknix-pr-review-view--indent
                             (string-trim (or (alist-get 'body plan) "")) "  ")
                            "\n")
                    'decknix-pr-review-plan-field 'body)
        (if (null inline) ""
          (concat "\n  " (propertize (format "inline comments (%d)" (length inline)) 'face 'bold) "\n"
                  (mapconcat
                   (lambda (c)
                     (prog1
                         (let ((loc (format "%s:%s" (or (alist-get 'path c) "?")
                                            (or (alist-get 'line c) "?"))))
                           (propertize
                            (format "    %s  %s\n"
                                    (propertize loc 'face 'font-lock-function-name-face)
                                    (string-trim (or (alist-get 'body c) "")))
                            'decknix-pr-review-inline-idx idx
                            'decknix-pr-review-inline c))
                       (setq idx (1+ idx))))
                   inline "")))
        (if (null reactions) ""
          (concat "\n  " (propertize "bot reactions" 'face 'bold) "\n"
                  (mapconcat (lambda (r)
                               (format "    %s on %s\n" (or (alist-get 'reaction r) "?")
                                       (or (alist-get 'comment_id r) "?")))
                             reactions "")))
        (if-let* ((wt (alist-get 'walkthrough plan)))
            (concat "\n" (decknix-pr-review-view-render-walkthrough wt))
          ""))))))

(defun decknix-pr-review-view-render (data)
  "Return the whole buffer text for DATA (see `decknix-pr-review-view--data')."
  (let* ((pr (plist-get data :pr))
         (stale (plist-get data :stale))
         (plan (or (plist-get data :plan)
                   (decknix-pr-review-view-default-plan-for-pr pr))))
    (concat
     (cond (pr (decknix-pr-review-view-render-summary pr))
           ((plist-get data :pr-error)
            (propertize (format "Could not read the PR: %s\n" (plist-get data :pr-error))
                        'face 'error))
           (t "Loading the PR...\n"))
     (decknix-pr-review-view-render-stale-banner stale)
     "\n"
     (or (and (fboundp 'deckmacs-guide-pr-review)
              (deckmacs-guide-pr-review pr plan stale))
         "")
     (decknix-pr-review-view-render-plan plan (plist-get data :plan-path))
     "\n"
     (if pr
         (concat (decknix-pr-review-view-render-description pr) "\n"
                 (decknix-pr-review-view-render-ci pr) "\n"
                 (decknix-pr-review-view-render-reviews pr) "\n")
       "")
     (cond ((plist-get data :threads-error)
            (concat (decknix-pr-review-view--heading "Threads")
                    (propertize (format "  Could not read the threads: %s\n"
                                        (plist-get data :threads-error))
                                'face 'error)))
           ((plist-get data :threads-loading)
            (concat (decknix-pr-review-view--heading "Threads") "  Loading...\n"))
           (t (decknix-pr-review-view-render-threads (plist-get data :threads)))))))

;; ── fetching ─────────────────────────────────────────────────────────

(defun decknix-pr-review-view--gh (args callback)
  "Run `gh' with ARGS in a child process; call CALLBACK with (OK OUTPUT)."
  (let ((out (generate-new-buffer " *pr-review-view-gh*")))
    (condition-case err
        (make-process
         :name "pr-review-view-gh" :buffer out :command (cons "gh" args)
         :connection-type 'pipe :noquery t
         :sentinel (lambda (proc _event)
                     (unless (process-live-p proc)
                       (let ((text (with-current-buffer out (buffer-string))))
                         (kill-buffer out)
                         (funcall callback (eql 0 (process-exit-status proc)) text)))))
      (error (kill-buffer out)
             (funcall callback nil (error-message-string err))))))

(defun decknix-pr-review-view--parse (text)
  "Return TEXT parsed as JSON (alists and lists), or nil."
  (ignore-errors
    (json-parse-string text :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun decknix-pr-review-view--first-line (text)
  "Return the first non-blank line of TEXT, for an error message."
  (or (seq-find (lambda (l) (not (string-empty-p (string-trim l))))
                (split-string (or text "") "\n"))
      "no output"))

(defun decknix-pr-review-view-fetch-threads (owner repo number callback &optional after acc)
  "Fetch every review thread of OWNER/REPO#NUMBER, then CALLBACK.
CALLBACK gets (THREADS) on success or (nil ERROR) on failure.  Follows
`pageInfo' one page at a time (AFTER is the cursor, ACC the threads so
far), so a PR with more threads than a page is read whole rather than
truncated."
  (funcall decknix-pr-review-view-gh-function
           (append (list "api" "graphql"
                         "-f" (concat "query=" decknix-review-threads-query)
                         "-f" (concat "owner=" owner)
                         "-f" (concat "repo=" repo)
                         "-F" (format "pr=%s" number)
                         "-F" (format "size=%s" decknix-review-threads-page-size))
                   (and after (list "-f" (concat "after=" after))))
           (lambda (ok text)
             (let ((page (and ok (decknix-review-threads-parse-page
                                  (decknix-pr-review-view--parse text)))))
               (cond
                ((not page)
                 (funcall callback nil (decknix-pr-review-view--first-line text)))
                ((and (nth 1 page) (nth 2 page))
                 (decknix-pr-review-view-fetch-threads
                  owner repo number callback (nth 2 page) (append acc (nth 0 page))))
                (t (funcall callback (append acc (nth 0 page)))))))))

(defun decknix-pr-review-view--update (buf generation &rest props)
  "Merge PROPS into BUF's data and repaint, unless a later refresh superseded it."
  (when (buffer-live-p buf)
    (with-current-buffer buf
      (when (eql generation decknix-pr-review-view--generation)
        (while props
          (setq decknix-pr-review-view--data
                (plist-put decknix-pr-review-view--data (pop props) (pop props))))
        (decknix-pr-review-view--paint)))))

(defun decknix-pr-review-view--paint ()
  "Repaint this buffer from its data, keeping point's line."
  (let ((inhibit-read-only t)
        (line (line-number-at-pos)))
    (erase-buffer)
    (insert (decknix-pr-review-view-render decknix-pr-review-view--data))
    (when (fboundp 'deckmacs-flake-inputs-insert-workbench-footer)
      (deckmacs-flake-inputs-insert-workbench-footer))
    (goto-char (point-min))
    (forward-line (1- line))))

(defun decknix-pr-review-view-refresh ()
  "Fetch everything again, in the background."
  (interactive)
  (pcase-let* ((`(,owner ,repo ,number ,url) decknix-pr-review-view--pr)
               (buf (current-buffer))
               (generation (cl-incf decknix-pr-review-view--generation))
               (dir (decknix-pr-review-view-state-dir owner repo number))
               (plan-path (expand-file-name "plan.json" dir)))
    (setq decknix-pr-review-view--data
          (list :threads-loading t
                :plan (decknix-pr-review-view-read-plan dir)
                :plan-path plan-path))
    (decknix-pr-review-view--paint)
    (funcall decknix-pr-review-view-gh-function
             (list "pr" "view" (or url (format "https://github.com/%s/%s/pull/%s" owner repo number))
                   "--json" decknix-pr-review-view-pr-fields)
             (lambda (ok text)
               (let ((pr (and ok (decknix-pr-review-view--parse text))))
                 (if pr
                     (let ((stale (decknix-pr-review-view-stale-info owner repo number pr)))
                       (decknix-pr-review-view--update
                        buf generation
                        :pr pr
                        :stale stale
                        :plan (or (when (buffer-live-p buf)
                                    (with-current-buffer buf
                                      (plist-get decknix-pr-review-view--data :plan)))
                                  (decknix-pr-review-view-default-plan-for-pr pr))))
                   (decknix-pr-review-view--update
                    buf generation :pr-error (decknix-pr-review-view--first-line text))))))
    (decknix-pr-review-view-fetch-threads
     owner repo number
     (lambda (threads &optional error)
       (decknix-pr-review-view--update buf generation
                                       :threads-loading nil
                                       :threads threads
                                       :threads-error error)))))

;; ── the buffer ───────────────────────────────────────────────────────

(defun decknix-pr-review-view-worktree-dir (owner repo number)
  "Locate the local review worktree or primary checkout for OWNER/REPO#NUMBER."
  (let* ((roots (append (when (boundp 'decknix-agent-workspace-root)
                          (list (expand-file-name decknix-agent-workspace-root)))
                        (list (expand-file-name "~/Code"))))
         (candidates
          (cl-mapcan
           (lambda (root)
             (list (expand-file-name (format "%s-worktrees/pr-%s" repo number) root)
                   (expand-file-name (format "%s/%s-worktrees/pr-%s" owner repo number) root)
                   (expand-file-name repo root)
                   (expand-file-name (format "%s/%s" owner repo) root)))
           roots)))
    (seq-find #'file-directory-p candidates)))

(defun decknix-pr-review-view-file-line-at-point ()
  "Return `(PATH . LINE)' for the inline comment or review thread at point, or nil."
  (let ((inline (get-text-property (line-beginning-position) 'decknix-pr-review-inline))
        (thread (get-text-property (point) 'decknix-pr-review-thread)))
    (cond
     (inline
      (let ((path (alist-get 'path inline))
            (line (alist-get 'line inline)))
        (when (and (stringp path) (not (string-empty-p path)))
          (cons path (if (numberp line) line (string-to-number (format "%s" (or line 1))))))))
     (thread
      (let ((path (plist-get thread :path))
            (line (plist-get thread :line)))
        (when (and (stringp path) (not (string-empty-p path)))
          (cons path (if (numberp line) line 1))))))))

(defun decknix-pr-review-view-visit-file-at-point ()
  "Open the file and line for the inline comment or review thread at point in the review worktree."
  (interactive)
  (pcase-let ((`(,owner ,repo ,number ,_url) decknix-pr-review-view--pr))
    (if-let* ((fl (decknix-pr-review-view-file-line-at-point)))
        (let* ((wt (decknix-pr-review-view-worktree-dir owner repo number))
               (full (and wt (expand-file-name (car fl) wt))))
          (if (and full (file-readable-p full))
              (let ((buf (find-file-other-window full)))
                (with-current-buffer buf
                  (goto-char (point-min))
                  (forward-line (max 0 (1- (or (cdr fl) 1))))
                  (recenter)))
            (user-error "File %s not found locally (open diff with `D' instead)" (car fl))))
      (decknix-pr-review-view-open-thread))))

(defun decknix-pr-review-view-open-thread ()
  "Open the thread at point on GitHub, or visit the inline comment's file locally."
  (interactive)
  (pcase-let ((`(,owner ,repo ,number ,_url) decknix-pr-review-view--pr))
    (cond
     ((get-text-property (line-beginning-position) 'decknix-pr-review-inline)
      (decknix-pr-review-view-visit-file-at-point))
     ((get-text-property (point) 'decknix-pr-review-thread)
      (browse-url (decknix-pr-review-view-thread-url
                   owner repo number
                   (get-text-property (point) 'decknix-pr-review-thread))))
     (t (user-error "No inline comment or thread here")))))

(defun decknix-pr-review-view-browse ()
  "Open the PR on GitHub."
  (interactive)
  (pcase-let ((`(,owner ,repo ,number ,url) decknix-pr-review-view--pr))
    (browse-url (or url (format "https://github.com/%s/%s/pull/%s" owner repo number)))))

(defun decknix-pr-review-view--move-thread (direction)
  "Move point to the next thread in DIRECTION (1 or -1)."
  (let ((here (get-text-property (point) 'decknix-pr-review-thread))
        (pos (point)))
    (while (and (if (> direction 0) (< pos (point-max)) (> pos (point-min)))
                (let ((p (get-text-property pos 'decknix-pr-review-thread)))
                  (or (null p) (eq p here))))
      (setq pos (+ pos direction)))
    (when (get-text-property pos 'decknix-pr-review-thread)
      (goto-char pos)
      (beginning-of-line))))

(defun decknix-pr-review-view-next-thread ()
  "Move to the next thread."
  (interactive)
  (decknix-pr-review-view--move-thread 1))

(defun decknix-pr-review-view-prev-thread ()
  "Move to the previous thread."
  (interactive)
  (decknix-pr-review-view--move-thread -1))

(defun decknix-pr-review-view--ensure-plan ()
  "Return the buffer's mutable plan alist, initialising an empty one if needed."
  (or (plist-get decknix-pr-review-view--data :plan)
      (pcase-let ((`(,owner ,repo ,number ,url) decknix-pr-review-view--pr))
        (list (cons 'pr_url (or url (format "https://github.com/%s/%s/pull/%s" owner repo number)))
              (cons 'verdict "APPROVE")
              (cons 'body "LGTM.")
              (cons 'inline_comments nil)
              (cons 'bot_reactions nil)))))

(defun decknix-pr-review-view--save-and-paint (plan)
  "Persist PLAN to `:plan-path' and repaint the buffer."
  (let ((path (plist-get decknix-pr-review-view--data :plan-path)))
    (setq decknix-pr-review-view--data
          (plist-put decknix-pr-review-view--data :plan plan))
    (when path (decknix-pr-review-view-write-plan path plan))
    (decknix-pr-review-view--paint)))

(defconst decknix-pr-review-view-verdicts '("APPROVE" "COMMENT" "REQUEST_CHANGES")
  "Verdict cycle order.")

(defun decknix-pr-review-view-cycle-verdict ()
  "Cycle the plan's verdict (`APPROVE' -> `COMMENT' -> `REQUEST_CHANGES') and save."
  (interactive)
  (let* ((plan (copy-sequence (decknix-pr-review-view--ensure-plan)))
         (cur (or (alist-get 'verdict plan) "APPROVE"))
         (pos (seq-position decknix-pr-review-view-verdicts cur))
         (next (nth (mod (1+ (or pos -1)) (length decknix-pr-review-view-verdicts))
                    decknix-pr-review-view-verdicts)))
    (setf (alist-get 'verdict plan) next)
    (setq plan (decknix-pr-review-view--sync-approve-body plan))
    (decknix-pr-review-view--save-and-paint plan)
    (message "Verdict: %s" next)))

(defun decknix-pr-review-view-edit-at-point ()
  "Edit the inline comment at point, or the review body when not on an inline comment."
  (interactive)
  (let* ((plan (copy-sequence (decknix-pr-review-view--ensure-plan)))
         (idx (get-text-property (line-beginning-position) 'decknix-pr-review-inline-idx)))
    (if (numberp idx)
        (let* ((inline (copy-sequence (alist-get 'inline_comments plan)))
               (entry (copy-sequence (nth idx inline)))
               (path (alist-get 'path entry))
               (line (alist-get 'line entry))
               (old (or (alist-get 'body entry) ""))
               (new (read-string (format "Edit comment (%s:%s): " path line) old)))
          (setf (alist-get 'body entry) (string-trim new))
          (setf (nth idx inline) entry)
          (setf (alist-get 'inline_comments plan) inline)
          (decknix-pr-review-view--save-and-paint plan)
          (message "Updated inline comment on %s:%s" path line))
      (let* ((old (or (alist-get 'body plan) ""))
             (new (read-string "Edit review body: " old)))
        (setf (alist-get 'body plan) (string-trim new))
        (decknix-pr-review-view--save-and-paint plan)
        (message "Updated review body")))))

(defun decknix-pr-review-view-add-inline-comment (path line body)
  "Add a new inline comment on PATH at LINE with BODY to the plan and save."
  (interactive
   (list (read-string "File path (relative to repo root): ")
         (read-number "Line number: " 1)
         (read-string "Comment (prefix with nit: / fix: / question: / discussion:): " "nit: ")))
  (let* ((plan (copy-sequence (decknix-pr-review-view--ensure-plan)))
         (inline (append (alist-get 'inline_comments plan)
                         (list (list (cons 'path (string-trim path))
                                     (cons 'line line)
                                     (cons 'body (string-trim body)))))))
    (setf (alist-get 'inline_comments plan) inline)
    (setq plan (decknix-pr-review-view--sync-approve-body plan))
    (decknix-pr-review-view--save-and-paint plan)
    (message "Added inline comment on %s:%s" path line)))

(defun decknix-pr-review-view-delete-inline-comment ()
  "Remove the inline comment at point from the review plan and save."
  (interactive)
  (let ((idx (get-text-property (line-beginning-position) 'decknix-pr-review-inline-idx)))
    (unless (numberp idx)
      (user-error "Move point to an inline comment line first"))
    (let* ((plan (copy-sequence (decknix-pr-review-view--ensure-plan)))
           (inline (alist-get 'inline_comments plan))
           (removed (nth idx inline))
           (kept (append (seq-take inline idx) (seq-drop inline (1+ idx)))))
      (setf (alist-get 'inline_comments plan) kept)
      (setq plan (decknix-pr-review-view--sync-approve-body plan))
      (decknix-pr-review-view--save-and-paint plan)
      (message "Dropped inline comment on %s:%s"
               (alist-get 'path removed) (alist-get 'line removed)))))

(defvar decknix-agent-workspace-root)

(defcustom decknix-pr-review-view-execute-command nil
  "Optional path to `pr-review-execute' used by `C-c C-c' (`decknix-pr-review-view-submit').
When nil, resolves `pr-review-execute' on `PATH' or under
`decknix-agent-workspace-root' (`.nc-tools/bin/pr-review-execute')."
  :type '(choice (const :tag "Auto-detect" nil) file)
  :group 'decknix-pr-review-view)

(defun decknix-pr-review-view--resolve-execute-command (&optional workspace-root)
  "Return an executable path to `pr-review-execute', or nil."
  (let* ((ws (or workspace-root
                 (and (boundp 'decknix-agent-workspace-root)
                      (symbol-value 'decknix-agent-workspace-root))))
         (candidates
          (delq nil
                (list (and (stringp decknix-pr-review-view-execute-command)
                           (expand-file-name decknix-pr-review-view-execute-command))
                      (executable-find "pr-review-execute")
                      (and (stringp ws)
                           (expand-file-name ".nc-tools/bin/pr-review-execute" ws))))))
    (seq-find #'file-executable-p candidates)))

(defun decknix-pr-review-view--gh-review-payload (plan)
  "Build a GitHub Pull Request Review REST API payload alist from PLAN.  Pure.
Includes `comments' when `inline_comments' is non-empty so the `gh api'
fallback never drops inline comments."
  (let* ((verdict (or (alist-get 'verdict plan) "APPROVE"))
         (body (or (alist-get 'body plan) "LGTM."))
         (inline (alist-get 'inline_comments plan))
         (comments
          (vconcat
           (mapcar (lambda (c)
                     (let ((line-val (alist-get 'line c)))
                       (list (cons 'path (or (alist-get 'path c) ""))
                             (cons 'line (if (numberp line-val)
                                             line-val
                                           (string-to-number (format "%s" (or line-val 1)))))
                             (cons 'side (or (alist-get 'side c) "RIGHT"))
                             (cons 'body (or (alist-get 'body c) "")))))
                   (if (vectorp inline) (append inline nil) inline)))))
    (append (list (cons 'event verdict)
                  (cons 'body body))
            (when (> (length comments) 0)
              (list (cons 'comments comments))))))

(defun decknix-pr-review-view--session-buffers-for (owner repo number)
  "Return all live `agent-shell-mode' buffers reviewing OWNER/REPO#NUMBER."
  (let* ((num (if (numberp number) number (string-to-number (format "%s" number))))
         (pr-key (format "%s#%s" repo num))
         (full-key (format "%s/%s#%s" owner repo num))
         (slug-pat (format "\\bpr-%s-%s\\b\\|#%s/%s\\b\\|\\b%s#%s\\b"
                           (regexp-quote repo) num
                           num (regexp-quote repo)
                           (regexp-quote repo) num))
         (out nil))
    (dolist (b (buffer-list))
      (when (and (buffer-live-p b)
                 (with-current-buffer b (derived-mode-p 'agent-shell-mode)))
        (with-current-buffer b
          (let* ((ck (bound-and-true-p decknix--agent-conv-key))
                 (prs (and ck (fboundp 'decknix--agent-review-prs-for-conv-key)
                           (ignore-errors (decknix--agent-review-prs-for-conv-key ck))))
                 (tags (and (fboundp 'decknix--agent-tags-for-buffer)
                            (ignore-errors (decknix--agent-tags-for-buffer b)))))
            (when (or (seq-some (lambda (k)
                                  (or (string-equal-ignore-case k pr-key)
                                      (string-equal-ignore-case k full-key)))
                                prs)
                      (let ((case-fold-search t))
                        (string-match-p slug-pat (buffer-name b)))
                      (and (member (format "#%s" num) tags)
                           (member repo tags)))
              (push b out))))))
    (nreverse out)))

(defun decknix-pr-review-view--mark-submitted (owner repo number verdict &optional inline-count)
  "Update in-memory review feed, stand down the review session, and refresh Review Board and Sidebar after submitting VERDICT on OWNER/REPO#NUMBER.
Only arms auto-close when VERDICT is \"APPROVE\" with zero inline comments
\(so `COMMENT', `REQUEST_CHANGES', and reviews with open inline questions
stay open until replies arrive)."
  (let ((gh-state (pcase verdict
                    ("APPROVE" "APPROVED")
                    ("REQUEST_CHANGES" "CHANGES_REQUESTED")
                    (_ "COMMENTED")))
        (full-repo (format "%s/%s" owner repo))
        (num (if (numberp number) number (string-to-number (format "%s" number))))
        (conclusive-clean (and (equal verdict "APPROVE")
                               (zerop (or inline-count 0)))))
    ;; 1. Update in-memory `decknix--hub-reviews' and record in
    ;;    `decknix-pr-review-view--submitted-prs' so the Review Board moves the
    ;;    row to `Posted' immediately without misclassifying it as `Re-review'.
    (let ((pr-key (downcase (format "%s#%s" repo num)))
          (head-sha nil))
      (when (and (boundp 'decknix--hub-reviews) (listp decknix--hub-reviews))
        (let ((items (alist-get 'items decknix--hub-reviews)))
          (dolist (item items)
            (when (and (equal (alist-get 'number item) num)
                       (string-equal-ignore-case (or (alist-get 'repo item) "") full-repo))
              (setq head-sha (alist-get 'head_sha item))
              (setf (alist-get 'my_review item) gh-state)
              (when head-sha
                (setf (alist-get 'my_review_sha item) head-sha))
              (when (equal gh-state "APPROVED")
                (setf (alist-get 'review_decision item) "APPROVED"))
              (setf (alist-get 'since_review item) nil)
              (setf (alist-get 'feedback_review item) nil)
              (setf (alist-get 'review_stale item) nil)
              (setf (alist-get 'pushed_since_my_review item) nil)
              (setf (alist-get 're_requested item) nil)
              (setf (alist-get 'needs_reply item) nil)
              (setf (alist-get 'i_replied_last item) t)))))
      (puthash pr-key (cons (or head-sha t) (float-time))
               decknix-pr-review-view--submitted-prs)
      (when (and head-sha (fboundp 'decknix-review-board-rereview-mark-seen))
        (ignore-errors (decknix-review-board-rereview-mark-seen pr-key head-sha))))
    ;; 2. Stand down any live review session buffer covering this PR:
    ;;    - mark `decknix-pr-review-view--submitted'
    ;;    - clear `decknix--agent-turn-closing-text' and `decknix--agent-turn-ask-memo'
    ;;      so `decknix-agent-buffer-status' stops reporting `"asking"'
    ;;    - send a stand-down message to the agent so it exits its confirmation gate
    ;;    - arm auto-close so the session cleans up once settled.
    (let ((stand-down-msg
           (format "Review actioned and submitted directly from Emacs (%s on %s/%s#%s). Do not post anything further to GitHub or Slack; stand down and conclude."
                   verdict owner repo num)))
      (dolist (b (decknix-pr-review-view--session-buffers-for owner repo num))
        (with-current-buffer b
          (setq-local decknix-pr-review-view--submitted verdict)
          (when (boundp 'decknix--agent-turn-closing-text)
            (setq-local decknix--agent-turn-closing-text nil))
          (when (boundp 'decknix--agent-turn-ask-memo)
            (setq-local decknix--agent-turn-ask-memo nil))
          (when (fboundp 'decknix-attention-clear)
            (ignore-errors (decknix-attention-clear b)))
          (when (and conclusive-clean (fboundp 'decknix-agent-arm-auto-close))
            (ignore-errors (decknix-agent-arm-auto-close)))
          (cond
           ((fboundp 'decknix--compose-submit-after-wait)
            (ignore-errors (decknix--compose-submit-after-wait b stand-down-msg)))
           ((and (boundp 'decknix-agent-turn-reply-send-function)
                 (functionp decknix-agent-turn-reply-send-function))
            (ignore-errors (funcall decknix-agent-turn-reply-send-function b stand-down-msg)))))))
    ;; 3. Refresh Review Board and Sidebar immediately.
    (when (fboundp 'decknix-review-board-refresh)
      (ignore-errors (decknix-review-board-refresh)))
    (when (fboundp 'decknix--hub-paint-sidebar)
      (ignore-errors (decknix--hub-paint-sidebar t)))))

(defun decknix-pr-review-view-submit ()
  "Confirm and submit the current review plan (verdict + inline comments + bot reactions)."
  (interactive)
  (pcase-let* ((`(,owner ,repo ,number ,_url) decknix-pr-review-view--pr)
               (plan (decknix-pr-review-view--ensure-plan))
               (verdict (or (alist-get 'verdict plan) "APPROVE"))
               (inline (alist-get 'inline_comments plan))
               (reactions (alist-get 'bot_reactions plan))
               (dir (decknix-pr-review-view-state-dir owner repo number))
               (ctx-file (expand-file-name "ctx.json" dir))
               (plan-file (or (plist-get decknix-pr-review-view--data :plan-path)
                              (expand-file-name "plan.json" dir)))
               (buf (current-buffer)))
    (decknix-pr-review-view-write-plan plan-file plan)
    (when (yes-or-no-p
           (format "Submit %s (%d inline comment%s, %d bot reaction%s) for %s/%s#%s? "
                   verdict
                   (length inline) (if (= (length inline) 1) "" "s")
                   (length reactions) (if (= (length reactions) 1) "" "s")
                   owner repo number))
      (let ((exec-cmd (decknix-pr-review-view--resolve-execute-command)))
        (if (and exec-cmd (file-readable-p ctx-file))
            (let ((out (generate-new-buffer " *pr-review-submit*")))
              (message "Submitting review for %s/%s#%s via %s..."
                       owner repo number (file-name-nondirectory exec-cmd))
              (make-process
               :name "pr-review-submit" :buffer out
               :command (list exec-cmd
                              "--context" ctx-file
                              "--no-ai-attribution"
                              plan-file)
               :connection-type 'pipe :noquery t
               :sentinel (lambda (proc _ev)
                           (unless (process-live-p proc)
                             (let ((code (process-exit-status proc))
                                   (txt (with-current-buffer out (string-trim (buffer-string)))))
                               (kill-buffer out)
                               (if (eql code 0)
                                   (progn
                                     (decknix-pr-review-view--mark-submitted owner repo number verdict (length inline))
                                     (message "Submitted %s (%d inline) on %s/%s#%s"
                                              verdict (length inline) owner repo number)
                                     (when (buffer-live-p buf)
                                       (with-current-buffer buf (decknix-pr-review-view-refresh))))
                                 (message "Review submit failed (%d): %s" code txt)))))))
          (if (null inline)
              (let ((flag (pcase verdict
                            ("APPROVE" "--approve")
                            ("REQUEST_CHANGES" "--request-changes")
                            (_ "--comment")))
                    (body (or (alist-get 'body plan) "LGTM.")))
                (funcall decknix-pr-review-view-gh-function
                         (list "pr" "review" (format "%s" number)
                               "-R" (format "%s/%s" owner repo)
                               flag "-b" body)
                         (lambda (ok text)
                           (if ok
                               (progn
                                 (decknix-pr-review-view--mark-submitted owner repo number verdict 0)
                                 (message "Submitted %s on %s/%s#%s" verdict owner repo number)
                                 (when (buffer-live-p buf)
                                   (with-current-buffer buf (decknix-pr-review-view-refresh))))
                             (message "gh pr review failed: %s" (string-trim text))))))
            ;; Never drop inline comments: submit atomically through GitHub Reviews REST API.
            (let* ((payload-file (make-temp-file "pr-review-payload-" nil ".json"))
                   (payload-json (json-serialize
                                  (decknix-pr-review-view--gh-review-payload plan)
                                  :null-object nil :false-object :false)))
              (with-temp-file payload-file
                (insert payload-json "\n"))
              (message "Submitting %s with %d inline comment(s) on %s/%s#%s via gh api..."
                       verdict (length inline) owner repo number)
              (funcall decknix-pr-review-view-gh-function
                       (list "api"
                             (format "repos/%s/%s/pulls/%s/reviews" owner repo number)
                             "--method" "POST"
                             "--input" payload-file)
                       (lambda (ok text)
                         (ignore-errors (delete-file payload-file))
                         (if ok
                             (progn
                               (decknix-pr-review-view--mark-submitted
                                owner repo number verdict (length inline))
                               (message "Submitted %s (%d inline) on %s/%s#%s"
                                        verdict (length inline) owner repo number)
                               (when (buffer-live-p buf)
                                 (with-current-buffer buf (decknix-pr-review-view-refresh))))
                           (message "gh api review submit failed (inline comments NOT dropped): %s"
                                    (string-trim text))))))))))))

(defun decknix-pr-review-view--html-escape (s)
  "HTML-escape string S.  Pure."
  (replace-regexp-in-string
   "\"" "&quot;"
   (replace-regexp-in-string
    ">" "&gt;"
    (replace-regexp-in-string
     "<" "&lt;"
     (replace-regexp-in-string "&" "&amp;" (or s ""))))))

(defun decknix-pr-review-view--markdown-to-html (md)
  "Convert Markdown MD (including fenced `mermaid' blocks) to HTML."
  (let ((lines (split-string (or md "") "\n"))
        (esc #'decknix-pr-review-view--html-escape)
        (in-fence nil)
        (fence-lang nil)
        (fence-lines nil)
        (out nil))
    (dolist (line lines)
      (if in-fence
          (if (string-match-p "^[ \t]*```[ \t]*$" line)
              (let ((code (string-join (nreverse fence-lines) "\n")))
                (if (equal (downcase (or fence-lang "")) "mermaid")
                    (let ((svg-file (decknix-pr-review-view--mermaid-svg code)))
                      (if (and svg-file (file-readable-p svg-file))
                          (push (concat "<div class='diagram'>"
                                        (with-temp-buffer
                                          (insert-file-contents svg-file)
                                          (buffer-string))
                                        "</div>")
                                out)
                        (push (concat "<pre class='mermaid'>" (funcall esc code) "</pre>") out)))
                  (push (concat "<pre><code>" (funcall esc code) "</code></pre>") out))
                (setq in-fence nil fence-lang nil fence-lines nil))
            (push line fence-lines))
        (cond
         ((string-match "^[ \t]*```[ \t]*\\([a-zA-Z0-9_-]*\\)[ \t]*$" line)
          (setq in-fence t
                fence-lang (match-string 1 line)
                fence-lines nil))
         ((string-match "^###+[ \t]+\\(.+\\)$" line)
          (push (concat "<h4>" (funcall esc (match-string 1 line)) "</h4>") out))
         ((string-match "^##[ \t]+\\(.+\\)$" line)
          (push (concat "<h3>" (funcall esc (match-string 1 line)) "</h3>") out))
         ((string-match "^#[ \t]+\\(.+\\)$" line)
          (push (concat "<h2>" (funcall esc (match-string 1 line)) "</h2>") out))
         ((string-match "^[ \t]*[-*][ \t]+\\(.+\\)$" line)
          (push (concat "<div class='li'>• " (funcall esc (match-string 1 line)) "</div>") out))
         ((string-match "^[ \t]*\\([0-9]+\\.\\)[ \t]+\\(.+\\)$" line)
          (push (concat "<div class='li'><strong>"
                        (funcall esc (match-string 1 line))
                        "</strong> "
                        (funcall esc (match-string 2 line))
                        "</div>")
                out))
         ((string-match-p "^[ \t]*</?details\\|^[ \t]*</?summary" line)
          (push line out))
         ((string-empty-p (string-trim line))
          (push "<div class='spacer'></div>" out))
         (t
          (push (concat "<p>" (funcall esc line) "</p>") out)))))
    (string-join (nreverse out) "\n")))

(defun decknix-pr-review-view-canvas-html (pr plan threads)
  "Generate a self-contained HTML workbench (Guided / Before-After / Threads / Plan / Mermaid) for PR."
  (let* ((esc #'decknix-pr-review-view--html-escape)
         (title (funcall esc (or (alist-get 'title pr) "PR Review")))
         (raw-body (or (alist-get 'body pr) ""))
         (body-html (decknix-pr-review-view--markdown-to-html raw-body))
         (verdict (funcall esc (or (alist-get 'verdict plan) "PENDING")))
         (rbody (funcall esc (or (alist-get 'body plan) "")))
         (wt (alist-get 'walkthrough plan))
         (bw (funcall esc (or (alist-get 'before_what wt) "Existing behaviour before this PR.")))
         (aw (funcall esc (or (alist-get 'after_what wt) (or (alist-get 'title pr) "Updated behaviour in this PR."))))
         (by (funcall esc (or (alist-get 'before_why wt) "Why the previous state needed changing.")))
         (ay (funcall esc (or (alist-get 'after_why wt) "How the new state resolves it safely.")))
         (inline (alist-get 'inline_comments plan)))
    (concat
     "<!doctype html><html><head><meta charset='utf-8'><title>" title "</title>"
     "<style>"
     "body{font-family:-apple-system,BlinkMacSystemFont,sans-serif;margin:0;background:#f8fafc;color:#1e293b;line-height:1.5;}"
     "header{background:#fff;border-bottom:1px solid #e2e8f0;padding:14px 24px;display:flex;justify-content:space-between;align-items:center;position:sticky;top:0;z-index:10;}"
     ".badge{background:#dbeafe;color:#1d4ed8;padding:4px 10px;border-radius:999px;font-weight:600;font-size:13px;}"
     "main{max-width:1200px;margin:24px auto;padding:0 24px;display:grid;grid-template-columns:1fr 1fr;gap:18px;}"
     ".full{grid-column:1 / -1;}"
     ".card{background:#fff;border:1px solid #e2e8f0;border-radius:10px;padding:18px;box-shadow:0 1px 2px rgba(0,0,0,.03);}"
     ".before{background:#fef2f2;border-color:#fecaca;}.after{background:#f0fdf4;border-color:#bbf7d0;}"
     "h2{margin:0 0 10px;font-size:13px;text-transform:uppercase;letter-spacing:.05em;color:#64748b;}"
     "h3{margin:14px 0 6px;font-size:15px;color:#0f172a;}"
     "h4{margin:10px 0 4px;font-size:14px;color:#334155;}"
     "p{margin:4px 0;font-size:14px;}"
     ".li{margin:3px 0 3px 12px;font-size:14px;}"
     ".spacer{height:6px;}"
     ".diagram{margin:14px 0;padding:12px;background:#fff;border:1px solid #e2e8f0;border-radius:8px;overflow-x:auto;text-align:center;}"
     "pre{white-space:pre-wrap;font-family:ui-monospace,SFMono-Regular,monospace;font-size:13px;margin:0;}"
     ".comment{border-left:3px solid #3b82f6;padding:8px 12px;margin:8px 0;background:#f1f5f9;border-radius:4px;}"
     "</style>"
     "<script type='module'>import mermaid from 'https://cdn.jsdelivr.net/npm/mermaid@11/dist/mermaid.esm.min.mjs';mermaid.initialize({startOnLoad:true});</script>"
     "</head><body>"
     "<header><div><strong>" title "</strong></div><div class='badge'>Verdict: " verdict "</div></header>"
     "<main>"
     "<div class='card before'><h2>Before (What)</h2><pre>" bw "</pre></div>"
     "<div class='card after'><h2>After (What)</h2><pre>" aw "</pre></div>"
     "<div class='card before'><h2>Before (Why)</h2><pre>" by "</pre></div>"
     "<div class='card after'><h2>After (Why)</h2><pre>" ay "</pre></div>"
     "<div class='card full'><h2>Proposed Review Plan (" (number-to-string (length inline)) " inline comments)</h2>"
     "<pre>" rbody "</pre>"
     (mapconcat (lambda (c)
                  (format "<div class='comment'><strong>%s:%s</strong><br>%s</div>"
                          (funcall esc (format "%s" (or (alist-get 'path c) "?")))
                          (funcall esc (format "%s" (or (alist-get 'line c) "?")))
                          (funcall esc (or (alist-get 'body c) ""))))
                inline "")
     "</div>"
     "<div class='card full'><h2>PR Description</h2>" body-html "</div>"
     "<div class='card full'><h2>Review Threads (" (number-to-string (length threads)) ")</h2>"
     (mapconcat (lambda (th)
                  (format "<div class='comment'><strong>%s:L%s (%s)</strong><br>%s</div>"
                          (funcall esc (or (plist-get th :path) "PR"))
                          (funcall esc (format "%s" (or (plist-get th :line) "?")))
                          (decknix-pr-review-view--thread-flag th)
                          (mapconcat (lambda (c)
                                       (format "<em>%s:</em> %s"
                                               (funcall esc (or (plist-get c :author) "?"))
                                               (funcall esc (or (plist-get c :body) ""))))
                                     (plist-get th :comments) "<br>")))
                threads "")
     "</div></main></body></html>\n")))

(defun decknix-pr-review-view-open-canvas ()
  "Write `<state-dir>/canvas.html' for this PR and open it in xwidget-webkit or browser."
  (interactive)
  (pcase-let* ((`(,owner ,repo ,number ,_url) decknix-pr-review-view--pr)
               (dir (decknix-pr-review-view-state-dir owner repo number))
               (out (expand-file-name "canvas.html" dir))
               (html (decknix-pr-review-view-canvas-html
                      (plist-get decknix-pr-review-view--data :pr)
                      (plist-get decknix-pr-review-view--data :plan)
                      (plist-get decknix-pr-review-view--data :threads))))
    (make-directory dir t)
    (with-temp-file out (insert html))
    (let ((url (concat "file://" out)))
      (if (and (display-graphic-p) (fboundp 'xwidget-webkit-browse-url))
          (xwidget-webkit-browse-url url)
        (browse-url url)))))

(defun decknix-pr-review-view-cancel ()
  "Cancel the staged review in this buffer and close the window."
  (interactive)
  (pcase-let ((`(,owner ,repo ,number ,_url) decknix-pr-review-view--pr)
              (plan-file (plist-get decknix-pr-review-view--data :plan-path)))
    (when (yes-or-no-p (format "Cancel review for %s/%s#%s and close view? " owner repo number))
      (when (and plan-file (file-exists-p plan-file)
                 (yes-or-no-p (format "Also discard staged %s? " plan-file)))
        (ignore-errors (delete-file plan-file)))
      (quit-window t)
      (message "Cancelled review view for %s/%s#%s" owner repo number))))

(defvar-local decknix-pr-review-diff--view-buffer nil
  "Associated `*PR Review: repo#N*' buffer for a `*PR Diff: repo#N*' buffer.")

(defun decknix-pr-review-diff-location-at-point ()
  "Return `(REL-PATH . LINE)' for point inside a unified diff buffer.  Pure on buffer text."
  (save-excursion
    (let ((target-bol (line-beginning-position))
          (file nil)
          (hunk-start nil)
          (hunk-line nil))
      (save-excursion
        (end-of-line)
        (when (re-search-backward "^[+][+][+] \\(?:b/\\)?\\(.+\\)$" nil t)
          (setq file (string-trim (match-string-no-properties 1)))))
      (save-excursion
        (end-of-line)
        (when (re-search-backward "^@@ -[0-9]+\\(?:,[0-9]+\\)? [+]\\([0-9]+\\)\\(?:,[0-9]+\\)? @@" nil t)
          (setq hunk-line (string-to-number (match-string-no-properties 1)))
          (forward-line 1)
          (setq hunk-start (line-beginning-position))))
      (when (and file hunk-start hunk-line (>= target-bol hunk-start))
        (goto-char hunk-start)
        (let ((cur-line hunk-line))
          (while (and (< (line-beginning-position) target-bol)
                      (not (eobp)))
            (let ((ch (char-after (line-beginning-position))))
              (unless (memq ch '(?- ?\\))
                (setq cur-line (1+ cur-line))))
            (forward-line 1))
          (cons file cur-line))))))

(defun decknix-pr-review-diff--comment-box (threads draft-items)
  "Format inline THREADS and DRAFT-ITEMS for display under a diff line."
  (let ((lines nil))
    (dolist (th threads)
      (let* ((resolved (plist-get th :resolved))
             (comments (plist-get th :comments))
             (first-c (car comments))
             (author (or (plist-get first-c :author) "?"))
             (body (string-trim (or (plist-get first-c :body) "")))
             (first-line (car (split-string body "\n")))
             (extra (1- (length comments))))
        (push (propertize
               (format "            │ 💬 @%s%s: %s%s\n"
                       author
                       (if resolved " [resolved]" "")
                       (truncate-string-to-width first-line 90 nil nil "…")
                       (if (> extra 0) (format " (+%d)" extra) ""))
               'face (if resolved 'font-lock-comment-face '(:inherit font-lock-doc-face)))
              lines)))
    (dolist (pair draft-items)
      (let* ((idx (car pair))
             (entry (cdr pair))
             (body (string-trim (or (alist-get 'body entry) ""))))
        (push (propertize
               (format "            │ ✎ DRAFT [#%d]: %s   [e edit · d del]\n"
                       (1+ idx)
                       (truncate-string-to-width (replace-regexp-in-string "\n+" " " body) 86 nil nil "…"))
               'face '(:inherit warning :weight bold))
              lines)))
    (when lines
      (apply #'concat (nreverse lines)))))

(defun decknix-pr-review-diff-decorate (&optional threads plan)
  "Overlay left-column old/new line numbers and inline comments onto the current `*PR Diff*' buffer.
Preserves `diff-mode' text verbatim so hunk/file navigation continues working."
  (let* ((vbuf decknix-pr-review-diff--view-buffer)
         (vdata (and (buffer-live-p vbuf)
                     (buffer-local-value 'decknix-pr-review-view--data vbuf)))
         (threads (or threads (plist-get vdata :threads)))
         (plan (or plan (plist-get vdata :plan)))
         (inline (alist-get 'inline_comments plan))
         (th-by-loc (make-hash-table :test 'equal))
         (draft-by-loc (make-hash-table :test 'equal))
         (idx 0))
    (dolist (th threads)
      (let ((p (plist-get th :path))
            (l (plist-get th :line)))
        (when (and (stringp p) (integerp l))
          (let ((k (cons p l)))
            (puthash k (append (gethash k th-by-loc) (list th)) th-by-loc)))))
    (dolist (c inline)
      (let ((p (alist-get 'path c))
            (l (alist-get 'line c)))
        (when (and (stringp p) (integerp l))
          (let ((k (cons p l)))
            (puthash k (append (gethash k draft-by-loc) (list (cons idx c))) draft-by-loc))))
      (setq idx (1+ idx)))
    (remove-overlays (point-min) (point-max) 'decknix-pr-diff-overlay t)
    (save-excursion
      (goto-char (point-min))
      (let ((cur-file nil)
            (old-ln nil)
            (new-ln nil))
        (while (not (eobp))
          (let* ((bol (line-beginning-position))
                 (eol (line-end-position))
                 (line (buffer-substring-no-properties bol eol)))
            (cond
             ((string-match "^[+][+][+] \\(?:b/\\)?\\(.+\\)$" line)
              (setq cur-file (string-trim (match-string 1 line))
                    old-ln nil
                    new-ln nil))
             ((string-match "^--- " line)
              (setq old-ln nil new-ln nil))
             ((string-match "^@@ -\\([0-9]+\\)\\(?:,[0-9]+\\)? [+]\\([0-9]+\\)\\(?:,[0-9]+\\)? @@" line)
              (setq old-ln (string-to-number (match-string 1 line))
                    new-ln (string-to-number (match-string 2 line))))
             ((and cur-file old-ln new-ln)
              (let ((ch (and (> (length line) 0) (aref line 0))))
                (cond
                 ((eq ch ?-)
                  (let ((ov (make-overlay bol bol)))
                    (overlay-put ov 'decknix-pr-diff-overlay t)
                    (overlay-put ov 'before-string
                                 (propertize (format "%4d    · │ " old-ln)
                                             'face 'font-lock-comment-face)))
                  (setq old-ln (1+ old-ln)))
                 ((memq ch '(?+ ?\s))
                  (let* ((gutter (if (eq ch ?+)
                                     (format "   · %4d │ " new-ln)
                                   (format "%4d %4d │ " old-ln new-ln)))
                         (ov (make-overlay bol bol))
                         (loc (cons cur-file new-ln))
                         (box (decknix-pr-review-diff--comment-box
                               (gethash loc th-by-loc)
                               (gethash loc draft-by-loc))))
                    (overlay-put ov 'decknix-pr-diff-overlay t)
                    (overlay-put ov 'before-string
                                 (propertize gutter 'face 'font-lock-comment-face))
                    (when box
                      (let ((aov (make-overlay eol (min (1+ eol) (point-max)))))
                        (overlay-put aov 'decknix-pr-diff-overlay t)
                        (overlay-put aov 'after-string box))))
                  (when (eq ch ?\s) (setq old-ln (1+ old-ln)))
                  (setq new-ln (1+ new-ln)))
                 ((eq ch ?\\)
                  (let ((ov (make-overlay bol bol)))
                    (overlay-put ov 'decknix-pr-diff-overlay t)
                    (overlay-put ov 'before-string
                                 (propertize "   ·    · │ " 'face 'font-lock-comment-face))))
                 (t
                  (setq old-ln nil new-ln nil)))))))
          (forward-line 1))))))

(defun decknix-pr-review-diff-refresh ()
  "Re-render line numbers and inline comment overlays in `*PR Diff*'."
  (interactive)
  (decknix-pr-review-diff-decorate)
  (message "Refreshed diff line numbers and inline comments"))

(defun decknix-pr-review-diff-add-comment-at-point (&optional body)
  "Add an inline review comment at the file and line under point in `*PR Diff*'."
  (interactive)
  (let* ((loc (decknix-pr-review-diff-location-at-point))
         (vbuf decknix-pr-review-diff--view-buffer)
         (dbuf (current-buffer)))
    (unless loc
      (user-error "Move point inside a diff hunk first"))
    (unless (and vbuf (buffer-live-p vbuf))
      (user-error "Associated *PR Review* buffer is no longer live"))
    (let ((comment (or body
                       (read-string (format "Inline comment (%s:%d): " (car loc) (cdr loc))
                                    "nit: "))))
      (with-current-buffer vbuf
        (decknix-pr-review-view-add-inline-comment (car loc) (cdr loc) comment))
      (when (buffer-live-p dbuf)
        (with-current-buffer dbuf
          (decknix-pr-review-diff-decorate))))))

(defun decknix-pr-review-diff-edit-comment-at-point (&optional new-body)
  "Edit the staged draft inline comment at point's file:line in `*PR Diff*'."
  (interactive)
  (let* ((loc (decknix-pr-review-diff-location-at-point))
         (vbuf decknix-pr-review-diff--view-buffer)
         (dbuf (current-buffer)))
    (unless loc
      (user-error "Move point inside a diff hunk first"))
    (unless (and vbuf (buffer-live-p vbuf))
      (user-error "Associated *PR Review* buffer is no longer live"))
    (let* ((plan (with-current-buffer vbuf
                   (copy-sequence (decknix-pr-review-view--ensure-plan))))
           (inline (copy-sequence (alist-get 'inline_comments plan)))
           (idx (cl-position-if
                 (lambda (c)
                   (and (equal (alist-get 'path c) (car loc))
                        (eql (alist-get 'line c) (cdr loc))))
                 inline)))
      (if (null idx)
          (decknix-pr-review-diff-add-comment-at-point new-body)
        (let* ((entry (copy-sequence (nth idx inline)))
               (old (or (alist-get 'body entry) ""))
               (updated (or new-body
                            (read-string (format "Edit inline comment (%s:%d): " (car loc) (cdr loc))
                                         old))))
          (setf (alist-get 'body entry) (string-trim updated))
          (setf (nth idx inline) entry)
          (setf (alist-get 'inline_comments plan) inline)
          (with-current-buffer vbuf
            (decknix-pr-review-view--save-and-paint plan))
          (when (buffer-live-p dbuf)
            (with-current-buffer dbuf
              (decknix-pr-review-diff-decorate)))
          (message "Updated inline comment on %s:%d" (car loc) (cdr loc)))))))

(defun decknix-pr-review-diff-delete-comment-at-point ()
  "Delete the staged draft inline comment at point's file:line in `*PR Diff*'."
  (interactive)
  (let* ((loc (decknix-pr-review-diff-location-at-point))
         (vbuf decknix-pr-review-diff--view-buffer)
         (dbuf (current-buffer)))
    (unless loc
      (user-error "Move point inside a diff hunk first"))
    (unless (and vbuf (buffer-live-p vbuf))
      (user-error "Associated *PR Review* buffer is no longer live"))
    (let* ((plan (with-current-buffer vbuf
                   (copy-sequence (decknix-pr-review-view--ensure-plan))))
           (inline (alist-get 'inline_comments plan))
           (idx (cl-position-if
                 (lambda (c)
                   (and (equal (alist-get 'path c) (car loc))
                        (eql (alist-get 'line c) (cdr loc))))
                 inline)))
      (unless (numberp idx)
        (user-error "No staged draft comment on %s:%d" (car loc) (cdr loc)))
      (let ((kept (append (seq-take inline idx) (seq-drop inline (1+ idx)))))
        (setf (alist-get 'inline_comments plan) kept)
        (setq plan (decknix-pr-review-view--sync-approve-body plan))
        (with-current-buffer vbuf
          (decknix-pr-review-view--save-and-paint plan))
        (when (buffer-live-p dbuf)
          (with-current-buffer dbuf
            (decknix-pr-review-diff-decorate)))
        (message "Dropped inline comment on %s:%d" (car loc) (cdr loc))))))

(defun decknix-pr-review-diff-visit-source ()
  "Jump from point in `*PR Diff*' to the corresponding file and line in the review worktree."
  (interactive)
  (let* ((loc (decknix-pr-review-diff-location-at-point))
         (vbuf decknix-pr-review-diff--view-buffer))
    (unless loc
      (user-error "Move point inside a diff hunk first"))
    (if (and vbuf (buffer-live-p vbuf))
        (pcase-let ((`(,owner ,repo ,number ,_url)
                     (buffer-local-value 'decknix-pr-review-view--pr vbuf)))
          (let* ((wt (decknix-pr-review-view-worktree-dir owner repo number))
                 (full (and wt (expand-file-name (car loc) wt))))
            (if (and full (file-readable-p full))
                (let ((buf (find-file-other-window full)))
                  (with-current-buffer buf
                    (goto-char (point-min))
                    (forward-line (max 0 (1- (cdr loc))))
                    (recenter)))
              (user-error "Local worktree file not found for %s:%d" (car loc) (cdr loc)))))
      (user-error "Associated *PR Review* buffer is no longer live"))))

(defun decknix-pr-review-diff-cycle-verdict ()
  "Cycle the PR review verdict from inside `*PR Diff*'."
  (interactive)
  (unless (and decknix-pr-review-diff--view-buffer
               (buffer-live-p decknix-pr-review-diff--view-buffer))
    (user-error "Associated *PR Review* buffer is no longer live"))
  (with-current-buffer decknix-pr-review-diff--view-buffer
    (decknix-pr-review-view-cycle-verdict)))

(defun decknix-pr-review-diff-submit ()
  "Submit the PR review plan from inside `*PR Diff*'."
  (interactive)
  (unless (and decknix-pr-review-diff--view-buffer
               (buffer-live-p decknix-pr-review-diff--view-buffer))
    (user-error "Associated *PR Review* buffer is no longer live"))
  (with-current-buffer decknix-pr-review-diff--view-buffer
    (decknix-pr-review-view-submit)))

(defvar decknix-pr-review-diff-minor-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "n") #'diff-hunk-next)
    (define-key map (kbd "p") #'diff-hunk-prev)
    (define-key map (kbd "N") #'diff-file-next)
    (define-key map (kbd "P") #'diff-file-prev)
    (define-key map (kbd "TAB") #'diff-hunk-next)
    (define-key map (kbd "<backtab>") #'diff-hunk-prev)
    (define-key map (kbd "c") #'decknix-pr-review-diff-add-comment-at-point)
    (define-key map (kbd "a") #'decknix-pr-review-diff-add-comment-at-point)
    (define-key map (kbd "e") #'decknix-pr-review-diff-edit-comment-at-point)
    (define-key map (kbd "d") #'decknix-pr-review-diff-delete-comment-at-point)
    (define-key map (kbd "g") #'decknix-pr-review-diff-refresh)
    (define-key map (kbd "v") #'decknix-pr-review-diff-cycle-verdict)
    (define-key map (kbd "RET") #'decknix-pr-review-diff-visit-source)
    (define-key map (kbd "C-c C-c") #'decknix-pr-review-diff-submit)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `decknix-pr-review-diff-minor-mode'.")

(define-minor-mode decknix-pr-review-diff-minor-mode
  "Minor mode for stepping through a PR diff and adding inline review comments."
  :lighter " PRDiff"
  :keymap decknix-pr-review-diff-minor-mode-map)

(defun decknix-pr-review-view-open-diff ()
  "Fetch and open the PR's unified diff in `*PR Diff: repo#N*' for code stepping and inline commenting."
  (interactive)
  (pcase-let* ((`(,owner ,repo ,number ,_url) decknix-pr-review-view--pr)
               (vbuf (current-buffer))
               (dbuf (get-buffer-create (format "*PR Diff: %s#%s*" repo number))))
    (with-current-buffer dbuf
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Loading diff for %s/%s#%s...\n" owner repo number)))
      (diff-mode)
      (setq buffer-read-only t
            decknix-pr-review-diff--view-buffer vbuf
            header-line-format
            " PR Diff   n/p hunk · N/P file · c/a add · e edit · d del comment · g refresh · RET source · v verdict · C-c C-c submit · q quit")
      (decknix-pr-review-diff-minor-mode 1))
    (pop-to-buffer dbuf)
    (funcall decknix-pr-review-view-gh-function
             (list "pr" "diff" (format "%s" number)
                   "-R" (format "%s/%s" owner repo))
             (lambda (ok text)
               (when (buffer-live-p dbuf)
                 (with-current-buffer dbuf
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert (if ok text (format "Failed to fetch diff:\n%s" text)))
                     (when ok (decknix-pr-review-diff-decorate))
                     (goto-char (point-min)))))))))

(defun decknix-pr-review-view-rereview (&optional dispatch-agent)
  "Inspect the incremental diff since your last review (for stale reviews).
With prefix argument DISPATCH-AGENT (`C-u R'), dispatch an agent re-review
session on this PR behind the normal confirmation gate."
  (interactive "P")
  (pcase-let* ((`(,owner ,repo ,number ,url) decknix-pr-review-view--pr)
               (pr (plist-get decknix-pr-review-view--data :pr))
               (stale (or (plist-get decknix-pr-review-view--data :stale)
                          (decknix-pr-review-view-stale-info owner repo number pr)))
               (old-sha (plist-get stale :my-sha))
               (new-sha (or (plist-get stale :head-sha)
                            (and pr (alist-get 'headRefOid pr))))
               (pr-url (or url (format "https://github.com/%s/%s/pull/%s" owner repo number))))
    (cond
     (dispatch-agent
      (if (fboundp 'decknix--nav-hub-start-review)
          (progn
            (decknix--nav-hub-start-review pr-url)
            (message "Dispatched agent re-review for %s/%s#%s" owner repo number))
        (user-error "Agent review launcher is not loaded")))
     ((and (stringp old-sha) (>= (length old-sha) 7)
           (stringp new-sha) (>= (length new-sha) 7)
           (not (decknix-pr-review-view--sha-prefix-equal-p old-sha new-sha)))
      (let* ((short-old (substring old-sha 0 7))
             (vbuf (current-buffer))
             (dbuf (get-buffer-create (format "*PR Diff (since %s): %s#%s*" short-old repo number))))
        (with-current-buffer dbuf
          (let ((inhibit-read-only t))
            (erase-buffer)
            (insert (format "Loading incremental diff %s...%s for %s/%s#%s...\n"
                            short-old (substring new-sha 0 7) owner repo number)))
          (diff-mode)
          (setq buffer-read-only t
                decknix-pr-review-diff--view-buffer vbuf
                header-line-format
                (format " PR Re-review Diff (since %s)   n/p hunk · c/a comment · v verdict · C-c C-c submit · q quit"
                        short-old))
          (decknix-pr-review-diff-minor-mode 1))
        (pop-to-buffer dbuf)
        (funcall decknix-pr-review-view-gh-function
                 (list "api"
                       "-H" "Accept: application/vnd.github.v3.diff"
                       (format "repos/%s/%s/compare/%s...%s" owner repo old-sha new-sha))
                 (lambda (ok text)
                   (when (buffer-live-p dbuf)
                     (with-current-buffer dbuf
                       (let ((inhibit-read-only t))
                         (erase-buffer)
                         (insert (if (and ok (not (string-empty-p (string-trim text))))
                                     text
                                   (format "No incremental diff returned (%s).\nPress `D' in *PR Review* for the full PR diff.\n%s"
                                           (if ok "empty compare" "gh api error") text)))
                         (goto-char (point-min)))))))))
     (t
      (message "No prior reviewed commit SHA found; opening full PR diff (use C-u R for agent re-review).")
      (decknix-pr-review-view-open-diff)))))

(defun decknix-pr-review-view--merge-bot-pr (owner repo number strategy pr buf)
  "Approve (if needed) and merge OWNER/REPO#NUMBER using STRATEGY (`--squash' or `--rebase')."
  (let* ((decision (or (and pr (alist-get 'reviewDecision pr)) ""))
         (merge-fn
          (lambda ()
            (message "Merging %s/%s#%s (%s --auto)..." owner repo number strategy)
            (funcall decknix-pr-review-view-gh-function
                     (list "pr" "merge" (format "%s" number)
                           "-R" (format "%s/%s" owner repo)
                           strategy "--auto")
                     (lambda (ok text)
                       (if ok
                           (progn
                             (message "Merged/queued auto-merge for %s/%s#%s" owner repo number)
                             (when (buffer-live-p buf)
                               (with-current-buffer buf (decknix-pr-review-view-refresh))))
                         (message "gh pr merge failed: %s" (string-trim text))))))))
    (if (equal decision "APPROVED")
        (funcall merge-fn)
      (message "Approving %s/%s#%s before merge..." owner repo number)
      (funcall decknix-pr-review-view-gh-function
               (list "pr" "review" (format "%s" number)
                     "-R" (format "%s/%s" owner repo)
                     "--approve" "-b" "LGTM.")
               (lambda (ok text)
                 (if ok
                     (progn
                       (decknix-pr-review-view--mark-submitted owner repo number "APPROVE" 0)
                       (funcall merge-fn))
                   (message "gh pr review failed: %s" (string-trim text))))))))

(defun decknix-pr-review-view-ship-bot-pr ()
  "Ship a bot-authored PR from `*PR Review*' (dispatch `/ship' or approve + merge)."
  (interactive)
  (pcase-let* ((`(,owner ,repo ,number ,url) decknix-pr-review-view--pr)
               (pr (plist-get decknix-pr-review-view--data :pr))
               (state (or (and pr (alist-get 'state pr)) "OPEN"))
               (draft (and pr (eq (alist-get 'isDraft pr) t)))
               (author (or (and pr (alist-get 'login (alist-get 'author pr))) "?"))
               (is-bot (and pr (decknix-pr-review-view-bot-author-p pr)))
               (ci (and pr (decknix-pr-review-view--ci-summary pr)))
               (pr-url (or url (format "https://github.com/%s/%s/pull/%s" owner repo number)))
               (buf (current-buffer)))
    (unless (equal state "OPEN")
      (user-error "PR %s/%s#%s is %s (cannot ship)" owner repo number state))
    (when draft
      (user-error "PR %s/%s#%s is still a draft" owner repo number))
    (when (and (not is-bot)
               (not (yes-or-no-p
                     (format "Author `%s' is not a detected bot. Proceed with bot-PR ship menu for %s/%s#%s? "
                             author owner repo number))))
      (user-error "Cancelled"))
    (when (and ci (memq (car ci) '(failing pending))
               (not (yes-or-no-p
                     (format "CI is %s (%s). Continue shipping %s/%s#%s? "
                             (car ci) (cdr ci) owner repo number))))
      (user-error "Cancelled"))
    (let ((choice (read-char-choice
                   (format "Ship %s/%s#%s: [s] dispatch %s agent, [a] approve+squash, [r] approve+rebase, [q] cancel? "
                           owner repo number decknix-pr-review-view-bot-ship-command)
                   '(?s ?a ?r ?q))))
      (pcase choice
        (?q (message "Ship cancelled."))
        (?s
         (let ((cwd (or (and (fboundp 'decknix--agent-pr-detect-workspace)
                             (decknix--agent-pr-detect-workspace nil repo))
                        (decknix-pr-review-view-worktree-dir owner repo number))))
           (unless (and cwd (fboundp 'decknix--agent-quickaction-start))
             (user-error "No local workspace/quickaction runner found for %s (use [a] or [r] for gh pr merge)" repo))
           (decknix--agent-quickaction-start
            (format "ship-%s-%s" repo number)
            (list "ship" repo (format "#%s" number))
            cwd
            (format "%s %s" decknix-pr-review-view-bot-ship-command pr-url)
            nil nil nil t)
           (message "Dispatched %s %s in %s" decknix-pr-review-view-bot-ship-command pr-url cwd)))
        (?a (decknix-pr-review-view--merge-bot-pr owner repo number "--squash" pr buf))
        (?r (decknix-pr-review-view--merge-bot-pr owner repo number "--rebase" pr buf))))))

(defvar decknix-pr-review-view-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'decknix-pr-review-view-open-thread)
    (define-key map (kbd "f") #'decknix-pr-review-view-visit-file-at-point)
    (define-key map (kbd "D") #'decknix-pr-review-view-open-diff)
    (define-key map (kbd "R") #'decknix-pr-review-view-rereview)
    (define-key map (kbd "S") #'decknix-pr-review-view-ship-bot-pr)
    (define-key map (kbd "o") #'decknix-pr-review-view-browse)
    (define-key map (kbd "n") #'decknix-pr-review-view-next-thread)
    (define-key map (kbd "p") #'decknix-pr-review-view-prev-thread)
    (define-key map (kbd "v") #'decknix-pr-review-view-cycle-verdict)
    (define-key map (kbd "e") #'decknix-pr-review-view-edit-at-point)
    (define-key map (kbd "a") #'decknix-pr-review-view-add-inline-comment)
    (define-key map (kbd "k") #'decknix-pr-review-view-delete-inline-comment)
    (define-key map (kbd "d") #'decknix-pr-review-view-delete-inline-comment)
    (define-key map (kbd "V") #'decknix-pr-review-view-open-canvas)
    (define-key map (kbd "C-c C-c") #'decknix-pr-review-view-submit)
    (define-key map (kbd "C-c C-k") #'decknix-pr-review-view-cancel)
    (define-key map (kbd "H") #'deckmacs-guide-toggle)
    (define-key map (kbd "g") #'decknix-pr-review-view-refresh)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `decknix-pr-review-view-mode'.")

(define-derived-mode decknix-pr-review-view-mode special-mode "PRReview"
  "Read-only view of a PR's review: description, CI, reviews, threads, plan.
\\{decknix-pr-review-view-mode-map}"
  (setq truncate-lines nil
        header-line-format
        " PR Review   v verdict · e edit · a add · k drop · D diff · R re-review · S ship · H guide · C-c C-c submit · q quit")
  (buffer-disable-undo))

;;;###autoload
(defun decknix-pr-review-view-open (owner repo number &optional url)
  "Show OWNER/REPO#NUMBER, at URL if given, in `*PR Review: REPO#NUMBER*'.
Everything is fetched in the background."
  (let ((buf (get-buffer-create (format "*PR Review: %s#%s*" repo number))))
    (with-current-buffer buf
      (unless (derived-mode-p 'decknix-pr-review-view-mode)
        (decknix-pr-review-view-mode))
      (setq decknix-pr-review-view--pr (list owner repo number url))
      (decknix-pr-review-view-refresh))
    (pop-to-buffer buf)
    buf))

(provide 'decknix-pr-review-view)
;;; decknix-pr-review-view.el ends here
