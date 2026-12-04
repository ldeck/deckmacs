;;; deckmacs-agent-coordinator-test.el --- ERT tests for deckmacs-agent-coordinator -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'deckmacs-agent-coordinator)

(ert-deftest deckmacs-coordinator-test-toggle-and-engine-summary ()
  "Toggling `deckmacs-coordinator-mode' enables `deckmacs-coordinator-engine-mode' and formats the summary."
  (with-temp-buffer
    (should-not (deckmacs-coordinator-buffer-p (current-buffer)))
    (deckmacs-coordinator-mode 1)
    (should (deckmacs-coordinator-buffer-p (current-buffer)))
    (should deckmacs-coordinator-engine-mode)
    (deckmacs-coordinator-engine-configure '("v8" "vtx") 10 4)
    (should (equal "3/10 cyl · v8+vtx"
                   (deckmacs-coordinator-engine-summary (current-buffer) 3)))
    (should (string-match-p "COORD \\[.*v8\\+vtx\\]"
                            (substring-no-properties
                             (deckmacs-coordinator-header-badge (current-buffer)))))
    (deckmacs-coordinator-mode -1)
    (should-not deckmacs-coordinator-mode)
    (should-not deckmacs-coordinator-engine-mode)))

(ert-deftest deckmacs-coordinator-test-sidebar-crown-vs-tag ()
  "Active coordinator mode replaces `coordinator' tag with `👑'; inactive mode shows the tag."
  (let ((cbuf (generate-new-buffer "*Claude: coordinator/hx/us*")))
    (unwind-protect
        (cl-letf (((symbol-function 'decknix--agent-tags-for-buffer)
                   (lambda (_) '("coordinator" "hx" "us"))))
          ;; Auto-enables on first check for a `coordinator'-tagged buffer
          (should (deckmacs-coordinator-buffer-p cbuf))
          (should (equal "👑 hx/us"
                         (substring-no-properties
                          (deckmacs-coordinator-sidebar-label "coordinator/hx/us" cbuf))))
          ;; Turning the mode off shows the `coordinator' tag instead of the crown
          (with-current-buffer cbuf
            (deckmacs-coordinator-mode -1))
          (should-not (deckmacs-coordinator-buffer-p cbuf))
          (should (equal "coordinator/hx/us"
                         (substring-no-properties
                          (deckmacs-coordinator-sidebar-label "coordinator/hx/us" cbuf)))))
      (kill-buffer cbuf))))

(ert-deftest deckmacs-coordinator-test-lane-discovery-and-badges ()
  "Coordinator discovers matching lane buffers and lane header badge identifies parent coordinator."
  (let ((cbuf (generate-new-buffer "*Claude: team/alpha*"))
        (l1   (generate-new-buffer "*Claude: alpha/lane-01*"))
        (l5   (generate-new-buffer "*Claude: alpha/lane-05*")))
    (unwind-protect
        (cl-letf (((symbol-function 'agent-shell-buffers)
                   (lambda () (list cbuf l5 l1)))
                  ((symbol-function 'decknix--agent-tags-for-buffer)
                   (lambda (b)
                     (cond ((eq b cbuf) '("alpha"))
                           ((eq b l1)   '("alpha" "lane-01"))
                           ((eq b l5)   '("alpha" "lane-05"))))))
          (with-current-buffer cbuf
            (deckmacs-coordinator-mode 1)
            (deckmacs-coordinator-engine-configure '("v8") 8 4))
          (let ((lanes (deckmacs-coordinator-lanes-for cbuf)))
            (should (= 2 (length lanes)))
            (should (equal '("01" "05")
                           (mapcar (lambda (l) (plist-get l :code)) lanes))))
          (should (eq cbuf (deckmacs-coordinator-parent-for l5)))
          (let ((lbadge (substring-no-properties
                         (deckmacs-coordinator-header-badge l5))))
            (should (string-match-p "LANE 05 → team/alpha" lbadge))))
      (kill-buffer cbuf)
      (kill-buffer l1)
      (kill-buffer l5))))

(ert-deftest deckmacs-coordinator-test-messages-render ()
  "Message queue and log renderer formats both queued and historical dispatches."
  (let* ((data '(:queued ((:stage "held" :target "*Claude: us/lane-05*" :summary "fix US-26"))
                 :history ((:id "r1" :at 1796253839 :target "*Claude: us/lane-05*"
                            :code "05" :state "answered" :prompt-len 420
                            :tail "All tests green; PR #22509 ready."))))
         (text (deckmacs-coordinator-messages-render "coordinator/hx/us" data "05")))
    (should (string-match-p "Coordinator Message Queue & Log: coordinator/hx/us  \\[filter: lane-05\\]" text))
    (should (string-match-p "\\[held\\]" text))
    (should (string-match-p "answered" text))
    (should (string-match-p "All tests green" text))))

(ert-deftest deckmacs-coordinator-test-quiet-folding-clusters-and-preserves-escalations ()
  "Quiet mode clusters consecutive routine automated turns and keeps escalated CHOOSE ONE visible."
  (with-temp-buffer
    (insert
     "Claude> where are we at?\n"
     "Here is the human progress report.\n\n"
     "Claude> [decknix message a1b2c3d4 from *Claude: us/lane-01*]\n"
     "[decknix lane receipt] US-227 merged.\n"
     "▶ ✓ Command check jira\n"
     "```console\nok\n```\n"
     "[auto-handled] Recorded US-227 receipt.\n\n"
     "Claude> [decknix message b2c3d4e5 from *Claude: us/lane-07*]\n"
     "[decknix lane receipt] US-351 checked.\n"
     "[auto-handled] Noted US-351 state.\n\n"
     "Claude> [decknix message c3d4e5f6 from an outside process]\n"
     "[router: kargo.prd_ready] nct-public-api#1051 ready for au-prd.\n"
     "▶ ✓ Command verify kargo\n"
     "```console\nhealthy\n```\n\n"
     "nct-public-api#1051 is verified in au-stg and ready for au-prd.\n\n"
     "CHOOSE ONE\n----------\n1. promote\n2. hold\nReply with the number.\n")
    (deckmacs-coordinator-mode 1)
    (let* ((ovs (seq-filter (lambda (o) (overlay-get o 'deckmacs-coordinator-fold))
                            (overlays-in (point-min) (point-max))))
           (sorted (sort ovs (lambda (a b) (< (overlay-start a) (overlay-start b))))))
      ;; 2 overlays: 1 cluster for the two consecutive routine turns, 1 prefix-only for the escalated turn
      (should (= 2 (length sorted)))
      (should (string-match-p "2 automated turns (lane-01, lane-07 · 1 tool)"
                              (substring-no-properties (overlay-get (nth 0 sorted) 'display))))
      (should (string-match-p "triggered by router"
                              (substring-no-properties (overlay-get (nth 1 sorted) 'display))))
      ;; The escalated CHOOSE ONE text is NOT inside the second overlay (stays visible!)
      (goto-char (point-min))
      (search-forward "CHOOSE ONE")
      (should (>= (match-beginning 0) (overlay-end (nth 1 sorted))))
      ;; TAB on the first overlay expands it in place, and TAB again collapses it
      (goto-char (overlay-start (nth 0 sorted)))
      (should (deckmacs-coordinator-quiet-toggle-at-point))
      (should-not (overlay-get (nth 0 sorted) 'display))
      (should (deckmacs-coordinator-quiet-toggle-at-point))
      (should (overlay-get (nth 0 sorted) 'display))
      ;; `C-c s z' toggles quiet mode off and removes all overlays
      (deckmacs-coordinator-toggle-quiet)
      (should-not deckmacs-coordinator-quiet-mode)
      (should (null (seq-filter (lambda (o) (overlay-get o 'deckmacs-coordinator-fold))
                                (overlays-in (point-min) (point-max))))))))

(provide 'deckmacs-agent-coordinator-test)
;;; deckmacs-agent-coordinator-test.el ends here
