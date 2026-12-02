;;; decknix-agent-coordinator-test.el --- ERT tests for decknix-agent-coordinator -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'decknix-agent-coordinator)

(ert-deftest decknix-coordinator-test-toggle-and-engine-summary ()
  "Toggling `decknix-coordinator-mode' enables `decknix-coordinator-engine-mode' and formats the summary."
  (with-temp-buffer
    (should-not (decknix-coordinator-buffer-p (current-buffer)))
    (decknix-coordinator-mode 1)
    (should (decknix-coordinator-buffer-p (current-buffer)))
    (should decknix-coordinator-engine-mode)
    (decknix-coordinator-engine-configure '("v8" "vtx") 10 4)
    (should (equal "3/10 cyl · v8+vtx"
                   (decknix-coordinator-engine-summary (current-buffer) 3)))
    (should (string-match-p "COORD \\[.*v8\\+vtx\\]"
                            (substring-no-properties
                             (decknix-coordinator-header-badge (current-buffer)))))
    (decknix-coordinator-mode -1)
    (should-not decknix-coordinator-mode)
    (should-not decknix-coordinator-engine-mode)))

(ert-deftest decknix-coordinator-test-lane-discovery-and-badges ()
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
            (decknix-coordinator-mode 1)
            (decknix-coordinator-engine-configure '("v8") 8 4))
          (let ((lanes (decknix-coordinator-lanes-for cbuf)))
            (should (= 2 (length lanes)))
            (should (equal '("01" "05")
                           (mapcar (lambda (l) (plist-get l :code)) lanes))))
          (should (eq cbuf (decknix-coordinator-parent-for l5)))
          (let ((lbadge (substring-no-properties
                         (decknix-coordinator-header-badge l5))))
            (should (string-match-p "LANE 05 → team/alpha" lbadge))))
      (kill-buffer cbuf)
      (kill-buffer l1)
      (kill-buffer l5))))

(ert-deftest decknix-coordinator-test-messages-render ()
  "Message queue and log renderer formats both queued and historical dispatches."
  (let* ((data '(:queued ((:stage "held" :target "*Claude: us/lane-05*" :summary "fix US-26"))
                 :history ((:id "r1" :at 1796253839 :target "*Claude: us/lane-05*"
                            :code "05" :state "answered" :prompt-len 420
                            :tail "All tests green; PR #22509 ready."))))
         (text (decknix-coordinator-messages-render "coordinator/hx/us" data "05")))
    (should (string-match-p "Coordinator Message Queue & Log: coordinator/hx/us  \\[filter: lane-05\\]" text))
    (should (string-match-p "\\[held\\]" text))
    (should (string-match-p "answered" text))
    (should (string-match-p "All tests green" text))))

(provide 'decknix-agent-coordinator-test)
;;; decknix-agent-coordinator-test.el ends here
