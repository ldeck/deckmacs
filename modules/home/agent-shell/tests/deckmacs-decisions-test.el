;;; deckmacs-decisions-test.el --- Tests for deckmacs-decisions -*- lexical-binding: t; -*-

(require 'ert)
(require 'deckmacs-decisions)

(ert-deftest deckmacs-decisions-format-footer-shows-open-and-hides-zero ()
  (should-not (deckmacs-decisions-format-footer '((open_decisions . 0) (p0_count . 0) (p1_count . 0)) 44))
  (let ((line (deckmacs-decisions-format-footer
               '((open_decisions . 3) (p0_count . 1) (p1_count . 2)) 48)))
    (should (stringp line))
    (should (string-match-p "⚑ Decisions" line))
    (should (string-match-p "3 open (1 P0 · 2 P1)" line))
    (should (get-text-property 0 'deckmacs-decisions-footer line))))

(ert-deftest deckmacs-decisions-renders-cards-and-dispatches-individually ()
  (let* ((tmp (make-temp-file "conductor-summary-" nil ".json"))
         (deckmacs-decisions-summary-file tmp)
         (deckmacs-decisions--cache-mtime nil)
         (deckmacs-decisions--cache-data nil)
         (calls nil)
         (deckmacs-decisions-command-runner
          (lambda (label args) (push (cons label args) calls))))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "{\"version\":1,\"updated\":\"2026-12-11T08:00:00Z\",\"open_decisions\":2,\"p0_count\":1,\"p1_count\":1,\"channels\":[],\"decisions\":[{\"card_id\":\"pkt_p0\",\"packet_offset\":1,\"mission_id\":\"INC-1\",\"channel\":\"incidents\",\"priority\":0,\"status\":\"open\",\"created_at\":1000,\"title\":\"Approve PAM\",\"payload\":{\"context\":\"Needed for prod read\",\"options\":[{\"key\":\"approve\",\"label\":\"Grant access\",\"recommended\":true,\"destructive\":false}]}},{\"card_id\":\"pkt_p1\",\"packet_offset\":2,\"mission_id\":\"ORG-42\",\"channel\":\"ships\",\"priority\":1,\"status\":\"open\",\"created_at\":1001,\"title\":\"Promote widgets#42\",\"payload\":{\"context\":\"Stg verified\",\"options\":[{\"key\":\"promote\",\"label\":\"Promote to prd\",\"recommended\":false,\"destructive\":true},{\"key\":\"hold\",\"label\":\"Hold in stg\",\"recommended\":true,\"destructive\":false}]}}]}"))
          (with-temp-buffer
            (deckmacs-decisions-mode)
            (deckmacs-decisions-refresh-buffer)
            (let ((txt (buffer-string)))
              (should (string-match-p "\\[P0\\] Approve PAM" txt))
              (should (string-match-p "\\[P1\\] Promote widgets#42" txt))
              (should (string-match-p "\\[recommended\\]" txt)))
            ;; Move onto card 2 (`pkt_p1') and answer with non-destructive option `2' (`hold')
            (goto-char (point-min))
            (search-forward "Promote widgets#42")
            (let ((last-command-event ?2))
              (deckmacs-decisions-answer-digit))
            (should (= 1 (length calls)))
            (should (equal '("bus" "answer" "pkt_p1" "--choice" "hold")
                           (cdar calls)))))
      (ignore-errors (delete-file tmp)))))

(provide 'deckmacs-decisions-test)
;;; deckmacs-decisions-test.el ends here
