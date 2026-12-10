;;; deckmacs-flake-inputs-test.el --- Tests for deckmacs-flake-inputs -*- lexical-binding: t; -*-

(require 'ert)
(require 'deckmacs-flake-inputs)

(ert-deftest deckmacs-flake-inputs-format-footer-all-current ()
  (let* ((data '((version . 1)
                 (updated . "2026-12-10T00:00:00Z")
                 (total . 3)
                 (behind . 0)
                 (items . (((flake . "system") (name . "decknix") (policy . "notify") (state . "current"))
                           ((flake . "system") (name . "deckmacs") (policy . "notify") (state . "current"))
                           ((flake . "nc-config") (name . "ai-plugins") (policy . "live") (state . "current"))))))
         (line (deckmacs-flake-inputs-format-footer data 44)))
    (should (stringp line))
    (should (string-match-p "Inputs" line))
    (should (string-match-p "✓ 3 current" line))
    (should (get-text-property 0 'deckmacs-flake-inputs-footer line))))

(ert-deftest deckmacs-flake-inputs-format-footer-live-and-sched-behind ()
  (let* ((data '((version . 1)
                 (updated . "2026-12-10T00:00:00Z")
                 (total . 4)
                 (behind . 3)
                 (items . (((flake . "nc-config") (name . "ai-plugins") (policy . "live") (state . "behind"))
                           ((flake . "nc-config") (name . "cli-tool") (policy . "scheduled") (state . "behind"))
                           ((flake . "decknix") (name . "nixpkgs") (policy . "notify") (state . "behind"))
                           ((flake . "nc-config") (name . "proxy") (policy . "pinned") (state . "current"))))))
         (line (deckmacs-flake-inputs-format-footer data 48)))
    (should (stringp line))
    (should (string-match-p "3 behind (1 live, 1 sched)" line))
    (should (eq (get-text-property (1- (length line)) 'face line) 'warning))))

(ert-deftest deckmacs-flake-inputs-reads-and-caches-json-file ()
  (let* ((tmp (make-temp-file "flake-inputs-test" nil ".json"))
         (deckmacs-flake-inputs-file tmp)
         (deckmacs-flake-inputs--cache-mtime nil)
         (deckmacs-flake-inputs--cache-data nil))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "{\"version\":1,\"updated\":\"2026-12-10T01:00:00Z\",\"total\":1,\"behind\":1,\"items\":[{\"flake\":\"decknix\",\"flake_path\":\"/tmp/d\",\"name\":\"nixpkgs\",\"policy\":\"notify\",\"pinned_date\":\"2026-01-01\",\"pinned_rev\":\"abc1234\",\"upstream_date\":\"2026-12-09\",\"upstream_rev\":\"def5678\",\"commits_behind\":42,\"days_behind\":342,\"state\":\"behind\"}]}"))
          (let ((parsed (deckmacs-flake-inputs--read)))
            (should (equal (alist-get 'behind parsed) 1))
            (should (eq parsed (deckmacs-flake-inputs--read))))
          (with-temp-buffer
            (deckmacs-flake-inputs-mode)
            (deckmacs-flake-inputs-refresh-buffer)
            (let ((txt (buffer-string)))
              (should (string-match-p "=== decknix (/tmp/d) ===" txt))
              (should (string-match-p "+42 commits, 342d behind" txt)))))
      (ignore-errors (delete-file tmp)))))

(provide 'deckmacs-flake-inputs-test)
;;; deckmacs-flake-inputs-test.el ends here
