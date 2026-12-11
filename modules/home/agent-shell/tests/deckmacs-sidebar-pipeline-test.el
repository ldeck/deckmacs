;;; deckmacs-sidebar-pipeline-test.el --- ERT tests for deckmacs-sidebar-pipeline -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'deckmacs-sidebar-pipeline)

(defconst deckmacs-pipeline-test--now
  (float-time (date-to-time "2026-12-03T05:00:00Z"))
  "Fixed reference timestamp for deterministic pipeline rendering tests.")

(defun deckmacs-pipeline-test--item (n stage role &optional entered-iso hist stuck)
  "Construct a fixture pipeline item N in STAGE for ROLE."
  `((id . ,(format "pr:acme/widgets#%d" n))
    (kind . "pr")
    (repo . "acme/widgets")
    (number . ,n)
    (key . ,(format "WID-%d" n))
    (title . ,(format "WID-%d: Feature %d" n n))
    (stage . ,stage)
    (role . ,role)
    (lane . ,(format "lane-0%d" (min n 8)))
    (since . "2026-12-03T04:00:00Z")
    (entered_stage_at . ,(or entered-iso "2026-12-03T04:50:00Z"))
    (history . ,(or hist `(((stage . ,stage) (at . "2026-12-03T04:50:00Z") (by . ,role)))))
    (last_event . ,(concat "event." stage))
    (next_action . ,(concat "act." stage))
    (blocked_reason . ,(and (equal stage "blocked") "CI red"))
    (stuck_reason . ,stuck)
    (links . ((url . ,(format "https://github.com/acme/widgets/pull/%d" n))))))

(ert-deftest deckmacs-pipeline-test-eight-stages-counts-glyphs-and-folded-summary ()
  "An 8-item fixture across all 8 stages renders every glyph, count, age, and folds cleanly."
  (let* ((items (list
                 (deckmacs-pipeline-test--item 1 "detected"      "shepherd")
                 (deckmacs-pipeline-test--item 2 "queued"        "shipper")
                 (deckmacs-pipeline-test--item 3 "claimed"       "builder")
                 (deckmacs-pipeline-test--item 4 "processing"    "builder")
                 (deckmacs-pipeline-test--item 5 "waiting-human" "coordinator")
                 (deckmacs-pipeline-test--item 6 "shipping"      "shipper"
                                               "2026-12-03T04:59:30Z"
                                               '(((stage . "queued") (at . "2026-12-03T04:50:00Z") (by . "router"))
                                                 ((stage . "shipping") (at . "2026-12-03T04:59:30Z") (by . "shipper"))))
                 (deckmacs-pipeline-test--item 7 "done"          "shipper")
                 (deckmacs-pipeline-test--item 8 "blocked"       "shepherd")))
         (feed `((version . 1)
                 (mode . "shadow")
                 (interval_secs . 60)
                 (updated . "2026-12-03T04:59:40Z")
                 (items . ,items)
                 (lanes . (((tag . "lane-01") (role . "shipper") (state . "working") (queued . 0))
                           ((tag . "lane-02") (role . "builder") (state . "asking") (queued . 2))))))
         (open-txt (deckmacs-sidebar-pipeline-render-section feed deckmacs-pipeline-test--now 52 nil))
         (folded-txt (deckmacs-sidebar-pipeline-render-section feed deckmacs-pipeline-test--now 52 t)))
    ;; Header and counts
    (should (string-match-p "Pipeline (8 · det:1 q:1 clm:1 proc:1 ⚑:1 ship:1 ✓:1 ✗:1)" open-txt))
    ;; Every stage glyph appears in the expanded render
    (dolist (g '("◌" "⏳" "◈" "◐" "⚑" "⇢" "✓" "✗"))
      (should (string-match-p (regexp-quote g) open-txt)))
    ;; Transition trail `q→ship' and `✦' flash marker on item #6 (changed 30s ago)
    (should (string-match-p "✦⇢" open-txt))
    (should (string-match-p "q→ship" open-txt))
    ;; Lane utilisation strip is off by default (each active row identifies its own role/lane)
    (should-not (string-match-p "lanes:" open-txt))
    (let ((deckmacs-sidebar-pipeline-show-lanes-strip t))
      (should (string-match-p "lanes: 01:ship◐ 02:bldr⚑(\\+2)"
                              (deckmacs-sidebar-pipeline-render-section feed deckmacs-pipeline-test--now 52 nil))))
    ;; Folded summary is a single line with the counts
    (should (= 1 (length (split-string (string-trim folded-txt) "\n"))))
    (should (string-match-p "▸ Pipeline (8 · det:1 q:1 clm:1 proc:1 ⚑:1 ship:1 ✓:1 ✗:1)" folded-txt))))

(ert-deftest deckmacs-pipeline-test-stale-and-corrupt-degrade-gracefully ()
  "A feed older than 2 intervals flags `stale'; corrupt JSON renders an inline notice without error."
  (let* ((stale-feed `((version . 1)
                       (interval_secs . 60)
                       (updated . "2026-12-03T04:50:00Z")
                       (items . (,(deckmacs-pipeline-test--item 1 "queued" "shipper" "2026-12-03T04:20:00Z")))))
         (stale-txt (deckmacs-sidebar-pipeline-render-section stale-feed deckmacs-pipeline-test--now 52 nil))
         (corrupt (deckmacs-sidebar-pipeline-parse-json "{not-valid-json"))
         (corrupt-txt (deckmacs-sidebar-pipeline-render-section corrupt deckmacs-pipeline-test--now 52 nil)))
    (should (string-match-p "Pipeline (1 · q:1) · stale 10m" stale-txt))
    ;; Item queued for 40m (> 15m threshold) shows stuck warning line
    (should (string-match-p "⚠ stuck queued 40m" stale-txt))
    ;; Corrupt JSON degrades cleanly
    (should (equal '(:corrupt t) corrupt))
    (should (string-match-p "⚠ Pipeline feed corrupt or unreadable" corrupt-txt))
    ;; Missing feed returns empty string
    (should (equal "" (deckmacs-sidebar-pipeline-render-section nil deckmacs-pipeline-test--now 52 nil)))))

(ert-deftest deckmacs-pipeline-test-preserves-pr-number-and-caps-active-rows ()
  "Long repo names truncate before `#number', kargo_warning renders, and excess active rows fold."
  (should (equal "followupbos…#429"
                 (deckmacs-sidebar-pipeline--fit-ident "followupboss-integration#429" 16)))
  (let* ((items (mapcar (lambda (n) (deckmacs-pipeline-test--item n "shipping" "shipper"))
                        (number-sequence 1 10)))
         (feed `((version . 1)
                 (interval_secs . 120)
                 (updated . "2026-12-03T04:59:40Z")
                 (kargo_warning . "Kargo login expired (run `decknix login kargo`)")
                 (items . ,items)))
         (txt (deckmacs-sidebar-pipeline-render-section feed deckmacs-pipeline-test--now 48 nil nil nil)))
    (should (string-match-p "⚠ Kargo login expired" txt))
    (should (string-match-p "▸ \\+2 more active in pipeline" txt))))

(ert-deftest deckmacs-pipeline-test-row-actions-work-on-fixtures ()
  "History inspection, confirmed lane nudge, and rule toggle work on fixtures without external calls."
  (let* ((item (deckmacs-pipeline-test--item
                42 "queued" "shipper" "2026-12-03T04:40:00Z"
                '(((stage . "detected") (at . "2026-12-03T04:39:00Z") (by . "router"))
                  ((stage . "queued")   (at . "2026-12-03T04:40:00Z") (by . "router")))))
         (nudged nil)
         (deckmacs-sidebar-pipeline-send-function
          (lambda (target msg) (push (cons target msg) nudged) t))
         (tmp-cfg (make-temp-file "router-cfg-" nil ".json")))
    (unwind-protect
        (cl-letf (((symbol-function 'pop-to-buffer) #'ignore)
                  ((symbol-function 'yes-or-no-p) (lambda (_) t)))
          ;; 1. Inspect history buffer
          (let ((hbuf (deckmacs-sidebar-pipeline-inspect-history item)))
            (unwind-protect
                (with-current-buffer hbuf
                  (should (string-match-p "WID-42: Feature 42" (buffer-string)))
                  (should (string-match-p "detected" (buffer-string)))
                  (should (string-match-p "queued" (buffer-string))))
              (kill-buffer hbuf)))
          ;; 2. Nudge lane
          (deckmacs-sidebar-pipeline-nudge-lane item deckmacs-pipeline-test--now)
          (should (= 1 (length nudged)))
          (should (equal "lane-08" (caar nudged)))
          (should (string-match-p "WID-42" (cdar nudged)))
          ;; 3. Toggle rule pause/resume
          (delete-file tmp-cfg)
          (should-not (deckmacs-sidebar-pipeline-toggle-rule "pr.merge_ready" tmp-cfg))
          (should (deckmacs-sidebar-pipeline-toggle-rule "pr.merge_ready" tmp-cfg)))
      (ignore-errors (delete-file tmp-cfg)))))

(ert-deftest deckmacs-sidebar-pipeline-resolves-session-and-kargo-stage ()
  "Pipeline items resolve owning lane -> matching PR/key/repo -> coordinator, and extract Kargo stage."
  (let ((b-lane (generate-new-buffer "*Claude: hx/us/lane-04*"))
        (b-coord (generate-new-buffer "*Claude: coordinator/hx/us*"))
        (b-other (generate-new-buffer "*Claude: unrelated/repo*")))
    (unwind-protect
        (progn
          (with-current-buffer b-lane
            (setq-local decknix--agent-tags '("lane-04" "us" "hx")))
          (with-current-buffer b-coord
            (setq-local decknix--agent-tags '("coordinator" "hx" "us")))
          (with-current-buffer b-other
            (setq-local decknix--agent-tags '("other")))
          (let ((bufs (list b-other b-coord b-lane)))
            ;; 1. Explicit lane wins first, coordinator included after
            (let ((m1 (deckmacs-sidebar-pipeline-find-session-buffers
                       '((repo . "acme/widgets") (number . 559) (lane . "lane-04"))
                       bufs)))
              (should (eq b-lane (car m1)))
              (should (memq b-coord m1))
              (should-not (memq b-other m1)))
            ;; 2. No explicit lane -> falls back to coordinator
            (let ((m2 (deckmacs-sidebar-pipeline-find-session-buffers
                       '((repo . "acme/address-normaliser") (number . 559) (key . "US-419")
                         (blocked_reason . "Kargo failed: uk-prd"))
                       bufs)))
              (should (equal (list b-coord) m2)))
            ;; 3. Stage extraction from blocked_reason
            (should (equal "uk-prd"
                           (deckmacs-sidebar-pipeline--extract-kargo-stage
                            '((blocked_reason . "Kargo failed: uk-prd")))))
            (should (equal "au-prd"
                           (deckmacs-sidebar-pipeline--extract-kargo-stage
                            '((next_action . "promote to au-prd")))))))
      (kill-buffer b-lane)
      (kill-buffer b-coord)
      (kill-buffer b-other))))

(provide 'deckmacs-sidebar-pipeline-test)
;;; deckmacs-sidebar-pipeline-test.el ends here
