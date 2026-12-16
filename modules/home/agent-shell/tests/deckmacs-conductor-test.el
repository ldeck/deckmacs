;;; deckmacs-conductor-test.el --- Tests for 3-pane *Conductor* workbench -*- lexical-binding: t; -*-

(require 'ert)
(require 'cl-lib)
(require 'deckmacs-guide)
(require 'deckmacs-conductor)
(require 'deckmacs-conductor-overview)

(defun deckmacs-conductor-test--fixture (n)
  "Build a synthetic conductor-summary alist with N open decisions."
  (let ((cards
         (cl-loop for i below n
                  collect `((card_id . ,(format "pkt_%03d" i))
                            (packet_offset . ,(1+ i))
                            (mission_id . ,(format "ORG-%d" (1+ i)))
                            (channel . ,(if (= (mod i 3) 0) "incidents"
                                          (if (= (mod i 3) 1) "ships" "pr-reviews")))
                            (priority . ,(mod i 4))
                            (pinned . ,(if (= i 0) t :false))
                            (priority_score . ,(- 2000 (* i 10)))
                            (status . "open")
                            (created_at . ,(- 100000 (* i 60)))
                            (title . ,(format "Decision #%d" (1+ i)))
                            (payload . ((context . "Context line 1\nContext line 2")
                                        (options . (((key . "1") (label . "Proceed") (recommended . t) (destructive . :false))
                                                    ((key . "2") (label . "Hold") (recommended . :false) (destructive . :false))))))))))
    `((version . 1)
      (updated . "2026-12-12T08:00:00Z")
      (open_decisions . ,n)
      (p0_count . ,(cl-count-if (lambda (c) (= (alist-get 'priority c) 0)) cards))
      (p1_count . ,(cl-count-if (lambda (c) (= (alist-get 'priority c) 1)) cards))
      (channels . (((name . "incidents") (description . "Prod") (pinned . t) (open_decisions . 17) (p0_count . 5) (p1_count . 4))
                   ((name . "ships") (description . "Deploys") (pinned . t) (open_decisions . 17) (p0_count . 4) (p1_count . 4))
                   ((name . "pr-reviews") (description . "PRs") (pinned . :false) (open_decisions . 16) (p0_count . 4) (p1_count . 4))))
      (decisions . ,cards))))

(ert-deftest deckmacs-conductor-renders-three-panes-and-filters ()
  (let* ((data (deckmacs-conductor-test--fixture 6))
         (deckmacs-conductor--active-channel nil)
         (deckmacs-conductor--selected-card-id nil)
         (deckmacs-conductor--filter ""))
    (unwind-protect
        (progn
          (deckmacs-conductor-render-all data 100100)
          (with-current-buffer deckmacs-conductor-channels-buffer
            (should (string-match-p "#incidents" (buffer-string)))
            (should (string-match-p "#ships" (buffer-string))))
          (with-current-buffer deckmacs-conductor-queue-buffer
            (should (string-match-p "Decision #1" (buffer-string)))
            (should (string-match-p "★\\[P0\\]" (buffer-string))))
          (with-current-buffer deckmacs-conductor-detail-buffer
            (should (string-match-p "Decision #1" (buffer-string)))
            (should (string-match-p "\\[recommended\\]" (buffer-string))))
          ;; Filter by channel `ships'
          (setq deckmacs-conductor--active-channel "ships")
          (deckmacs-conductor-render-queue data 100100)
          (with-current-buffer deckmacs-conductor-queue-buffer
            (should (string-match-p "#ships" (buffer-string)))
            (should-not (string-match-p "Decision #1\n" (buffer-string)))))
      (dolist (b (list deckmacs-conductor-channels-buffer
                       deckmacs-conductor-queue-buffer
                       deckmacs-conductor-detail-buffer))
        (when (get-buffer b) (kill-buffer b))))))

(ert-deftest deckmacs-conductor-actions-dispatch-pin-and-answer ()
  (let* ((tmp (make-temp-file "cond-act-" nil ".json"))
         (deckmacs-decisions-summary-file tmp)
         (deckmacs-decisions--cache-mtime nil)
         (deckmacs-decisions--cache-data nil)
         (deckmacs-conductor--active-channel nil)
         (deckmacs-conductor--selected-card-id "pkt_000")
         (deckmacs-conductor--filter "")
         (calls nil)
         (deckmacs-decisions-command-runner
          (lambda (label args) (push (cons label args) calls))))
    (unwind-protect
        (progn
          (with-temp-file tmp
            (insert "{\"version\":1,\"updated\":\"2026-12-12T08:00:00Z\",\"open_decisions\":2,\"p0_count\":1,\"p1_count\":1,\"channels\":[],\"decisions\":[{\"card_id\":\"pkt_000\",\"packet_offset\":1,\"mission_id\":\"ORG-1\",\"channel\":\"incidents\",\"priority\":0,\"pinned\":true,\"priority_score\":6000,\"status\":\"open\",\"created_at\":1000,\"title\":\"Decision #1\",\"payload\":{\"context\":\"ctx\",\"options\":[{\"key\":\"1\",\"label\":\"Proceed\",\"recommended\":true,\"destructive\":false},{\"key\":\"2\",\"label\":\"Hold\",\"recommended\":false,\"destructive\":false}]}}]}"))
          ;; Pin toggle on pinned pkt_000 sends --unpin
          (deckmacs-conductor-toggle-pin)
          (should (equal '("bus" "pin" "pkt_000" "--unpin") (cdar calls)))
          ;; Digit `1' answers immediately
          (let ((last-command-event ?1))
            (deckmacs-conductor-answer-digit))
          (should (equal '("bus" "answer" "pkt_000" "--choice" "1") (cdar calls))))
      (ignore-errors (delete-file tmp)))))

(ert-deftest deckmacs-conductor-50-cards-render-under-budget ()
  "Rendering all 3 panes for 50 open DecisionCards stays well under budget."
  (let* ((data (deckmacs-conductor-test--fixture 50))
         (deckmacs-conductor--active-channel nil)
         (deckmacs-conductor--selected-card-id nil)
         (deckmacs-conductor--filter "")
         (t0 (float-time)))
    (unwind-protect
        (progn
          (deckmacs-conductor-render-all data 100500)
          (let ((elapsed-ms (* 1000.0 (- (float-time) t0))))
            ;; Generous 250ms ceiling in CI/batch; typically <15ms on Apple Silicon
            (should (< elapsed-ms 250.0))))
      (dolist (b (list deckmacs-conductor-channels-buffer
                       deckmacs-conductor-queue-buffer
                       deckmacs-conductor-detail-buffer))
        (when (get-buffer b) (kill-buffer b))))))

(ert-deftest deckmacs-conductor-overview-renders-summary-strip-phase-bars-and-canvas ()
  (let* ((data `((open_decisions . 2)
                 (p0_count . 1)
                 (p1_count . 1)
                 (portfolio_mermaid . "flowchart LR\n  A[ORG-1] --> B[Done]\n")
                 (pipelines . (((mission_id . "ORG-1")
                                (template . "pr-delivery")
                                (state . "waiting_human")
                                (phase_bar . "✓ implement → ✓ lint → ⚑ prd-gate → ○ verify-prd")
                                (mermaid . "flowchart LR\n  impl --> prd\n"))))))
         (pdata '((items . (((stage . "shipping")) ((stage . "blocked")) ((stage . "done"))))))
         (ldata '((tokens_offloaded_24h . 17785)))
         (strip (deckmacs-conductor-overview-summary-strip data pdata ldata))
         (html (deckmacs-conductor-overview-canvas-html "Test Map" "flowchart LR\n  A --> B")))
    (should (string-match-p "DAGs: 1 active" strip))
    (should (string-match-p "1 shipping · 1 blocked · 1 done" strip))
    (should (string-match-p "Local LLM 24h: 17785 tok" strip))
    (should (string-match-p "mermaid@11" html))
    (with-temp-buffer
      (deckmacs-conductor-overview-mode)
      (cl-letf (((symbol-function 'deckmacs-conductor-overview--mermaid-png) (lambda (&rest _) nil)))
        (deckmacs-conductor-overview-repaint data))
      (should (string-match-p "Portfolio Flow Overview" (buffer-string)))
      (should (string-match-p "✓ implement → ✓ lint → ⚑ prd-gate" (buffer-string)))
      ;; Single-mission Phase DAG view
      (setq deckmacs-conductor-overview--mission-id "ORG-1")
      (cl-letf (((symbol-function 'deckmacs-conductor-overview--mermaid-png) (lambda (&rest _) nil)))
        (deckmacs-conductor-overview-repaint data))
      (should (string-match-p "Mission Phase DAG: ORG-1" (buffer-string))))))

(ert-deftest deckmacs-conductor-compose-parses-and-submits-directive ()
  "Topic Composer (`c') parses headers + body and fires `decknix conductor compose'."
  (let* ((calls nil)
         (deckmacs-decisions-command-runner
          (lambda (label args) (push (cons label args) calls))))
    (with-temp-buffer
      (deckmacs-conductor-compose-mode)
      (insert "Channel:  #pilot\n"
              "Key:      ORG-88\n"
              "Template: pr-delivery\n"
              "Priority: P1\n"
              "# comment line\n"
              "---\n"
              "Implement US phone check and ship.\n")
      (cl-letf (((symbol-function 'quit-window) #'ignore))
        (deckmacs-conductor-compose-submit)))
    (should (= 1 (length calls)))
    (should (equal '("conductor" "compose" "--channel" "pilot" "--key" "ORG-88"
                     "--priority" "1" "--text" "Implement US phone check and ship."
                     "--template" "pr-delivery")
                   (cdar calls)))))

(ert-deftest deckmacs-guide-training-wheels-context-aware-and-toggleable ()
  "Training Wheels guidance adapts to card/PR state and hides cleanly when toggled off."
  (let ((deckmacs-guide-mode t))
    ;; 1. Conductor Detail recommends [1] on a recommended option
    (let ((g1 (deckmacs-guide-conductor-detail
               '((payload . ((options . (((key . "1") (recommended . t) (destructive . :false))))))))))
      (should (string-match-p "Recommended option is \\[1\\]" g1)))
    ;; 2. Conductor Detail warns on destructive gates
    (let ((g2 (deckmacs-guide-conductor-detail
               '((payload . ((options . (((key . "promote") (recommended . :false) (destructive . t))))))))))
      (should (string-match-p "irreversible action" g2)))
    ;; 3. PR Review distinguishes stale, bot/ops auto-draft, and staged plan
    (let ((g-stale (deckmacs-guide-pr-review '((title . "T")) nil '(:stale t)))
          (g-bot (deckmacs-guide-pr-review '((title . "Bump")) '((auto_draft . t)) nil))
          (g-plan (deckmacs-guide-pr-review '((title . "Fix")) '((verdict . "APPROVE") (inline_comments . (1 2))) nil)))
      (should (string-match-p "Stale Review" g-stale))
      (should (string-match-p "Press `R'" g-stale))
      (should (string-match-p "Bot / Ops PR" g-bot))
      (should (string-match-p "then `S' to ship" g-bot))
      (should (string-match-p "2 inline comments" g-plan)))
    ;; 4. Turning Training Wheels OFF suppresses every guide block
    (let ((deckmacs-guide-mode nil))
      (should-not (deckmacs-guide-conductor-detail nil))
      (should-not (deckmacs-guide-conductor-queue))
      (should-not (deckmacs-guide-conductor-overview nil t))
      (should-not (deckmacs-guide-decisions 2))
      (should-not (deckmacs-guide-pr-review '((title . "T")) nil nil)))))

(ert-deftest deckmacs-conductor--recent-qa-renders-and-topic-context-bound ()
  "Queue renders recent answered Q&A at inbox zero and `T' opens topic context."
  (let* ((deckmacs-conductor--active-channel "us-squad")
         (deckmacs-conductor--filter "")
         (data `((open_decisions . 0)
                 (channels . (((name . "us-squad") (pinned . t) (open_decisions . 0))))
                 (decisions . nil)
                 (recent_answers . (((card_id . "pkt_1")
                                     (mission_id . "US-457")
                                     (channel . "us-squad")
                                     (title . "Start offline dry run?")
                                     (choice . "1")
                                     (answered_at . 1000))))))
         (buf (deckmacs-conductor-render-queue data 1060)))
    (with-current-buffer buf
      (let ((txt (buffer-string)))
        (should (string-match-p "RECENT Q&A" txt))
        (should (string-match-p "Start offline dry run?" txt))
        (should (string-match-p "\\[1\\]" txt))))
    (should (eq (lookup-key deckmacs-conductor-queue-mode-map (kbd "T"))
                #'deckmacs-conductor-topic-context))))

(provide 'deckmacs-conductor-test)
;;; deckmacs-conductor-test.el ends here
