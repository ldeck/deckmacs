;;; deckmacs-token-usage-test.el --- ERT tests for deckmacs-token-usage -*- lexical-binding: t; -*-

(require 'ert)
(require 'deckmacs-token-usage)

(ert-deftest deckmacs-token-usage-test-icons-and-plan-normalization ()
  "Provider icons and normalized plans render distinct symbols and harness labels."
  (should (= (aref (deckmacs-token-usage-provider-icon "claude") 0) #xf06a9))
  (should (= (aref (deckmacs-token-usage-provider-icon "codex") 0) #xf121))
  (should (= (aref (deckmacs-token-usage-provider-icon "vertex") 0) #xf1a0))
  (should (= (aref (deckmacs-token-usage-provider-icon "antigravity") 0) #xf135))
  (should (equal "plus · pi" (deckmacs-token-usage-normalize-plan "codex" "plus")))
  (should (equal "ultra" (deckmacs-token-usage-normalize-plan "antigravity" "")))
  (should (equal "adc · pi" (deckmacs-token-usage-normalize-plan "vertex" ""))))

(ert-deftest deckmacs-token-usage-test-format-and-render ()
  "Token counts and the `*Token Usage*' workbench format cleanly."
  (should (equal "937.7M" (deckmacs-token-usage-format-tokens 937700000)))
  (should (equal "42k" (deckmacs-token-usage-format-tokens 42100)))
  (let* ((accounts '(((label . "claude") (plan . "max 20x")
                      (windows . (((name . "week") (used_percent . 12.0)))))
                     ((label . "vertex") (plan . "adc · pi")
                      (synthetic_summary . "24h 937.7M · 7d 937.7M"))))
         (items '(((label . "claude") (harness . "claude")
                   (model . "claude-opus-5-5") (thinking . "thinking") (mode . "standard")
                   (turns_24h . 120) (tokens_24h . 85000000) (cost_24h . 0.0)
                   (turns_7d . 400) (tokens_7d . 310000000) (cost_7d . 0.0))
                  ((label . "vertex") (harness . "pi")
                   (model . "gemini-4-argon") (thinking . "high") (mode . "pi")
                   (turns_24h . 180) (tokens_24h . 94000000) (cost_24h . 19.5)
                   (turns_7d . 180) (tokens_7d . 94000000) (cost_7d . 19.5))))
         (text (deckmacs-token-usage-render accounts items)))
    (should (string-match-p "claude-opus-5-5" text))
    (should (string-match-p "gemini-4-argon" text))
    (should (string-match-p "85.0M" text))
    (should (string-match-p "94.0M" text))))

(provide 'deckmacs-token-usage-test)
;;; deckmacs-token-usage-test.el ends here
