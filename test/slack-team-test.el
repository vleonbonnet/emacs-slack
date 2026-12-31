;;; slack-team-test.el --- tests for registered teams -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack-team)

(ert-deftest slack-team-test-find-after-token-change ()
  "A team is found by its id after its token changed, and before it first connects."
  (let* ((slack-teams-by-token (make-hash-table :test 'equal))
         (slack-tokens-by-id (make-hash-table :test 'equal))
         (team (slack-create-team '(:name "test-team" :token "xoxc-old" :id "T99999")))
         (unconnected (slack-create-team '(:name "other" :token "xoxc-other"))))
    (puthash "xoxc-old" team slack-teams-by-token)
    (puthash "xoxc-other" unconnected slack-teams-by-token)
    (should (eq (slack-team-find "T99999") team))
    ;; as `slack-refresh-token' and the authorization after it leave them
    (oset team token "xoxc-new")
    (puthash "T99999" "xoxc-new" slack-tokens-by-id)
    (should (eq (slack-team-find "T99999") team))
    (should-not (slack-team-find "T00000"))))

;;; slack-team-test.el ends here
