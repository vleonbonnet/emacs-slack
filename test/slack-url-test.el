;;; slack-url-test.el --- tests for reading Slack links -*- lexical-binding: t; -*-

(require 'ert)
(require 'ol)
(require 'slack-url)

(ert-deftest slack-url-test-parse ()
  "Permalinks, web client and profile links parse; other links do not."
  (should (equal (slack-url-parse "https://test-team.slack.com/archives/C11111/p1730182493679269")
                 '(:kind message :domain "test-team" :room-id "C11111"
                   :ts "1730182493.679269" :thread-ts "1730182493.679269")))
  (should (equal (slack-url-parse
                  "https://test-team.slack.com/archives/C11111/p1730182600000100?thread_ts=1730182493.679269&cid=C11111")
                 '(:kind message :domain "test-team" :room-id "C11111"
                   :ts "1730182600.000100" :thread-ts "1730182493.679269")))
  (should (equal (slack-url-parse "https://test-team.slack.com/archives/C11111/")
                 '(:kind room :domain "test-team" :room-id "C11111" :ts nil :thread-ts nil)))
  (should (equal (plist-get (slack-url-parse "https://example-org.enterprise.slack.com/archives/C11111")
                            :domain)
                 "example-org.enterprise"))
  (should (equal (plist-get (slack-url-parse
                             "https://test-team.slack.com/x-p1111111111111/archives/C11111/p1730182493679269")
                            :ts)
                 "1730182493.679269"))
  (should (equal (slack-url-parse "https://app.slack.com/client/T99999/C11111")
                 '(:kind room :team-id "T99999" :room-id "C11111" :ts nil :thread-ts nil)))
  (should (equal (slack-url-parse
                  "https://app.slack.com/client/T99999/C11111/thread/C11111-1730182493.679269")
                 '(:kind message :team-id "T99999" :room-id "C11111"
                   :ts "1730182493.679269" :thread-ts "1730182493.679269")))
  (should (equal (plist-get (slack-url-parse "https://app.slack.com/client/T99999/C11111/p1730182493679269")
                            :ts)
                 "1730182493.679269"))
  (should (equal (slack-url-parse "https://test-team.slack.com/team/U11111")
                 '(:kind profile :domain "test-team" :user-id "U11111")))
  (dolist (url '("https://test-team.slack.com/messages/C11111"
                 "https://test-team.slack.com/files/U11111/F11111/report.pdf"
                 "https://test-team.slack.com/archives/C11111x"
                 "https://app.slack.com/client/T99999/threads"
                 "https://app.slack.com/huddle/T99999/C11111"
                 "https://example.com/archives/C11111/p1730182493679269"
                 nil))
    (should-not (slack-url-parse url))))

(ert-deftest slack-url-test-org-path ()
  "Every form of an Org link to Slack has a web address."
  (let ((permalink "https://test-team.slack.com/archives/C11111/p1730182493679269"))
    (should (equal (slack-url-from-org-path permalink) permalink)))
  (should (equal (slack-url-from-org-path "T99999&C11111&ts:1730182493.679269")
                 "https://app.slack.com/archives/C11111/p1730182493679269"))
  (should (equal (slack-url-from-org-path "T99999|C11111|")
                 "https://app.slack.com/archives/C11111"))
  (should (equal (slack-url-from-org-path "C11111")
                 "https://app.slack.com/archives/C11111")))

(ert-deftest slack-url-test-org-setup ()
  "Links export with their address, and open in a browser only when asked to."
  (let ((org-link-parameters nil)
        (browsed nil))
    (slack-url-org-setup)
    (should-not (org-link-get-parameter "slack" :follow))
    (let ((export (org-link-get-parameter "slack" :export)))
      (should (equal (funcall export "C11111" nil 'ascii) "https://app.slack.com/archives/C11111"))
      (should (equal (funcall export "C11111" "general" 'ascii) "general"))
      (should (equal (funcall export "C11111" "general" 'md)
                     "[general](https://app.slack.com/archives/C11111)"))
      (should (equal (funcall export "C11111" "general" 'html)
                     "<a href=\"https://app.slack.com/archives/C11111\">general</a>")))
    (slack-url-org-setup t)
    (cl-letf (((symbol-function 'browse-url) (lambda (url &rest _) (push url browsed))))
      (funcall (org-link-get-parameter "emacs-slack" :follow) "T99999&C11111" nil))
    (should (equal browsed '("https://app.slack.com/archives/C11111")))))

;;; slack-url-test.el ends here
