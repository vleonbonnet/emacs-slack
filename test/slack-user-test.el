;;; slack-user-test.el --- tests for users and their preferences -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack-user)
(require 'slack-team)

(defun slack-user-test--muted-channels (prefs)
  "The muted channels a team keeps once users.prefs.get answers PREFS."
  (let ((team (make-instance 'slack-team :id "T99999" :token "xoxc-test")))
    (cl-letf (((symbol-function 'slack-request)
               (lambda (request)
                 (funcall (oref request success) :data (list :ok t :prefs prefs)))))
      (slack-user-prefs-update team))
    (plist-get (oref team user-prefs) :muted_channels)))

(ert-deftest slack-user-test-prefs-without-notifications ()
  "A workspace that sends no notification preferences mutes no channel."
  (should-not (slack-user-test--muted-channels
               (list :all_notifications_prefs nil)))
  (should (equal (slack-user-test--muted-channels
                  (list :all_notifications_prefs
                        "{\"channels\":{\"C99999\":{\"muted\":true},\"C11111\":{\"muted\":false}}}"))
                 '("C99999"))))

;;; slack-user-test.el ends here
