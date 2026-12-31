;;; slack-websocket-test.el --- tests for the websocket and its team -*- lexical-binding: t; -*-

;; Nothing is sent to Slack: requests and websocket sends are stubbed.

(require 'ert)
(require 'slack-websocket)

(ert-deftest slack-websocket-test-authorize-waits-for-pending ()
  "A pending authorization is not requested again; after a finished one, it is."
  (let ((team (slack-create-team (list :name "test-team" :token "xoxc-test")))
        (sent 0))
    (cl-letf (((symbol-function 'slack-request)
               (lambda (request &rest _)
                 (cl-incf sent)
                 (oset request response (make-request-response))
                 request))
              ((symbol-function 'slack-log) #'ignore))
      (slack-authorize team)
      (should (slack-request-pending-p (oref team authorize-request)))
      (slack-authorize team)
      (should (= sent 1))
      (setf (request-response-done-p (oref (oref team authorize-request) response)) t)
      (should-not (slack-request-pending-p (oref team authorize-request)))
      (slack-authorize team)
      (should (= sent 2)))))

;;; slack-websocket-test.el ends here
