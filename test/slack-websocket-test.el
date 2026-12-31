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

(ert-deftest slack-websocket-test-invalid-auth-drops-team ()
  "A team with refused credentials stays registered, or is forgotten when asked to."
  (let* ((slack-teams-by-token (make-hash-table :test 'equal))
         (team (slack-create-team (list :name "test-team" :token "xoxc-test")))
         (slack-current-team team)
         (answer "invalid_auth"))
    (puthash "xoxc-test" team slack-teams-by-token)
    (cl-letf (((symbol-function 'slack-request)
               (lambda (request &rest _)
                 (funcall (oref request success) :data (list :ok :json-false :error answer))
                 nil))
              ((symbol-function 'slack-update-modeline) #'ignore)
              ((symbol-function 'message) #'ignore))
      (slack-authorize team)
      (should (eq slack-current-team team))
      (let ((slack-drop-team-on-invalid-auth t))
        (setq answer "ratelimited")
        (slack-authorize team)
        (should (slack-team-find-by-token "xoxc-test"))
        (setq answer "invalid_auth")
        (slack-authorize team)
        (should-not (slack-team-find-by-token "xoxc-test"))
        (should-not slack-current-team)))))

(ert-deftest slack-websocket-test-sent-events-follow-the-log-setting ()
  "What is sent is logged only for a team that logs its events, without undo history."
  (let* ((team (slack-create-team (list :name "test-events" :token "xoxc-test")))
         (name (slack-event-log-buffer-name team)))
    (cl-letf (((symbol-function 'websocket-openp) (lambda (_conn) t))
              ((symbol-function 'websocket-send-text) #'ignore))
      (unwind-protect
          (progn
            (slack-ws-send (oref team ws) '(:type "ping" :id 1) team)
            (should-not (get-buffer name))
            (oset team websocket-event-log-enabled t)
            (slack-ws-send (oref team ws) '(:type "ping" :id 2) team)
            (with-current-buffer name
              (should (string-search "Outgoing" (buffer-string)))
              (should (eq buffer-undo-list t))))
        (when (get-buffer name)
          (kill-buffer name))))))

;;; slack-websocket-test.el ends here
