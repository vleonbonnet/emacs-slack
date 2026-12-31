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

(defmacro slack-websocket-test--with-connection (bindings &rest body)
  "Run BODY with a team and a websocket whose process is a pipe.
BINDINGS is (TEAM-VAR CONN-VAR PROCESS-VAR)."
  (declare (indent 1) (debug t))
  (-let (((team conn process) bindings))
    `(let* ((,process (make-pipe-process :name "slack-test-ws" :noquery t))
            (,conn (websocket-inner-create :conn ,process :url "wss://test-team.slack.com"))
            (,team (slack-create-team (list :name "test-team" :token "xoxc-test"))))
       (unwind-protect
           (progn ,@body)
         (let ((buffer (process-buffer ,process)))
           (delete-process ,process)
           (kill-buffer buffer))))))

(ert-deftest slack-websocket-test-blocked-send-is-abandoned ()
  "A send that stays blocked ends with an error once its connection is deleted."
  (slack-websocket-test--with-connection (team conn process)
    (let ((slack-websocket-send-timeout 0.1)
          (deadline (+ (float-time) 5)))
      (cl-letf (((symbol-function 'websocket-send-text)
                 ;; as a blocked `process-send-string': wait, running
                 ;; timers, until the process is gone
                 (lambda (websocket _text)
                   (while (and (process-live-p (websocket-conn websocket))
                               (< (float-time) deadline))
                     (accept-process-output nil 0.02))
                   (error "Output file descriptor is closed")))
                ((symbol-function 'slack-log) #'ignore))
        (should-error (slack-ws-send-text conn "ping" team))
        (should-not (process-live-p process))))))

(ert-deftest slack-websocket-test-finished-send-keeps-the-connection ()
  "A send that completes leaves its connection alone and no timer behind."
  (slack-websocket-test--with-connection (team conn process)
    (let ((sent nil))
      (cl-letf (((symbol-function 'websocket-openp) (lambda (_conn) t))
                ((symbol-function 'websocket-send-text)
                 (lambda (_websocket text) (setq sent text))))
        (oset (oref team ws) conn conn)
        (slack-ws-send (oref team ws) '(:type "ping") team)
        (should (equal sent "{\"type\":\"ping\"}"))
        (should (process-live-p process))
        (should-not (-find (lambda (timer)
                             (eq (timer--function timer) #'slack-ws-abandon-connection))
                           timer-list))))))

(ert-deftest slack-websocket-test-presence-asked-once ()
  "Presence is asked for once for a websocket and its users."
  (let ((team (slack-create-team (list :name "test-team" :token "xoxc-test" :id "T99999")))
        (slack-presence-sent (make-hash-table :test 'equal))
        (sent 0))
    (puthash "U11111" (list :id "U11111") (oref team users))
    (oset (oref team ws) conn 'first)
    (cl-letf (((symbol-function 'slack-team-send-presence-query)
               (lambda (&rest _) (cl-incf sent)))
              ((symbol-function 'slack-team-send-presence-subscription)
               (lambda (&rest _) (cl-incf sent)))
              ((symbol-function 'slack-log) #'ignore))
      (slack-team-presence-query-and-subscribe team)
      (slack-team-presence-query-and-subscribe team)
      (should (= sent 2))
      (puthash "U22222" (list :id "U22222") (oref team users))
      (slack-team-presence-query-and-subscribe team)
      (should (= sent 4))
      (oset (oref team ws) conn 'second)
      (slack-team-presence-query-and-subscribe team)
      (should (= sent 6)))))

;;; slack-websocket-test.el ends here
