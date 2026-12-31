;;; slack-alert-test.el --- tests for what an alert is about -*- lexical-binding: t; -*-

;; Alerts and frames are stubbed: no notification shows.

(require 'ert)
(require 'slack)
(require 'slack-alert)
(require 'slack-org-alert)

(defmacro slack-alert-test--with-team (&rest body)
  "Run BODY with `team', known as T99999 at test-team, and its channel `room'.
BODY sees `alerts', the arguments of each alert after its text."
  (declare (indent 0) (debug t))
  `(let* ((slack-teams-by-token (make-hash-table :test 'equal))
          (slack-tokens-by-id (make-hash-table :test 'equal))
          (slack-workspaces nil)
          (slack-message-custom-delete-notifier nil)
          (alert-default-style 'message)
          (team (slack-create-team '(:name "Test" :token "xoxc-test" :id "T99999")))
          (room (make-instance 'slack-channel :id "C11111" :name "general"))
          (alerts nil))
     (oset team domain "test-team")
     (puthash "xoxc-test" team slack-teams-by-token)
     (puthash "C11111" room (oref team channels))
     (cl-letf (((symbol-function 'alert) (lambda (_text &rest args) (push args alerts)))
               ((symbol-function 'slack-message-notify-p) (lambda (&rest _) t))
               ((symbol-function 'slack-message-to-alert) (lambda (&rest _) "hello"))
               ((symbol-function 'slack-message-sender-name) (lambda (&rest _) "someone")))
       ,@body)))

(defun slack-alert-test--message (ts &optional thread-ts)
  "A message at TS, in thread THREAD-TS when given."
  (make-instance 'slack-user-message :ts ts :thread_ts thread-ts :channel "C11111"
                 :user "U11111" :text "hello"))

(defun slack-alert-test--delete (message team)
  "Report the deletion of MESSAGE in TEAM."
  (slack-event-notify (make-instance 'slack-message-deleted-event :type "message") message team))

(ert-deftest slack-alert-test-names-the-conversation ()
  "An alert carries its thread, and the conversation as its id when asked to."
  (slack-alert-test--with-team
    (let ((slack-alert-per-conversation t))
      (slack-message-notify-alert (slack-alert-test--message "1730182600.000100" "1730182493.679269") room team)
      (slack-message-notify-alert (slack-alert-test--message "1730182700.000100") room team))
    (slack-message-notify-alert (slack-alert-test--message "1730182800.000100") room team)
    (-let (((default top reply) alerts))
      (should (equal (plist-get reply :id) "slack:T99999:C11111:1730182493.679269"))
      (should (equal (plist-get (plist-get reply :data) :thread-ts) "1730182493.679269"))
      (should (equal (plist-get top :id) "slack:T99999:C11111"))
      (should-not (plist-get (plist-get top :data) :thread-ts))
      (should-not (plist-get default :id)))))

(ert-deftest slack-alert-test-deleted ()
  "A deletion takes the place of its conversation's alert and leads to the conversation."
  (slack-alert-test--with-team
    (let ((slack-alert-per-conversation t))
      (slack-alert-test--delete (slack-alert-test--message "1730182600.000100" "1730182493.679269") team)
      (slack-alert-test--delete (slack-alert-test--message "1730182700.000100") team))
    (-let (((top reply) alerts))
      (should (string-suffix-p "from someone" (plist-get reply :title)))
      (should (string-prefix-p "[" (plist-get reply :title)))
      (should (equal (plist-get reply :id) "slack:T99999:C11111:1730182493.679269"))
      (should (equal (slack-alert-permalink reply)
                     "https://test-team.slack.com/archives/C11111/p1730182493679269?thread_ts=1730182493.679269&cid=C11111"))
      (should (equal (plist-get top :id) "slack:T99999:C11111"))
      (should (equal (slack-alert-permalink top) "https://test-team.slack.com/archives/C11111/"))
      ;; a deletion is no task to capture
      (should-not (slack-org-alert--link top)))))

(ert-deftest slack-alert-test-permalink ()
  "An alert of a message leads to it, in its thread; other alerts have no link."
  (slack-alert-test--with-team
    (should (equal (slack-alert-permalink
                    '(:category slack
                      :data (:team-id "T99999" :room-id "C11111" :ts "1730182600.000100"
                             :thread-ts "1730182493.679269")))
                   "https://test-team.slack.com/archives/C11111/p1730182600000100?thread_ts=1730182493.679269&cid=C11111"))
    (should (equal (slack-alert-permalink
                    '(:category slack
                      :data (:team-id "T99999" :room-id "C11111" :ts "1730182600.000100")))
                   "https://test-team.slack.com/archives/C11111/p1730182600000100?cid=C11111"))
    (should-not (slack-alert-permalink '(:category slack)))
    (should-not (slack-alert-permalink '(:category mail :data (:room-id "C11111"))))))

(ert-deftest slack-alert-test-shows ()
  "A conversation shows in its own room or thread buffer only."
  (let ((room-buffer (generate-new-buffer " *slack test room*"))
        (thread-buffer (generate-new-buffer " *slack test thread*"))
        (other (generate-new-buffer " *slack test other*")))
    (unwind-protect
        (progn
          (with-current-buffer room-buffer
            (setq-local slack-current-buffer
                        (make-instance 'slack-message-buffer :team-id "T99999" :room-id "C11111")))
          (with-current-buffer thread-buffer
            (setq-local slack-current-buffer
                        (make-instance 'slack-thread-message-buffer
                                       :team-id "T99999" :room-id "C11111"
                                       :thread-ts "1730182493.679269")))
          (should (slack-alert--shows-p room-buffer "T99999" "C11111" nil))
          (should-not (slack-alert--shows-p room-buffer "T99999" "C22222" nil))
          (should-not (slack-alert--shows-p room-buffer "T99999" "C11111" "1730182493.679269"))
          (should (slack-alert--shows-p thread-buffer "T99999" "C11111" "1730182493.679269"))
          (should-not (slack-alert--shows-p thread-buffer "T99999" "C11111" "1730182400.000000"))
          (should-not (slack-alert--shows-p thread-buffer "T99999" "C11111" nil))
          (should-not (slack-alert--shows-p other "T99999" "C11111" nil)))
      (mapc #'kill-buffer (list room-buffer thread-buffer other)))))

(ert-deftest slack-alert-test-shown-functions ()
  "The hook gets the conversation of each alert, and can tell when it is seen."
  (slack-alert-test--with-team
    (let* ((shown nil)
           (slack-alert-shown-functions (list (lambda (id seen-p) (push (cons id seen-p) shown)))))
      (slack-message-notify-alert (slack-alert-test--message "1730182600.000100" "1730182493.679269") room team)
      (slack-alert-test--delete (slack-alert-test--message "1730182700.000100") team)
      (should (equal (mapcar #'car shown)
                     '("slack:T99999:C11111" "slack:T99999:C11111:1730182493.679269")))
      (should-not (funcall (cdar shown)))
      (cl-letf (((symbol-function 'frame-focus-state) (lambda (_frame) t))
                ((symbol-function 'slack-alert--shows-p)
                 (lambda (_buffer &rest conversation)
                   (equal conversation '("T99999" "C11111" nil)))))
        (should (funcall (cdar shown)))
        (should-not (funcall (cdadr shown)))
        ;; shown in a frame without focus is not seen
        (cl-letf (((symbol-function 'frame-focus-state) #'ignore))
          (should-not (funcall (cdar shown)))))
      ;; nothing was shown
      (setq shown nil)
      (cl-letf (((symbol-function 'slack-message-notify-p) #'ignore))
        (slack-message-notify-alert (slack-alert-test--message "1730182800.000100") room team))
      (should-not shown))))

;;; slack-alert-test.el ends here
