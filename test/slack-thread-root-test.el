;;; slack-thread-root-test.el --- tests for the first message of a thread -*- lexical-binding: t; -*-

;; The workspace and Slack's API are stubbed, and a message renders as
;; its text, its reaction names and its reply count, so the tests check
;; what is redrawn, not how.

(require 'ert)
(require 'slack)

(defmacro slack-thread-root-test--with-thread (&rest body)
  "Run BODY with a thread open in `buffer'.
BODY sees `team', `room' and `root', the first message of the thread."
  (declare (indent 0) (debug t))
  `(let* ((team (slack-create-team '(:name "Test" :token "xoxc-test" :id "T99999")))
          (room (make-instance 'slack-channel :id "C11111"))
          (root (make-instance 'slack-user-message
                               :ts "1730182600.000100" :thread_ts "1730182600.000100" :reply_count 1
                               :user "U11111" :text "thread root" :channel "C11111" :reactions nil))
          (buffer (generate-new-buffer " *slack-thread-root-test*"))
          (thread (make-instance 'slack-thread-message-buffer
                                 :room-id "C11111" :team-id "T99999"
                                 :thread-ts "1730182600.000100" :has-more nil :buf buffer)))
     (slack-room-clear-messages room)
     (slack-room-set-messages room (list root) team)
     (oset team slack-thread-message-buffer
           (let ((table (make-hash-table :test 'equal)))
             (puthash "1730182600.000100" thread table)
             table))
     (unwind-protect
         (cl-letf (((symbol-function 'slack-room-find) (lambda (&rest _) room))
                   ((symbol-function 'slack-buffer-team) (lambda (_) team))
                   ((symbol-function 'slack-buffer-room) (lambda (_) room))
                   ((symbol-function 'slack-message-to-string)
                    (lambda (message _team)
                      (format "%s [%s] %d\n" (oref message text)
                              (mapconcat (lambda (reaction) (oref reaction name))
                                         (oref message reactions) " ")
                              (oref message reply-count))))
                   ((symbol-function 'slack-conversations-history) #'ignore)
                   ((symbol-function 'slack-message-event-update-modeline) #'ignore)
                   ((symbol-function 'slack-message-notify) #'ignore)
                   ((symbol-function 'slack-message-event-retrieve-users)
                    (lambda (_event _message _team callback) (funcall callback)))
                   ((symbol-function 'slack-request)
                    (lambda (&rest _) (error "A Slack request was made")))
                   ((symbol-function 'slack-thread-replies)
                    (lambda (&rest _) (error "A thread was fetched"))))
           (with-current-buffer buffer
             (lui-mode)
             (lui-set-prompt "test> ")
             (slack-buffer-insert thread root t))
           ,@body)
       (kill-buffer buffer))))

(defun slack-thread-root-test--react (team type)
  "Apply a reaction event of TYPE to the first message of TEAM's thread."
  (slack-event-update
   (slack-create-reaction-event
    (list :type type :user "U11111" :reaction "ty"
          :item (list :type "message" :channel "C11111" :ts "1730182600.000100")))
   team))

(defun slack-thread-root-test--text (buffer)
  "Return the messages of the lui BUFFER, without the prompt."
  (with-current-buffer buffer
    (buffer-substring-no-properties (point-min) lui-input-marker)))

(ert-deftest slack-thread-root-test-reaction ()
  "A reaction on the first message shows in its open thread buffer, and goes away there."
  (slack-thread-root-test--with-thread
    (should (string-match-p "\\`thread root \\[\\] 1" (slack-thread-root-test--text buffer)))
    (slack-thread-root-test--react team "reaction_added")
    (should (string-match-p "\\`thread root \\[ty\\] 1" (slack-thread-root-test--text buffer)))
    (should (= 1 (with-current-buffer buffer
                   (count-matches "thread root" (point-min) (point-max)))))
    (slack-thread-root-test--react team "reaction_removed")
    (should (string-match-p "\\`thread root \\[\\] 1" (slack-thread-root-test--text buffer)))))

(ert-deftest slack-thread-root-test-reply-count ()
  "A new reply updates the reply count of the first message in the open thread buffer."
  (slack-thread-root-test--with-thread
    (slack-event-update
     (slack-create-message-event
      (list :type "message" :subtype "message_replied" :channel "C11111"
            :message (list :type "message" :user "U11111" :text "thread root"
                           :ts "1730182600.000100" :thread_ts "1730182600.000100"
                           :reply_count 2 :reply_users_count 1 :reply_users '("U11111")
                           :latest_reply "1730182700.000100")))
     team)
    (should (string-match-p "\\`thread root \\[\\] 2" (slack-thread-root-test--text buffer)))))

(ert-deftest slack-thread-root-test-closed-thread-stays-closed ()
  "A reaction on the first message of a thread that is not open opens and fetches nothing."
  (slack-thread-root-test--with-thread
    (oset team slack-thread-message-buffer nil)
    (let ((slack-buffer-create-on-notify t))
      (slack-thread-root-test--react team "reaction_added"))
    (should (equal (--map (oref it name) (oref root reactions)) '("ty")))
    (should (string-match-p "\\`thread root \\[\\] 1" (slack-thread-root-test--text buffer)))))

(ert-deftest slack-thread-root-test-replace-reaches-the-start ()
  "Replacements reach the message at the start of any buffer, and of a channel's."
  (with-temp-buffer
    (lui-mode)
    (lui-set-prompt "test> ")
    (let ((lui-time-stamp-position nil))
      (dolist (n '(1 2 3))
        (lui-insert-with-text-properties (format "message %d\n" n)
                                         'ts (format "1730182%d00.000100" n))))
    (dolist (n '(1 3))
      (slack-buffer-replace-text (format "edited %d\n" n)
                                 (lambda () (equal (get-text-property (point) 'ts)
                                                   (format "1730182%d00.000100" n)))))
    (should (string-match-p "\\`edited 1[^\n]*\n+message 2\n+edited 3[^\n]*\n"
                            (slack-thread-root-test--text (current-buffer))))
    (let ((channel (make-instance 'slack-message-buffer
                                  :room-id "C11111" :team-id "T99999" :buf (current-buffer)))
          (message (make-instance 'slack-user-message :ts "1730182100.000100" :user "U11111"
                                  :text "x" :channel "C11111"))
          (test-buffer (current-buffer)))
      (cl-letf (((symbol-function 'slack-buffer-team) #'ignore)
                ((symbol-function 'slack-buffer-buffer) (lambda (_) test-buffer))
                ((symbol-function 'slack-buffer-prev-message) #'ignore)
                ((symbol-function 'slack-buffer-next-message) #'ignore)
                ((symbol-function 'slack-buffer-merge-message-p) #'ignore)
                ((symbol-function 'slack-buffer-message-text) (lambda (&rest _) "channel edit\n"))
                ((symbol-function 'slack-buffer-update-marker-overlay) #'ignore))
        (slack-buffer-replace channel message))
      (should (string-match-p "\\`channel edit"
                              (slack-thread-root-test--text test-buffer))))))

;;; slack-thread-root-test.el ends here
