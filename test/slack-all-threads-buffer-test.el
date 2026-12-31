;;; slack-all-threads-buffer-test.el --- tests for the all-threads buffer -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack)

(defmacro slack-all-threads-test--with-buffer (&rest body)
  "Run BODY with `this', the all-threads buffer of `team', holding one thread.
The thread is in channel C99999, with the root at time 1 and replies
at times 2, already read, and 3."
  (declare (indent 0) (debug t))
  `(slack-test-with-registered-team (team channel)
     (let ((this (make-instance
                  'slack-all-threads-buffer
                  :team-id "T99999" :has-more nil
                  :threads (list (slack-create-thread-view
                                  (list :root_msg (slack-all-threads-test--message 1)
                                        :latest_replies (list (slack-all-threads-test--message 2))
                                        :unread_replies (list (slack-all-threads-test--message 3)))
                                  team)))))
       (ignore channel)
       ,@body)))

(defun slack-all-threads-test--message (n)
  "The payload of message number N of a thread."
  (list :type "message" :channel "C99999" :user "U11111" :last_read "0"
        :ts (slack-test-ts n) :thread_ts (slack-test-ts 1)
        :text (format "message %d" n)))

(ert-deftest slack-all-threads-test-opens-the-thread-of-a-reply ()
  "A thread opens from its first message and from any reply shown."
  (slack-all-threads-test--with-buffer
    (let ((shown nil))
      (puthash (slack-test-ts 1) (oref (car (oref this threads)) root-msg)
               (oref channel messages))
      (cl-letf (((symbol-function 'slack-thread-show-messages)
                 (lambda (message _room _team) (push (slack-ts message) shown))))
        (dolist (n '(1 2 3))
          (slack-buffer-display-thread this (slack-test-ts n)))
        (slack-buffer-display-thread this (slack-test-ts 4)))
      (should (equal shown (make-list 3 (slack-test-ts 1)))))))

(ert-deftest slack-all-threads-test-reaction ()
  "A reaction goes to the message at point, though its room does not hold it."
  (slack-all-threads-test--with-buffer
    (let ((sent nil))
      (cl-letf (((symbol-function 'slack-message-reaction-add-request)
                 (lambda (params _team) (push params sent))))
        (slack-buffer-add-reaction-to-message this "ty" (slack-test-ts 3))
        (should-error (slack-buffer-add-reaction-to-message this "ty" (slack-test-ts 4))
                      :type 'user-error))
      (should (equal sent (list (list (cons "channel" "C99999")
                                      (cons "timestamp" (slack-test-ts 3))
                                      (cons "name" "ty"))))))))

(ert-deftest slack-all-threads-test-unknown-channel ()
  "A thread in a channel the team does not hold still shows."
  (slack-all-threads-test--with-buffer
    (remhash "C99999" (oref team channels))
    (let ((buffer (generate-new-buffer " *slack-test-all-threads*")))
      (with-current-buffer buffer
        (lui-mode)
        (lui-set-prompt "test> ")
        (slack-buffer-insert-thread this (car (oref this threads)))
        (should (string-search "#<unknown channel>" (buffer-string)))
        (should (string-search "message 3" (buffer-string)))))))

;;; slack-all-threads-buffer-test.el ends here
