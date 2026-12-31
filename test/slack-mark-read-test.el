;;; slack-mark-read-test.el --- tests for marking as read -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack)

(defmacro slack-mark-read-test--in-buffer (object &rest body)
  "Run BODY in a buffer of the slack-buffer OBJECT."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (setq-local slack-current-buffer ,object)
     ,@body))

(ert-deftest slack-mark-read-test-conversation ()
  "The whole conversation is marked as read, wherever point is."
  (slack-test-with-registered-team (team channel)
    (let ((marked nil)
          (latest (slack-test-ts 9)))
      (oset channel is-member t)
      (cl-letf (((symbol-function 'slack-conversations-mark)
                 (lambda (room _team ts &rest _) (push (cons (oref room id) ts) marked)))
                ((symbol-function 'slack-buffer-update-marker-overlay) #'ignore)
                ((symbol-function 'slack-counts-update) #'ignore)
                ((symbol-function 'slack-room-latest) (lambda (&rest _) latest)))
        (slack-mark-read-test--in-buffer (slack-create-message-buffer channel "" team)
          (slack-buffer-mark-read)
          (should (equal marked (list (cons "C99999" (slack-test-ts 9)))))
          (should (equal (oref channel last-read) (slack-test-ts 9)))
          ;; the counts of the team are not there yet
          (setq latest "0")
          (should-error (slack-buffer-mark-read) :type 'user-error)
          (should (= 1 (length marked))))))))

(ert-deftest slack-mark-read-test-thread ()
  "A thread is marked as read up to its last reply."
  (slack-test-with-registered-team (team channel)
    (let* ((root (slack-message-create
                  (list :type "message" :user "U11111" :text "root" :channel "C99999"
                        :ts (slack-test-ts 1) :thread_ts (slack-test-ts 1) :reply_count 2)
                  team channel))
           (marked nil))
      (slack-room-set-messages channel (list root) team)
      (cl-letf (((symbol-function 'slack-thread-mark)
                 (lambda (message _room ts _team) (push (list (slack-ts message) ts) marked)))
                ((symbol-function 'slack-message-replies)
                 (lambda (&rest _)
                   (list (make-instance 'slack-user-message :ts (slack-test-ts 2))
                         (make-instance 'slack-user-message :ts (slack-test-ts 3))))))
        (slack-mark-read-test--in-buffer
            (make-instance 'slack-thread-message-buffer :room-id "C99999" :team-id "T99999"
                           :thread-ts (slack-test-ts 1) :has-more nil)
          (slack-buffer-mark-read)
          (should (equal marked (list (list (slack-test-ts 1) (slack-test-ts 3))))))))))

(ert-deftest slack-mark-read-test-elsewhere ()
  "Outside of a conversation, the command says that it has nothing to mark."
  (slack-mark-read-test--in-buffer nil
    (should-error (slack-buffer-mark-read) :type 'user-error))
  (slack-mark-read-test--in-buffer (make-instance 'slack-all-threads-buffer :team-id "T99999")
    (should-error (slack-buffer-mark-read) :type 'user-error)))

(ert-deftest slack-mark-read-test-log ()
  "A request to mark as read logs its room and its callers, when asked to."
  (slack-test-with-registered-team (team channel)
    (cl-letf (((symbol-function 'slack-request) #'ignore))
      (let ((slack-log-mark-requests nil))
        (slack-conversations-mark channel team (slack-test-ts 1))
        (should-not (get-buffer "*slack-mark-log*")))
      (let ((slack-log-mark-requests t))
        (slack-conversations-mark channel team (slack-test-ts 1))
        (with-current-buffer "*slack-mark-log*"
          (should (string-search (format "(C99999) up to %s, from a timer: no" (slack-test-ts 1))
                                 (buffer-string)))
          (should (string-match-p "calls (.*slack-conversations-mark" (buffer-string))))))))

;;; slack-mark-read-test.el ends here
