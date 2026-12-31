;;; slack-dispatch-test.el --- tests for the menu and its unread counts -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack)
(require 'slack-dispatch)

(defmacro slack-dispatch-test--with-teams (&rest body)
  "Run BODY with the connected teams `one' and `two', and no filter.
Team one has the unread channel C99999, the muted channel C88888 and
the group message G99999; team two has nothing unread."
  (declare (indent 0) (debug t))
  `(slack-test-with-registered-team (one channel)
     (let* ((slack-dispatch--unread-only nil)
            (slack-dispatch--team-name nil)
            (slack-unread--threads (make-hash-table :test 'equal))
            (slack-unread--activity (make-hash-table :test 'equal))
            (slack-unread--timer nil)
            (two (make-instance 'slack-team :id "T88888" :token "xoxb-two" :name "other-team"))
            (muted (make-instance 'slack-channel :id "C88888" :name "muted"))
            (group (make-instance 'slack-group :id "G99999" :name "mpdm" :is_mpim t)))
       (puthash "xoxb-two" two slack-teams-by-token)
       (puthash "T88888" "xoxb-two" slack-tokens-by-id)
       (puthash "C88888" muted (oref one channels))
       (puthash "G99999" group (oref one channels))
       (dolist (team (list one two))
         (oset team ws (make-instance 'slack-team-ws))
         (oset (oref team ws) connected t)
         (oset team modeline-enabled t)
         (oset team counts (if (eq team one)
                               (slack-dispatch-test--unread '("C99999" "C88888") '("G99999"))
                             (slack-dispatch-test--unread nil nil))))
       (unwind-protect
           (cl-letf (((symbol-function 'slack-room-muted-p) (lambda (room _team) (eq room muted)))
                     ((symbol-function 'slack-update-modeline) #'ignore)
                     ((symbol-function 'slack-team-select)
                      (lambda (&rest _) (error "Asked for a team"))))
             (ignore channel)
             ,@body)
         (remhash "xoxb-two" slack-teams-by-token)
         (remhash "T88888" slack-tokens-by-id)
         (when (timerp slack-unread--timer)
           (cancel-timer slack-unread--timer))))))

(defun slack-dispatch-test--unread (channels groups)
  "Return the counts of a team where CHANNELS and GROUPS, lists of IDs, are unread."
  (cl-flet ((conversation (id) (list :id id :has_unreads t :mention_count 0
                                     :latest (slack-test-ts 1))))
    (slack-create-counts (list :threads '(:has_unreads nil :mention_count 0)
                               :channels (mapcar #'conversation channels)
                               :mpims (mapcar #'conversation groups)))))

(defun slack-dispatch-test--choose (command)
  "Run COMMAND, and return the labels it offers and the ID of the room it shows.
It chooses the first label."
  (let ((labels nil) (shown nil))
    (cl-letf (((symbol-value 'slack-completing-read-function)
               (lambda (_prompt choices &rest _)
                 (setq labels (mapcar #'car choices))
                 (car labels)))
              ((symbol-function 'slack-room-display)
               (lambda (room _team &rest _) (setq shown (oref room id)))))
      (funcall command))
    (cons shown labels)))

(ert-deftest slack-dispatch-test-counts ()
  "The counts leave muted rooms out, put group messages with the direct ones, and follow the filter."
  (slack-dispatch-test--with-teams
    (puthash "T99999" 3 slack-unread--threads)
    (puthash "T88888" 4 slack-unread--threads)
    (puthash "T88888" 5 slack-unread--activity)
    (should (equal (slack-dispatch--counts) '(:rooms 1 :ims 1 :activity 5 :threads 7)))
    (setq slack-dispatch--team-name "other-team")
    (should (equal (slack-dispatch--counts) '(:rooms 0 :ims 0 :activity 5 :threads 4)))
    (should (equal (slack-dispatch--description "Threads" :threads) "Threads (4)"))
    (should (eq 'warning (get-text-property 8 'face (slack-dispatch--description "Threads" :threads))))
    (should-not (get-text-property 9 'face (slack-dispatch--description "Activity" :activity t)))))

(ert-deftest slack-dispatch-test-rooms-and-messages ()
  "Rooms and messages are chosen apart, and the unread filter leaves the muted ones out."
  (slack-dispatch-test--with-teams
    (puthash "C66666" (make-instance 'slack-channel :id "C66666" :name "read") (oref one channels))
    (should (= 3 (length (cdr (slack-dispatch-test--choose #'slack-dispatch-rooms)))))
    (should (equal (car (slack-dispatch-test--choose #'slack-dispatch-ims)) "G99999"))
    (setq slack-dispatch--unread-only t)
    (let ((chosen (slack-dispatch-test--choose #'slack-dispatch-rooms)))
      (should (equal (car chosen) "C99999"))
      (should (= 1 (length (cdr chosen)))))
    ;; a command ends the filters, also when it fails
    (should-not slack-dispatch--unread-only)
    (setq slack-dispatch--unread-only t
          slack-dispatch--team-name "other-team")
    (should-error (slack-dispatch-ims) :type 'user-error)
    (should-not (or slack-dispatch--unread-only slack-dispatch--team-name))))

(ert-deftest slack-dispatch-test-threads-of-the-unread-team ()
  "With the unread filter, the threads are those of the only team with unread ones."
  (slack-dispatch-test--with-teams
    (puthash "T88888" 2 slack-unread--threads)
    (setq slack-dispatch--unread-only t)
    (let ((displayed nil) (asked nil) (text nil)
          (read (slack-dispatch-test--thread two nil))
          (unread (slack-dispatch-test--thread two t)))
      (cl-letf (((symbol-function 'slack-subscriptions-thread-get-view)
                 (lambda (team _ts callback)
                   (push (oref team id) asked)
                   (funcall callback 2 1 (list read) nil)
                   (funcall callback 2 1 (list read unread) nil)))
                ((symbol-function 'message)
                 (lambda (format &rest args) (setq text (apply #'format format args))))
                ((symbol-function 'slack-buffer-display)
                 (lambda (buffer) (push (oref buffer threads) displayed))))
        (slack-dispatch-threads))
      (should (equal asked '("T88888")))
      (should (equal text "No unread threads in other-team"))
      (should (equal displayed (list (list unread)))))))

(defun slack-dispatch-test--thread (team unread)
  "Return a thread of TEAM, with a reply to read when UNREAD is non-nil."
  (let ((message (list :type "message" :channel "C99999" :user "U11111" :text "text"
                       :ts (slack-test-ts 1) :thread_ts (slack-test-ts 1))))
    (slack-create-thread-view
     (list :root_msg message :unread_replies (and unread (list message)))
     team)))

(ert-deftest slack-dispatch-test-activity ()
  "The activity feed opens in the unread view with that filter, unless nothing is there."
  (slack-dispatch-test--with-teams
    (let ((views nil) (items nil) (displayed 0) (text nil))
      (cl-letf (((symbol-function 'slack-activity-feed-request)
                 (lambda (_team &rest arguments)
                   (push (plist-get arguments :view) views)
                   (funcall (plist-get arguments :after-success) (list :items items))))
                ((symbol-function 'message)
                 (lambda (format &rest args) (setq text (apply #'format format args))))
                ((symbol-function 'slack-buffer-display) (lambda (_) (cl-incf displayed))))
        (setq slack-dispatch--team-name "other-team")
        (slack-dispatch-activity)
        (setq slack-dispatch--team-name "other-team" slack-dispatch--unread-only t)
        (slack-dispatch-activity)
        (should (equal text "No unread activity"))
        (setq items '((:is_unread t :feed_ts "1" :item (:type "at_user")))
              slack-dispatch--team-name "other-team" slack-dispatch--unread-only t)
        (slack-dispatch-activity)
        (should (= displayed 2))
        (should (equal views '(unreads unreads all)))))))

(ert-deftest slack-dispatch-test-refresh ()
  "A refresh asks the connected teams of the modeline, keeps their counts and shows them."
  (slack-dispatch-test--with-teams
    (let ((changes 0) (asked nil))
      (oset two modeline-enabled nil)
      (cl-letf (((symbol-function 'slack-request)
                 (lambda (request)
                   (push (or (oref request data) (oref request url)) asked)
                   (funcall (oref request success)
                            :data
                            '(:ok t :total_unread_replies 6 :new_threads_count 2 :threads nil
                              :items ((:is_unread t :feed_ts "1" :item (:type "at_user"))
                                      (:is_unread :json-false :feed_ts "2" :item (:type "at_user")))))))
                (slack-unread-change-hook (list (lambda () (cl-incf changes)))))
        (should (= 0 (slack-unread-thread-count one)))
        (slack-unread-refresh-threads)
        (slack-unread-refresh-activity)
        (should (= 2 (length asked) changes))
        ;; a page of the feed must not fill up with what was read
        (should (string-match-p "\"unread_only\"\r\n\r\ntrue" (car asked)))
        (should (= 6 (slack-unread-thread-count one) (oref (oref one threads) total-unread-replies)))
        (should (= 1 (slack-unread-activity-count one)))
        (should (= 0 (slack-unread-thread-count two)))
        ;; one that fails does not keep the others from being asked
        (oset two modeline-enabled t)
        (cl-letf (((symbol-function 'slack-subscriptions-thread-get-view)
                   (lambda (team &rest _)
                     (push (oref team id) asked)
                     (error "Refused"))))
          (slack-unread-refresh-threads)
          (should (= 4 (length asked))))))))

(ert-deftest slack-dispatch-test-replies-refresh-the-counts ()
  "A reply asks for the thread counts once a burst is over, when that is on."
  (slack-dispatch-test--with-teams
    (let ((reply (make-instance 'slack-user-message :ts (slack-test-ts 2)
                                :thread_ts (slack-test-ts 1)))
          (message (make-instance 'slack-user-message :ts (slack-test-ts 3)))
          (event (slack-create-message-event '(:type "message"))))
      (cl-letf (((symbol-function 'slack-event-update-buffer) #'ignore)
                ((symbol-function 'slack-event-notify) #'ignore)
                ((symbol-function 'slack-message-event-update-modeline) #'ignore))
        (let ((slack-unread-refresh-on-replies nil))
          (slack-event-update-ui event reply one)
          (should-not slack-unread--timer))
        (let ((slack-unread-refresh-on-replies t))
          (slack-event-update-ui event message one)
          (should-not slack-unread--timer)
          (slack-event-update-ui event reply one)
          (let ((first slack-unread--timer))
            (should (timerp first))
            (slack-event-update-ui event reply one)
            (should-not (memq first timer-list))
            (should (memq slack-unread--timer timer-list))))))))

(ert-deftest slack-dispatch-test-menu ()
  "The menu names the teams, and its filters are the unread one and one for each team."
  (slack-dispatch-test--with-teams
    (oset (oref two ws) connected nil)
    (should (equal (sort (split-string (slack-dispatch--header) " | ") #'string<)
                   '("other-team ○" "test-team ●")))
    (should (= 3 (length (slack-dispatch--filters nil))))
    (let ((asked nil) (setup nil))
      (cl-letf (((symbol-function 'slack-unread-refresh-threads) (lambda (teams) (push (length teams) asked)))
                ((symbol-function 'slack-unread-refresh-activity) (lambda (teams) (push (length teams) asked)))
                ((symbol-function 'transient-setup) (lambda (name &rest _) (setq setup name))))
        (slack-dispatch))
      (should (equal asked '(2 2)))
      (should (eq setup 'slack-dispatch)))
    (let ((redrawn 0))
      (cl-letf (((symbol-function 'transient--redisplay) (lambda () (cl-incf redrawn)))
                ((symbol-function 'run-at-time) (lambda (_time _repeat function) (funcall function))))
        (run-hooks 'slack-unread-change-hook)
        (should (= redrawn 0))
        (cl-letf (((symbol-value 'transient--showp) t)
                  ((symbol-value 'transient--prefix) (get 'slack-dispatch 'transient--prefix)))
          (run-hooks 'slack-unread-change-hook)
          (should (= redrawn 1)))))))

;;; slack-dispatch-test.el ends here
