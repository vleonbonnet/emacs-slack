;;; slack-deleted-message-test.el --- tests for deleted messages -*- lexical-binding: t; -*-

;; The room, its buffers and the workspace are stubbed: nothing is redrawn.

(require 'ert)
(require 'slack)
(require 'slack-deleted-message)

(defun slack-deleted-message-test--message (ts &optional thread-ts)
  "A message at TS, in thread THREAD-TS when given."
  (make-instance 'slack-user-message :ts ts :thread_ts thread-ts :user "U11111" :text ts))

(defmacro slack-deleted-message-test--with-room (&rest body)
  "Run BODY with `team', its channel `room', and no deletion kept yet."
  (declare (indent 0) (debug t))
  `(let ((slack-deleted-messages (make-hash-table :test 'equal))
         (slack-keep-deleted-messages t)
         (team (slack-create-team '(:name "Test" :token "xoxc-test" :id "T99999")))
         (room (make-instance 'slack-channel :id "C11111")))
     (slack-room-clear-messages room)
     ,@body))

(defun slack-deleted-message-test--delete (room message)
  "Keep MESSAGE of ROOM as deleted, as Slack's event does."
  (slack-deleted-message-keep room message (list :event_ts "1730189999.000100")))

(defun slack-deleted-message-test--deletion (room team messages)
  "Delete MESSAGES of ROOM in TEAM; return what happened to its buffers.
Each element is (CHANGE BUFFER-CLASS TS), oldest change first."
  (let ((changes nil))
    (cl-letf (((symbol-function 'slack-room-find) (lambda (&rest _) room))
              ((symbol-function 'slack-message-visible-p)
               (lambda (message _team) (equal (slack-ts message) (slack-thread-ts message))))
              ((symbol-function 'slack-buffer-find) (lambda (class &rest _) class))
              ((symbol-function 'slack-buffer-replace)
               (lambda (class message) (push (list 'redrawn class (slack-ts message)) changes)))
              ((symbol-function 'slack-buffer-message-delete)
               (lambda (class ts) (push (list 'removed class ts) changes))))
      (--each messages
        (let ((event (slack-create-message-event
                      (list :type "message" :subtype "message_deleted" :channel "C11111"
                            :deleted_ts (slack-ts it) :event_ts "1730182800.000200"))))
          (should (eq (slack-event-find-message event team) it))
          (slack-event-save-message event it team)
          (slack-event-update-buffer event it team))))
    (nreverse changes)))

(ert-deftest slack-deleted-message-test-kept-and-redrawn ()
  "A deleted message stays in its room, marked, and is redrawn where it shows."
  (slack-deleted-message-test--with-room
    (let ((top (slack-deleted-message-test--message "1730182600.000100" "1730182600.000100"))
          (reply (slack-deleted-message-test--message "1730182700.000100" "1730182600.000100")))
      (slack-room-set-messages room (list top reply) team)
      (should (equal (slack-deleted-message-test--deletion room team (list top reply))
                     '((redrawn slack-message-buffer "1730182600.000100")
                       (redrawn slack-thread-message-buffer "1730182700.000100"))))
      (--each (list top reply)
        (should (eq (slack-room-find-message room (slack-ts it)) it))
        (should (equal (oref it deleted-at) "1730182800.000200")))
      (should (= 2 (length (gethash "C11111" slack-deleted-messages)))))))

(ert-deftest slack-deleted-message-test-removed-by-default ()
  "Without the option a deleted message leaves its room and buffers."
  (slack-deleted-message-test--with-room
    (let ((slack-keep-deleted-messages nil)
          (top (slack-deleted-message-test--message "1730182600.000100" "1730182600.000100")))
      (slack-room-set-messages room (list top) team)
      (should (equal (slack-deleted-message-test--deletion room team (list top))
                     '((removed slack-message-buffer "1730182600.000100"))))
      (should-not (slack-room-find-message room "1730182600.000100"))
      (should (hash-table-empty-p slack-deleted-messages)))))

(ert-deftest slack-deleted-message-test-history-fetch ()
  "A fetch covering a deleted message puts it back; the newest page takes later ones."
  (slack-deleted-message-test--with-room
    (let ((first (slack-deleted-message-test--message "1730182100.000100"))
          (middle (slack-deleted-message-test--message "1730182200.000100"))
          (last (slack-deleted-message-test--message "1730182300.000100"))
          (newest (slack-deleted-message-test--message "1730182400.000100")))
      (slack-deleted-message-test--delete room middle)
      (slack-deleted-message-test--delete room newest)
      ;; an older page, as loading more fetches: the block ends below the newest
      (slack-room-set-messages room (list first last) team)
      (slack-room-record-fetched-range room (list first last) :latest "1730182350.000100")
      (should (eq (slack-room-find-message room "1730182200.000100") middle))
      (should-not (slack-room-find-message room "1730182400.000100"))
      (should (equal (slack-room-ranges room) '(("1730182100.000100" . "1730182350.000100"))))
      ;; opening the conversation afresh: the newest page reaches the present
      (slack-room-clear-messages room)
      (slack-room-set-messages room (list first last) team)
      (slack-room-record-fetched-range room (list first last))
      (should (eq (slack-room-find-message room "1730182200.000100") middle))
      (should (eq (slack-room-find-message room "1730182400.000100") newest))
      (should (equal (oref room message-ids) (mapcar #'slack-ts (list first middle last newest))))
      (should (equal (slack-room-ranges room) '(("1730182100.000100" . "1730182400.000100"))))
      ;; a conversation left with only deleted messages
      (slack-room-clear-messages room)
      (slack-room-record-fetched-range room nil :reached-start t)
      (should (equal (oref room message-ids) (mapcar #'slack-ts (list middle newest)))))))

(ert-deftest slack-deleted-message-test-thread-replies ()
  "Fetched replies put back the deleted ones they cover."
  (slack-deleted-message-test--with-room
    (let ((root (slack-deleted-message-test--message "1730182100.000100" "1730182100.000100"))
          (early (slack-deleted-message-test--message "1730182150.000100" "1730182100.000100"))
          (kept (slack-deleted-message-test--message "1730182200.000100" "1730182100.000100"))
          (late (slack-deleted-message-test--message "1730182300.000100" "1730182100.000100")))
      (slack-room-set-messages room (list root) team)
      (slack-deleted-message-test--delete room early)
      (slack-deleted-message-test--delete room late)
      ;; Slack still holds a newer reply than those loaded
      (oset root latest-reply "1730182400.000100")
      (slack-message-set-replies room "1730182100.000100" (list root kept))
      (should (equal (oref root replies) '("1730182150.000100" "1730182200.000100")))
      (should (eq (slack-room-find-message room "1730182150.000100") early))
      ;; every reply is loaded: the latest Slack knows is the one kept
      (oset root latest-reply "1730182200.000100")
      (slack-message-set-replies room "1730182100.000100" (list root kept))
      (should (equal (oref root replies)
                     '("1730182150.000100" "1730182200.000100" "1730182300.000100")))
      (should (eq (slack-room-find-message room "1730182300.000100") late)))))

;;; slack-deleted-message-test.el ends here
