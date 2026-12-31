;;; slack-deleted-message.el --- keep deleted messages in view  -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Valentin Leon

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; With `slack-keep-deleted-messages', a message deleted while it is
;; loaded stays where it was, struck through, with the time of its
;; deletion.
;;
;; Slack no longer serves it, and opening a conversation without a
;; buffer clears the room and fetches its history again, as a thread
;; buffer does its replies.  So deleted messages are also kept here, for
;; the session, and every fetch that covers one puts it back.  A fetch
;; of history covers what lies within its block, and the newest page
;; also what comes after it, since that page reaches the present.

;;; Code:

(require 'cl-lib)
(require 'dash)
(require 'eieio)
(require 'slack-util)
(require 'slack-room)
(require 'slack-message)

(defvar slack-deleted-messages (make-hash-table :test 'equal)
  "Messages deleted in this session, by the id of their room.")

(defun slack-deleted-message-keep (room message payload)
  "Mark MESSAGE of ROOM deleted as the event PAYLOAD tells, and keep it."
  (oset message deleted-at (or (plist-get payload :event_ts)
                               (plist-get payload :ts)))
  (cl-pushnew message (gethash (oref room id) slack-deleted-messages)
              :test (lambda (a b) (equal (slack-ts a) (slack-ts b)))))

(defun slack-deleted-message--insert (room messages)
  "Put the deleted MESSAGES back in the store of ROOM."
  (--each messages
    (puthash (slack-ts it) it (oref room messages)))
  (oset room message-ids
        (-sort #'string< (-union (mapcar #'slack-ts messages)
                                 (oref room message-ids)))))

(defun slack-deleted-message-restore (room lo hi newest)
  "Put back in ROOM its deleted messages in the block from LO to HI just fetched.
NEWEST means that the block reaches the present, so it takes later
ones too.  LO and HI are nil when it brought no message."
  (-when-let (restored
              (--filter (let ((ts (slack-ts it)))
                          (and (not (slack-room-find-message room ts))
                               (or (and lo hi
                                        (not (string< ts lo))
                                        (not (string< hi ts)))
                                   (and newest
                                        (or (null hi) (string< hi ts))))))
                        (gethash (oref room id) slack-deleted-messages)))
    (slack-deleted-message--insert room restored)
    (when newest
      (let* ((stamps (-sort #'string< (mapcar #'slack-ts restored)))
             (last (-last-item stamps)))
        (when (or (null hi) (string< hi last))
          (slack-room-add-range room (or lo (car stamps)) last))))))

(defun slack-deleted-message-restore-replies (room root)
  "Put back among the replies of ROOT, in ROOM, the deleted ones they cover.
Replies load from the root on, so they cover those up to the last one
loaded, and those after it once the thread has no newer reply."
  (let ((thread-ts (slack-ts root))
        (replies (oref root replies)))
    (-when-let (deleted (--filter (and (equal (slack-thread-ts it) thread-ts)
                                       (not (member (slack-ts it) replies)))
                                  (gethash (oref room id) slack-deleted-messages)))
      (let* ((last (-last-item replies))
             (newest (-last-item (-sort #'string< (append (mapcar #'slack-ts deleted)
                                                          replies))))
             (latest (oref root latest-reply))
             (complete (or (slack-string-blankp latest)
                           (not (string< newest latest)))))
        (-when-let (restored (--filter (or complete
                                           (and last
                                                (not (string< last (slack-ts it)))))
                                       deleted))
          (slack-deleted-message--insert room restored)
          (oset root replies (-sort #'string< (append (mapcar #'slack-ts restored)
                                                      replies))))))))

(provide 'slack-deleted-message)
;;; slack-deleted-message.el ends here
