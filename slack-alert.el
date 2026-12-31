;;; slack-alert.el --- the conversation of an alert  -*- lexical-binding: t; -*-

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

;; What an alert of a Slack message is about: its conversation, which is
;; the history of a room or one thread, and the link to its message.
;;
;; A conversation can keep a single notification
;; (`slack-alert-per-conversation'), and what shows notifications can
;; close one once its conversation is seen
;; (`slack-alert-shown-functions') and open its message when it is
;; clicked (`slack-alert-permalink').

;;; Code:

(require 'eieio)
(require 'dash)
(require 'slack-message)
(require 'slack-browse-url)

;; of the buffer classes, whose files need this one
(eieio-declare-slots room-id team-id thread-ts)

(defcustom slack-alert-per-conversation nil
  "Whether a new alert replaces the one of the same conversation.
A conversation is the history of a room, or one thread.  Each alert
then has its conversation as its :id, for the styles of `alert' that
replace a notification by its id."
  :type 'boolean
  :group 'slack)

(defcustom slack-alert-shown-functions nil
  "Functions called after each alert of a message, or of a deleted one.
They take two arguments, ID and SEEN-P.  ID names the conversation,
and is the alert's :id with `slack-alert-per-conversation'.  SEEN-P is
a function without arguments that returns non-nil while the
conversation is in the selected window of a focused frame."
  :type 'hook
  :group 'slack)

(defun slack-alert-thread-ts (message)
  "Return the timestamp of the thread MESSAGE replies to, or nil."
  (and (slack-thread-message-p message)
       (slack-thread-ts message)))

(defun slack-alert-id (team-id room-id thread-ts)
  "Return the name of a conversation of TEAM-ID.
It is the thread THREAD-TS of ROOM-ID, or the room's history when
THREAD-TS is nil."
  (string-join (delq nil (list "slack" team-id room-id thread-ts)) ":"))

(defun slack-alert--shows-p (buffer team-id room-id thread-ts)
  "Return non-nil when BUFFER shows a conversation of TEAM-ID.
ROOM-ID and THREAD-TS name it as in `slack-alert-id'."
  (let ((object (buffer-local-value 'slack-current-buffer buffer)))
    (and (eieio-object-p object)
         (object-of-class-p object (if thread-ts
                                       'slack-thread-message-buffer
                                     'slack-message-buffer))
         (or (null thread-ts)
             (equal (oref object thread-ts) thread-ts))
         (equal (oref object room-id) room-id)
         (equal (oref object team-id) team-id))))

(defun slack-alert-seen-p (team-id room-id thread-ts)
  "Return non-nil when a focused frame's selected window shows a conversation.
TEAM-ID, ROOM-ID and THREAD-TS name it as in `slack-alert-id'."
  (--some (and (memq (frame-focus-state it) '(t unknown))
               (slack-alert--shows-p (window-buffer (frame-selected-window it))
                                     team-id room-id thread-ts))
          (frame-list)))

(defun slack-alert-shown (team-id room-id thread-ts)
  "Run `slack-alert-shown-functions' for an alert of a conversation.
TEAM-ID, ROOM-ID and THREAD-TS name it as in `slack-alert-id'."
  (run-hook-with-args 'slack-alert-shown-functions
                      (slack-alert-id team-id room-id thread-ts)
                      (lambda () (slack-alert-seen-p team-id room-id thread-ts))))

(defun slack-alert-permalink (info)
  "Return the link to what the alert INFO reports, or nil for other alerts.
INFO is the plist `alert' gives its styles.  The link of a deleted
message leads to its thread or room."
  (when-let* (((eq (plist-get info :category) 'slack))
              (data (plist-get info :data))
              ((plist-get data :room-id)))
    (slack-browse-url-permalink data)))

(provide 'slack-alert)
;;; slack-alert.el ends here
