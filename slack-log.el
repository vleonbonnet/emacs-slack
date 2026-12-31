;;; slack-log.el ---                                 -*- lexical-binding: t; -*-

;; Copyright (C) 2018

;; Author:  <yuya373@archlinux>
;; Keywords:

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

;;

;;; Code:
(require 'slack-util)
(require 'slack-team)
(require 'slack-team-ws)

(defvar slack-buffer-function)
(declare-function slack-room-name "slack-room" (room team))

(defconst slack-log-levels
  '(;; debugging
    (trace . 40) (debug . 30)
    ;; information
    (info . 20)
    ;; errors
    (warn . 10) (error . 0))
  "Named logging levels.")

(defcustom slack-log-level 'info
  "Used in `slack-message-logger'.
One of 'info, 'debug"
  :type '(choice (const trace)
                 (const debug)
                 (const info)
                 (const warn)
                 (const error))
  :group 'slack)

(defcustom slack-log-time-format
  "[%Y-%m-%d %H:%M:%S]"
  "Time format for log."
  :type 'string
  :group 'slack)

(defcustom slack-log-logger
  nil
  "Function to log messages to another place than slack-log-buffer."
  :type 'function
  :group 'slack
  :options (list 'slack-message-logger))



(defcustom slack-log-hide-buffers nil
  "Whether the log buffers have names that buffer lists leave out.
`slack-log-open-buffer' and `slack-log-open-event-buffer' still open
them."
  :type 'boolean
  :group 'slack)

(defcustom slack-log-entry-max nil
  "Characters of a log entry to keep, or nil to keep it whole.
A failed request logs its whole response, which can be megabytes."
  :type '(choice (const :tag "Whole entries" nil) natnum)
  :group 'slack)

(defcustom slack-log-buffer-max nil
  "Characters the log buffer of a team keeps, its newest whole lines.
When nil, the buffer grows without limit."
  :type '(choice (const :tag "No limit" nil) natnum)
  :group 'slack)

(defcustom slack-log-mark-requests nil
  "Whether to log what marks a conversation as read, and where from.
The entries go to the buffer *slack-mark-log*, with the commands and
the calls that led there, to find why a room is marked as read that
the user did not look at."
  :type 'boolean
  :group 'slack)

(defun slack-log-level-to-int (level)
  (let ((cell (cl-assoc level slack-log-levels)))
    (if cell (cdr cell)
      20)))

(defun slack-log--should-log? (level)
  (declare (indent 1))
  (let ((user-level (slack-log-level-to-int slack-log-level))
        (current-level (slack-log-level-to-int level)))
    (<= current-level user-level)))

(defun slack-message-logger (message level team)
  "Display MESSAGE with LEVEL using `message'."
  (when (slack-log--should-log? level)
    (message "%s [%s] [%s] %s"
             (format-time-string slack-log-time-format)
             level
             (slack-team-name team)
             message)))

(cl-defun slack-log (msg team &key
                         (logger slack-log-logger)
                         (level 'debug))
  "LEVEL is one of 'trace, 'debug, 'info, 'warn, 'error"
  (when (and slack-log-entry-max
             (stringp msg)
             (> (length msg) slack-log-entry-max))
    (setq msg (format "%s… [%d more characters]"
                      (substring msg 0 slack-log-entry-max)
                      (- (length msg) slack-log-entry-max))))
  (when (functionp logger)
    (funcall logger msg level team))
  (when (slack-log--should-log? level)
    (let ((log (format "%s [%s] %s - %s"
                       (format-time-string slack-log-time-format)
                       level
                       msg
                       (slack-team-name team)))
          (buf (get-buffer-create (slack-log-buffer-name team))))
      (with-current-buffer buf
        (let ((inhibit-read-only t))
          (save-excursion
            (goto-char (point-max))
            (insert log)
            (insert "\n")
            (when (and slack-log-buffer-max
                       (> (buffer-size) slack-log-buffer-max))
              (goto-char (- (point-max) slack-log-buffer-max))
              (delete-region (point-min) (line-beginning-position 2)))))))))

(defun slack-log-mark-request (room team ts)
  "Log that ROOM of TEAM is about to be marked as read up to TS."
  (let ((calls nil))
    (mapbacktrace (lambda (_evaluated function _arguments _flags)
                    (push (cond ((symbolp function) function)
                                ((consp function) (car function))
                                (t (type-of function)))
                          calls)))
    (with-current-buffer (get-buffer-create "*slack-mark-log*")
      (buffer-disable-undo)
      (goto-char (point-max))
      (insert (format "[%s] %s: %s (%s) up to %s, from a timer: %s\n  command %S, before it %S\n  calls %S\n\n"
                      (format-time-string "%F %T.%3N")
                      (slack-team-name team)
                      (ignore-errors (slack-room-name room team))
                      (oref room id)
                      ts
                      (if (memq 'timer-event-handler calls) "yes" "no")
                      this-command last-command
                      (cdr (memq 'slack-log-mark-request (nreverse calls))))))))

(defun slack-log-buffer-name (team)
  (format "%s*slack-log: %s*"
          (if slack-log-hide-buffers " " "")
          (slack-team-name team)))

(defun slack-log-set-level (level)
  "Set `slack-log-level' to LEVEL."
  (interactive
   (list (intern (completing-read "Level:" slack-log-levels))))
  (setq slack-log-level level))

(defun slack-log-open-buffer ()
  (interactive)
  (let ((team (slack-team-select t t)))
    (funcall slack-buffer-function (get-buffer-create (slack-log-buffer-name team)))))

(defun slack-event-log-buffer-name (team)
  (format "%s*slack-event-log: %s*"
          (if slack-log-hide-buffers " " "")
          (slack-team-name team)))

(defun slack-log-websocket-payload (payload team &optional out)
  (let* ((bufname (slack-event-log-buffer-name team))
         (buf (get-buffer-create bufname)))
    (when buf
      (with-current-buffer buf
        ;; every event is inserted once and never edited
        (buffer-disable-undo)
        (setq buffer-read-only nil)
        (save-excursion
          (goto-char (point-max))
          (insert (format "[%s] [%s] %S\n"
                          (if out "Outgoing" "Incoming")
                          (format-time-string "%Y-%m-%d %H:%M:%S")
                          payload)))
        (setq buffer-read-only t)))))

(defun slack-log-open-websocket-buffer ()
  (interactive)
  (if websocket-debug
      (progn
        (let* ((team (slack-team-select t t))
               (websocket (and (slot-boundp team 'ws)
                               (oref (oref team ws) conn))))
          (if websocket
              (funcall slack-buffer-function
                       (websocket-get-debug-buffer-create websocket))
            (error "Websocket is not connected"))))
    (error "`websocket-debug` is not t")))

(defun slack-log-open-event-buffer ()
  (interactive)
  (let* ((team (slack-team-select t t))
         (bufname (slack-event-log-buffer-name team))
         (buf (get-buffer bufname)))
    (if buf
        (funcall slack-buffer-function buf)
      (error "No Event Log Buffer"))))

(provide 'slack-log)
;;; slack-log.el ends here
