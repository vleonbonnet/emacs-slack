;;; slack-unread.el --- count unread threads and activity  -*- lexical-binding: t; -*-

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

;; Slack pushes the unread state of channels, but not that of the
;; threads a user follows, nor of the activity feed.  This file asks for
;; those two and keeps the answers of each team, for the dispatch menu
;; and for modelines.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'slack-util)
(require 'slack-team)
(require 'slack-log)
(require 'slack-modeline)
(require 'slack-all-threads-buffer)
(require 'slack-activity-feed-buffer)

(defcustom slack-unread-refresh-on-replies nil
  "Whether a reply in any thread makes Slack be asked for the unread counts.
Only the teams with `:modeline-enabled' are asked, once for a burst of
replies, see `slack-unread-refresh-delay'."
  :type 'boolean
  :group 'slack)

(defcustom slack-unread-refresh-delay 5
  "Seconds without a new reply before the thread counts are asked for."
  :type 'natnum
  :group 'slack)

(defvar slack-unread-change-hook nil
  "Hook run after new counts of threads or activity arrived.")

(defvar slack-unread--threads (make-hash-table :test 'equal)
  "Unread replies in the threads the user follows, by team ID.")

(defvar slack-unread--activity (make-hash-table :test 'equal)
  "Unread items of the activity feed, by team ID.")

(defvar slack-unread--timer nil
  "Timer of the refresh that a reply asked for, or nil.")

(defun slack-unread-thread-count (team)
  "Return the unread replies of TEAM in the threads the user follows.
These are the threads the user started, answered, was mentioned in or
follows, in any channel.  Before the first refresh, return the count
known from the last list of threads."
  (or (gethash (oref team id) slack-unread--threads)
      (if (slot-boundp team 'threads)
          (oref (oref team threads) total-unread-replies)
        0)))

(defun slack-unread-activity-count (team)
  "Return the unread items in the activity feed of TEAM.
That is 0 before the first refresh.  These are not the mentions that
the counts of channels hold.  The feed comes in pages, so this counts
no more than one page of items."
  (gethash (oref team id) slack-unread--activity 0))

(defun slack-unread--ask (teams request)
  "Call REQUEST with each of TEAMS that can answer.
A team that is not connected, or not shown in the modeline, may have a
token this refuses.  Asking it would only fill the log with errors."
  (dolist (team teams)
    (when (and (slack-team-connectedp team)
               (slack-team-modeline-enabledp team))
      (condition-case err
          (funcall request team)
        (error (slack-log (format "Unread counts not refreshed: %s" (error-message-string err))
                          team :level 'error))))))

(defun slack-unread--store (table team count)
  "Keep COUNT for TEAM in TABLE, and show it."
  (puthash (oref team id) count table)
  (slack-update-modeline)
  (run-hooks 'slack-unread-change-hook))

(defun slack-unread-refresh-threads (&optional teams)
  "Ask Slack for the unread replies of TEAMS, all of them by default."
  (slack-unread--ask
   (or teams (hash-table-values slack-teams-by-token))
   (lambda (team)
     (slack-subscriptions-thread-get-view
      team nil
      (lambda (unread-replies new-threads _threads _has-more)
        (oset (oref team threads) total-unread-replies (or unread-replies 0))
        (oset (oref team threads) new-threads-count (or new-threads 0))
        (slack-unread--store slack-unread--threads team (or unread-replies 0)))))))

(defun slack-unread-refresh-activity (&optional teams)
  "Ask Slack for the unread activity of TEAMS, all of them by default."
  (slack-unread--ask
   (or teams (hash-table-values slack-teams-by-token))
   (lambda (team)
     (slack-activity-feed-request
      team
      :view 'unreads
      :after-success
      (lambda (data)
        (slack-unread--store
         slack-unread--activity team
         (--count (oref (slack-activity-feed--parse-item it) is-unread)
                  (append (plist-get data :items) nil))))))))

(defun slack-unread-refresh-threads-soon ()
  "Ask for the unread replies once `slack-unread-refresh-delay' has passed.
Another call before that starts the delay again."
  (when (timerp slack-unread--timer)
    (cancel-timer slack-unread--timer))
  (setq slack-unread--timer
        (run-with-timer slack-unread-refresh-delay nil
                        (lambda ()
                          (setq slack-unread--timer nil)
                          (slack-unread-refresh-threads)))))

(defun slack-unread-note-message (message)
  "Refresh the thread counts soon when MESSAGE, just received, is in a thread."
  (when (and slack-unread-refresh-on-replies
             message
             (oref message thread-ts))
    (slack-unread-refresh-threads-soon)))

(provide 'slack-unread)
;;; slack-unread.el ends here
