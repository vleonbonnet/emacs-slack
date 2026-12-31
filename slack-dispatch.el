;;; slack-dispatch.el --- a menu of Slack commands  -*- lexical-binding: t; -*-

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

;; `slack-dispatch' is a menu for the main commands, with the unread
;; rooms, direct messages, threads and activity of the teams next to
;; each.  Its filters restrict them to what is unread, and to one team.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'transient)
(require 'slack)
(require 'slack-unread)

(declare-function transient--redisplay "transient" ())

(defvar slack-dispatch--unread-only nil
  "Whether the commands of the menu show only what is unread.")

(defvar slack-dispatch--team-name nil
  "Name of the only team the commands of the menu use, or nil for all.")

;;; Teams and counts

(defun slack-dispatch--all-teams ()
  "Return the registered teams."
  (hash-table-values slack-teams-by-token))

(defun slack-dispatch--teams ()
  "Return the teams the filter lets through."
  (--filter (or (null slack-dispatch--team-name)
                (string= (oref it name) slack-dispatch--team-name))
            (slack-dispatch--all-teams)))

(defun slack-dispatch--reset-filters ()
  "Let everything through the filters again."
  (setq slack-dispatch--unread-only nil
        slack-dispatch--team-name nil))

(defun slack-dispatch--counts ()
  "Return a plist of the unread :rooms, :ims, :activity and :threads.
They cover the teams the filter lets through.  Muted rooms do not
count, and :ims holds the group messages too."
  (let ((rooms 0) (ims 0) (activity 0) (threads 0))
    (dolist (team (slack-dispatch--teams))
      (when-let* ((counts (oref team counts)))
        (cl-incf rooms (--count (and (oref it has-unreads)
                                     (let ((room (slack-room-find (oref it id) team)))
                                       (not (and room (slack-room-muted-p room team)))))
                                (oref counts channels)))
        (cl-incf ims (+ (--count (oref it has-unreads) (oref counts ims))
                        (--count (oref it has-unreads) (oref counts mpims))))
        (cl-incf activity (slack-unread-activity-count team))
        (cl-incf threads (slack-unread-thread-count team))))
    (list :rooms rooms :ims ims :activity activity :threads threads)))

(defun slack-dispatch--select-team (unread-count)
  "Return the team to show, asking only when there is a choice.
With the unread filter, the choice is among the teams for which
UNREAD-COUNT, called with a team, is positive, if there are any."
  (let ((teams (cond
                (slack-dispatch--team-name (slack-dispatch--teams))
                (slack-dispatch--unread-only
                 (--filter (> (funcall unread-count it) 0) (slack-dispatch--all-teams))))))
    (pcase teams
      ('nil (slack-team-select))
      (`(,team) team)
      (_ (slack-select-from-list
             ((--map (cons (oref it name) it) teams) "Select Team: "))))))

(defun slack-dispatch--redisplay ()
  "Draw the menu again if it is shown, such as when new counts arrive.
It is drawn from a timer: that takes more of `max-lisp-eval-depth' than
a process sentinel has left."
  (when (slack-dispatch--shown-p)
    (run-at-time 0 nil (lambda ()
                         (when (slack-dispatch--shown-p)
                           (transient--redisplay))))))

(defun slack-dispatch--shown-p ()
  "Return non-nil while the menu is shown."
  (and (bound-and-true-p transient--showp)
       (bound-and-true-p transient--prefix)
       (eq (oref transient--prefix command) 'slack-dispatch)))

(add-hook 'slack-unread-change-hook #'slack-dispatch--redisplay)

;;; Commands

(defun slack-dispatch--select-room (rooms-function prompt empty-message)
  "Ask with PROMPT for a room, and show it.
ROOMS-FUNCTION returns the candidates of a team.  Those of all teams
that the filter lets through are in one list, as in the counts.  Signal
a `user-error' with EMPTY-MESSAGE when there is none."
  (let ((rooms (--mapcat
                (slack-room-names
                 (funcall rooms-function it) it
                 (lambda (rooms) (-remove #'slack-room-hidden-p rooms))
                 (lambda (label room) (cons label (cons room it))))
                (slack-dispatch--teams))))
    (unless rooms
      (user-error "%s" empty-message))
    (slack-select-from-list (rooms prompt)
        (slack-room-display (car selected) (cdr selected)))))

(defun slack-dispatch--filter-rooms (rooms team)
  "Return those of the ROOMS of TEAM that the unread filter lets through."
  (if slack-dispatch--unread-only
      (--filter (and (slack-room-has-unread-p it team)
                     (not (slack-room-muted-p it team)))
                rooms)
    rooms))

(defun slack-dispatch-rooms ()
  "Show a channel or private group, chosen among those the filters let through."
  (interactive)
  (unwind-protect
      (slack-dispatch--select-room
       (lambda (team)
         (slack-dispatch--filter-rooms
          (append (-remove #'slack-mpim-p (slack-team-channels team))
                  (slack-team-groups team))
          team))
       "Select Channel: "
       (if slack-dispatch--unread-only "No unread rooms" "No rooms"))
    (slack-dispatch--reset-filters)))

(defun slack-dispatch-ims ()
  "Show a direct or group message, chosen among those the filters let through."
  (interactive)
  (unwind-protect
      (slack-dispatch--select-room
       (lambda (team)
         (slack-dispatch--filter-rooms
          (-filter #'slack-room-open-p
                   (append (slack-team-ims team)
                           ;; Slack keeps group messages with the channels
                           (-filter #'slack-mpim-p (slack-team-channels team))))
          team))
       "Select DM: "
       (if slack-dispatch--unread-only "No unread DMs" "No DMs"))
    (slack-dispatch--reset-filters)))

(defun slack-dispatch-threads ()
  "Show the threads the user follows, only the unread ones with that filter."
  (interactive)
  (unwind-protect
      (slack-all-threads (slack-dispatch--select-team #'slack-unread-thread-count)
                         slack-dispatch--unread-only)
    (slack-dispatch--reset-filters)))

(defun slack-dispatch-activity ()
  "Show the activity feed, only its unread items with that filter."
  (interactive)
  (unwind-protect
      (slack-activity-feed--fetch-and-display
       (slack-dispatch--select-team #'slack-unread-activity-count)
       (if slack-dispatch--unread-only 'unreads slack-activity-feed-default-view)
       (and slack-dispatch--unread-only "No unread activity"))
    (slack-dispatch--reset-filters)))

(defun slack-dispatch-start ()
  "Start the teams that the filter lets through."
  (interactive)
  (mapc #'slack-start (slack-dispatch--teams)))

;;; The menu

(defun slack-dispatch--header ()
  "Return the names of the teams, with whether each is connected."
  (let ((teams (slack-dispatch--all-teams)))
    (if (null teams)
        (propertize "Slack (not connected)" 'face 'warning)
      (mapconcat (lambda (team)
                   (let ((connected (and (slot-boundp team 'ws)
                                         (oref team ws)
                                         (oref (oref team ws) connected))))
                     (concat (propertize (oref team name) 'face (if connected 'success 'error))
                             (if connected " ●" " ○"))))
                 teams " | "))))

(defun slack-dispatch--description (label key &optional quiet)
  "Return LABEL followed by the unread count KEY of `slack-dispatch--counts'.
LABEL stands out while a filter is on, and the count when it is not 0
unless QUIET is non-nil, for a count that the modeline leaves out."
  (let ((count (plist-get (slack-dispatch--counts) key)))
    (concat (if (or slack-dispatch--unread-only slack-dispatch--team-name)
                (propertize label 'face 'warning)
              label)
            " "
            (if (and (> count 0) (not quiet))
                (propertize (format "(%d)" count) 'face 'warning)
              (format "(%d)" count)))))

(defun slack-dispatch--toggle-unread ()
  "Turn the filter for unread items on or off."
  (interactive)
  (setq slack-dispatch--unread-only (not slack-dispatch--unread-only)))

(defun slack-dispatch--filters (_children)
  "Return the filters of the menu: unread items, and each of the teams."
  (transient-parse-suffixes
   'slack-dispatch
   (cons (list "u" "Unread" 'slack-dispatch--toggle-unread
               :transient t
               :description (lambda ()
                              (if slack-dispatch--unread-only
                                  (propertize "Unread" 'face 'warning)
                                "Unread")))
         (--map (let ((key (char-to-string (car it)))
                      (name (oref (cdr it) name)))
                  (list key name
                        (lambda ()
                          (interactive)
                          (setq slack-dispatch--team-name
                                (unless (equal slack-dispatch--team-name name) name)))
                        :transient t
                        :description (lambda ()
                                       (if (equal slack-dispatch--team-name name)
                                           (propertize name 'face 'warning)
                                         name))))
                (-zip-pair (string-to-list "1234567890") (slack-dispatch--all-teams))))))

(defun slack-dispatch--message-buffer-p ()
  "Return non-nil in a buffer that shows messages."
  (derived-mode-p 'slack-message-buffer-mode
                  'slack-thread-message-buffer-mode
                  'slack-all-threads-buffer-mode))

;;;###autoload (autoload 'slack-dispatch "slack-dispatch" nil t)
(transient-define-prefix slack-dispatch ()
  "Show a menu of Slack commands, with the unread counts.
The counts of threads and activity are asked for first; the menu is
drawn again when they arrive."
  [:description slack-dispatch--header
   ["Browse"
    ("r" slack-dispatch-rooms
     :description (lambda () (slack-dispatch--description "Rooms" :rooms)))
    ("d" slack-dispatch-ims
     :description (lambda () (slack-dispatch--description "DMs" :ims)))
    ("t" slack-dispatch-threads
     :description (lambda () (slack-dispatch--description "Threads" :threads)))
    ("a" slack-dispatch-activity
     :description (lambda () (slack-dispatch--description "Activity" :activity t)))
    ("*" "Starred" slack-stars-list)
    ("s" "Search" slack-search-from-messages)]
   ["Team"
    ("S" "Start" slack-dispatch-start)
    ("k" "Stop" slack-stop)
    ("U" "Set status" slack-user-set-status)
    ("g" "Refresh rooms" slack-conversations-list-update-quick)]
   [:description (lambda () (propertize "Filters" 'face 'transient-heading))
    :class transient-column
    :setup-children slack-dispatch--filters
    :pad-keys t]
   ["Message"
    :if slack-dispatch--message-buffer-p
    (":" "Add reaction" slack-message-add-reaction)
    ;; a thread buffer already shows its thread
    ("'" "Open thread" slack-thread-show-or-create
     :if-not-derived slack-thread-message-buffer-mode)
    ;; only a conversation or a thread can be marked as read
    (">" "Mark read" slack-buffer-mark-read
     :if-not-derived slack-all-threads-buffer-mode)]]
  (interactive)
  (slack-unread-refresh-threads (slack-dispatch--teams))
  (slack-unread-refresh-activity (slack-dispatch--teams))
  (transient-setup 'slack-dispatch))

(provide 'slack-dispatch)
;;; slack-dispatch.el ends here
