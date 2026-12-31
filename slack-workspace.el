;;; slack-workspace.el --- register the workspaces of an option  -*- lexical-binding: t; -*-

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

;; `slack-workspaces' lists workspaces with where their credentials are
;; and how to register them, and `slack-register-workspaces' registers
;; them.  Doing it again is safe: a team whose credentials did not
;; change keeps its connection, its buffers and all it fetched.  A team
;; that is replaced is retired first, or its timers would connect the
;; new team, which has the same id.

;;; Code:

(require 'cl-lib)
(require 'eieio)
(require 'map)
(require 'dash)
(require 's)
(require 'slack-util)
(require 'slack-team)
(require 'slack-team-ws)
(require 'slack-request)
(require 'slack-websocket)

(declare-function slack-register-team "slack" (&rest plist))
(declare-function slack-start "slack" (&optional team))
(autoload 'slack-pass-credentials "slack-pass")

(defcustom slack-workspaces nil
  "Workspaces for `slack-register-workspaces', each a list (NAME . PLIST).
NAME is the workspace's name.  PLIST may hold:
:team-id     the workspace's team id, such as \"T99999\".  A refresh of
             its credentials needs it, and a link finds the workspace
             by it before the workspace ever connected.
:domain      its subdomain of slack.com, also for links.
:settings    options of `slack-register-team', which win over
             `slack-workspace-settings'.
:entry       and any other key `slack-workspace-credentials-function'
             reads."
  :type '(alist :key-type string :value-type plist)
  :group 'slack)

(defcustom slack-workspace-settings nil
  "Options of `slack-register-team' for every workspace of `slack-workspaces'."
  :type 'plist
  :group 'slack)

(defcustom slack-workspace-credentials-function #'slack-pass-credentials
  "Function that reads the credentials of a workspace.
It is called with an element of `slack-workspaces' and returns a
plist of :token, :enterprise-token and :cookie."
  :type 'function
  :group 'slack)

(defun slack-workspace-team (name)
  "Return the registered team of the workspace NAME of `slack-workspaces'.
Once connected, a team takes the name Slack gives it, so look for its
team id first."
  (let ((id (plist-get (cdr (assoc name slack-workspaces)) :team-id)))
    (or (and id (slack-team-find id))
        (--find (string-equal-ignore-case (oref it name) name)
                (hash-table-values slack-teams-by-token)))))

(defun slack-workspace-kill-buffers (team-id)
  "Kill every Slack buffer of the team with TEAM-ID.
History is only fetched for a room without a buffer, so a buffer that
outlives its team would show again without what arrived meanwhile."
  (dolist (buffer (buffer-list))
    (when (buffer-live-p buffer)
      (with-current-buffer buffer
        (when-let* ((object (bound-and-true-p slack-current-buffer))
                    ((slot-exists-p object 'team-id))
                    ((slot-boundp object 'team-id))
                    ((equal (oref object team-id) team-id)))
          (kill-buffer buffer))))))

(defun slack-workspace--instance-p (object class)
  "Return non-nil when OBJECT, any value, is an instance of CLASS."
  (and (eieio-object-p object)
       (object-of-class-p object class)))

(defun slack-workspace--values (object)
  "Return what the slots of OBJECT hold, without their names.
An object made before its class changed keeps its values in the old
order, so reading its slots by name can give the value of another."
  (cl-loop for i from 1 below (length object)
           collect (aref object i)))

(defun slack-workspace--retire (team)
  "Close TEAM for good, with its timers and requests, and forget it."
  (let ((id (ignore-errors (oref team id))))
    (when id
      (slack-workspace-kill-buffers id))
    (dolist (value (slack-workspace--values team))
      (cond
       ((timerp value)
        (cancel-timer value))
       ((slack-workspace--instance-p value 'slack-team-ws)
        (condition-case err
            (slack-ws--close value team t)
          (error (message "Slack: closing the old connection of %s failed: %s"
                          (oref team name) (error-message-string err))))
        ;; closing leaves the timer that waits for a connection
        (dolist (timer (-filter #'timerp (slack-workspace--values value)))
          (cancel-timer timer)))
       ;; the answer to a pending authorization would open a websocket
       ((and (slack-workspace--instance-p value 'slack-request-request)
             (oref value response)
             (slack-request-pending-p value))
        (request-abort (oref value response)))))
    (when id
      (when-let* ((timer (gethash id slack-presence-timers)))
        (cancel-timer timer)
        (remhash id slack-presence-timers))
      (remhash id slack-tokens-by-id))
    (when (eq slack-current-team team)
      (setq slack-current-team nil))
    (maphash (lambda (token registered)
               (when (eq registered team)
                 (remhash token slack-teams-by-token)))
             (copy-hash-table slack-teams-by-token))))

(defun slack-workspace--apply-settings (team settings)
  "Give TEAM the SETTINGS, a plist of `slack-register-team' options."
  (cl-loop for (key value) on settings by #'cddr
           for slot = (intern (s-chop-prefix ":" (symbol-name key)))
           do (cond ((eq key :default)
                     (when value
                       (setq slack-current-team team)))
                    ((slot-exists-p team slot)
                     (eieio-oset team slot value)))))

(defun slack-register-workspace (name &optional replace)
  "Register the workspace NAME of `slack-workspaces', and return its team.
A team already registered with the same credentials stays, with its
connection and buffers, and only takes the settings.  Other
credentials replace the team, and so does REPLACE."
  (let* ((workspace (or (assoc name slack-workspaces)
                        (error "No workspace %s in `slack-workspaces'" name)))
         (id (plist-get (cdr workspace) :team-id))
         (credentials (funcall slack-workspace-credentials-function workspace))
         (settings (map-merge 'plist
                              ;; a refresh needs the id before the first connection
                              (and id (list :id id))
                              slack-workspace-settings
                              (plist-get (cdr workspace) :settings)))
         (team (slack-workspace-team name)))
    (if (and team
             (not replace)
             (slot-boundp team 'ws)
             (slack-workspace--instance-p (oref team ws) 'slack-team-ws)
             (equal (oref team token) (plist-get credentials :token))
             (equal (oref team enterprise-token) (plist-get credentials :enterprise-token))
             (equal (oref team cookie) (plist-get credentials :cookie)))
        (slack-workspace--apply-settings team settings)
      (when team
        (slack-workspace--retire team))
      (when id
        (slack-workspace-kill-buffers id))
      (apply #'slack-register-team
             :name name
             :token (plist-get credentials :token)
             :enterprise-token (plist-get credentials :enterprise-token)
             :cookie (plist-get credentials :cookie)
             settings))
    (slack-workspace-team name)))

;;;###autoload
(defun slack-register-workspaces ()
  "Register every workspace of `slack-workspaces'.
One that fails, or whose password prompt is quit, is reported and
does not stop the others."
  (interactive)
  (dolist (name (mapcar #'car slack-workspaces))
    (condition-case err
        (slack-register-workspace name)
      (quit
       (message "Slack: skipped workspace %s" name))
      (error
       (display-warning 'slack (format "Workspace %s not registered: %s"
                                       name (error-message-string err)))))))

(defun slack-rebuild-teams (&optional _types)
  "Replace the team of each registered workspace by a fresh one.
Run this when an update changed the slots of a class: objects made
before it then read the wrong ones.  A fresh team fetches its rooms,
users and messages anew, and starts when the old one was connected or
connecting.  Once every workspace was tried, signal an error naming
those that failed."
  (interactive)
  (let (failures)
    (dolist (name (mapcar #'car slack-workspaces))
      (when-let* ((team (slack-workspace-team name)))
        (let ((active (condition-case nil
                          (slack-team-connection-state team)
                        (error t))))
          (condition-case err
              (let ((fresh (slack-register-workspace name t)))
                (when (and active fresh)
                  (slack-start fresh)))
            (error
             (push (format "%s: %s" name (error-message-string err)) failures))))))
    (when failures
      (error "Rebuilding Slack teams failed for %s"
             (string-join (nreverse failures) "; ")))))

(provide 'slack-workspace)
;;; slack-workspace.el ends here
