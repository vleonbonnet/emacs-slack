;;; slack-browse-url.el --- open Slack links followed anywhere in emacs-slack  -*- lexical-binding: t; -*-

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

;; `slack-browse-url-mode' opens in emacs-slack the Slack links followed
;; anywhere in Emacs: in mail, Org, chats or Slack messages.  It uses
;; `browse-url-handlers', and loads and starts emacs-slack on the first
;; link.
;;
;; A link of a workspace that is not connected starts it and opens once
;; it connects.  Its workspace is found by the team id or domain a team
;; learns on connecting, and before that by `slack-workspaces'.  A link
;; naming no known workspace, such as an enterprise grid permalink, opens
;; in any connected one, where emacs-slack finds the channel.  What
;; emacs-slack cannot open goes to the external browser.
;;
;; emacs-slack has no hook for a finished connection, so the link that
;; waits checks its workspaces every half second, and only the latest
;; link waits.

;;; Code:

(require 'browse-url)
(require 'dash)
(require 'eieio)
(require 'subr-x)
(require 'slack-url)

(declare-function slack-start "slack" (&optional team))
(declare-function slack-team-find "slack-team" (id))
(declare-function slack-team-find-by-domain "slack-team" (team-domain))
(declare-function slack-team-domain "slack-team" (team))
(declare-function slack-team-connected-list "slack-team" ())
(declare-function slack-team-select "slack-util" (&optional no-default include-not-connected))
(declare-function slack-team-connection-state "slack-websocket" (team))
(declare-function slack-workspace-team "slack-workspace" (name))
(declare-function slack-info-to-permalink "slack-util" (info))
(declare-function slack-open-url "slack-room-buffer" (url))
(declare-function slack-buffer-display "slack-buffer" (this))
(declare-function slack-create-user-profile-buffer "slack-user-profile-buffer" (team user-id))

(defvar slack-teams-by-token)
(defvar slack-workspaces)

(defcustom slack-browse-url-connect-timeout 30
  "Seconds a Slack link waits for its workspace before going to the browser."
  :type 'number
  :group 'slack)

(defvar slack-browse-url--pending nil
  "The link waiting for a workspace, or nil.
A plist of :info, :url, :args, :teams, :deadline and :timer.")

(defun slack-browse-url--external (url args &optional err)
  "Open URL with ARGS in the external browser, because of the error ERR if any."
  (if err
      (message "Slack: could not open %s in emacs-slack (%s), opening it in the browser"
               url (error-message-string err))
    (message "Slack: not connected, opening %s in the browser" url))
  (browse-url-with-browser-kind 'external url (car args)))

(defun slack-browse-url--team (info)
  "Return the registered workspace INFO names by team id or domain, or nil."
  (let ((id (plist-get info :team-id))
        (domain (plist-get info :domain)))
    (or (and id (slack-team-find id))
        (and domain (slack-team-find-by-domain domain))
        ;; a team learns its id and domain only once connected
        (-when-let (workspace
                    (--find (or (and id (equal id (plist-get (cdr it) :team-id)))
                                (and domain (equal domain (plist-get (cdr it) :domain))))
                            slack-workspaces))
          (slack-workspace-team (car workspace))))))

(defun slack-browse-url--teams (info candidates)
  "Return the workspace INFO names, else those of CANDIDATES still registered."
  (if-let* ((team (slack-browse-url--team info)))
      (list team)
    (let ((registered (hash-table-values slack-teams-by-token)))
      (--filter (memq it registered) candidates))))

(defun slack-browse-url-permalink (info)
  "Return the permalink of INFO, a plist as `slack-url-parse' returns.
It is under the domain its workspace reports, when that is known."
  (let ((domain (or (slack-team-domain (slack-browse-url--team info))
                    (plist-get info :domain)
                    "app")))
    (if (plist-get info :ts)
        (slack-info-to-permalink (list :team-domain domain
                                       :room-id (plist-get info :room-id)
                                       :ts (plist-get info :ts)
                                       :thread-ts (plist-get info :thread-ts)))
      (format "https://%s.slack.com/archives/%s/" domain (plist-get info :room-id)))))

(defun slack-browse-url--open (info url args)
  "Open INFO, parsed from URL, or URL with ARGS in the external browser."
  (condition-case err
      (if (eq (plist-get info :kind) 'profile)
          (let ((team (or (slack-browse-url--team info)
                          (let ((connected (slack-team-connected-list)))
                            (if (cdr connected)
                                (slack-team-select)
                              (car connected))))))
            (slack-buffer-display
             (slack-create-user-profile-buffer team (plist-get info :user-id))))
        (slack-open-url (slack-browse-url-permalink info)))
    (error (slack-browse-url--external url args err))))

(defun slack-browse-url--cancel ()
  "Forget the link waiting for a workspace."
  (when-let* ((timer (plist-get slack-browse-url--pending :timer)))
    (cancel-timer timer))
  (setq slack-browse-url--pending nil))

(defun slack-browse-url--open-when-connected (info url args)
  "Open INFO, parsed from URL, once a workspace it may belong to is connected.
Idle workspaces are started.  URL goes to the external browser, with
ARGS, when none connects."
  (slack-browse-url--cancel)
  (let ((teams (slack-browse-url--teams info (hash-table-values slack-teams-by-token))))
    (if (--some (eq (slack-team-connection-state it) 'connected) teams)
        (slack-browse-url--open info url args)
      (dolist (team teams)
        (unless (slack-team-connection-state team)
          (slack-start team)))
      (setq slack-browse-url--pending
            (list :info info :url url :args args :teams teams
                  :deadline (+ (float-time) slack-browse-url-connect-timeout)
                  :timer (run-at-time 0.5 0.5 #'slack-browse-url--poll)))
      (message "Slack: connecting to open %s" url)
      (slack-browse-url--poll))))

(defun slack-browse-url--poll ()
  "Open the waiting link once a workspace it may belong to connects.
It goes to the browser when none of them is connecting any more, as
after a refused login, or after `slack-browse-url-connect-timeout'."
  (when slack-browse-url--pending
    (-let (((&plist :info info :url url :args args :teams teams :deadline deadline)
            slack-browse-url--pending))
      (condition-case err
          (let ((states (mapcar #'slack-team-connection-state
                                (slack-browse-url--teams info teams))))
            (cond ((memq 'connected states)
                   (slack-browse-url--cancel)
                   (slack-browse-url--open info url args))
                  ((and (memq 'connecting states)
                        (< (float-time) deadline)))
                  (t
                   (slack-browse-url--cancel)
                   (slack-browse-url--external url args))))
        (error
         (slack-browse-url--cancel)
         (slack-browse-url--external url args err))))))

;;;###autoload
(defun slack-browse-url (url &rest args)
  "Open the Slack link URL in emacs-slack, connecting its workspace if needed.
URL goes to the external browser, with ARGS, when emacs-slack cannot
open it."
  (interactive (browse-url-interactive-arg "Slack URL: "))
  (condition-case err
      (let ((info (or (slack-url-parse url)
                      (error "Not a link emacs-slack can open"))))
        (unless (featurep 'slack)
          (slack-start))
        (slack-browse-url--open-when-connected info url args))
    (error (slack-browse-url--external url args err))))

;; Of the internal kind, so that asking `browse-url-with-browser-kind' for
;; an external browser, as eww does, still reaches the browser.
(function-put 'slack-browse-url 'browse-url-browser-kind 'internal)

;;;###autoload
(define-minor-mode slack-browse-url-mode
  "Open in emacs-slack the Slack links followed anywhere in Emacs.
These are links to messages, channels and profiles, on the
workspace's domain or in the web client.  The browser fallbacks of
emacs-slack then ask for an external browser, or the link would come
back."
  :global t
  :group 'slack
  (let ((handler '(slack-url-parse . slack-browse-url)))
    (if slack-browse-url-mode
        (add-to-list 'browse-url-handlers handler)
      (setq browse-url-handlers (remove handler browse-url-handlers)))))

(provide 'slack-browse-url)
;;; slack-browse-url.el ends here
