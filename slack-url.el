;;; slack-url.el --- read and write links to Slack  -*- lexical-binding: t; -*-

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

;; What a Slack link points to, and the web address of an Org link to
;; Slack.  This file needs only Emacs, so other packages can use it
;; before emacs-slack loads, and a machine without emacs-slack can
;; install it alone.

;;; Code:

(require 'rx)

(declare-function org-link-set-parameters "ol" (type &rest parameters))

(defconst slack-url-permalink-regexp
  (rx bos "https://" (group (+ (any "a-zA-Z0-9.-"))) ".slack.com/"
      (? (+ (not (any "/?#"))) "/") "archives/"
      (group (any "A-Z") (+ (any "A-Z0-9")))
      (? "/p" (group (>= 7 digit)))
      (or eos (any "/?#")))
  "Slack message or channel permalink: domain, channel and timestamp digits.")

(defconst slack-url-client-regexp
  (rx bos "https://app.slack.com/client/"
      (group (any "TE") (+ (any "A-Z0-9"))) "/"
      (group (any "A-Z") (+ (any "A-Z0-9")))
      (? (or (seq "/thread/" (any "A-Z") (+ (any "A-Z0-9")) "-"
                  (group-n 3 (+ digit) "." (+ digit)))
             (seq "/p" (group-n 4 (>= 7 digit)))
             (seq "/" (group-n 3 (+ digit) "." (+ digit)))))
      (or eos (any "/?#")))
  "Slack web client link: team, channel, and timestamp or its digits.")

(defconst slack-url-profile-regexp
  (rx bos "https://" (group (+ (any "a-zA-Z0-9.-"))) ".slack.com/team/"
      (group (any "UW") (+ (any "A-Z0-9")))
      (or eos (any "/?#")))
  "Slack profile link: domain and user.")

(defun slack-url--ts (digits)
  "Return the Slack timestamp a link writes as DIGITS, or nil."
  (and digits
       (concat (substring digits 0 -6) "." (substring digits -6))))

;;;###autoload
(defun slack-url-parse (url)
  "Return what Slack URL points to, or nil when emacs-slack cannot open it.
The plist's :kind is `message', `room' or `profile'; :domain or
:team-id name the workspace, and :room-id, :ts, :thread-ts or
:user-id the target."
  (let ((case-fold-search nil))
    (cond
     ((not (stringp url)) nil)
     ((string-match slack-url-permalink-regexp url)
      (let ((domain (downcase (match-string 1 url)))
            (room-id (match-string 2 url))
            (ts (slack-url--ts (match-string 3 url))))
        (list :kind (if ts 'message 'room)
              :domain domain :room-id room-id :ts ts
              :thread-ts (and ts
                              (if (string-match (rx (any "?&") "thread_ts="
                                                    (group (+ digit) "." (+ digit)))
                                                url)
                                  (match-string 1 url)
                                ts)))))
     ((string-match slack-url-client-regexp url)
      (let ((ts (or (match-string 3 url)
                    (slack-url--ts (match-string 4 url)))))
        (list :kind (if ts 'message 'room)
              :team-id (match-string 1 url) :room-id (match-string 2 url)
              :ts ts :thread-ts ts)))
     ((string-match slack-url-profile-regexp url)
      (list :kind 'profile
            :domain (downcase (match-string 1 url)) :user-id (match-string 2 url))))))

(defun slack-url-from-org-path (path)
  "Return the web address of the `emacs-slack:' or `slack:' Org link PATH.
PATH is a permalink, a channel id, or TEAMID[&|]ROOMID[&|]ts:TS, the
form that ol-emacs-slack stored."
  (if (string-prefix-p "https://" path)
      path
    (let* ((parts (split-string path "[&|]"))
           (channel (or (nth 1 parts) (car parts)))
           (ts (and (nth 2 parts)
                    (string-prefix-p "ts:" (nth 2 parts))
                    (substring (nth 2 parts) 3))))
      (concat "https://app.slack.com/archives/" channel
              (and ts (not (string-empty-p ts))
                   (concat "/p" (string-replace "." "" ts)))))))

(defun slack-url-org-export (path description backend &optional _info)
  "Export the Org link PATH to Slack with DESCRIPTION for BACKEND."
  (let ((url (slack-url-from-org-path path)))
    (pcase backend
      ('html (format "<a href=\"%s\">%s</a>" url (or description url)))
      ('md (format "[%s](%s)" (or description url) url))
      (_ (or description url)))))

(defun slack-url-org-browse (path &optional _arg)
  "Open the Org link PATH to Slack in a web browser."
  (browse-url (slack-url-from-org-path path)))

;;;###autoload
(defun slack-url-org-setup (&optional browse)
  "Let Org export links to Slack before, or without, loading emacs-slack.
These are `emacs-slack:' links, which `slack-org-link' stores, and
`slack:' links, whose path is a channel id.  With BROWSE, they also
open in a web browser; use it where emacs-slack is not installed."
  (dolist (type '("emacs-slack" "slack"))
    (org-link-set-parameters type :export #'slack-url-org-export)
    (when browse
      (org-link-set-parameters type :follow #'slack-url-org-browse))))

(provide 'slack-url)
;;; slack-url.el ends here
