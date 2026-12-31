;;; slack-pass.el --- credentials of workspaces in password-store  -*- lexical-binding: t; -*-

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

;; The credentials of `slack-workspaces' in password-store, as fields of
;; one entry for each workspace, `token' and `enterprise-token', and the
;; field `cookie' of an entry the workspaces may share, since one signed
;; in client has one session cookie for all of them.
;;
;; To keep the credentials that `slack-refresh-token' extracts, set
;; `slack-refresh-token-credentials-function' to
;; `slack-pass-save-credentials'.  `slack-refresh-workspace' refreshes a
;; workspace by its name.

;;; Code:

(require 'dash)
(require 'slack-util)
(require 'slack-team)
(require 'slack-workspace)

(declare-function slack-refresh-token "slack" ())

(declare-function password-store-get-field "password-store" (entry field &optional callback))

(defcustom slack-pass-session-entry nil
  "Password-store entry with the session cookie of every workspace.
When nil, the cookie is in the entry of each workspace."
  :type '(choice (const :tag "The entry of the workspace" nil) string)
  :group 'slack)

(defun slack-pass-credentials (workspace)
  "Return the credentials of WORKSPACE, an element of `slack-workspaces'.
Its :entry names a password-store entry with the field `token', and
with `enterprise-token' when :enterprise is non-nil."
  (unless (fboundp 'password-store-get-field)
    (require 'password-store))
  (let* ((plist (cdr workspace))
         (entry (or (plist-get plist :entry)
                    (error "Workspace %s names no password-store :entry" (car workspace)))))
    (list :token (password-store-get-field entry "token")
          :enterprise-token (when (plist-get plist :enterprise)
                              (password-store-get-field entry "enterprise-token"))
          :cookie (password-store-get-field (or slack-pass-session-entry entry) "cookie"))))

(defun slack-pass--saved (name process _event)
  "Report how PROCESS, saving the credentials of workspace NAME, ended."
  (when (memq (process-status process) '(exit signal))
    (let ((buffer (process-buffer process)))
      (unwind-protect
          (if (and (eq (process-status process) 'exit)
                   (zerop (process-exit-status process)))
              (progn
                ;; auth-source can read password-store too
                (auth-source-forget-all-cached)
                (message "Slack: %s credentials saved" name))
            (message "Slack: %s credentials not saved: %s" name
                     (with-current-buffer buffer
                       (string-trim (buffer-string)))))
        (kill-buffer buffer)))))

(defun slack-pass-save-credentials (credentials)
  "Save CREDENTIALS from `slack-refresh-token' in password-store.
The workspace of `slack-workspaces' with their team id gets the
tokens, and the entry with the session cookie gets the cookie.  The
other fields of both entries stay, and both are put back when a write
fails.  The secrets go to a program of this package on its standard
input, not on a command line, which other processes can read."
  (let* ((team-id (plist-get credentials :team-id))
         (workspace (--find (and team-id (equal (plist-get (cdr it) :team-id) team-id))
                            slack-workspaces))
         (entry (plist-get (cdr workspace) :entry))
         (python (executable-find "python3"))
         (pass (executable-find "pass")))
    (cond
     ((not entry)
      (message "Slack: no workspace of `slack-workspaces' has team %s and an entry; credentials not saved"
               team-id))
     ((not (and python pass))
      (message "Slack: saving credentials needs python3 and pass"))
     (t
      (let ((process (make-process
                      :name "slack-pass-save" :noquery t :connection-type 'pipe
                      :buffer (generate-new-buffer " *slack-pass-save*")
                      :command (list python (slack-program "slack-credentials.py") pass)
                      :sentinel (apply-partially #'slack-pass--saved (car workspace)))))
        (process-send-string
         process (json-serialize
                  (list :entry entry
                        :session_entry (or slack-pass-session-entry :null)
                        :token (plist-get credentials :token)
                        :enterprise_token (or (plist-get credentials :enterprise-token) :null)
                        :cookie (plist-get credentials :cookie))))
        (process-send-eof process))))))

;;;###autoload
(defun slack-refresh-workspace (name)
  "Refresh the credentials of workspace NAME from a signed in client.
See `slack-refresh-token'.  Default to the first workspace of
`slack-workspaces', and ask for another with a prefix argument."
  (interactive
   (list (if current-prefix-arg
             (completing-read "Refresh workspace: " slack-workspaces nil t nil nil
                              (caar slack-workspaces))
           (or (caar slack-workspaces)
               (user-error "No workspace in `slack-workspaces'")))))
  (let ((slack-current-team (slack-register-workspace name)))
    (slack-refresh-token)))

(provide 'slack-pass)
;;; slack-pass.el ends here
