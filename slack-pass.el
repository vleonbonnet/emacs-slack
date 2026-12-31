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

;;; Code:

(require 'slack-util)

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

(provide 'slack-pass)
;;; slack-pass.el ends here
