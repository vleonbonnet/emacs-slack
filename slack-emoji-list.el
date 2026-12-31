;;; slack-emoji-list.el --- emoji that a workspace can react with  -*- lexical-binding: t; -*-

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

;; The emoji a workspace can react with: its own, and the standard ones.
;;
;; Its own come from one emoji.list request, saved so that a restart or
;; a new login reads them from disk, and made again once they are old.
;; Slack tells of the changes in between with emoji_changed events.  The
;; standard ones come from the data whose names Slack uses, of the
;; emoji-data project.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'json)
(require 'map)
(require 'slack-util)
(require 'slack-log)
(require 'slack-request)
(require 'slack-emoji)
(require 'slack-emoji-store)

(defcustom slack-emoji-list-max-age (* 7 24 3600)
  "Seconds after which the emoji of a workspace are asked for again."
  :type 'natnum
  :group 'slack)

(defcustom slack-emoji-list-standard-max-age (* 30 24 3600)
  "Seconds after which the standard emoji are fetched again."
  :type 'natnum
  :group 'slack)

(defvar slack-emoji-list-change-hook nil
  "Hook run after the emoji of a workspace, or the standard ones, changed.")

(defvar slack-emoji-list--teams (make-hash-table :test 'equal)
  "Emoji of the workspaces, by team ID.
Each is a plist of :fetched-at and :emoji, a table of names to the URL
of an image or to \"alias:NAME\".")

(defvar slack-emoji-list--asked nil
  "IDs of the teams whose emoji were asked for and did not arrive yet.")

(defvar slack-emoji-list--standard nil
  "Standard emoji by name, or nil before they are needed.
Each is a cons of its text and an alist of the code points of skin
tones to the text with that tone.")

(defvar slack-emoji-list--process nil
  "Process fetching the standard emoji, or nil.")

;;; Emoji of a workspace

(defun slack-emoji-list--file (team-id)
  "Return the name of the file that keeps the emoji of TEAM-ID."
  (format "emoji-%s.eld" team-id))

(defun slack-emoji-list--team (team-id)
  "Return what is known of the emoji of TEAM-ID, read from disk the first time.
Those of a team never asked for are none, fetched at time 0."
  (or (gethash team-id slack-emoji-list--teams)
      (puthash team-id
               (let ((data (slack-emoji-store-read (slack-emoji-list--file team-id))))
                 (if (hash-table-p (plist-get data :emoji))
                     data
                   (list :fetched-at 0 :emoji (make-hash-table :test 'equal))))
               slack-emoji-list--teams)))

(defun slack-emoji-list-of-team (team-id)
  "Return the table of the emoji of the workspace TEAM-ID.
It maps names to the URL of an image or to \"alias:NAME\"."
  (plist-get (slack-emoji-list--team team-id) :emoji))

(defun slack-emoji-list--store (team-id emoji)
  "Keep EMOJI, the plist that emoji.list answers, for TEAM-ID."
  (let ((table (make-hash-table :test 'equal :size (max 16 (/ (length emoji) 2)))))
    (cl-loop for (key value) on emoji by #'cddr
             do (puthash (substring (symbol-name key) 1) value table))
    (let ((data (list :fetched-at (float-time) :emoji table)))
      (puthash team-id data slack-emoji-list--teams)
      (slack-emoji-store-write (slack-emoji-list--file team-id) data)
      (run-hooks 'slack-emoji-list-change-hook))))

(defun slack-emoji-list-fetch (team)
  "Ask Slack for the emoji of TEAM, with one request."
  (let ((id (oref team id)))
    (unless (member id slack-emoji-list--asked)
      (push id slack-emoji-list--asked)
      (cl-labels
          ((success (&key data &allow-other-keys)
             (setq slack-emoji-list--asked (delete id slack-emoji-list--asked))
             (slack-request-handle-error
              (data "slack-emoji-list-fetch")
              (slack-emoji-list--store id (plist-get data :emoji))
              (slack-log "Saved the emoji of the workspace" team :level 'info)))
           (failure (&key error-thrown &allow-other-keys)
             (setq slack-emoji-list--asked (delete id slack-emoji-list--asked))
             (slack-log (format "Could not fetch the emoji of the workspace: %s" error-thrown)
                        team :level 'warn)))
        (slack-request
         (slack-request-create slack-emoji-list team
                               :success #'success
                               :error #'failure))))))

(defun slack-emoji-list-apply-change (payload team)
  "Apply PAYLOAD, an emoji_changed event, to the emoji of TEAM.
A change of an unknown kind makes them old, so that they are asked for
again."
  (let* ((id (oref team id))
         (data (slack-emoji-list--team id))
         (table (plist-get data :emoji)))
    (pcase payload
      ((map (:subtype "add") (:name (and (pred stringp) name)) (:value (and (pred stringp) value)))
       (puthash name value table))
      ((map (:subtype "remove") (:names (and (pred consp) names)))
       (let ((aliases (--map (concat "alias:" it) names)))
         (dolist (name names)
           (remhash name table))
         (maphash (lambda (name value)
                    (when (member value aliases)
                      (remhash name table)))
                  table)))
      ((map (:subtype "rename") (:old_name (and (pred stringp) old))
            (:new_name (and (pred stringp) new)) (:value (and (pred stringp) value)))
       (remhash old table)
       (puthash new value table)
       (maphash (lambda (name alias)
                  (when (equal alias (concat "alias:" old))
                    (puthash name (concat "alias:" new) table)))
                table))
      (_ (plist-put data :fetched-at 0)))
    (slack-emoji-store-write (slack-emoji-list--file id) data)
    (run-hooks 'slack-emoji-list-change-hook)))

;;; Standard emoji

(defun slack-emoji-list--text (code-points)
  "Return the text of CODE-POINTS, in hexadecimal and separated by dashes."
  (apply #'string (--map (string-to-number it 16) (split-string code-points "-"))))

(defun slack-emoji-list-standard ()
  "Return the table of standard emoji, read from disk the first time.
Their names go to `slack-emoji-master' too, for which Emacs would
otherwise wait for the same data."
  (or slack-emoji-list--standard
      (let ((table (make-hash-table :test 'equal :size 4000))
            (file (slack-emoji-store-file "emoji-data.json")))
        (when (file-readable-p file)
          (with-temp-buffer
            (insert-file-contents file)
            (dolist (emoji (condition-case nil
                               (json-parse-buffer :object-type 'alist :array-type 'list)
                             (json-error nil)))
              (let-alist emoji
                (when (stringp .unified)
                  (let ((entry (cons (slack-emoji-list--text .unified)
                                     (--map (cons (symbol-name (car it))
                                                  (slack-emoji-list--text
                                                   (alist-get 'unified (cdr it))))
                                            .skin_variations))))
                    (dolist (name .short_names)
                      (puthash name entry table))))))))
        (maphash (lambda (name _) (puthash (format ":%s:" name) t slack-emoji-master)) table)
        (setq slack-emoji-list--standard table))))

(defun slack-emoji-list-fetch-standard ()
  "Fetch the standard emoji if they are missing or old."
  (let ((file (slack-emoji-store-file "emoji-data.json")))
    (unless (or (process-live-p slack-emoji-list--process)
                (and (file-exists-p file)
                     (< (- (float-time)
                           (float-time (file-attribute-modification-time (file-attributes file))))
                        slack-emoji-list-standard-max-age)))
      (setq slack-emoji-list--process
            (slack-emoji-store-fetch
             slack-emoji-master-data-url file (* 16 1024 1024)
             (lambda (saved reason)
               (if saved
                   (progn (setq slack-emoji-list--standard nil)
                          (run-hooks 'slack-emoji-list-change-hook))
                 (message "Slack: could not fetch the standard emoji: %s" reason))))))))

;;; Both

(defun slack-emoji-list-refresh (teams)
  "Ask for the emoji of those of TEAMS whose list is old, and the standard ones."
  (dolist (team teams)
    (when (> (- (float-time) (plist-get (slack-emoji-list--team (oref team id)) :fetched-at))
             slack-emoji-list-max-age)
      (slack-emoji-list-fetch team)))
  (slack-emoji-list-fetch-standard))

(defun slack-emoji-list-resolve (team-id name &optional hops)
  "Return what the emoji NAME of the workspace TEAM-ID shows.
That is (custom . URL) for one of the workspace, (standard . NAME) for a
standard one, and nil for none.  An alias shows what it stands for, over
at most five HOPS."
  (let ((value (and team-id (gethash name (slack-emoji-list-of-team team-id))))
        (hops (or hops 0)))
    (cond
     ((and value (string-prefix-p "alias:" value) (< hops 5))
      (slack-emoji-list-resolve team-id (string-remove-prefix "alias:" value) (1+ hops)))
     ((and value (string-prefix-p "https://" value))
      (cons 'custom value))
     ((or (gethash name (slack-emoji-list-standard))
          (and (bound-and-true-p emojify-emojis)
               (gethash (format ":%s:" name) emojify-emojis)))
      (cons 'standard name)))))

(provide 'slack-emoji-list)
;;; slack-emoji-list.el ends here
