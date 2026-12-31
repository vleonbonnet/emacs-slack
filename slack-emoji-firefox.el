;;; slack-emoji-firefox.el --- emoji images from the cache of Firefox  -*- lexical-binding: t; -*-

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

;; Firefox, when signed in to Slack, keeps the images of the workspace
;; emoji it shows in its cache, under the URLs that emoji.list gives.
;; Reading them there costs Slack no request.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'slack-util)
(require 'slack-team)
(require 'slack-emoji-image)
(require 'slack-emoji-list)
(require 'slack-workspace-emoji)

(defvar slack-emoji-firefox--process nil
  "Process that copies images out of the cache of Firefox, or nil.")

(defun slack-emoji-firefox--missing ()
  "Return the images to look for, as vectors of a URL and the file to make.
They are those of the connected teams that are not saved."
  (let ((missing nil))
    (dolist (team (slack-team-connected-list))
      (maphash (lambda (_name value)
                 (when (and (string-prefix-p "https://" value)
                            (not (slack-emoji-image-saved-p value)))
                   (push (vector value (slack-emoji-image-file value)) missing)))
               (slack-emoji-list-of-team (oref team id))))
    missing))

(defun slack-emoji-firefox--done (process quiet)
  "Take the images in that PROCESS copied, and tell how many.
When QUIET is non-nil, say nothing if there are none."
  (let* ((lines (with-current-buffer (process-buffer process)
                  (split-string (buffer-string) "\n" t)))
         (copied (--keep (and (string-prefix-p "+ " it) (substring it 2)) lines))
         (failed (--count (string-prefix-p "! " it) lines)))
    (kill-buffer (process-buffer process))
    (slack-emoji-image-note-saved copied)
    (cond
     ((/= (process-exit-status process) 0)
      (message "Slack: could not read the cache of Firefox: %s" (-last-item lines)))
     ((or copied (not quiet))
      (message "Slack: copied %d emoji images from the cache of Firefox%s" (length copied)
               (if (zerop failed) "" (format ", %d could not be written" failed)))))))

;;;###autoload
(defun slack-emoji-firefox-import (&optional quiet)
  "Copy the images of workspace emoji that Firefox has and Emacs does not.
This reads the cache of every profile on this machine and asks nothing
from Slack.  When QUIET is non-nil, say nothing unless there were any."
  (interactive)
  (let ((python (executable-find "python3"))
        (missing (slack-emoji-firefox--missing)))
    (cond
     ((process-live-p slack-emoji-firefox--process)
      (unless quiet (message "Slack: the cache of Firefox is already being read")))
     ((not python)
      (unless quiet (message "Slack: reading the cache of Firefox needs python3")))
     ((null missing)
      (unless quiet (message "Slack: no image of a workspace emoji is missing")))
     (t
      (make-directory (slack-emoji-store-file "emoji/") t)
      (setq slack-emoji-firefox--process
            (make-process
             :name "slack-emoji-firefox" :noquery t :connection-type 'pipe
             :buffer (generate-new-buffer " *slack-emoji-firefox*")
             :command (list python (slack-program "slack-emoji-firefox.py"))
             :sentinel (lambda (process _event)
                         (when (memq (process-status process) '(exit signal))
                           (slack-emoji-firefox--done process quiet)))))
      (process-send-string slack-emoji-firefox--process (json-serialize (vconcat missing)))
      (process-send-eof slack-emoji-firefox--process)))))

;;;###autoload
(defun slack-emoji-firefox-browse (team)
  "Open the page of the emoji of TEAM, and copy the images it loads.
Scroll the page to load them.  The cache of Firefox is read a few times
over the next twenty minutes, since it keeps only so much."
  (interactive (list (slack-workspace-emoji-read-team)))
  (browse-url (format "https://%s.slack.com/customize/emoji" (oref team domain)))
  (dolist (minutes '(2 5 10 20))
    (run-at-time (* 60 minutes) nil #'slack-emoji-firefox-import t))
  (message "Slack: scroll the page of the emoji; their images are copied over the next twenty minutes"))

(provide 'slack-emoji-firefox)
;;; slack-emoji-firefox.el ends here
