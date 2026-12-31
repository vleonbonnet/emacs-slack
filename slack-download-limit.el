;;; slack-download-limit.el --- bound the downloads from Slack  -*- lexical-binding: t; -*-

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

;; Avatars, thumbnails, files and block images are each fetched by a
;; process of their own, so a channel full of new pictures starts them
;; all at once.  Slack can take such a burst for scraping, and sign the
;; user out.  `slack-download-limit' bounds how many it sees.

;;; Code:

(require 'dash)
(require 'slack-util)
(require 'slack-log)

(declare-function slack-url-host-p "slack-request" (url))
(declare-function slack-workspace-emoji-stats "slack-workspace-emoji" ())

(defcustom slack-download-limit nil
  "Downloads from Slack to allow in `slack-download-limit-window', or nil.
Those past the limit are dropped, not delayed: the picture appears when
its message is drawn again later.  Other hosts are not limited."
  :type '(choice (const :tag "No limit" nil) natnum)
  :group 'slack)

(defcustom slack-download-limit-window 3600
  "Seconds during which at most `slack-download-limit' downloads start."
  :type 'natnum
  :group 'slack)

(defvar slack-download-limit--started nil
  "When each download of the current window started, newest first.")

(defvar slack-download-limit--dropped 0
  "Number of downloads dropped since Emacs started.")

(defun slack-download-limit--count ()
  "Return how many downloads started within the current window."
  (let ((oldest (- (float-time) slack-download-limit-window)))
    (length (setq slack-download-limit--started
                  (--take-while (>= it oldest) slack-download-limit--started)))))

(defun slack-download-limit-reached-p (url team)
  "Return non-nil when the download of URL for TEAM must not start.
Otherwise count it as started."
  (when (and slack-download-limit (slack-url-host-p url))
    (let ((count (slack-download-limit--count)))
      (if (< count slack-download-limit)
          (progn (push (float-time) slack-download-limit--started) nil)
        (cl-incf slack-download-limit--dropped)
        (slack-log (format "Download dropped, %d started in %d seconds, %d dropped in total: %s"
                           count slack-download-limit-window
                           slack-download-limit--dropped url)
                   team :level 'warn)
        t))))

;;;###autoload
(defun slack-download-stats ()
  "Show how many downloads from Slack started recently, and how many were dropped."
  (interactive)
  (message "Slack downloads: %s in the last %d seconds, %d dropped since Emacs started%s"
           (if slack-download-limit
               (format "%d of %d" (slack-download-limit--count) slack-download-limit)
             "not limited")
           slack-download-limit-window
           slack-download-limit--dropped
           (if (fboundp 'slack-workspace-emoji-stats)
               (concat "; " (slack-workspace-emoji-stats))
             "")))

(provide 'slack-download-limit)
;;; slack-download-limit.el ends here
