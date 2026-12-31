;;; slack-emoji-store.el --- files of the workspace emoji  -*- lexical-binding: t; -*-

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

;; What `slack-workspace-emoji-mode' keeps on disk, and how it fetches
;; files: one curl process for each, over HTTPS only and without any
;; credentials, which public images do not need.

;;; Code:

(require 'subr-x)

(defcustom slack-emoji-store-directory (locate-user-emacs-file "slack/")
  "Directory of the saved lists of emoji, their images and the record of downloads."
  :type 'directory
  :group 'slack)

(defun slack-emoji-store-file (name)
  "Return the file NAME of `slack-emoji-store-directory'."
  (expand-file-name name slack-emoji-store-directory))

(defun slack-emoji-store-read (name)
  "Return the Lisp data saved in the file NAME, or nil if it cannot be read."
  (let ((file (slack-emoji-store-file name)))
    (when (file-readable-p file)
      (with-temp-buffer
        (let ((coding-system-for-read 'utf-8))
          (insert-file-contents file))
        (condition-case nil
            (read (current-buffer))
          ((end-of-file invalid-read-syntax) nil))))))

(defun slack-emoji-store-write (name data)
  "Save DATA in the file NAME, replacing it in one step."
  (let ((file (slack-emoji-store-file name)))
    (make-directory (file-name-directory file) t)
    (let ((temporary (make-temp-file (concat (file-name-directory file) ".emoji-")))
          (print-length nil)
          (print-level nil)
          (coding-system-for-write 'utf-8-unix))
      (with-temp-file temporary
        (prin1 data (current-buffer)))
      (rename-file temporary file t))))

(defun slack-emoji-store--curl (url file max-bytes)
  "Return the command that saves URL in FILE, at most MAX-BYTES of it.
curl keeps its own user agent, the one that requests to Slack's API go
out with too."
  (list (executable-find "curl") "--silent" "--show-error" "--fail" "--location"
        "--proto" "=https" "--proto-redir" "=https" "--max-time" "60"
        "--max-filesize" (number-to-string max-bytes)
        "--output" file "--url" url))

(defun slack-emoji-store-fetch (url file max-bytes callback &optional check)
  "Save URL in FILE, then call CALLBACK with t, or with nil and a reason.
MAX-BYTES bounds the size.  FILE is only made once all has arrived and
CHECK, if given, returned non-nil for the file that holds it.  Return
the process."
  (make-directory (file-name-directory file) t)
  (let ((temporary (make-temp-file (concat (file-name-directory file) ".download-")))
        (buffer (generate-new-buffer " *slack-emoji-download*")))
    (make-process
     :name "slack-emoji-download" :buffer buffer :noquery t :connection-type 'pipe
     :command (slack-emoji-store--curl url temporary max-bytes)
     :sentinel
     (lambda (process _event)
       (when (memq (process-status process) '(exit signal))
         (let ((reason (cond ((/= (process-exit-status process) 0)
                              (let ((output (with-current-buffer buffer
                                              (string-trim (buffer-string)))))
                                (if (string-empty-p output) "curl failed" output)))
                             ((and check (not (funcall check temporary)))
                              "not an image"))))
           (if reason
               (delete-file temporary)
             (rename-file temporary file t))
           (kill-buffer buffer)
           (funcall callback (not reason) reason)))))))

(provide 'slack-emoji-store)
;;; slack-emoji-store.el ends here
