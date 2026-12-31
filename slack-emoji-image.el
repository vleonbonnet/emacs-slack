;;; slack-emoji-image.el --- images of the workspace emoji  -*- lexical-binding: t; -*-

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

;; The images of workspace emoji.  An image is saved under the hash of
;; its URL, which changes with the image, so a saved one never gets old
;; and is never fetched twice.
;;
;; The others come from one queue, which runs one download at a time.
;; Emoji just shown are fetched by themselves, the last seen first, and
;; those the user asked for go before them.  Each kind has its budget of
;; downloads for an hour, kept on disk so that restarting Emacs does not
;; reset it: Slack takes a burst of downloads for scraping.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'image)
(require 'slack-emoji-store)

(defcustom slack-emoji-image-auto-limit 3
  "Images fetched by themselves in `slack-emoji-image-window'.
These are the images of emoji that messages show."
  :type 'natnum
  :group 'slack)

(defcustom slack-emoji-image-demand-limit 20
  "Images fetched at the user's request in `slack-emoji-image-window'."
  :type 'natnum
  :group 'slack)

(defcustom slack-emoji-image-window 3600
  "Seconds during which the limits on images hold."
  :type 'natnum
  :group 'slack)

(defcustom slack-emoji-image-gap 10
  "Fewest seconds between the starts of two downloads of images."
  :type 'natnum
  :group 'slack)

(defcustom slack-emoji-image-max-bytes (* 2 1024 1024)
  "Size in bytes of the largest image to fetch."
  :type 'natnum
  :group 'slack)

(defvar slack-emoji-image-saved-hook nil
  "Hook run after images were saved.")

(defvar slack-emoji-image--saved nil
  "Table of the names of the saved files, or nil before it is needed.")

(defvar slack-emoji-image--wanted (make-hash-table :test 'equal)
  "URLs to fetch by themselves, with when their emoji was last shown.")

(defvar slack-emoji-image--demanded nil
  "URLs the user asked for, oldest first.")

(defvar slack-emoji-image--failed (make-hash-table :test 'equal)
  "URLs whose download failed, with when.")

(defvar slack-emoji-image--record nil
  "When downloads started: a plist of the lists :auto and :demand.")

(defvar slack-emoji-image--process nil
  "The running download, or nil.")

(defvar slack-emoji-image--timer nil
  "Timer of the next download, or nil.")

;;; Saved images

(defun slack-emoji-image-file (url)
  "Return the file that keeps the image of URL."
  (slack-emoji-store-file
   (concat "emoji/" (md5 url) "." (file-name-extension (car (split-string url "?"))))))

(defun slack-emoji-image--saved-table ()
  "Return the table of the names of the saved files."
  (or slack-emoji-image--saved
      (let ((table (make-hash-table :test 'equal))
            (directory (slack-emoji-store-file "emoji/")))
        (when (file-directory-p directory)
          (dolist (name (directory-files directory nil "\\`[0-9a-f]\\{32\\}\\."))
            (puthash name t table)))
        (setq slack-emoji-image--saved table))))

(defun slack-emoji-image-saved-p (url)
  "Return non-nil when the image of URL is saved."
  (gethash (file-name-nondirectory (slack-emoji-image-file url))
           (slack-emoji-image--saved-table)))

(defun slack-emoji-image-note-saved (urls)
  "Remember that the images of URLS, a list, are saved now."
  (dolist (url urls)
    (puthash (file-name-nondirectory (slack-emoji-image-file url)) t
             (slack-emoji-image--saved-table))
    (remhash url slack-emoji-image--wanted)
    (setq slack-emoji-image--demanded (delete url slack-emoji-image--demanded)))
  (when urls
    (run-hooks 'slack-emoji-image-saved-hook)))

(defun slack-emoji-image--valid-p (file)
  "Return non-nil when FILE starts like an image."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (insert-file-contents-literally file nil 0 32)
    (image-type-from-data (buffer-string))))

;;; Budgets

(defun slack-emoji-image--current-record (now)
  "Return the record of the downloads within the window that ends at NOW."
  (let ((record (or slack-emoji-image--record
                    (setq slack-emoji-image--record
                          (or (slack-emoji-store-read "emoji-downloads.eld")
                              (list :auto nil :demand nil)))))
        (start (- now slack-emoji-image-window)))
    (dolist (kind '(:auto :demand))
      (plist-put record kind (--filter (> it start) (plist-get record kind))))
    record))

(defun slack-emoji-image--pending-p (url now)
  "Return non-nil when the image of URL is to be fetched at NOW.
One that failed waits for a day, unless the user asks for it."
  (and (not (slack-emoji-image-saved-p url))
       (< (gethash url slack-emoji-image--failed 0) (- now 86400))))

(defun slack-emoji-image--wait (times limit now)
  "Return the seconds from NOW until fewer than LIMIT of TIMES are in the window."
  (cond ((< (length times) limit) 0)
        ((zerop limit) slack-emoji-image-window)
        (t (- (+ (nth (- (length times) limit) (-sort #'< times)) slack-emoji-image-window)
              now))))

(defun slack-emoji-image--next (now)
  "Return what to do at NOW.
That is (KIND . URL) for a download to start, the seconds until one may
start, or nil when none is left.  KIND is :demand or :auto."
  (let* ((record (slack-emoji-image--current-record now))
         (demanded (--find (slack-emoji-image--pending-p it now) slack-emoji-image--demanded))
         (wanted (car (--sort (> (gethash it slack-emoji-image--wanted)
                                 (gethash other slack-emoji-image--wanted))
                              (--filter (slack-emoji-image--pending-p it now)
                                        (hash-table-keys slack-emoji-image--wanted)))))
         (gap (- (+ (-max (cons 0 (append (plist-get record :auto) (plist-get record :demand))))
                    slack-emoji-image-gap)
                 now))
         (demanded-wait (and demanded
                             (max gap (slack-emoji-image--wait
                                       (plist-get record :demand)
                                       slack-emoji-image-demand-limit now))))
         (wanted-wait (and wanted
                           (max gap (slack-emoji-image--wait
                                     (plist-get record :auto)
                                     slack-emoji-image-auto-limit now)))))
    (cond ((and demanded (<= demanded-wait 0)) (cons :demand demanded))
          ((and wanted (<= wanted-wait 0)) (cons :auto wanted))
          ((or demanded wanted) (-min (delq nil (list demanded-wait wanted-wait)))))))

;;; Queue

(defun slack-emoji-image--start (kind url)
  "Fetch the image of URL, on the budget of KIND."
  (let* ((now (float-time))
         (record (slack-emoji-image--current-record now)))
    (plist-put record kind (cons now (plist-get record kind)))
    (slack-emoji-store-write "emoji-downloads.eld" record)
    ;; a trace in *Messages*, should Slack ever complain
    (let ((inhibit-message t))
      (message "Slack: fetching an emoji image (%s): %s" (substring (symbol-name kind) 1) url))
    (setq slack-emoji-image--process
          (slack-emoji-store-fetch
           url (slack-emoji-image-file url) slack-emoji-image-max-bytes
           (lambda (saved reason)
             (setq slack-emoji-image--process nil)
             (if saved
                 (slack-emoji-image-note-saved (list url))
               (puthash url (float-time) slack-emoji-image--failed)
               (setq slack-emoji-image--demanded (delete url slack-emoji-image--demanded))
               (message "Slack: could not fetch the emoji image %s: %s" url reason))
             (slack-emoji-image--run))
           #'slack-emoji-image--valid-p))))

(defun slack-emoji-image-stop ()
  "Start no download any more, until an image is wanted again."
  (when (timerp slack-emoji-image--timer)
    (cancel-timer slack-emoji-image--timer))
  (setq slack-emoji-image--timer nil))

(defun slack-emoji-image--run ()
  "Start the next download, now or when the budgets allow it."
  (slack-emoji-image-stop)
  (unless (process-live-p slack-emoji-image--process)
    (pcase (slack-emoji-image--next (float-time))
      (`(,kind . ,url) (slack-emoji-image--start kind url))
      ((and (pred numberp) wait)
       (setq slack-emoji-image--timer
             (run-at-time (max 1 wait) nil #'slack-emoji-image--run))))))

(defun slack-emoji-image-want (url)
  "Fetch the image of URL, whose emoji was just shown, when the budget allows it."
  (puthash url (float-time) slack-emoji-image--wanted)
  (unless (or slack-emoji-image--timer (process-live-p slack-emoji-image--process))
    ;; a buffer being drawn may want many
    (setq slack-emoji-image--timer (run-at-time 1 nil #'slack-emoji-image--run))))

(defun slack-emoji-image-demand (url)
  "Fetch the image of URL, that the user asked for, before all others."
  (remhash url slack-emoji-image--failed)
  (unless (member url slack-emoji-image--demanded)
    (setq slack-emoji-image--demanded (append slack-emoji-image--demanded (list url))))
  (slack-emoji-image--run))

(defun slack-emoji-image-stats ()
  "Return a text telling the use of the budgets, and the images saved and queued."
  (let ((record (slack-emoji-image--current-record (float-time))))
    (format "emoji images: %d of %d automatic and %d of %d on demand in the last %d seconds, %d saved, %d queued"
            (length (plist-get record :auto)) slack-emoji-image-auto-limit
            (length (plist-get record :demand)) slack-emoji-image-demand-limit
            slack-emoji-image-window
            (hash-table-count (slack-emoji-image--saved-table))
            (+ (length slack-emoji-image--demanded)
               (hash-table-count slack-emoji-image--wanted)))))

(provide 'slack-emoji-image)
;;; slack-emoji-image.el ends here
