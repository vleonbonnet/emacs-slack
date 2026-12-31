;;; slack-relative-time.el --- show how long ago messages were sent  -*- lexical-binding: t; -*-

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

;; `slack-relative-time-mode' shows when a message was sent, and when a
;; thread got its last reply, as "3h ago" or "Tuesday at 9:15 AM", and
;; keeps these up to date.  The texts carry their time as a text
;; property, so refreshing a buffer rewrites only those that changed.

;;; Code:

(require 'lui)
(require 'dash)
(require 'subr-x)
(require 'slack-message-faces)

(defvar slack-message-thread-status-keymap)

(defcustom slack-relative-time-refresh-interval 60
  "Seconds between two updates of the relative times.
A change takes effect when `slack-relative-time-mode' is turned on."
  :type 'natnum
  :group 'slack)

(defvar slack-relative-time--timer nil
  "Timer that updates the relative times, or nil.")

(defvar slack-relative-time-mode)

(defun slack-relative-time (epoch)
  "Return how long ago EPOCH, in seconds, was.
Within four hours that is a number of minutes or hours, within five
days a day and a time, and a date before that."
  (let* ((age (abs (- (float-time) epoch)))
         (time (seconds-to-time epoch))
         (clock (string-trim (format-time-string "%l:%M %p" time))))
    (cond
     ((< age 60) "just now")
     ((< age 3600) (format "%dm ago" (floor age 60)))
     ((< age (* 4 3600)) (format "%dh ago" (floor age 3600)))
     ((equal (format-time-string "%F" time) (format-time-string "%F"))
      (concat "Today at " clock))
     ((< age (* 5 86400))
      (concat (format-time-string "%A at " time) clock))
     (t (format-time-string "on %A, %Y-%m-%d" time)))))

(defun slack-relative-time--text (epoch)
  "Return the text to show for EPOCH, relative while the mode is on."
  (if slack-relative-time-mode
      (slack-relative-time epoch)
    ;; the format every Slack buffer uses
    (format-time-string "[%Y-%m-%d %H:%M]" epoch)))

(defun slack-relative-time-thread-link (label latest)
  "Return the button of a thread, with LABEL and the age of its last reply.
LATEST is the timestamp of that reply, or nil.  It looks like the
button of a reaction; both parts have that face, with no gap between
them, so that they show as one box."
  (let ((epoch (and latest
                    (not (string-empty-p latest))
                    (string-to-number latest)))
        (button (list 'mouse-face 'highlight
                      'keymap slack-message-thread-status-keymap)))
    (concat
     (apply #'propertize (concat " " label (if epoch " · " " "))
            'face '(slack-message-output-reaction shadow)
            button)
     (when epoch
       (apply #'propertize (concat (slack-relative-time epoch) " ")
              'face '(slack-message-output-reaction lui-time-stamp-face)
              'slack-relative-time-link epoch
              button)))))

(defun slack-relative-time--stamp (stamp &optional text)
  "Call STAMP, `lui-time-stamp', with a relative time in a Slack buffer.
Elsewhere, and for a text without time, TEXT is what it shows.  The
time stamp then carries its time."
  (let ((epoch (and lui-time-stamp-time
                    (derived-mode-p 'slack-mode 'slack-buffer-mode)
                    (float-time lui-time-stamp-time))))
    (funcall stamp (if epoch (slack-relative-time epoch) text))
    (when epoch
      ;; `lui-insert' narrowed the buffer to the message
      (slack-relative-time--map-stamps
       (lambda (beg end)
         (put-text-property beg end 'slack-relative-time-stamp epoch))))))

(defun slack-relative-time--map-stamps (function)
  "Call FUNCTION with the start and end of each time stamp in the buffer.
Only a time stamp has `lui-time-stamp-face' alone: a thread button has
it in a list."
  (save-excursion
    (let ((pos (point-min)))
      (while (setq pos (text-property-any pos (point-max) 'face 'lui-time-stamp-face))
        (let ((end (copy-marker (next-single-property-change pos 'face nil (point-max)))))
          (funcall function pos end)
          (setq pos (marker-position end))
          (set-marker end nil))))))

(defun slack-relative-time--rewrite (beg end text)
  "Replace the text from BEG to END with TEXT, which takes its properties.
Do nothing when it is the same.  Return the end of TEXT."
  (if (string= text (buffer-substring-no-properties beg end))
      end
    (let ((properties (text-properties-at beg)))
      (goto-char beg)
      (delete-region beg end)
      (insert (apply #'propertize text properties))
      (point))))

(defun slack-relative-time-refresh (&optional buffer)
  "Update the times shown in BUFFER, the current one by default."
  (with-current-buffer (or buffer (current-buffer))
    (save-excursion
      (let ((inhibit-read-only t))
        (pcase-dolist (`(,property . ,suffix) '((slack-relative-time-link . " ")
                                                (slack-relative-time-stamp . "")))
          (let ((pos (point-min)))
            (while (setq pos (text-property-not-all pos (point-max) property nil))
              (setq pos (slack-relative-time--rewrite
                         pos
                         (next-single-property-change pos property nil (point-max))
                         (concat (slack-relative-time--text (get-text-property pos property))
                                 suffix))))))))))

(defun slack-relative-time--adopt (buffer)
  "Give the time stamps already in BUFFER their time, from their message."
  (with-current-buffer buffer
    (let ((inhibit-read-only t))
      (slack-relative-time--map-stamps
       (lambda (beg end)
         (-when-let (ts (and (not (get-text-property beg 'slack-relative-time-stamp))
                             (get-text-property beg 'ts)))
           (put-text-property beg end 'slack-relative-time-stamp (string-to-number ts))))))))

(defun slack-relative-time--buffers ()
  "Return the live Slack buffers."
  (--filter (with-current-buffer it
              (derived-mode-p 'slack-mode 'slack-buffer-mode))
            (buffer-list)))

(defun slack-relative-time--refresh-all ()
  "Update the times shown in every Slack buffer.
A buffer that fails does not keep the others from it."
  (dolist (buffer (slack-relative-time--buffers))
    (with-demoted-errors "slack-relative-time: %S"
      (slack-relative-time-refresh buffer))))

;;;###autoload
(define-minor-mode slack-relative-time-mode
  "Show the times of Slack messages and threads as how long ago they were."
  :global t
  :group 'slack
  (when (timerp slack-relative-time--timer)
    (cancel-timer slack-relative-time--timer))
  (setq slack-relative-time--timer
        (and slack-relative-time-mode
             (run-with-timer slack-relative-time-refresh-interval
                             slack-relative-time-refresh-interval
                             #'slack-relative-time--refresh-all)))
  (if slack-relative-time-mode
      (progn
        (advice-add 'lui-time-stamp :around #'slack-relative-time--stamp)
        (mapc #'slack-relative-time--adopt (slack-relative-time--buffers)))
    (advice-remove 'lui-time-stamp #'slack-relative-time--stamp))
  (slack-relative-time--refresh-all))

(provide 'slack-relative-time)
;;; slack-relative-time.el ends here
