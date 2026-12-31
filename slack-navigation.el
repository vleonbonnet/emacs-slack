;;; slack-navigation.el --- move between links and messages  -*- lexical-binding: t; -*-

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

;; `slack-navigation-mode' moves between the links and the messages of a
;; Slack buffer with M-n and M-p.  To have it everywhere, add it to
;; `slack-mode-hook', for conversations, and to `slack-buffer-mode-hook',
;; for threads and lists.

;;; Code:

(require 'button)
(require 'slack-buffer)

(defvar slack-navigation-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "M-n") #'slack-navigation-next)
    (define-key map (kbd "M-p") #'slack-navigation-previous)
    map)
  "Keymap of `slack-navigation-mode'.")

(defun slack-navigation--go (message-position button limit)
  "Go to MESSAGE-POSITION or to BUTTON, whichever is nearer, or else to LIMIT."
  (let ((targets (delq nil (list message-position (and button (button-start button)))))
        (from (point)))
    (cond (targets
           (goto-char (car (sort targets (lambda (a b) (< (abs (- a from)) (abs (- b from))))))))
          ((= from limit) (message "Nothing more in this direction"))
          (t (goto-char limit)))))

(defun slack-navigation-next ()
  "Go to the next link or message, or to the end of the buffer.
The end is where a message is written."
  (interactive)
  (slack-navigation--go (slack-buffer-next-point (point) (point-max)
                                                 (or (get-text-property (point) 'ts) "0"))
                        (next-button (point))
                        (point-max)))

(defun slack-navigation-previous ()
  "Go to the previous link or message, or to the start of the buffer."
  (interactive)
  (slack-navigation--go (slack-buffer-prev-point (point) (point-min)
                                                 (or (get-text-property (point) 'ts)
                                                     (format-time-string "%s")))
                        (previous-button (point))
                        (point-min)))

;;;###autoload
(define-minor-mode slack-navigation-mode
  ;; A key of the major mode would not work on the name of a user, whose
  ;; text has a `local-map' that hides the major mode's.
  "Move between the links and the messages of a buffer with M-n and M-p."
  :keymap slack-navigation-mode-map)

(provide 'slack-navigation)
;;; slack-navigation.el ends here
