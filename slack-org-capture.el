;;; slack-org-capture.el --- capture Slack messages with Org  -*- lexical-binding: t; -*-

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

;; `slack-org-capture' captures the Slack message at point with Org:
;; `%a' is a link to it, described without the text of its line, and
;; `slack-org-capture-text' is the selected conversation:
;;
;;   (add-to-list 'org-capture-templates
;;                '("S" "Slack message" entry (file "")
;;                  "* TODO %a%?\n\n%(or slack-org-capture-text \"\")"))
;;   (setq slack-org-capture-key "S")

;;; Code:

(require 'ol)
(require 's)
(require 'slack-org-link)

(declare-function org-capture "org-capture" (&optional goto keys))
(defvar org-capture-link-is-already-stored)

(defcustom slack-org-capture-key nil
  "Key of the capture template `slack-org-capture' uses, or nil to ask."
  :type '(choice (const :tag "Ask" nil) string)
  :group 'slack-org)

(defvar slack-org-capture-text nil
  "The Slack messages selected for the current capture, or nil.
They are in an example block.")

(defun slack-org-capture--selection ()
  "Return the selected messages in an example block, or nil without a selection.
A header line such as \"image Name   [time]\" becomes \"[time] Name\",
where \"image\" stands for a picture, and blank lines collapse."
  (when (use-region-p)
    (concat "#+begin_example\n"
            (->> (buffer-substring-no-properties (region-beginning) (region-end))
                 (replace-regexp-in-string
                  "^image \\(.*?\\)\\s-+\\(\\[[-0-9]+ [0-9:]+\\]\\) *$" "\\2 \\1")
                 (replace-regexp-in-string "\n\\{3,\\}" "\n\n")
                 s-trim)
            "\n#+end_example")))

(defun slack-org-capture--describe-link ()
  "Take the text of the message out of the description of the stored link.
`slack-org-store-link' ends it with the line at point, whose picture
and time repeat what the link says."
  (let* ((link (plist-get org-store-link-plist :link))
         (line (concat ": " (s-trim (buffer-substring-no-properties
                                     (line-beginning-position)
                                     (line-end-position)))))
         (description (s-chop-suffix line (plist-get org-store-link-plist :description))))
    (when-let* ((stored (assoc link org-stored-links)))
      (setcar (cdr stored) description))
    (setq org-store-link-plist
          (plist-put org-store-link-plist :annotation
                     (org-link-make-string link description)))))

;;;###autoload
(defun slack-org-capture ()
  "Capture the Slack message at point with the template `slack-org-capture-key'.
The template can insert the selected messages, `slack-org-capture-text'."
  (interactive)
  (setq slack-org-capture-text (slack-org-capture--selection))
  (org-store-link nil t)
  (slack-org-capture--describe-link)
  ;; or `org-capture' would store the link again, with its description
  (let ((org-capture-link-is-already-stored t))
    (org-capture nil slack-org-capture-key)))

(provide 'slack-org-capture)
;;; slack-org-capture.el ends here
