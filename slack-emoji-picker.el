;;; slack-emoji-picker.el --- choose an emoji of a workspace  -*- lexical-binding: t; -*-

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

;; Choosing an emoji among those of the workspace and the standard ones,
;; each shown next to its name.  `slack-select-emoji' uses it while
;; `slack-workspace-emoji-mode' is on.
;;
;; The images are in an `affixation-function'.  emojify only finds emoji
;; in the text of buffers, and completion interfaces such as Vertico
;; show the candidates in overlays.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'slack-emoji)
(require 'slack-emoji-image)
(require 'slack-emoji-list)

(declare-function emojify--get-completing-read-candidates "emojify" ())

(defun slack-emoji-picker--candidates (team)
  "Return the emoji that TEAM can react with, as \":name: - Name (kind)\".
The first word is what `slack-select-emoji' returns."
  (let ((own (slack-emoji-list-of-team (oref team id)))
        (standard (slack-emoji-list-standard))
        (seen (make-hash-table :test 'equal))
        (candidates nil))
    ;; emojify has better names, and emoji that Slack does not know
    (when (fboundp 'emojify--get-completing-read-candidates)
      (dolist (candidate (emojify--get-completing-read-candidates))
        (let ((code (car (split-string candidate " "))))
          (when (or (gethash code slack-emoji-master)
                    (gethash (string-trim code ":" ":") own))
            (puthash code t seen)
            (push candidate candidates)))))
    (pcase-dolist (`(,table . ,kind) `((,standard . "unicode") (,own . "workspace")))
      (maphash (lambda (name _)
                 (let ((code (format ":%s:" name)))
                   (unless (gethash code seen)
                     (puthash code t seen)
                     (push (format "%s - %s (%s)" code name kind) candidates))))
               table))
    candidates))

(defun slack-emoji-picker--prefix (team-id code)
  "Return what to show before the emoji CODE of the workspace TEAM-ID.
That is its image if it is saved, its text, or a blank: showing a list
of emoji fetches none."
  (let* ((name (string-trim code ":" ":"))
         (resolved (slack-emoji-list-resolve team-id name))
         (url (and (eq (car resolved) 'custom) (cdr resolved)))
         (known (and (bound-and-true-p emojify-emojis) (gethash code emojify-emojis)))
         (text (or (and (hash-table-p known) (gethash "unicode" known))
                   (car (gethash (if (eq (car resolved) 'standard) (cdr resolved) name)
                                 (slack-emoji-list-standard))))))
    (cond
     ((and url (slack-emoji-image-saved-p url))
      (concat (propertize " " 'display (create-image (slack-emoji-image-file url) nil nil
                                                     :ascent 'center
                                                     :height (default-font-height)))
              "  "))
     (text (concat text "  "))
     (t "   "))))

(defun slack-emoji-picker-select (team)
  "Read an emoji that TEAM can react with, and return it between colons.
The image of a workspace emoji is then fetched, if it is not saved."
  (slack-emoji-list-standard)
  (when (zerop (hash-table-count slack-emoji-master))
    (slack-emoji-fetch-master-data team))
  (let* ((team-id (oref team id))
         (candidates (slack-emoji-picker--candidates team))
         (affixation (lambda (shown)
                       (--map (list it
                                    (slack-emoji-picker--prefix team-id (car (split-string it " ")))
                                    "")
                              shown)))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      `(metadata (category . slack-emoji)
                                 (affixation-function . ,affixation))
                    (complete-with-action action candidates string predicate))))
         (code (car (split-string (completing-read "Select Emoji: " table nil t) " "))))
    (pcase (and code (slack-emoji-list-resolve team-id (string-trim code ":" ":")))
      (`(custom . ,url)
       (unless (slack-emoji-image-saved-p url)
         (slack-emoji-image-demand url))))
    code))

(provide 'slack-emoji-picker)
;;; slack-emoji-picker.el ends here
