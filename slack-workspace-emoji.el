;;; slack-workspace-emoji.el --- show the emoji of a workspace  -*- lexical-binding: t; -*-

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

;; `slack-workspace-emoji-mode' shows the emoji of the workspaces as
;; images in Slack buffers, and the standard emoji that emojify has no
;; image for as text, in the emoji font of the system.
;;
;; `slack-buffer-emojify' downloads the image of every emoji of the
;; workspace first, in bursts of 200 processes.  A large workspace has
;; tens of thousands, and Slack can take that for scraping and sign the
;; user out.  This mode refuses that download.  It asks once for their
;; names, see slack-emoji-list.el, and fetches the images of those that
;; show up, a few in an hour, see slack-emoji-image.el.

;;; Code:

(require 'dash)
(require 'eieio)
(require 'thingatpt)
(require 'slack-util)
(require 'slack-team)
(require 'slack-buffer)
(require 'slack-emoji)
(require 'slack-emoji-image)
(require 'slack-emoji-list)
(eval-when-compile (require 'emojify))

(defvar slack-workspace-emoji-mode)
(defvar emojify-current-point)
(defvar emojify-display-style)
(defvar emojify-emojis)
(defvar emojify-mode)
(defvar emojify-region-beg)
(defvar emojify-region-end)
(defvar emojify-regexps)
(declare-function ad-activate "advice" (function &optional compile))
(declare-function ad-disable-advice "advice" (function class name))
(declare-function ad-enable-advice "advice" (function class name))
(declare-function ad-find-advice "advice" (function class name))
(declare-function emojify--get-image-background "emojify" (beg end))
(declare-function emojify--get-unicode-display "emojify" (data &rest ignored))
(declare-function emojify-default-font-height "emojify" ())
(declare-function emojify-redisplay-emojis-in-region "emojify" (&optional beg end))
(declare-function slack-emoji-firefox-import "slack-emoji-firefox" (&optional quiet))

(defconst slack-workspace-emoji-regexp ":[[:alnum:]+_'-]+:\\(?::skin-tone-[2-6]:\\)?"
  "Regexp of the emoji in messages: a name, then maybe the skin tone.
Names of workspace emoji can have an apostrophe, which emojify's own
regexp leaves out.")

(defconst slack-workspace-emoji--skin-tones
  '(("2" . "1F3FB") ("3" . "1F3FC") ("4" . "1F3FD") ("5" . "1F3FE") ("6" . "1F3FF"))
  "Numbers of the skin tones in messages, and the code points of each.")

(defvar slack-workspace-emoji--entries (make-hash-table :test 'equal)
  "Data made for emojify, by a cons of the team ID and the text of the emoji.")

(defvar slack-workspace-emoji--timer nil
  "Timer that keeps the lists current, or nil.")

(defvar slack-workspace-emoji--redisplay-timer nil
  "Idle timer that shows the emoji known since, or nil.")

(defvar slack-workspace-emoji--imported nil
  "Non-nil once the cache of Firefox was read in this session.")

;;; Data for emojify

(defun slack-workspace-emoji--team-id ()
  "Return the ID of the team of the current buffer, or else of the current team."
  (if (and (bound-and-true-p slack-current-buffer)
           (slot-boundp slack-current-buffer 'team-id))
      (oref slack-current-buffer team-id)
    (-when-let (team (or slack-current-team (car (hash-table-values slack-teams-by-token))))
      (oref team id))))

(defun slack-workspace-emoji--entry (text key value)
  "Return data with which emojify shows TEXT as VALUE.
KEY is \"image\" for a file, or \"unicode\" for a text."
  (let ((entry (make-hash-table :test 'equal)))
    (puthash "name" (string-trim text ":" ":") entry)
    (puthash "emoji" text entry)
    (puthash "style" "github" entry)
    (puthash key value entry)
    entry))

(defun slack-workspace-emoji--make-entry (team-id text)
  "Return data with which emojify shows TEXT in the buffers of TEAM-ID, or nil.
The image of a workspace emoji is fetched later when it is not saved."
  (save-match-data
    (let* ((toned (string-match "\\`:\\(.+\\)::skin-tone-\\([2-6]\\):\\'" text))
           (tone (and toned (cdr (assoc (match-string 2 text)
                                        slack-workspace-emoji--skin-tones))))
           (name (if toned (match-string 1 text) (substring text 1 -1))))
      (pcase (slack-emoji-list-resolve team-id name)
        (`(custom . ,url)
         (if (slack-emoji-image-saved-p url)
             (slack-workspace-emoji--entry text "image" (slack-emoji-image-file url))
           (slack-emoji-image-want url)
           nil))
        (`(standard . ,standard)
         (let* ((data (gethash standard (slack-emoji-list-standard)))
                (with-tone (and tone (cdr (assoc tone (cdr data))))))
           (cond
            (with-tone (slack-workspace-emoji--entry text "unicode" with-tone))
            ((and (bound-and-true-p emojify-emojis)
                  (gethash (format ":%s:" standard) emojify-emojis)))
            (data (slack-workspace-emoji--entry text "unicode" (car data))))))))))

(defun slack-workspace-emoji--get (text)
  "Return data for TEXT, an emoji that emojify does not know, or nil."
  (when (string-match-p "\\`:.+:\\'" text)
    (let ((key (cons (slack-workspace-emoji--team-id) text)))
      (or (gethash key slack-workspace-emoji--entries)
          (-when-let (entry (slack-workspace-emoji--make-entry (car key) text))
            (puthash key entry slack-workspace-emoji--entries))))))

;;; emojify

(defun slack-workspace-emoji--text-display (emoji &rest _)
  "Return the text of EMOJI, for one that has no image."
  (when (eq emojify-display-style 'image)
    (emojify--get-unicode-display emoji)))

(defun slack-workspace-emoji--set-regexp (&rest _)
  "Have emojify look for the emoji of messages, unless the mode is off.
Its data starts with the regexp of names between colons."
  (when (bound-and-true-p emojify-regexps)
    (setcar emojify-regexps (if (bound-and-true-p slack-workspace-emoji-mode)
                                slack-workspace-emoji-regexp
                              ":[[:alnum:]+_-]+:"))))

(defun slack-workspace-emoji--set-image-property (beg end property value)
  "Set PROPERTY of the emoji images from BEG to END.
VALUE is called with the start and end of each.  An emoji shown as text
has no such property: emojify itself takes its text for an image, and
fails."
  (emojify-do-for-emojis-in-region beg end
    (let ((display (get-text-property emoji-start 'display)))
      (when (eq (car-safe display) 'image)
        (plist-put (cdr display) property (funcall value emoji-start emoji-end))))))

(defun slack-workspace-emoji--update-background (&optional beg end)
  "Give the emoji images from BEG to END the background of their text."
  (when (eq emojify-display-style 'image)
    ;; emojify asks where these were before it moved point
    (let ((emojify-current-point (point))
          (emojify-region-beg (and (region-active-p) (region-beginning)))
          (emojify-region-end (and (region-active-p) (region-end))))
      (save-match-data
        (save-restriction
          (widen)
          (slack-workspace-emoji--set-image-property
           beg end :background #'emojify--get-image-background))))))

(defun slack-workspace-emoji--resize (&rest _)
  "Fit the emoji images of the buffer to the height of its font."
  (when (bound-and-true-p emojify-mode)
    (let ((height (emojify-default-font-height)))
      (slack-workspace-emoji--set-image-property
       (point-min) (point-max) :height (lambda (_beg _end) height)))))

(defconst slack-workspace-emoji--advice
  '((emojify-get-emoji :after-until slack-workspace-emoji--get)
    (emojify-set-emoji-data :after slack-workspace-emoji--set-regexp)
    (emojify--get-text-display-props :after-until slack-workspace-emoji--text-display)
    (emojify--update-emojis-background-in-region
     :override slack-workspace-emoji--update-background)
    (text-scale-increase :after slack-workspace-emoji--resize))
  "Advice that the mode adds, as lists of the arguments of `advice-add'.")

(defun slack-workspace-emoji--set-up-emojify ()
  "Add the advice to emojify when the mode is on, and remove it when it is off."
  (when (featurep 'emojify)
    (pcase-dolist (`(,function ,_how ,advice) slack-workspace-emoji--advice)
      (advice-remove function advice))
    ;; what `slack-workspace-emoji--resize' replaces
    (when (ad-find-advice 'text-scale-increase 'after 'emojify-resize-emojis)
      (funcall (if slack-workspace-emoji-mode #'ad-disable-advice #'ad-enable-advice)
               'text-scale-increase 'after 'emojify-resize-emojis)
      (ad-activate 'text-scale-increase))
    (when slack-workspace-emoji-mode
      (pcase-dolist (`(,function ,how ,advice) slack-workspace-emoji--advice)
        (advice-add function how advice)))
    (slack-workspace-emoji--set-regexp)
    (when slack-workspace-emoji-mode
      (slack-emoji-install-shortcode-boundary-rule))))

(defun slack-workspace-emoji--redisplay ()
  "Show the emoji that Slack buffers still have as text, if they are known now."
  (setq slack-workspace-emoji--redisplay-timer nil)
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when (and (bound-and-true-p emojify-mode)
                 (string-prefix-p "slack-" (symbol-name major-mode)))
        (save-excursion
          (goto-char (point-min))
          ;; emojify does whole lines
          (let ((done 0))
            (while (re-search-forward slack-workspace-emoji-regexp nil t)
              (let ((beg (match-beginning 0))
                    (end (match-end 0)))
                (when (and (> beg done) (not (get-text-property beg 'emojified)))
                  (setq done (line-end-position))
                  (emojify-redisplay-emojis-in-region beg end))
                (goto-char end)))))))))

(defun slack-workspace-emoji--redisplay-soon ()
  "Show the emoji known since once Emacs is idle."
  (unless slack-workspace-emoji--redisplay-timer
    (setq slack-workspace-emoji--redisplay-timer
          (run-with-idle-timer 1 nil #'slack-workspace-emoji--redisplay))))

(defun slack-workspace-emoji--list-changed ()
  "Take the new emoji in, with the images that Firefox has of them."
  (clrhash slack-workspace-emoji--entries)
  (slack-workspace-emoji--redisplay-soon)
  (slack-emoji-firefox-import t))

;;; The mode

(defun slack-workspace-emoji--maintain ()
  "Ask for the lists that are missing or old.
The first time in a session, also read the cache of Firefox."
  (slack-emoji-list-refresh (slack-team-connected-list))
  (unless slack-workspace-emoji--imported
    (setq slack-workspace-emoji--imported t)
    (slack-emoji-firefox-import t)))

;;;###autoload
(define-minor-mode slack-workspace-emoji-mode
  "Show the emoji of the workspaces, and pick them, without downloading them all.
Turn on `emojify-mode' in the Slack buffers that are to show them, and
leave `slack-buffer-emojify' nil."
  :global t
  :group 'slack
  (--each (list slack-workspace-emoji--timer slack-workspace-emoji--redisplay-timer)
    (when (timerp it)
      (cancel-timer it)))
  (setq slack-workspace-emoji--timer nil
        slack-workspace-emoji--redisplay-timer nil)
  (if slack-workspace-emoji-mode
      (progn
        (add-hook 'slack-emoji-image-saved-hook #'slack-workspace-emoji--redisplay-soon)
        (add-hook 'slack-emoji-list-change-hook #'slack-workspace-emoji--list-changed)
        ;; the teams need some time to connect
        (setq slack-workspace-emoji--timer
              (run-with-timer 120 3600 #'slack-workspace-emoji--maintain))
        (with-eval-after-load 'emojify
          (slack-workspace-emoji--set-up-emojify))
        (slack-workspace-emoji--redisplay-soon))
    (remove-hook 'slack-emoji-image-saved-hook #'slack-workspace-emoji--redisplay-soon)
    (remove-hook 'slack-emoji-list-change-hook #'slack-workspace-emoji--list-changed)
    (slack-emoji-image-stop)
    (slack-workspace-emoji--set-up-emojify)))

;;; Commands

(defun slack-workspace-emoji-read-team ()
  "Return the team of the current buffer, or else one that the user chooses."
  (if (bound-and-true-p slack-current-buffer)
      (slack-buffer-team slack-current-buffer)
    (slack-team-select)))

;;;###autoload
(defun slack-workspace-emoji-refresh (team)
  "Ask for the emoji of TEAM now, whatever the age of its list."
  (interactive (list (slack-workspace-emoji-read-team)))
  (slack-emoji-list-fetch team))

(defun slack-workspace-emoji--name-at-point ()
  "Return the name of the emoji at point, in a reaction or a text, or nil."
  (-if-let (reaction (get-text-property (point) 'reaction))
      (oref reaction name)
    (-when-let (text (or (get-text-property (point) 'emojify-text)
                         (and (thing-at-point-looking-at slack-workspace-emoji-regexp 80)
                              (match-string-no-properties 0))))
      (car (split-string (string-trim text ":" ":") "::")))))

(defun slack-workspace-emoji--without-image (team-id)
  "Return the names of the emoji of TEAM-ID whose image is not saved."
  (let ((names nil))
    (maphash (lambda (name value)
               (when (and (string-prefix-p "https://" value)
                          (not (slack-emoji-image-saved-p value)))
                 (push name names)))
             (slack-emoji-list-of-team team-id))
    names))

;;;###autoload
(defun slack-workspace-emoji-download (team name)
  "Fetch the image of the emoji NAME of TEAM, as soon as the budget allows it.
See `slack-emoji-image-demand-limit'.  Interactively, NAME is the emoji
at point, or else one that the user chooses."
  (interactive
   (let ((team (slack-workspace-emoji-read-team)))
     (list team (or (slack-workspace-emoji--name-at-point)
                    (completing-read "Workspace emoji: "
                                     (slack-workspace-emoji--without-image (oref team id))
                                     nil t)))))
  (pcase (slack-emoji-list-resolve (oref team id) name)
    (`(custom . ,url)
     (if (slack-emoji-image-saved-p url)
         (message "Slack: the image of :%s: is already saved" name)
       (slack-emoji-image-demand url)
       (message "Slack: fetching the image of :%s:; %s" name (slack-emoji-image-stats))))
    (_ (user-error ":%s: is no emoji of the workspace" name))))

(provide 'slack-workspace-emoji)
;;; slack-workspace-emoji.el ends here
