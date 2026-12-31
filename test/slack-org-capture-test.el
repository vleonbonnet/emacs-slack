;;; slack-org-capture-test.el --- tests for capturing Slack messages -*- lexical-binding: t; -*-

(require 'ert)
(require 'org-capture)
(require 'slack-org-capture)
(require 'slack-message-buffer)

(ert-deftest slack-org-capture-test-captures-message-and-region ()
  "The heading links to the message without repeating its line, above the selection."
  (slack-test-with-registered-team (team channel)
    (oset team domain "test-team")
    (let* ((file (make-temp-file "slack-org-capture" nil ".org"))
           (slack-org-capture-key "S")
           (slack-org-capture-text nil)
           (org-stored-links nil)
           (org-store-link-plist nil)
           (org-capture-templates
            `(("S" "Slack" entry (file ,file)
               "* TODO %a%?\n\n%(or slack-org-capture-text \"\")" :immediate-finish t))))
      (unwind-protect
          (with-temp-buffer
            (setq major-mode 'slack-message-buffer-mode)
            (setq-local slack-current-buffer
                        (make-instance 'slack-message-buffer
                                       :team-id "T99999" :room-id (oref channel id)))
            (insert (propertize "image Alice        [2026-01-01 10:00] "
                                'ts "1730182493.679269"
                                'lui-formatted-time-stamp "[2026-01-01 10:00]")
                    "\nhello\n\n\n\nworld\n")
            (goto-char (point-min))
            (let ((transient-mark-mode t))
              (push-mark (point-max) t t)
              (slack-org-capture))
            (should (equal (with-temp-buffer
                             (insert-file-contents file)
                             (string-trim (string-replace "\u200b" "" (buffer-string))))
                           (concat "* TODO [[emacs-slack:https://test-team.slack.com/archives/C99999/"
                                   "p1730182493679269?thread_ts=1730182493.679269&cid=C99999]"
                                   "[Slack message in #chan at [2026-01-01 10:00]]]\n\n"
                                   "#+begin_example\n[2026-01-01 10:00] Alice\nhello\n\nworld\n"
                                   "#+end_example")))
            (should (equal (cadar org-stored-links)
                           "Slack message in #chan at [2026-01-01 10:00]")))
        (when-let* ((buffer (find-buffer-visiting file)))
          (with-current-buffer buffer
            (set-buffer-modified-p nil))
          (kill-buffer buffer))
        (delete-file file)))))

(ert-deftest slack-org-capture-test-without-selection ()
  "Without a selection there is no text to insert."
  (with-temp-buffer
    (insert "hello")
    (should-not (slack-org-capture--selection))))

;;; slack-org-capture-test.el ends here
