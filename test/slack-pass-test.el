;;; slack-pass-test.el --- tests for credentials in password-store -*- lexical-binding: t; -*-

;; `pass' is a script that keeps entries as files of a temporary
;; directory, so no password store is read or written.

(require 'ert)
(require 'slack)
(require 'slack-pass)

(defconst slack-pass-test--script "#!/bin/sh
cd \"$(dirname \"$0\")\" || exit 1
for entry; do :; done
case $1 in
  show) cat \"$entry\" ;;
  insert) cat > \"$entry\" ;;
esac
" "A `pass' whose entries are files beside it.")

(defun slack-pass-test--save (credentials)
  "Save CREDENTIALS with the test's `pass'; return the last message.
The entries \"workspace\" and \"session\" hold old values first."
  (let* ((directory (file-name-as-directory (make-temp-file "slack-pass-test" t)))
         (exec-path (cons directory exec-path))
         (slack-workspaces '(("test" :team-id "T99999" :entry "workspace")))
         (slack-pass-session-entry "session")
         (said nil))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "pass" directory)
            (insert slack-pass-test--script))
          (set-file-modes (expand-file-name "pass" directory) #o700)
          (with-temp-file (expand-file-name "workspace" directory)
            (insert "password\ntoken: old\nnotes: keep\n"))
          (with-temp-file (expand-file-name "session" directory)
            (insert "password\ncookie: old\n"))
          (cl-letf (((symbol-function 'message)
                     (lambda (&rest args) (setq said (apply #'format-message args)))))
            (slack-pass-save-credentials credentials)
            (with-timeout (10 (error "The credentials were not saved in time"))
              (while (not said)
                (accept-process-output nil 0.05))))
          (list said
                (with-temp-buffer
                  (insert-file-contents (expand-file-name "workspace" directory))
                  (buffer-string))
                (with-temp-buffer
                  (insert-file-contents (expand-file-name "session" directory))
                  (buffer-string))))
      (delete-directory directory t))))

(ert-deftest slack-pass-test-save ()
  "The tokens go to the entry of the workspace, the cookie to the session's."
  (skip-unless (and (executable-find "python3") (file-executable-p "/bin/sh")))
  (should (equal (slack-pass-test--save '(:team-id "T99999" :token "new" :enterprise-token "ent"
                                          :cookie "fresh"))
                 '("Slack: test credentials saved"
                   "password\ntoken: new\nnotes: keep\nenterprise-token: ent\n"
                   "password\ncookie: fresh\n")))
  ;; without a cookie nothing is written
  (let ((result (slack-pass-test--save '(:team-id "T99999" :token "new"))))
    (should (string-search "not saved: Incomplete credentials" (car result)))
    (should (equal (cadr result) "password\ntoken: old\nnotes: keep\n"))))

(ert-deftest slack-pass-test-save-unknown-team ()
  "The credentials of a team that is no workspace are not saved."
  (should (string-search "no workspace of `slack-workspaces' has team T00000"
                         (let ((text-quoting-style 'grave))
                           (car (slack-pass-test--save '(:team-id "T00000" :token "new" :cookie "c")))))))

(ert-deftest slack-pass-test-refresh-workspace ()
  "Refreshing a workspace makes its team current while it refreshes."
  (let ((slack-current-team 'another)
        (refreshed nil))
    (cl-letf (((symbol-function 'slack-register-workspace) (lambda (name) (intern name)))
              ((symbol-function 'slack-refresh-token)
               (lambda () (push slack-current-team refreshed))))
      (slack-refresh-workspace "test")
      (should (equal refreshed '(test)))
      (should (eq slack-current-team 'another)))))

;;; slack-pass-test.el ends here
