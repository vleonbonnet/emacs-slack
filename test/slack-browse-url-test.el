;;; slack-browse-url-test.el --- tests for Slack links followed anywhere -*- lexical-binding: t; -*-

;; Slack, the browser and the workspaces are stubbed: nothing connects.

(require 'ert)
(require 'slack)
(require 'slack-browse-url)
(require 'slack-org-link)

(defconst slack-browse-url-test--message
  "https://test-team.slack.com/archives/C11111/p1730182493679269"
  "A permalink to the first message of a thread.")

(defun slack-browse-url-test--team (name token)
  "Register and return the workspace NAME with TOKEN, not connected."
  (let ((team (make-instance 'slack-team :name name :token token)))
    (oset team ws (make-instance 'slack-team-ws))
    (puthash token team slack-teams-by-token)
    team))

(defun slack-browse-url-test--connect (team id domain)
  "Mark TEAM connected as the workspace ID at DOMAIN."
  (oset team authorize-request nil)
  (oset team id id)
  (oset team domain domain)
  (puthash id (oref team token) slack-tokens-by-id)
  (oset (oref team ws) connected t))

(defmacro slack-browse-url-test--with-teams (&rest body)
  "Run BODY with the workspaces `team' and `other', neither connected.
BODY sees `opened', `browsed' and `started': the links given to
`slack-open-url', the links given to a browser and the workspaces
started."
  (declare (indent 0) (debug t))
  `(let* ((slack-teams-by-token (make-hash-table :test 'equal))
          (slack-tokens-by-id (make-hash-table :test 'equal))
          (slack-workspaces '(("Test" :domain "test-team" :team-id "T99999")
                              ("Other" :domain "other-team")))
          (slack-browse-url--pending nil)
          (team (slack-browse-url-test--team "Test" "xoxc-test"))
          (other (slack-browse-url-test--team "Other" "xoxc-other"))
          opened browsed started)
     (ignore other)
     (unwind-protect
         (cl-letf (((symbol-function 'slack-open-url) (lambda (url) (push url opened)))
                   ((symbol-function 'browse-url-with-browser-kind)
                    (lambda (kind url &optional _arg) (push (cons kind url) browsed)))
                   ((symbol-function 'slack-start)
                    (lambda (&optional team)
                      (push team started)
                      (let ((request (make-instance 'slack-request-request :url "test" :team team)))
                        (oset request response (make-request-response))
                        (oset team authorize-request request))))
                   ((symbol-function 'message) #'ignore))
           ,@body)
       (slack-browse-url--cancel))))

(ert-deftest slack-browse-url-test-mode ()
  "The mode routes Slack links to emacs-slack, except to an external browser, and undoes it."
  (let ((browse-url-handlers nil)
        (browse-url-default-handlers nil)
        (slack-browse-url-mode nil))
    (slack-browse-url-mode 1)
    (slack-browse-url-mode 1)
    (should (equal browse-url-handlers '((slack-url-parse . slack-browse-url))))
    (should (eq (browse-url-select-handler slack-browse-url-test--message) 'slack-browse-url))
    (should (eq (browse-url-select-handler slack-browse-url-test--message 'internal) 'slack-browse-url))
    (should-not (browse-url-select-handler slack-browse-url-test--message 'external))
    (should-not (browse-url-select-handler "https://example.com/"))
    (slack-browse-url-mode -1)
    (should-not browse-url-handlers)))

(ert-deftest slack-browse-url-test-connected ()
  "With its workspace connected, a link opens at once under the workspace's domain."
  (slack-browse-url-test--with-teams
    (slack-browse-url-test--connect team "T99999" "test-team")
    (slack-browse-url "https://app.slack.com/client/T99999/C11111/thread/C11111-1730182493.679269")
    (slack-browse-url "https://test-team.slack.com/archives/C11111")
    (should (equal opened
                   (list "https://test-team.slack.com/archives/C11111/"
                         (concat slack-browse-url-test--message
                                 "?thread_ts=1730182493.679269&cid=C11111"))))
    (should-not (or browsed started slack-browse-url--pending))))

(ert-deftest slack-browse-url-test-profile ()
  "A profile link opens the profile in its workspace."
  (slack-browse-url-test--with-teams
    (slack-browse-url-test--connect team "T99999" "test-team")
    (let (shown)
      (cl-letf (((symbol-function 'slack-create-user-profile-buffer) #'list)
                ((symbol-function 'slack-buffer-display) (lambda (buffer) (push buffer shown))))
        (slack-browse-url "https://test-team.slack.com/team/U11111"))
      (should (equal shown (list (list team "U11111")))))))

(ert-deftest slack-browse-url-test-open-failure ()
  "A link emacs-slack fails to open goes to the external browser, once."
  (slack-browse-url-test--with-teams
    (slack-browse-url-test--connect team "T99999" "test-team")
    (cl-letf (((symbol-function 'slack-open-url) (lambda (_url) (error "Boom"))))
      (slack-browse-url slack-browse-url-test--message))
    (should (equal browsed (list (cons 'external slack-browse-url-test--message))))))

(ert-deftest slack-browse-url-test-connects-first ()
  "A link of a workspace not connected starts it and opens once it connects."
  (slack-browse-url-test--with-teams
    (slack-browse-url slack-browse-url-test--message)
    (should (equal started (list team)))
    (slack-browse-url--poll)
    (should-not opened)
    ;; a second click while it connects does not start it again
    (slack-browse-url slack-browse-url-test--message)
    (should (equal started (list team)))
    (slack-browse-url-test--connect team "T99999" "test-team")
    (slack-browse-url--poll)
    (should (equal opened (list (concat slack-browse-url-test--message
                                        "?thread_ts=1730182493.679269&cid=C11111"))))
    (should-not (or browsed slack-browse-url--pending))))

(ert-deftest slack-browse-url-test-not-connecting ()
  "A link goes to the browser on timeout, a dropped workspace or a failed connection."
  (slack-browse-url-test--with-teams
    (let ((url "https://test-team.slack.com/archives/C11111"))
      (slack-browse-url url)
      (setf (plist-get slack-browse-url--pending :deadline) (1- (float-time)))
      (slack-browse-url--poll)
      (should (equal browsed (list (cons 'external url))))
      ;; as `slack-drop-team-on-invalid-auth' leaves a refused login
      (slack-browse-url url)
      (remhash "xoxc-test" slack-teams-by-token)
      (slack-browse-url--poll)
      (should (= 2 (length browsed)))
      (puthash "xoxc-test" team slack-teams-by-token)
      (oset team authorize-request nil)
      (slack-browse-url url)
      (oset team authorize-request nil)
      (slack-browse-url--poll)
      (should (= 3 (length browsed)))
      (should (equal started (list team team)))
      (should-not (or opened slack-browse-url--pending)))))

(ert-deftest slack-browse-url-test-unknown-workspace ()
  "A link naming no known workspace starts them all and opens in the first to connect."
  (slack-browse-url-test--with-teams
    (let ((url "https://example-org.enterprise.slack.com/archives/C11111"))
      (slack-browse-url url)
      (should (equal (-sort #'string< (--map (oref it name) started)) '("Other" "Test")))
      (slack-browse-url-test--connect other "T88888" "other-team")
      (slack-browse-url--poll)
      (should (equal opened (list (concat url "/"))))
      (clrhash slack-teams-by-token)
      (slack-browse-url url)
      (should (equal browsed (list (cons 'external url)))))))

(ert-deftest slack-browse-url-test-fallbacks ()
  "With the mode, the browser fallbacks of emacs-slack ask for an external browser.
Its own links go through `browse-url', and so to the mode's handler."
  (slack-browse-url-test--with-teams
    (slack-browse-url-test--connect team "T99999" "test-team")
    (let ((room (make-instance 'slack-channel :id "C11111"))
          (slack-open-message-with-browser t)
          (slack-org-open-in-browser-fallback t)
          handled)
      (cl-letf (((symbol-function 'slack-room-ranges) #'ignore)
                ((symbol-function 'slack-ranges-contain-p) (lambda (&rest _) t))
                ((symbol-function 'slack-room-display) (lambda (_room _team callback) (funcall callback)))
                ((symbol-function 'slack-buffer-goto) #'ignore)
                ((symbol-function 'slack-get-ts) (lambda () "1730182400.000000"))
                ((symbol-function 'slack-message-copy-link)
                 (lambda (callback) (funcall callback slack-browse-url-test--message)))
                ((symbol-function 'browse-url) (lambda (url &rest _) (push url handled))))
        (let ((slack-browse-url-mode t))
          (slack-open-message team room "1730182493.679269" nil)
          (slack-jump-to-app)
          (slack-open-url-or-browse-url slack-browse-url-test--message)
          (slack-org--open-message "https://test-team.slack.com/archives/C11111/"))
        (should (equal browsed
                       (list (cons 'external slack-browse-url-test--message)
                             (cons 'external (concat slack-browse-url-test--message "?cid=C11111")))))
        (should (equal handled (list "https://test-team.slack.com/archives/C11111/"
                                     slack-browse-url-test--message)))
        (should-not opened)
        ;; without the mode, `browse-url' chooses the browser
        (setq handled nil browsed nil)
        (let ((slack-browse-url-mode nil))
          (slack-jump-to-app)
          (slack-org--open-message slack-browse-url-test--message))
        (should (equal handled (list slack-browse-url-test--message)))
        (should (equal opened (list slack-browse-url-test--message)))
        (should-not browsed)))))

;;; slack-browse-url-test.el ends here
