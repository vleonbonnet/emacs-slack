;;; slack-workspace-test.el --- tests for the workspaces of an option -*- lexical-binding: t; -*-

;; The password store, the network and the websockets are stubbed.

(require 'ert)
(require 'slack)
(require 'slack-workspace)
(require 'slack-pass)

(defmacro slack-workspace-test--with-tables (&rest body)
  "Run BODY with empty team tables."
  (declare (indent 0) (debug t))
  `(let ((slack-teams-by-token (make-hash-table :test 'equal))
         (slack-tokens-by-id (make-hash-table :test 'equal))
         (slack-presence-timers (make-hash-table :test 'equal))
         (slack-current-team nil))
     ,@body))

(ert-deftest slack-workspace-test-pass-credentials ()
  "Credentials come from the workspace's entry, the cookie from the shared one if any."
  (let ((read nil))
    (cl-letf (((symbol-function 'password-store-get-field)
               (lambda (entry field) (push field read) (concat entry "/" field))))
      (should (equal (slack-pass-credentials '("test" :entry "web/test"))
                     '(:token "web/test/token" :enterprise-token nil :cookie "web/test/cookie")))
      (should-not (member "enterprise-token" read))
      (let ((slack-pass-session-entry "web/session"))
        (should (equal (slack-pass-credentials '("test" :entry "web/test" :enterprise t))
                       '(:token "web/test/token" :enterprise-token "web/test/enterprise-token"
                         :cookie "web/session/cookie"))))
      (should-error (slack-pass-credentials '("test"))))))

(ert-deftest slack-workspace-test-same-credentials-keep-the-team ()
  "The same credentials keep the team and give it the settings; new ones replace it."
  (slack-workspace-test--with-tables
    (let* ((credentials (list :token "xoxc-test" :enterprise-token "xoxe-test" :cookie "cookie-test"))
           (slack-workspace-credentials-function (lambda (_workspace) credentials))
           (slack-workspace-settings '(:mark-as-read-immediately nil :subscribed-channels (every)))
           (slack-workspaces '(("test" :team-id "T99999"
                                :settings (:default t :subscribed-channels (general)))))
           (registered nil)
           (killed nil)
           (team (slack-create-team (append '(:name "Test") credentials))))
      (puthash "xoxc-test" team slack-teams-by-token)
      (cl-letf (((symbol-function 'slack-register-team)
                 (lambda (&rest plist) (push plist registered)))
                ((symbol-function 'slack-workspace-kill-buffers)
                 (lambda (id) (push id killed)))
                ((symbol-function 'slack-ws--close) #'ignore))
        (should (eq (slack-register-workspace "test") team))
        (should-not registered)
        (should-not killed)
        (should (equal (oref team id) "T99999"))
        (should (equal (oref team subscribed-channels) '(general)))
        (should-not (oref team mark-as-read-immediately))
        (should (eq slack-current-team team))
        ;; a rebuild wants another team even so
        (slack-register-workspace "test" t)
        (should (= 1 (length registered)))
        (puthash "xoxc-test" team slack-teams-by-token)
        (setq credentials (plist-put (copy-sequence credentials) :token "xoxc-new"))
        (slack-register-workspace "test")
        (should (member "T99999" killed))
        (should-not (slack-workspace-team "test"))
        (should (equal (plist-get (car registered) :token) "xoxc-new"))
        (should (equal (plist-get (car registered) :id) "T99999"))
        (should (equal (plist-get (car registered) :subscribed-channels) '(general)))
        (should-error (slack-register-workspace "absent"))))))

(ert-deftest slack-workspace-test-team-renamed-by-slack ()
  "A workspace finds its team by name, or by id once Slack named the team."
  (slack-workspace-test--with-tables
    (let ((slack-workspaces '(("work" :team-id "T99999") ("other")))
          (team (slack-create-team '(:name "Work" :token "xoxc-test"))))
      (puthash "xoxc-test" team slack-teams-by-token)
      (should (eq (slack-workspace-team "work") team))
      (should-not (slack-workspace-team "other"))
      (oset team name "Test Team Inc")
      (should-not (slack-workspace-team "work"))
      (oset team id "T99999")
      (should (eq (slack-workspace-team "work") team)))))

(defun slack-workspace-test--busy-team ()
  "A registered team with a connect timer, a presence timer and a pending authorization."
  (let ((team (slack-create-team '(:name "Test" :token "xoxc-test" :cookie "cookie-test")))
        (request (make-instance 'slack-request-request)))
    (oset team id "T99999")
    (oset (oref team ws) connect-timeout-timer (run-at-time 600 nil #'ignore))
    (oset request response (make-request-response))
    (oset team authorize-request request)
    (puthash "xoxc-test" team slack-teams-by-token)
    (puthash "T99999" "xoxc-test" slack-tokens-by-id)
    (puthash "T99999" (run-at-time 600 nil #'ignore) slack-presence-timers)
    team))

(defun slack-workspace-test--retire (team ws timers response)
  "Retire TEAM and check that WS, TIMERS and the request awaiting RESPONSE are closed."
  (let ((closed nil)
        (aborted nil))
    (unwind-protect
        (cl-letf (((symbol-function 'slack-ws--close)
                   (lambda (closed-ws _team &optional close-reconnection)
                     (push (list closed-ws close-reconnection) closed)))
                  ((symbol-function 'request-abort)
                   (lambda (response) (push response aborted))))
          (slack-workspace--retire team)
          (should (equal closed (list (list ws t))))
          (should (equal aborted (list response)))
          (dolist (timer timers)
            (should-not (memq timer timer-list)))
          (should (hash-table-empty-p slack-teams-by-token))
          (should (hash-table-empty-p slack-tokens-by-id))
          (should (hash-table-empty-p slack-presence-timers)))
      (mapc #'cancel-timer timers))))

(ert-deftest slack-workspace-test-retired-team-stays-closed ()
  "Replacing a team closes its websocket for good, its timers and authorization included.
Left running, they would connect the new team, which has the same id."
  (slack-workspace-test--with-tables
    (let ((team (slack-workspace-test--busy-team)))
      (setq slack-current-team team)
      (slack-workspace-test--retire team (oref team ws)
                                    (list (oref (oref team ws) connect-timeout-timer)
                                          (gethash "T99999" slack-presence-timers))
                                    (oref (oref team authorize-request) response))
      (should-not slack-current-team))))

(ert-deftest slack-workspace-test-retires-a-team-of-an-older-class ()
  "A team made before its class got a slot is closed too, though its slots are shifted."
  (slack-workspace-test--with-tables
    (let* ((team (slack-workspace-test--busy-team))
           (index (1+ (cl-position 'priority-users (eieio-class-slots 'slack-team)
                                   :key #'eieio-slot-descriptor-name)))
           (values (append (slack-workspace--values team) nil))
           (old (apply #'record (aref team 0)
                       (append (cl-subseq values 0 (1- index)) (nthcdr index values)))))
      (puthash "xoxc-test" old slack-teams-by-token)
      (should-not (eq (oref team ws) (oref old ws)))
      (slack-workspace-test--retire old (oref team ws)
                                    (list (oref (oref team ws) connect-timeout-timer)
                                          (gethash "T99999" slack-presence-timers))
                                    (oref (oref team authorize-request) response)))))

(ert-deftest slack-workspace-test-kill-buffers ()
  "Only the Slack buffers of the team are killed."
  (let ((mine (generate-new-buffer " *slack-test-mine*"))
        (other (generate-new-buffer " *slack-test-other*")))
    (unwind-protect
        (progn
          (with-current-buffer mine
            (setq-local slack-current-buffer
                        (make-instance 'slack-message-buffer :team-id "T99999" :room-id "C99999")))
          (with-current-buffer other
            (setq-local slack-current-buffer
                        (make-instance 'slack-message-buffer :team-id "T11111" :room-id "C99999")))
          (slack-workspace-kill-buffers "T99999")
          (should-not (buffer-live-p mine))
          (should (buffer-live-p other)))
      (mapc (lambda (buffer) (when (buffer-live-p buffer) (kill-buffer buffer)))
            (list mine other)))))

(ert-deftest slack-workspace-test-register-all ()
  "One workspace failing or skipped does not stop the others, and is reported."
  (let ((slack-workspaces '(("fails") ("quit") ("works")))
        (registered nil)
        (warned nil))
    (cl-letf (((symbol-function 'slack-register-workspace)
               (lambda (name &optional _replace)
                 (pcase name
                   ("fails" (error "No entry"))
                   ("quit" (signal 'quit nil)))
                 (push name registered)))
              ((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warned)))
              ((symbol-function 'message) #'ignore))
      (slack-register-workspaces)
      (should (equal registered '("works")))
      (should (equal warned '("Workspace fails not registered: No entry"))))))

(ert-deftest slack-workspace-test-rebuild ()
  "Rebuilding replaces the team of each registered workspace and starts those that were active.
A failing workspace does not stop the others, and is named in the error."
  (let ((slack-workspaces '(("live") ("idle") ("absent")))
        (teams '(("live" . live-team) ("idle" . idle-team)))
        (replaced nil)
        (started nil)
        (fail nil))
    (cl-letf (((symbol-function 'slack-workspace-team)
               (lambda (name) (cdr (assoc name teams))))
              ((symbol-function 'slack-team-connection-state)
               (lambda (team) (and (eq team 'live-team) 'connected)))
              ((symbol-function 'slack-register-workspace)
               (lambda (name &optional replace)
                 (when (equal name fail) (error "No credentials"))
                 (push (list name replace) replaced)
                 (intern (concat "fresh-" name))))
              ((symbol-function 'slack-start) (lambda (team) (push team started))))
      (slack-rebuild-teams '(slack-room))
      (should (equal (reverse replaced) '(("live" t) ("idle" t))))
      (should (equal started '(fresh-live)))
      (setq replaced nil started nil fail "live")
      (let ((err (should-error (slack-rebuild-teams) :type 'error)))
        (should (string-search "live: No credentials" (cadr err))))
      (should (equal replaced '(("idle" t))))
      (should-not started))))

;;; slack-workspace-test.el ends here
