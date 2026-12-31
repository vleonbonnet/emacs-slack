;;; slack-download-test.el --- tests for downloads -*- lexical-binding: t; -*-

;; The process that downloads and the clock are stubbed.

(require 'ert)
(require 'slack)

(defmacro slack-download-test--with-curl (&rest body)
  "Run BODY with `started', the arguments of each curl started, newest first."
  (declare (indent 0) (debug t))
  `(let ((started nil))
     (cl-letf (((symbol-function 'executable-find) (lambda (name &rest _) name))
               ((symbol-function 'start-process)
                (lambda (_name _buffer &rest args) (push args started) nil))
               ((symbol-function 'set-process-sentinel) #'ignore))
       ,@body)))

(ert-deftest slack-download-test-credentials-only-for-slack ()
  "The token and the cookie go to Slack's hosts over https, and to no other."
  (slack-test-with-registered-team (team channel)
    (ignore channel)
    (pcase-dolist (`(,url . ,sent)
                   '(("https://files.slack.com/files-pri/T99999-F1/a.png" . t)
                     ("https://FILES.SLACK.COM/files-pri/T99999-F1/a.png" . t)
                     ("https://avatars.slack-edge.com/a.png" . t)
                     ("http://files.slack.com/files-pri/T99999-F1/a.png" . nil)
                     ("https://slack.example.com/a.png" . nil)
                     ("https://notslack.com/a.png" . nil)
                     ("https://slack.com.example.org/a.png" . nil)
                     ("https://example.org/slack.com/a.png" . nil)))
      (slack-download-test--with-curl
        (slack-url-copy-file url "/nowhere" team :token "xoxc-test" :cookie "secret")
        (let ((arguments (string-join (car started) " ")))
          (ert-info (url)
            (should (eq sent (and (string-search "xoxc-test" arguments) t)))
            (should (eq sent (and (string-search "d=secret" arguments) t)))))))))

(ert-deftest slack-download-test-limit ()
  "Slack sees no more downloads than the limit in a window; other hosts are not counted."
  (slack-test-with-registered-team (team channel)
    (ignore channel)
    (slack-download-test--with-curl
      (let ((slack-download-limit 2)
            (slack-download-limit-window 3600)
            (slack-download-limit--started nil)
            (slack-download-limit--dropped 0)
            (now 1000.0)
            (warnings nil))
        (cl-letf (((symbol-function 'float-time) (lambda (&rest _) now))
                  ((symbol-function 'slack-log)
                   (lambda (text &rest _) (push text warnings))))
          (cl-flet ((download (host) (slack-url-copy-file (format "https://%s/a.png" host) "/nowhere" team)))
            (dotimes (_ 3) (download "files.slack.com"))
            (should (= 2 (length started)))
            (should (= 1 slack-download-limit--dropped (length warnings)))
            (download "example.org")
            (should (= 3 (length started)))
            (setq now 4601.0)
            (dotimes (_ 3) (download "avatars.slack-edge.com"))
            (should (= 5 (length started)))
            (should (string-match-p "2 of 2 .* 2 dropped" (slack-download-stats)))))))))

(ert-deftest slack-download-test-no-limit-by-default ()
  "Without a limit every download starts, and none is remembered."
  (slack-test-with-registered-team (team channel)
    (ignore channel)
    (slack-download-test--with-curl
      (let ((slack-download-limit--started nil))
        (should-not (default-value 'slack-download-limit))
        (dotimes (_ 9) (slack-url-copy-file "https://files.slack.com/a.png" "/nowhere" team))
        (should (= 9 (length started)))
        (should-not slack-download-limit--started)))))

;;; slack-download-test.el ends here
