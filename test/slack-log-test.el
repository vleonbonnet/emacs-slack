;;; slack-log-test.el --- tests for the log buffers -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack-log)

(defmacro slack-log-test--with-buffer (name &rest body)
  "Run BODY with NAME bound to the log buffer name of a test team, `team'."
  (declare (indent 1) (debug t))
  `(let* ((team (slack-create-team (list :name "test-log" :token "xoxc-test")))
          (slack-log-logger nil)
          (slack-log-level 'info)
          (,name (slack-log-buffer-name team)))
     (unwind-protect
         (progn ,@body)
       (when (get-buffer ,name)
         (kill-buffer ,name)))))

(ert-deftest slack-log-test-caps-entries-and-buffer ()
  "A long entry is cut, and the log buffer keeps only its newest whole lines."
  (slack-log-test--with-buffer name
    (let ((slack-log-entry-max 100)
          (slack-log-buffer-max 1000))
      (slack-log (make-string 5000 ?x) team :level 'info)
      (with-current-buffer name
        (should (< (buffer-size) 300))
        (should (string-search "… [4900 more characters]" (buffer-string))))
      (dotimes (i 50)
        (slack-log (format "line %d" i) team :level 'info))
      (with-current-buffer name
        (should (<= (buffer-size) 1000))
        (should (string-search "line 49 -" (buffer-string)))
        (should-not (string-search "line 0 -" (buffer-string)))
        (should (eq (char-after (point-min)) ?\[))))))

(ert-deftest slack-log-test-keeps-everything-by-default ()
  "Without limits, entries and the buffer stay whole."
  (slack-log-test--with-buffer name
    (dotimes (_ 3)
      (slack-log (make-string 5000 ?x) team :level 'info))
    (with-current-buffer name
      (should (> (buffer-size) 15000)))))

(ert-deftest slack-log-test-hidden-buffers ()
  "The names of the log buffers start with a space when they are hidden."
  (let ((slack-log-hide-buffers t))
    (slack-log-test--with-buffer name
      (should (equal name " *slack-log: test-log*"))
      (should (equal (slack-event-log-buffer-name team) " *slack-event-log: test-log*"))))
  (slack-log-test--with-buffer name
    (should (equal name "*slack-log: test-log*"))))

;;; slack-log-test.el ends here
