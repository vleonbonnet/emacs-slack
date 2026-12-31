;;; slack-relative-time-test.el --- tests for relative times -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack)
(require 'slack-relative-time)

(defmacro slack-relative-time-test--at (time &rest body)
  "Run BODY with `float-time' and the current date at TIME, in UTC.
TIME is a string such as \"2026-01-07 12:00\".  Setting `now' in BODY
moves the clock."
  (declare (indent 1) (debug t))
  `(let ((zone (getenv "TZ"))
         (now nil)
         (real-float (symbol-function 'float-time))
         (real-format (symbol-function 'format-time-string)))
     (unwind-protect
         (progn
           (set-time-zone-rule "UTC0")
           (setq now (float-time (date-to-time (concat ,time " +0000"))))
           (cl-letf (((symbol-function 'float-time)
                      (lambda (&optional time)
                        (if time (funcall real-float time) now)))
                     ((symbol-function 'format-time-string)
                      (lambda (format &optional time zone)
                        (funcall real-format format (or time (seconds-to-time now)) zone))))
             ,@body))
       (set-time-zone-rule zone))))

(defmacro slack-relative-time-test--with-buffer (&rest body)
  "Run BODY in an empty Slack buffer, and leave the mode off."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (unwind-protect
         (progn
           (slack-buffer-mode)
           (lui-set-prompt "test> ")
           ,@body)
       (slack-relative-time-mode -1))))

(defun slack-relative-time-test--insert (text ts)
  "Insert the message TEXT sent at TS, as the Slack buffers do."
  (let ((lui-time-stamp-format "[%Y-%m-%d %H:%M] ")
        (lui-time-stamp-time (slack-ts-to-time ts)))
    (lui-insert-with-text-properties text 'ts ts)))

(defun slack-relative-time-test--messages ()
  "Return the messages of the buffer, without the prompt."
  (buffer-substring-no-properties (point-min) lui-input-marker))

(ert-deftest slack-relative-time-test-wording ()
  "The wording follows the age, and the day."
  (slack-relative-time-test--at "2026-01-07 12:00"
    (cl-flet ((ago (seconds) (slack-relative-time (- now seconds))))
      (should (equal (ago 30) "just now"))
      (should (equal (ago 60) "1m ago"))
      (should (equal (ago 3599) "59m ago"))
      (should (equal (ago (* 3 3600)) "3h ago"))
      (should (equal (ago (* 5 3600)) "Today at 7:00 AM"))
      (should (equal (ago (* 14 3600)) "Tuesday at 10:00 PM"))
      (should (equal (ago (* 4 86400)) "Saturday at 12:00 PM"))
      (should (equal (ago (* 5 86400)) "on Friday, 2026-01-02")))
    ;; hours win over the day just after midnight
    (setq now (- now (* 11 3600)))
    (should (equal (slack-relative-time (- now 7200)) "2h ago"))))

(ert-deftest slack-relative-time-test-stamps-follow-the-clock ()
  "Time stamps are relative while the mode is on, and stay current."
  (slack-relative-time-test--at "2026-01-07 12:00"
    (slack-relative-time-test--with-buffer
      (let ((ts (format "%d.000100" (- now 125))))
        (slack-relative-time-test--insert "before\n" ts)
        (should (string-search "[2026-01-07 11:57]" (slack-relative-time-test--messages)))
        ;; the messages already there change too
        (slack-relative-time-mode)
        (slack-relative-time-test--insert "after\n" ts)
        (let ((text (slack-relative-time-test--messages)))
          (should (string-match-p "before +2m ago\n" text))
          (should-not (string-search "[2026" text)))
        (setq now (+ now 7200))
        (slack-relative-time--refresh-all)
        (should (string-match-p "before +2h ago\n" (slack-relative-time-test--messages)))
        (should-not (string-search "2m ago" (slack-relative-time-test--messages)))
        (slack-relative-time-mode -1)
        (let ((text (slack-relative-time-test--messages)))
          (should-not (string-search "ago" text))
          (should (string-match-p "before +\\[2026-01-07 11:57\\]" text)))))))

(ert-deftest slack-relative-time-test-replaced-message ()
  "A message replaced later shows its age then, not the one it was drawn with."
  (slack-relative-time-test--at "2026-01-07 12:00"
    (slack-relative-time-test--with-buffer
      (slack-relative-time-mode)
      (let ((ts (format "%d.000100" (- now 125))))
        (slack-relative-time-test--insert "one\n" ts)
        (setq now (+ now 3600))
        (slack-buffer-replace-text "edited\n" (lambda () (equal (get-text-property (point) 'ts) ts)))
        (should (string-match-p "\\`edited +1h ago\n" (slack-relative-time-test--messages)))
        (setq now (+ now 3600))
        (slack-relative-time-refresh)
        (should (string-match-p "\\`edited +2h ago\n" (slack-relative-time-test--messages)))))))

(ert-deftest slack-relative-time-test-other-lui-buffers ()
  "A lui buffer that is not Slack's keeps its own time stamps."
  (slack-relative-time-test--at "2026-01-07 12:00"
    (with-temp-buffer
      (unwind-protect
          (progn
            (lui-mode)
            (lui-set-prompt "test> ")
            (slack-relative-time-mode)
            (slack-relative-time-test--insert "one\n" (format "%d.000100" (- now 125)))
            (should (string-search "[2026-01-07 11:57]" (slack-relative-time-test--messages))))
        (slack-relative-time-mode -1)))))

(ert-deftest slack-relative-time-test-thread-button ()
  "The button of a thread tells the age of the last reply, and follows the clock."
  (slack-relative-time-test--at "2026-01-07 12:00"
    (slack-test-with-registered-team (team channel)
      (ignore channel)
      (let ((message (make-instance 'slack-user-message
                                    :ts (format "%d.000100" (- now 7200))
                                    :thread_ts (format "%d.000100" (- now 7200))
                                    :reply_count 2 :reply_users '("U11111")
                                    :latest_reply (format "%d.000100" (- now 65)))))
        (should (equal (slack-thread-to-string message team) "2 replies from Tester"))
        (slack-relative-time-test--with-buffer
          (slack-relative-time-mode)
          (let ((button (slack-thread-to-string message team)))
            (should (equal button " 2 replies from Tester · 1m ago "))
            (should-not (text-property-any 0 (length button) 'keymap nil button))
            (let ((inhibit-read-only t))
              (goto-char (point-min))
              (insert button "\n")))
          (setq now (+ now 600))
          (slack-relative-time-refresh)
          (should (string-prefix-p " 2 replies from Tester · 11m ago \n"
                                   (slack-relative-time-test--messages)))
          (should (eq slack-message-thread-status-keymap
                      (get-text-property (- (line-end-position 0) 2) 'keymap)))
          (oset message latest-reply "")
          (should (equal (slack-thread-to-string message team) " 2 replies from Tester ")))))))

(ert-deftest slack-relative-time-test-mode-twice ()
  "The mode runs one timer however often it is turned on, and none when off."
  (cl-flet ((timers () (--count (eq (timer--function it) #'slack-relative-time--refresh-all)
                                timer-list)))
    (unwind-protect
        (progn
          (slack-relative-time-mode)
          (slack-relative-time-mode)
          (should (= 1 (timers))))
      (slack-relative-time-mode -1))
    (should (= 0 (timers)))
    (should-not (advice-member-p #'slack-relative-time--stamp 'lui-time-stamp))))

;;; slack-relative-time-test.el ends here
