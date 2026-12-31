;;; slack-navigation-test.el --- tests for moving in a buffer -*- lexical-binding: t; -*-

(require 'ert)
(require 'slack)
(require 'slack-navigation)

(defmacro slack-navigation-test--with-buffer (&rest body)
  "Run BODY in a buffer of two messages, the first with a link.
A message is its number, its link and its text."
  (declare (indent 0) (debug t))
  `(with-temp-buffer
     (insert (propertize "1 " 'ts (slack-test-ts 1)))
     (insert-text-button "link" 'action #'ignore 'ts (slack-test-ts 1)
                         'keymap (make-sparse-keymap))
     (insert (propertize " text\n" 'ts (slack-test-ts 1))
             (propertize "2 text\n" 'ts (slack-test-ts 2))
             "prompt")
     (goto-char (point-min))
     ,@body))

(ert-deftest slack-navigation-test-next-and-previous ()
  "Each step goes to the nearest link or message, and the last ones to the ends."
  (slack-navigation-test--with-buffer
    (slack-navigation-next)
    (should (looking-at-p "link"))
    (slack-navigation-next)
    (should (looking-at-p "2 text"))
    (slack-navigation-next)
    (should (eobp))
    (slack-navigation-next)
    (should (eobp))
    (slack-navigation-previous)
    (should (equal (slack-test-ts 2) (get-text-property (point) 'ts)))
    (slack-navigation-previous)
    (should (equal (slack-test-ts 1) (get-text-property (point) 'ts)))
    (slack-navigation-previous)
    (should (looking-at-p "link"))
    (slack-navigation-previous)
    (should (bobp))))

(ert-deftest slack-navigation-test-keys ()
  "The keys work on links and on the names of users, whose texts have keymaps."
  (slack-navigation-test--with-buffer
    (put-text-property 1 2 'local-map (make-sparse-keymap))
    (use-local-map (define-keymap "M-n" #'ignore))
    (cl-flet ((bindings () (--map (key-binding (kbd "M-n") nil nil it) '(1 3 9))))
      (should (equal (bindings) '(nil ignore ignore)))
      (slack-navigation-mode)
      (should (equal (bindings) (make-list 3 #'slack-navigation-next)))
      (slack-navigation-mode -1)
      (should (equal (bindings) '(nil ignore ignore))))))

;;; slack-navigation-test.el ends here
