;;; slack-workspace-emoji-test.el --- tests for workspace emoji -*- lexical-binding: t; -*-

;; The workspace, the network and Firefox are stubbed, and what the
;; libraries save goes to a temporary directory.

(require 'ert)
(require 'slack)
(require 'emojify)

(defconst slack-workspace-emoji-test--url
  "https://emoji.slack-edge.com/T99999/checked/0123abcd.png"
  "URL of the image of :checked:.")

(defconst slack-workspace-emoji-test--other-url
  "https://emoji.slack-edge.com/T99999/other/4567abcd.gif"
  "URL of the image of :other:.")

(defconst slack-workspace-emoji-test--standard
  "[{\"short_names\":[\"thread\"],\"unified\":\"1F9F5\"},
    {\"short_names\":[\"wave\"],\"unified\":\"1F44B\",
     \"skin_variations\":{\"1F3FC\":{\"unified\":\"1F44B-1F3FC\"}}},
    {\"short_names\":[\"white_check_mark\",\"check\"],\"unified\":\"2705\"}]"
  "Standard emoji in the format of the emoji-data project.")

(defmacro slack-workspace-emoji-test--with-state (&rest body)
  "Run BODY with the team `team' and nothing saved but its list of emoji.
The workspace has :checked:, its alias :done:, :yes: for a standard
emoji, and :other:.  emojify knows only :white_check_mark:."
  (declare (indent 0) (debug t))
  `(slack-test-with-registered-team (team channel)
     (let* ((slack-emoji-store-directory
             (file-name-as-directory (make-temp-file "slack-emoji-test-" t)))
            (slack-current-team team)
            (slack-emoji-list--teams (make-hash-table :test 'equal))
            (slack-emoji-list--asked nil)
            (slack-emoji-list--standard nil)
            (slack-emoji-list--process nil)
            (slack-emoji-list-change-hook nil)
            (slack-emoji-image--saved nil)
            (slack-emoji-image--wanted (make-hash-table :test 'equal))
            (slack-emoji-image--demanded nil)
            (slack-emoji-image--failed (make-hash-table :test 'equal))
            (slack-emoji-image--record nil)
            (slack-emoji-image--process nil)
            (slack-emoji-image--timer nil)
            (slack-emoji-image-saved-hook nil)
            (slack-workspace-emoji--entries (make-hash-table :test 'equal))
            (slack-workspace-emoji--imported t)
            (slack-emoji-firefox--process nil)
            (slack-emoji-master (make-hash-table :test 'equal))
            (known (make-hash-table :test 'equal))
            (emojify-emojis (make-hash-table :test 'equal)))
       (ignore channel)
       (puthash "image" "2705.png" known)
       (puthash ":white_check_mark:" known emojify-emojis)
       (with-temp-file (slack-emoji-store-file "emoji-data.json")
         (insert slack-workspace-emoji-test--standard))
       (slack-emoji-list--store
        "T99999" (list :checked slack-workspace-emoji-test--url
                       :done "alias:checked"
                       :yes "alias:white_check_mark"
                       :other slack-workspace-emoji-test--other-url))
       (unwind-protect (progn ,@body)
         (slack-emoji-image-stop)
         (delete-directory slack-emoji-store-directory t)))))

(defmacro slack-workspace-emoji-test--with-mode (&rest body)
  "Run BODY with the mode on, then turn it off."
  (declare (indent 0) (debug t))
  `(unwind-protect
       (progn (slack-workspace-emoji-mode)
              ,@body)
     (slack-workspace-emoji-mode -1)))

(defun slack-workspace-emoji-test--save (url)
  "Save an image for URL, and return its file."
  (let ((file (slack-emoji-image-file url)))
    (make-directory (file-name-directory file) t)
    (with-temp-file file
      (set-buffer-multibyte nil)
      (insert "\211PNG\r\n\032\n"))
    (slack-emoji-image-note-saved (list url))
    file))

(defun slack-workspace-emoji-test--shown (text key)
  "Return the value of KEY in the data with which emojify shows TEXT."
  (-when-let (entry (slack-workspace-emoji--get text))
    (gethash key entry)))

;;; Lists

(ert-deftest slack-workspace-emoji-test-list-is-saved ()
  "A list is read back from disk, and its aliases lead to what they stand for."
  (slack-workspace-emoji-test--with-state
    (clrhash slack-emoji-list--teams)
    (should (= 4 (hash-table-count (slack-emoji-list-of-team "T99999"))))
    (should (< (- (float-time) (plist-get (slack-emoji-list--team "T99999") :fetched-at)) 60))
    (should (equal (slack-emoji-list-resolve "T99999" "done")
                   (cons 'custom slack-workspace-emoji-test--url)))
    (should (equal (slack-emoji-list-resolve "T99999" "yes") '(standard . "white_check_mark")))
    (should (equal (slack-emoji-list-resolve "T99999" "thread") '(standard . "thread")))
    (should-not (slack-emoji-list-resolve "T99999" "unknown"))
    (should (gethash ":check:" slack-emoji-master))
    ;; an alias of itself ends
    (puthash "loop" "alias:loop" (slack-emoji-list-of-team "T99999"))
    (should-not (slack-emoji-list-resolve "T99999" "loop"))
    (should (= 0 (plist-get (slack-emoji-list--team "T00000") :fetched-at)))
    ;; a file cut short is as none
    (with-temp-file (slack-emoji-store-file "emoji-T11111.eld")
      (insert "(:fetched-at 1 :emoji #s(hash"))
    (should (= 0 (hash-table-count (slack-emoji-list-of-team "T11111"))))))

(ert-deftest slack-workspace-emoji-test-list-is-asked-for-once-a-week ()
  "A list that is old is asked for with one request, never two at once."
  (slack-workspace-emoji-test--with-state
    (let ((requests nil))
      (cl-letf (((symbol-function 'slack-team-connected-list) (lambda () (list team)))
                ((symbol-function 'slack-emoji-list-fetch-standard) #'ignore)
                ((symbol-function 'slack-request) (lambda (request) (push request requests)))
                ((symbol-function 'slack-log) #'ignore))
        (slack-workspace-emoji--maintain)
        (should-not requests)
        (plist-put (slack-emoji-list--team "T99999") :fetched-at (- (float-time) (* 8 24 3600)))
        (slack-workspace-emoji--maintain)
        (slack-workspace-emoji--maintain)
        (should (= 1 (length requests)))
        (should (equal (oref (car requests) url) slack-emoji-list))
        (funcall (oref (car requests) success)
                 :data (list :ok t :emoji (list :new slack-workspace-emoji-test--other-url)))
        (clrhash slack-emoji-list--teams)
        (should (equal (hash-table-keys (slack-emoji-list-of-team "T99999")) '("new")))
        (slack-workspace-emoji--maintain)
        (should (= 1 (length requests)))
        ;; one that fails can be asked for again
        (slack-workspace-emoji-refresh team)
        (funcall (oref (car requests) error) :error-thrown "refused")
        (slack-workspace-emoji-refresh team)
        (should (= 3 (length requests)))))))

(ert-deftest slack-workspace-emoji-test-standard-is-fetched-when-old ()
  "The standard emoji are fetched again when they are old, and then used."
  (slack-workspace-emoji-test--with-state
    (let* ((fetched nil) (changes 0)
           (slack-emoji-list-change-hook (list (lambda () (cl-incf changes)))))
      (cl-letf (((symbol-function 'slack-emoji-store-fetch)
                 (lambda (url file _max callback &rest _)
                   (push url fetched)
                   (with-temp-file file
                     (insert "[{\"short_names\":[\"new\"],\"unified\":\"1F195\"}]"))
                   (funcall callback t nil)
                   nil)))
        (slack-emoji-list-refresh nil)
        (should-not fetched)
        (should (gethash "thread" (slack-emoji-list-standard)))
        (set-file-times (slack-emoji-store-file "emoji-data.json")
                        (time-subtract nil (* 31 24 3600)))
        (slack-emoji-list-refresh nil)
        (should (equal fetched (list slack-emoji-master-data-url)))
        (should (= changes 1))
        (should (equal (hash-table-keys (slack-emoji-list-standard)) '("new")))))))

(ert-deftest slack-workspace-emoji-test-changes ()
  "Events change the list and save it; one of an unknown kind makes it old."
  (slack-workspace-emoji-test--with-state
    (cl-letf (((symbol-function 'slack-log-websocket-payload) #'ignore)
              ((symbol-function 'slack-emoji-firefox-import) #'ignore))
      (cl-flet ((event (&rest payload)
                  (slack-ws-on-message
                   (make-instance 'slack-team-ws) (make-websocket-frame
                        :opcode 'text :completep t
                        :payload (json-serialize (append '(:type "emoji_changed") payload)))
                   team))
                (emoji (name) (gethash name (slack-emoji-list-of-team "T99999"))))
        ;; without the mode, no one uses the list
        (event :subtype "add" :name "new" :value slack-workspace-emoji-test--other-url)
        (should-not (emoji "new"))
        (slack-workspace-emoji-test--with-mode
          (event :subtype "add" :name "new" :value slack-workspace-emoji-test--other-url)
          (should (equal (emoji "new") slack-workspace-emoji-test--other-url))
          (event :subtype "rename" :old_name "checked" :new_name "ticked"
                 :value slack-workspace-emoji-test--url)
          (should-not (emoji "checked"))
          (should (equal (emoji "done") "alias:ticked"))
          (event :subtype "remove" :names ["ticked"])
          (should-not (or (emoji "ticked") (emoji "done")))
          (clrhash slack-emoji-list--teams)
          (should (emoji "new"))
          (should (> (plist-get (slack-emoji-list--team "T99999") :fetched-at) 0))
          (event :subtype "something")
          (should (= (plist-get (slack-emoji-list--team "T99999") :fetched-at) 0)))))))

;;; Images

(ert-deftest slack-workspace-emoji-test-budgets ()
  "What the user asked for goes first; the budgets and the gap hold."
  (slack-workspace-emoji-test--with-state
    (let* ((now 100000.0)
           (urls (--map (format "https://emoji.slack-edge.com/T99999/e%d/%d.png" it it) '(1 2 3 4))))
      (--each-indexed urls (puthash it (+ now it-index -10) slack-emoji-image--wanted))
      ;; the last one shown
      (should (equal (slack-emoji-image--next now) (cons :auto (nth 3 urls))))
      (slack-workspace-emoji-test--save (nth 3 urls))
      ;; one that failed waits
      (puthash (nth 2 urls) (- now 3600) slack-emoji-image--failed)
      (should (equal (slack-emoji-image--next now) (cons :auto (nth 1 urls))))
      (setq slack-emoji-image--record
            (list :auto (list (- now 1000) (- now 3000) (- now 2000)) :demand nil))
      (should (= (slack-emoji-image--next now) 600))
      (setq slack-emoji-image--demanded (list (nth 0 urls)))
      (should (equal (slack-emoji-image--next now) (cons :demand (nth 0 urls))))
      (plist-put slack-emoji-image--record :demand (list (- now 4)))
      (should (= (slack-emoji-image--next now) 6))
      (plist-put slack-emoji-image--record :demand (number-sequence (- now 3000) (- now 100) 150))
      (should (= (length (plist-get slack-emoji-image--record :demand)) 20))
      (should (= (slack-emoji-image--next now) 600))
      ;; a budget of none fetches none
      (setq slack-emoji-image--demanded nil slack-emoji-image--record nil)
      (let ((slack-emoji-image-auto-limit 0))
        (should (numberp (slack-emoji-image--next now))))
      (clrhash slack-emoji-image--wanted)
      (should-not (slack-emoji-image--next now)))))

(ert-deftest slack-workspace-emoji-test-one-download-at-a-time ()
  "A download is on record before it starts, and no other starts until it ends."
  (slack-workspace-emoji-test--with-state
    (let* ((started nil) (callback nil) (saved 0)
           (slack-emoji-image-saved-hook (list (lambda () (cl-incf saved))))
           (sleeper (make-process :name "slack-emoji-test" :command '("sleep" "30") :noquery t)))
      (unwind-protect
          (cl-letf (((symbol-function 'slack-emoji-store-fetch)
                     (lambda (url _file _max done &optional _check)
                       (push url started)
                       (setq callback done)
                       sleeper)))
            (slack-emoji-image-demand slack-workspace-emoji-test--url)
            (let ((slack-emoji-image-gap 0))
              (slack-emoji-image-demand slack-workspace-emoji-test--other-url))
            (should (equal started (list slack-workspace-emoji-test--url)))
            (setq slack-emoji-image--record nil)
            (should (= 1 (length (plist-get (slack-emoji-image--current-record (float-time))
                                            :demand))))
            (delete-process sleeper)
            (funcall callback t nil)
            (should (= saved 1))
            (should (equal slack-emoji-image--demanded
                           (list slack-workspace-emoji-test--other-url)))
            ;; the gap
            (should (timerp slack-emoji-image--timer))
            (should (= 1 (length started)))
            (should (string-match-p "1 of 20 on demand .* 1 saved, 1 queued" (slack-emoji-image-stats))))
        (when (process-live-p sleeper)
          (delete-process sleeper))))))

(ert-deftest slack-workspace-emoji-test-failed-image ()
  "An image that failed is not fetched again by itself, but is when asked for."
  (slack-workspace-emoji-test--with-state
    (let ((started 0) (slack-emoji-image-gap 0))
      (cl-letf (((symbol-function 'slack-emoji-store-fetch)
                 (lambda (_url _file _max callback &optional _check)
                   (cl-incf started)
                   (funcall callback nil "refused")
                   nil))
                ((symbol-function 'message) #'ignore))
        (slack-emoji-image-want slack-workspace-emoji-test--url)
        (slack-emoji-image--run)
        (slack-emoji-image--run)
        (should (= started 1))
        (slack-emoji-image-demand slack-workspace-emoji-test--url)
        (should (= started 2))
        (should-not slack-emoji-image--demanded)))))

(ert-deftest slack-workspace-emoji-test-curl ()
  "curl gets no credentials and only HTTPS, and a failure leaves no file."
  (slack-workspace-emoji-test--with-state
    (let ((command (slack-emoji-store--curl "https://example.com/a.png" "/nowhere/a.png" 100))
          (file (slack-emoji-store-file "emoji/a.png"))
          (source (slack-emoji-store-file "source.png"))
          (result nil))
      (should-not (or (member "-H" command) (member "--header" command) (member "--cookie" command)))
      (should (equal (cadr (member "--proto" command)) "=https"))
      (with-temp-file source (insert "text"))
      (slack-emoji-store-fetch (concat "file://" source) file 100
                               (lambda (&rest arguments) (setq result arguments)))
      (with-timeout (10)
        (while (not result)
          (accept-process-output nil 0.05)))
      (should result)
      (should-not (car result))
      (should-not (file-exists-p file))
      (should-not (directory-files (file-name-directory file) nil "\\`\\.download-")))))

(ert-deftest slack-workspace-emoji-test-download-is-checked ()
  "A file that is no image is not kept."
  (skip-unless (executable-find "cp"))
  (slack-workspace-emoji-test--with-state
    (let ((source (slack-emoji-store-file "source")))
      (cl-letf (((symbol-function 'slack-emoji-store--curl)
                 (lambda (_url file _max) (list "cp" source file))))
        (pcase-dolist (`(,content . ,kept) '(("<html>" . nil) ("\211PNG\r\n\032\n" . t)))
          (let ((file (slack-emoji-store-file "emoji/a.png")) (result nil))
            (with-temp-file source
              (set-buffer-multibyte nil)
              (insert content))
            (slack-emoji-store-fetch "https://example.com/a.png" file 100
                                     (lambda (&rest arguments) (setq result arguments))
                                     #'slack-emoji-image--valid-p)
            (with-timeout (10)
              (while (not result)
                (accept-process-output nil 0.05)))
            (should (eq kept (car result)))
            (should (eq kept (file-exists-p file)))))))))

;;; emojify

(ert-deftest slack-workspace-emoji-test-data ()
  "Emoji show as their saved image, or as text; other images are wanted."
  (slack-workspace-emoji-test--with-state
    (let ((file (slack-workspace-emoji-test--save slack-workspace-emoji-test--url)))
      (should (equal (slack-workspace-emoji-test--shown ":checked:" "image") file))
      (should (equal (slack-workspace-emoji-test--shown ":done:" "image") file))
      (should-not (slack-workspace-emoji--get ":other:"))
      (should (equal (hash-table-keys slack-emoji-image--wanted)
                     (list slack-workspace-emoji-test--other-url)))
      (should (timerp slack-emoji-image--timer))
      (should (equal (slack-workspace-emoji-test--shown ":thread:" "unicode") (string #x1F9F5)))
      (should (equal (slack-workspace-emoji-test--shown ":wave::skin-tone-3:" "unicode")
                     (string #x1F44B #x1F3FC)))
      ;; a tone the data does not have
      (should (equal (slack-workspace-emoji-test--shown ":wave::skin-tone-5:" "unicode")
                     (string #x1F44B)))
      (should (eq (slack-workspace-emoji--get ":yes:") known))
      (should-not (slack-workspace-emoji--get "checked"))
      (should-not (slack-workspace-emoji--get "::"))
      (should-not (slack-workspace-emoji--get ":unknown:")))))

(ert-deftest slack-workspace-emoji-test-emojify ()
  "With the mode on, emojify finds these emoji and shows those without image as text."
  (slack-workspace-emoji-test--with-state
    (let ((emojify-regexps (list ":[[:alnum:]+_-]+:" "a" "b"))
          (emojify-display-style 'image))
      (cl-letf (((symbol-function 'slack-emoji-firefox-import) #'ignore)
                ((symbol-function 'char-displayable-p) #'always))
        (should-not (emojify-get-emoji ":thread:"))
        (slack-workspace-emoji-test--with-mode
          (should (equal (gethash "unicode" (emojify-get-emoji ":thread:")) (string #x1F9F5)))
          (should (eq known (emojify-get-emoji ":white_check_mark:")))
          (dolist (text '(":checked:" ":let's-go:" ":+1:" ":wave::skin-tone-2:"))
            (should (string-match-p (concat "\\`" (car emojify-regexps) "\\'") text)))
          (should (equal (emojify--get-text-display-props
                          (slack-workspace-emoji--entry ":a:" "unicode" "A")
                          (current-buffer) (point-min) (point-min))
                         "A")))
        (should-not (emojify-get-emoji ":thread:"))
        (should (equal emojify-regexps '(":[[:alnum:]+_-]+:" "a" "b")))))))

(ert-deftest slack-workspace-emoji-test-emoji-shown-as-text ()
  "An emoji shown as text breaks neither the updates of images nor their animation."
  (slack-workspace-emoji-test--with-state
    (with-temp-buffer
      (let ((text (string #x1F9F5))
            (image (list 'image :type 'png :file "a.png")))
        (insert (propertize ":thread:" 'emojified t 'emojify-text ":thread:"
                            'display text 'emojify-display text)
                (propertize ":a:" 'emojified t 'emojify-text ":a:"
                            'display image 'emojify-display image))
        (let ((emojify-display-style 'image)
              (emojify-mode t))
          (cl-letf (((symbol-function 'emojify--get-image-background) (lambda (&rest _) "red"))
                    ((symbol-function 'emojify-default-font-height) (lambda () 17))
                    ((symbol-function 'text-scale-mode) #'ignore))
            (should-error (emojify--update-emojis-background-in-region (point-min) (point-max)))
            (slack-workspace-emoji-test--with-mode
              (emojify--update-emojis-background-in-region (point-min) (point-max))
              (should (equal (plist-get (cdr image) :background) "red"))
              (text-scale-increase 1)
              (should (equal (plist-get (cdr image) :height) 17)))
            ;; emojify's own advice is back
            (should-error (text-scale-increase 1))))
        (cl-letf (((symbol-function 'slack-buffer-room) #'always)
                  ((symbol-function 'slack-buffer-ts-eq) (lambda (&rest _) (point-min)))
                  ((symbol-function 'slack-buffer-next-point) (lambda (&rest _) (point-max))))
          (let ((slack-current-buffer t))
            (should (memq image (slack-buffer-get-images "1730182600.000100")))))))))

(ert-deftest slack-workspace-emoji-test-redisplay ()
  "Emoji left as text are shown again, each line once, and only in Slack buffers."
  (let ((shown nil))
    (cl-letf (((symbol-function 'emojify-redisplay-emojis-in-region)
               (lambda (beg _end) (push (list (buffer-name) (line-number-at-pos beg)) shown))))
      (dolist (mode '(slack-test-mode other-mode))
        (with-current-buffer (get-buffer-create (format " *%s*" mode))
          (erase-buffer)
          (setq-local major-mode mode emojify-mode t)
          (insert ":a: :b:\n" (propertize ":c:" 'emojified t) "\n:d:\n")))
      (unwind-protect
          (slack-workspace-emoji--redisplay)
        (kill-buffer " *slack-test-mode*")
        (kill-buffer " *other-mode*"))
      (should (equal (reverse shown) '((" *slack-test-mode*" 1) (" *slack-test-mode*" 3)))))))

;;; The mode and its commands

(ert-deftest slack-workspace-emoji-test-no-bulk-download ()
  "With the mode on, the download of every emoji makes no request."
  (slack-workspace-emoji-test--with-state
    (let ((requests 0))
      (cl-letf (((symbol-function 'slack-request) (lambda (&rest _) (cl-incf requests)))
                ((symbol-function 'slack-log) #'ignore))
        (let ((slack-emoji-jobs-to-run nil))
          (slack-workspace-emoji-test--with-mode
            (slack-download-emoji team #'ignore)
            (should (= requests 0)))
          (slack-download-emoji team #'ignore)
          (should (= requests 1)))))))

(ert-deftest slack-workspace-emoji-test-mode-off ()
  "Turning the mode off, even when it was on twice, leaves no timer and no hook."
  (slack-workspace-emoji-test--with-state
    (cl-flet ((timers () (--count (memq (timer--function it)
                                        '(slack-workspace-emoji--maintain
                                          slack-workspace-emoji--redisplay))
                                  (append timer-list timer-idle-list))))
      (slack-workspace-emoji-test--with-mode
        (slack-workspace-emoji-mode)
        (should (= 2 (timers))))
      (should (= 0 (timers)))
      (should-not (or slack-emoji-image-saved-hook slack-emoji-list-change-hook))
      (should-not (advice-member-p #'slack-workspace-emoji--get 'emojify-get-emoji)))))

(ert-deftest slack-workspace-emoji-test-download-command ()
  "The command fetches the image of the emoji at point, and only of one of the workspace."
  (slack-workspace-emoji-test--with-state
    (let ((demanded nil))
      (cl-letf (((symbol-function 'slack-emoji-image-demand) (lambda (url) (push url demanded)))
                ((symbol-function 'message) #'ignore))
        (with-temp-buffer
          (setq-local slack-current-buffer (make-instance 'slack-all-threads-buffer :team-id "T99999"))
          (insert "text :done::skin-tone-2: ")
          (goto-char 8)
          (call-interactively #'slack-workspace-emoji-download))
        (should (equal demanded (list slack-workspace-emoji-test--url)))
        (should-error (slack-workspace-emoji-download team "thread") :type 'user-error)
        (slack-workspace-emoji-test--save slack-workspace-emoji-test--url)
        (slack-workspace-emoji-download team "done")
        (should (= 1 (length demanded)))
        (should (equal (slack-workspace-emoji--without-image "T99999") '("other")))))))

(ert-deftest slack-workspace-emoji-test-firefox ()
  "The images that Firefox has are taken in, and only missing ones are looked for."
  (skip-unless (executable-find "python3"))
  (slack-workspace-emoji-test--with-state
    (let* ((program (slack-emoji-store-file "reader.py"))
           (saved 0) (text nil)
           (slack-emoji-image-saved-hook (list (lambda () (cl-incf saved)))))
      (slack-workspace-emoji-test--save slack-workspace-emoji-test--url)
      (setq saved 0)
      (with-temp-file program
        (insert "import json, sys\nfor url, file in json.load(sys.stdin):\n"
                "    open(file, 'w').close()\n    print('+ ' + url)\nprint('= done')\n"))
      (cl-letf (((symbol-function 'slack-team-connected-list) (lambda () (list team)))
                ((symbol-function 'slack-program) (lambda (_name) program))
                ((symbol-function 'message)
                 (lambda (format &rest args) (setq text (apply #'format format args)))))
        (slack-emoji-firefox-import)
        (with-timeout (10)
          (while (= saved 0)
            (accept-process-output nil 0.05)))
        (should (equal text "Slack: copied 1 emoji images from the cache of Firefox"))
        (should (slack-emoji-image-saved-p slack-workspace-emoji-test--other-url))
        (slack-emoji-firefox-import)
        (should (string-match-p "no image .* is missing" text))))))

;;; Picker

(ert-deftest slack-workspace-emoji-test-picker ()
  "The picker has the emoji of the workspace and the standard ones, and fetches the one picked."
  (slack-workspace-emoji-test--with-state
    (let ((candidates (slack-emoji-picker--candidates team))
          (demanded nil))
      (should (member ":checked: - checked (workspace)" candidates))
      (should (member ":thread: - thread (unicode)" candidates))
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt table &rest _)
                   (let ((affixation (alist-get 'affixation-function
                                                (cdr (funcall table "" nil 'metadata)))))
                     (should (equal (funcall affixation '(":thread: - thread (unicode)"))
                                    (list (list ":thread: - thread (unicode)"
                                                (concat (string #x1F9F5) "  ") "")))))
                   (should (member ":other: - other (workspace)" (all-completions ":oth" table)))
                   ":checked: - checked (workspace)"))
                ((symbol-function 'slack-emoji-image-demand) (lambda (url) (push url demanded))))
        (slack-workspace-emoji-test--with-mode
          (should (equal (slack-select-emoji team) ":checked:")))
        (should (equal demanded (list slack-workspace-emoji-test--url)))))))

(ert-deftest slack-workspace-emoji-test-picker-images ()
  "The picker shows a saved image, the text of a standard emoji, or a blank."
  (slack-workspace-emoji-test--with-state
    (let ((file (slack-workspace-emoji-test--save slack-workspace-emoji-test--url)))
      (dolist (code '(":checked:" ":done:"))
        (let ((image (get-text-property 0 'display (slack-emoji-picker--prefix "T99999" code))))
          (should (eq (car-safe image) 'image))
          (should (equal (plist-get (cdr image) :file) file))))
      (should (equal (slack-emoji-picker--prefix "T99999" ":other:") "   "))
      (should (equal (slack-emoji-picker--prefix "T99999" ":yes:") (concat (string #x2705) "  ")))
      (should (equal (slack-emoji-picker--prefix "T99999" ":unknown:") "   "))
      ;; showing them fetched none
      (should (= 0 (hash-table-count slack-emoji-image--wanted))))))

;;; slack-workspace-emoji-test.el ends here
