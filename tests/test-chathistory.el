;;; test-chathistory.el --- Tests for clatter chathistory -*- lexical-binding: t; -*-

;;; Code:

(require 'test-helper)
(require 'clatter-chathistory)

(ert-deftest clatter-chathistory-live-routing-and-reconnect-cursors ()
  "Live messages/actions update only their target, even outside its buffer."
  (let* ((conn (clatter-test-make-connection-with-caps
                '("server-time" "batch" "message-tags" "chathistory")
                "testnet" "[Self]"))
         (clatter-read-state-enabled nil)
         (clatter-chathistory-enabled t)
         (clatter-chathistory-on-join t)
         (clatter-chathistory-on-reconnect t)
         (clatter-chathistory-limit 100)
         (clatter-privmsg-hook nil)
         (clatter-action-hook nil)
         (clatter-join-hook nil)
         (clatter-welcome-hook nil)
         (clatter-batch-complete-hook nil)
         (old (clatter-parse-iso8601 "2026-01-01T12:00:00.000Z"))
         (latest (clatter-parse-iso8601 "2026-01-01T12:02:00.000Z"))
         (untouched (clatter-parse-iso8601 "2025-01-01T00:00:00.000Z"))
         other-buffers)
    (unwind-protect
        (progn
          (puthash "CASEMAPPING" "rfc1459" (clatter-connection-isupport conn))
          (clatter-chathistory-enable)
          (dolist (entry '(("othernet" "#emacs") ("othernet" "bob")
                           ("testnet" "[Self]")))
            (let ((buf (clatter-get-or-create-buffer (car entry) (cadr entry))))
              (with-current-buffer buf
                (setq-local clatter-chathistory--last-timestamp untouched)
                (setq-local clatter-chathistory--earliest-timestamp untouched))
              (push buf other-buffers)))
          (with-temp-buffer
            (setq-local clatter-chathistory--last-timestamp untouched)
            (setq-local clatter-chathistory--earliest-timestamp untouched)
            ;; Incoming DMs use the sender; self-echoes use the peer target.
            (dolist (route '(("#emacs" "alice" "#emacs")
                             ("bob" "bob" "{sELF}")
                             ("bob" "{sELF}" "bob")))
              (dolist (action '(nil t))
                (let* ((target (car route))
                       (buf (clatter-get-or-create-buffer "testnet" target))
                       (text (if action "\1ACTION waves\1" "hello")))
                  (with-current-buffer buf
                    ;; Exercise both an unseeded and a stale reconnect cursor.
                    (setq-local clatter-chathistory--last-timestamp (and action old))
                    (setq-local clatter-chathistory--earliest-timestamp nil))
                  (dolist (event (list (list "2026-01-01T12:02:00.000Z" latest)
                                       (list "2026-01-01T12:00:00.000Z" old)
                                       (list "2026-01-01T12:01:00.000Z" old)
                                       (list nil old)))
                    (clatter-dispatch-message
                     conn (clatter-test-parse
                           (clatter-test-make-privmsg
                            (nth 1 route) (nth 2 route) text
                            (when (car event) (concat "time=" (car event))))))
                    (should (equal (buffer-local-value
                                    'clatter-chathistory--last-timestamp buf)
                                   latest))
                    (should (equal (buffer-local-value
                                    'clatter-chathistory--earliest-timestamp buf)
                                   (cadr event)))
                    (should (equal clatter-chathistory--last-timestamp untouched))
                    (should (equal clatter-chathistory--earliest-timestamp untouched)))
                  (clatter-test-with-mock-send
                    (if (clatter-channel-name-p target)
                        (clatter-chathistory--on-join
                         conn '("[Self]" "user" "host") target nil nil)
                      (clatter-chathistory--on-targets-batch
                       conn "chathistory-targets" nil
                       (list (list :target target :time latest))))
                    (should (equal clatter-test--sent-lines
                                   (list (format
                                          "CHATHISTORY LATEST %s timestamp=2026-01-01T12:02:00.000Z 100"
                                          target)))))))))
          (dolist (buf other-buffers)
            (should (equal (buffer-local-value
                            'clatter-chathistory--last-timestamp buf)
                           untouched))
            (should (equal (buffer-local-value
                            'clatter-chathistory--earliest-timestamp buf)
                           untouched))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-first-live-query-tracks-after-ui ()
  "First DMs and actions seed newly created queries without touching the caller."
  (let* ((conn (clatter-test-make-connection "testnet" "[Self]"))
         (clatter-read-state-enabled nil)
         (clatter-receive-query-display 'bury)
         (clatter-privmsg-hook (list #'clatter-ui--on-privmsg))
         (clatter-action-hook (list #'clatter-ui--on-action))
         (clatter-join-hook nil)
         (clatter-welcome-hook nil)
         (clatter-batch-complete-hook nil)
         (timestamp (clatter-parse-iso8601 "2026-01-01T12:00:00.000Z")))
    (unwind-protect
        (progn
          (puthash "CASEMAPPING" "rfc1459" (clatter-connection-isupport conn))
          (clatter-chathistory-enable)
          (with-temp-buffer
            (dolist (message '(("alice" "hello") ("bob" "\1ACTION waves\1")))
              (should-not (clatter-get-buffer "testnet" (car message)))
              (clatter-dispatch-message
               conn (clatter-test-parse
                     (clatter-test-make-privmsg
                      (car message) "{sELF}" (cadr message)
                      "time=2026-01-01T12:00:00.000Z")))
              (let ((buf (clatter-get-buffer "testnet" (car message))))
                (should (buffer-live-p buf))
                (should (equal (buffer-local-value
                                'clatter-chathistory--last-timestamp buf)
                               timestamp))
                (should (equal (buffer-local-value
                                'clatter-chathistory--earliest-timestamp buf)
                               timestamp)))
              (should-not (local-variable-p 'clatter-chathistory--last-timestamp))
              (should-not (local-variable-p 'clatter-chathistory--earliest-timestamp)))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-live-no-time-or-buffer-is-no-op ()
  "Tracking never creates a buffer, and an absent server time changes nothing."
  (let ((conn (clatter-test-make-connection))
        (clatter-read-state-enabled nil)
        (clatter-privmsg-hook nil)
        (clatter-action-hook nil)
        (clatter-join-hook nil)
        (clatter-welcome-hook nil)
        (clatter-batch-complete-hook nil))
    (unwind-protect
        (progn
          (clatter-chathistory-enable)
          (let ((buf (clatter-get-or-create-buffer "testnet" "#emacs")))
            (with-temp-buffer
              (dolist (route '(("alice" "#missing") ("alice" "testnick")
                               ("testnick" "outgoing")))
                (dolist (text '("hello" "\1ACTION waves\1"))
                  (clatter-dispatch-message
                   conn (clatter-test-parse
                         (clatter-test-make-privmsg
                          (car route) (cadr route) text
                          "time=2026-01-01T12:00:00.000Z")))))
              (dolist (text '("hello" "\1ACTION waves\1"))
                (clatter-dispatch-message
                 conn (clatter-test-parse
                       (clatter-test-make-privmsg "alice" "#emacs" text))))
              (should-not (local-variable-p 'clatter-chathistory--last-timestamp))
              (should-not (local-variable-p 'clatter-chathistory--earliest-timestamp)))
            (should-not (buffer-local-value 'clatter-chathistory--last-timestamp buf))
            (should-not (buffer-local-value 'clatter-chathistory--earliest-timestamp buf))
            (should (= (length clatter--buffer-alist) 1))
            (with-temp-buffer
              (clatter-dispatch-message
               conn (clatter-test-parse
                     (clatter-test-make-privmsg
                      "alice" "#emacs" "seed" "time=2026-01-01T12:00:00.000Z")))
              (clatter-chathistory-disable)
              (dolist (text '("newer" "\1ACTION waves\1"))
                (clatter-dispatch-message
                 conn (clatter-test-parse
                       (clatter-test-make-privmsg
                        "alice" "#emacs" text "time=2026-01-01T12:02:00.000Z")))))
            (let ((seed (clatter-parse-iso8601 "2026-01-01T12:00:00.000Z")))
              (should (equal (buffer-local-value
                              'clatter-chathistory--last-timestamp buf)
                             seed))
              (should (equal (buffer-local-value
                              'clatter-chathistory--earliest-timestamp buf)
                             seed)))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-batch-tracks-latest-timestamp ()
  "Completed playback advances the history cursor to its newest message."
  (let ((conn (clatter-test-make-connection "testnet" "testnick"))
        (clatter-read-state-enabled nil)
        buf)
    (unwind-protect
        (let ((old (encode-time 0 0 12 1 1 2026 t))
              (latest (encode-time 0 1 12 1 1 2026 t)))
          (setq buf (clatter-get-or-create-buffer "testnet" "#emacs" 'channel))
          (clatter-chathistory--track-batch-timestamp
           conn "chathistory" "#emacs"
           (list (list :time old)
                 (list :time latest)))
          (with-current-buffer buf
            (should (equal clatter-chathistory--last-timestamp latest))))
      (clatter-test-cleanup)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest clatter-chathistory-more-pages-before-earliest ()
  "clatter-chathistory-more fetches BEFORE the earliest message, not latest."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")
               "testnet" "testnick"))
        buf)
    (unwind-protect
        (progn
          (setq buf (clatter-get-or-create-buffer "testnet" "#emacs" 'channel))
          (with-current-buffer buf
            (setq-local clatter--network "testnet")
            (setq-local clatter--target "#emacs")
            (setq-local clatter-chathistory--last-timestamp
                        (encode-time 0 0 12 1 1 2026 t))
            (setq-local clatter-chathistory--earliest-timestamp
                        (encode-time 0 0 10 1 1 2026 t))
            (clatter-test-with-mock-send
              (clatter-chathistory-more 10)
              (should (clatter-test-sent-matching
                       "^CHATHISTORY BEFORE #emacs timestamp=2026-01-01T10:00:00.000Z 10$"))
              ;; The reply must render at the buffer's oldest end.
              (should clatter--backlog-page-pending)
              ;; A message inserted before the tracker was enabled wins too.
              (clatter-note-message-time
               buf (clatter-parse-iso8601 "2026-01-01T09:59:59.999Z"))
              (clatter-chathistory-more 10)
              (should (equal (clatter-test-last-sent)
                             "CHATHISTORY BEFORE #emacs timestamp=2026-01-01T09:59:59.999Z 10")))))
      (clatter-test-cleanup)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest clatter-chathistory-more-before-optimistic-echo ()
  "An in-place self echo must not be fetched again after a later insert."
  (let* ((conn (clatter-test-make-connection-with-caps
                '("server-time" "batch" "message-tags" "echo-message"
                  "labeled-response" "chathistory")))
         (buf (clatter-get-or-create-buffer "testnet" "#test" 'channel))
         (clatter-self-echo-mode 'optimistic)
         (clatter-privmsg-hook '(clatter-ui--on-privmsg
                                 clatter-chathistory--track-timestamp)))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-ui-setup-buffer-if-needed buf)
          (with-current-buffer buf
            (clatter-ui--send-privmsg conn "#test" "first")
            (clatter-dispatch-message
             conn (clatter-test-parse
                   "@time=2026-01-01T10:00:01.001Z;label=clatter0 :testnick!u@h PRIVMSG #test :first"))
            (should-not clatter--pending-self-echoes)
            (clatter-dispatch-message
             conn (clatter-test-parse
                   "@time=2026-01-01T10:00:02.000Z :alice!u@h PRIVMSG #test :second"))
            (clatter-chathistory-more 10)
            (should (equal (clatter-test-last-sent)
                           "CHATHISTORY BEFORE #test timestamp=2026-01-01T10:00:01.001Z 10"))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-more-untagged-history-fetches-nothing ()
  "History without server-time tags must not make `more' re-fetch latest."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")
               "testnet" "testnick"))
        buf)
    (unwind-protect
        (progn
          (puthash "CASEMAPPING" "rfc1459" (clatter-connection-isupport conn))
          (clatter-chathistory-enable)
          (setq buf (clatter-get-or-create-buffer "testnet" "#emacs" 'channel))
          (with-current-buffer buf (clatter-ui-setup-buffer buf))
          (clatter-dispatch-message
           conn (clatter-test-parse "BATCH +h1 chathistory #emacs"))
          (dotimes (i 3)
            (clatter-dispatch-message
             conn (clatter-test-parse
                   (format "@batch=h1 :srv PRIVMSG #emacs :msg %d" i))))
          (clatter-dispatch-message conn (clatter-test-parse "BATCH -h1"))
          (with-current-buffer buf
            (clatter-test-with-mock-send
              (clatter-chathistory-more 5)
              (should (null
                       (cl-remove-if-not
                        (lambda (line) (string-match-p
                                        "^CHATHISTORY" line))
                        clatter-test--sent-lines))))
          ;; And no backlog page marker: nothing will be placed.
          (with-current-buffer buf
            (should (not clatter--backlog-page-pending)))))
      (clatter-test-cleanup)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest clatter-chathistory-more-uses-inserted-time-milliseconds ()
  "Rendered history seeds the oldest boundary, keeping milliseconds."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")
               "testnet" "testnick"))
        buf)
    (unwind-protect
        (progn
          (puthash "CASEMAPPING" "rfc1459" (clatter-connection-isupport conn))
          (clatter-chathistory-enable)
          (setq buf (clatter-get-or-create-buffer "testnet" "#emacs" 'channel))
          (with-current-buffer buf (clatter-ui-setup-buffer buf))
          (clatter-dispatch-message
           conn (clatter-test-parse "BATCH +h1 chathistory #emacs"))
          (dotimes (i 3)
            (clatter-dispatch-message
             conn (clatter-test-parse
                   (format
                    "@time=2026-01-01T10:00:0%d.500Z;batch=h1 :srv PRIVMSG #emacs :msg %d"
                    i i))))
          (clatter-dispatch-message conn (clatter-test-parse "BATCH -h1"))
          (with-current-buffer buf
            (should (equal clatter--oldest-message-time
                           (clatter-parse-iso8601 "2026-01-01T10:00:00.500Z")))
            (clatter-test-with-mock-send
              (clatter-chathistory-more 10)
              (should (clatter-test-sent-matching
                       "^CHATHISTORY BEFORE #emacs timestamp=2026-01-01T10:00:00.500Z 10$"))
              (should clatter--backlog-page-pending))))
      (clatter-test-cleanup)
      (when (buffer-live-p buf)
        (kill-buffer buf)))))

(ert-deftest clatter-chathistory-format-time-keeps-milliseconds ()
  "clatter-chathistory--format-time preserves sub-second precision."
  (should (equal (clatter-chathistory--format-time
                  (clatter-parse-iso8601 "2026-01-01T10:00:00.500Z"))
                 "2026-01-01T10:00:00.500Z"))
  (should (equal (clatter-chathistory--format-time
                  (clatter-parse-iso8601 "2026-01-01T10:00:00.001Z"))
                 "2026-01-01T10:00:00.001Z"))
  (should (equal (clatter-chathistory--format-time
                  (clatter-parse-iso8601 "2026-01-01T10:00:00.000Z"))
                 "2026-01-01T10:00:00.000Z"))
  (should (equal (clatter-chathistory--format-time
                  (encode-time 0 0 10 1 1 2026 t))
                 "2026-01-01T10:00:00.000Z")))

(ert-deftest clatter-chathistory-batch-ignores-nil-target ()
  "A target-less batch (e.g. soju.im/bouncer-networks) is a no-op.
It must not error on (downcase nil) and must not touch any buffer."
  (let ((conn (clatter-test-make-connection "testnet" "testnick")))
    (unwind-protect
        (progn
          ;; No error, no crash, no buffer created.
          (clatter-chathistory--track-batch-timestamp
           conn "soju.im/bouncer-networks" nil
           (list (list :time (encode-time 0 0 12 1 1 2026 t))))
          (should-not (clatter-get-buffer "testnet" nil)))
      (clatter-test-cleanup))))


;; --- CHATHISTORY TARGETS tests ---

(ert-deftest clatter-chathistory-fetch-targets-sends-command ()
  "fetch-targets sends CHATHISTORY TARGETS with the limit."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory-fetch-targets conn 50)
          (should (clatter-test-sent-matching
                   "^CHATHISTORY TARGETS timestamp=9999-12-31T23:59:59.999Z timestamp=1970-01-01T00:00:00.000Z 50$")))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-fetch-targets-no-cap-no-op ()
  "fetch-targets is a no-op when chathistory cap is not enabled."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory-fetch-targets conn)
          (should-not clatter-test--sent-lines))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-on-welcome-sends-targets ()
  "Welcome hook fires TARGETS request when chathistory is available."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-welcome conn "testnick")
          (should (clatter-test-sent-matching
                   "^CHATHISTORY TARGETS ")))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-on-welcome-disabled-no-op ()
  "Welcome hook does nothing when chathistory is disabled."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")))
        (clatter-chathistory-enabled nil))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-welcome conn "testnick")
          (should-not clatter-test--sent-lines))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-batch-fetches-latest-for-new-dm ()
  "TARGETS batch with a new DM target triggers CHATHISTORY LATEST."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-targets-batch
           conn "chathistory-targets" nil
           (list (list :target "alcor" :time (encode-time 0 0 12 1 1 2026 t))))
          (should (clatter-test-sent-matching
                   "^CHATHISTORY LATEST alcor \\* 100$")))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-reconnect-keeps-latest-unseen-window ()
  "Channel and DM reconnects keep the newest 100 messages of a longer gap."
  (let* ((conn (clatter-test-make-connection-with-caps
                '("server-time" "batch" "message-tags" "chathistory")
                "testnet" "testnick"))
         (clatter-read-state-enabled nil)
         (seen (encode-time 0 0 10 1 1 2026 t))
         (backlog (cl-loop for i from -10 to 150
                           collect (cons i (time-add seen (* i 60))))))
    (unwind-protect
        (dolist (target '("#emacs" "alcor"))
          (let ((buf (clatter-get-or-create-buffer
                      "testnet" target
                      (if (clatter-channel-name-p target) 'channel 'query))))
            (with-current-buffer buf
              (setq-local clatter-chathistory--last-timestamp seen))
            (clatter-test-with-mock-send
              (if (clatter-channel-name-p target)
                  (clatter-chathistory--on-join
                   conn '("testnick" "user" "host") target nil nil)
                (clatter-chathistory--on-targets-batch
                 conn "chathistory-targets" nil
                 (list (list :target target :time (cdr (car (last backlog)))))))
              (let* ((request (split-string (clatter-test-last-sent)))
                     (operation (nth 1 request))
                     (reference (nth 3 request))
                     (limit (string-to-number (nth 4 request))))
                (should (equal (nth 2 request) target))
                (should (member operation '("LATEST" "AFTER")))
                (should (string-prefix-p "timestamp=" reference))
                (let* ((bound (clatter-parse-iso8601
                               (substring reference (length "timestamp="))))
                       (unseen (cl-remove-if-not
                                (lambda (entry) (time-less-p bound (cdr entry)))
                                backlog))
                       ;; A truncating server keeps newest for LATEST,
                       ;; but oldest for AFTER.
                       (page (if (equal operation "LATEST")
                                 (last unseen limit)
                               (cl-subseq unseen 0 (min limit (length unseen))))))
                  (should (equal bound seen))
                  (should (equal (mapcar #'car page)
                                 (number-sequence 51 150))))))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-first-join-fetches-latest ()
  "An automatic first join requests the latest 100 messages without a cursor."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")
               "testnet" "testnick")))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-join
           conn '("testnick" "user" "host") "#emacs" nil nil)
          (should (equal clatter-test--sent-lines
                         '("CHATHISTORY LATEST #emacs * 100"))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-batch-skips-channels ()
  "TARGETS batch skips channel targets (channels are handled on JOIN)."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-targets-batch
           conn "chathistory-targets" nil
           (list (list :target "#emacs" :time (encode-time 0 0 12 1 1 2026 t))))
          (should-not clatter-test--sent-lines))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-batch-skips-own-nick ()
  "TARGETS batch skips entries where the target is our own nick."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")
               "testnet" "testnick")))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-targets-batch
           conn "chathistory-targets" nil
           (list (list :target "testnick" :time (encode-time 0 0 12 1 1 2026 t))))
          (should-not clatter-test--sent-lines))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-batch-multiple-dm-targets ()
  "TARGETS batch with multiple DM targets fetches history for each."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-targets-batch
           conn "chathistory-targets" nil
           (list (list :target "alcor" :time (encode-time 0 0 12 1 1 2026 t))
                 (list :target "jazzah" :time (encode-time 0 0 11 1 1 2026 t))
                 (list :target "#emacs" :time (encode-time 0 0 10 1 1 2026 t))))
          (should (clatter-test-sent-matching "^CHATHISTORY LATEST alcor "))
          (should (clatter-test-sent-matching "^CHATHISTORY LATEST jazzah "))
          ;; Channel target should NOT trigger a fetch
          (should-not (clatter-test-sent-matching "^CHATHISTORY.*#emacs")))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-batch-empty-messages ()
  "TARGETS batch with no messages is a harmless no-op."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-targets-batch
           conn "chathistory-targets" nil nil)
          (should-not clatter-test--sent-lines))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-fetch-targets-bounds-are-not-zero-time ()
  "TARGETS bounds must never be the zero time, which soju rejects.
soju parses each bound into a Go time value and answers
FAIL CHATHISTORY INVALID_PARAMS ... \"Invalid first bound\" for the zero
value, which is exactly 0001-01-01T00:00:00.000Z."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory-fetch-targets conn 50)
          (let ((line (clatter-test-last-sent)))
            (should-not (string-match-p "0001-01-01" line))
            ;; Newest bound first: a truncating server keeps recent targets.
            (should (string-match-p
                     "TARGETS timestamp=9999-.* timestamp=1970-" line))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-batch-ignores-other-batch-types ()
  "A non-targets batch never triggers target fetches."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (clatter-test-with-mock-send
          (clatter-chathistory--on-targets-batch
           conn "chathistory" "alcor"
           (list (list :target "alcor" :time (encode-time 0 0 12 1 1 2026 t))))
          (should-not clatter-test--sent-lines))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-response-parses-target-and-time ()
  "A CHATHISTORY TARGETS batch line yields the target name and its time.
The name is the second parameter, not the TARGETS subcommand, and the
timestamp is a parameter rather than a server-time tag."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")))
        (entries nil))
    (unwind-protect
        (let ((clatter-batch-complete-hook
               (list (lambda (_conn batch-type _target messages)
                       (when (clatter-chathistory--targets-batch-p batch-type)
                         (setq entries messages))))))
          (clatter-dispatch-message
           conn (clatter-test-parse "BATCH +tgt draft/chathistory-targets"))
          (clatter-dispatch-message
           conn (clatter-test-parse
                 "@batch=tgt CHATHISTORY TARGETS alcor 2026-01-01T12:00:00.000Z"))
          (clatter-dispatch-message conn (clatter-test-parse "BATCH -tgt"))
          (should (= (length entries) 1))
          (should (equal (plist-get (car entries) :target) "alcor"))
          (should (equal (plist-get (car entries) :time)
                         (clatter-parse-iso8601 "2026-01-01T12:00:00.000Z"))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-response-fetches-dm-history ()
  "An end-to-end TARGETS batch fetches history for the DM target."
  (let ((conn (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory"))))
    (unwind-protect
        (let ((clatter-batch-complete-hook
               (list #'clatter-chathistory--on-targets-batch)))
          (clatter-test-with-mock-send
            (clatter-dispatch-message
             conn (clatter-test-parse "BATCH +tgt draft/chathistory-targets"))
            (clatter-dispatch-message
             conn (clatter-test-parse
                   "@batch=tgt CHATHISTORY TARGETS alcor 2026-01-01T12:00:00.000Z"))
            (clatter-dispatch-message conn (clatter-test-parse "BATCH -tgt"))
            (should (clatter-test-sent-matching "^CHATHISTORY LATEST alcor \\* 100$"))
            (should-not (clatter-test-sent-matching "TARGETS TARGETS"))))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-targets-browser-groups-and-opens-targets ()
  "The browser queries every server and exposes targets as navigable children."
  (let ((alpha (clatter-test-make-connection-with-caps
                '("server-time" "batch" "message-tags" "chathistory")
                "alpha"))
        (zeta (clatter-test-make-connection-with-caps
               '("server-time" "batch" "message-tags" "chathistory")
               "zeta"))
        browser)
    (unwind-protect
        (clatter-test-with-mock-send
          (save-window-excursion
            (clatter-chathistory-targets))
          (setq browser
                (get-buffer clatter-chathistory--targets-buffer-name))
          (should (= 2
                     (cl-count-if
                      (lambda (line)
                        (string-prefix-p "CHATHISTORY TARGETS " line))
                      clatter-test--sent-lines)))
          (clatter-chathistory--record-targets
           zeta "chathistory-targets" nil
           (list (list :target "alice")))
          (clatter-chathistory--record-targets
           alpha "draft/chathistory-targets" nil
           (list (list :target "#emacs")
                 (list :target "bob")))
          (with-current-buffer browser
            (should
             (equal
              (mapcar #'car (funcall tabulated-list-entries))
              '(("alpha") ("alpha" . "#emacs") ("alpha" . "bob")
                ("zeta") ("zeta" . "alice"))))
            (should (eq (lookup-key clatter-chathistory-targets-mode-map
                                    (kbd "RET"))
                        #'clatter-chathistory-targets-visit))
            (should (eq (lookup-key clatter-chathistory-targets-mode-map
                                    (kbd "o"))
                        #'clatter-chathistory-targets-visit-other-window))
            (should (eq (lookup-key clatter-chathistory-targets-mode-map
                                    (kbd "a"))
                        #'clatter-chathistory-targets-visit-quit))
            (goto-char (point-min))
            (search-forward "#emacs")
            (let ((name-start (- (point) (length "#emacs"))))
              (should (eq (get-text-property name-start 'face) 'link))
              (should (button-at name-start))
              (should-not (eq (get-text-property (1- name-start) 'face)
                              'link))
              (should-not (button-at (1- name-start))))
            (goto-char (point-min))
            (while (and (not (equal (tabulated-list-get-id)
                                    '("alpha" . "#emacs")))
                        (= (forward-line 1) 0)))
            (should (equal (tabulated-list-get-id)
                           '("alpha" . "#emacs")))
            (save-window-excursion
              (clatter-chathistory-targets-visit)))
          (should (clatter-get-buffer "alpha" "#emacs"))
          (should (clatter-test-sent-matching
                   "^CHATHISTORY LATEST #emacs \\* 100$")))
      (when (buffer-live-p browser)
        (kill-buffer browser))
      (clatter-test-cleanup))))

(ert-deftest clatter-chathistory-batch-feeds-completion-ranking ()
  "History playback feeds smart data, ranking backlog chatters first."
  (let ((conn (clatter-test-make-connection "testnet" "me"))
        (clatter-privmsg-hook nil)
        (clatter-action-hook nil)
        (clatter-join-hook nil)
        (clatter-batch-complete-hook nil))
    (unwind-protect
        (let* ((buf (clatter-get-or-create-buffer "testnet" "#chan"))
               (old (time-subtract nil (* 24 3600)))
               (new (time-subtract nil 60)))
          (clatter-ui-setup-buffer-if-needed buf)
          (with-current-buffer buf
            (setq-local clatter--nick-list (make-hash-table :test 'equal))
            (puthash "bob" '("" . "Bob") clatter--nick-list)
            (puthash "alice" '("" . "Alice") clatter--nick-list))
          ;; Bob chatted yesterday, Alice just now (in playback order).
          (clatter-ui--on-batch-complete
           conn "chathistory" "#chan"
           (list (list :type 'privmsg :sender "Bob" :text "old" :time old)
                 (list :type 'privmsg :sender "Alice" :text "hi" :time new)
                 (list :type 'join :sender "Bob" :text "" :time nil)))
          (should (equal (with-current-buffer buf
                           (clatter-completion--nicks))
                         '("Alice" "Bob"))))
      (clatter-test-cleanup))))

(provide 'test-chathistory)

;;; test-chathistory.el ends here
