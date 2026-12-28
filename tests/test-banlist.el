;;; test-banlist.el --- Tests for clatter-banlist.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the channel ban list browser (/banlist).

;;; Code:

(require 'test-helper)
(require 'clatter-ui)
(require 'clatter-banlist)
(require 'clatter-commands)

;; --- Cleanup ---

(defun clatter-test-banlist--cleanup ()
  "Kill ban list display buffers and reset global state."
  (dolist (buf (buffer-list))
    (when (and (buffer-live-p buf)
               (string-prefix-p "*clatter-banlist:" (buffer-name buf)))
      (kill-buffer buf)))
  (setq clatter-banlist--entries nil)
  (setq clatter-banlist--conn nil)
  (setq clatter-banlist--channel nil)
  (clatter-test-cleanup))

;; --- Request ---

(ert-deftest clatter-test-banlist-request-sends-mode ()
  "clatter-banlist-request sends a MODE query for the channel."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-test-with-mock-send
     (clatter-banlist-request conn "#chan")
     (should (equal (clatter-test-last-sent) "MODE #chan +b")))
    (clatter-test-banlist--cleanup)))

;; --- Accumulation ---

(ert-deftest clatter-test-banlist-accumulates-367 ()
  "367 lines for the queried channel are accumulated in order."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-banlist-request conn "#chan")
    (clatter-dispatch-message
     conn (clatter-test-parse ":server 367 testnick #chan *bad@host.example.com"))
    (clatter-dispatch-message
     conn (clatter-test-parse ":server 367 testnick #chan @op!user@host"))
    (should (= (length clatter-banlist--entries) 2))
    (should (equal (car clatter-banlist--entries) '("@op!user@host" nil 0)))
    (should (equal (cadr clatter-banlist--entries) '("*bad@host.example.com" nil 0)))
    (clatter-test-banlist--cleanup)))

(ert-deftest clatter-test-banlist-parses-who-and-set-ts ()
  "The optional <who> and <set-ts> params are parsed into the entry."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-banlist-request conn "#chan")
    (clatter-dispatch-message
     conn (clatter-test-parse ":server 367 testnick #chan *bad@host evilop 1700000000"))
    (should (equal clatter-banlist--entries '(("*bad@host" "evilop" 1700000000))))
    (clatter-test-banlist--cleanup)))

(ert-deftest clatter-test-banlist-ignores-other-channel ()
  "367 lines for a different channel are not accumulated."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-banlist-request conn "#chan")
    (clatter-dispatch-message
     conn (clatter-test-parse ":server 367 testnick #other *"))
    (should (null clatter-banlist--entries))
    (clatter-test-banlist--cleanup)))

(ert-deftest clatter-test-banlist-ignores-other-conn ()
  "367 lines from a different connection are not accumulated."
  (clatter-test-banlist--cleanup)
  (let ((conn1 (clatter-test-make-connection "net1"))
        (conn2 (clatter-test-make-connection "net2")))
    (clatter-banlist-request conn1 "#chan")
    (clatter-dispatch-message
     conn2 (clatter-test-parse ":server 367 testnick #chan *"))
    (should (null clatter-banlist--entries))
    (clatter-test-banlist--cleanup)))

;; --- Display ---

(ert-deftest clatter-test-banlist-display-on-368 ()
  "368 opens the ban list buffer with the accumulated entries."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-banlist-request conn "#chan")
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 367 testnick #chan *bad@host"))
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 368 testnick #chan"))
          (let ((buf (get-buffer "*clatter-banlist: testnet/#chan*")))
            (should buf)
            (with-current-buffer buf
              (should (eq major-mode 'clatter-banlist-mode))
              (should (= (length tabulated-list-entries) 1))
              (should (string-match-p "\\*bad@host" (buffer-string))))))
      (clatter-test-banlist--cleanup))))

(ert-deftest clatter-test-banlist-empty-list ()
  "368 without 367 entries opens the buffer with no rows."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-banlist-request conn "#chan")
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 368 testnick #chan"))
          (let ((buf (get-buffer "*clatter-banlist: testnet/#chan*")))
            (should buf)
            (with-current-buffer buf
              (should (null tabulated-list-entries)))))
      (clatter-test-banlist--cleanup))))

(ert-deftest clatter-test-banlist-filter-hides-matches ()
  "Refreshing with a filter shows only matching masks."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-banlist-request conn "#chan")
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 367 testnick #chan *bad@host"))
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 367 testnick #chan *good@host"))
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 368 testnick #chan"))
          (with-current-buffer (get-buffer "*clatter-banlist: testnet/#chan*")
            (setq clatter-banlist--local-filter "bad")
            (clatter-banlist--refresh-display)
            (should (= (length tabulated-list-entries) 1))
            (should (string= (caar tabulated-list-entries) "*bad@host"))))
      (clatter-test-banlist--cleanup))))

;; --- Request lifecycle ---

(defun clatter-test-banlist--reply (conn channel &rest masks)
  "Dispatch a complete ban list reply for CHANNEL on CONN listing MASKS."
  (dolist (mask masks)
    (clatter-dispatch-message
     conn (clatter-test-parse
           (format ":server 367 testnick %s %s op 1700000000" channel mask))))
  (clatter-dispatch-message
   conn (clatter-test-parse (format ":server 368 testnick %s :End" channel))))

(defun clatter-test-banlist--rows (channel)
  "Return the number of rows in the ban list buffer for CHANNEL."
  (with-current-buffer (format "*clatter-banlist: testnet/%s*" channel)
    (length tabulated-list-entries)))

(ert-deftest clatter-test-banlist-unrequested-reply-uses-numeric-hook ()
  "Replies to a plain MODE +b still reach `clatter-numeric-hook'."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection))
        numerics)
    (unwind-protect
        (let ((clatter-numeric-hook
               (list (lambda (_conn command _params) (push command numerics)))))
          (clatter-test-banlist--reply conn "#chan" "*bad@host")
          (should (equal (nreverse numerics) '("367" "368")))
          (should-not (get-buffer "*clatter-banlist: testnet/#chan*")))
      (clatter-test-banlist--cleanup))))

(ert-deftest clatter-test-banlist-finished-request-ignores-later-replies ()
  "A plain MODE +b after /banlist neither duplicates rows nor is swallowed."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection))
        numerics)
    (unwind-protect
        (let ((clatter-numeric-hook
               (list (lambda (_conn command _params) (push command numerics)))))
          (clatter-test-with-mock-send
           (clatter-banlist-request conn "#chan"))
          (clatter-test-banlist--reply conn "#chan" "*bad@host")
          (should-not numerics)
          (clatter-test-banlist--reply conn "#chan" "*bad@host")
          (should (equal (nreverse numerics) '("367" "368")))
          (should (= (clatter-test-banlist--rows "#chan") 1)))
      (clatter-test-banlist--cleanup))))

(ert-deftest clatter-test-banlist-refresh-older-buffer ()
  "Refreshing a ban list works after another channel's list was opened."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (clatter-test-with-mock-send
         (dolist (channel '("#one" "#two"))
           (clatter-banlist-request conn channel)
           (clatter-test-banlist--reply conn channel "*a@host"))
         (with-current-buffer "*clatter-banlist: testnet/#one*"
           (clatter-banlist-refresh))
         (should (equal (clatter-test-last-sent) "MODE #one +b"))
         (clatter-test-banlist--reply conn "#one" "*a@host" "*b@host")
         (should (= (clatter-test-banlist--rows "#one") 2))
         (should (= (clatter-test-banlist--rows "#two") 1)))
      (clatter-test-banlist--cleanup))))

(ert-deftest clatter-test-banlist-channel-case-insensitive ()
  "A reply spelling the channel differently still completes the request."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (clatter-test-with-mock-send
         (clatter-banlist-request conn "#Emacs")
         (clatter-test-banlist--reply conn "#emacs" "*bad@host")
         (should (= (clatter-test-banlist--rows "#emacs") 1)))
      (clatter-test-banlist--cleanup))))

;; --- Unban ---

(ert-deftest clatter-test-banlist-unban-sends-mode ()
  "clatter-banlist-unban sends MODE -b for the mask at point."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-banlist-request conn "#chan")
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 367 testnick #chan *bad@host"))
          (clatter-dispatch-message
           conn (clatter-test-parse ":server 368 testnick #chan"))
          (clatter-test-with-mock-send
           (with-current-buffer (get-buffer "*clatter-banlist: testnet/#chan*")
             (search-forward "*bad@host")
             (clatter-banlist-unban)
             (should (equal (clatter-test-last-sent)
                            "MODE #chan -b *bad@host")))))
      (clatter-test-banlist--cleanup))))

;; --- /banlist command ---

(ert-deftest clatter-test-cmd-banlist-current-channel ()
  "/banlist in a channel buffer queries that channel."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-test-with-buffer
     (cl-letf ((clatter--network "testnet")
               (clatter--target "#chan"))
       (clatter-test-with-mock-send
        (clatter-cmd-banlist "")
        (should (equal (clatter-test-last-sent) "MODE #chan +b")))))
    (clatter-test-banlist--cleanup)))

(ert-deftest clatter-test-cmd-banlist-explicit-channel ()
  "/banlist with an argument queries that channel."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-test-with-buffer
     (cl-letf ((clatter--network "testnet")
               (clatter--target "#chan"))
       (clatter-test-with-mock-send
        (clatter-cmd-banlist "  #other  ")
        (should (equal (clatter-test-last-sent) "MODE #other +b")))))
    (clatter-test-banlist--cleanup)))

(ert-deftest clatter-test-cmd-banlist-usage-in-query ()
  "/banlist in a query buffer without an argument sends nothing."
  (clatter-test-banlist--cleanup)
  (let ((conn (clatter-test-make-connection)))
    (clatter-test-with-buffer
     (cl-letf ((clatter--network "testnet")
               (clatter--target "someuser"))
       (clatter-test-with-mock-send
        (clatter-cmd-banlist "")
        (should (null clatter-test--sent-lines)))))
    (clatter-test-banlist--cleanup)))

(ert-deftest clatter-test-cmd-banlist-not-connected ()
  "/banlist without a connection sends nothing."
  (clatter-test-banlist--cleanup)
  (clatter-test-with-buffer
   (cl-letf ((clatter--network "testnet")
             (clatter--target "#chan"))
     (clatter-test-with-mock-send
      (clatter-cmd-banlist "")
      (should (null clatter-test--sent-lines)))))
  (clatter-test-banlist--cleanup))

(provide 'test-banlist)

;;; test-banlist.el ends here
