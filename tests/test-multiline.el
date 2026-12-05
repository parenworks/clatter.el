;;; test-multiline.el --- Tests for draft/multiline -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for the draft/multiline extension: batch send construction,
;; receive-side accumulation with draft/multiline-concat, joining, and
;; the rendering branch that distinguishes live multiline batches from
;; history playback.

;;; Code:

(require 'ert)
(require 'clatter-ui)

;;; Join semantics

(ert-deftest clatter-test-join-multiline-basic ()
  "Lines without the concat flag join with newlines."
  (should (equal
           (clatter--join-multiline-messages
            '((:text "first line") (:text "second line")))
           "first line\nsecond line")))

(ert-deftest clatter-test-join-multiline-concat ()
  "Concat-flagged parts join without a newline."
  (should (equal
           (clatter--join-multiline-messages
            '((:text "first ")
              (:text "second" :concat t)
              (:text "third line")))
           "first second\nthird line")))

(ert-deftest clatter-test-join-multiline-single ()
  "A single part returns its text unchanged."
  (should (equal
           (clatter--join-multiline-messages '((:text "only line")))
           "only line")))

;;; Capability check

(ert-deftest clatter-test-multiline-supported-p ()
  "Cap detection follows the connection's enabled capabilities."
  (let ((conn (clatter-test-make-connection-with-caps
               '("batch" "echo-message" "draft/multiline"))))
    (should (clatter-ui--multiline-supported-p conn)))
  (let ((conn (clatter-test-make-connection-with-caps
               '("batch" "echo-message"))))
    (should-not (clatter-ui--multiline-supported-p conn))))

;;; Send construction

(ert-deftest clatter-test-send-multiline-batch-framing ()
  "A multiline send is one BATCH with framed PRIVMSGs."
  (let ((conn (clatter-test-make-connection-with-caps
               '("batch" "echo-message" "draft/multiline"))))
    (clatter-test-with-mock-send
     (clatter-ui--send-multiline conn "#chan" "line one\nline two\nline three")
     (let ((lines (reverse clatter-test--sent-lines)))
       (should (string-match "\\`BATCH \\+clatter[0-9]+ draft/multiline #chan\\'"
                             (nth 0 lines)))
       (should (equal (nth 1 lines) "PRIVMSG #chan :line one"))
       (should (equal (nth 2 lines) "PRIVMSG #chan :line two"))
       (should (equal (nth 3 lines) "PRIVMSG #chan :line three"))
       (should (string-match "\\`BATCH -clatter[0-9]+\\'" (nth 4 lines)))
       (should (= (length lines) 5))))
    (clatter-test-cleanup)))

(ert-deftest clatter-test-send-multiline-concat-tag ()
  "Continuation fragments of an over-long line carry multiline-concat."
  (let ((conn (clatter-test-make-connection-with-caps
               '("batch" "echo-message" "draft/multiline"))))
    (clatter-test-with-mock-send
     ;; Two lines: a short one, and one long enough to need two chunks
     ;; under a shrunken limit.
     (cl-letf (((symbol-function 'clatter-split-long-message)
                (lambda (_target text &optional _command)
                  (if (< (length text) 20)
                      (list text)
                    (list (substring text 0 20) (substring text 20))))))
       (clatter-ui--send-multiline conn "#chan" "short\nthis line is far too long for one chunk")
       (let ((lines (reverse clatter-test--sent-lines)))
         ;; Line 1 is short: no split, and a space-less trailing
         ;; parameter is sent without the colon.
         (should (equal (nth 1 lines) "PRIVMSG #chan short"))
         ;; Line 2 chunk 1: no concat tag.
         (should (equal (nth 2 lines)
                        "PRIVMSG #chan :this line is far too"))
         ;; Line 2 chunk 2: continuation carries the concat tag.
         (should (equal (nth 3 lines)
                        "@draft/multiline-concat PRIVMSG #chan : long for one chunk"))))
     (clatter-test-cleanup))))

;;; Receive accumulation

(ert-deftest clatter-test-receive-multiline-batch ()
  "A received draft/multiline batch accumulates with concat flags."
  (let ((conn (clatter-test-make-connection))
        batch-complete)
    (unwind-protect
        (let ((batch-handler (lambda (&rest args)
                               (setq batch-complete args))))
          (add-hook 'clatter-batch-complete-hook batch-handler)
          (unwind-protect
              (progn
                (clatter-dispatch-message
                 conn (clatter-test-parse
                       ":server BATCH +ml draft/multiline #chan"))
                (clatter-dispatch-message
                 conn (clatter-test-parse
                       "@batch=ml :alice!~a@host PRIVMSG #chan :hello"))
                (clatter-dispatch-message
                 conn (clatter-test-parse
                       "@batch=ml :alice!~a@host PRIVMSG #chan :big "))
                (clatter-dispatch-message
                 conn (clatter-test-parse
                       "@batch=ml;draft/multiline-concat :alice!~a@host PRIVMSG #chan :world"))
                (clatter-dispatch-message
                 conn (clatter-test-parse ":server BATCH -ml"))
                (should (equal (nth 1 batch-complete) "draft/multiline"))
                (should (equal (nth 2 batch-complete) "#chan"))
                (let* ((messages (nth 3 batch-complete))
                       (joined (clatter--join-multiline-messages messages)))
                  (should (equal joined "hello\nbig world"))))
            (remove-hook 'clatter-batch-complete-hook batch-handler)))
      (clatter-test-cleanup))))

;;; Rendering branch

(ert-deftest clatter-test-render-multiline-batch-live ()
  "A completed multiline batch renders as one live message."
  (let* ((conn (clatter-test-make-connection))
         (network (clatter-connection-network-id conn))
         rendered)
    (unwind-protect
        (let ((buf (clatter-get-or-create-buffer network "#chan" 'channel)))
          (unwind-protect
              (with-current-buffer buf
                (cl-letf (((symbol-function 'clatter-insert-privmsg)
                           (lambda (_buffer sender text _conn &optional _time _invisible)
                             (setq rendered (list sender text)))))
                  (clatter-ui--on-batch-complete
                   conn "draft/multiline" "#chan"
                   '((:type privmsg :sender "alice" :text "hello")
                     (:type privmsg :sender "alice" :text "big ")
                     (:type privmsg :sender "alice" :text "world" :concat t)))
                  (should (equal rendered '("alice" "hello\nbig world")))
                  ;; History playback renders each message
                  ;; separately through its dimmed path: the raw
                  ;; text, never a joined one.
                  (setq rendered nil)
                  (clatter-ui--on-batch-complete
                   conn "chathistory" "#chan"
                   '((:type privmsg :sender "alice" :text "old")))
                  (should (equal rendered '("alice" "old")))))
            (kill-buffer buf)))
      (clatter-test-cleanup))))

;;; send-input routing

(ert-deftest clatter-test-send-message-multiline-fallback ()
  "Without the cap, multi-line text falls back to per-line sends."
  (let ((conn (clatter-test-make-connection-with-caps
               '("batch" "echo-message"))))
    (clatter-test-with-mock-send
     (clatter-test-with-buffer
       (setq clatter--network "testnet")
       (setq clatter--target "#chan")
       (let ((sent nil))
         (cl-letf (((symbol-function 'clatter--send-message)
                    (lambda (text) (push text sent))))
           (clatter--send-message-multiline "one\ntwo\n\nthree")
           (should (equal (reverse sent) '("one" "two" "three"))))))
     (clatter-test-cleanup))))

(ert-deftest clatter-test-send-message-multiline-routed ()
  "With the cap, multi-line text goes out as one batch."
  (let ((conn (clatter-test-make-connection-with-caps
               '("batch" "echo-message" "draft/multiline"))))
    (clatter-test-with-mock-send
     (clatter-test-with-buffer
       (setq clatter--network "testnet")
       (setq clatter--target "#chan")
       (clatter--send-message-multiline "one\ntwo")
       (should (cl-some (lambda (l) (string-match-p "draft/multiline" l))
                        clatter-test--sent-lines)))
     (clatter-test-cleanup))))

(provide 'test-multiline)
;;; test-multiline.el ends here
