;;; test-paste.el --- Tests for the paste service module -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for clatter-paste: response parsing (URL and X-Token
;; extraction), error handling, and the choice prompt gating.

;;; Code:

(require 'ert)
(require 'clatter-paste)

(defmacro clatter-paste-test--with-service (url &rest body)
  "Run BODY with `clatter-paste-service-url' bound to URL."
  (declare (indent 1))
  `(let ((clatter-paste-service-url ,url))
     ,@body))

(ert-deftest clatter-test-paste-disabled-by-default ()
  "No service URL means the feature is off."
  (let ((clatter-paste-service-url nil))
    (should-not (clatter-paste-enabled-p)))
  (clatter-paste-test--with-service "https://paste.example.com"
    (should (clatter-paste-enabled-p))))

(ert-deftest clatter-test-paste-parse-response-success ()
  "A well-formed response yields URL and token."
  (pcase-let ((`(,url . ,rest)
              (clatter-paste--parse-response
               "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nX-Token: abc123def\r\n\r\nhttps://paste.example.com/abCD.txt\n")))
    (should (equal url "https://paste.example.com/abCD.txt"))
    (should (equal rest "abc123def"))))

(ert-deftest clatter-test-paste-parse-response-no-token ()
  "A service without X-Token still yields the URL."
  (pcase-let ((`(,url . ,rest)
              (clatter-paste--parse-response
               "HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\n\r\nhttps://paste.example.com/abCD.txt\n")))
    (should (equal url "https://paste.example.com/abCD.txt"))
    (should (equal rest ""))))

(ert-deftest clatter-test-paste-parse-response-error-status ()
  "An HTTP error status is reported with a nil URL."
  (pcase-let ((`(,url . ,info)
              (clatter-paste--parse-response
               "HTTP/1.1 413 Payload Too Large\r\nContent-Type: text/plain\r\n\r\nError: File too large\n")))
    (should (null url))
    (should (equal info "paste service returned HTTP 413"))))

(ert-deftest clatter-test-paste-parse-response-ansi-colors ()
  "ANSI-colored header output (pty curl) still parses.
curl colorizes headers when stdout looks like a terminal; the parser
strips the escapes before matching."
  (pcase-let ((`(,url . ,info)
              (clatter-paste--parse-response
               "HTTP/2 200 \r\n\e[1mcontent-type\e[0m: text/plain\r\n\e[1mx-token\e[0m: abc123\r\n\r\nhttps://s.example/x.txt\n")))
    (should (equal url "https://s.example/x.txt"))
    (should (equal info "abc123"))))

(ert-deftest clatter-test-paste-parse-response-garbage ()
  "An unparseable response reports a generic failure."
  (pcase-let ((`(,url . ,info)
              (clatter-paste--parse-response "complete garbage\n")))
    (should (null url))
    (should (equal info "could not parse paste service response"))))

(ert-deftest clatter-test-paste-save-token-format ()
  "Tokens are appended as TAB-separated timestamp, URL, token."
  (let ((clatter-paste-token-file
         (make-temp-file "clatter-paste-test-" nil ".tokens")))
    (unwind-protect
        (progn
          (clatter-paste--save-token "https://s.example/x.txt" "tok1")
          (clatter-paste--save-token "https://s.example/y.txt" "tok2")
          (clatter-paste--save-token "https://s.example/no-token.txt" nil)
          (with-temp-buffer
            (insert-file-contents clatter-paste-token-file)
            (let ((lines (split-string (buffer-string) "\n" t)))
              (should (= (length lines) 2))
              (should (string-match-p "\thttps://s.example/x.txt\ttok1$"
                                      (nth 0 lines)))
              (should (string-match-p "\thttps://s.example/y.txt\ttok2$"
                                      (nth 1 lines))))))
      (delete-file clatter-paste-token-file))))

(provide 'test-paste)
;;; test-paste.el ends here
