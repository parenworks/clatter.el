;;; test-wallops.el --- Tests for WALLOPS display -*- lexical-binding: t; -*-

;;; Code:

(require 'test-helper)
(require 'clatter-ui)

;; --- Dispatch ---

(ert-deftest clatter-test-wallops-dispatch ()
  "WALLOPS dispatches to clatter-wallops-hook with the text."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (let ((calls (clatter-test-capture-hook clatter-wallops-hook
                       (clatter-dispatch-message
                        conn (clatter-test-parse
                              ":server WALLOPS :server restart in 5 minutes")))))
          (should (= (length calls) 1))
          (should (eq (nth 0 (car calls)) conn))
          (should (equal (nth 1 (car calls)) "server restart in 5 minutes")))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-not-system-hook ()
  "WALLOPS is not routed to the generic system-hook catch-all."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (let ((calls (clatter-test-capture-hook clatter-system-hook
                       (clatter-dispatch-message
                        conn (clatter-test-parse ":server WALLOPS :hello")))))
          (should (= (length calls) 0)))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-missing-message-ignored ()
  "WALLOPS without a text parameter is ignored (malformed per RFC 1459 5.6)."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (let ((calls (clatter-test-capture-hook clatter-wallops-hook
                       (clatter-dispatch-message
                        conn (clatter-test-parse ":server WALLOPS")))))
          (should (= (length calls) 0)))
      (clatter-test-cleanup))))

;; --- Server buffer display ---

(ert-deftest clatter-test-wallops-shown-in-server-buffer ()
  "WALLOPS is inserted into the server buffer with the configured prefix."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-dispatch-message
           conn (clatter-test-parse ":server WALLOPS :hello from the server"))
          (let* ((buf (clatter-get-server-buffer "testnet"))
                 (content (with-current-buffer buf (buffer-string))))
            (should (string-match-p (rx "[WALLOPS] hello from the server") content))
            (should (with-current-buffer buf
                      (save-excursion
                        (goto-char (point-min))
                        (and (search-forward "hello from the server" nil t)
                             (let ((face (get-char-property (match-beginning 0) 'face)))
                               (memq 'clatter-wallops
                                     (if (listp face) face (list face))))))))))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-custom-prefix ()
  "WALLOPS honors a customized clatter-wallops-prefix."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (let ((clatter-wallops-prefix "<WALL>"))
          (clatter-dispatch-message conn (clatter-test-parse ":server WALLOPS :hi there"))
          (let* ((buf (clatter-get-server-buffer "testnet"))
                 (content (with-current-buffer buf (buffer-string))))
            (should (string-match-p "<WALL> hi there" content))
            (should-not (string-match-p "\\[WALLOPS\\]" content))))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-nil-prefix ()
  "WALLOPS with a nil prefix shows plain text."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (let ((clatter-wallops-prefix nil))
          (clatter-dispatch-message conn (clatter-test-parse ":server WALLOPS :just text"))
          (let* ((buf (clatter-get-server-buffer "testnet"))
                 (content (with-current-buffer buf (buffer-string))))
            (should (string-match-p "just text" content))
            (should-not (string-match-p "\\[WALLOPS\\]" content))))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-prefix-face-preserved ()
  "A clatter-wallops-prefix with a face property keeps that face, on the prefix only."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (let ((clatter-wallops-prefix (propertize "<WALL>" 'face 'italic)))
          (clatter-dispatch-message conn (clatter-test-parse ":server WALLOPS :hi there"))
          (let ((buf (clatter-get-server-buffer "testnet")))
            (with-current-buffer buf
              (should (string-match-p "<WALL> hi there" (buffer-string)))
              (should (save-excursion
                        (goto-char (point-min))
                        (and (search-forward "<WALL>" nil t)
                             (let ((face (get-char-property (1- (point)) 'face)))
                               (memq 'italic
                                     (if (listp face) face (list face)))))))
              (should-not (save-excursion
                            (goto-char (point-min))
                            (and (search-forward "<WALL>" nil t)
                                 (let ((face (get-char-property (1- (point)) 'face)))
                                   (memq 'clatter-wallops
                                         (if (listp face) face (list face)))))))
              (should (save-excursion
                        (goto-char (point-min))
                        (and (search-forward "hi there" nil t)
                             (let ((face (get-char-property (match-beginning 0) 'face)))
                               (memq 'clatter-wallops
                                     (if (listp face) face (list face))))))))))
      (clatter-test-cleanup))))

;; --- Face ---

(ert-deftest clatter-test-wallops-face-on-text ()
  "The clatter-wallops face is applied to the message text, not the prefix."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-dispatch-message conn (clatter-test-parse ":server WALLOPS :hi there"))
          (with-current-buffer (clatter-get-server-buffer "testnet")
            (should (string-match-p (rx "[WALLOPS] hi there") (buffer-string)))
            (should-not (save-excursion
                          (goto-char (point-min))
                          (and (search-forward "[WALLOPS]" nil t)
                               (let ((face (get-char-property (1- (point)) 'face)))
                                 (memq 'clatter-wallops
                                       (if (listp face) face (list face)))))))
            (should (save-excursion
                      (goto-char (point-min))
                      (and (search-forward "hi there" nil t)
                           (let ((face (get-char-property (match-beginning 0) 'face)))
                             (memq 'clatter-wallops
                                   (if (listp face) face (list face)))))))))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-prefix-system-face ()
  "A prefix without a face property displays with the clatter-system face."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-dispatch-message conn (clatter-test-parse ":server WALLOPS :hi there"))
          (with-current-buffer (clatter-get-server-buffer "testnet")
            (should (save-excursion
                      (goto-char (point-min))
                      (and (search-forward "[WALLOPS]" nil t)
                           (let ((face (get-char-property (1- (point)) 'face)))
                             (memq 'clatter-system
                                   (if (listp face) face (list face)))))))))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-face-mirc-precedence ()
  "mIRC formatting keeps precedence over the clatter-wallops face."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-dispatch-message
           conn (clatter-test-parse
                 (concat ":server WALLOPS :" "\x02" "bold word" "\x0F" " plain")))
          (with-current-buffer (clatter-get-server-buffer "testnet")
            (should (save-excursion
                      (goto-char (point-min))
                      (and (search-forward "bold word" nil t)
                           (let* ((pos (match-beginning 0))
                                  (face (get-char-property pos 'face))
                                  (flist (if (listp face) face (list face)))
                                  ;; Later faces in the list win, so the
                                  ;; mIRC face must appear after the
                                  ;; clatter-wallops face, as with
                                  ;; clatter-notice.
                                  (mirc (cl-position '(:weight bold) flist :test #'equal))
                                  (wallops (cl-position 'clatter-wallops flist)))
                             (and mirc
                                  (or (not wallops) (> mirc wallops)))))))
            (should (save-excursion
                      (goto-char (point-min))
                      (and (search-forward "plain" nil t)
                           (let ((face (get-char-property (match-beginning 0) 'face)))
                             (memq 'clatter-wallops
                                   (if (listp face) face (list face)))))))))
      (clatter-test-cleanup))))

;; --- Formatting ---

(ert-deftest clatter-test-wallops-mirc-codes-rendered ()
  "mIRC codes in WALLOPS text are rendered, not shown raw."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-dispatch-message
           conn (clatter-test-parse (concat ":server WALLOPS :\x02restart\x0F soon")))
          (let* ((buf (clatter-get-server-buffer "testnet"))
                 (content (with-current-buffer buf (buffer-string))))
            (should (string-match-p (rx "[WALLOPS] restart soon") content))
            (should-not (string-match-p "[\x02\x0F]" content))
            (should (with-current-buffer buf
                      (save-excursion
                        (goto-char (point-min))
                        (when (search-forward "restart" nil t)
                          (let ((face (get-char-property (match-beginning 0) 'face)))
                            (cl-member 'bold
                                       (apply #'append
                                              (mapcar #'ensure-list
                                                      (ensure-list face)))
                                       :test #'eq))))))))
      (clatter-test-cleanup))))

(ert-deftest clatter-test-wallops-urls-highlighted ()
  "URLs in WALLOPS text are highlighted as clickable buttons."
  (let ((conn (clatter-test-make-connection)))
    (unwind-protect
        (progn
          (clatter-dispatch-message
           conn (clatter-test-parse
                 ":server WALLOPS :see https://example.com for details"))
          (should (with-current-buffer (clatter-get-server-buffer "testnet")
                    (save-excursion
                      (goto-char (point-min))
                      (when (search-forward "https://example.com" nil t)
                        (let ((pos (match-beginning 0)))
                          (and (get-text-property pos 'clatter-url)
                               (get-text-property pos 'button))))))))
      (clatter-test-cleanup))))

(provide 'test-wallops)

;;; test-wallops.el ends here
