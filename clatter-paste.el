;;; clatter-paste.el --- Large-paste upload service -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Glenn Thompson
;; Author: Glenn Thompson <glenn@paren.works>
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Offer to upload large pastes to an external paste service instead of
;; flooding the channel with line-by-line PRIVMSGs.
;;
;; The service contract is a single HTTP POST of the paste as
;; multipart/form-data returning a plain-text URL (and, optionally, a
;; management token in the X-Token response header).  Any compatible
;; service works - CrafterBin (https://github.com/parenworks/crafterbin)
;; is the reference implementation - and no Emacs package dependencies
;; are introduced: the upload shells out to curl asynchronously, like
;; `clatter-url-preview'.
;;
;; The feature is disabled unless `clatter-paste-service-url' is set.

;;; Code:

(require 'cl-lib)

(defgroup clatter-paste nil
  "Large-paste upload service for clatter."
  :group 'clatter)

(defcustom clatter-paste-service-url nil
  "Base URL of the paste service used for large pastes.
Set to a service accepting multipart/form-data file uploads and
returning a plain-text URL, e.g. \"https://crafterbin.glennstack.dev\".
When nil, large pastes fall back to the plain flood confirmation."
  :type '(choice (const :tag "Disabled" nil)
                 (string :tag "Service URL"))
  :group 'clatter-paste)

(defcustom clatter-paste-token-file
  (expand-file-name "clatter/paste-tokens"
                    (or (getenv "XDG_DATA_HOME") "~/.local/share"))
  "File where paste management tokens are stored.
Each line is TAB-separated: timestamp, URL, token.  Tokens are only
saved when the service returns an X-Token header."
  :type 'file
  :group 'clatter-paste)

(defcustom clatter-paste-timeout 30
  "Seconds to wait for the paste service before giving up."
  :type 'natnum
  :group 'clatter-paste)

(defvar clatter-paste--counter 0
  "Monotonic counter for paste upload process names.")

(defun clatter-paste-enabled-p ()
  "Return non-nil when a paste service is configured."
  (and (stringp clatter-paste-service-url)
       (> (length clatter-paste-service-url) 0)))

(defun clatter-paste--save-token (url token)
  "Append URL and TOKEN to `clatter-paste-token-file'."
  (when (and url token (> (length token) 0))
    (let ((dir (file-name-directory clatter-paste-token-file)))
      (when dir (make-directory dir :parents))
      (unless (file-exists-p clatter-paste-token-file)
        (write-region "" nil clatter-paste-token-file)
        (set-file-modes clatter-paste-token-file #o600))
      (write-region (format "%s\t%s\t%s\n"
                            (format-time-string "%Y-%m-%dT%H:%M:%S%z")
                            url token)
                    nil clatter-paste-token-file 'append))))

(defun clatter-paste--strip-ansi (string)
  "Strip ANSI escape sequences from STRING."
  (replace-regexp-in-string "\e\\[[0-9;]*[A-Za-z]" "" string))

(defun clatter-paste--parse-response (raw-output)
  "Parse curl -i RAW-OUTPUT; return (URL . TOKEN) or (nil . error).
ANSI escapes are stripped first: curl colorizes headers when it
believes stdout is a terminal."
  (let* ((output (clatter-paste--strip-ansi raw-output))
         (token (when (string-match
                       "^[Xx]-[Tt]oken:[ \t]*\\([^ \t\r\n]+\\)" output)
                  (match-string 1 output)))
        (url (with-temp-buffer
               (insert output)
               (goto-char (point-max))
               ;; The body's last non-empty line is the URL.
               (while (and (bolp) (eolp) (not (bobp)))
                 (forward-line -1))
               (when (and (bolp) (eolp))
                 (forward-line -1))
               (string-trim
                (buffer-substring-no-properties
                 (line-beginning-position) (line-end-position))))))
    (cond ((string-match-p "^https?://" url)
           (cons url (or token "")))
          ((string-match "\\`HTTP/1\\.[01] \\([0-9]+\\)" output)
           (cons nil (format "paste service returned HTTP %s"
                             (match-string 1 output))))
          (t (cons nil "could not parse paste service response")))))

(defun clatter-paste--sentinel (callback process event)
  "Call CALLBACK with the parsed result of PROCESS finishing EVENT."
  (when (memq (process-status process) '(exit signal))
    (let ((output (with-current-buffer (process-buffer process)
                    (buffer-string))))
      (funcall (if (eq (process-status process) 'exit)
                   (lambda ()
                     (pcase-let ((`(,url . ,info)
                                  (clatter-paste--parse-response output)))
                       (if url
                           (progn
                             (clatter-paste--save-token url info)
                             (funcall callback url))
                         (funcall callback nil (or info "upload failed")))))
                 (lambda ()
                   (funcall callback nil
                            (format "curl exited: %s"
                                    (string-trim event))))))
      ;; Kill the temp buffer with the process.
      (let ((buf (process-buffer process)))
        (when (buffer-live-p buf) (kill-buffer buf))))))

(defun clatter-paste-upload (text callback)
  "Upload TEXT to the configured paste service asynchronously.
CALLBACK is called with (URL) on success, or (nil ERROR) on failure."
  (unless (clatter-paste-enabled-p)
    (error "No paste service configured"))
  (let* ((output (generate-new-buffer " *clatter-paste*"))
         (temp-file (make-temp-file "clatter-paste-" nil ".txt"))
         (coding-system-for-write 'utf-8))
    (write-region text nil temp-file nil :silent)
    (make-process
     :name (format "clatter-paste-%d" (cl-incf clatter-paste--counter))
     :buffer output :noquery t
     ;; A pty (the default) makes curl believe it talks to a terminal
     ;; and colorize the headers with ANSI escapes, which breaks
     ;; parsing.  A plain pipe keeps the output clean, matching
     ;; `clatter-url-preview'.
     :connection-type 'pipe
     :sentinel (lambda (process event)
                 (clatter-paste--sentinel callback process event))
     :command (list "curl" "-s" "-i" "-m"
                    (number-to-string clatter-paste-timeout)
                    "--proto" "=http,https"
                    "-F" (format "file=@%s" temp-file)
                    clatter-paste-service-url))
    ;; The temp file can go once curl has opened it.
    (run-at-time 5 nil
                 (lambda ()
                   (condition-case _
                       (delete-file temp-file)
                     (file-error nil))))
    t))

(defun clatter-paste-offer-choice (nlines target)
  "Ask what to do with a paste of NLINES lines destined for TARGET.
Returns one of `upload', `send' or `cancel'.  Only offers the upload
option when a paste service is configured."
  (if (clatter-paste-enabled-p)
      (let ((choice (read-char-choice
                      (format "Paste %d lines to %s: \
[p]aste-service, [s]end lines, [q]uit? " nlines (or target "?"))
                      '(?p ?s ?q))))
        (pcase choice
          (?p 'upload)
          (?s 'send)
          (?q 'cancel)))
    (if (y-or-n-p (format "Paste %d lines to %s? " nlines (or target "?")))
        'send
      'cancel)))

(provide 'clatter-paste)
;;; clatter-paste.el ends here
