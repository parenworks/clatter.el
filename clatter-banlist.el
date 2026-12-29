;;; clatter-banlist.el --- Channel ban list browser -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Glenn Thompson
;; Author: Glenn Thompson <glenn@paren.works>
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; Interactive ban list browser for clatter.el.
;; Sends MODE +b on a channel, accumulates RPL_BANLIST (367) entries,
;; and displays them in a tabulated-list buffer with filtering
;; and unban-on-RET.

;;; Code:

(require 'cl-lib)
(require 'clatter-connection)
(require 'clatter-model)

;; --- State ---

(defvar clatter-banlist--entries nil
  "Accumulated ban list entries.
Each entry is (MASK WHO WHEN) where WHO is the nick, nickmask, or server
name that set the ban (or nil), and WHEN is a unix timestamp or 0.")

(defvar clatter-banlist--conn nil
  "Connection associated with the current ban list request.
Nil when no request is pending.")

(defvar clatter-banlist--channel nil
  "Channel associated with the current ban list request.")

(defvar clatter-banlist--filter ""
  "Current filter string for the ban list.")

;; --- Buffer-local state ---

(defvar-local clatter-banlist--local-entries nil
  "Ban list entries displayed by the ban list buffer.")

(defvar-local clatter-banlist--local-conn nil
  "Connection associated with the ban list buffer.")

(defvar-local clatter-banlist--local-channel nil
  "Channel displayed by the ban list buffer.")

(defvar-local clatter-banlist--local-filter nil
  "Filter string currently active within the ban list buffer.")

;; --- Accumulation (called from handlers) ---

(defun clatter-banlist--pending-p (conn channel)
  "Return non-nil when a ban list request for CHANNEL on CONN is pending.
Channel names are compared using the server's CASEMAPPING."
  (and conn channel clatter-banlist--channel
       (eq conn clatter-banlist--conn)
       (let ((isupport (clatter-connection-isupport conn)))
         (clatter-nick-equal-p channel clatter-banlist--channel
                               (and isupport (gethash "CASEMAPPING" isupport))))))

(defun clatter-banlist--on-ban (conn channel mask &optional who when)
  "Accumulate ban MASK set by WHO at WHEN (unix time or nil) on CHANNEL for CONN.
WHO and WHEN come from the optional <who> and <set-ts> fields of
RPL_BANLIST (367).  Return non-nil if the reply belongs to a pending
request."
  (when (clatter-banlist--pending-p conn channel)
    (push (list mask who (or when 0)) clatter-banlist--entries)
    t))

(defun clatter-banlist--on-end (conn channel)
  "Ban list complete for CHANNEL on CONN - display results.
Return non-nil if the reply belongs to a pending request, which is then
finished."
  (when (clatter-banlist--pending-p conn channel)
    ;; Prefer the server's spelling so one channel maps to one buffer.
    (setq clatter-banlist--channel channel)
    (clatter-banlist--display)
    (setq clatter-banlist--conn nil)
    t))

;; --- Display ---

(defun clatter-banlist--format-when (entry)
  "Return a display string for the WHEN timestamp of ENTRY."
  (let ((when (nth 2 entry)))
    (if (> when 0)
        (format-time-string "%Y-%m-%d %H:%M:%S" when)
      "-")))

(defun clatter-banlist--format-who (entry)
  "Return a display string for the WHO field of ENTRY."
  (or (nth 1 entry) "-"))

(defvar clatter-banlist-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") #'clatter-banlist-unban)
    (define-key map (kbd "g") #'clatter-banlist-refresh)
    (define-key map (kbd "f") #'clatter-banlist-filter)
    (define-key map (kbd "/") #'clatter-banlist-filter)
    (define-key map (kbd "q") #'quit-window)
    map)
  "Keymap for `clatter-banlist-mode'.")

(define-derived-mode clatter-banlist-mode tabulated-list-mode "Clatter-Banlist"
  "Major mode for browsing IRC channel ban lists."
  (setq tabulated-list-format
        [("Ban" 30 t)
         ("Set by" 16 t)
         ("Set at" 18 (lambda (a b)
                        (string> (aref (cadr a) 2) (aref (cadr b) 2))))])
  (setq tabulated-list-padding 2)
  (setq tabulated-list-sort-key '("Ban" . t))
  (tabulated-list-init-header))

(defun clatter-banlist--display ()
  "Display the accumulated ban list in a buffer."
  (let* ((network (clatter-connection-network-id clatter-banlist--conn))
         (channel clatter-banlist--channel)
         (buf-name (format "*clatter-banlist: %s/%s*" network channel))
         (buf (get-buffer-create buf-name)))
    (with-current-buffer buf
      (clatter-banlist-mode)
      ;; --- >> Set buffer local state ---
      (setq clatter-banlist--local-entries
            (sort (copy-sequence clatter-banlist--entries)
                  (lambda (a b) (string< (nth 0 a) (nth 0 b)))))
      (setq clatter-banlist--local-conn clatter-banlist--conn)
      (setq clatter-banlist--local-channel clatter-banlist--channel)
      (setq clatter-banlist--local-filter clatter-banlist--filter)
      ;; --- << Set buffer local state ---
      (clatter-banlist--refresh-display)
      (goto-char (point-min)))
    (pop-to-buffer buf)
    (message "%d ban%s in %s. RET=unban, f=filter, g=refresh"
             (length clatter-banlist--entries)
             (if (= (length clatter-banlist--entries) 1) "" "s")
             channel)))

(defun clatter-banlist--refresh-display ()
  "Refresh the tabulated list display with current filter."
  (let* ((entries (buffer-local-value 'clatter-banlist--local-entries
                                      (current-buffer)))
         (filter clatter-banlist--local-filter)
         (filtered (if (string-empty-p filter)
                       entries
                     (cl-remove-if-not
                      (lambda (e)
                        (or (string-match-p filter (nth 0 e))
                            (and (nth 1 e)
                                 (string-match-p filter (nth 1 e)))))
                      entries))))
    (setq tabulated-list-entries
          (mapcar (lambda (e)
                    (list (nth 0 e)
                          (vector (nth 0 e)
                                  (clatter-banlist--format-who e)
                                  (clatter-banlist--format-when e))))
                  filtered))
    (tabulated-list-print t)))

;; --- Commands ---

(defun clatter-banlist-unban ()
  "Remove the ban mask at point from the channel."
  (interactive)
  (let ((mask (tabulated-list-get-id)))
    (when mask
      (let* ((conn (buffer-local-value 'clatter-banlist--local-conn
                                       (current-buffer)))
             (channel (buffer-local-value 'clatter-banlist--local-channel
                                          (current-buffer))))
        (when conn ;; When the current buffer is the ban list
          (clatter-send conn (format "MODE %s -b %s" channel mask))
          (message "Removing ban %s from %s..." mask channel))))))

(defun clatter-banlist-refresh ()
  "Re-send MODE and refresh the ban list."
  (interactive)
  (let ((conn (buffer-local-value 'clatter-banlist--local-conn
                                  (current-buffer)))
        (channel (buffer-local-value 'clatter-banlist--local-channel
                                     (current-buffer))))
    (when (and conn channel) ;; When the current buffer is the ban list
      (setq clatter-banlist--entries nil) ;; Reset accumulator
      (setq clatter-banlist--conn conn)
      (setq clatter-banlist--channel channel)
      (setq clatter-banlist--filter (or clatter-banlist--local-filter ""))
      (clatter-send conn (format "MODE %s +b" channel))
      (message "Refreshing ban list..."))))

(defun clatter-banlist-filter ()
  "Filter the ban list by pattern."
  (interactive)
  ;; When the current buffer is the ban list
  (when clatter-banlist--local-filter
    (setq clatter-banlist--local-filter
          (read-string "Filter (regexp): " clatter-banlist--local-filter))
    (clatter-banlist--refresh-display)
    (message "Showing %d bans" (length tabulated-list-entries))))

;; --- Entry point ---

(defun clatter-banlist-request (conn channel)
  "Send MODE +b on CHANNEL of CONN and prepare to display the ban list.
Per RFC 1459, `MODE <channel> +b` requests the list of ban masks, which
the server replies with RPL_BANLIST (367) lines terminated by
RPL_ENDOFBANLIST (368)."
  (setq clatter-banlist--entries nil)
  (setq clatter-banlist--conn conn)
  (setq clatter-banlist--channel channel)
  (setq clatter-banlist--filter "")
  (clatter-send conn (format "MODE %s +b" channel))
  (message "Fetching ban list for %s..." channel))

(provide 'clatter-banlist)

;;; clatter-banlist.el ends here
