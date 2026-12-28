;;; clatter-handlers.el --- IRC message dispatch and handling -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Glenn Thompson
;; Author: Glenn Thompson <glenn@paren.works>
;; SPDX-License-Identifier: MIT

;;; Commentary:

;; IRC message dispatch for clatter.el.
;; Routes parsed messages to appropriate handlers.
;; Ported from CLatter's net/irc.lisp irc-handle-message.

;;; Code:

(require 'cl-lib)
(require 'ring)
(require 'clatter-config)
(require 'clatter-protocol)
(require 'clatter-connection)
(require 'clatter-cap)
(require 'clatter-list)
(require 'clatter-banlist)

;; --- Event hooks for UI layer ---

(defvar clatter-privmsg-hook nil
  "Hook for PRIVMSG events.
Called with (CONN SENDER TARGET TEXT SERVER-TIME).")

(defvar clatter-notice-hook nil
  "Hook for NOTICE events.
Called with (CONN SENDER TARGET TEXT SERVER-TIME).")

(defvar clatter-join-hook nil
  "Hook for JOIN events.
Called with (CONN NICK CHANNEL ACCOUNT REALNAME).")

(defvar clatter-part-hook nil
  "Hook for PART events.
Called with (CONN NICK CHANNEL MESSAGE).")

(defvar clatter-quit-hook nil
  "Hook for QUIT events.
Called with (CONN NICK MESSAGE).")

(defvar clatter-nick-hook nil
  "Hook for NICK change events.
Called with (CONN OLD-NICK NEW-NICK).")

(defvar clatter-irc-mode-hook nil
  "Hook for MODE events.
Called with (CONN TARGET SETTER MODES).")

(defvar clatter-topic-hook nil
  "Hook for TOPIC events.
Called with (CONN CHANNEL NICK TOPIC AT).")

(defvar clatter-kick-hook nil
  "Hook for KICK events.
Called with (CONN CHANNEL NICK KICKED-NICK REASON).")

(defvar clatter-away-hook nil
  "Hook for AWAY events (IRCv3 away-notify).
Called with (CONN NICK AWAY-MSG).")

(defvar clatter-typing-hook nil
  "Hook for typing indicator events.
Called with (CONN NICK TARGET STATE).")

(defvar clatter-react-hook nil
  "Hook for reaction events (draft/react).
Called with (CONN NICK TARGET EMOJI MSGID).")

(defvar clatter-names-hook nil
  "Hook for NAMES reply events.
Called with (CONN CHANNEL NAMES-STRING).")

(defvar clatter-numeric-hook nil
  "Hook for unhandled numeric replies.
Called with (CONN NUMERIC PARAMS).")

(defvar clatter-whois-hook nil
  "Hook for WHOIS reply events.
Called with (CONN NICK INFO-ALIST).
INFO-ALIST keys: :user :host :realname :server :server-info
:channels :idle :signon :account :secure :away.")

(defvar clatter-motd-hook nil
  "Hook for MOTD display.
Called with (CONN MOTD-LINES) where MOTD-LINES is a list of strings.")

(defvar clatter-system-hook nil
  "Hook for system/log messages.
Called with (CONN TEXT).")

(defvar clatter-ctcp-hook nil
  "Hook for CTCP events (non-ACTION).
Called with (CONN SENDER TARGET COMMAND ARGS).")

(defvar clatter-ctcp-reply-hook nil
  "Hook for CTCP replies received via NOTICE.
Called with (CONN SENDER COMMAND REPLY-TEXT).")

(defvar clatter-action-hook nil
  "Hook for CTCP ACTION (/me) events.
Called with (CONN SENDER TARGET TEXT SERVER-TIME).")

(defvar clatter-welcome-hook nil
  "Hook for 001 RPL_WELCOME.
Called with (CONN NICK).")

(defvar clatter-batch-complete-hook nil
  "Hook for completed batch delivery.
Called with (CONN BATCH-TYPE TARGET MESSAGES) after CAP negotiation.")

(defvar clatter-bouncer-hook nil
  "Hook for BOUNCER command events (soju.im/bouncer-networks).
Called with (CONN SUBCOMMAND PARAMS) where PARAMS is the list of raw
BOUNCER command parameters after the subcommand.  NETWORK notifications
arrive inside a `soju.im/bouncer-networks' batch; the subcommand and
netid/attributes are delivered here as-is.")

(defvar clatter-invite-hook nil
  "Hook for INVITE events.
Called with (CONN SENDER NICK CHANNEL).")

(defvar clatter-wallops-hook nil
  "Hook for WALLOPS events.
Called with (CONN TEXT).")

;; --- Sent message tracking --

(defvar clatter-sent (make-hash-table :test #'equal)
  "Sent messages, keyed by network ID.")

(defconst clatter-sent-tracking-limit 1024
  "Fallback number of sent message IDs to remember per network.
Used when `clatter-buffer-max-lines' is nil (buffer truncation disabled),
so sent-message tracking still has a bounded ring size.")

(defun clatter-sent-add (network msgid)
  "Record MSGID as a sent message within NETWORK."
  (let* ((messages-and-ring (or (gethash network clatter-sent)
                                (puthash network (cons (make-hash-table :test #'equal)
                                                       (make-ring (or clatter-buffer-max-lines
                                                                      clatter-sent-tracking-limit)))
                                         clatter-sent)))
         (messages (car messages-and-ring))
         (inserted (cdr messages-and-ring)))
    ;; Evict older entries
    (unless (gethash msgid messages)
      (when (= (ring-length inserted) (ring-size inserted))
        (remhash (ring-ref inserted 0) messages))
      (ring-insert-at-beginning inserted msgid)
      (puthash msgid t messages))))

(defun clatter-sent-p (network msgid)
  "Returns whether we sent MSGID to NETWORK."
  (let ((messages-and-ring (gethash network clatter-sent)))
    (and messages-and-ring (gethash msgid (car messages-and-ring)))))

;; --- Main Dispatch ---

(defmacro clatter--set-unprefixed (target prefixes &optional discard)
  "Trim a status prefix from TARGET when a channel name follows it.
PREFIXES lists advertised status characters.  Return the trimmed character
unless DISCARD omits its construction."
  `(when (and ,prefixes
              (> (length ,target) 2)
              (seq-contains-p ,prefixes (aref ,target 0))
              (clatter-channel-prefix-p (aref ,target 1)))
     ,(if discard
          `(setq ,target (substring ,target 1))
        `(prog1 (string (aref ,target 0))
           (setq ,target (substring ,target 1))))))

(defun clatter--prepend-status-prefix (status-prefix text)
  "Prepend a human-readable description of STATUS-PREFIX to TEXT."
  (if status-prefix
      (let ((label (cond ((string= status-prefix "@") "[ops]")
                         ((string= status-prefix "+") "[voiced]")
                         (t (format "[%s]" status-prefix)))))
        (concat (propertize label 'face 'clatter-notice) " " text))
    text))

(defun clatter--handle-reaction (conn sender target parsed-tags)
  "Deliver or retain SENDER's reaction to TARGET on CONN from PARSED-TAGS."
  (let ((emoji (or (clatter-get-parsed-tag parsed-tags "+draft/react")
                   (clatter-get-parsed-tag parsed-tags "draft/react")))
        (msgid (or (clatter-get-parsed-tag parsed-tags "+reply")
                   (clatter-get-parsed-tag parsed-tags "+draft/reply")
                   (clatter-get-parsed-tag parsed-tags "draft/reply")))
        (batch-id (clatter-get-parsed-tag parsed-tags "batch")))
    (when (and emoji msgid)
      (if batch-id
          (clatter--retain-batch-message
           conn batch-id
           (list :type 'react :sender (clatter-prefix-nick sender)
                 :emoji emoji :parent-msgid msgid :target target
                 :time (clatter-get-parsed-server-time parsed-tags)))
        (run-hook-with-args 'clatter-react-hook conn sender target emoji msgid)))))

(defun clatter-dispatch-message (conn msg)
  "Dispatch parsed MSG on CONN to the appropriate handler."
  (let ((command (clatter-message-command msg))
        (params (clatter-message-params msg))
        (prefix (clatter-message-prefix msg))
        (tags (clatter-message-tags msg)))
    ;; Labeled-response bookkeeping runs before dispatch and never blocks
    ;; it: the message still falls through to its normal pcase branch.  A
    ;; batch header line carries the label (and starts the response batch);
    ;; any other labeled line is a complete single-line response.
    (let ((label (clatter-get-parsed-tag (clatter-parse-tags tags) "label")))
      (when label
        (clatter--labeled-on-labeled-line conn label msg))
      (setf (clatter-connection-dispatch-label conn) label))
    (pcase command
      ;; --- Core protocol ---
      ("PING"
       (setf (clatter-connection-last-activity conn) (float-time))
       (clatter-send conn (clatter-irc-pong (or (car params) ""))))

      ("PONG"
       (setf (clatter-connection-last-activity conn) (float-time))
       (setf (clatter-connection-ping-sent-time conn) nil))

      ("ACK"
       ;; Labeled-response acknowledgment; correlation is handled above.
       nil)

      ;; --- CAP / SASL ---
      ("CAP"
       (clatter-cap-handle conn params))

      ("AUTHENTICATE"
       (clatter-cap-handle-authenticate conn params))

      ("903"  ; RPL_SASLSUCCESS
       (clatter-cap-handle-sasl-success conn))

      ((or "904" "905" "906")  ; SASL failures / aborted
       (clatter-cap-handle-sasl-failure conn params))

      ;; --- Standard Replies (IRCv3) ---
      ("FAIL"
       (let* ((cmd (nth 0 params))
              (code (nth 1 params))
              (description (car (last params)))
              (context (when (> (length params) 3)
                         (string-join (cl-subseq params 2 (1- (length params))) " "))))
         (run-hook-with-args 'clatter-system-hook conn
                             (propertize
                              (if context
                                  (format "FAIL [%s/%s] %s: %s" cmd code context description)
                                (format "FAIL [%s/%s] %s" cmd code description))
                              'face 'clatter-error))))

      ("WARN"
       (let* ((cmd (nth 0 params))
              (code (nth 1 params))
              (description (car (last params)))
              (context (when (> (length params) 3)
                         (string-join (cl-subseq params 2 (1- (length params))) " "))))
         (run-hook-with-args 'clatter-system-hook conn
                             (propertize
                              (if context
                                  (format "WARN [%s/%s] %s: %s" cmd code context description)
                                (format "WARN [%s/%s] %s" cmd code description))
                              'face 'clatter-notice))))

      ("NOTE"
       (let* ((cmd (nth 0 params))
              (code (nth 1 params))
              (description (car (last params)))
              (context (when (> (length params) 3)
                         (string-join (cl-subseq params 2 (1- (length params))) " "))))
         (run-hook-with-args 'clatter-system-hook conn
                             (if context
                                 (format "NOTE [%s/%s] %s: %s" cmd code context description)
                               (format "NOTE [%s/%s] %s" cmd code description)))))

      ;; --- Server ERROR (sent before forced disconnect) ---
      ("ERROR"
       (let ((reason (or (car params) "Unknown")))
         (clatter--watchdog "SERVER-ERROR %s %s"
                            (clatter-connection-network-id conn) reason)
         ;; Detect a services nick-regain kill so the reconnect logic
         ;; can back off and avoid an immediate re-collision loop.
         (when (string-match-p "regained by services" reason)
           (setf (clatter-connection-regain-kill-time conn) (float-time))
           (setf (clatter-connection-regain-kill-count conn)
                 (1+ (or (clatter-connection-regain-kill-count conn) 0)))
           (clatter--watchdog "REGAIN-KILL %s count=%d"
                              (clatter-connection-network-id conn)
                              (clatter-connection-regain-kill-count conn)))
         (message "[clatter] Server ERROR: %s" reason)
         (run-hook-with-args 'clatter-system-hook conn
                             (format "ERROR: %s" reason))))

      ;; --- Registration complete ---
      ("001"
       ;; Update nick from server response: the bouncer may assign us a
       ;; different nick than what we configured (e.g. our upstream nick).
       ;; Without this, DM routing breaks because clatter compares the
       ;; PRIVMSG target against the configured nick, not the actual one.
       (when (and params (stringp (nth 0 params)) (not (string-empty-p (nth 0 params))))
         (setf (clatter-connection-nick conn) (nth 0 params)))
       (clatter--watchdog "REGISTERED %s nick=%s"
                          (clatter-connection-network-id conn)
                          (clatter-connection-nick conn))
       (setf (clatter-connection-state conn) :connected)
       ;; Reset reconnect attempts only if this process remains stable.
       (clatter--start-reconnect-stable-timer conn)
       (let* ((process (clatter-connection-process conn))
              ;; The process plist contains keyword overrides supplied to
              ;; `clatter-connect'.  Fall back to the saved network config
              ;; for tests and for connections predating that plist.
              (config (or (and process
                               (process-get process :clatter-config))
                          (cdr (assoc (clatter-connection-network-id conn)
                                      clatter-networks #'equal))))
              (bouncer-p (plist-get config :bouncer)))
         ;; NickServ identify if not using SASL
         (let ((password (clatter-get-password
                          (clatter-connection-network-id conn) config)))
           (when (and clatter-auto-identify
                      (not bouncer-p)
                      password
                      (not (eq (clatter-connection-sasl-state conn) :done)))
             (clatter-send conn (clatter-irc-privmsg
                                 "NickServ"
                                 (format "IDENTIFY %s" password)))))
         ;; Autojoin - stagger joins to avoid overwhelming Emacs with
         ;; NAMES/WHOX responses for all channels at once
         (let ((channels (plist-get config :autojoin))
               (delay 0))
           (dolist (ch channels)
             (if (zerop delay)
                 (clatter-send conn (clatter-irc-join ch))
               (let ((channel ch))
                 (run-at-time delay nil
                              (lambda ()
                                (when (eq (clatter-connection-state conn) :connected)
                                  (clatter-send conn (clatter-irc-join channel)))))))
             (setq delay (+ delay 2)))))
       (run-hook-with-args 'clatter-welcome-hook conn (clatter-connection-nick conn))
       (run-hook-with-args 'clatter-connect-hook (clatter-connection-network-id conn))
       (message "[clatter] Connected to %s as %s"
                (clatter-connection-network-id conn)
                (clatter-connection-nick conn))
       ;; Soju bouncer control connection: ask the bouncer for its upstream
       ;; network list so the bouncer-networks fan-out can spawn a child
       ;; connection per network.  Only a control connection (`:bouncer t'
       ;; with a bare username) lists; child fan-out connections carry a
       ;; "/network" username and never re-list (avoids loops).
       (let* ((proc (clatter-connection-process conn))
              (bn-config (or (and proc (processp proc)
                                   (process-get proc :clatter-config))
                              (cdr (assoc (clatter-connection-network-id conn)
                                          clatter-networks #'equal)))))
         (when (and (clatter-bouncer-networks-p bn-config)
                    (member "soju.im/bouncer-networks"
                            (clatter-connection-cap-enabled conn)))
           (clatter-send conn "BOUNCER LISTNETWORKS")))
       ;; Start nick reclaim if we ended up with a fallback nick
       (clatter--maybe-start-nick-reclaim conn))

      ;; --- 005 RPL_ISUPPORT ---
      ("005"
       (unless (clatter-connection-isupport conn)
         (setf (clatter-connection-isupport conn)
               (make-hash-table :test 'equal)))
       (let ((isup (clatter-connection-isupport conn)))
         (dolist (param (cdr params))  ; skip first (nick) and last (:are supported...)
           (unless (string-prefix-p ":" param)
             (let ((eq-pos (cl-position ?= param)))
               (if eq-pos
                   (puthash (upcase (substring param 0 eq-pos))
                            (substring param (1+ eq-pos))
                            isup)
                 (puthash (upcase param) t isup)))))))

      ;; --- Banned ---
      ("465"
       (setf (clatter-connection-reconnect-enabled conn) nil)
       (setf (clatter-connection-reconnect-disabled-reason conn) :banned)
       (let ((reason (or (car (last params)) "No reason given")))
         (message "[clatter] BANNED from %s: %s (auto-reconnect disabled)"
                  (clatter-connection-network-id conn) reason)
         (run-hook-with-args 'clatter-system-hook conn
                             (format "BANNED: %s" reason))))

      ;; --- Nick in use ---
      ("433"
       (if (eq (clatter-connection-state conn) :connected)
           ;; Already connected - this is a failed reclaim attempt, just log it
           (run-hook-with-args 'clatter-system-hook conn
                               (format "Nick %s still in use, will retry"
                                       (clatter-connection-desired-nick conn)))
         ;; During registration - append _ and retry
         (let ((new-nick (concat (clatter-connection-nick conn) "_")))
           (setf (clatter-connection-nick conn) new-nick)
           (clatter-send conn (clatter-irc-nick new-nick))
           (run-hook-with-args 'clatter-system-hook conn
                               (format "Nick in use, trying %s" new-nick)))))

      ;; --- PRIVMSG ---
      ("PRIVMSG"
       (let* ((target (nth 0 params))
              (raw-text (nth 1 params))
              (parsed-tags (clatter-parse-tags tags))
              ;; --- >> EXTRACT MESSAGE TAGS ---
              (server-time (clatter-get-parsed-server-time parsed-tags))
              (batch-id (clatter-get-parsed-tag parsed-tags "batch"))
              (msgid (clatter-get-parsed-tag parsed-tags "msgid"))
              (react-emoji (or (clatter-get-parsed-tag parsed-tags "+draft/react")
                               (clatter-get-parsed-tag parsed-tags "draft/react")))
              (is-bot (assoc "bot" parsed-tags))
              (reply-to (or (clatter-get-parsed-tag parsed-tags "+draft/reply")
                            (clatter-get-parsed-tag parsed-tags "+reply")
                            (clatter-get-parsed-tag parsed-tags "draft/reply")))
              ;; --- << EXTRACT MESSAGE TAGS ---
              (is-reply-to-me (and reply-to
                                   (clatter-sent-p
                                    (clatter-connection-network-id conn) reply-to)))
              (parsed-prefix (clatter-parse-prefix prefix))
              (sender-nick (clatter-prefix-nick parsed-prefix))
              ;; STATUSMSG: detect prefix like @#channel or +#channel and strip
              ;; it from target
              (statusmsg-chars (let ((isup (clatter-connection-isupport conn)))
                                 (when isup (gethash "STATUSMSG" isup))))
              (status-prefix (clatter--set-unprefixed target statusmsg-chars)))
         ;; Record sent message
         (when (and msgid
                    (string-equal-ignore-case (clatter-connection-nick conn) sender-nick))
           (clatter-sent-add (clatter-connection-network-id conn) msgid))
         (clatter--handle-reaction conn parsed-prefix target parsed-tags)
         ;; CTCP
         (unless (and react-emoji reply-to (string-empty-p raw-text))
           (if (and (> (length raw-text) 1)
                    (= (aref raw-text 0) 1)
                    (= (aref raw-text (1- (length raw-text))) 1))
               (clatter--handle-ctcp conn parsed-prefix target raw-text status-prefix
                                    msgid server-time is-bot reply-to is-reply-to-me
                                    batch-id)
             (let ((text (clatter--prepend-status-prefix status-prefix raw-text)))
               ;; Mark sender as bot if draft/bot tag present
               (when is-bot
                 (setq sender-nick (propertize sender-nick 'clatter-bot t))
                 (setf (car parsed-prefix) sender-nick))
               ;; Attach msgid and reply-to as text properties
               (when msgid
                 (setq text (propertize text 'clatter-msgid msgid)))
               (when reply-to
                 (setq text (propertize text 'clatter-reply-to reply-to)))
               (when is-reply-to-me
                 (setq text (propertize text 'clatter-reply-to-me t)))
               (cond
                ;; Batched message
                (batch-id
                 (clatter--accumulate-batch conn batch-id sender-nick text server-time
                                            nil
                                            ;; draft/multiline-concat is a
                                            ;; valueless tag, so test for the
                                            ;; pair, not a value.
                                            (assoc "draft/multiline-concat"
                                                   parsed-tags)))
                ;; Normal message
                (t
                 (run-hook-with-args 'clatter-privmsg-hook
                                     conn parsed-prefix target text server-time))))))))

      ;; --- NOTICE ---
      ("NOTICE"
       (let ((raw-text (nth 1 params))
             (parsed-prefix (clatter-parse-prefix prefix)))
         ;; Check for CTCP reply in NOTICE (don't respond)
         (if (and (> (length raw-text) 1)
                  (= (aref raw-text 0) 1)
                  (= (aref raw-text (1- (length raw-text))) 1))
             (let* ((ctcp-content (substring raw-text 1 (1- (length raw-text))))
                    (space-pos (cl-position ?\s ctcp-content))
                    (ctcp-cmd (if space-pos (substring ctcp-content 0 space-pos) ctcp-content))
                    (ctcp-args (if space-pos (substring ctcp-content (1+ space-pos)) ""))
                    ;; A batch tag means playback, not a reply that just arrived.
                    (batch-id (clatter-get-parsed-tag (clatter-parse-tags tags) "batch")))
               (unless batch-id
                 (run-hook-with-args 'clatter-ctcp-reply-hook
                                     conn parsed-prefix ctcp-cmd ctcp-args)))
           (let* ((sender-nick (clatter-prefix-nick parsed-prefix))
                  (parsed-tags (clatter-parse-tags tags))
                  ;; --- >> EXTRACT MESSAGE TAGS ---
                  (server-time (clatter-get-parsed-server-time parsed-tags))
                  (msgid (clatter-get-parsed-tag parsed-tags "msgid"))
                  (is-bot (assoc "bot" parsed-tags))
                  (reply-to (or (clatter-get-parsed-tag parsed-tags "+draft/reply")
                                (clatter-get-parsed-tag parsed-tags "+reply")
                                (clatter-get-parsed-tag parsed-tags "draft/reply")))
                  ;; --- << EXTRACT MESSAGE TAGS ---
                  (is-reply-to-me (and reply-to
                                       (clatter-sent-p
                                        (clatter-connection-network-id conn) reply-to)))
                  (target (nth 0 params))
                  ;; STATUSMSG: detect prefix like @#channel or +#channel and strip
                  ;; it from target
                  (statusmsg-chars (let ((isup (clatter-connection-isupport conn)))
                                     (when isup (gethash "STATUSMSG" isup))))
                  (status-prefix (clatter--set-unprefixed target statusmsg-chars))
                  (text (clatter--prepend-status-prefix status-prefix raw-text)))
             ;; Mark sender as bot if draft/bot tag present
             (when is-bot
               (setq sender-nick (propertize sender-nick 'clatter-bot t))
               (setf (car parsed-prefix) sender-nick))
             ;; Attach msgid and reply-to as text properties
             (when msgid
               (setq text (propertize text 'clatter-msgid msgid)))
             (when reply-to
               (setq text (propertize text 'clatter-reply-to reply-to)))
             (when is-reply-to-me
               (setq text (propertize text 'clatter-reply-to-me t)))
             (run-hook-with-args 'clatter-notice-hook
                                 conn parsed-prefix target text server-time)))))

      ;; --- INVITE ---
      ("INVITE"
       (let* ((nick (nth 0 params))
              (channel (nth 1 params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-invite-hook conn parsed-prefix nick channel)))

      ;; --- JOIN ---
      ("JOIN"
       (let* ((channel (nth 0 params))
              (account (nth 1 params))
              (realname (nth 2 params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-join-hook
                             conn parsed-prefix channel account realname)))

      ;; --- PART ---
      ("PART"
       (let* ((channel (nth 0 params))
              (message (nth 1 params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-part-hook conn parsed-prefix channel message)))

      ;; --- QUIT ---
      ("QUIT"
       (let* ((message (nth 0 params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-quit-hook conn parsed-prefix message)))

      ;; --- NICK ---
      ("NICK"
       (let* ((new-nick (nth 0 params))
              (parsed-prefix (clatter-parse-prefix prefix))
              (old-nick (clatter-prefix-nick parsed-prefix)))
         (when (string-equal old-nick (clatter-connection-nick conn))
           (setf (clatter-connection-nick conn) new-nick)
           ;; Stop reclaim timer if we got our desired nick
           (when (and (clatter-connection-desired-nick conn)
                      (string-equal new-nick (clatter-connection-desired-nick conn))
                      (clatter-connection-nick-reclaim-timer conn))
             (cancel-timer (clatter-connection-nick-reclaim-timer conn))
             (setf (clatter-connection-nick-reclaim-timer conn) nil)
             (message "[clatter] Reclaimed nick %s" new-nick)))
         (run-hook-with-args 'clatter-nick-hook conn parsed-prefix new-nick)))

      ;; --- MODE ---
      ("MODE"
       (let* ((target (nth 0 params))
              (modes (cdr params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-irc-mode-hook conn target parsed-prefix modes)))

      ;; --- TOPIC ---
      ("TOPIC"
       (let* ((channel (nth 0 params))
              (topic (nth 1 params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-topic-hook conn channel parsed-prefix topic nil)))

      ;; --- KICK ---
      ("KICK"
       (let* ((channel (nth 0 params))
              (kicked (nth 1 params))
              (reason (nth 2 params))
              (parsed-prefix (clatter-parse-prefix prefix)))
         (run-hook-with-args 'clatter-kick-hook conn channel parsed-prefix kicked reason)))

      ;; --- WALLOPS ---
      ("WALLOPS"
       (when (nth 0 params)
         (run-hook-with-args 'clatter-wallops-hook conn (nth 0 params))))

      ;; --- RENAME (draft/channel-rename) ---
      ("RENAME"
       (let* ((old-channel (nth 0 params))
              (new-channel (nth 1 params))
              (reason (nth 2 params))
              (network (clatter-connection-network-id conn))
              (buf (clatter-get-buffer network old-channel)))
         (when buf
           ;; Update buffer-local target
           (with-current-buffer buf
             (setq clatter--target new-channel)
             (rename-buffer (format "*clatter: %s/%s*" network new-channel) t))
           ;; Update buffer registry: remove old, add new
           (clatter-remove-buffer network old-channel)
           (let ((new-key (cons network (downcase new-channel))))
             (setf (alist-get new-key clatter--buffer-alist nil nil #'equal) buf))
           ;; Notify
           (run-hook-with-args 'clatter-system-hook conn
                               (format "Channel %s renamed to %s%s"
                                       old-channel new-channel
                                       (if reason (format " (%s)" reason) ""))))))

      ;; --- AWAY (IRCv3 away-notify) ---
      ("AWAY"
       (let* ((parsed-prefix (clatter-parse-prefix prefix))
              (away-msg (nth 0 params)))
         (run-hook-with-args 'clatter-away-hook conn parsed-prefix away-msg)))

      ("305" ; RPL_UNAWAY
       (setf (clatter-connection-away-p conn) nil)
       (run-hook-with-args 'clatter-numeric-hook conn command params))

      ("306" ; RPL_NOWAWAY
       (setf (clatter-connection-away-p conn) t)
       (run-hook-with-args 'clatter-numeric-hook conn command params))

      ;; --- TAGMSG (typing indicators + reactions) ---
      ("TAGMSG"
       (let* ((parsed-prefix (clatter-parse-prefix prefix))
              (nick (clatter-prefix-nick parsed-prefix))
              (target (nth 0 params))
              (parsed-tags (clatter-parse-tags tags))
              (batch-id (clatter-get-parsed-tag parsed-tags "batch"))
              (typing-state (cdr (assoc "+typing" parsed-tags)))
              (statusmsg-chars (let ((isup (clatter-connection-isupport conn)))
                                 (when isup (gethash "STATUSMSG" isup)))))
         (clatter--set-unprefixed target statusmsg-chars t)
         ;; Typing indicator
         (when (and (not batch-id) typing-state
                    (not (string-equal nick (clatter-connection-nick conn))))
           (run-hook-with-args 'clatter-typing-hook conn parsed-prefix target typing-state))
         ;; Reaction
         (clatter--handle-reaction conn parsed-prefix target parsed-tags)))

      ;; --- CHATHISTORY (IRCv3 - TARGETS response entries) ---
      ;; Format: CHATHISTORY TARGETS <target> <timestamp>.  The timestamp is
      ;; a regular parameter, not a server-time tag, so parse it from PARAMS
      ;; and fall back to the tag if a server ever sends one.
      ("CHATHISTORY"
       (let* ((parsed-tags (clatter-parse-tags tags))
              (batch-id (clatter-get-parsed-tag parsed-tags "batch"))
              (subcommand (nth 0 params)))
         (when (and batch-id subcommand
                    (string-equal-ignore-case subcommand "TARGETS"))
           (let ((target (nth 1 params))
                 (time-str (nth 2 params)))
             (when target
               (clatter--retain-batch-message
                conn batch-id
                (list :type 'chathistory-targets
                      :target target
                      :time (or (and time-str
                                     (clatter-parse-iso8601 time-str))
                                (clatter-get-parsed-server-time parsed-tags)))))))))

      ;; --- MARKREAD (IRCv3 read-marker) ---
      ("MARKREAD"
       (when (fboundp 'clatter-read-marker--handle)
         (clatter-read-marker--handle conn tags params)))

      ;; --- BATCH ---
      ("BATCH"
       (clatter--handle-batch conn tags params))

      ;; --- BOUNCER (soju.im/bouncer-networks) ---
      ;; Server->client BOUNCER messages (NETWORK notifications, LISTNETWORKS
      ;; replies) run the hook.  FAIL BOUNCER errors arrive as a separate FAIL
      ;; command and are surfaced by the FAIL case above.
      ("BOUNCER"
       (run-hook-with-args 'clatter-bouncer-hook conn
                           (nth 0 params) (cdr params)))

      ;; --- 353 RPL_NAMREPLY ---
      ("353"
       (let ((channel (nth 2 params))
             (names-str (nth 3 params)))
         (when (and channel names-str)
           (run-hook-with-args 'clatter-names-hook conn channel names-str))))

      ;; --- 366 RPL_ENDOFNAMES ---
      ("366"
       ;; Send WHOX to get account names after NAMES completes
       (let ((channel (nth 1 params)))
         (when (and channel (string-prefix-p "#" channel))
           (clatter-send-whox conn channel))))

      ;; --- 354 RPL_WHOSPCRPL (WHOX reply) ---
      ("354"
       ;; Format: 354 <me> <token> <channel> <nick> <user> <host> <realname> <account> <flags>
       (let ((token (nth 1 params))
             (channel (nth 2 params))
             (nick (nth 3 params))
             (account (nth 7 params)))
         (when (and (string= token clatter-whox-token)
                    nick account
                    (not (string= account "0")))  ; "0" means no account
           (let ((buf (clatter-get-buffer
                       (clatter-connection-network-id conn) channel)))
             (when buf
               (clatter-nick-set-account buf nick account))))))

      ;; --- MOTD numerics ---
      ("375"  ; RPL_MOTDSTART
       (setf (clatter-connection--motd-lines conn) nil))
      ("372"  ; RPL_MOTD
       (push (or (car (last params)) "") (clatter-connection--motd-lines conn)))
      ("376"  ; RPL_ENDOFMOTD
       (let ((lines (nreverse (clatter-connection--motd-lines conn))))
         (run-hook-with-args 'clatter-motd-hook conn lines)
         (setf (clatter-connection--motd-lines conn) nil)))
      ("422"  ; ERR_NOMOTD
       (run-hook-with-args 'clatter-system-hook conn "No MOTD"))

      ;; --- WHOIS numerics ---
      ("311"  ; RPL_WHOISUSER
       (let ((nick (nth 1 params))
             (user (nth 2 params))
             (host (nth 3 params))
             (realname (nth 5 params)))
         (setf (clatter-connection--whois-data conn)
               (list :nick nick :user user :host host :realname realname))))
      ("276"  ; RPL_WHOISCERTFP
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :certfp (nth 2 params)))))
      ("307"  ; RPL_WHOISREGNICK
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :regnick (string-join (cddr params) "")))))
      ("312"  ; RPL_WHOISSERVER
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :server (nth 2 params))
           (plist-put data :server-info (nth 3 params)))))
      ("313"  ; RPL_WHOISOPERATOR
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :oper t))))
      ("319"  ; RPL_WHOISCHANNELS
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :channels (nth 2 params)))))
      ("320"  ; RPL_WHOISSPECIAL
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :special (string-join (cddr params) "")))))
      ("317"  ; RPL_WHOISIDLE
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :idle (nth 2 params))
           (plist-put data :signon (nth 3 params)))))
      ("330"  ; RPL_WHOISACCOUNT
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :account (nth 2 params)))))
      ("335"  ; RPL_WHOISBOT
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :bot t))))
      ("338"  ; RPL_WHOISACTUALLY
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :actually (string-join (reverse (cddr params)) " ")))))
      ("378"  ; RPL_WHOISHOST
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :conn (string-join (cddr params) " ")))))
      ("379"  ; RPL_WHOISMODES
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :modes (string-join (cddr params) " ")))))
      ("671"  ; RPL_WHOISSECURE
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :secure t))))
      ("301"  ; RPL_AWAY
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (plist-put data :away (nth 2 params)))))
      ("318"  ; RPL_ENDOFWHOIS
       (let ((data (clatter-connection--whois-data conn)))
         (when data
           (run-hook-with-args 'clatter-whois-hook conn
                               (plist-get data :nick) data)
           (setf (clatter-connection--whois-data conn) nil))))

      ;; --- LIST numerics ---
      ("322"  ; RPL_LIST
       (let ((channel (nth 1 params))
             (users (nth 2 params))
             (topic (or (nth 3 params) "")))
         (clatter-list--on-entry conn channel users topic)))
      ("323"  ; RPL_LISTEND
       (clatter-list--on-end conn))

      ;; --- BANLIST numerics ---
      ("367"  ; RPL_BANLIST
       (unless (clatter-banlist--on-ban
                conn
                (nth 1 params)
                (nth 2 params)
                (nth 3 params)
                (when (nth 4 params)
                  (string-to-number (nth 4 params))))
         (run-hook-with-args 'clatter-numeric-hook conn command params)))
      ("368"  ; RPL_ENDOFBANLIST
       (unless (clatter-banlist--on-end conn (nth 1 params))
         (run-hook-with-args 'clatter-numeric-hook conn command params)))

      ;; --- TOPIC numerics ---
      ("332"  ; RPL_TOPIC
       (let* ((channel (nth 1 params))
              (topic (nth 2 params))
              (network (clatter-connection-network-id conn))
              (buf (clatter-get-buffer network channel)))
         (clatter-set-topic buf topic)))
      ("333"  ; RPL_TOPICWHOTIME
       (let* ((channel (nth 1 params))
              (sender (clatter-parse-prefix (nth 2 params)))
              (at (when (nth 3 params) (string-to-number (nth 3 params))))
              (network (clatter-connection-network-id conn))
              (buf (clatter-get-buffer network channel))
              (topic (clatter-get-topic buf)))
         (run-hook-with-args 'clatter-topic-hook conn channel sender topic at)))

      ;; --- MONITOR numerics ---
      ("730"  ; RPL_MONONLINE
       (run-hook-with-args 'clatter-system-hook conn
                           (format "Online: %s" (nth 1 params))))
      ("731"  ; RPL_MONOFFLINE
       (run-hook-with-args 'clatter-system-hook conn
                           (format "Offline: %s" (nth 1 params))))
      ("732" nil)  ; RPL_MONLIST (ignore)
      ("733" nil)  ; RPL_ENDOFMONLIST
      ("734"       ; ERR_MONLISTFULL
       (run-hook-with-args 'clatter-system-hook conn
                           (format "Monitor list full (limit: %s)" (nth 1 params))))

      ;; --- Other numerics ---
      (_
       (if (and (> (length command) 0)
                (cl-every #'cl-digit-char-p command))
           (run-hook-with-args 'clatter-numeric-hook conn command params)
         (run-hook-with-args 'clatter-system-hook conn
                             (format "%s %s" command
                                     (string-join params " "))))))))

;; --- CTCP Handling ---

(defun clatter--handle-ctcp (conn
                             sender target raw-text
                             &optional
                             status-prefix
                             msgid server-time is-bot reply-to is-reply-to-me batch-id)
  "Handle CTCP request on CONN from SENDER to TARGET with RAW-TEXT, STATUS-PREFIX,
MSGID, SERVER-TIME, IS-BOT, REPLY-TO, IS-REPLY-TO-ME, and BATCH-ID."
  (let* ((ctcp-content (substring raw-text 1 (1- (length raw-text))))
         (space-pos (cl-position ?\s ctcp-content))
         (ctcp-cmd (upcase (if space-pos
                               (substring ctcp-content 0 space-pos)
                             ctcp-content)))
         (ctcp-args (if space-pos
                        (substring ctcp-content (1+ space-pos))
                      ""))
         (sender-nick (clatter-prefix-nick sender))
         (self-p (string-equal sender-nick (clatter-connection-nick conn))))
    (pcase ctcp-cmd
      ("ACTION"
       (let ((text (clatter--prepend-status-prefix status-prefix ctcp-args)))
         ;; Mark sender as bot if draft/bot tag present
         (when is-bot
           (setq sender-nick (propertize sender-nick 'clatter-bot t))
           (setf (car sender) sender-nick))
         ;; Attach msgid and reply-to as text properties
         (when msgid
           (setq text (propertize text 'clatter-msgid msgid)))
         (when reply-to
           (setq text (propertize text 'clatter-reply-to reply-to)))
         (when is-reply-to-me
           (setq text (propertize text 'clatter-reply-to-me t)))
         (if batch-id
             (clatter--accumulate-batch conn batch-id sender-nick text server-time
                                        'action)
           (run-hook-with-args 'clatter-action-hook
                               conn sender target text
                               server-time))))
      ;; Own requests, and playback. Answering a replayed query writes
      ;; another NOTICE into the bouncer log, which the next reconnect repeats.
      ((guard (or self-p batch-id)) nil)
      ("VERSION"
       (clatter-send conn (clatter-irc-ctcp-reply
                           sender-nick "VERSION"
                           (format "clatter.el %s" clatter-version)))
       (run-hook-with-args 'clatter-system-hook conn
                           (format "CTCP VERSION from %s" sender-nick)))
      ("PING"
       (clatter-send conn (clatter-irc-ctcp-reply sender-nick "PING" ctcp-args))
       (run-hook-with-args 'clatter-system-hook conn
                           (format "CTCP PING from %s" sender-nick)))
      ("TIME"
       (clatter-send conn (clatter-irc-ctcp-reply
                           sender-nick "TIME" (format-time-string "%F %T")))
       (run-hook-with-args 'clatter-system-hook conn
                           (format "CTCP TIME from %s" sender-nick)))
      (_
       (run-hook-with-args 'clatter-ctcp-hook
                           conn sender target ctcp-cmd ctcp-args)))))

;; --- Batch Handling ---

(defun clatter--batch-message-bytes (message)
  "Count retained string bytes in MESSAGE, including message ID properties.
Shared strings count once per field; non-string payloads are bounded by the
message count instead."
  (let ((bytes 0))
    (while message
      (let ((value (cadr message)))
        (when (stringp value)
          (cl-incf bytes (string-bytes value))
          (when (> (length value) 0)
            (dolist (property '(clatter-msgid clatter-reply-to))
              (let ((id (get-text-property 0 property value)))
                (when (stringp id)
                  (cl-incf bytes (string-bytes id))))))))
      (setq message (cddr message)))
    bytes))

(defun clatter--release-batch (conn batch)
  "Discharge BATCH's retained resources from CONN before delivery."
  (cl-decf (clatter-connection-batch-bytes conn) (plist-get batch :bytes))
  (cl-decf (clatter-connection-batch-message-count conn)
           (plist-get batch :message-count))
  (cl-decf (clatter-connection-batch-count conn)))

(defun clatter--flush-deferred-batches (conn)
  "Deliver completed batches deferred while CONN negotiated capabilities."
  (let ((batches (nreverse (clatter-connection-deferred-batches conn)))
        (proc (clatter-connection-process conn)))
    (setf (clatter-connection-deferred-batches conn) nil)
    (unwind-protect
        (while (and batches (eq proc (clatter-connection-process conn)))
          (let ((batch (pop batches)))
            (clatter--release-batch conn batch)
            (run-hook-with-args 'clatter-batch-complete-hook conn
                                (plist-get batch :type)
                                (plist-get batch :target)
                                (plist-get batch :messages))))
      ;; An error consumes only the batch whose hook ran.  Keep undelivered
      ;; batches accounted for and ordered ahead of any reentrant additions.
      ;; Never restore a disconnected or replaced session's payload.
      (when (eq proc (clatter-connection-process conn))
        (setf (clatter-connection-deferred-batches conn)
              (nconc (clatter-connection-deferred-batches conn)
                     (nreverse batches)))))))

(defun clatter--retain-batch-message (conn batch-id message)
  "Retain MESSAGE in BATCH-ID on CONN, or abort if a ceiling is exceeded."
  (let ((batch (gethash batch-id (clatter-connection-active-batches conn))))
    (when batch
      (let ((bytes (clatter--batch-message-bytes message)))
        (cond
         ((>= (clatter-connection-batch-message-count conn)
              clatter-max-batch-messages)
          (clatter--resource-limit-exceeded
           conn "retained batch messages" clatter-max-batch-messages))
         ((> (+ (clatter-connection-batch-bytes conn) bytes)
             clatter-max-batch-bytes)
          (clatter--resource-limit-exceeded
           conn "retained batch string bytes" clatter-max-batch-bytes))
         (t
          (cl-incf (clatter-connection-batch-bytes conn) bytes)
          (cl-incf (clatter-connection-batch-message-count conn))
          (cl-incf (plist-get batch :bytes) bytes)
          (cl-incf (plist-get batch :message-count))
          (push message (plist-get batch :messages))))))))

(defun clatter--accumulate-batch
    (conn batch-id sender text server-time &optional msg-type concat)
  "Accumulate a MSG-TYPE message into active batch BATCH-ID on CONN.

MSG-TYPE defaults to privmsg.  CONCAT non-nil marks the message as
continuing the previous one without a newline (draft/multiline-concat)."
  (clatter--retain-batch-message
   conn batch-id
   (list :type (or msg-type 'privmsg)
         :sender sender :text text :time server-time
         :concat concat)))

(defun clatter--handle-batch (conn _tags params)
  "Handle BATCH command on CONN with PARAMS."
  (let* ((ref (nth 0 params))
         (starting (and (> (length ref) 0) (= (aref ref 0) ?+)))
         (batch-id (substring ref 1))
         (active (clatter-connection-active-batches conn))
         (batch (gethash batch-id active)))
    (if starting
        (progn
          ;; Replacing an ID must discharge its old payload, too.
          (when batch
            (remhash batch-id active)
            (clatter--release-batch conn batch))
          (setq batch (list :id batch-id :type (nth 1 params)
                            :target (nth 2 params) :messages nil
                            :bytes 0 :message-count 0))
          (let ((bytes (clatter--batch-message-bytes batch)))
            (cond
             ((>= (clatter-connection-batch-count conn) clatter-max-batches)
              (clatter--resource-limit-exceeded
               conn "retained batches" clatter-max-batches))
             ((> (+ (clatter-connection-batch-bytes conn) bytes)
                 clatter-max-batch-bytes)
              (clatter--resource-limit-exceeded
               conn "retained batch string bytes" clatter-max-batch-bytes))
             (t
              (setf (plist-get batch :bytes) bytes)
              (cl-incf (clatter-connection-batch-bytes conn) bytes)
              (cl-incf (clatter-connection-batch-count conn))
              (puthash batch-id batch active)))))
      (when batch
        ;; Remove ownership before any hook can error or reuse this ID.
        (remhash batch-id active)
        (setf (plist-get batch :messages)
              (nreverse (plist-get batch :messages)))
        (clatter--labeled-complete-batch conn batch-id
                                         (plist-get batch :messages))
        (if (clatter-connection-cap-negotiating conn)
            (push batch (clatter-connection-deferred-batches conn))
          (clatter--release-batch conn batch)
          (run-hook-with-args 'clatter-batch-complete-hook conn
                              (plist-get batch :type)
                              (plist-get batch :target)
                              (plist-get batch :messages)))))))

(add-hook 'clatter-cap-complete-hook #'clatter--flush-deferred-batches)

;; --- Labeled Response ---

(defun clatter--labeled-on-labeled-line (conn label msg)
  "Deliver MSG for LABEL on CONN or wait for its response batch to close."
  (let ((entry (gethash label (clatter-connection-pending-labels conn)))
        (batch (car (clatter-message-params msg))))
    (when (and entry (not (plist-get entry :batch-id)))
      (if (and (not (plist-get entry :legacy))
               (string= (clatter-message-command msg) "BATCH")
               batch (string-prefix-p "+" batch) (> (length batch) 1))
          (plist-put entry :batch-id (substring batch 1))
        (clatter--labeled-complete conn label entry (list msg))))))

(defun clatter--labeled-complete-batch (conn batch-id messages)
  "Complete the pending entry whose captured batch header carries BATCH-ID
with the batch's interior MESSAGES."
  (let ((entry (cl-find-if
                (lambda (e) (string= batch-id (plist-get e :batch-id)))
                (hash-table-values (clatter-connection-pending-labels conn)))))
    (when entry
      (clatter--labeled-complete conn (plist-get entry :label) entry messages))))

(defun clatter--labeled-complete (conn label entry lines)
  "Remove LABEL's entry and run its callback with LINES.
The entry is removed before the callback so a callback error or
re-registration of the same label cannot fire it twice."
  (remhash label (clatter-connection-pending-labels conn))
  (when-let* ((callback (plist-get entry :callback)))
    (if (plist-get entry :legacy)
        (funcall callback (car lines))
      (funcall callback conn lines))))

;; --- Nick Reclaim ---

(defvar clatter-nick-reclaim-interval 15
  "Seconds between nick reclaim attempts.")

(defvar clatter-nick-reclaim-max-attempts 40
  "Max nick reclaim attempts before giving up (10 minutes at 15s interval).")

(defun clatter--connection-bouncer-p (conn)
  "Return non-nil when CONN uses a bouncer-managed upstream session.
The live process config takes precedence over the saved network entry so
temporary `clatter-connect' keyword overrides are honored."
  (let* ((process (clatter-connection-process conn))
         (config (or (and process (process-get process :clatter-config))
                     (cdr (assoc (clatter-connection-network-id conn)
                                 clatter-networks #'equal)))))
    (plist-get config :bouncer)))

(defun clatter--maybe-start-nick-reclaim (conn)
  "Start a nick reclaim timer on CONN if current nick differs from desired."
  ;; Cancel any existing reclaim timer
  (when (clatter-connection-nick-reclaim-timer conn)
    (cancel-timer (clatter-connection-nick-reclaim-timer conn))
    (setf (clatter-connection-nick-reclaim-timer conn) nil))
  (let ((desired (clatter-connection-desired-nick conn))
        (current (clatter-connection-nick conn)))
    (when (and clatter-nick-reclaim-enabled
               (not (clatter--connection-bouncer-p conn))
               desired current
               (not (string-equal current desired)))
      ;; Start periodic reclaim attempts.  The first attempt is delayed
      ;; by `clatter-nick-reclaim-initial-delay' so that services have
      ;; settled our SASL login and any ENFORCE hold before we act.
      (let ((attempts 0))
        (setf (clatter-connection-nick-reclaim-timer conn)
              (run-at-time clatter-nick-reclaim-initial-delay
                           clatter-nick-reclaim-interval
                           (lambda ()
                             (setq attempts (1+ attempts))
                             (cond
                              ;; Disabled at runtime, gave up, or disconnected
                              ((or (not clatter-nick-reclaim-enabled)
                                   (> attempts clatter-nick-reclaim-max-attempts)
                                   (not (eq (clatter-connection-state conn) :connected)))
                               (when (clatter-connection-nick-reclaim-timer conn)
                                 (cancel-timer (clatter-connection-nick-reclaim-timer conn))
                                 (setf (clatter-connection-nick-reclaim-timer conn) nil))
                               (when (> attempts clatter-nick-reclaim-max-attempts)
                                 (message "[clatter] Gave up reclaiming nick %s" desired)))
                              ;; Already have it
                              ((string-equal (clatter-connection-nick conn) desired)
                               (cancel-timer (clatter-connection-nick-reclaim-timer conn))
                               (setf (clatter-connection-nick-reclaim-timer conn) nil))
                              ;; Try reclaim
                              (t
                               (clatter--reclaim-nick conn desired))))))
        (message "[clatter] Will try to reclaim nick %s every %ds"
                 desired clatter-nick-reclaim-interval)))))

(defun clatter--reclaim-nick (conn desired)
  "Attempt to reclaim DESIRED nick on CONN.
When SASL-identified and `clatter-nick-reclaim-use-regain' is set, use
NickServ REGAIN so services hand us the nick as the authenticated owner
\(cooperating with ENFORCE).  Otherwise fall back to a bare NICK."
  (unless (clatter--connection-bouncer-p conn)
    (if (and clatter-nick-reclaim-use-regain
           (eq (clatter-connection-sasl-state conn) :done))
        (progn
          (clatter--watchdog "RECLAIM-REGAIN %s nick=%s"
                             (clatter-connection-network-id conn) desired)
          (clatter-send conn (clatter-irc-privmsg
                              "NickServ" (format "REGAIN %s" desired))))
      (clatter-send conn (clatter-irc-nick desired)))))

(provide 'clatter-handlers)

;;; clatter-handlers.el ends here
