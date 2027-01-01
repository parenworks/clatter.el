;;; clatter-evil.el --- Evil bindings for clatter's special buffers -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Glenn Thompson
;; Author: Glenn Thompson <glenn@paren.works>
;; SPDX-License-Identifier: MIT

;;; Commentary:
;; Normal-state bindings for clatter's read-only special buffers, where
;; evil's state maps shadow the major-mode keymaps (RET becomes
;; `evil-ret', q records a macro).  Inert without evil: bindings are
;; installed as soon as `evil-mode' is enabled (or immediately, if evil
;; is already loaded), and `evil-define-key*' is resolved dynamically so
;; this file byte-compiles in evil-free environments.

;;; Code:

(require 'clatter-nicklist)
(require 'clatter-feed)

;;;###autoload
(defun clatter-evil-setup ()
  "Install normal-state bindings for clatter's special buffers."
  (interactive)
  (unless (fboundp 'evil-define-key*)
    (user-error "Evil is not loaded"))
  (let ((define-key* (intern "evil-define-key*")))
    (funcall define-key* 'normal clatter-feed-mode-map
             (kbd "RET") #'clatter-feed-visit
             "q" #'quit-window)
    (funcall define-key* 'normal clatter-nicklist-mode-map
             (kbd "RET") #'clatter-nicklist-query
             "q" #'clatter-nicklist-close
             "gr" #'clatter-nicklist-refresh)
    (remove-hook 'evil-mode-hook #'clatter-evil-setup)))

(if (featurep 'evil)
    (clatter-evil-setup)
  (add-hook 'evil-mode-hook #'clatter-evil-setup))

(provide 'clatter-evil)

;;; clatter-evil.el ends here
