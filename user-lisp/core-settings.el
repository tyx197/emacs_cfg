;;; core-settings.el --- Language, backups, indentation, UI  -*- lexical-binding: t -*-

;; Setting coding
(set-language-environment "UTF-8")
(prefer-coding-system 'utf-8-unix)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)

;; Disable backup and auto-save
(setq make-backup-files nil)
(setq auto-save-default nil)

;; Indent
(setq-default indent-tabs-mode nil
              tab-width 4)
(global-set-key (kbd "C-c i") 'indent-relative)

;; Theme load path
(add-to-list 'custom-theme-load-path (expand-file-name "themes" user-emacs-directory))

;; Enable global line numbers
(global-display-line-numbers-mode)

;; Disable ring bell
(setq ring-bell-function 'ignore)

(provide 'core-settings)
;;; core-settings.el ends here
