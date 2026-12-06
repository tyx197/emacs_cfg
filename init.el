;;; init.el --- Modular Emacs configuration entrance -*- lexical-binding: t -*-

;; `user-lisp/' is added to `load-path' automatically by Emacs 31+
;; (`prepare-user-lisp'), so no explicit `add-to-list' is needed here.

;; Basic core settings
(require 'core-settings)

;; Mouse & keyboard interaction
(require 'my-mouse)

;; Fonts (variables and `my/set-font-faces' are defined in early-init.el)
(my/set-font-faces)

;; Completion
(require 'completion)

;; Verilog
(require 'my-verilog)

;; JSON
(require 'my-json)

;; Org
(require 'my-org)

;; Custom file
(let ((my-el-file "~/.emacs.d/lisp/my.el"))
  (when (file-exists-p my-el-file)
    (load "~/.emacs.d/lisp/my.el")))
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(when (file-exists-p custom-file)
  (load custom-file))

;;; init.el ends here
