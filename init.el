;;; init.el --- Modular Emacs configuration entrance -*- lexical-binding: t -*-

;; Add submodule lisp direcotry to load path
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Basic core settings
(require 'core-settings)

;; Mouse & keyboard interaction
(require 'my-mouse)

;; Font settings
(require 'fonts)

;; Completion
(require 'completion)

;; Verilog
(require 'verilog)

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
