;;; early-init.el --- Emacs 27+ pre-initialisation config -*- lexical-binding: t -*-

;; Benchmark startup only when EMACS_BENCH is set to a non-empty value.
(when (and (getenv "EMACS_BENCH") (not (string-empty-p (getenv "EMACS_BENCH"))))
  (let ((elpa-dir (expand-file-name "elpa/" user-emacs-directory)))
    ;; Find dir start with benchmark-init-
    (let ((match (directory-files elpa-dir t "^benchmark-init-[0-9.]+" t)))
      (when match
        ;; Get the first mached
        (add-to-list 'load-path (car match))
        (require 'benchmark-init nil t)
        (when (fboundp 'benchmark-init/activate)
          (benchmark-init/activate))))))

(defun my-parse-number (str)
  "Try convert string to number. Return nil if failed."
  (when (and (stringp str) (not (string-empty-p str)))
    (string-to-number str)))

(defvar my-default-frame-width (my-parse-number (getenv "EMACS_WIDTH"))
  "Default frame width.")

(defvar my-default-frame-height (my-parse-number (getenv "EMACS_HEIGHT"))
  "Default frame height.")

(defvar my-default-frame-top (my-parse-number (getenv "EMACS_TOP"))
  "Default frame top.")

(defvar my-default-frame-left (my-parse-number (getenv "EMACS_LEFT"))
  "Default frame left.")

(defvar my-http-proxy (getenv "http_proxy")
  "HTTP proxy URL.")

(defvar my-https-proxy (getenv "https_proxy")
  "HTTPS proxy URL.")

(defvar my-no-proxy (getenv "no_proxy")
  "No proxy URL.")

(defun my-convert-no-proxy-to-regexp (no-proxy-str)
  "Convert host splited by comma to emacs regexp."
  (when (and (stringp no-proxy-str) (not (string-empty-p no-proxy-str)))
    (let ((items (mapcar (lambda (s) (string-remove-prefix "." s))
                         (split-string no-proxy-str "," t))))
      (format "\\(?:^\\|\\.\\)%s$" (regexp-opt items)))))

(defun my-proxy-strip-protocol (proxy-str)
  "Trim http:// or https:// in string."
  (replace-regexp-in-string "^https?://\\|/$" "" proxy-str))

(defvar my-emacs-repo (getenv "EMACS_REPO")
  "Custom Emacs repo URL.")

(defun my-repo-ensure-slash (url)
  "Make sure repo URL is ended with slash."
  (when (and (stringp url) (not (string-empty-p url)))
    (if (string-suffix-p "/" url) url (concat url "/"))))

;; Proxy
(setq url-proxy-services nil)

(when my-http-proxy
  (let ((host (my-proxy-strip-protocol my-http-proxy)))
    (when host (push `("http" . ,host) url-proxy-services))))

(when my-https-proxy
  (let ((host (my-proxy-strip-protocol my-https-proxy)))
    (when host (push `("https" . ,host) url-proxy-services))))

(when my-no-proxy
  (let ((host (my-convert-no-proxy-to-regexp my-no-proxy)))
    (when host (push `("no_proxy" . ,host) url-proxy-services))))

;; Package repo
(let ((my-base-url (my-repo-ensure-slash my-emacs-repo)))
  (when my-base-url
    (setq package-archives
          `(("gnu"    . ,(concat my-base-url "gnu/"))
            ("nongnu" . ,(concat my-base-url "nongnu/"))
            ("melpa"  . ,(concat my-base-url "melpa/"))))))

;; Fonts.  Set via environment variables:
;;   EMACS_FONT      - main font (required for any font setup)
;;   EMACS_HAN_FONT  - font for `han' / `cjk-misc' scripts (falls back to EMACS_FONT)
(defvar my-default-font (getenv "EMACS_FONT")
  "Default font for fixed and variable pitch.")

(defvar my-han-font (getenv "EMACS_HAN_FONT")
  "Font used for the `han' and `cjk-misc' scripts.
nil means use `my-default-font'.")

;; Must take effect before the frame is created to avoid a font/line-spacing
;; flicker at startup.
(when my-default-font
  (push `(font . ,my-default-font) default-frame-alist))
(setq-default line-spacing 0.2)

;; Parts that need a live frame.
(defun my/set-font-faces ()
  "Set frame font, CJK fontset and pitch faces."
  (when (and my-default-font (display-graphic-p))
    (set-frame-font my-default-font nil t)
    (dolist (script '(han cjk-misc))
      (set-fontset-font "fontset-default" script (or my-han-font my-default-font)))
    (set-face-attribute 'fixed-pitch    nil :font my-default-font)
    (set-face-attribute 'variable-pitch nil :font my-default-font :weight 'regular)))

;; Daemon: run after each new frame is created.
(add-hook 'server-after-make-frame-hook #'my/set-font-faces)

;; Frame width/height and position.
(when my-default-frame-width
  (push `(width . ,my-default-frame-width) default-frame-alist))
(when my-default-frame-height
  (push `(height . ,my-default-frame-height) default-frame-alist))
(when my-default-frame-top
  (push `(top . ,my-default-frame-top) default-frame-alist))
(when my-default-frame-left
  (push `(left . ,my-default-frame-left) default-frame-alist))

;; GUI defaults: menu bar, tool bar and scroll bars stay enabled.
(setq-default frame-inhibit-implied-resize t)
(setq inhibit-startup-screen t)
(setq initial-scratch-message nil)

;; Thin vertical bar cursor, blinking.
(setq-default cursor-type 'bar)
(setq cursor-bar-width 2)
(push '(cursor-type . bar) default-frame-alist)

;; Add load path
(add-to-list 'load-path (expand-file-name "site-lisp" user-emacs-directory))

;(setq package-enable-at-startup nil)

(provide 'early-init)
;;; early-init.el ends here
