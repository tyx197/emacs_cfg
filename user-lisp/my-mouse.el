;;; my-mouse.el --- Native mouse & keyboard interaction  -*- lexical-binding: t -*-

;; Smooth pixel-accurate scrolling with the mouse wheel.
(pixel-scroll-precision-mode 1)
(setq mouse-wheel-scroll-amount     '(1 ((shift) . 5) ((control) . nil))
      mouse-wheel-progressive-speed nil
      scroll-conservatively         101
      scroll-margin                 3)

;; Drag to select.  Both gestures are built in:
;;   mouse-1 drag      -> mouse-drag-region            (plain region)
;;   C-M-mouse-1 drag  -> mouse-drag-region-rectangle  (rectangle/block)
(setq mouse-drag-copy-region  t     ; copy the dragged region to the kill ring
      mouse-yank-at-point     t     ; yank inserts at point, not at the click position
      mouse-autoselect-window nil)  ; focus does not follow the mouse
(transient-mark-mode 1)
(delete-selection-mode 1)           ; typing/pasting replaces an active region

;; Right-click context menu.
(context-menu-mode 1)

(provide 'my-mouse)
;;; my-mouse.el ends here
