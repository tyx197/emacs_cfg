;;; my-json.el --- JSON settings  -*- lexical-binding: t -*-

(when (treesit-available-p)
  (add-to-list 'major-mode-remap-alist '(js-json-mode . json-ts-mode)))

(provide 'my-json)
;;; my-json.el ends here
