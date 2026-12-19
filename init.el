;;; -*- lexical-binding: t; -*-

(defun bx-sa1/open-config-dir ()
  "Open config dir"
  (interactive)
  (find-file (expand-file-name "lisp" user-emacs-directory)))

(defvar +lisp-path (expand-file-name "lisp" user-emacs-directory))
(add-to-list 'load-path +lisp-path)
(add-to-list 'trusted-content +lisp-path)



(require 'elpaca-bootstrap)
(require 'autoloads "" 'noerror)
(require '+modules)

(require 'use-package)
(elpaca elpaca-use-package
  (elpaca-use-package-mode))
(setq use-package-always-ensure t)
;; (setq use-package-compute-statistics t)
;; (setq use-package-verbose t)

(+modules--load-modules '("plugins" "langs"))
(load "user" 'noerror)

;; custom
(setq custom-file (expand-file-name "custom.el" user-emacs-directory))
(add-hook 'elpaca-after-init-hook (lambda () (load custom-file 'noerror)))

;;; init.el ends here
