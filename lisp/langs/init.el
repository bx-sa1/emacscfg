;;; init.el ---                                      -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author:  <baba@BabasLaptop>
;; Keywords:

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;;

;;; Code:
(use-package treesit
  :ensure nil
  :custom
  (treesit-auto-install-grammar 'always) ; EMACS-31
  (treesit-enabled-modes t))

(use-package eglot
  :ensure nil
  :commands (eglot-ensure eglot)
  :bind (:map eglot-mode-map
	      ("C-c r n" . #'eglot-rename)
	      ("C-c r a" . #'eglot-code-actions)
	      ("C-c r f" . #'eglot-format))
  :custom
  (eglot-autoshutdown t)
  (eglot-confirm-server-initiated-edits nil))

(use-package flymake
  :ensure nil
  :hook (prog-mode . flymake-mode)
  :bind (:map flymake-mode-map
              ("M-g C-N" . flymake-goto-next-error)
              ("M-g C-P" . flymake-goto-prev-error)
              ("M-g C-L" . flymake-show-buffer-diagnostics)))

(use-package eldoc
  :ensure nil
  :config
  (global-eldoc-mode))

;;; init.el ends here
