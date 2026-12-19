;;; plugins ---                                      -*- lexical-binding: t; -*-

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
;;; CODE:



;; Issue: elpaca #421
(use-package compat :ensure (:wait t))

;; theme
(defvar +use-tinty t)

(defun +get-tinty-theme ()
  "Get the current tinty theme from system"
  (when +use-tinty
    (string-trim
     (with-temp-buffer
       (let ((err (call-process "bash" nil t nil "-c" "tinty current &> /dev/null && tinty current")))
	 (when (/= err 0) (insert default-theme)))
       (buffer-string)))))

(defun +set-tinty-theme ()
  "Load the current tinty theme as a base16 theme"
  (when +use-tinty
    (load-theme (intern (+get-tinty-theme)) t)))

(use-package base16-theme
  :ensure nil
  :demand t
  :load-path "~/.local/share/tinted-theming/tinty/repos/emacs"
  :init
  (add-to-list 'custom-theme-load-path "~/.local/share/tinted-theming/tinty/repos/emacs/build/")
  (setq base16-theme-256-color-source 'colors)
  (setq base16-theme-highlight-mode-line 'contrast)
  (+set-tinty-theme)
  (add-function :after after-focus-change-function (lambda ()
					       (when (not (string= (symbol-name (car custom-enabled-themes)) (+get-tinty-theme)))
						 (+set-tinty-theme)))))

;;; init.el ends here
