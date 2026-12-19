;;; editing.el ---                                   -*- lexical-binding: t; -*-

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

(use-package writeroom-mode
  :init
  (setq writeroom-global-effects nil)
  (setq writeroom-maximize-window nil)
  (defcustom +zen-mixed-pitch-modes '(adoc-mode rst-mode markdown-mode org-mode)
    "What major-modes to enable `mixed-pitch-mode' in with `writeroom-mode'."
    :type '(repeat symbol)
    :group '+zen)

  (defcustom +zen-text-scale 1.0
    "The text-scaling level for `writeroom-mode'."
    :type 'float
    :group '+zen)

  (defcustom +zen-window-divider-size 4
    "Pixel size of window dividers when `writeroom-mode' is active."
    :type 'integer
    :group '+zen)
  ;; Adjust margins when text size is changed
  (add-hook 'after-setting-font-hook #'visual-fill-column-adjust)
  (add-hook 'text-scale-mode-hook #'visual-fill-column-adjust)
  :bind (("C-c z z" . writeroom-mode)))

(use-package mixed-pitch
  :init
  (add-hook 'writeroom-local-effects
    (defun +zen-enable-mixed-pitch-mode-h (arg)
      "Enable `mixed-pitch-mode' when in `+zen-mixed-pitch-modes'."
      (if (apply #'derived-mode-p +zen-mixed-pitch-modes)
          (mixed-pitch-mode arg))))
  :bind (("C-c z m" . mixed-pitch-mode)))

(use-package focus
  :init
  (add-hook 'writeroom-local-effects #'focus-mode t)
  :bind (("C-c z f" . focus-mode)))

(use-package avy
  :bind ("M-g c" . avy-goto-char))

(use-package multiple-cursors
  :bind (("C->" .  'mc/mark-next-like-this)
	 ("C-<" . 'mc/mark-previous-like-this)
	 ("C-c C-<" . 'mc/mark-all-like-this)
	 ("C-S-c C-S-c" . 'mc/edit-lines)))

(use-package undo-tree
  :config
  (setq undo-tree-history-directory-alist `(("." . ,(expand-file-name "undo" user-emacs-directory))))
  (global-undo-tree-mode))

;;; editing.el ends here
