;;; haskell.el ---                                   -*- lexical-binding: t; -*-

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

(use-package haskell-ts-mode
  :ensure (haskell-ts-mode
	   :host github :repo "dschrempf/haskell-ts-mode")
  :mode "\\.hs\\'"
  :hook (haskell-ts-mode . eglot-ensure)
  :custom
  ;; Optional; both differ from the default.
  (haskell-ts-font-lock-level 3)
  (haskell-ts-prettify-symbols t))

(use-package consult-hoogle
  :ensure (consult-hoogle
	   :host codeberg :repo "rahguzar/consult-hoogle"))

;;; haskell.el ends here
