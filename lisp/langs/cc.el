;;; cc.el ---                                         -*- lexical-binding: t; -*-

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

(use-package c-mode
  :ensure nil
  :hook ((c-mode c-ts-mode) . eglot-ensure))

(use-package c++-mode
  :ensure nil
  :hook ((c++-mode c++-ts-mode) . eglot-ensure))

(use-package cmake-mode
  :ensure (:host github :repo "emacsmirror/cmake-mode")
  :hook ((cmake-mode cmake-ts-mode) . elgot-ensure)
  :init
  (add-to-list 'eglot-server-programs `((cmake-ts-mode) . ("neocmakelsp" "stdio"))))

(use-package meson-mode)


;;; cc.el ends here
