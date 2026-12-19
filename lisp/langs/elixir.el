;;; elixir.el ---                                    -*- lexical-binding: t; -*-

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

(use-package elixir-ts-mode
  :ensure nil
  :hook (elixir-ts-mode . eglot-ensure)
  :config
  (add-to-list 'eglot-server-programs `((elixir-ts-mode) . ("elixir-ls")))
  (add-to-list 'project-vc-extra-root-markers "mix.exs"))

;;; elixir.el ends here
