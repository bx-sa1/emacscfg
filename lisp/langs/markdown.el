;;; markdown.el ---                                  -*- lexical-binding: t; -*-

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

(use-package markdown-mode
  :mode "\\.md\\'")

;; (use-package obsidian
;;   :config
;;   (global-obsidian-mode t)
;;   (obsidian-backlinks-mode t)

;;   ;; These bindings are only suggestions; it's okay to use other bindings
;;   :bind (:map obsidian-mode-map
;;               ;; Create note
;;               ("C-c C-n" . obsidian-capture)
;;               ;; If you prefer you can use `obsidian-insert-wikilink'
;;               ("C-c C-l" . obsidian-insert-link)
;;               ;; Open file pointed to by link at point
;;               ("C-c C-o" . obsidian-follow-link-at-point)
;;               ;; Open a different note from vault
;;               ("C-c C-p" . obsidian-jump)
;;               ;; Follow a backlink for the current file
;;               ("C-c C-b" . obsidian-backlink-jump)))

;;; markdown.el ends here
