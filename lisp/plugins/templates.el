;;; templates.el ---                                 -*- lexical-binding: t; -*-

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

;; ;; The official collection of snippets for yasnippet.
;; (use-package yasnippet-snippets)
;; (use-package yasnippet
;;   :after yasnippet-snippets
;;   :config
;;   (setq yas-also-auto-indent-first-line t)  ; Indent first line of snippet
;;   (setq yas-also-indent-empty-lines t)
;;   (setq yas-snippet-revival nil)  ; Setting this to t causes issues with undo
;;   (setq yas-wrap-around-region nil) ; Do not wrap region when expanding snippets
;;   (setq yas-indent-line 'fixed) ; Do not auto-indent snippet content
;;   ;; (setq yas-triggers-in-field nil)  ; Disable nested snippet expansion
;;   ;; (setq yas-prompt-functions '(yas-no-prompt))  ; No prompt for snippet choices
;;   (yas-global-mode))

; Configure Tempel
(use-package tempel
  :bind (("M-+" . tempel-complete) ;; Alternative tempel-expand
         ("M-*" . tempel-insert))
  :custom
  (tempel-path (expand-file-name "templates" user-emacs-directory))
  :init

  ;; Setup completion at point
  (defun tempel-setup-capf ()
    ;; Add the Tempel Capf to `completion-at-point-functions'.  `tempel-expand'
    ;; only triggers on exact matches. We add `tempel-expand' *before* the main
    ;; programming mode Capf, such that it will be tried first.
    (setq-local completion-at-point-functions
                (cons #'tempel-expand completion-at-point-functions))

    ;; Alternatively use `tempel-complete' if you want to see all matches.  Use
    ;; a trigger prefix character in order to prevent Tempel from triggering
    ;; unexpectly.
    ;; (setq-local corfu-auto-trigger "/"
    ;;             completion-at-point-functions
    ;;             (cons (cape-capf-trigger #'tempel-complete ?/)
    ;;                   completion-at-point-functions))
  )

  (add-hook 'conf-mode-hook 'tempel-setup-capf)
  (add-hook 'prog-mode-hook 'tempel-setup-capf)
  (add-hook 'text-mode-hook 'tempel-setup-capf)

  ;; Optionally make the Tempel templates available to Abbrev,
  ;; either locally or globally. `expand-abbrev' is bound to C-x '.
  ;; (add-hook 'prog-mode-hook #'tempel-abbrev-mode)
  ;; (global-tempel-abbrev-mode)
)

;; Optional: Add tempel-collection if you want ready-made templates.
(use-package tempel-collection)

(use-package eglot-tempel
  :preface (eglot-tempel-mode)
  :init
  (eglot-tempel-mode t))

(use-package autoinsert
  :commands (+define-file-template define-auto-insert)
  :preface
  (defmacro +define-file-template (mode-or-regexp template-file-name)
    "Use a file template for a particular major-mode or file name pattern.

MODE-OR-REGEXP is a regular expression or a mode name as a symbol.

TEMPLATE-FILE-NAME is the path to a skeleton template, relative to
`auto-insert-directory'."
    (let ((template-file (file-name-concat auto-insert-directory template-file-name)))
      `(define-auto-insert ,mode-or-regexp (lambda ()
                                             (skeleton-insert
                                              (with-temp-buffer
						(insert-file-contents ,template-file)
						(read (buffer-string))))))))
  :ensure nil
  :init
  (setq auto-insert-directory (expand-file-name "file-templates/" user-emacs-directory))
  ;; (setq auto-insert-alist nil)
  ;; (setq auto-insert-query nil)
  :config
  (auto-insert-mode +1))

;;; templates.el ends here
