;;; +modules.el ---                                   -*- lexical-binding: t; -*-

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



;;; Code:

(defun +modules--load-module (dir)
  "Load all .el files in dir, and init.el if it exists."
  (if (file-directory-p dir)
      (progn
	(add-to-list 'trusted-content dir)
	(let ((init-file (expand-file-name "init.el" dir))
	      (other-files (directory-files dir t "\\`[^.]\\w*\\.el\\'" t)))
	  (when (file-exists-p init-file)
	    (load init-file))
	  (dolist (file other-files)
	    (unless (file-equal-p init-file file)
	      (load file)))))
    (message "%s is not a module directory." dir)))

(defun +modules--load-modules (modules)
  "Load all modules in modules"
  (dolist (module modules)
    (+modules--load-module (expand-file-name module +lisp-path))))

(provide '+modules)
;;; +modules.el ends here
