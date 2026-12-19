;;; ibuffer.el ---                                   -*- lexical-binding: t; -*-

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

(use-package ibuffer
  :ensure nil
  :bind (("C-x C-b" . ibuffer))
  :config
  (setq ibuffer-saved-filter-groups
	'(("home"
	   ("Emacs" (and (filename         . "config/emacs*")
			 (visiting-file)))
	   ("Prog"  (and (filename         . "/home/me/prog*")
			 (visiting-file)))
	   ("Org"   (or  (file-extension    . "org")
			 (derived-mode      . org-mode)
			 (derived-mode      . org-agenda-mode)))
	   ("Mail"  (or  (derived-mode      . rmail-mode)
			 (derived-mode      . message-mode)))
	   ("Gnus"  (or  (derived-mode      . gnus-mode)
			 (saved             . "gnus")))
	   ("Net"   (or  (mode              . eww-mode)
			 (derived-mode      . rcirc-mode)
			 (mode              . elpher-mode)))
	   ("Music"      (name              . "*MPC"))
	   ("Dired" (or  (derived-mode      . dired-mode)
			 (derived-mode      . image-mode)))
	   ("Proc"       (process))
	   ("Stars"      (starred-name)))))
  :hook ((ibuffer-mode . (lambda ()
			   (ibuffer-switch-to-saved-filter-groups "home")))))

(use-package ibuffer-sidebar
  :bind (("C-c b" . ibuffer-sidebar-toggle-sidebar)))

;;; ibuffer.el ends here
