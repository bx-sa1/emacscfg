;; -*- lexical-binding: t; -*-
;; Temporarily increase GC threshold during startup
(setq gc-cons-threshold most-positive-fixnum)

;; Restore to normal value after startup (e.g. 50MB)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 50 1024 1024))))

(setq package-enable-at-startup nil)
(scroll-bar-mode -1)
(tool-bar-mode -1)

;; tweak native compilation settings
(setq native-comp-speed 2)
(setq inhibit-startup-screen t)
