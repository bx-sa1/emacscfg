;; -*- lexical-binding: t; -*-









(use-package haskell-mode
  :init
  (bx-sa1/enable-treesit-mode haskell))

(use-package haskell-ts-mode
  :config
  (add-to-list 'eglot-server-programs
               '(haskell-ts-mode . ("haskell-language-server-wrapper" "--lsp" "--debug")))
  (plist-put eglot-workspace-configuration
                           :haskell
                           '(:formattingProvider "fourmolu"
						 :plugin (:stan (:global-on :json-false))))
  :hook
  (haskell-ts-mode . eglot-ensure)
  :custom
  (haskell-ts-font-lock-level 4)
  (haskell-ts-use-indent t)
  (haskell-ts-ghci "ghci")
  (haskell-ts-use-indent t))



(use-package csharp-mode
  :ensure nil
  :hook (csharp-ts-mode . eglot-ensure)
  :init
  (bx-sa1/enable-treesit-mode csharp))

(use-package sclang
  :ensure (sclang
	     :host github
	     :repo "supercollider/scel"
	     :files (:default "el/*.el")))

(use-package csound-mode
  :ensure (csound-mode
	   :host github
	   :repo "hlolli/csound-mode")
  :mode (("\\.csd\\'" . csound-mode)
	 ("\\.orc\\'" . csound-mode)
	 ("\\.sco\\'" . csound-mode)
	 ("\\.udo\\'" . csound-mode)))

(use-package extempore-mode
  :mode "\\.xtm\\'"
  :init
  (setq extempore-path "/path/to/extempore/"))

(use-package faust-mode
  :ensure t
  :mode "\\.dsp\\'"
  :config
  (add-to-list 'eglot-server-programs `(faust-mode . ("faustlsp"))))

(use-package faustine
  :after faust-mode
  :ensure t)


(use-package slime
  :disabled
  :init
  (setq inferior-lisp-program "sbcl"))

(use-package lua-mode)

(use-package sfz-mode)
