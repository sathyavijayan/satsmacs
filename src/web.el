(use-package web-mode
  :ensure flycheck
  :mode (("\\.phtml\\'" . web-mode)
         ("\\.tpl\\.php\\'" . web-mode)
         ("\\.[agj]sp\\'" . web-mode)
         ("\\.as[cp]x\\'" . web-mode)
         ("\\.erb\\'" . web-mode)
         ("\\.mustache\\'" . web-mode)
         ("\\.djhtml\\'" . web-mode)
         ("\\.html?\\'" . web-mode)
         ("\\.js\\'" . web-mode)
         ("\\.jsx?$" . web-mode)
         ("\\.ts?$" . web-mode)
         ("\\.tsx?$" . web-mode))
  :config
  (setq web-mode-content-types-alist '(("jsx" . "\\.js[x]?\\'"))
        web-mode-markup-indent-offset 2
        web-mode-css-indent-offset 2
        web-mode-style-padding 1
        web-mode-script-padding 1
        web-mode-block-padding 0
        web-mode-comment-style 2
        web-mode-indent-style 2
        web-mode-attr-indent-offset 2
        web-mode-attr-value-indent-offset 2
        web-mode-code-indent-offset 2
        web-mode-indentless-elements 2
        web-mode-indentation-params '(("lineup-calls" . nil)
                                      ("lineup-args" . nil)))

  :init
  (progn
    (flycheck-add-mode 'javascript-eslint 'web-mode)))

(use-package prettier-js
  :ensure t
  :config
  (add-hook 'web-mode-hook
            #'(lambda ()
                (enable-minor-mode
                 '("\\.jsx?\\'" . prettier-js-mode)
                 )))
  (add-hook 'rjsx-mode-hook 'prettier-js-mode))

;; Define astro-mode as derived from web-mode
(define-derived-mode astro-mode web-mode "astro")

;; Associate .astro files with astro-mode
(setq auto-mode-alist
      (append '((".*\\.astro\\'" . astro-mode))
              auto-mode-alist))

;; LSP-MODE configuration for Astro
(use-package lsp-mode
  :ensure t
  :config
  (add-to-list 'lsp-language-id-configuration
               '(astro-mode . "astro"))

  ;; Define custom settings for the Astro language server
  (lsp-register-custom-settings
   '(("astro.typescript.tsdk" . "./node_modules/typescript/lib")))

  ;; Register the Astro language server client
  (lsp-register-client
   (make-lsp-client :new-connection (lsp-stdio-connection '("astro-ls" "--stdio"))
                    :initialization-options
                    '(:typescript (:tsdk "./node_modules/typescript/lib"))
                    :activation-fn (lsp-activate-on "astro")
                    :server-id 'astro-ls))
  :hook
  (astro-mode . lsp-deferred))
