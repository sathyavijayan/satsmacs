;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                            ;;
;;                       ----==| C L O J U R E |==----                        ;;
;;                                                                            ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(use-package rainbow-delimiters)

(use-package smartparens-config
  :ensure smartparens
  :config
  (progn
    (setq sp-base-key-bindings 'paredit)
    (setq sp-autoskip-closing-pair 'always)
    (setq sp-hybrid-kill-entire-symbol nil)
    (sp-use-paredit-bindings)
    (show-smartparens-global-mode t)))

(use-package clojure-mode
  :ensure t
  :mode (("\\.clj\\'" . clojure-mode)
         ("\\.cljc\\'" . clojure-mode)
         ("\\.edn\\'" . clojure-mode))
  :init
  (add-hook 'clojure-mode-hook #'yas-minor-mode)
  (add-hook 'clojure-mode-hook #'subword-mode)
  (add-hook 'clojure-mode-hook #'smartparens-mode)
  (add-hook 'clojure-mode-hook #'rainbow-delimiters-mode)
  (add-hook 'clojure-mode-hook #'eldoc-mode)
  :config
  (setq clojure-indent-style 'always-indent)
  :bind
  (("<prior>" . 'paredit-backward)
   ("<next>" . 'paredit-forward)))

(defun satsmacs/cider-eval-last-sexp-in-repl ()
  (interactive)
  (save-excursion
    (save-window-excursion
      (setq current-prefix-arg '(4)) ; C-u
      (call-interactively 'cider-insert-last-sexp-in-repl))))

(defun satsmacs/cider-switch-to-cider-result ()
  (interactive)
  (satsmacs/show-window "*cider-result*"))

(defun satsmacs/cider-switch-to-cider-error ()
  (interactive)
  (satsmacs/show-window "*cider-error*"))

(use-package cider
  :ensure t
  :defer t
  :init
  (add-hook 'cider-mode-hook #'clj-refactor-mode)
  (key-chord-define-global "QP" 'cider-switch-to-repl-buffer)
  (key-chord-define-global "QE" 'switch-to-cider-error)
  (key-chord-define-global "QR" 'switch-to-cider-result)
  (key-chord-define-global "QT" 'cider-switch-to-last-clojure-buffer)
  (key-chord-define-global "QQ" 'cider-repl-clear-buffer)
  :diminish subword-mode
  :bind (:map cider-mode-map
              ("C-c r" . satsmacs/cider-switch-to-cider-result)
              ("C-c e" . satsmacs/cider-switch-to-cider-error)
              ("C-c j" . counsel-imenu)
              ("M-;"   . cider-eval-last-sexp-to-repl)
              ("M-:"   . satsmacs/cider-eval-last-sexp-in-repl))
  :config
  (setq nrepl-log-messages t
        cider-show-error-buffer nil
        cider-auto-jump-to-error 'never
        cider-repl-display-in-current-window nil
        cider-repl-pop-to-buffer-on-connect nil
        cider-repl-use-clojure-font-lock t
        cider-repl-use-content-types t
        cider-save-file-on-load t
        cider-prompt-for-symbol nil
        cider-font-lock-dynamically '(macro core function var)
        nrepl-hide-special-buffers t
        cider-repl-buffer-size-limit 100000
        cider-overlays-use-font-lock t
        cider-dynamic-indentation nil
        cider-format-code-options '(("indents" ((".*" (("inner" 0)))))))
  (cider-repl-toggle-pretty-printing))

(use-package cider-eval-sexp-fu
  :defer t)

(use-package clj-refactor
 :defer t
 :ensure t
 :diminish clj-refactor-mode
 :config (cljr-add-keybindings-with-prefix "C-c C-r"))

(use-package paredit
  :ensure t  ;; if you need it
  :commands (enable-paredit-mode)
  :init
  (progn
    (add-hook 'emacs-lisp-mode-hook       #'enable-paredit-mode)
    (add-hook 'common-lisp-mode-hook      #'enable-paredit-mode)
    (add-hook 'scheme-mode-hook           #'enable-paredit-mode)
    (add-hook 'lisp-mode-hook             #'enable-paredit-mode)
    (add-hook 'lisp-interaction-mode-hook #'enable-paredit-mode)
    (add-hook 'clojure-mode-hook          #'enable-paredit-mode)))

;; ------------------------------------------------------------
;; REPL history navigation with up and down
;; ------------------------------------------------------------

;; Add more natural <up> and <down> key bindings for nrepl mode
(defun my-nrepl-mode-keys ()
  "Modify keymaps used by repl."
  (local-set-key (kbd "<up>")   'nrepl-previous-input)
  (local-set-key (kbd "<down>") 'nrepl-next-input))

(add-hook 'nrepl-mode-hook 'my-nrepl-mode-keys)



;; Add more natural <up> and <down> key bindings for nrepl mode
(defun my-cider-mode-keys ()
  "Modify keymaps used by repl."
  (local-set-key (kbd "<up>")   'cider-repl-previous-input)
  (local-set-key (kbd "<down>") 'cider-repl-next-input))

(add-hook 'cider-repl-mode-hook 'my-cider-mode-keys)


(defface clojure-font-locking-ligatures-face
  '((t :inherit font-lock-keyword-face))
  ;;(t :weight normal :foreground "#ff79c6"))

  "Face for highlighting  ligatures.")

(defvar clojure-font-locking-ligatures-face 'clojure-font-locking-ligatures-face)

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("(\\(fn\\)[\[[:blank:]\n]"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "λ")
                               clojure-font-locking-ligatures-face))))))

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("\\(#\\)("
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "ƒ")
                               clojure-font-locking-ligatures-face))))))

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("\\(#\\){"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "∈")
                               clojure-font-locking-ligatures-face))))))

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("(\\(partial\\)[[:blank:]\n]"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "Ƥ")
                               clojure-font-locking-ligatures-face))))))

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("(\\(comp\\)[[:blank:]\n]"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "⨌")
                               clojure-font-locking-ligatures-face))))))

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("(\\(and\\)[[:blank:]\n]"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "∧")
                               clojure-font-locking-ligatures-face))))))

(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("(\\(or\\)[[:blank:]\n]"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "∨")
                               clojure-font-locking-ligatures-face))))))

;; (eval-after-load 'clojure-mode
;;   '(font-lock-add-keywords
;;     'clojure-mode `(("(\\(for\\)[[:blank:]\n]"
;;                      (1 (progn (compose-region (match-beginning 1)
;;                                                (match-end 1) "∀")
;;                                clojure-font-locking-ligatures-face))))))

;; u/log, mu/log, u/log*, mu/log*
(eval-after-load 'clojure-mode
  '(font-lock-add-keywords
    'clojure-mode `(("[([:blank:]]\\(m?u\\)/\\(log\\*\\|log\\|trace\\)[[:blank:]\n]"
                     (1 (progn (compose-region (match-beginning 1)
                                               (match-end 1) "μ")
                               clojure-font-locking-ligatures-face))))))


;; ------------------------------------------------------------
;; Cider send expression to REPL buffer
;; ------------------------------------------------------------
(require 'cider)

;;
;; This sends a sexp to the REPL buffer
;; credits: http://timothypratley.blogspot.co.uk/2015/07/seven-specialty-emacs-settings-with-big.html
;;
(defun cider-eval-expression-at-point-in-repl ()
  (interactive)
  (let ((form (cider-defun-at-point)))
    ;; Strip excess whitespace
    (while (string-match "\\`\s+\\|\n+\\'" form)
      (setq form (replace-match "" t t form)))
    (set-buffer (cider-current-repl-buffer))
    (goto-char (point-max))
    (insert form)
    (cider-repl-return)))


;; TODO: fix
;(define-key cider-mode-map
;  (kbd "C-M-;") 'cider-eval-expression-at-point-in-repl)


(defun cider-eval-last-expression-in-repl ()
  (interactive)
  (let ((form (cider-last-sexp)))
    ;; Strip excess whitespace
    (while (string-match "\\`\s+\\|\n+\\'" form)
      (setq form (replace-match "" t t form)))
    (set-buffer (cider-current-repl-buffer))
    (goto-char (point-max))
    (insert form)
    (cider-repl-return)))

;; TODO: fix
;(define-key cider-mode-map
;  (kbd "C-;") 'cider-eval-last-expression-in-repl)

;; ------------------------------------------------------------
;; Cider eval in PopUp fix
;; ------------------------------------------------------------

;;
;; Hack for cider-popup eval inspired by
;; from: https://github.com/clojure-emacs/cider/issues/2580#issuecomment-606708789
;;
(defun cider-popup-eval-handler (&optional buffer bounds source-buffer)
  "Make a handler for printing evaluation results in popup BUFFER,
BOUNDS representing the buffer bounds of the evaled input,
and SOURCE-BUFFER the original buffer

This is used by pretty-printing commands."
  ;; NOTE: cider-eval-register behavior is not implemented here for performance reasons.
  ;; See https://github.com/clojure-emacs/cider/pull/3162
  (let ((chosen-buffer (or buffer (current-buffer))))
    (nrepl-make-response-handler
     chosen-buffer
     ;; value handler:
     (lambda (buffer value)
       (cider-emit-into-popup-buffer buffer (ansi-color-apply value) nil t))
     ;; stdout handler:
     (lambda (buffer out)
       (cider-emit-into-popup-buffer buffer (ansi-color-apply out) nil t))
     ;; stderr handler:
     (lambda (buffer err)
       (cider-emit-into-popup-buffer buffer (ansi-color-apply err) nil t)
       (when (and source-buffer
                  (listp bounds)) ;; if it's a list, it represents bounds, otherwise it's a string (code) and we can't display the overlay
         (with-current-buffer source-buffer
           (let* ((phase (cider--error-phase-of-last-exception buffer))
                  (end (or (car-safe (cdr-safe bounds)) bounds))
                  (end (when end
                         (copy-marker end))))
             (cider--maybe-display-error-as-overlay phase err end)))))
     ;; done handler:
     nil
     ;; eval-error handler:
     (lambda ()
       (when (and (buffer-live-p chosen-buffer)
                  (member (buffer-name chosen-buffer)
                          cider-ancillary-buffers))
         (with-selected-window (get-buffer-window chosen-buffer)
           (cider-popup-buffer-quit-function t)))
       ;; also call the default nrepl-err-handler, so that our custom behavior doesn't void the base behavior:
       (when nrepl-err-handler
         (funcall nrepl-err-handler)))
     ;; content type handler:
     nil
     ;; truncated handler:
     (lambda (buffer warning)
       (cider-emit-into-popup-buffer buffer warning 'font-lock-warning-face t)))))

;; ------------------------------------------------------------
;; Clojure formatting
;; ------------------------------------------------------------

;;
;; Clean Clojure code
;;
(defun clean-clojure-indent ()
  (interactive)
  (untabify (point-min) (point-max))
  (indent-region (point-min) (point-max) nil)
  (save-buffer))

(defun clean-clojure ()
  (interactive)
  (save-restriction
    (clean-clojure-indent)
    (let* ((pos     (point))
           (content (replace-regexp-in-string
                     ")\\s-*\n+\\((def[^ ]*\\|(comment\\|(facts?\\|(repl-test\\|;\\)"
                     ")\n\n\n\n\\1"
                     (buffer-string))))
      (erase-buffer)
      (insert content)
      (goto-char pos))))

(define-key clojure-mode-map
  (kbd "C-c C-l") 'clean-clojure)

(define-key cider-mode-map
  (kbd "C-c C-l") 'clean-clojure)

;;
;; cljfmt on save
;;
;;
;; I don't like clojure-mode indentation idea.  to format correctly the
;; code it requires a running repl so that it can inspect the
;; formatting rules for macro and style/indent hints.
;;
;; Instead I prefer a much simple, but general formatting whereas an
;; indented form is always 2 spaces over indipendently of the form
;; name.
;;
(defun cljfmt ()
  (when (and satsmacs/cljfmt-reformat-on-save
         (or (eq major-mode 'clojure-mode)
             (eq major-mode 'clojurescript-mode)))
    (shell-command-to-string (format "cljfmt fix %s --indents ~/.lein/cljfmt-indents.clj --no-remove-surrounding-whitespace --no-remove-consecutive-blank-lines" buffer-file-name))
    (revert-buffer :ignore-auto :noconfirm)))

(add-hook 'after-save-hook #'cljfmt)

(defun cljfmt-toggle-reformat ()
  (interactive)
  ;; toggle the value
  (setq satsmacs/cljfmt-reformat-on-save
        (not satsmacs/cljfmt-reformat-on-save))
  (message "cljfmt is now %s." (if satsmacs/cljfmt-reformat-on-save "enabled" "disabled")))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                            ;;
;;                   ----==| I N F - C L O J U R E |==----                    ;;
;;                                                                            ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package inf-clojure)
