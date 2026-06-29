;; Sats's emacs config !
;; learning and inspiration from https://github.com/BrunoBonacci/lambdamacs

;;
;; Initialize package sources
(require 'package)
(setq package-user-dir (expand-file-name "packages" user-emacs-directory))
(unless (file-exists-p package-user-dir)
    (make-directory package-user-dir))

;; Always load newest byte code
(setq load-prefer-newer t)

(setq package-archives
      '(("melpa-stable" . "https://stable.melpa.org/packages/")
        ("melpa" . "https://melpa.org/packages/")
        ("org"   . "https://orgmode.org/elpa/")
        ("gnu" . "http://elpa.gnu.org/packages/")
        ("elpa"  . "https://elpa.gnu.org/packages/")))

(package-initialize)
(unless package-archive-contents
 (package-refresh-contents))


;;
;;  Initialize use-package on non-Linux platforms
;;
(unless (package-installed-p 'use-package)
  (package-install 'use-package))

;; add use pacakge and set gloabl `:ensure t`
(require 'use-package)
(setq use-package-always-ensure t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                            ;;
;;                   ----==| S T R A I G H T . E L |==----                    ;;
;;                                                                            ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defvar bootstrap-version)
(let ((bootstrap-file
       (expand-file-name "straight/repos/straight.el/bootstrap.el" user-emacs-directory))
      (bootstrap-version 5))
  (unless (file-exists-p bootstrap-file)
    (with-current-buffer
        (url-retrieve-synchronously
         "https://raw.githubusercontent.com/raxod502/straight.el/develop/install.el"
         'silent 'inhibit-cookies)
      (goto-char (point-max))
      (eval-print-last-sexp)))
  (load bootstrap-file nil 'nomessage))


;; Sats: initial folder structure is the same as lambdamacs, as it
;; seems to make sense. Will change as I improve this setup.
;; src/
;; modules/
;; config/

(setq satsmacs-src-dir         (expand-file-name "src" user-emacs-directory))
(setq satsmacs-config-dir      (expand-file-name "config" user-emacs-directory))
(setq satsmacs-modules-dir     (expand-file-name "modules" user-emacs-directory))

(add-to-list 'load-path satsmacs-src-dir)
(add-to-list 'load-path satsmacs-config-dir)
(add-to-list 'load-path satsmacs-modules-dir)

(setq custom-file (expand-file-name "emacs-custom.el" satsmacs-config-dir))

(defun load-if (file)
  "load a configuration file if it exists within the conf dir"
  (if (file-exists-p (expand-file-name file satsmacs-config-dir))
      (load-file (expand-file-name file satsmacs-config-dir))))


(setq native-comp-deferred-compilation-deny-list '(".*jupyter.*" ".*zmq.*"))
(setq  native-comp-jit-compilation-deny-list '(".*jupyter.*" ".*zmq.*"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                            ;;
;;           ----==| L O A D   C O N F I G U R A T I O N S |==----            ;;
;;                                                                            ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(load    "default-config.el")    ;; Load user preferences
(load-if "custom-config.el")     ;; load custom configuration if present
(load    "utils.el")             ;; utils
(load    "general.el"  )         ;; general settings
(load    "theme.el")             ;; visual aspects
(load    "editor.el")            ;; editor settings
(load    "dev-tools.el")         ;; generic dev tools that apply to
                                 ;; all languages/platforms.
(load    "clojure.el")           ;; Clojure ! Yeah !
(load    "web.el")               ;; web settings
(load    "erl.el")               ;; erlang settings !
(load    "clockify.el")          ;; custom time reporting !
(load    "nano-org-wip.el")      ;; some beautification of org mode
(load    "py.el")                ;; Nagin !
(load    "llm.el")               ;; llm tools !
(load    "rust.el")               ;; llm tools !
;; (load  "dev.el")            ;; common dev tools
;; (load  "dev-clojure.el")    ;; clojure settings
;; (load  "dev-java.el")       ;; settings for java development
;; (load  "productivity.el")   ;; org-mode and productivity tools
;; (loadx "emacs-custom.el")   ;; load emacs customizations
;; (loadx "post-init.el")      ;; load custom post configuration if present
(load "lsp.el")
(put 'upcase-region 'disabled nil)
(put 'downcase-region 'disabled nil)
(put 'magit-edit-line-commit 'disabled nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                            ;;
;;                           ----==| W S L |==----                            ;;
;;                                                                            ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
(defun running-in-wsl-p ()
  "Return t if Emacs is running inside WSL/WSL2"
  (and (eq system-type 'gnu/linux)
       (with-temp-buffer
         (insert-file-contents-literally "/proc/version")
         (goto-char (point-min))
         (when (re-search-forward "microsoft" nil t)
           t))))

(when (running-in-wsl-p) (load "wsl.el"))
