;;; org-style.el --- Satsmacs Org presentation v0.2 -*- lexical-binding: t; -*-

(require 'face-remap)
(require 'org)
(require 'org-indent)
(use-package org-modern :ensure t :demand t)
(use-package org-appear :ensure t :demand t)
(use-package svg-tag-mode :ensure t :demand t)

(straight-use-package
 '(phscroll :type git :host github :repo "misohena/phscroll"))
(require 'org-phscroll)
;; Manage table scrolling with the styling toggle, not a second Org hook.
(remove-hook 'org-mode-hook #'org-phscroll-mode)

(defconst satsmacs-org--body-height 150
  "Org body height in tenths of a point.")

(defvar-local satsmacs-org--remaps nil)
(defvar-local satsmacs-org--saved nil)
(defvar-local satsmacs-org--images nil)
(defvar-local satsmacs-org--folds nil)
(defvar-local satsmacs-org--started-indent nil)

(defconst satsmacs-org--settings
  `((org-modern-star . replace)
    (org-modern-replace-stars
     . ,(mapcar (lambda (s) (propertize s 'face 'font-lock-keyword-face))
                '("◉" "○" "●" "○")))
    (org-modern-cycle-stars . t)
    (org-modern-todo)
    (org-modern-progress)
    (org-modern-timestamp)
    (org-modern-table)
    (org-modern-tag)
    (org-modern-priority)
    (org-modern-keyword)
    (org-modern-block-fringe)
    (org-indent-mode-turns-off-org-adapt-indentation)
    (word-wrap . t)
    (truncate-partial-width-windows)
    (truncate-lines)
    (org-hide-emphasis-markers . t)
    (org-appear-elements)))

(defun satsmacs-org--progress (cookie)
  "Render COOKIE as a small bar with its original numeric value."
  (let* ((label (substring cookie 1 -1))
         (parts (split-string label "/"))
         (total (if (cdr parts) (string-to-number (cadr parts)) 100))
         (ratio (if (zerop total) 0.0
                  (min 1.0 (/ (float (string-to-number label)) total))))
         (unit (window-font-width))
         (height (window-font-height))
         (width (* 4 unit))
         (bar (max 2 (round (* height 0.18))))
         (top (/ (- height bar) 2))
         (svg (svg-create (* unit (+ 5 (length label))) height))
         (ink (face-foreground (if (= ratio 1) 'success 'font-lock-keyword-face)
                               nil 'default)))
    (svg-rectangle svg 0 top width bar :rx (/ bar 2) :fill ink :opacity 0.18)
    (when (> ratio 0)
      (svg-rectangle svg 0 top (* ratio width) bar :rx (/ bar 2) :fill ink))
    (svg-text svg label :x (+ width unit) :y (* 0.72 height)
              :font-family (face-attribute 'default :family)
              :font-size (* 0.60 height) :fill (face-foreground 'shadow nil 'default))
    (svg-image svg :ascent 'center)))

(defun satsmacs-org--image (text)
  "Render TEXT using the current frame's font and theme."
  (if (eq (aref text 0) ?\[)
      (satsmacs-org--progress text)
    (svg-tag-make text :face (cond ((member text org-done-keywords) 'org-done)
                                   ((equal text "WAITING") 'font-lock-keyword-face)
                                   (t 'org-todo))
                  :font-family (face-attribute 'default :family)
                  :font-size (round (* 0.085 satsmacs-org--body-height))
                  :height 0.82 :radius 4 :padding 1)))

;; Use svg-tag's renderer without its global Org advice.  Only decorate
;; tokens already recognized by Org, leaving literal examples alone.
(defun satsmacs-org--decorate (limit)
  "Apply SVG display properties up to LIMIT during fontification."
  (when (and (display-graphic-p) (image-type-available-p 'svg))
    (while (re-search-forward
            "^\\*+ +\\([[:alpha:]]+\\)\\_>\\|\\(\\[[0-9]+\\(?:%\\|/[0-9]+\\)\\]\\)" limit t)
      (let* ((group (if (match-beginning 1) 1 2))
             (beg (match-beginning group))
             (end (match-end group))
             (text (match-string-no-properties group))
             (faces (ensure-list (get-text-property beg 'face))))
        (when (and (not (get-text-property beg 'display))
                   (if (= group 1)
                       (and (member text org-todo-keywords-1)
                            (or (memq 'org-todo faces) (memq 'org-done faces)))
                     (and (not (org-at-table-p))
                          (or (memq 'org-checkbox-statistics-todo faces)
                              (memq 'org-checkbox-statistics-done faces)))))
          (when-let* ((image (or (gethash text satsmacs-org--images)
                                 (puthash text (ignore-errors (satsmacs-org--image text))
                                          satsmacs-org--images))))
            (put-text-property beg end 'display image))))))
  nil)

(defun satsmacs-org--wrap ()
  "Word-wrap prose outside code.  Phscroll handles tables independently."
  (setq truncate-lines
        (and (memq (org-element-type (org-element-at-point))
                   '(src-block example-block fixed-width))
             t)))

(defun satsmacs-org--spacing (limit)
  "Give top-level headings and document titles breathing room up to LIMIT."
  (let ((case-fold-search t))
    (while (re-search-forward "^\\(\\* +\\|#\\+title: *\\).*\\(\n\\)" limit t)
      (let ((end (match-beginning 2)))
        (cond
         ((memq 'org-level-1 (ensure-list (get-text-property (match-end 1) 'face)))
          ;; Raise the ascent of the existing space after the bullet.  This
          ;; keeps the gap above the heading even when its subtree is folded.
          (let ((space (1+ (match-beginning 1))))
            (put-text-property space (1+ space) 'display
                               '(space :width 1 :height 1.25 :ascent 95))))
         ((eq (get-text-property (match-end 1) 'face) 'org-document-title)
          (put-text-property end (1+ end) 'line-spacing 0.35))))))
  nil)

(defun satsmacs-org--tables (limit)
  "Mute table rules up to LIMIT without changing cell widths or row heights."
  (while (re-search-forward "^[ \t]*\\(|\\).*" limit t)
    (let ((start (match-beginning 1))
          (end (match-end 0)))
      (when (memq 'org-table (ensure-list (get-text-property start 'face)))
        (if (eq (char-after (1+ start)) ?-)
            (add-face-text-property start end 'shadow)
          ;; Tint the first row only when a rule identifies it as a header.
          (when (and (save-excursion
                       (forward-line 1)
                       (looking-at-p org-table-hline-regexp))
                     (save-excursion
                       (or (/= (forward-line -1) 0)
                           (not (looking-at-p org-table-line-regexp)))))
            (add-face-text-property start end 'highlight t))
          (save-excursion
            (goto-char start)
            (while (search-forward "|" end t)
              (add-face-text-property (1- (point)) (point) 'shadow)))))))
  nil)

(defconst satsmacs-org--keywords
  '((satsmacs-org--spacing) (satsmacs-org--tables) (satsmacs-org--decorate)))

(define-minor-mode satsmacs-org-style-mode
  "Toggle Satsmacs presentation in this Org buffer."
  :lighter nil
  (cond
   ((and satsmacs-org-style-mode (not satsmacs-org--saved))
    (dolist (setting (append satsmacs-org--settings
                             `((font-lock-extra-managed-props
                                line-spacing ,@font-lock-extra-managed-props)
                               (org-adapt-indentation . ,org-adapt-indentation)
                               (org-hide-leading-stars . ,org-hide-leading-stars)
                               (indent-tabs-mode . ,indent-tabs-mode))))
      (let ((var (car setting)))
        (push (list var (local-variable-p var) (symbol-value var)) satsmacs-org--saved)
        (set (make-local-variable var) (cdr setting))))
    (dolist (alias '(outline block drawer))
      (let ((spec (org-fold-core-get-folding-spec-from-alias alias)))
        (push (cons spec (org-fold-core-get-folding-spec-property spec :ellipsis))
              satsmacs-org--folds)
        (org-fold-core-set-folding-spec-property spec :ellipsis "…")))
    (setq satsmacs-org--started-indent (not org-indent-mode))
    (when satsmacs-org--started-indent (org-indent-mode 1))
    (dolist (spec `((default :height ,satsmacs-org--body-height)
                    (fixed-pitch :height ,satsmacs-org--body-height)
                    (org-document-title (:height 1.15 :weight bold) default)
                    (org-level-1 (:height 1.15 :weight bold) default)
                    (org-level-2 (:height 1.06 :weight semi-bold) default)
                    (org-level-3 (:height 1.0 :weight semi-bold) default)
                    (org-level-4 default)
                    (org-level-5 default)
                    (org-level-6 default)
                    (org-level-7 default)
                    (org-level-8 default)
                    (org-document-info shadow)
                    (org-document-info-keyword shadow)
                    (org-drawer shadow)
                    (org-special-keyword shadow)
                    (org-property-value shadow)
                    (org-date shadow)
                    (org-tag shadow)
                    (org-meta-line shadow)))
      (push (apply #'face-remap-add-relative spec) satsmacs-org--remaps))
    (setq satsmacs-org--images (make-hash-table :test 'equal))
    (org-modern-mode 1)
    (org-appear-mode 1)
    (add-hook 'post-command-hook #'satsmacs-org--wrap nil t)
    (satsmacs-org--wrap)
    ;; Let phscroll recognize native org-table faces before tinting rules.
    (org-phscroll-mode 1)
    (font-lock-add-keywords nil satsmacs-org--keywords 'append)
    (font-lock-flush))
   ((and (not satsmacs-org-style-mode) satsmacs-org--saved)
    (remove-hook 'post-command-hook #'satsmacs-org--wrap t)
    (font-lock-remove-keywords nil satsmacs-org--keywords)
    (org-phscroll-mode -1)
    (org-appear-mode -1)
    (org-modern-mode -1)
    (when satsmacs-org--started-indent (org-indent-mode -1))
    (dolist (fold satsmacs-org--folds)
      (org-fold-core-set-folding-spec-property (car fold) :ellipsis (cdr fold)))
    (setq satsmacs-org--folds nil)
    (mapc #'face-remap-remove-relative satsmacs-org--remaps)
    (pcase-dolist (`(,var ,local ,value) satsmacs-org--saved)
      (if local (set var value) (kill-local-variable var)))
    (setq satsmacs-org--remaps nil satsmacs-org--saved nil satsmacs-org--images nil)
    (font-lock-flush))))

(defun satsmacs-org--refresh (&rest _)
  "Regenerate SVGs in styled buffers after a theme change."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (when satsmacs-org--images
        (clrhash satsmacs-org--images)
        (save-restriction
          (widen)
          (font-lock-flush))))))

(add-hook 'enable-theme-functions #'satsmacs-org--refresh)
(add-hook 'disable-theme-functions #'satsmacs-org--refresh)
(add-hook 'org-mode-hook #'satsmacs-org-style-mode)

(provide 'org-style)
;;; org-style.el ends here
