(defun copy-to-windows-clipboard-ps (text)
  "Copy TEXT to the Windows clipboard via clip.exe."
  (let ((process-connection-type nil))
    (let ((proc (start-process "clip" "*Messages*" "clip.exe")))
      (process-send-string proc text)
      (process-send-eof proc))))

(defun paste-from-windows-clipboard-ps ()
  "Paste text from the Windows clipboard via powershell.exe."
  (string-trim
   (shell-command-to-string "powershell.exe -Command Get-Clipboard")))

(defun copy-to-windows-clipboard (text)
  "Copy TEXT to the Windows clipboard using win32yank."
  (let ((process-connection-type nil))
    (let ((proc (start-process "~/bin/win32yank" nil
                               "~/bin/win32yank.exe" "-i")))
      (process-send-string proc text)
      (process-send-eof proc))))

(defun paste-from-windows-clipboard ()
  "Paste text from the Windows clipboard using win32yank."
  (string-trim-right
   (shell-command-to-string "~/bin/win32yank.exe -o")))

;; Hook into kill-ring
(setq interprogram-cut-function 'copy-to-windows-clipboard)
(setq interprogram-paste-function 'paste-from-windows-clipboard)

;; Example binding

;; These are comfort bindings.
(global-set-key (kbd "C-z") 'undo-tree-undo)
(global-set-key (kbd "C-M-z") 'undo-tree-redo)

;; # (global-set-key (kbd "C-c") 'kill-ring-save) ;; Copy
;; # (global-set-key (kbd "C-v") 'yank)           ;; Paste
;; # (global-set-key (kbd "s-x") 'kill-region)    ;; Cut
;; # (global-set-key (kbd "s-a") 'mark-whole-buffer) ;; Select all

(defun delete-carriage-returns ()
  (interactive)
  (save-excursion
    (goto-char 0)
    (while (search-forward "\r" nil :noerror)
      (replace-match ""))))
