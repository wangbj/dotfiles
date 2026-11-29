;;; init.el --- emacs init.el

;; Work around libgccjit miscalculating the macOS version
(when (eq system-type 'darwin)
  (setenv "MACOSX_DEPLOYMENT_TARGET"
          (or (getenv "MACOSX_DEPLOYMENT_TARGET")
              (string-trim (shell-command-to-string "sw_vers -productVersion")))))

;;; Commentary:
;;; Emacs init file

;;; Code:

(eval-and-compile
  (setq load-path
        (append (delete-dups load-path)
                '("~/.emacs.d/lisp"))))

(require 'package)

;; keep the installed packages in .emacs.d
(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))

; list the packages you want
(setq package-list '(auctex company flycheck lsp-ui magit forge dap-mode which-key lsp-mode lsp-haskell rustic use-package))

(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)

; activate all the packages (in particular autoloads)
(package-initialize)

; fetch the list of packages available
(unless package-archive-contents
  (package-refresh-contents))

; install the missing packages
(dolist (package package-list)
  (unless (package-installed-p package)
    (package-install package)))

(setq inhibit-splash-screen t)
(setq inhibit-startup-message t)
(setq make-backup-files nil)
(auto-save-mode -1)
;; disable the annoying bell ring
(setq ring-bell-function 'ignore)

(column-number-mode t)
(line-number-mode t)

(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)
(set-language-environment 'utf-8)

(when (and (display-graphic-p) (eq system-type 'darwin))
  (with-eval-after-load 'exec-path-from-shell
    (exec-path-from-shell-setenv "SHELL" "/bin/bash")))

(use-package flycheck)

(use-package forge :after magit)

;; magit
(global-set-key (kbd "C-x g") 'magit-status)
(global-set-key (kbd "C-x M-g") 'magit-dispatch)   ; magit-dispatch-popup was removed

;;;; ---------------------------------------------------------------------------
;;;; Project detection: Cargo.toml marks a project root too, not just .git
;;;; (Emacs 29+; harmless on older versions)
;;;; ---------------------------------------------------------------------------

(with-eval-after-load 'project
  (setq project-vc-extra-root-markers '("Cargo.toml")))

;;;; ---------------------------------------------------------------------------
;;;; LSP: start only inside real projects, never show the import-root dialog
;;;; ---------------------------------------------------------------------------

(defun my/lsp-maybe ()
  "Start LSP only for files inside a project. No prompt, no warning otherwise."
  (when (and buffer-file-name (project-current))
    (lsp-deferred)))

(defun my/lsp-clear-blocklist ()
  "Remove every folder from lsp-mode's blocklist (undoes old 'd' answers)."
  (interactive)
  (require 'lsp-mode)
  (let ((session (lsp-session)))
    (setf (lsp-session-folders-blocklist session) nil)
    (lsp--persist-session session)
    (message "LSP blocklist cleared.")))

(use-package lsp-mode
  :hook ((rustic-mode . my/lsp-maybe)
         (python-mode . my/lsp-maybe)
         (haskell-mode . my/lsp-maybe)
         (haskell-literate-mode . my/lsp-maybe)
         (c-mode . my/lsp-maybe)
         (c++-mode . my/lsp-maybe)
         (objc-mode . my/lsp-maybe)
         (go-mode . my/lsp-maybe)
         (lsp-mode . lsp-enable-which-key-integration))
  :commands (lsp lsp-deferred)
  :init
  ;; Accept the detected project root silently -- no i/I/./d/n dialog.
  (setq lsp-auto-guess-root t)
  ;; Don't nag about installing servers.
  (setq lsp-enable-suggest-server-download nil)
  :config
  (setq lsp-idle-delay 0.500)
  )

(add-hook 'haskell-mode-hook 'interactive-haskell-mode)

(use-package lsp-ui :commands lsp-ui-mode)
(use-package lsp-ivy :commands lsp-ivy-workspace-symbol)
(use-package lsp-treemacs :commands lsp-treemacs-errors-list)
(use-package dap-mode)

(use-package which-key
  :config
  (which-key-mode))

;; Project-wide diagnostics count in the modeline
;; (lsp-diagnostics-modeline-* were renamed to lsp-modeline-diagnostics-*)
(with-eval-after-load 'lsp-mode
  (setq lsp-modeline-diagnostics-enable t)
  (setq lsp-modeline-diagnostics-scope :workspace))

;; Rustic, LSP
(require 'rustic)

;; Rustic normally starts LSP by itself; let my/lsp-maybe (above) do it instead
;; so it gets the same project check as every other language.
(setq rustic-lsp-setup-p nil)
;; (setq rustic-lsp-client nil)
(setq rustic-lsp-server 'rust-analyzer)
;; expand ~ explicitly; the server command is not run through a shell
(setq lsp-rust-analyzer-server-command
      (list (expand-file-name "~/.cargo/bin/rust-analyzer")))
(setq rustic-format-on-save t)
;; (push 'rustic-clippy flycheck-checkers)
;; (remove-hook 'rustic-mode-hook 'flycheck-mode)

;; Set up AUCTeX and connect it to lsp-mode
(use-package tex
  :ensure auctex
  :hook ((LaTeX-mode . my/lsp-maybe)
         (LaTeX-mode . turn-on-reftex))
  :config
  ;; Recommended AUCTeX settings for parsing documents
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  ;; Set XeLaTeX as the default compilation engine
  (setq-default TeX-engine 'xetex)
  ;; Force AUCTeX to compile straight to PDF
  (setq-default TeX-PDF-mode t)
  ;; Ask for the master file when creating a new document
  (setq-default TeX-master nil))

(provide 'init)
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(package-selected-packages
   '(auctex company dap-mode flycheck forge lsp-haskell lsp-ui rustic)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
;; ## added by OPAM user-setup for emacs / base ## 56ab50dc8996d2bb95e7856a6eddb17b ## you can edit, but keep this line
(when (file-exists-p "~/.emacs.d/opam-user-setup.el")
  (require 'opam-user-setup "~/.emacs.d/opam-user-setup.el"))
;; ## end of OPAM user-setup addition for emacs / base ## keep this line
