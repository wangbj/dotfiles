;;; init.el --- emacs init.el

;; Work around libgccjit miscalculating the macOS version
(when (eq system-type 'darwin)
  (setenv "MACOSX_DEPLOYMENT_TARGET"
          (or (getenv "MACOSX_DEPLOYMENT_TARGET")
              (string-trim (shell-command-to-string "sw_vers -productVersion")))))

;;; Commentary:
;;; Emacs init file

;;; Code:

;; Performance: bigger GC threshold and process read buffer (recommended by lsp-mode)
(setq gc-cons-threshold (* 100 1024 1024)
      read-process-output-max (* 1024 1024))

(eval-and-compile
  (setq load-path
        (append (delete-dups load-path)
                '("~/.emacs.d/lisp"))))

;; Keep Custom's auto-generated settings out of this file
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file t)

(require 'package)
(require 'seq)

;; keep the installed packages in .emacs.d
(setq package-user-dir (expand-file-name "elpa" user-emacs-directory))

; list the packages you want
; (use-package and which-key are built into Emacs 30+, so they're not listed)
(setq package-list '(auctex company flycheck lsp-ui magit forge dap-mode
                     lsp-mode lsp-haskell rustic
                     lsp-treemacs exec-path-from-shell))

(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)

; activate all the packages (in particular autoloads)
(package-initialize)

; install the missing packages, refreshing the archive first so new ones are found
(let ((missing (seq-remove #'package-installed-p package-list)))
  (when missing
    (package-refresh-contents)
    (mapc #'package-install missing)))

;; macOS GUI Emacs doesn't inherit your shell's PATH (~/.cargo/bin, ~/.ghcup/bin, ...)
(use-package exec-path-from-shell
  :if (and (display-graphic-p) (eq system-type 'darwin))
  :config
  (setq exec-path-from-shell-shell-name "/bin/bash")
  (exec-path-from-shell-initialize))

(setq inhibit-splash-screen t)
(setq inhibit-startup-message t)
(setq make-backup-files nil)
(setq auto-save-default nil)        ; disable auto-save in every buffer
;; disable the annoying bell ring
(setq ring-bell-function 'ignore)

(column-number-mode t)
(line-number-mode t)

;; set-language-environment first, so it can't override the settings after it
(set-language-environment 'utf-8)
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)

(use-package flycheck)

(use-package company
  :config
  (global-company-mode))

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

;; Registers the Haskell language server with lsp-mode
(use-package lsp-haskell :after lsp-mode)

(add-hook 'haskell-mode-hook 'interactive-haskell-mode)

(use-package lsp-ui :commands lsp-ui-mode)
(use-package lsp-treemacs :commands lsp-treemacs-errors-list)
(use-package dap-mode :defer t)

(use-package which-key
  :ensure nil   ; built in since Emacs 30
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

;; ## added by OPAM user-setup for emacs / base ## 56ab50dc8996d2bb95e7856a6eddb17b ## you can edit, but keep this line
(when (file-exists-p "~/.emacs.d/opam-user-setup.el")
  (require 'opam-user-setup "~/.emacs.d/opam-user-setup.el"))
;; ## end of OPAM user-setup addition for emacs / base ## keep this line

(provide 'init)
;;; init.el ends here
