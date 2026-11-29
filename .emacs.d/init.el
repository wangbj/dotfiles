;;; init.el --- emacs init.el  -*- lexical-binding: t; -*-

;;; Commentary:
;; Emacs 31 config: Eglot, tree-sitter modes, Corfu, Vertico.

;;; Code:

;;;; ===========================================================================
;;;; Packages
;;;; ===========================================================================

(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Keep Custom's auto-generated settings out of this file
(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file t)

(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)

;; Every (use-package foo) installs foo if missing.  Built-in packages say
;; :ensure nil.  No separate package list to keep in sync anymore.
(require 'use-package)
(setq use-package-always-ensure t)

;; macOS GUI Emacs doesn't inherit your shell's PATH (~/.cargo/bin, ~/.ghcup/bin, ...).
;; Must run before anything looks for external programs.
(use-package exec-path-from-shell
  :if (and (display-graphic-p) (eq system-type 'darwin))
  :config
  (setq exec-path-from-shell-shell-name "/bin/bash")
  (exec-path-from-shell-initialize))

;;;; ===========================================================================
;;;; Basics
;;;; ===========================================================================

(setq inhibit-startup-screen t
      make-backup-files nil
      auto-save-default nil
      ring-bell-function 'ignore
      read-process-output-max (* 1024 1024))   ; LSP sends big messages

(column-number-mode 1)
(line-number-mode 1)

(set-language-environment 'utf-8)
(prefer-coding-system 'utf-8)
(set-default-coding-systems 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)

;; TAB indents, or completes if the line is already indented.
(setq tab-always-indent 'complete)

(use-package which-key
  :ensure nil
  :config (which-key-mode 1))

;;;; ===========================================================================
;;;; Projects and tree-sitter (built in)
;;;; ===========================================================================

;; A Cargo.toml marks a project root too, not just .git.
(setopt project-vc-extra-root-markers '("Cargo.toml"))

;; Emacs 31: use the tree-sitter version of every mode that has one
;; (rust-ts-mode, python-ts-mode, c-ts-mode, go-ts-mode, ...), and download and
;; build missing grammars automatically.  Building needs a C compiler
;; (Xcode command line tools on macOS).
(setopt treesit-auto-install-grammar 'always
        treesit-enabled-modes t)

;;;; ===========================================================================
;;;; Minibuffer completion: Vertico + Orderless + Marginalia + Consult
;;;; ===========================================================================

(use-package vertico
  :init (vertico-mode 1))

(use-package savehist                ; remember minibuffer history across sessions
  :ensure nil
  :init (savehist-mode 1))

(use-package orderless               ; type words in any order: "buf swi" matches switch-to-buffer
  :custom
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (styles partial-completion)))))

(use-package marginalia              ; annotations next to candidates
  :init (marginalia-mode 1))

(use-package consult
  :bind (("C-x b"   . consult-buffer)
         ("M-y"     . consult-yank-pop)
         ("M-g g"   . consult-goto-line)
         ("M-g i"   . consult-imenu)
         ("M-g f"   . consult-flymake)
         ("M-s l"   . consult-line)
         ("M-s r"   . consult-ripgrep))
  :custom
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref))

;;;; ===========================================================================
;;;; In-buffer completion: Corfu + Cape
;;;; ===========================================================================

(use-package corfu
  :custom
  (corfu-auto t)                     ; pop up while typing
  (corfu-auto-delay 0.2)
  (corfu-auto-prefix 2)
  (corfu-cycle t)
  (corfu-popupinfo-delay '(0.5 . 0.2))
  :init
  (global-corfu-mode 1)
  (corfu-popupinfo-mode 1))          ; docs next to the selected candidate

(use-package cape                    ; extra sources: file names, words in open buffers
  :init
  (add-hook 'completion-at-point-functions #'cape-file)
  (add-hook 'completion-at-point-functions #'cape-dabbrev))

;;;; ===========================================================================
;;;; LSP: Eglot (built in)
;;;; ===========================================================================
;; Eglot finds servers on PATH:
;;   Rust     rust-analyzer               (rustup component add rust-analyzer)
;;   Python   pylsp / pyright / basedpyright
;;   C/C++    clangd
;;   Go       gopls
;;   Haskell  haskell-language-server-wrapper
;;   LaTeX    texlab or digestif

(defun my/eglot-format-rust-on-save ()
  "Format Rust buffers with rust-analyzer (rustfmt) before saving."
  (when (derived-mode-p 'rust-ts-mode)
    (add-hook 'before-save-hook #'eglot-format-buffer nil t)))

(use-package eglot
  :ensure nil
  :hook (((rust-ts-mode python-ts-mode c-ts-mode c++-ts-mode objc-mode
           go-ts-mode haskell-mode haskell-literate-mode LaTeX-mode)
          . eglot-ensure)
         (eglot-managed-mode . my/eglot-format-rust-on-save))
  :bind (:map eglot-mode-map
              ("C-c l r" . eglot-rename)
              ("C-c l a" . eglot-code-actions)
              ("C-c l f" . eglot-format-buffer)
              ("C-c l d" . eldoc-doc-buffer)
              ("C-c l R" . eglot-reconnect))
  :custom
  (eglot-autoshutdown t)                          ; stop the server when its last buffer closes
  (eglot-events-buffer-config '(:size 0 :format full))) ; no event logging = faster

;; Speed: routes LSP traffic through emacs-lsp-booster (a small Rust program).
;; Install it once with:  cargo install emacs-lsp-booster
;; Skipped automatically if the program isn't installed.
(use-package eglot-booster
  :vc (:url "https://github.com/jdtsmith/eglot-booster")
  :after eglot
  :if (executable-find "emacs-lsp-booster")
  :custom (eglot-booster-io-only t)   ; Emacs 30+ parses JSON fast itself; boost I/O only
  :config (eglot-booster-mode 1))

;; Errors: Eglot reports through the built-in Flymake.
(use-package flymake
  :ensure nil
  :bind (:map flymake-mode-map
              ("M-n" . flymake-goto-next-error)
              ("M-p" . flymake-goto-prev-error)))

;; Debugger (replaces dap-mode).  M-x dape to start.
(use-package dape
  :defer t)

;;;; ===========================================================================
;;;; Languages
;;;; ===========================================================================

;; Rust: built-in rust-ts-mode, no package needed.
;; Build/run with C-x p c (project-compile), e.g. "cargo run".

(use-package haskell-mode
  :hook (haskell-mode . interactive-haskell-mode))

(use-package tex
  :ensure auctex
  :hook (LaTeX-mode . turn-on-reftex)
  :config
  (setq TeX-auto-save t
        TeX-parse-self t)
  (setq-default TeX-engine 'xetex    ; XeLaTeX by default
                TeX-PDF-mode t       ; compile straight to PDF
                TeX-master nil))     ; ask for the master file

;;;; ===========================================================================
;;;; Git
;;;; ===========================================================================

(use-package magit
  :bind (("C-x g"   . magit-status)
         ("C-x M-g" . magit-dispatch)))

(use-package forge
  :after magit)

;;;; ===========================================================================
;;;; OCaml (OPAM)
;;;; ===========================================================================

;; ## added by OPAM user-setup for emacs / base ## 56ab50dc8996d2bb95e7856a6eddb17b ## you can edit, but keep this line
(when (file-exists-p "~/.emacs.d/opam-user-setup.el")
  (require 'opam-user-setup "~/.emacs.d/opam-user-setup.el"))
;; ## end of OPAM user-setup addition for emacs / base ## keep this line

(provide 'init)
;;; init.el ends here
