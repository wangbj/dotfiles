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
  (corfu-auto-delay 0.5)             ; wait half a second after you stop typing
  (corfu-auto-prefix 3)              ; ...and only after 3 characters
  (corfu-preselect 'prompt)          ; nothing selected: RET is a newline, TAB/arrows pick
  (corfu-on-exact-match nil)         ; never insert a lone match by itself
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

;;;; ---------------------------------------------------------------------------
;;;; Rust: built-in rust-ts-mode + a small cargo menu on C-c c
;;;; ---------------------------------------------------------------------------
;;   C-c c       cargo menu (build, check, test, clippy, run, ...)
;;   C-x p c     any command you type, from the project root
;;   g           (in *compilation*) run the same command again
;;   M-g n/p     jump to next/previous compiler error

(require 'transient)
(require 'project)

(setq compilation-ask-about-save nil      ; save modified buffers before compiling
      compilation-scroll-output 'first-error)

;; Show cargo's colors instead of raw escape codes (which also hide the
;; error locations from next-error).
(add-hook 'compilation-filter-hook #'ansi-color-compilation-filter)

;; Let next-error / M-g n jump to rustc's "--> src/main.rs:4:5" locations.
(with-eval-after-load 'compile
  (unless (assq 'cargo compilation-error-regexp-alist-alist)
    (add-to-list 'compilation-error-regexp-alist-alist
                 '(cargo "^ *--> \\([^:\n]+\\):\\([0-9]+\\):\\([0-9]+\\)" 1 2 3))
    (add-to-list 'compilation-error-regexp-alist 'cargo)))

(defun my/cargo--root ()
  "Root directory of the current project."
  (project-root (project-current t)))

(defun my/cargo (args)
  "Run `cargo ARGS' from the project root in a *compilation* buffer."
  (let ((default-directory (my/cargo--root)))
    (compile (concat "cargo " args))))

(defun my/cargo--bins ()
  "Names of the binary targets in the current Cargo project."
  (let ((default-directory (my/cargo--root)))
    (with-temp-buffer
      (when (zerop (call-process "cargo" nil '(t nil) nil
                                 "metadata" "--no-deps" "--format-version" "1"))
        (goto-char (point-min))
        (let ((json (json-parse-buffer :object-type 'alist :array-type 'list)))
          (seq-uniq
           (mapcan (lambda (pkg)
                     (mapcan (lambda (target)
                               (when (member "bin" (alist-get 'kind target))
                                 (list (alist-get 'name target))))
                             (alist-get 'targets pkg)))
                   (alist-get 'packages json))))))))

(defun my/cargo-run (bin &optional input)
  "Run binary BIN with `cargo run --bin'.
Defaults to the binary of the file you're in (src/bin/day4.rs -> day4).
With a prefix argument (C-u), also ask for a file to feed to stdin;
it defaults to input/BIN.txt when that exists."
  (interactive
   (let* ((bins (or (my/cargo--bins) (user-error "No binary targets found")))
          (here (and buffer-file-name (file-name-base buffer-file-name)))
          (bin (if (cdr bins)
                   (completing-read "Run binary: " bins nil t nil nil
                                    (car (member here bins)))
                 (car bins)))
          (default-input (expand-file-name (format "input/%s.txt" bin)
                                           (my/cargo--root))))
     (list bin
           (when current-prefix-arg
             (read-file-name "Stdin from file: " (file-name-directory default-input)
                             nil t (and (file-exists-p default-input)
                                        (file-name-nondirectory default-input)))))))
  (my/cargo (concat "run --bin " (shell-quote-argument bin)
                    (when input
                      (concat " < " (shell-quote-argument (expand-file-name input)))))))

(defun my/cargo-run-with-input ()
  "Run a binary, feeding a file to its stdin."
  (interactive)
  (let ((current-prefix-arg '(4)))
    (call-interactively #'my/cargo-run)))

(defun my/cargo-build  () "cargo build"  (interactive) (my/cargo "build"))
(defun my/cargo-check  () "cargo check"  (interactive) (my/cargo "check"))
(defun my/cargo-test   () "cargo test"   (interactive) (my/cargo "test"))
(defun my/cargo-clippy () "cargo clippy" (interactive) (my/cargo "clippy"))
(defun my/cargo-fmt    () "cargo fmt"    (interactive) (my/cargo "fmt"))
(defun my/cargo-release () "cargo build --release" (interactive) (my/cargo "build --release"))
(defun my/cargo-other (args)
  "Run any cargo subcommand."
  (interactive (list (read-string "cargo " nil 'my/cargo-history)))
  (my/cargo args))

(transient-define-prefix my/cargo-menu ()
  "Cargo commands for the current project."
  [["Build"
    ("b" "build"           my/cargo-build)
    ("B" "build --release" my/cargo-release)
    ("c" "check"           my/cargo-check)
    ("l" "clippy"          my/cargo-clippy)]
   ["Run & test"
    ("r" "run"             my/cargo-run)
    ("R" "run < input file" my/cargo-run-with-input)
    ("t" "test"            my/cargo-test)]
   ["Other"
    ("f" "fmt"             my/cargo-fmt)
    ("x" "cargo …"         my/cargo-other)
    ("g" "rerun last"      recompile)]])

(global-set-key (kbd "C-c c") #'my/cargo-menu)

;; C-x p c and M-x compile suggest cargo instead of "make -k" in Rust files.
(add-hook 'rust-ts-mode-hook
          (lambda () (setq-local compile-command "cargo build")))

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
