;;; early-init.el --- Runs before packages and the GUI are set up  -*- lexical-binding: t; -*-

;;; Code:

;; Work around libgccjit miscalculating the macOS version.
;; Lives here so it's set before any native compilation starts.
(when (eq system-type 'darwin)
  (setenv "MACOSX_DEPLOYMENT_TARGET"
          (or (getenv "MACOSX_DEPLOYMENT_TARGET")
              (string-trim (shell-command-to-string "sw_vers -productVersion")))))

;; Fewer garbage collections: faster startup and smoother LSP traffic.
(setq gc-cons-threshold (* 100 1024 1024))

;;; early-init.el ends here
