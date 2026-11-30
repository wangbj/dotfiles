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

;; TEMPORARY diagnostic: find out what triggers the "Missing lexical-binding
;; cookie" warning.  Does nothing unless that warning appears; when it does,
;; the warning plus a backtrace is saved in the *lexbind-trace* buffer.
;; Set to nil (or delete this block) once the culprit is found.
(defvar my/trace-lexbind-warning t)

(when my/trace-lexbind-warning
  (advice-add 'display-warning :before
              (lambda (_type message &rest _)
                (when (and (stringp message)
                           (string-match-p "lexical-binding" message))
                  (with-current-buffer (get-buffer-create "*lexbind-trace*")
                    (goto-char (point-max))
                    (insert (format-time-string "[%F %T] ")
                            message "\n"
                            (with-output-to-string (backtrace))
                            "\n----\n"))))
              '((name . my/trace-lexbind-warning))))

;;; early-init.el ends here
