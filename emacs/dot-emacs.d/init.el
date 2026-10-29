;;; init.el --- Emacs configuration  -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Requires Emacs 30+ (due to: `use-package :vc`)
;;
;;; I'm currently installing this emacs:
;; brew tap d12frosted/emacs-plus
;; brew install emacs-plus@31
;;
;; osascript -e 'tell application "Finder" to make alias file to posix file "/opt/homebrew/opt/emacs-plus@30/Emacs.app" at POSIX file "/Applications" with properties {name:"Emacs.app"}'
;;
;; DO NOT reinstall, uninstall and install again.
;; Do this: `brew uninstall emacs-plus@30 && brew unlink emacs-plus@30 && rm /Applications/Emacs.app` and reinstall it.

;;; Code:

;; Core package setup
(require 'package)
(setq package-archives
      '(("elpa" . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa" . "https://melpa.org/packages/")))

;; No elpa-devel: its dev snapshots of built-in libraries (seq, map, eldoc,
;; transient, org, tramp, ...) shadow the copies shipped with Emacs, which
;; slows package activation and often leaves an older version active.
(setq package-archive-priorities
      '(("melpa" . 3)
        ("elpa" . 2)
        ("nongnu" . 1)))

(package-initialize)

(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)

;; Suppress warnings
(setq byte-compile-warnings '(not obsolete cl-functions interactive-only))
(setq warning-minimum-level :error)
(setq warning-minimum-log-level :warning)

;; Setup PATH from shell on Mac. Only needed for GUI frames launched outside a
;; shell (Finder/Dock); a terminal Emacs already inherits the environment, and
;; spawning a login shell costs ~1.4s. Skipped in batch mode too.
(when (and (eq system-type 'darwin)
           (not noninteractive)
           (memq window-system '(mac ns x)))
  (use-package exec-path-from-shell
    :ensure t
    :config
    (exec-path-from-shell-initialize)))

;; Ensure pyenv shims are on exec-path (for basedpyright-langserver, ruff, etc.)
(let ((pyenv-shims (expand-file-name "~/.pyenv/shims")))
  (when (file-directory-p pyenv-shims)
    (add-to-list 'exec-path pyenv-shims)
    (setenv "PATH" (concat pyenv-shims path-separator (getenv "PATH")))))

;; Add lisp/ to load-path
(add-to-list 'load-path (expand-file-name "lisp" user-emacs-directory))

;; Load modules
(require 'ted-core)
(require 'ted-ui)
(require 'ted-tools)
(require 'ted-programming)

;; Load custom and personal files
(setq-default dotfiles-dir (file-truename "~/.emacs.d/")
              custom-file (concat dotfiles-dir "custom.el")
              personal-file (concat dotfiles-dir "personal.el"))

(dolist (f (list custom-file personal-file))
  (when (file-exists-p f)
    (load f)))

;; Bootstrap straight.el (skip in batch mode for speed)
(unless noninteractive
  (defvar bootstrap-version)
  (let ((bootstrap-file
         (expand-file-name
          "straight/repos/straight.el/bootstrap.el"
          (or (bound-and-true-p straight-base-dir)
              user-emacs-directory)))
        (bootstrap-version 7))
    (unless (file-exists-p bootstrap-file)
      (with-current-buffer
          (url-retrieve-synchronously
           "https://raw.githubusercontent.com/radian-software/straight.el/develop/install.el"
           'silent 'inhibit-cookies)
        (goto-char (point-max))
        (eval-print-last-sexp)))
    (load bootstrap-file nil 'nomessage)))

;; Config file quick-open commands
(require 'config-file-commands)

(defvar ted/config-files
  '(("t" "tmux" "~/code/dot-files/tmux/.tmux.conf")
    ("z" "zsh" "~/code/dot-files/zsh/.zshrc")
    ("e" "emacs" "~/code/dot-files/emacs/dot-emacs.d/init.el"))
  "List of config files with (key description path) format.")

(create-config-commands ted/config-files "C-c c")

;; Track and log startup time, then restore GC threshold
(add-hook 'emacs-startup-hook
          (lambda ()
            (let* ((elapsed (float-time (time-subtract after-init-time before-init-time)))
                   (log-file (expand-file-name "startup-log.csv" user-emacs-directory)))
              (message "Startup: %.2fs" elapsed)
              ;; Append to CSV log (silently)
              (let ((inhibit-message t))
                (unless (file-exists-p log-file)
                  (write-region "timestamp,seconds,emacs_version\n" nil log-file))
                (write-region
                 (format "%s,%.3f,%s\n"
                         (format-time-string "%Y-%m-%d %H:%M:%S")
                         elapsed
                         emacs-version)
                 nil log-file 'append)))
            (setq gc-cons-threshold 800000)))

(provide 'init)
;;; init.el ends here
