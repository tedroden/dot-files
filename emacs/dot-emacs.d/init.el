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

;; Core package setup. Packages were already activated from
;; package-quickstart.elc before this file ran (see early-init.el), so
;; package.el itself is NOT loaded here; it loads lazily the first time
;; something installs or lists packages. These are plain variables, so
;; setting them before package.el loads is fine.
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

(require 'use-package)
(setq use-package-always-ensure t)

;; The stock ensure function (`use-package-ensure-elpa') unconditionally
;; loads package.el just to ask whether a package is installed. After
;; quickstart, `package-installed-p' answers that from
;; `package-activated-list' without it, so only fall through to the real
;; installer when something is actually missing. This must be set before any
;; use-package form is expanded (including byte-compilation of lisp/ below),
;; because the function name is baked into the expansion.
(defun ted/use-package-ensure (name args state &optional no-refresh)
  "Like `use-package-ensure-elpa', but only load package.el if NAME is missing."
  (dolist (ensure args)
    (let ((package (if (eq ensure t) name ensure)))
      (when (and package
                 (not (package-installed-p (if (consp package) (car package) package))))
        (use-package-ensure-elpa name args state no-refresh)))))
(setq use-package-ensure-function #'ted/use-package-ensure)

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

;; lisp/ modules. They are byte-compiled so the use-package forms are
;; expanded once at compile time instead of on every startup (~40ms). The
;; .elc files are written into ~/.emacs.d/lisp/ next to the stowed symlinks,
;; outside the dot-files repo.
;;  - At startup, anything stale or missing is recompiled (when everything
;;    is current this only stats the files).
;;  - Saving a module from Emacs recompiles it immediately.
;; `load-prefer-newer' guarantees an .el edited outside Emacs (git pull,
;; another editor) is loaded over a stale .elc until the next startup.
(setq load-prefer-newer t)
(defvar ted/lisp-dir (expand-file-name "lisp" user-emacs-directory)
  "Directory holding the ted-* modules and their byte-compiled output.")
(add-to-list 'load-path ted/lisp-dir)

(defmacro ted/with-quiet-compile (&rest body)
  "Run BODY with byte-compiler chatter and the *Compile-Log* window suppressed."
  `(let ((byte-compile-verbose nil)
         (inhibit-message t)
         (display-buffer-alist
          (cons '("\\*Compile-Log\\*" display-buffer-no-window)
                display-buffer-alist)))
     ,@body))

(defun ted/byte-compile-lisp-dir ()
  "Byte-compile stale or missing .elc files in `ted/lisp-dir'."
  (ted/with-quiet-compile
   (byte-recompile-directory ted/lisp-dir 0)))

(defun ted/byte-compile-after-save ()
  "Recompile the saved file if it is one of the modules in `ted/lisp-dir'."
  (when buffer-file-name
    (let ((saved (file-truename buffer-file-name)))
      (dolist (f (directory-files ted/lisp-dir t "\\.el\\'"))
        (when (string= saved (file-truename f))
          (ted/with-quiet-compile
           (byte-compile-file f)))))))
(add-hook 'after-save-hook #'ted/byte-compile-after-save)

(ted/byte-compile-lisp-dir)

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
