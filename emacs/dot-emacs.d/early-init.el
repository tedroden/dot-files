;;; early-init.el --- Early initialization -*- lexical-binding: t -*-

;;; Commentary:
;; Runs before package system and frame initialization.
;; Speeds up startup by deferring GC, disabling UI elements early,
;; and preventing double package initialization.

;;; Code:

;; Defer garbage collection during startup
(setq gc-cons-threshold 100000000)

;; Prevent package.el from initializing before init.el handles it
(setq package-enable-at-startup nil)

;; Load one precompiled package-quickstart.el instead of every package's
;; autoloads file at startup. Regenerated automatically on install/delete;
;; run M-x package-quickstart-refresh by hand if packages are added outside
;; package.el.
(setq package-quickstart t)

;; Disable UI elements before frame draws to avoid flicker
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq frame-inhibit-implied-resize t)

;;; early-init.el ends here
