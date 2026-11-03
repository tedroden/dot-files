;;; early-init.el --- Early initialization -*- lexical-binding: t -*-

;;; Commentary:
;; Runs before package system and frame initialization.
;; Speeds up startup by deferring GC, disabling UI elements early,
;; and preventing double package initialization.

;;; Code:

;; Defer garbage collection during startup
(setq gc-cons-threshold 100000000)

;; Package activation happens right after this file, before init.el, via
;; `package-activate-all'. With `package-quickstart' on, that is a single
;; load of the precompiled package-quickstart.elc (~12ms) and package.el
;; itself is never loaded at startup. (Explicitly calling `package-initialize'
;; in init.el instead costs ~170ms: it loads package.el plus url/auth-source
;; and parses every archive-contents file, which is only needed to install.)
;; The quickstart file is regenerated automatically on install/delete; run
;; M-x package-quickstart-refresh by hand if packages are added outside
;; package.el.
(setq package-enable-at-startup t)
(setq package-quickstart t)

;; Disable UI elements before frame draws to avoid flicker
(push '(tool-bar-lines . 0) default-frame-alist)
(push '(menu-bar-lines . 0) default-frame-alist)
(push '(vertical-scroll-bars) default-frame-alist)
(setq frame-inhibit-implied-resize t)

;;; early-init.el ends here
