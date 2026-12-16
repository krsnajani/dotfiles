;;; early-init.el --- startup tuning -*- lexical-binding: t; -*-
;; Loaded before init.el and before the package system, so this is the only
;; place where these settings take effect before any Lisp is native-compiled.

;;; Native compilation -----------------------------------------------------

;; Default (2) is "max optimisation fully adherent to the language semantics".
;; 3 is documented as "for use only when necessary -- the compiler is free to
;; perform dangerous optimizations", and that is not an idle warning: at 3 a
;; rebuild died with `void-variable insn' while compiling composite.el.
;; If you want to gamble anyway, uncomment the second line and delete
;; ~/.emacs.d/eln-cache afterwards (the cache does not record the level).
(setq native-comp-speed 2)
;; (setq native-comp-speed 3)

;; Compile packages as they are installed rather than on first use.
(setq package-native-compile t)

;; Compilation warnings are noise at startup; they still land in *Warnings*.
(setq native-comp-async-report-warnings-errors 'silent)

;;; Garbage collection -----------------------------------------------------
;; GC during init is pure overhead: everything built then is either dumped or
;; long-lived. Raise the threshold while loading and restore it afterwards.

(defvar my/gc-cons-threshold-backup gc-cons-threshold)
(defvar my/gc-cons-percentage-backup gc-cons-percentage)

(setq gc-cons-threshold (* 256 1024 1024)    ; 256 MiB
      gc-cons-percentage 0.6)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq gc-cons-threshold my/gc-cons-threshold-backup
                  gc-cons-percentage my/gc-cons-percentage-backup)))

;;; File name handlers -----------------------------------------------------
;; Every `expand-file-name' walks this list; emptying it for the duration of
;; startup (TRAMP, archive handlers, etc. are not needed yet) is a cheap win.

(defvar my/file-name-handler-alist-backup file-name-handler-alist)
(setq file-name-handler-alist nil)

(add-hook 'emacs-startup-hook
          (lambda ()
            (setq file-name-handler-alist my/file-name-handler-alist-backup)))

;;; Process and frame overhead ---------------------------------------------

;; Subprocess output (ripgrep, eglot/LSP, git, LaTeX) arrives in 1 MiB chunks
;; instead of the 4 KiB default.
(setq read-process-output-max (* 1024 1024))

;; Recompute font caches only when the font actually changes.
(setq inhibit-compacting-font-caches t)

;; Do not resize the frame to fit the initial buffer, then again for the theme.
(setq frame-inhibit-implied-resize t)

;;; Packages ---------------------------------------------------------------
;; Package activation is left exactly where it was (package-initialize in
;; init.el). `package-quickstart' was measured here and bought nothing: the
;; elpa tree is 50 packages and the splice costs microseconds, while the
;; generated file goes stale on every upgrade.

(provide 'early-init)
;;; early-init.el ends here
