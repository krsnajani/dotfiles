;;; init.el --- Emacs configuration -*- lexical-binding: t; -*-
;;; Commentary:
;;
;; Rewritten around `use-package', which ships with Emacs (29+) and needs no
;; installation of its own.  One declaration per package, placed in the
;; section where that package's settings live.
;;
;; Four keywords do all the work here:
;;
;;   :ensure t   Install the package from MELPA/NonGNU if it is missing.  I
;;               have deliberately *not* set `use-package-always-ensure',
;;               because then built-in libraries (org, tex, ox-latex) would
;;               be treated as elpa packages too.
;;   :init       Code run immediately, before the package loads.  Every plain
;;               top-level `setq' from the old file ended up here: the value
;;               has to be in place before the package's `defcustom' is
;;               evaluated, or the packaged default wins.
;;   :config     Code run once the package has actually loaded -- anything
;;               that calls the package's own functions.
;;   :hook       `add-hook', written as (mode . function).
;;
;; `:defer t' keeps a package out of the startup path until a hook, a key or
;; a command asks for it.  The three that are not deferred (doom-themes,
;; vertico, gptel) have to be loaded at startup, because their effect is
;; needed before the first keystroke.
;;
;; The `custom-set-variables' block at the end belongs to Customize.  Change
;; those values through M-x customize, not by hand, or they will be rewritten.
;;
;;; Code:

;; Environment for GUI launches -------------------------------------------
;; Emacs.app opened from Spotlight/Finder inherits launchd's environment, not
;; the shell's, so PATH is minimal (or unset). Seed PATH and exec-path so gcc,
;; TeX, git, ripgrep, pdftotext etc. are visible from a GUI launch too.

(let ((dirs '("/opt/homebrew/bin" "/opt/homebrew/sbin" "/usr/local/bin"
              "/Library/TeX/texbin"))
      (base (or (getenv "PATH") "/usr/bin:/bin:/usr/sbin:/sbin")))
  (setenv "PATH" (mapconcat #'identity
                            (append dirs (split-string base ":" t)) ":"))
  (setq exec-path (parse-colon-path (getenv "PATH"))))

;; libgccjit shells out to the GCC driver; point it at GCC's own runtime libs
;; or native compilation dies with "ld: library 'emutls_w' not found".
(setq native-comp-driver-options '("-B" "/opt/homebrew/opt/gcc/lib/gcc/16"))


;;; Built-in UI -----------------------------------------------------------
;; Plain calls, not `use-package': these switch built-in global minor modes
;; that are already available, so there is nothing to declare or defer.
(tool-bar-mode -1)
(menu-bar-mode 1)
(scroll-bar-mode -1)


;;; Package system --------------------------------------------------------
(require 'package)

;; Third-party repositories.  MELPA is first: its versions win ties, which is
;; what the `custom-set-variables' block at the end has recorded.
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(add-to-list 'package-archives '("nongnu" . "https://nongnu.org") t)

;; Redundant on Emacs 27+ (package.el activates before init.el is read) but
;; harmless, and it keeps the activation point visible in this file.
(package-initialize)

;; Fetch the archive index the first time only; every later start reuses it.
(unless package-archive-contents
  (package-refresh-contents))

;; `use-package' is bundled, so this is a require, never an install.
(require 'use-package)

;; Let imenu (and `consult-imenu') jump straight to any declaration below.
(setq use-package-enable-imenu-support t)


;;; Theme and typefaces ---------------------------------------------------
(use-package doom-themes
  :ensure t
  :config
  ;; doom-solarized-dark-theme.el lives in this directory as a local variant
  ;; of the packaged file.  `custom-theme-directory' is ~/.emacs.d and sits
  ;; on `custom-theme-load-path', so the local copy shadows the elpa one.
  (load-theme 'doom-solarized-dark t))

;; Set faces *after* the theme: `load-theme' re-sets faces, so a font set
;; before it would be overwritten at startup.
(set-face-attribute 'default nil
                    :family "Noto Sans Mono"
                    :height 120
                    :weight 'normal)

(set-face-attribute 'variable-pitch nil
                    :family "Times New Roman"
                    :weight 'normal)

;; Frames created after startup (emacsclient, --daemon) do not inherit the two
;; calls above; `default-frame-alist' covers those.
(add-to-list 'default-frame-alist '(font . "Noto Sans Mono-12"))


;;; Completion ------------------------------------------------------------
(use-package vertico
  :ensure t
  :config
  (vertico-mode 1))

;; Word order should not matter in a completion prompt: "jani dignity" has to
;; find JaniDignity2024.  The `basic' fallback keeps prefix completion working
;; where orderless has nothing to bite on; files keep partial-completion so
;; that /Users/kri still completes.
(use-package orderless
  :ensure t
  :init
  (setq completion-styles '(orderless basic)
        completion-category-defaults nil
        completion-category-overrides '((file (styles . (basic partial-completion))))))

(use-package marginalia
  :ensure t
  :bind (:map minibuffer-local-map ("M-A" . marginalia-cycle))
  :init (marginalia-mode 1))

;; Not about completion as such, but `consult-buffer' has no "File" source
;; without recentf, and minibuffer history dies at exit without savehist.
(use-package recentf
  :init (recentf-mode 1)
  :custom (recentf-max-saved-items 200))

(use-package savehist
  :init (savehist-mode 1))

(use-package consult
  :ensure t
  :bind (("C-x b"   . consult-buffer)           ; buffers, bookmarks, recent files, project buffers
         ("C-x 4 b" . consult-buffer-other-window)
         ("C-x C-r" . consult-recent-file)
         ("C-s"     . consult-line)             ; search this buffer, live preview
         ("M-s r"   . consult-ripgrep)          ; the corpus, via rg
         ("M-s l"   . consult-line-multi)       ; lines across project buffers; C-u for all buffers
         ("M-s o"   . consult-outline)          ; headings in this buffer
         ("M-y"     . consult-yank-pop)
         ("M-g g"   . consult-goto-line)
         ("C-c o"   . consult-org-agenda)       ; headings in `org-agenda-files'
         ("C-c O"   . consult-org-heading)      ; headings in this buffer
         ("C-c f"   . consult-focus-lines))     ; hide non-matching lines, non-destructive
  :init
  ;; Defaults to nil in this version, so `C-x b' cannot otherwise be narrowed
  ;; to buffers / files / bookmarks.
  (setq consult-narrow-key "<"))

(use-package embark
  :ensure t
  :bind (("C-." . embark-act)
         ("M-." . embark-dwim))
  :init
  ;; C-; cannot be used: it is `flyspell-auto-correct-previous-word' in every
  ;; text-derived mode, org-mode and LaTeX-mode included.  xref is irrelevant
  ;; to this configuration, so M-. is better spent on dwim.
  (setq prefix-help-command #'embark-prefix-help-command))

;; flyspell-mode -- on in every org and LaTeX buffer here -- claims both C-.
;; and C-; for its own autocorrection, and a minor-mode keymap outranks the
;; global one, so the two embark keys have to be released from it.  M-$ still
;; corrects the word at point.  This cannot live in the embark :config: that
;; body only runs when embark itself loads, which is on first use.
(use-package flyspell
  :defer t
  :config
  (define-key flyspell-mode-map (kbd "C-.") nil)
  (define-key flyspell-mode-map (kbd "C-;") nil))

;; Registers the org-heading target finders that let `embark-act' work on an
;; agenda item or a heading candidate.  Forgetting this file is the one way to
;; make embark silently offer only generic actions on agenda items.
(use-package embark-org
  :after embark)

;; Teaches embark about consult's candidate types (locations, grep hits), so
;; that `embark-export' turns a ripgrep session into a grep buffer rather than
;; a plain collect list, and previews keep working inside collect buffers.
(use-package embark-consult
  :ensure t
  :after (embark consult)
  :hook (embark-collect-mode . consult-preview-at-point-mode))

;; Bulk editing of search results: `embark-export' a `consult-ripgrep' session,
;; then C-c C-p, edit, C-c C-c.
(use-package wgrep
  :ensure t
  :defer t
  :custom (wgrep-auto-save-buffer t))


;;; Org -------------------------------------------------------------------
(use-package org
  :defer t
  :init
  ;; NB: the `org-agenda-files' entry in the Custom block below sets this to
  ;; /Users/Shared/inbox.org and runs later, so it wins over this line.  Keep
  ;; one or the other; if both files matter, list both in the Custom entry.
  (setq org-agenda-files '("/Users/Shared/agenda.org"))
  :hook
  (org-mode . org-indent-mode)
  (org-mode . flyspell-mode)              ; spell checking while writing
  (org-mode . visual-line-mode))

(use-package org-modern
  :ensure t
  :hook
  (org-mode . org-modern-mode))

;; The LaTeX export backend is loaded on first export, not at startup, so its
;; configuration has to hang off the load rather than sit at top level.
(use-package ox-latex
  :defer t
  :config
  ;; 1. XeLaTeX as the default compiler
  (setq org-latex-compiler "xelatex")

  ;; 2. Author name on exports
  (setq org-export-with-author t)
  (setq org-latex-default-author "Krishna Jani")

  ;; 3. Custom article class matching the papers' preamble
  (add-to-list 'org-latex-classes
               '("krishna-article"
                 "\\documentclass[12pt]{article}
                  \\usepackage[margin=1in]{geometry}
                  \\usepackage{fontspec}
                  \\setmainfont{Times New Roman}
                  \\usepackage{graphicx}
                  \\usepackage{longtable}
                  \\usepackage{wrapfig}
                  \\usepackage{rotating}
                  \\usepackage{setspace}
                  \\onehalfspacing
                  \\usepackage[normalem]{ulem}
                  \\usepackage{amsmath}
                  \\usepackage{tabularx}
                  \\usepackage{parskip}
                  \\usepackage{amssymb}
                  \\usepackage{capt-of}
                  \\usepackage{hyperref}
                  \\usepackage[style=oscola, backend=biber]{biblatex}
                  \\addbibresource{/Users/Shared/Libib.bib}
                  \\usepackage{csquotes}
                  \\usepackage[british]{babel}
                  \\setcounter{secnumdepth}{4}
                  \\setcounter{tocdepth}{4}"
                 ("\\section{%s}" . "\\section*{%s}")
                 ("\\subsection{%s}" . "\\subsection*{%s}")
                 ("\\subsubsection{%s}" . "\\subsubsection*{%s}")
                 ("\\paragraph{%s}" . "\\paragraph*{%s}"))))

(use-package org-caldav
  :ensure t
  :defer t
  :init
  (setq org-caldav-calendars
        '((:url "http://archlinux:8084/cal.php/calendars/krishna"
           :calendar-id "default"
           :files ("/Users/Shared/inbox.org")
           :inbox "/Users/Shared/inbox.org")))

  ;; Sync VTODO entries as well as events.
  (setq org-icalendar-include-todo 'all)
  (setq org-caldav-sync-todo t)
  (setq org-icalendar-timezone "Asia/Kolkata"))


;;; LaTeX (AUCTeX) -------------------------------------------------------
(use-package tex
  :ensure auctex                          ; package is `auctex', library `tex'
  :defer t
  :hook
  (LaTeX-mode . turn-on-reftex)
  (LaTeX-mode . flyspell-mode)
  (LaTeX-mode . LaTeX-math-mode)          ; ` prefix for math shortcuts
  :config
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq-default TeX-master nil)           ; ask which file is the master

  ;; RefTeX drives citations and cross-references through AUCTeX itself.
  (setq reftex-plug-into-AUCTeX t))

;;; Hyperbole / HyRolo ----------------------------------------------------
(use-package hyperbole
  :ensure t
  :defer t
  :init
  ;; HyRolo reads these when it loads; pre-binding them here is what keeps
  ;; the defaults from taking over.  (Its defcustoms do not override a
  ;; variable that is already set.)
  (setq hyrolo-file-list '("/Users/Shared/HOME.org"))

  ;; Highlight matches in purple with an underline.
  (setq hyrolo-highlight-face
        '(:background "SystemWindowText" :foreground "purple1" :underline t))

  ;; Stop Org's *bold* markup at the start of a line being read as a heading.
  (setq hyrolo-entry-regexp "^\\*+ ")
  :config
  ;; HyRolo stamps the date onto entries when adding and editing -- note that
  ;; hyrolo.el adds `hyrolo-set-date' and `hyrolo-edit-date' to the two hooks
  ;; *every time it loads*, so removing them at startup (the old idiom) had
  ;; no effect at all.  Strip them after load instead.
  (remove-hook 'hyrolo-add-hook #'hyrolo-set-date)
  (remove-hook 'hyrolo-edit-hook #'hyrolo-edit-date))


;;; Declared but not configured -------------------------------------------
;; Installed packages with no settings of their own yet.  They are listed so
;; that a rebuild of the elpa tree installs them and so that this file is a
;; full manifest: anything with real configuration gets its own block above.
(use-package calfw :ensure t :defer t)
(use-package calfw-org :ensure t :defer t)
(use-package citar :ensure t :defer t)    ; bibliography vars live in Custom
(use-package consult :ensure t :defer t)
(use-package elpher :ensure t :defer t)
(use-package fzf :ensure t :defer t)
(use-package magit :ensure t :defer t)
(use-package markdown-mode :ensure t :defer t)
(use-package olivetti :ensure t :defer t)
(use-package org-pdftools :ensure t :defer t)
(use-package pdf-tools :ensure t :defer t)
(use-package vterm :ensure t :defer t)
(use-package yasnippet :ensure t :defer t)


;;; Customize -------------------------------------------------------------
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(citar-bibliography '("/Users/krishnajani/Documents/Libib.bib"))
 '(line-spacing '(0.12 . 0.12))
 '(olivetti-body-width 100)
 '(org-agenda-files '("/Users/Shared/inbox.org"))
 '(org-cite-global-bibliography '("/Users/krishnajani/Documents/Libib.bib"))
 '(org-list-allow-alphabetical t)
 '(package-selected-packages
   '(auctex battery-notifier calfw calfw-org citar consult doom-themes
	    edit-server ellama elpher fzf gptel hyperbole magit
	    markdown-mode olivetti org-caldav org-modern org-pdftools
	    pdf-tools pink-bliss-uwu-theme simple-modeline theme-magic
	    typst-ts-mode vertico vterm yasnippet))
 '(package-vc-selected-packages
   '((whisper :url "https://github.com/natrys/whisper.el" :branch
	      "master"))))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )

(provide 'init)
;;; init.el ends here
