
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
(menu-bar-mode -1)
(scroll-bar-mode -1)
(tooltip-mode -1)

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

;;; MEOW ---------------------------------------------------------------

(global-visual-line-mode)

;;; Theme and typefaces ---------------------------------------------------

(use-package doom-themes
  :ensure t)
  ;; doom-solarized-dark-theme.el lives in this directory as a local variant
  ;; of the packaged file.  `custom-theme-directory' is ~/.emacs.d and sits
  ;; on `custom-theme-load-path', so the local copy shadows the elpa one.
  ;;(load-theme 'doom-solarized-dark t))

;; Set faces *after* the theme: `load-theme' re-sets faces, so a font set
;; before it would be overwritten at startup.

;; frames created after startup (emacsclient, --daemon) do not inherit the two
;; calls above; `default-frame-alist' covers those.


(use-package ef-themes
  :ensure t)
  ;:config
  ;(load-theme 'ef-duo-dark 1))

(use-package au-themes
  :ensure t)
;  :config
;  (load-theme 'au-pluvia-day 1))


;; Local themes live here; keep this before `load-theme'.
(add-to-list 'custom-theme-load-path
             (expand-file-name "themes/" user-emacs-directory))

(load-theme 'honeydew t)


(set-face-attribute 'default nil
                    :family "OpenMono"
                    :height 130
                    :weight 'normal)

(set-face-attribute 'variable-pitch nil
                    :family "Optima"
                    :weight 'normal)

(add-to-list 'default-frame-alist '(font . "OpenMono-13"))

;;; Completion ------------------------------------------------------------
(use-package vertico
  :ensure t
  :config
  (vertico-mode 1))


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

;; Not about completion as such, but `consult-buffer` has no "File" source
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
                  \\setmainfont{Palatino}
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


;;; Dictation -------------------------------------------------------------
;; `dictation.el' sits beside this file; ~/.emacs.d is a symlink into the
;; dotfiles repo, so `user-emacs-directory' is the place to look for it.
(add-to-list 'load-path user-emacs-directory)
(require 'dictation)

;; The everyday case: one key, no menu.  It works in LaTeX buffers too, since
;; dictation arrives there as well.
(keymap-global-set "C-c d" #'dictation-pipeline)

(add-to-list 'dictation-spoken-markup '("org heading" . "\n\n* "))
(add-to-list 'dictation-spoken-markup '("org subheading" . "\n\n** "))
(add-to-list 'dictation-spoken-markup '("org bullet" . "\n- "))
(add-to-list 'dictation-spoken-markup '("high court" . "High Court "))
(add-to-list 'dictation-spoken-markup '("court" . "Court "))

;; The menu, for when the shape of the passage is not obvious: `C-.' on the
;; dictated region, then D.  (`fset' so that the symbol behaves as a prefix
;; map, the way embark does with its own sub-maps.)
(defvar-keymap dictation-actions-map
  :doc "Actions on a dictated region."
  "d" #'dictation-pipeline
  "c" #'dictation-italicise-cases
  "p" #'dictation-case-italics-preview
  "n" #'dictation-list)
(fset 'dictation-actions-map dictation-actions-map)
(with-eval-after-load 'embark
  (keymap-set embark-region-map "D" 'dictation-actions-map))


;;; Declared but not configured -------------------------------------------
;; Installed packages with no settings of their own yet.  They are listed so
;; that a rebuild of the elpa tree installs them and so that this file is a
;; full manifest: anything with real configuration gets its own block above.
(use-package calfw :ensure t :defer t)
(use-package calfw-org :ensure t
  :config
  (require 'calfw-org))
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

;;; Just quality of life stuff --------------------------------------------
					

(defun kj/kill-buffer ()
  (interactive)
  (kill-buffer (current-buffer)))

(defun kj/event ()
  (interactive)
  (let ((name (read-string "Enter Name: "))
	(date (org-read-date))
	(tag (read-string "Tag? "))
	(file "/Users/Shared/inbox.org"))
    (write-region
     (format "\n* %s :%s: \nSCHEDULED: <%s>" name tag date) nil file t)
    (message "Added %s on %s to %s" name date file)
    ))


(defun kj/new-project ()
  (interactive)
  (let ((name (read-string "Enter Name: "))
	(tag (read-string "Tag? ")))
    (make-directory (format "~/tax-kb/projects/%s" name))
    (write-region
     (format "* %s :%s:" name tag) nil (format "~/tax-kb/projects/%s/index.org" name) t)
    (find-file (format "~/tax-kb/projects/%s/index.org" name))))

  
(defun kj/fzf ()
  (interactive)
  (cd "/Users/Shared/")
  (fzf))
  
(keymap-global-set "C-c e" #'kj/event)
(keymap-global-set "M-SPC" #'execute-extended-command)
(keymap-global-set "C-c a" #'calfw-org-open-calendar)
(keymap-global-set "C-c w k" #'kill-buffer-and-window)
(keymap-global-set "C-x k" #'kj/kill-buffer)
(keymap-global-set "C-c w s" #'split-window-right)
(keymap-global-set "C-c w w" #'eww)
(keymap-global-set "C-c c" #'org-capture)
(keymap-global-set "C-d" #'delete-region)

;; Denote  -------------------------------------------------------------------

(use-package denote
  :ensure t
  :hook (dired-mode . denote-dired-mode)
  :bind
  (("C-c n n" . denote)
   ("C-c n r" . denote-rename-file)
   ("C-c n l" . denote-link)
   ("C-c n b" . denote-backlinks)
   ("C-c n d" . denote-dired)
   ("C-c n g" . denote-grep))
  :config
  (setq denote-directory (expand-file-name "/Users/Shared/LexRex"))

  ;; Automatically rename Denote buffers when opening them so that
  ;; instead of their long file name they have, for example, a literal
  ;; "[D]" followed by the file's title.  Read the docstring of
  ;; `denote-rename-buffer-format' for how to modify this.
  (denote-rename-buffer-mode 1))

;;; Dired --------------------------------------------------

(add-hook 'dired-mode-hook #'dired-hide-details-mode)



;;; Customize -------------------------------------------------------------
(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(citar-bibliography '("/Users/krishnajani/Documents/Libib.bib"))
 '(custom-safe-themes
   '("0d14991555e30c4e5719a6b4108b82eec529b4620663caafd6c61d69a7cb7824"
     "cc8e6619a14298073d987046081c541b8b3854a6446497bdc254c3fad065cc30"
     default))
 '(diary-file "~/.diary")
 '(elfeed-feeds
   '("https://www.youtube.com/feeds/videos.xml?channel_id=UC1tV5SjRyejRGeHAaMGYSsQ"))
 '(line-spacing '(0.12 . 0.12))
 '(olivetti-body-width 100)
 '(org-agenda-files '("/Users/Shared/inbox.org"))
 '(org-capture-templates
   '(("m" "Medical Law" entry (file "/Users/Shared/medical.org")
      "* %t\12")
     ("c" "Quick Capture to Org" plain
      (file "/Users/Shared/letterbox.org") "* ")
     ("t" "TODO" entry (file "/Users/Shared/inbox.org")
      "* TODO %^{Task Name} %^{Tag}g\12DEADLINE: %^{Deadline: }t")
     ("d" "Event" entry (file "/Users/Shared/inbox.org")
      "* %^{Event} %^{Tag}g\12SCHEDULED: %^{Scheduled}T")
     ("l" "Timelog" entry (file "/Users/Shared/letterbox.org")
      "* %t\12** %T")))
 '(org-cite-global-bibliography '("/Users/krishnajani/Documents/Libib.bib"))
 '(org-fold-core-style 'overlays)
 '(org-list-allow-alphabetical t)
 '(package-archives
   '(("gnu" . "https://elpa.gnu.org/packages/")
     ("nongnu" . "https://elpa.nongnu.org/nongnu/")
     ("melpa" . "https://melpa.org/packages/")))
 '(package-selected-packages
   '(anti-zenburn-theme au-themes auctex battery-notifier calfw calfw-org
			citar consult consult-denote denote
			doom-themes edit-server ef-themes elfeed
			elfeed-tube ellama elpher fzf ghostel go-mode
			gptel hyperbole kkp ledger-mode magit
			markdown-mode notmuch olivetti org-caldav
			org-modern org-pdftools pdf-tools pimacs
			pink-bliss-uwu-theme sexy-monochrome-theme
			simple-modeline theme-magic typst-ts-mode
			vertico vterm yasnippet))
 '(package-vc-selected-packages
   '((whisper :url "https://github.com/natrys/whisper.el" :branch
	      "master")))
 '(smtpmail-smtp-server "posteo.de")
 '(smtpmail-smtp-service 25))
;; Face colours are managed by the honeydew theme loaded above.  Font
;; attributes are set in the "Theme and typefaces" section.  Do not add a
;; Custom `default' face override here: it would replace the theme's colours.

(provide 'init)
;;; init.el ends here
