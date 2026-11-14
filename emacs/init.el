;; Environment for GUI launches -------------------------------------------  -*- lexical-binding: t; -*-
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

; UI Elements 
(tool-bar-mode -1)
(menu-bar-mode 1)
(scroll-bar-mode -1)

;; Allow Emacs to resize frame pixel-by-pixel (Required for tiling window managers)
;;Package.el
(require 'package)

;; Add third-party package repositories
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/" ) t)
(add-to-list 'package-archives '("nongnu" . "https://nongnu.org" ) t)

;; Initialize the package system
(package-initialize)

;; Fetch the package list from archives if not already done
(unless package-archive-contents
  (package-refresh-contents))

(setq org-caldav-calendars
      '((:url "http://archlinux:8084/cal.php/calendars/krishna"
         :calendar-id "default"
         :files ("/Users/Shared/inbox.org")
         :inbox "/Users/Shared/inbox.org")))

(setq org-icalendar-timezone "Asia/Kolkata")


;; 4. Ensure Org  items (VTODO) are included in the sync
(setq org-icalendar-include-todo 'all)
(setq org-caldav-sync-todo t)


(load-theme 'doom-solarized-dark 1)

(with-eval-after-load 'ox-latex
  ;; 1. Set XeLaTeX as the default compiler
  (setq org-latex-compiler "xelatex")

  ;; 2. Set default author name
  (setq org-export-with-author t)
  (setq org-latex-default-author "Krishna Jani")

  ;; 3. Register your custom article class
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



(add-hook 'org-mode-hook #'org-modern-mode)
(add-hook 'org-mode-hook #'org-indent-mode)
(add-hook 'org-mode-hook #'flyspell-mode)     ; Enables spell checking
(add-hook 'org-mode-hook #'visual-line-mode)


(setq org-agenda-files '("/Users/Shared/agenda.org"))


(gptel-make-openai "OpenRouter"               ;Any name you want
  :host "openrouter.ai"
  :endpoint "/api/v1/chat/completions"
  :stream t
  :key "REDACTED-OPENROUTER-KEY" ;can be a function that returns the key
  :models '(openai/gpt-3.5-turbo
            mistralai/mixtral-8x7b-instruct
	    deepseek/deepseek-v4.1-flash
            meta-llama/codellama-34b-instruct
            codellama/codellama-70b-instruct
            google/palm-2-codechat-bison-32k
            google/gemini-pro))



(use-package tex
  :ensure auctex
  :defer t
  :config
  (setq TeX-auto-save t)
  (setq TeX-parse-self t)
  (setq-default TeX-master nil) ; Prompt for master file in multi-file docs
  
  ;; Enable RefTeX globally for citation and cross-reference management
  (add-hook 'LaTeX-mode-hook 'turn-on-reftex)
  (setq reftex-plug-into-AUCTeX t)

  ;; Enable Flyspell for on-the-fly spell checking
  (add-hook 'LaTeX-mode-hook 'flyspell-mode)
  
  ;; Enable math support shortcuts (e.g., ` followed by a character)
  (add-hook 'LaTeX-mode-hook 'LaTeX-math-mode))


(vertico-mode 1)

;; 1. Set the font for the current session (Normal GUI boot)
(set-face-attribute 'default nil 
                    :family "Noto Sans Mono" 
                    :height 120 
                    :weight 'normal)

(set-face-attribute 'variable-pitch nil 
                    :family "Times New Roman" 
                    :height 120 
                    :weight 'normal)


;; 2. Set the font for all future frames (Crucial for emacsclient / daemon)
(add-to-list 'default-frame-alist '(font . "Noto Sans Mono-12"))


;; To add Org files directly to HyRolo so they're searchable, customize this 
;; variable:.
(setq hyrolo-file-list '("/Users/Shared/HOME.org"))

;; You'll probably need to set the face for HyRolo's word highlighting. I chose
;; purple with an underline:
(setq hyrolo-highlight-face '(:background "SystemWindowText" :foreground "purple1" :underline t))

;; The below prevents HyRolo from seeing Org's *bold* markup as a heading when 
;; it happens at the start of a line
(setq hyrolo-entry-regexp "^\\*+ ")

;; To stop HyRolo inserting the date at the end of your Org entries when you
;; visit them from HyRolo to make edits, add this after you load Hyperbole 
;; in your init:
(remove-hook 'hyrolo-edit-hook #'hyrolo-set-date)

;; To stop HyRolo adding the date at the end of your Org entries when you
;; Add a record, add this after you load Hypervole in your init:
(remove-hook 'hyrolo-add-hook #'hyrolo-set-date)

;; Both of the above remove dates across the board when adding and editing
;; though, which may not be what you want. I generally don't want edit 
;; dates, so I'm fine turning them off. YMMV.

(custom-set-variables
 ;; custom-set-variables was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 '(citar-bibliography '("/Users/krishnajani/Documents/Libib.bib"))
 '(olivetti-body-width 100)
 '(org-agenda-files '("/Users/Shared/inbox.org"))
 '(org-cite-global-bibliography '("/Users/krishnajani/Documents/Libib.bib"))
 '(org-list-allow-alphabetical t)
 '(package-selected-packages
   '(auctex calfw calfw-org citar consult doom-themes edit-server ellama
	    elpher fzf gptel hyperbole magit markdown-mode olivetti
	    org-caldav org-modern org-pdftools pdf-tools
	    pink-bliss-uwu-theme theme-magic typst-ts-mode vertico
	    vterm yasnippet)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
