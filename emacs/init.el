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


(add-to-list 'default-frame-alist '(background-color . "honeydew"))


(setq org-agenda-files '("~/Documents/agenda.org"))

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
                    :family "SF Mono" 
                    :height 120 
                    :weight 'normal)

;; 2. Set the font for all future frames (Crucial for emacsclient / daemon)
(add-to-list 'default-frame-alist '(font . "SF Mono-12"))


;; To add Org files directly to HyRolo so they're searchable, customize this 
;; variable:.
(setq hyrolo-file-list '("~/Documents/HOME.org"))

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
 '(package-selected-packages
   '(auctex citar consult edit-server ellama elpher gptel hyperbole magit
	    vertico)))
(custom-set-faces
 ;; custom-set-faces was added by Custom.
 ;; If you edit it by hand, you could mess it up, so be careful.
 ;; Your init file should contain only one such instance.
 ;; If there is more than one, they won't work right.
 )
