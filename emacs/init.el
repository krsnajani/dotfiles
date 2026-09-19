;; -*- lexical-binding: t; -*-

;; UI Elements
(tool-bar-mode -1)
(menu-bar-mode 1)
(scroll-bar-mode -1)

;; Allow Emacs to resize frame pixel-by-pixel (Required for tiling window managers)
(setq frame-resize-pixelwise t)
(setq default-frame-alist '((undecorated . t)))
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

(setq gptel-use-tools t)

(gptel-make-ollama "Ollama"
  :host "localhost:11434"
  :stream nil
  :models '(qwen3:8b))

(gptel-make-tool
 :name "add_to_org_agenda"
 :description "Create a new scheduled or deadline entry inside the active org-mode agenda file."
 :args '((:name "title" :type string :description "The summary description of the event or task")
         (:name "date" :type string :description "The target date in YYYY-MM-DD format")
         (:name "start_time" :type string :description "Start time in HH:MM format")
         (:name "end_time" :type string :description "End time in HH:MM format"))
 :function
 (lambda (title date start_time end_time)
   (let ((org-file (car org-agenda-files)))
     (if (and org-file (file-exists-p org-file))
         (with-current-buffer (find-file-noselect org-file)
           (goto-char (point-max))
           ;; Build a clean Org headline with a time range active timestamp
           (insert (concat "\n* TODO " title "\n"
                           "  <" date " " start_time "-" end_time ">\n"))
           (save-buffer)
           (format "Successfully scheduled '%s' for %s from %s to %s inside %s" 
                   title date start_time end_time org-file))
       "Error: No valid file found in org-agenda-files."))))



(gptel-make-tool
 :name "view_calendar_schedule"
 :description "Returns the user schedule layout from the Emacs diary or org agenda views."
 :args nil
 :function
 (lambda ()
   ;; Forces org-agenda to generate a text list of today's schedule items
   (with-temp-buffer
     (let ((org-agenda-sticky nil))
       (org-agenda-list 1) ; Generate 1-day agenda
       (buffer-string)))))



(setq org-agenda-files '("~/Documents/agenda.org"))


;; Latex Keybinds
;; Enable Abbrev Mode automatically when opening a LaTeX file in AUCTeX

(with-eval-after-load 'tex  ;; AUCTeX defines its core features in 'tex', not 'latex'
  
  ;; 1. INLINE EXPANSIONS (Abbrevs)
  ;; Type the shortcut followed by Space or Punctuation to expand
  (define-abbrev LaTeX-mode-abbrev-table "tbf" "\\textbf{}")
  (define-abbrev LaTeX-mode-abbrev-table "tit" "\\textit{}")
  (define-abbrev LaTeX-mode-abbrev-table "mit" "\\item")

  ;; 2. STRUCTURAL TEMPLATES (Skeletons)
  ;; Your Custom Main Document Template
  (define-skeleton latex-main-template
    "Inserts Krishna's custom xelatex template."
    nil
    "% Created " (format-time-string "%Y-%m-%d %a %H:%M") "\n"
    "% Intended LaTeX compiler: xelatex\n"
    "\\documentclass[12pt]{article}\n"
    "\\usepackage[utf8]{inputenc}\n"
    "\\usepackage[T1]{fontenc}\n"
    "\\usepackage{graphicx}\n"
    "\\usepackage{longtable}\n"
    "\\usepackage{wrapfig}\n"
    "\\usepackage[margin=1in]{geometry}\n"
    "\\usepackage{rotating}\n"
    "\\usepackage{setspace}\n"
    "\\onehalfspacing\n"
    "\\usepackage[normalem]{ulem}\n"
    "\\usepackage{amsmath}\n"
    "\\usepackage{amssymb}\n"
    "\\usepackage{capt-of}\n"
    "\\setcounter{secnumdepth}{4} % Tells LaTeX to number down to paragraphs\n"
    "\\setcounter{tocdepth}{4}  \n"
    "\\usepackage{hyperref}\n"
    "\\usepackage[style=oscola, backend=biber]{biblatex}\n"
    "\\addbibresource{/Users/krishnajani/Documents/Libib.bib}\n"
    "\\usepackage{csquotes}\n"
    "\\usepackage[british]{babel}\n"
    "\\setlength{\\parskip}{0.5\\baselineskip}\n"
    "\\author{Krishna Jani}\n"
    "\\date{\\today}\n"
    "\\title{" (skeleton-read "Document Title: ") "}\n\n"
    "\\begin{document}\n"
    "\\maketitle\n\n"
    _ "\n\n"
    "\\end{document}")

  ;; Enumerate List Template
  (define-skeleton latex-enumerate-template
    "Inserts an enumerate environment with a starting item."
    nil
    "\\begin{enumerate}\n"
    "  \\item " _ "\n"
    "\\end{enumerate}")

  ;; 3. KEYBINDINGS FOR SKELETONS
  ;; Maps the templates to AUCTeX's specific keymap
  (define-key LaTeX-mode-map (kbd "C-c t") 'latex-main-template)
  (define-key LaTeX-mode-map (kbd "C-c n") 'latex-enumerate-template))

(vertico-mode 1)


(if after-init-time
    (edit-server-start)
  (add-hook 'after-init-hook
            #'(lambda() (edit-server-start))))
(setq edit-server-new-frame-alist
      '((name . "Edit with Emacs FRAME")
        (top . 200)
        (left . 200)
        (width . 80)
        (height . 25)
        (minibuffer . t)
        (menu-bar-lines . t)
        (window-system . x)))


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
