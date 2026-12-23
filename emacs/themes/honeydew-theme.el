;;; honeydew-theme.el --- Accessible honeydew light theme -*- lexical-binding: t; -*-

;; Version: 1.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: faces, accessibility

;;; Commentary:
;; A cohesive light theme built around Emacs's honeydew colour, #F0FFF0.
;; Load it with:
;;
;;   (add-to-list 'custom-theme-load-path "/directory/containing/this/file")
;;   (load-theme 'honeydew t)
;;
;; WCAG 2.2 reference points used in the design:
;;   * SC 1.4.3: 4.5:1 for normal text and 3:1 for large text.
;;   * SC 1.4.11: 3:1 for meaningful UI indicators and boundaries.
;;   * SC 1.4.1: color is supplemented by weight, slant, underlines or boxes.
;;
;; Every explicit normal-text foreground/background pair in this file meets
;; 4.5:1.  Core text colours on honeydew range from 5.78:1 to 15.37:1.
;; Borders and selection/search indicators meet 3:1 against their adjacent
;; colours.  These are sRGB ratios; terminal colour quantization and
;; third-party faces that override this theme can produce different results.
;;
;; The optional `hl-line' wash is intentionally subtle and should not be the
;; sole way to convey essential status.  Selection, the current isearch match,
;; focus-like boxes and other essential states use stronger indicators.
;; Arbitrary foreground/background combinations chosen by an application (for
;; example, raw ANSI escape sequences) are outside a theme's control.

;;; Code:

(deftheme honeydew
  "A cohesive honeydew light theme with WCAG 2.2 AA-conscious contrast.")

(let ((bg             "#F0FFF0")  ; honeydew
      (fg             "#17251D")  ; 15.37:1 on bg
      (fg-alt         "#3E5146")  ;  8.20:1 on bg
      (muted          "#53675A")  ;  5.87:1 on bg; comments/secondary text
      (surface        "#E8F5EC")  ; subtle mint surface
      (inactive       "#DCE9DF")
      (border         "#6B8073")  ; graphical use: 4.09:1 on bg
      (dark           "#173F32")
      (accent         "#096B4E")  ;  6.29:1 on bg
      (green          "#1F6F43")  ;  5.94:1 on bg
      (blue           "#175CD3")  ;  5.78:1 on bg
      (purple         "#6A3D9A")  ;  7.38:1 on bg
      (teal           "#00636B")  ;  6.76:1 on bg
      (red            "#A43535")  ;  6.46:1 on bg
      (brown          "#7A4D00")  ;  7.02:1 on bg; accessible "yellow"
      (orange         "#8A4B0F")  ;  6.55:1 on bg
      (selection      "#285C4B")
      (selection-fg   "#F7FFF8")  ;  7.57:1 on selection
      (search-fg      "#FFF8E7")  ;  6.86:1 on brown
      (green-bg       "#DDF3E4")  ; green on green-bg: 5.28:1
      (red-bg         "#FBE4E4")  ; red on red-bg: 5.52:1
      (blue-bg        "#CFE3FF")  ; blue on blue-bg: 4.59:1
      (yellow-bg      "#FFE29A")  ; brown on yellow-bg: 5.74:1
      (tooltip-bg     "#FFF4CE")
      (refine-green   "#B7DFC4")
      (refine-red     "#F2C4C4"))

  (custom-theme-set-faces
   'honeydew

   ;; Fundamental faces and frame chrome.
   `(default ((t (:background ,bg :foreground ,fg))))
   `(bold ((t (:weight bold))))
   `(italic ((t (:slant italic))))
   `(bold-italic ((t (:weight bold :slant italic))))
   `(underline ((t (:underline t))))
   `(cursor ((t (:background ,accent :foreground ,bg))))
   `(fringe ((t (:background ,surface :foreground ,muted))))
   `(border ((t (:background ,border))))
   `(internal-border ((t (:background ,border))))
   `(child-frame-border ((t (:background ,border))))
   `(vertical-border ((t (:foreground ,border))))
   `(window-divider ((t (:foreground ,border))))
   `(window-divider-first-pixel ((t (:foreground ,border))))
   `(window-divider-last-pixel ((t (:foreground ,border))))
   `(scroll-bar ((t (:background ,surface :foreground ,border))))
   `(menu ((t (:background ,surface :foreground ,fg))))
   `(menu-select ((t (:background ,selection :foreground ,selection-fg))))

   ;; Line numbers, modeline, tabs and minibuffer.
   `(line-number ((t (:background ,surface :foreground ,muted))))
   `(line-number-current-line ((t (:inherit line-number :foreground ,accent :weight bold))))
   `(line-number-major-tick ((t (:inherit line-number :foreground ,fg-alt))))
   `(line-number-minor-tick ((t (:inherit line-number :foreground ,muted))))
   `(mode-line ((t (:background ,dark :foreground ,bg
                                 :box (:line-width 1 :color ,dark)))))
   `(mode-line-inactive ((t (:background ,inactive :foreground ,fg-alt
                                         :box (:line-width 1 :color ,border)))))
   `(mode-line-buffer-id ((t (:weight bold))))
   `(mode-line-emphasis ((t (:weight bold))))
   `(mode-line-highlight ((t (:weight bold :underline t))))
   `(header-line ((t (:background ,surface :foreground ,fg
                                  :box (:line-width 1 :color ,border)))))
   `(minibuffer-prompt ((t (:foreground ,accent :weight bold))))
   `(tab-line ((t (:background ,surface :foreground ,fg-alt
                               :box (:line-width 1 :color ,border)))))
   `(tab-line-tab ((t (:background ,surface :foreground ,fg
                                   :box (:line-width 1 :color ,border)))))
   `(tab-line-tab-current ((t (:background ,dark :foreground ,bg :weight bold))))
   `(tab-line-tab-inactive ((t (:background ,inactive :foreground ,fg-alt
                                            :box (:line-width 1 :color ,border)))))
   `(tab-line-highlight ((t (:background ,selection :foreground ,selection-fg))))

   ;; Selection, search and general messaging.  Essential states have strong
   ;; contrast; color is not their only cue.
   `(highlight ((t (:background ,selection :foreground ,selection-fg))))
   `(hl-line ((t (:background ,surface :extend t))))
   `(region ((t (:background ,selection :foreground ,selection-fg :extend t))))
   `(secondary-selection ((t (:background ,blue-bg :foreground ,blue
                                          :box (:line-width 1 :color ,blue)
                                          :extend t))))
   `(isearch ((t (:background ,brown :foreground ,search-fg :weight bold))))
   `(isearch-lazy ((t (:background ,yellow-bg :foreground ,fg
                                   :box (:line-width 1 :color ,brown)))))
   `(lazy-highlight ((t (:inherit isearch-lazy))))
   `(isearch-fail ((t (:background ,red-bg :foreground ,red
                                   :weight bold :underline t))))
   `(query-replace ((t (:inherit isearch))))
   `(match ((t (:background ,yellow-bg :foreground ,fg
                            :weight bold :underline t))))
   `(shadow ((t (:foreground ,muted))))
   `(success ((t (:foreground ,green :weight bold))))
   `(warning ((t (:foreground ,brown :weight bold))))
   `(error ((t (:foreground ,red :weight bold :underline t))))
   `(link ((t (:foreground ,blue :underline t))))
   `(link-visited ((t (:foreground ,purple :underline t))))
   `(tooltip ((t (:background ,tooltip-bg :foreground ,fg
                              :box (:line-width 1 :color ,brown)))))
   `(popup-face ((t (:inherit tooltip))))
   `(popup-tip-face ((t (:inherit tooltip))))
   `(popup-menu-mouse-face ((t (:background ,selection :foreground ,selection-fg))))
   `(popup-menu-selection-face ((t (:background ,selection :foreground ,selection-fg))))
   `(trailing-whitespace ((t (:background ,red-bg :foreground ,red :underline t))))
   `(escape-glyph ((t (:foreground ,red :weight bold))))
   `(homoglyph ((t (:background ,red-bg :foreground ,red :underline t))))
   `(nobreak-space ((t (:background ,surface :foreground ,purple :underline t))))
   `(nobreak-hyphen ((t (:background ,surface :foreground ,purple :underline t))))
   `(show-paren-match ((t (:background ,green-bg :foreground ,green
                                       :weight bold
                                       :box (:line-width 1 :color ,green)))))
   `(show-paren-mismatch ((t (:background ,red-bg :foreground ,red
                                          :weight bold :underline t
                                          :box (:line-width 1 :color ,red)))))
   `(which-func ((t (:foreground ,accent :weight bold))))

   ;; Syntax highlighting.  All these foregrounds also pass on `surface',
   ;; so enabling hl-line does not make comments or syntax colors fail.
   `(font-lock-comment-face ((t (:foreground ,muted :slant italic))))
   `(font-lock-comment-delimiter-face ((t (:inherit font-lock-comment-face))))
   `(font-lock-doc-face ((t (:foreground ,fg-alt :slant italic))))
   `(font-lock-doc-markup-face ((t (:inherit font-lock-doc-face :underline t))))
   `(font-lock-keyword-face ((t (:foreground ,purple :weight bold))))
   `(font-lock-builtin-face ((t (:foreground ,teal))))
   `(font-lock-function-name-face ((t (:foreground ,blue :weight bold))))
   `(font-lock-variable-name-face ((t (:foreground ,fg-alt))))
   `(font-lock-variable-use-face ((t (:inherit font-lock-variable-name-face))))
   `(font-lock-constant-face ((t (:foreground ,brown :weight bold))))
   `(font-lock-type-face ((t (:foreground ,teal :weight bold))))
   `(font-lock-string-face ((t (:foreground ,green))))
   `(font-lock-preprocessor-face ((t (:foreground ,orange :weight bold))))
   `(font-lock-negation-char-face ((t (:foreground ,red :weight bold))))
   `(font-lock-warning-face ((t (:foreground ,red :weight bold :underline t))))
   `(font-lock-regexp-grouping-backslash ((t (:foreground ,red :weight bold))))
   `(font-lock-regexp-grouping-construct ((t (:foreground ,purple :weight bold))))
   `(font-lock-misc-punctuation-face ((t (:foreground ,fg-alt))))
   `(font-lock-operator-face ((t (:foreground ,fg-alt))))
   `(font-lock-number-face ((t (:inherit font-lock-constant-face))))
   `(font-lock-property-name-face ((t (:inherit font-lock-variable-name-face))))
   `(font-lock-property-use-face ((t (:inherit font-lock-variable-name-face))))
   `(font-lock-bracket-face ((t (:foreground ,fg-alt))))
   `(font-lock-delimiter-face ((t (:foreground ,fg-alt))))
   `(font-lock-escape-face ((t (:foreground ,red :weight bold))))

   ;; Outline and Org.  TODO/DONE also retain their text labels and boxes.
   `(outline-1 ((t (:foreground ,accent :weight bold))))
   `(outline-2 ((t (:foreground ,blue :weight bold))))
   `(outline-3 ((t (:foreground ,purple :weight bold))))
   `(outline-4 ((t (:foreground ,teal :weight bold))))
   `(outline-5 ((t (:foreground ,brown :weight bold))))
   `(outline-6 ((t (:foreground ,green :weight bold))))
   `(outline-7 ((t (:foreground ,red :weight bold))))
   `(outline-8 ((t (:foreground ,fg-alt :weight bold))))
   `(org-level-1 ((t (:inherit outline-1))))
   `(org-level-2 ((t (:inherit outline-2))))
   `(org-level-3 ((t (:inherit outline-3))))
   `(org-level-4 ((t (:inherit outline-4))))
   `(org-level-5 ((t (:inherit outline-5))))
   `(org-level-6 ((t (:inherit outline-6))))
   `(org-level-7 ((t (:inherit outline-7))))
   `(org-level-8 ((t (:inherit outline-8))))
   `(org-special-keyword ((t (:foreground ,muted :weight bold))))
   `(org-done ((t (:foreground ,green :weight bold
                               :box (:line-width 1 :color ,green)))))
   `(org-todo ((t (:foreground ,red :weight bold
                               :box (:line-width 1 :color ,red)))))
   `(org-headline-done ((t (:foreground ,muted :weight bold :strike-through t))))
   `(org-checkbox ((t (:foreground ,fg-alt :weight bold))))
   `(org-tag ((t (:foreground ,muted))))
   `(org-date ((t (:foreground ,teal :underline t))))
   `(org-link ((t (:inherit link))))
   `(org-code ((t (:background ,surface :foreground ,purple))))
   `(org-verbatim ((t (:background ,surface :foreground ,teal))))
   `(org-block ((t (:background ,surface :foreground ,fg :extend t))))
   `(org-block-begin-line ((t (:background ,surface :foreground ,muted :extend t))))
   `(org-table ((t (:foreground ,fg))))
   `(org-formula ((t (:foreground ,purple :weight bold))))
   `(org-priority ((t (:foreground ,purple :weight bold))))
   `(org-footnote ((t (:foreground ,blue :underline t))))
   `(org-target ((t (:foreground ,blue :underline t))))
   `(org-statistics ((t (:foreground ,fg-alt))))
   `(org-macro ((t (:foreground ,muted))))
   `(org-latex-and-related ((t (:foreground ,purple))))
   `(org-list-dt ((t (:foreground ,purple :weight bold))))
   `(org-agenda-structure ((t (:foreground ,accent :weight bold))))
   `(org-agenda-date ((t (:foreground ,blue :weight bold))))
   `(org-agenda-date-today ((t (:foreground ,accent :weight bold :underline t))))
   `(org-agenda-date-weekend ((t (:foreground ,purple :weight bold))))
   `(org-scheduled ((t (:foreground ,fg-alt))))
   `(org-scheduled-today ((t (:foreground ,green))))
   `(org-scheduled-previously ((t (:foreground ,brown))))
   `(org-upcoming-deadline ((t (:foreground ,brown))))
   `(org-deadline-override ((t (:foreground ,red :weight bold))))
   `(org-time-grid ((t (:foreground ,muted))))
   `(org-column ((t (:background ,surface :foreground ,fg))))
   `(org-column-title ((t (:background ,surface :foreground ,fg
                                       :weight bold :underline t))))

   ;; Markdown.
   `(markdown-header-face ((t (:weight bold))))
   `(markdown-header-face-1 ((t (:inherit outline-1))))
   `(markdown-header-face-2 ((t (:inherit outline-2))))
   `(markdown-header-face-3 ((t (:inherit outline-3))))
   `(markdown-header-face-4 ((t (:inherit outline-4))))
   `(markdown-header-face-5 ((t (:inherit outline-5))))
   `(markdown-header-face-6 ((t (:inherit outline-6))))
   `(markdown-header-delimiter-face ((t (:foreground ,muted))))
   `(markdown-bold-face ((t (:weight bold))))
   `(markdown-italic-face ((t (:slant italic))))
   `(markdown-strike-through-face ((t (:foreground ,muted :strike-through t))))
   `(markdown-code-face ((t (:background ,surface :foreground ,purple))))
   `(markdown-inline-code-face ((t (:inherit markdown-code-face))))
   `(markdown-pre-face ((t (:background ,surface :foreground ,fg :extend t))))
   `(markdown-blockquote-face ((t (:foreground ,fg-alt :slant italic))))
   `(markdown-link-face ((t (:foreground ,blue :underline t))))
   `(markdown-url-face ((t (:foreground ,muted :underline t))))
   `(markdown-reference-face ((t (:foreground ,fg-alt))))
   `(markdown-list-face ((t (:foreground ,fg))))
   `(markdown-table-face ((t (:foreground ,fg))))
   `(markdown-markup-face ((t (:foreground ,muted))))
   `(markdown-metadata-key-face ((t (:foreground ,purple :weight bold))))
   `(markdown-metadata-value-face ((t (:foreground ,fg-alt))))
   `(markdown-missing-link-face ((t (:foreground ,red :weight bold :underline t))))
   `(markdown-language-keyword-face ((t (:foreground ,purple :weight bold))))
   `(markdown-language-info-face ((t (:foreground ,muted :slant italic))))

   ;; Diff and Magit.  Added/removed lines retain their textual diff markers;
   ;; refined changes additionally use weight rather than color alone.
   `(diff-header ((t (:background ,surface :foreground ,purple :weight bold :extend t))))
   `(diff-file-header ((t (:background ,surface :foreground ,blue :weight bold :extend t))))
   `(diff-hunk-header ((t (:background ,surface :foreground ,teal :weight bold :extend t))))
   `(diff-function ((t (:background ,surface :foreground ,fg-alt :slant italic :extend t))))
   `(diff-context ((t (:foreground ,fg-alt))))
   `(diff-none ((t (:foreground ,fg))))
   `(diff-added ((t (:background ,green-bg :foreground ,green :extend t))))
   `(diff-removed ((t (:background ,red-bg :foreground ,red :extend t))))
   `(diff-changed ((t (:background ,yellow-bg :foreground ,brown :extend t))))
   `(diff-refine-added ((t (:background ,refine-green :foreground ,fg :weight bold :extend t))))
   `(diff-refine-removed ((t (:background ,refine-red :foreground ,fg :weight bold :extend t))))
   `(diff-refine-changed ((t (:background ,yellow-bg :foreground ,fg :weight bold :extend t))))
   `(diff-indicator-added ((t (:background ,green-bg :foreground ,green :weight bold))))
   `(diff-indicator-removed ((t (:background ,red-bg :foreground ,red :weight bold))))
   `(diff-indicator-changed ((t (:background ,yellow-bg :foreground ,brown :weight bold))))
   `(magit-section-heading ((t (:foreground ,accent :weight bold))))
   `(magit-section-title ((t (:inherit magit-section-heading))))
   `(magit-section-highlight ((t (:background ,surface :extend t))))
   `(magit-diff-added ((t (:inherit diff-added))))
   `(magit-diff-removed ((t (:inherit diff-removed))))
   `(magit-diff-context ((t (:inherit diff-context))))
   `(magit-diff-added-highlight ((t (:inherit diff-added :weight bold))))
   `(magit-diff-removed-highlight ((t (:inherit diff-removed :weight bold))))
   `(magit-diff-context-highlight ((t (:inherit diff-context :background ,surface :weight bold))))
   `(magit-diff-file-heading ((t (:inherit diff-file-header))))
   `(magit-diff-file-heading-highlight ((t (:inherit diff-file-header
                                                     :box (:line-width 1 :color ,blue)))))
   `(magit-diff-file-heading-selection ((t (:inherit region))))
   `(magit-diff-hunk-heading ((t (:inherit diff-hunk-header))))
   `(magit-diff-hunk-heading-highlight ((t (:inherit diff-hunk-header
                                                     :box (:line-width 1 :color ,teal)))))
   `(magit-diff-hunk-heading-selection ((t (:inherit region))))
   `(magit-diff-lines-heading ((t (:background ,brown :foreground ,search-fg))))
   `(magit-diff-lines-boundary ((t (:background ,yellow-bg :foreground ,brown))))
   `(magit-branch-local ((t (:foreground ,blue))))
   `(magit-branch-remote ((t (:foreground ,purple))))
   `(magit-branch-head ((t (:foreground ,accent :weight bold))))
   `(magit-branch-current ((t (:foreground ,green :weight bold))))
   `(magit-tag ((t (:foreground ,brown))))
   `(magit-hash ((t (:foreground ,muted))))
   `(magit-sequence-head ((t (:foreground ,blue :weight bold))))
   `(magit-sequence-done ((t (:foreground ,green))))
   `(magit-sequence-drop ((t (:foreground ,red))))
   `(magit-sequence-stop ((t (:foreground ,brown))))
   `(magit-sequence-onto ((t (:foreground ,purple))))
   `(magit-sequence-pick ((t (:foreground ,brown))))
   `(magit-sequence-reword ((t (:foreground ,purple))))
   `(magit-sequence-edit ((t (:foreground ,brown))))
   `(magit-sequence-squash ((t (:foreground ,purple))))
   `(magit-sequence-fixup ((t (:foreground ,brown))))
   `(magit-sequence-merge ((t (:foreground ,blue))))
   `(magit-sequence-unmerged ((t (:foreground ,red))))
   `(magit-bisect-good ((t (:foreground ,green :weight bold))))
   `(magit-bisect-bad ((t (:foreground ,red :weight bold))))
   `(magit-bisect-skip ((t (:foreground ,brown :weight bold))))
   `(magit-signature-good ((t (:foreground ,green :weight bold))))
   `(magit-signature-bad ((t (:foreground ,red :weight bold))))
   `(magit-signature-error ((t (:foreground ,red :weight bold))))
   `(magit-signature-untrusted ((t (:foreground ,brown :weight bold))))
   `(magit-signature-unknown ((t (:foreground ,muted))))
   `(magit-blame-heading ((t (:background ,surface :foreground ,fg-alt))))
   `(magit-blame-summary ((t (:foreground ,fg-alt))))
   `(magit-blame-date ((t (:foreground ,muted))))
   `(magit-blame-name ((t (:foreground ,blue))))
   `(magit-popup-heading ((t (:foreground ,accent :weight bold))))
   `(magit-popup-key ((t (:foreground ,blue :weight bold))))
   `(magit-popup-argument ((t (:foreground ,teal))))
   `(magit-popup-disabled-argument ((t (:foreground ,muted :strike-through t))))
   `(magit-popup-option-value ((t (:foreground ,purple))))

   ;; Completion and discovery UIs.  Selected rows use a light surface and
   ;; a strong accent outline, so nested match and annotation faces keep
   ;; readable foregrounds.  Ordinary text regions remain dark green.
   `(company-tooltip ((t (:background ,surface :foreground ,fg
                                      :box (:line-width 1 :color ,border)))))
   `(company-tooltip-selection ((t (:background ,surface :foreground ,fg
                                                :box (:line-width 1 :color ,accent)
                                                :extend t))))
   `(company-tooltip-common ((t (:weight bold :underline t))))
   `(company-tooltip-common-selection ((t (:inherit company-tooltip-selection
                                                    :weight bold :underline t))))
   `(company-tooltip-annotation ((t (:foreground ,fg-alt))))
   `(company-tooltip-annotation-selection ((t (:foreground ,muted))))
   `(company-tooltip-search ((t (:inherit isearch))))
   `(company-tooltip-search-selection ((t (:inherit company-tooltip-selection
                                                    :weight bold :underline t))))
   `(company-scrollbar-bg ((t (:background ,surface))))
   `(company-scrollbar-fg ((t (:background ,border))))
   `(corfu-default ((t (:inherit company-tooltip))))
   `(corfu-current ((t (:inherit company-tooltip-selection))))
   `(corfu-bar ((t (:background ,border))))
   `(corfu-border ((t (:background ,border))))
   `(corfu-annotations ((t (:foreground ,fg-alt))))
   `(corfu-deprecated ((t (:foreground ,muted :strike-through t))))
   `(vertico-current ((t (:background ,surface :foreground ,fg
                                      :box (:line-width 1 :color ,accent)
                                      :extend t))))
   `(vertico-group-title ((t (:foreground ,muted :weight bold))))
   `(vertico-multiline ((t (:underline t))))
   `(completions-common-part ((t (:weight bold :underline t))))
   `(completions-annotations ((t (:foreground ,muted :slant italic))))
   ;; Current Orderless uses four numbered faces.  Their colours pass on
   ;; both honeydew and the light completion-selection surface.  Retain the
   ;; singular face for older Orderless versions.
   `(orderless-match-face-0 ((t (:foreground ,blue :weight bold :underline t))))
   `(orderless-match-face-1 ((t (:foreground ,purple :weight bold :underline t))))
   `(orderless-match-face-2 ((t (:foreground ,teal :weight bold :underline t))))
   `(orderless-match-face-3 ((t (:foreground ,brown :weight bold :underline t))))
   `(orderless-match-face ((t (:weight bold :underline t))))
   `(which-key-key-face ((t (:foreground ,blue :weight bold))))
   `(which-key-group-description-face ((t (:foreground ,purple :weight bold))))
   `(which-key-command-description-face ((t (:foreground ,fg))))
   `(which-key-local-map-description-face ((t (:foreground ,teal))))
   `(which-key-note-face ((t (:foreground ,muted :slant italic))))
   `(which-key-separator-face ((t (:foreground ,muted))))
   `(which-key-highlighted-command-face ((t (:inherit vertico-current))))
   `(ivy-current-match ((t (:background ,surface :foreground ,fg
                                        :box (:line-width 1 :color ,accent)
                                        :extend t))))
   `(ivy-minibuffer-match-face-1 ((t (:weight bold :underline t))))
   `(ivy-minibuffer-match-face-2 ((t (:weight bold))))
   `(ivy-minibuffer-match-face-3 ((t (:underline t))))
   `(ivy-minibuffer-match-face-4 ((t (:weight bold :underline t))))
   `(ivy-confirm-face ((t (:foreground ,green :weight bold))))
   `(ivy-match-required-face ((t (:foreground ,red :weight bold))))
   `(ivy-cursor-face ((t (:background ,accent :foreground ,bg))))
   `(ivy-modified-buffer ((t (:foreground ,brown))))
   `(ivy-remote ((t (:foreground ,teal))))
   `(ivy-virtual ((t (:foreground ,muted :slant italic))))

   ;; ANSI/terminal foregrounds, mapped to colors readable on honeydew.
   `(term-color-black ((t (:foreground ,fg))))
   `(term-color-red ((t (:foreground ,red))))
   `(term-color-green ((t (:foreground ,green))))
   `(term-color-yellow ((t (:foreground ,brown))))
   `(term-color-blue ((t (:foreground ,blue))))
   `(term-color-magenta ((t (:foreground ,purple))))
   `(term-color-cyan ((t (:foreground ,teal))))
   `(term-color-white ((t (:foreground ,fg-alt)))))

  (custom-theme-set-variables
   'honeydew
   `(ansi-color-names-vector [,fg ,red ,green ,brown ,blue ,purple ,teal ,fg-alt])))

(provide-theme 'honeydew)

;;; honeydew-theme.el ends here
