;;; writing-in-emacs.el --- Writing tools configuration -*- lexical-binding: t -*-

;; [[file:../its-lit.org::organizing writing projects][organizing writing projects]]
(use-package binder
  :disabled
  :general
  (tyrant-def
    "t;" 'binder-toggle-sidebar
    "t'"  'binder-reveal-in-sidebar
    "[" 'binder-previous
    "]" 'binder-next
    )
  )
;; organizing writing projects ends here

;; [[file:../its-lit.org::#markdown-mode][Markdown mode:1]]
(use-package markdown-mode
  ;; Each entry is prepended to `auto-mode-alist', so the README rule goes last
  :mode (("\\.[Mm][Dd]\\'" . markdown-mode)
         ("[Rr][Ee][Aa][Dd][Mm][Ee]\\.[Mm][Dd]\\'" . gfm-mode))
  :init (setq markdown-command "multimarkdown")
  :config
  (setopt markdown-fontify-code-blocks-natively t)
  :general
  (despot-def markdown-mode-map
    :major-modes '(markdown-mode markdown-ts-mode)
    "RET"   'markdown-do
    "M-RET" 'markdown-insert-list-item
    "{"     'markdown-backward-paragraph
    "}"     'markdown-forward-paragraph
    "]"     'markdown-complete
    ">"     'markdown-indent-region
    "<"     'markdown-outdent-region
    "-"     'markdown-insert-hr
    "c"     (cons "command" (make-sparse-keymap))
    "c]"    'markdown-complete-buffer
    "cc"    'markdown-check-refs
    "ce"    'markdown-export
    "cm"    'markdown-other-window
    "cn"    'markdown-cleanup-list-numbers
    "co"    'markdown-open
    "cp"    'markdown-preview
    "cv"    'markdown-export-and-preview
    "cw"    'markdown-kill-ring-save
    "f"     'markdown-follow-thing-at-point
    "h"     (cons "header" (make-sparse-keymap))
    "hi"    'markdown-insert-header-dwim
    "hI"    'markdown-insert-header-setext-dwim
    "h1"    'markdown-insert-header-atx-1
    "h2"    'markdown-insert-header-atx-2
    "h3"    'markdown-insert-header-atx-3
    "h4"    'markdown-insert-header-atx-4
    "h5"    'markdown-insert-header-atx-5
    "h6"    'markdown-insert-header-atx-6
    "h!"    'markdown-insert-header-setext-1
    "h@"    'markdown-insert-header-setext-2
    "i"     (cons "insert" (make-sparse-keymap))
    "if"    'markdown-insert-footnote
    "ii"    'markdown-insert-image
    "il"    'markdown-insert-link
    "iw"    'markdown-insert-wiki-link
    "iu"    'markdown-insert-uri
    "k"     'markdown-kill-thing-at-point
    "N"     'markdown-next-link
    "l"     (cons "lists" (make-sparse-keymap))
    "li"    'markdown-insert-list-item
    "P"     'markdown-previous-link
    "t"     (cons "table" (make-sparse-keymap))
    "tp"    'markdown-table-move-row-up
    "tn"    'markdown-table-move-row-down
    "tf"    'markdown-table-move-column-right
    "tb"    'markdown-table-move-column-left
    "tr"    'markdown-table-insert-row
    "tR"    'markdown-table-delete-row
    "tc"    'markdown-table-insert-column
    "tC"    'markdown-table-delete-column
    "ts"    'markdown-table-sort-lines
    "td"    'markdown-table-convert-region
    "tt"    'markdown-table-transpose
    "T"     (cons "toggles" (make-sparse-keymap))
    "Ti"    'markdown-toggle-inline-images
    "Tl"    'markdown-toggle-url-hiding
    "Tm"    'markdown-toggle-markup-hiding
    "Tt"    'markdown-toggle-gfm-checkbox
    "Tw"    'markdown-toggle-wiki-links
    "x"     (cons "text" (make-sparse-keymap))
    "xb"    'markdown-insert-bold
    "xB"    'markdown-insert-gfm-checkbox
    "xc"    'markdown-insert-code
    "xC"    'markdown-insert-gfm-code-block
    "xi"    'markdown-insert-italic
    "xk"    'markdown-insert-kbd
    "xp"    'markdown-insert-pre
    "xq"    'markdown-insert-blockquote
    "xs"    'markdown-insert-strike-through
    "xQ"    'markdown-blockquote-region
    "xP"    'markdown-pre-region)

  (general-def '(normal insert) markdown-mode-map
    "M-h"      'markdown-promote
    "M-j"      'markdown-move-down
    "M-k"      'markdown-move-up
    "M-l"      'markdown-demote)
  )


;; Preview github-flavored markdown
(use-package grip-mode
  :hook (gfm-mode)
  :custom
  (grip-command 'go-grip "Use go-grip to avoid using github API for rendering")
  (grip-preview-in-webkit t "Use embedded webkit to preview")
  :config
  (let ((credential (auth-source-user-and-password "api.github.com")))
  (setopt grip-github-user (car credential)
        grip-github-password (cadr credential)))
  )

;; math rendering
(use-package latex-to-svg-for-markdown
  :hook (markdown-mode . latex-to-svg-for-markdown-mode)
  :custom
  (latex-to-svg-backend-latex-program "dvilualatex"
                                      "LuaLaTeX with DVI output, which the dvisvgm pipeline needs")
  (latex-to-svg-backend-preamble-packages
   "\\usepackage{unicode-math}
\\setmainfont{IBM Plex Sans}
\\setmathfont{IBM Plex Math}"
   "OpenType math fonts and Unicode math input; sans to match markdown text")
  ;; TL2026 bug: dumping a .fmt on top of dvilualatex.fmt crashes in
  ;; lua-uni-stage-tables.lua:141 (expl3's pre_dump re-serializes the
  ;; deserialized Unicode tables). Re-enable once a dump succeeds.
  (latex-to-svg-backend-precompile nil
                                   "Format dumps fail under TeX Live 2026 LuaLaTeX")
  )
;; Markdown mode:1 ends here

;; [[file:../its-lit.org::auctex][auctex]]
(use-package auctex
  :mode ("\\.[Tt][Ee][Xx]\\'" . LaTeX-mode)
  :init (setq TeX-auto-save t
              TeX-parse-self t
              )
  :config (setopt TeX-master nil
                  TeX-engine 'luatex)
  )

(use-package citar
  :custom
  (citar-bibliography '("~/obsidian/obsidian-biblatex.bib"))
  :hook
  (LaTeX-mode . citar-capf-setup)
  (org-mode . citar-capf-setup)
  )
;; auctex ends here

;; [[file:../its-lit.org::#bibliography-management][Bibliography management:1]]
(use-package bibtex
  :ensure nil
  )

(use-package ebib
  :config
  (setopt ebib-preload-bib-files '("~/obsidian/obsidian-biblatex.bib"))
	:general
  (tyrant-def "d" 'ebib)
  )

;; Bibliography management:1 ends here

;; [[file:../its-lit.org::#write-browser-text-from-emacs][Write browser text from Emacs:1]]
(use-package atomic-chrome
  :config
  (atomic-chrome-start-server)
  )
;; Write browser text from Emacs:1 ends here

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; writing-in-emacs.el ends here
