;;; configure-org.el --- Org-mode and its children -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:

;; [[file:../its-lit.org::#configure-base-org-settings-and-major-mode-keybinds][Configure base org settings and major mode keybinds:1]]
(use-package org
  :commands (org-toggle-hidden-emphasis-markers)
  :init
  (setq org-directory "~/obsidian/org/"
        org-inbox-file (concat org-directory "inbox.org")
        org-default-notes-file org-inbox-file
        org-project-file (concat org-directory "projects.org")
        org-confirm-babel-evaluate nil
        )
  :config
  (setopt org-latex-bib-compiler "biber"
          org-latex-compiler "lualatex"
          org-babel-load-languages '((emacs-lisp . t)
                                     (R . t)
                                     (shell . t)
                                     )
          )

  (use-package oc
    :ensure nil
    :config
    (setq org-cite-export-processors '((latex biblatex)
                                       (t csl))
          org-cite-insert-processor 'basic
          org-cite-global-bibliography '("~/obsidian/obsidian-biblatex.bib")))

  (use-package org-indent
    :ensure nil)
  (use-package org-protocol
    :ensure nil
    )
  :general
  (despot-def org-mode-map
    "'"     'org-edit-special
    ","     'org-ctrl-c-ctrl-c
    "*"     'org-ctrl-c-star
    "-"     'org-ctrl-c-minus
    "#"     'org-update-statistics-cookies
    "RET"   'org-ctrl-c-ret
    "M-RET" 'org-meta-return
    "a"     'org-babel-tangle
;;;; ============================= Babel =============================  
    "b"     (cons "babel" (make-sparse-keymap))
    "ba"    'org-babel-sha1-hash
    "bb"    'org-babel-execute-buffer
    "bc"    'org-babel-check-src-block
    "bd"    'org-babel-demarcate-block
    "be"    'org-babel-execute-maybe
    "bf"    'org-babel-tangle-file
    "bg"    'org-babel-goto-named-src-block
    "bh"    'org-babel-describe-bindings
    "bi"    'org-babel-lob-ingest
    "bI"    'org-babel-view-src-block-info
    "bj"    'org-babel-insert-header-arg
    "bl"    'org-babel-load-in-session
    "bn"    'org-babel-next-src-block
    "bo"    'org-babel-open-src-block-result
    "bp"    'org-babel-previous-src-block
    "br"    'org-babel-goto-named-result
    "bs"    'org-babel-execute-subtree
    "bt"    'org-babel-tangle
    "bu"    'org-babel-goto-src-block-head
    "bv"    'org-babel-expand-src-block
    "bx"    'org-babel-do-key-sequence-in-edit-buffer
    "bz"    'org-babel-switch-to-session
    "e"     (cons "export" (make-sparse-keymap))
    "ee"    'org-export-dispatch
    "eb"    'org-beamer-export-to-pdf
    "el"    'org-latex-export-to-latex
    "ep"    'org-latex-export-to-pdf
    "i"     (cons "insert" (make-sparse-keymap))
    "ib"    'org-insert-structure-template
    "ic"    'org-cite-insert
    "id"    'org-insert-drawer
    "if"    'org-footnote-new
    "ih"    'org-insert-heading
    "iH"    'org-insert-heading-after-current
    "ii"    'org-id-get-create
    "iI"    'org-insert-item
    "il"    'org-insert-link
    "iL"    'org-insert-last-stored-link
    "in"    'org-add-note
    "ip"    'org-set-property
    "is"    'org-insert-subheading
    "it"    'org-set-tags-command
;;;; ============================= Tables =============================
    "t"     (cons "tables" (make-sparse-keymap))
    "ta"    'org-table-align
    "tb"    'org-table-blank-field
    "tc"    'org-table-convert
    "td"    (cons "delete" (make-sparse-keymap))
    "tdc"   'org-table-delete-column
    "tdr"   'org-table-kill-row
    "te"    'org-table-eval-formula
    "tE"    'org-table-export
    "tf"    'org-table-field-info
    "th"    'org-table-previous-field
    "tH"    'org-table-move-column-left
    "ti"    (cons "insert" (make-sparse-keymap))
    "tic"   'org-table-insert-column
    "tih"   'org-table-insert-hline
    "tiH"   'org-table-hline-and-move
    "tir"   'org-table-insert-row
    "tI"    'org-table-import
    "tj"    'org-table-next-row
    "tJ"    'org-table-move-row-down
    "tK"    'org-table-move-row-up
    "tl"    'org-table-next-field
    "tL"    'org-table-move-column-right
    "tn"    'org-table-create
    "tN"    'org-table-create-with-table.el
    "tp"    'org-plot/gnuplot
    "tr"    'org-table-recalculate
    "ts"    'org-table-sort-lines
    "tS"    'org-table-shrink
    "tt"    (cons "toggles" (make-sparse-keymap))
    "ttf"   'org-table-toggle-formula-debugger
    "tto"   'org-table-toggle-coordinate-overlays
    "tw"    'org-table-wrap-region
;;;; ============================= Toggle Settings =============================
    "T"     (cons "toggles" (make-sparse-keymap))
    "Tc"    'org-toggle-checkbox
    "Td"    'org-modern-indent-mode
    "TD"    'org-indent-mode
    "Te"    'org-toggle-pretty-entities
    "Ti"    'org-toggle-inline-images
    "Tl"    'org-toggle-link-display
    "Tm"    'org-toggle-hidden-emphasis-markers
    "Tt"    'org-show-todo-tree
    "Tx"    'org-latex-preview
;;;; ============================= Text markup =============================
    "x"     (cons "text" (make-sparse-keymap))
    "xb"    'org-bold
    "xc"    'org-code
    "xi"    'org-italic
    "xo"    'org-open-at-point
    "xr"    'org-clear
    "xs"    'org-strike-through
    "xu"    'org-underline
    "xv"    'org-verbatim)

  (general-def 'normal org-mode-map "RET" 'org-open-at-point)

  (tyrant-def
    "O"      (cons "Org" (make-sparse-keymap))
    "O/"     'org-occur-in-agenda-files
    "Oa"     'org-agenda
    "Oc"     'org-capture
    "OC"     (cons "clock" (make-sparse-keymap))
    "OCc"    'org-clock-cancel
    "OCg"    'org-clock-goto
    "OCi"    'org-clock-in-last
    "OCj"    'org-clock-jump-to-current-clock
    "OCo"    'org-clock-out
    "OCr"    'org-resolve-clocks
    "Od"     'open-org-default-notes-file
    "Ol"     'org-store-link
    "Op"     'open-org-project-file
    "Ot"     'org-transclusion-mode
    )
  )
;; Configure base org settings and major mode keybinds:1 ends here

;; [[file:../its-lit.org::Org mode visual mods][Org mode visual mods]]
(use-package org-modern
  :hook (org-mode . org-modern-mode)
  :config
  (set-face-attribute 'org-modern-symbol nil :family "Iosevka")
  (setopt  org-auto-align-tags nil
           org-tags-column 0
           org-special-ctrl-a/e t
           org-insert-heading-respect-content t
           org-hide-emphasis-markers t
           org-pretty-entities t
           org-ellipsis "…")
  )

(use-package org-link-beautify
  :hook (elpaca-after-init . org-link-beautify-mode)
  :config
  (setopt org-link-beautify-async-preview t
          org-element-use-cache t
          )
)
;; Org mode visual mods ends here

;; [[file:../its-lit.org::#configure-org-functional-add-ons][Configure org functional add-ons:1]]
(use-package org-make-toc
  :after org
  :hook org-mode
  :config (setopt org-make-toc-insert-custom-ids t)
  )

(use-package org-transclusion
  :after org
  :general
  (despot-def org-mode-map
    "l" 'org-transclusion-add
    "L"     (cons "transclusion" (make-sparse-keymap))
    "L TAB" 'org-cycle
    "Ld" 'org-transclusion-remove
    "LD" 'org-transclusion-detach
    "Lj" 'org-transclusion-demote-subtree
    "Lk" 'org-transclusion-promote-subtree
    "Lm" 'org-transclusion-move-to-source
    "Ls" 'org-transclusion-live-sync-start
    "Lr" 'org-transclusion-refresh
    "Lo" 'org-transclusion-open-source
    )
  )
;; Configure org functional add-ons:1 ends here

;; [[file:../its-lit.org::#org-todoist][org-todoist:1]]
(use-package org-todoist
  :disabled
  :ensure (:host github
                 :repo "lillenne/org-todoist"
                 :branch "main"
                 )
  :init  (setq org-todoist-api-token (my--get-authinfo-token "api.todoist.com"))
  :config (setopt org-todoist-api-token (my--get-authinfo-token "api.todoist.com"))
  :general (tyrant-def "aT" 'org-todoist-dispatch)
  )
;; org-todoist:1 ends here

;; [[file:../its-lit.org::#configure-org-node][Configure Org-node:1]]
(use-package org-mem
  :init
  (setq org-mem-watch-dirs '("~/obsidian/org/node/")
        org-mem-do-look-everywhere nil)
  :config
  (setopt org-mem-do-sync-with-org-id t
          )
  (org-mem-updater-mode)
  )

(use-package org-node
  :after org-mem
  :init
  (setq org-node-seq-defs
        (list
       ;; All notes in creation order, 
       ;; according to the timestamps in their :CREATED: property.
       (org-node-seq-def-on-any-sort-by-property
        "a" "All notes by property :CREATED:" "CREATED")       
        (org-node-seq-def-on-filepath-sort-by-basename
          "d" "Dailies" "~/obsidian/org/node/daily/" nil t)
       (let ((m-def (org-node-seq-def-on-filepath-sort-by-basename
                     "m" "Meetings" "~/obsidian/org/node/meetings/" nil t)))
         (plist-put (cdr m-def) :prompter
                    (lambda (key)
                      (let ((date (let ((org-node-seq-that-marks-calendar key))
                                    (org-read-date))))
                        (concat "Meeting " date))))
         m-def)

       (let ((p-def (org-node-seq-def-on-filepath-sort-by-basename
                     "p" "Painting log" "~/obsidian/org/node/painting-log/" nil t)))
         (plist-put (cdr p-def) :prompter
                    (lambda (key)
                      (let ((date (let ((org-node-seq-that-marks-calendar key))
                                    (org-read-date))))
                        (concat "Painting " date))))
         p-def)
       ))
  :config
  ;; Hide spurious "No files found" message, see org-mem issue #48
  (let ((inhibit-message t))
    (org-node-cache-mode))
  (org-node-seq-mode) 
  ;; (defun my--org-node-create-lit-note ()
  ;;   "Create a literature note with a citation key."
  ;;   (interactive)
  ;;   (let ((key (if (fboundp 'org-cite-read-key)
  ;;                  (org-cite-read-key)
  ;;                (read-string "Citekey (@key): ")))
  ;;         (title (read-string "Title: ")))
  ;;     (unless (string-prefix-p "@" key)
  ;;       (setq key (concat "@" key)))
  ;;     (org-node-create title (org-id-new))
  ;;     (org-node-add-refs key)))
  :general
  (tyrant-def
    "n"      (cons "node" (make-sparse-keymap))
    "nf" 'org-node-find
    "ni" 'org-node-insert-link
    "nb" 'org-node-context-dwim
    "nd" 'org-node-insert-into-related
    "ng" 'org-node-grep
;;    "nl" 'my--org-node-create-lit-note
    "nn" 'org-node-nodeify-entry
    "ns" 'org-node-seq-dispatch
    "nS" 'org-node-insert-transclusion-as-subtree
    "nw" 'org-node-refile
    "nr" 'org-node-visit-random
    "nt" 'org-node-insert-transclusion
    "nu" 'org-node-insert-raw-link
    ;; citar-org-node commands
    "na" 'citar-org-node-add-refs
    "no" 'citar-org-node-open-resource
    )
  (despot-def (org-mode-map)
    :major-modes 'org-mode
    "n"      (cons "node" (make-sparse-keymap))
    "nf" 'org-node-find
    "ni" 'org-node-insert-link
    "nb" 'org-node-context-dwim
    "nd" 'org-node-insert-into-related
    "ng" 'org-node-grep
    "nn" 'org-node-nodeify-entry
    "ns" 'org-node-seq-dispatch
    "nS" 'org-node-insert-transclusion-as-subtree
    "nw" 'org-node-refile
    "nr" 'org-node-visit-random
    "nt" 'org-node-insert-transclusion
    "nu" 'org-node-insert-raw-link
    )
  )

(use-package citar-org-node
  :disabled
  :after (:any citar org-node)
  :config
  (citar-org-node-mode 1)
  )
;; Configure Org-node:1 ends here

;; [[file:../its-lit.org::#configure-additional-org-exporters][Configure additional org exporters:1]]
(use-package org-re-reveal
  :init (setq org-re-reveal-root "~/code/js-reveal")
  :general (despot-def org-mode-map
             "ee"    'org-export-dispatch
             "er"    'org-re-reveal-export-to-html
             "eR"   'org-re-reveal-export-to-html-and-browse
             "et"   'org-re-reveal-export-current-subtree
             )
  )

(use-package oer-reveal
  ;; bundle with org-re-reveal, reveal js, plugins
  :disabled)
;; Configure additional org exporters:1 ends here

;; [[file:../its-lit.org::#add-additional-ways-to-export-from-org-to-other-formats][Add additional ways to export from org to other formats:1]]
(use-package ox-pandoc
  :after org
  :hook (org-mode . org-pandoc-startup-check))

(use-package ob-mermaid
  :after org)
;; Add additional ways to export from org to other formats:1 ends here

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; configure-org.el ends here
