;;; configure-utilities.el --- editor add-ons -*- lexical-binding: t -*-
;;; Commentary:
;;; Code:


;;;; ========================= Utility packages ========================

;; [[file:../its-lit.org::comment tools][comment tools]]
(use-package banner-comment
  :config  (setopt banner-comment-width 68)
  :general  (tyrant-def "ab" 'banner-comment)
  )
;; comment tools ends here

;; [[file:../its-lit.org::open here utilities][open here utilities]]
(use-package reveal-in-folder
  :general (tyrant-def "bf" 'reveal-in-folder))

(use-package terminal-here
  :init (setq terminal-here-mac-terminal-command 'ghostty)
  :general
  (tyrant-def "'" '("terminal here" . terminal-here-launch)
    "p '" '("terminal project root" . terminal-here-project-launch)
    )
  )
;; open here utilities ends here

;; [[file:../its-lit.org::dwim shell commands][dwim shell commands]]
(use-package dwim-shell-command
  :general (tyrant-def "fm" 'dwim-shell-commands-rename-all)
  )
;; dwim shell commands ends here

;; [[file:../its-lit.org::#utilities-for-interact-with-the-operating-system][Utilities for interact with the operating system:3]]
(when IS-MAC 
  (use-package appine
    :ensure (appine
             :host github
             :repo "chaoswork/appine")
    :commands appine
    )
  )
;; Utilities for interact with the operating system:3 ends here

;; [[file:../its-lit.org::#buffer-management-and-saving][Buffer management and saving:1]]
(use-package buffer-guardian
  :custom
  ;; When non-nil, include remote files in the auto-save process
  (buffer-guardian-inhibit-saving-remote-files t)

  ;; When non-nil, buffers visiting nonexistent files are not saved
  (buffer-guardian-inhibit-saving-nonexistent-files nil)

  ;; Save the buffer even if the window change results in the same buffer
  (buffer-guardian-save-on-same-buffer-window-change t)

  ;; Non-nil to enable verbose mode to log when a buffer is automatically saved
  (buffer-guardian-verbose nil)

  ;; Pre-save all package-managed buffers before native save commands run
  ;; Advise `save-some-buffers' to use `buffer-guardian' logic.
  ;; When non-nil and `buffer-guardian-mode' is active, this intercepts
  ;; `save-some-buffers' to silently pre-save package-managed buffers before
  ;; allowing the native command to run normally.
  (buffer-guardian-override-save-some-buffers nil)

  ;; Save all buffers after N seconds of user idle time. (Disabled by default)
  ;; (buffer-guardian-save-all-buffers-idle 30)

  ;; Save all buffers every N seconds. (Disabled by default)
  ;; (buffer-guardian-save-all-buffers-interval (* 60 30))

  :init
  (buffer-guardian-mode 1)
  )
;; Buffer management and saving:1 ends here

;; [[file:../its-lit.org::#scratch-buffer-utilities][Scratch buffer utilities:1]]
;; Conveniently create scratches in the same mode as the current file
(use-package scratch
  :general (tyrant-def "bS" 'scratch))
;; Scratch buffer utilities:1 ends here

;; [[file:../its-lit.org::#search-utilities][Search utilities:1]]
(use-package rg
  :config (when (and IS-MAC (daemonp)) (setopt rg-executable "/opt/homebrew/bin/rg"))
  :general (tyrant-def   "fr" 'rg
                         "fR" 'rg-menu
             )
	)
;; Search utilities:1 ends here

;; [[file:../its-lit.org::#terminal-configuration][Terminal configuration:1]]
(use-package ghostel
  :ensure (:build (:after elpaca-build-link my--ghostel-download-module))
  :init (setq ghostel-module-auto-install nil)
  :general (tyrant-def "av" 'ghostel
             "aV" 'ghostel-other
             )
  )

(use-package evil-ghostel
  :after (ghostel evil)
  :hook (ghostel-mode . evil-ghostel-mode)
  )

;; Terminal configuration:1 ends here

;; [[file:../its-lit.org::#data-format-modes][Data format modes:1]]
;;;; ======================= Data file format modes ======================

(use-package csv-mode
  :mode ("\\.[cC][sS][vV]\\'" . csv-mode)
  :config
  (add-hook 'csv-mode-hook 'csv-guess-set-separator)
	(add-hook 'csv-mode-hook (lambda () (visual-fill-column-mode -1)))

:general
  (despot-def csv-mode-map
    "s" 'csv-sort-fields
    "n" 'csv-sort-numeric-fields
    "r" 'csv-reverse-region
    "k" 'csv-kill-fields
    "y" 'csv-yank-fields
    "a" 'csv-align-fields
    "A" 'csv-align-mode
    "u" 'csv-unalign-fields
    "t" 'csv-transpose
    )
  )
;; Data format modes:1 ends here


;;;; ================= Modify core editor functionality ================

;; [[file:../its-lit.org::#smooth-scrolling][Smooth scrolling:1]]
(use-package ultra-scroll
  :ensure (ultra-scroll :type git :host github :repo "jdtsmith/ultra-scroll")
  :init  (setq scroll-conservatively 50
               scroll-margin 0) 
  :config (ultra-scroll-mode 1)
  )
;; Smooth scrolling:1 ends here

;; [[file:../its-lit.org::#setup-help-and-documentation-viewers][Setup help and documentation viewers:1]]
(use-package helpful
  :config
  (setq helpful-max-buffers 3
        helpful-switch-buffer-function #'my--helpful-reuse-window)

  (with-eval-after-load 'ibuffer
    (add-to-list 'ibuffer-help-buffer-modes 'helpful-mode))
  :general
  ([remap describe-command]  'helpful-command
   [remap describe-function] 'helpful-callable
   [remap describe-key]      'helpful-key
   [remap describe-symbol]   'helpful-symbol
   [remap describe-variable] 'helpful-variable))
;; Setup help and documentation viewers:1 ends here

;; [[file:../its-lit.org::#configuring-how-undo-works][Configuring how undo works:1]]
(use-package undo-fu
  :config (setopt evil-undo-system 'undo-fu)
  )

(use-package undo-fu-session
  :custom (undo-fu-session-global-mode t)
  )
;; Configuring how undo works:1 ends here

;; [[file:../its-lit.org::#windowing][Windowing:1]]
(use-package winum
  :hook (elpaca-after-init . winum-mode)
  :init
  (with-eval-after-load 'which-key
    (push '((nil . "winum-select-window-[1-9]") . t) which-key-replacement-alist)
    (push '((nil . "my--buffer-to-window-[1-9]") . t) which-key-replacement-alist))
  :config
  (setq winum-auto-assign-0-to-minibuffer t
        winum-auto-setup-mode-line t
        winum-scope 'frame-local)

  (dotimes (i 9)
    (let ((n (+ i 1)))
      (eval `(defun ,(intern (format "my--buffer-to-window-%s" n)) (&optional arg)
               ,(format "Move buffer to the window with number %i." n)
               (interactive "P")
               (if arg
                   (my--move-buffer-to-window ,n t)
                 (my--swap-buffers-to-window ,n t))))))
  :general
  (tyrant-def
    "1"  '("window 1..9" . winum-select-window-1)
    "2"  'winum-select-window-2
    "3"  'winum-select-window-3
    "4"  'winum-select-window-4
    "5"  'winum-select-window-5
    "6"  'winum-select-window-6
    "7"  'winum-select-window-7
    "8"  'winum-select-window-8
    "9"  'winum-select-window-9
    "b1" '("Move buffer to window 1..9" . my--buffer-to-window-1)
    "b2" 'my--buffer-to-window-2
    "b3" 'my--buffer-to-window-3
    "b4" 'my--buffer-to-window-4
    "b5" 'my--buffer-to-window-5
    "b6" 'my--buffer-to-window-6
    "b7" 'my--buffer-to-window-7
    "b8" 'my--buffer-to-window-8
    "b9" 'my--buffer-to-window-9)
  )
;; Windowing:1 ends here

;; [[file:../its-lit.org::#outline-and-fold-text][Outline and fold text:1]]
(use-package outline-indent
  :commands outline-indent-minor-mode
  :hook ((python-mode python-ts-mode yaml-mode yaml-ts-mode) . outline-indent-minor-mode)
  :custom
  (outline-indent-ellipsis " ▼ ")
  :general
  (tyrant-def
    "to" 'outline-indent-minor-mode
    "o"  (cons "outline" (make-sparse-keymap))
    "oa" '("all open" . outline-indent-open-folds)
    "oA" '("all closed" . outline-indent-close-folds)
    "ob" 'bicycle-cycle
    "oB" 'bicycle-cycle-global
    "oc" 'outline-indent-close-fold
    "oj" 'outline-forward-same-level
    "ok" 'outline-backward-same-level
    "oh" 'hs-minor-mode
    "oo" 'outline-indent-open-fold
    "oO" 'outline-minor-mode
    "or" 'outline-indent-open-fold-rec
    "ot" 'bicycle-cycle
    "oT" 'bicycle-cycle-global
    "oz" 'TeX-fold-mode)
  )

(use-package kirigami
  :config
  (define-key evil-normal-state-map "zo" 'kirigami-open-fold)
  (define-key evil-normal-state-map "zO" 'kirigami-open-fold-rec)
  (define-key evil-normal-state-map "zc" 'kirigami-close-fold)
  (define-key evil-normal-state-map "za" 'kirigami-toggle-fold)
  (define-key evil-normal-state-map "zr" 'kirigami-open-folds)
  (define-key evil-normal-state-map "zm" 'kirigami-close-folds)
  )
;; Outline and fold text:1 ends here

;; [[file:../its-lit.org::#spell-check-with-jinx][Spell check with jinx:1]]
(use-package jinx
  :after evil
  :hook (text-mode . jinx-mode)
  :config
  (add-to-list 'jinx-exclude-regexps '(t "\\cc"))
  (add-to-list 'jinx-exclude-regexps '(LaTeX-mode "\\s*\\input{[^}]+}\\s*"))

  (add-to-list 'jinx-camel-modes 'R-mode)
  (add-to-list 'jinx-camel-modes 'ess-r-mode)

  (with-eval-after-load 'vertico-multiform
    (add-to-list 'vertico-multiform-categories '(jinx grid (vertico-grid-annotate . 20))))
  (with-eval-after-load 'evil
    (evil-define-motion my--evil-prev-jinx-error (count)
      "Go to the COUNT'th spelling mistake preceding point."
      :jump t (jinx-previous (or count 1)))
    (evil-define-motion my--evil-next-jinx-error (count)
      "Go to the COUNT'th spelling mistake after point."
      :jump t (jinx-next (or count 1))))
  :general([remap ispell-word] 'jinx-correct-word
           [remap evil-prev-flyspell-error] 'my--evil-prev-jinx-error
           [remap evil-next-flyspell-error] 'my--evil-next-jinx-error)
  )

;; Spell check with jinx:1 ends here

;; [[file:../its-lit.org::#text-snippet-insertion-and-collections][Text snippet insertion and collections:1]]
;;;; ========================== Text snippets ==========================
(use-package tempel
  ;; agent-shell-mode derives from comint-mode, so it needs its own entry
  :hook ((text-mode prog-mode agent-shell-mode) . my--tempel-setup-capf)
  :init
  (setq tempel-trigger-prefix "<"
        tempel-path "~/.emacs.d/etc/templates/*.eld")
  :config
  (defun my--tempel-setup-capf ()
    (setq-local completion-at-point-functions
                (cons #'tempel-complete
                      completion-at-point-functions)))

  (defun my--tempel-hippie-try-expand (old)
    "Integrate with hippie expand. Just put this function in `hippie-expand-try-functions-list'." 
    (if (not old)
        (tempel-expand t)
      (undo 1)))

  (add-to-list 'hippie-expand-try-functions-list #'my--tempel-hippie-try-expand t)
	)

(use-package tempel-collection
  :after tempel)

(use-package yasnippet
;;	:hook ((text-mode prog-mode) . yas-minor-mode)
	:config
	(setopt yas-global-mode t)
	)

(use-package yasnippet-snippets
	:after yasnippet)
;; Text snippet insertion and collections:1 ends here

;; [[file:../its-lit.org::non-evil text editing][non-evil text editing]]
(use-package surround
  :general
  (tyrant-def
		"Si" 'surround-insert
		"Sd" 'surround-kill
		"Sr" 'surround-replace)
	)

(use-package unfill
	:general
	(general-def '(normal visual) text-mode-map
		"g=" 'unfill-region
		"g+" 'unfill-paragraph
		"t+" 'unfill-toggle)
	)
;; non-evil text editing ends here

;; [[file:../its-lit.org::#group-buffers-by-project][Group buffers by project:1]]
(use-package perspective
  :general
  (tyrant-def
;;    "P"       (cons "Perspective" perspective-prefix-map)
		"P" (cons "Perspective" (make-sparse-keymap))
    "Pa" 'persp-add-buffer
    "PA" 'persp-set-buffer ; Add buffer to current perspective, rm from all others
    "Pb" 'persp-list-buffers
    "Pd" 'persp-kill
    "Pg" 'persp-add-buffer-to-frame-global
    "Pi" 'persp-import ; Import a given perspective from another frame.
    "Pk" 'persp-remove-buffer
    "Pm" 'persp-merge ; Temporarily merge buffers from one persp into another
    "Pn" 'persp-next
    "Pp" 'persp-prev
    "Pr" 'persp-rename
    "Ps" 'persp-switch
    "Pu" 'persp-unmerge
    "PS" 'persp-state-save ; Save all perspectives in all frames to a file
    "PL" 'persp-state-load ; Load all perspectives from a file
    )
 
  :config
  (setopt persp-mode-prefix-key (kbd "C-M-p"))
  (consult-customize consult-source-buffer :hidden t :default nil)
  (add-to-list 'consult-buffer-sources persp-consult-source)
  (persp-mode)
  )
;; Group buffers by project:1 ends here

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; configure-utilities.el ends here
