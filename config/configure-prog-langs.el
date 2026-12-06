;;; configure-prog-langs.el --- lang-specific -*- lexical-binding: t -*-
;;; Commentary:
;; Configuration that's programming language specific
;; So LSP config doesn't live here
;;; Code:


;; [[file:../its-lit.org::#lisp-like-languages][Lisp-like languages:1]]
;;;; ========================= Lisp languages ==========================
(use-package slime
	:hook (elisp-mode . slime-mode)
  :config
	(setopt inferior-lisp-program "sbcl")
	(add-hook 'slime-mode-hook (setq-local lsp-bridge-mode -1))
  :general
  (despot-def (slime-mode-map)
    :major-modes 'slime-mode
    "b" 'slime-eval-buffer
    "c" 'slime-compile-defun
    "k" 'slime-compile-and-load-file
    "f"  'ad-Advice-slime-eval-defun
    "r" 'slime-eval-region
    )
  )

(use-package elisp-mode
  :ensure nil
  :config
  (despot-def :keymaps '(emacs-lisp-mode-map lisp-interaction-mode-map)
    "'"  'ielm
    "c"  (cons "compile" (make-sparse-keymap))
    "cc" 'emacs-lisp-byte-compile
    "e"  (cons "eval" (make-sparse-keymap))
    "eb" 'eval-buffer
    "ee" 'eval-last-sexp
    "er" 'eval-region
    "ef" 'eval-defun
    "t"  (cons "tests" (make-sparse-keymap))
    "tb" 'ert-run-tests-buffer
    "tq" 'ert)
  )

(use-package racket-mode
  :mode ("\\.rkt\\'" . racket-mode)
	)
;; Lisp-like languages:1 ends here

;; [[file:../its-lit.org::#python-configuration][Python configuration:1]]
;;;; ============================== Python ==============================
(use-package uv-mode
  :hook ((python-mode python-ts-mode) . uv-mode-auto-activate-hook)
  )

(use-package jupyter-ascending
  :hook (python-mode . (lambda ()
                         (when (and buffer-file-name
                                    (string-match-p "\\.sync\\.py\\'" buffer-file-name))
                           (jupyter-ascending-mode 1))))
  :general (despot-def (python-mode-map)
             :major-modes '(python-mode python-ts-mode)
             "ck" 'jupyter-ascending-execute-line
             "ca" 'jupyter-ascending-execute-all
             "cn" 'jupyter-ascending-next-cell
             "cp" 'jupyter-ascending-previous-cell
             "ct" 'jupyter-ascending-cycle-cell-type
             "c'" 'jupyter-ascending-edit-markdown-cell
             )
  )
;; Python configuration:1 ends here

;; [[file:../its-lit.org::#r-programming][R programming:1]]
(use-package ess
  :mode ("\\.[rR]\\'" . R-mode)
;;  :hook (inferior-ess-r-mode . (lsp-bridge-mode acm-mode))
  :init
  (setq ess-set-style t
        comint-scroll-to-bottom-on-input t
        comint-scroll-to-bottom-on-output t
        ess-indent-offset 2)
  (add-hook 'inferior-ess-mode-hook
            (lambda ()
              (add-to-list 'mode-line-process '(:eval (nth ess--busy-count ess-busy-strings)))))
  :custom
  (inferior-R-args "--no-save")
  (ess-indent-offset 2)
  (ess-own-style-list '(
                        (ess-indent-offset . 2)
                        (ess-offset-arguments . prev-call)
                        (ess-offset-arguments-newline . prev-line)
                        (ess-offset-block . prev-line)
                        (ess-offset-continued . straight)
                        (ess-align-nested-calls "ifelse")
                        (ess-align-arguments-in-calls "function[ 	]*(")
                        (ess-align-continuations-in-calls . t)
                        (ess-align-blocks control-flow)
                        (ess-indent-from-lhs arguments fun-decl-opening)
                        (ess-indent-from-chain-start . t)
                        (ess-indent-with-fancy-comments . nil))
                      )
  (ess-style 'OWN)
  :config (setopt  ess-ido-flex-matching nil
                   ess-use-R-completion nil
                   ess-use-company nil
                   ess-use-flymake nil
                   ess-use-ido nil
                   ess-indent-offset 2
                   ess-own-style-list '(
                        (ess-indent-offset . 2)
                        (ess-offset-arguments . prev-call)
                        (ess-offset-arguments-newline . prev-line)
                        (ess-offset-block . prev-line)
                        (ess-offset-continued . straight)
                        (ess-align-nested-calls "ifelse")
                        (ess-align-arguments-in-calls "function[ 	]*(")
                        (ess-align-continuations-in-calls . t)
                        (ess-align-blocks control-flow)
                        (ess-indent-from-lhs arguments fun-decl-opening)
                        (ess-indent-from-chain-start . t)
                        (ess-indent-with-fancy-comments . nil)
                        )
                   ess-style 'OWN
                   )
   (with-eval-after-load 'evil
    (evil-set-initial-state 'ess-r-help-mode 'normal)
     ;; Map Enter/Return to evaluate the line in Evil's insert state
     (evil-define-key 'insert inferior-ess-mode-map (kbd "RET") #'inferior-ess-send-input)
     (evil-define-key 'insert inferior-ess-mode-map (kbd "<return>") #'inferior-ess-send-input)
    )
   
  :general
  (despot-def (ess-r-mode-map)
    :major-modes '(ess-r-mode R-mode)
    "b" 'ess-eval-buffer
    "c" 'ess-eval-region-or-function-or-paragraph
    "TAB" 'ess-install-library
    "f" 'ess-eval-function
    "F" 'air-format
    "r" 'run-ess-r
    "v" 'oc-set-ess-offset
    )
  )

(use-package essgd
  :after ess
	:general
	(despot-def (inferior-ess-r-mode-map)
		:major-modes 'inferior-ess-r-mode
		"g" 'essgd-start)
  :config
  (add-hook 'inferior-ess-r-mode-hook #'essgd-start)
	)

(use-package poly-R
  :mode ("\\.[Rr][mM][dD]\\'" . poly-markdown+R-mode)
  )

(use-package quarto-mode
  :ensure (quarto-mode :type git
                      :host github
                      :repo "jsperger/quarto-emacs"
                      )
  :mode ("\\.[qQ][mM][dD]\\'" . poly-quarto-mode)
  
)
;; R programming:1 ends here

;; [[file:../its-lit.org::#rust-programming][Rust programming:1]]
(use-package rust-mode
	:mode ("\\.rs\\'" . rust-mode)
  :general
  (despot-def (rust-mode-map)
    :major-modes '(rust-ts-mode rust-mode)
    "c"            'rust-compile
		"k" 'rust-check
		"t" 'rust-test
		"r" 'rust-run
		"F" 'rust-format-buffer)
	)

(use-package cargo-mode
  :hook (rust-mode . cargo-minor-mode)
  :config  (setopt compilation-scroll-output t
                   rust-format-on-save t)
  :general (despot-def (rust-mode-map)
             :major-modes '(rust-mode rust-ts-mode)
             "e" 'cargo-mode-execute-task
             "t" 'cargo-mode-test
             "l" 'cargo-mode-last-command
             "b" 'cargo-mode-build
             "o" 'cargo-mode-test-current-buffer
             "f" 'cargo-mode-test-current-test
             )
  )
;; Rust programming:1 ends here

;; [[file:../its-lit.org::#swift-programming][Swift programming:1]]
(use-package swift-mode
	:mode ("\\.swift\\'" . swift-mode)
  :general
  (despot-def (swift-mode-map)
    :major-modes '(swift-mode)
    "c" 'swift-mode:build-swift-module
		"k" 'swift-mode:debug-swift-module
		"r" 'run-swift
    )
	)
;; Swift programming:1 ends here

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; configure-prog-langs.el ends here
