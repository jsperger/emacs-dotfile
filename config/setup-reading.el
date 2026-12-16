;;; config/setup-reading.el --- Reading tools -*- lexical-binding: t -*-

(use-package djvu)

(use-package nov
  :disabled
	:mode ("\\.epub\\'" . nov-mode)
	:hook (nov-mode . visual-line-mode)
	:config
;; Want this only in nov-mode with variable pitch font, not the right way to do        
;;	(setq-local visual-fill-column-width 60)
        (setopt nov-text-width t
                visual-fill-column-center-text t)
        )

(use-package pdf-tools
  :disabled
  :ensure (:build (:after elpaca-build-link my--pdf-tools-build-epdfinfo))
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :hook (pdf-view-mode . (lambda () (visual-fill-column-mode -1)))
  :init
  (setopt pdf-view-display-size 'fit-page
          pdf-view-resize-factor 1.1
          pdf-annot-activate-created-annotations t
          pdf-view-use-unicode-ligther nil
          )
)

(use-package emureader
  :mode (
         ("\\.pdf\\'" . emureader-mode)
         ("\\.epub\\'" . emureader-mode)
         )
  :config
  (setopt emureader-enlarge-factor 1.1
          emureader-shrink-factor .9
          )
  ;; blink-cursor-mode is global; skip starting a blink cycle in emureader buffers
  (defun my--blink-cursor-start@inhibit-in-emureader (&rest _)
    (derived-mode-p 'emureader-mode))
  (advice-add 'blink-cursor-start :before-until
              #'my--blink-cursor-start@inhibit-in-emureader)
  )

(use-package focus
  :config
  (add-to-list 'focus-mode-to-thing '(python-mode . paragraph))
  (add-to-list 'focus-mode-to-thing '(emureader-mode . paragraph))
  )

;; Structure and Interpretation of Computer Programs as info file
(use-package sicp)

;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; setup-reading.el ends here
