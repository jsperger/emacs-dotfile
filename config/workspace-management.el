;;; workspace-management.el --- Workspace configuration -*- lexical-binding: t -*-

(use-package tabspaces
  :after consult
  :hook (tab-bar-mode . tabspaces-mode) 
  :commands (tabspaces-switch-or-create-workspace
             tabspaces-open-or-create-project-and-workspace)
  :custom
  ;; Leave nil: consult-buffer is isolated via `consult-buffer-list-function',
  ;; and t would clobber the global switch-to-buffer -> consult-buffer remap.
  (tabspaces-use-filtered-buffers-as-default nil)
  (tabspaces-default-tab "Default")
  (tabspaces-remove-to-default t)
  (tabspaces-include-buffers '("*scratch*"))
  (tabspaces-initialize-project-with-todo t)
  (tabspaces-todo-file-name "project-todo.org")
  ;; sessions
  (tabspaces-session t)
  (tabspaces-session-auto-restore nil)
  (tab-bar-new-tab-choice "*scratch*")
	:config
	;; Isolate consult by workspace/tab; narrow with "o" for other tabs.
	(defun my--consult-tabspaces ()
		"Isolate consult's buffer list only while tabspaces is active."
		(setq consult-buffer-list-function
					(if tabspaces-mode #'tabspaces-local-buffer-list #'buffer-list)))

	(add-hook 'tabspaces-mode-hook #'my--consult-tabspaces)
	(setopt tabspaces-session-project-session-store "~/.emacs.d/var/tabspaces-sessions/")
  )
  ;; disable tabspaces-mode when disabling tab-bar-mode
  (defun my--tabspaces-follow-tab-bar ()
    "Enable `tabspaces-mode' with `tab-bar-mode', disable it without."
    (cond (tab-bar-mode (tabspaces-mode 1))
          ((bound-and-true-p tabspaces-mode) (tabspaces-mode -1))))
  (add-hook 'tab-bar-mode-hook #'my--tabspaces-follow-tab-bar)


;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; workspace-management.el ends here
