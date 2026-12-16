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
  (tabspaces-session-auto-restore t)
  (tab-bar-new-tab-choice "*scratch*")
	:config
	;; Isolate consult by workspace/tab; narrow with "o" for other tabs.
	(add-hook 'tabspaces-mode-hook #'my--consult-tabspaces)
	;; Group ibuffer entries by workspace.
	(add-hook 'ibuffer-hook #'my--tabspaces-ibuffer-group)
	(setopt tabspaces-session-project-session-store "~/.emacs.d/var/tabspaces-sessions/")
  )
  ;; disable tabspaces-mode when disabling tab-bar-mode
  (add-hook 'tab-bar-mode-hook #'my--tabspaces-follow-tab-bar)


;; Local Variables:
;; no-byte-compile: t
;; no-native-compile: t
;; no-update-autoloads: t
;; End:
;;; workspace-management.el ends here
