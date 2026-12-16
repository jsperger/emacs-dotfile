;;; my-workspace-helpers.el --- Helper functions for tab workspaces -*- lexical-binding: t -*-

(defvar tabspaces-mode)
(defvar consult-buffer-list-function)
(defvar ibuffer-filter-groups)
(declare-function tabspaces-mode "tabspaces" (&optional arg))
(declare-function tabspaces--buffer-list "tabspaces" (&optional frame tabnum))
(declare-function tabspaces--list-tabspaces "tabspaces" ())
(declare-function ibuffer-update "ibuffer" (arg &optional silent))

(defun my--consult-tabspaces ()
  "Isolate consult's buffer list only while tabspaces is active."
  (setq consult-buffer-list-function
        (if tabspaces-mode #'tabspaces-local-buffer-list #'buffer-list)))

(defun my--tabspaces-follow-tab-bar ()
  "Enable `tabspaces-mode' with `tab-bar-mode', disable it without."
  (cond (tab-bar-mode (tabspaces-mode 1))
        ((bound-and-true-p tabspaces-mode) (tabspaces-mode -1))))

(defun my--tabspaces-ibuffer-group ()
  "Group ibuffer entries by tabspaces workspace.
A buffer in several workspaces is listed under the first one.  Buffers
in no workspace fall through to ibuffer's built-in \"Default\" group."
  (when (bound-and-true-p tabspaces-mode)
    (setq ibuffer-filter-groups
          (mapcar (lambda (tab)
                    `(,tab (predicate . (memq (current-buffer)
                                              (tabspaces--buffer-list
                                               nil (tab-bar--tab-index-by-name ,tab))))))
                  (tabspaces--list-tabspaces)))
    ;; `ibuffer-hook' runs after the first listing, so redraw with the groups.
    (ibuffer-update nil t)))

(provide 'my-workspace-helpers)
;;; my-workspace-helpers.el ends here
