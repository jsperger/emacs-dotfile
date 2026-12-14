;;; my-editor-helpers.el --- Helper functions for editor -*- lexical-binding: t -*-

(eval-when-compile (require 'elpaca))

(elpaca-defscript my--ghostel-download-module (:type elisp :dir build)
  "Download ghostel's pre-built native module into E's build directory.
Runs in an `emacs -Q --batch' subprocess, so add ghostel's build dir and
its `compat' dependency to `load-path' first."
  (add-to-list 'load-path ,(file-name-directory (locate-library "compat")))
  (add-to-list 'load-path default-directory)
  (require 'ghostel-module-install)
  (unless (ghostel--download-module default-directory)
    (error "ghostel: module download failed")))

(elpaca-defscript my--pdf-tools-build-epdfinfo (:type system :dir source)
  "Build pdf-tools' epdfinfo server and install it in E's build directory.
Skips installing system dependencies (autobuild's -D flag)."
  ("server/autobuild" "-i" ,(elpaca<-build-dir e) "-D"))

(defun my--helpful-reuse-window (buffer-or-name)
  "Switch to helpful BUFFER-OR-NAME.

The logic is simple, if we are currently in the helpful buffer,
reuse it's window, otherwise create new one."
  (if (eq major-mode 'helpful-mode)
      (pop-to-buffer-same-window buffer-or-name)
    (pop-to-buffer buffer-or-name)))

(defun my--move-buffer-to-window (windownum follow-focus-p)
  "Moves a buffer to a window. follow-focus-p controls
whether focus moves to new window (with buffer), or stays on current"
  (interactive)
  (let ((b (current-buffer))
        (w1 (selected-window))
        (w2 (winum-get-window-by-number windownum)))
    (unless (eq w1 w2)
      (set-window-buffer w2 b)
      (switch-to-prev-buffer)
      (unrecord-window-buffer w1 b)))
  (when follow-focus-p (select-window (winum-get-window-by-number windownum))))

(defun my--swap-buffers-to-window (windownum follow-focus-p)
  "Swaps visible buffers between active window and selected window.
follow-focus-p controls whether focus moves to new window (with buffer), or
stays on current"
  (interactive)
  (let* ((b1 (current-buffer))
         (w1 (selected-window))
         (w2 (winum-get-window-by-number windownum))
         (b2 (window-buffer w2)))
    (unless (eq w1 w2)
      (set-window-buffer w1 b2)
      (set-window-buffer w2 b1)
      (unrecord-window-buffer w1 b1)
      (unrecord-window-buffer w2 b2)))
  (when follow-focus-p (winum-select-window-by-number windownum)))

(defun my--copy-path (path)
  "Copy PATH to the kill ring and clipboard.
If PATH is nil, copy the empty string instead, so a later paste doesn't
insert stale clipboard contents."
  (kill-new (or path ""))
  (if path
      (message "Copied: %s" path)
    (message "No file in this buffer; clipboard cleared")))

(defun my--copy-buffer-path-absolute ()
  "Copy the absolute path of the current buffer's file.
If the buffer isn't visiting a file, copy the empty string."
  (interactive)
  (my--copy-path (buffer-file-name)))

(declare-function project-root "project" (project))

(defun my--copy-buffer-path-relative ()
  "Copy the current buffer's file path relative to its project or home.
Inside a project, the path is relative to the project root.  Otherwise
it starts with ~/ for files under the home directory, and is absolute
for anything else.  If the buffer isn't visiting a file, copy the empty
string."
  (interactive)
  (my--copy-path
   (when-let* ((file (buffer-file-name)))
     (if-let* ((project (project-current)))
         (file-relative-name file (project-root project))
       (abbreviate-file-name file)))))

(provide 'my-editor-helpers)
;;; my-editor-helpers.el ends here
