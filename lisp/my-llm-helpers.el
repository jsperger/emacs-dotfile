;;; my-llm-helpers.el --- Helper functions for LLM tools -*- lexical-binding: t -*-

(declare-function agent-shell-cwd "agent-shell-project")
(declare-function no-littering-expand-etc-file-name "no-littering")

(defun my--agent-shell-dot-subdir (subdir)
  "Return SUBDIR of a per-project agent-shell data directory under etc/.
The project path is flattened into the directory name, e.g.
etc/agent-shell/Users-me-src-proj/SUBDIR, so nothing is written into
the project itself."
  (let* ((cwd (directory-file-name (agent-shell-cwd)))
         (project (replace-regexp-in-string
                   "/" "-" (string-remove-prefix "/" cwd))))
    (expand-file-name
     subdir
     (no-littering-expand-etc-file-name (concat "agent-shell/" project)))))

(defun my--agent-shell-read-gh-item (kind)
  "Pick an open GitHub KIND (\"pr\" or \"issue\") and return its URL.
Lists items with `gh' in `agent-shell-cwd'.  When `gh' lists nothing or
the input matches no item, return the input as typed (a number or URL)."
  (let* ((default-directory (agent-shell-cwd))
         (items (mapcar
                 (lambda (line)
                   (pcase-let ((`(,num ,title ,url) (split-string line "\t")))
                     (cons (format "#%s  %s" num title) url)))
                 (ignore-errors
                   (process-lines
                    "gh" kind "list" "--json" "number,title,url" "--jq"
                    ".[] | \"\\(.number)\\t\\(.title)\\t\\(.url)\""))))
         (choice (completing-read (if (equal kind "pr") "PR: " "Issue: ")
                                  items)))
    (or (cdr (assoc choice items)) choice)))

(defun my--agent-shell-read-superpowers-doc (subdir)
  "Pick a Markdown file in docs/superpowers/SUBDIR/, newest first.
Return its path relative to `agent-shell-cwd'.  Filenames start with
dates, so sorting them descending puts the newest first.  When the
directory has no Markdown files, read a path instead."
  (let* ((dir (format "docs/superpowers/%s/" subdir))
         (abs (expand-file-name dir (agent-shell-cwd)))
         (files (and (file-directory-p abs)
                     (sort (directory-files abs nil "\\.md\\'") #'string>)))
         (prompt (format "%s: " (capitalize subdir))))
    (if files
        (concat dir
                (completing-read
                 prompt
                 (lambda (string pred action)
                   (if (eq action 'metadata)
                       '(metadata (display-sort-function . identity))
                     (complete-with-action action files string pred)))))
      (read-string prompt dir))))

(provide 'my-llm-helpers)
;;; my-llm-helpers.el ends here
