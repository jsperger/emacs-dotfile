;;; my-lsp-bridge-helpers.el --- Helper functions for lsp-bridge -*- lexical-binding: t -*-

(defvar lsp-bridge-venv-path
	(no-littering-expand-var-file-name "lsp-bridge-env")
  "Path to the virtual environment for lsp-bridge.")

(defvar lsp-bridge-python-path
	(expand-file-name "bin/python" lsp-bridge-venv-path)
  "Path to the python executable in the virtual environment for lsp-bridge.")

(defun my--setup-lsp-bridge-env (venv-path)
  "Set up a Python virtual environment at VENV-PATH with required packages."
  (let* ((env-path venv-path))
    (unless (file-exists-p (file-name-directory env-path))
      (make-directory (file-name-directory env-path) t))

    (unless (file-directory-p env-path)
      (message "Creating virtual environment at %s" env-path)
      (shell-command (format "%s -m venv %s"
                             (executable-find "python3")
                             (shell-quote-argument env-path))))

    (let ((activate-script (expand-file-name "bin/activate_this.py" env-path)))
      (when (file-exists-p activate-script)
        (load activate-script t t)

        (message "Installing/updating required Python packages...")
        (dolist (package '("epc" "meteorjson" "sexpdata" "six" "setuptools" "paramiko"
                           "rapidfuzz" "watchdog" "packaging"))
          (shell-command (format "%s install --upgrade %s"
                                 (executable-find "pip3")
                                 package)))

        (deactivate-virtualenv)))))

;;;; clangd for C/C++ code in R packages
;; R packages have no compilation database, so clangd falls back to a bare
;; `clang file.c' that can't find <Rinternals.h>.  Instead, give lsp-bridge a
;; generated per-package clangd config whose `fallbackFlags' carry R's include
;; dir, the LinkingTo packages' include dirs, and -I flags from src/Makevars.

(defvar my-lsp-bridge-r-clangd-dir
  (no-littering-expand-var-file-name "lsp-bridge/clangd-r/")
  "Directory for generated clangd configs for R packages.")

(defconst my--lsp-bridge-r-include-script
  "d <- read.dcf('DESCRIPTION', fields = 'LinkingTo')[1, 1];
lt <- if (is.na(d)) character() else sub('[ (].*', '', trimws(strsplit(d, ',')[[1]]));
inc <- vapply(lt[nzchar(lt)], function(p) system.file('include', package = p), '');
writeLines(c(R.home('include'), inc[nzchar(inc)]))"
  "R code printing R's include dir and those of the LinkingTo packages.
Avoid backslashes: Rscript -e mangles them.")

(defun my--r-package-root (file)
  "Return the R package root if FILE is under its src/ or inst/include/."
  (when-let* ((root (locate-dominating-file file "DESCRIPTION")))
    (when (or (file-in-directory-p file (expand-file-name "src" root))
              (file-in-directory-p file (expand-file-name "inst/include" root)))
      (file-name-as-directory (expand-file-name root)))))

(defun my--r-package-has-compile-db-p (root)
  "Non-nil if ROOT or ROOT/src has its own clangd compile configuration."
  (seq-some (lambda (dir)
              (seq-some (lambda (f) (file-exists-p (expand-file-name f dir)))
                        '("compile_commands.json" "compile_flags.txt" ".clangd")))
            (list root (expand-file-name "src" root))))

(defun my--r-package-include-dirs (root)
  "Return include directories for the R package at ROOT."
  (let* ((src (expand-file-name "src" root))
         (makevars (seq-find #'file-exists-p
                             (mapcar (lambda (f) (expand-file-name f src))
                                     '("Makevars" "Makevars.in"))))
         (r-dirs (ignore-errors
                   (let ((default-directory root))
                     (process-lines "Rscript" "--no-echo" "--no-restore"
                                    "-e" my--lsp-bridge-r-include-script))))
         (makevars-dirs
          (when makevars
            (with-temp-buffer
              (insert-file-contents makevars)
              (let (dirs)
                (while (re-search-forward "-I[ \t]*\\([^ \t\n\"'$@]+\\)" nil t)
                  (push (expand-file-name (match-string 1) src) dirs))
                (nreverse dirs))))))
    ;; Rscript output may include stray messages (e.g. from renv), so keep
    ;; only lines that are real directories.
    (seq-uniq (seq-filter #'file-directory-p
                          (append (list src) makevars-dirs r-dirs)))))

(defun my--lsp-bridge-r-clangd-config (root)
  "Return a clangd server config file for the R package at ROOT.
Regenerate it when DESCRIPTION or src/Makevars is newer than it."
  (let* ((config (expand-file-name
                  (format "%s-%s.json"
                          (file-name-nondirectory (directory-file-name root))
                          (substring (md5 root) 0 8))
                  my-lsp-bridge-r-clangd-dir))
         (deps (seq-filter #'file-exists-p
                           (mapcar (lambda (f) (expand-file-name f root))
                                   '("DESCRIPTION" "src/Makevars" "src/Makevars.in")))))
    (unless (and (file-exists-p config)
                 (seq-every-p (lambda (f) (file-newer-than-file-p config f)) deps))
      (require 'json)
      (let* ((json-object-type 'plist)
             (base (json-read-file
                    (expand-file-name "langserver/clangd.json"
                                      (file-name-directory (locate-library "lsp-bridge")))))
             (flags (mapcar (lambda (d) (concat "-I" d))
                            (my--r-package-include-dirs root))))
        ;; An empty {} reads as nil and would be written back as null.
        (unless (plist-get base :settings)
          (setq base (plist-put base :settings (make-hash-table))))
        (make-directory my-lsp-bridge-r-clangd-dir t)
        (with-temp-file config
          (insert (json-encode
                   (plist-put base :initializationOptions
                              (list :fallbackFlags (vconcat flags))))))))
    config))

(defun my--lsp-bridge-server-by-project (_project-path filename)
  "Use a generated clangd config for C/C++ FILENAME in an R package.
For `lsp-bridge-get-single-lang-server-by-project'; nil means use the default."
  (when (and (equal lsp-bridge-c-lsp-server "clangd")
             (string-match-p "\\.\\(?:[ch]\\|cc\\|cpp\\|cxx\\|hh\\|hpp\\|hxx\\)\\'" filename))
    (when-let* ((root (my--r-package-root filename))
                ((not (my--r-package-has-compile-db-p root))))
      (my--lsp-bridge-r-clangd-config root))))

(provide 'my-lsp-bridge-helpers)
;;; my-lsp-bridge-helpers.el ends here
