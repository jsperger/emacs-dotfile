#!/usr/bin/env bash
# Stamp :LAST_MODIFIED: / :MODIFIED_WITH_EMACS: on every Org heading whose
# body changed relative to a git revision, mirroring the before-save hook
# `my--org-update-subtree-modification-info' (same property formats) for
# edits made outside Emacs.
#
# Usage: etc/touch-org-modified.sh [FILE.org] [REV]
#   FILE defaults to its-lit.org, REV defaults to HEAD (i.e. uncommitted edits).
# Requires a running Emacs server. Refuses to touch a buffer with unsaved edits.
set -euo pipefail

file=$(realpath "${1:-$HOME/.emacs.d/its-lit.org}")
rev=${2:-HEAD}

# New-side line numbers of every hunk (pure deletions map to the line before).
lines=$(git -C "$(dirname "$file")" diff -U0 "$rev" -- "$file" |
  perl -ne 'if (/^@@ -\S+ \+(\d+)(?:,(\d+))? @@/) {
              my ($s, $n) = ($1, defined $2 ? $2 : 1);
              print join(" ", $n ? ($s .. $s + $n - 1) : ($s || 1)), " " }')

[ -z "$lines" ] && { echo "No changes in $file relative to $rev"; exit 0; }

emacsclient --eval "
(with-current-buffer (find-file-noselect \"$file\")
  (when (buffer-modified-p)
    (user-error \"%s has unsaved changes; save or revert it first\" (buffer-name)))
  (revert-buffer t t t)
  (org-with-wide-buffer
   (let ((stamp (format-time-string \"[%Y-%m-%d %a %H:%M]\"))
         (version (car (split-string (emacs-version) \" (\")))
         heads)
     (dolist (ln '($lines))
       (goto-char (point-min))
       (forward-line (1- ln))
       (unless (org-before-first-heading-p)
         (org-back-to-heading t)
         (cl-pushnew (point) heads)))
     ;; Bottom-up so inserted drawer lines don't shift pending positions.
     (dolist (pos (sort heads #'>))
       (org-entry-put pos \"LAST_MODIFIED\" stamp)
       (org-entry-put pos \"MODIFIED_WITH_EMACS\" version))
     ;; Skip the buffer-local before-save hook: it would stamp the heading at point.
     (let ((before-save-hook nil)) (save-buffer))
     (format \"Stamped %d heading(s)\" (length heads)))))"
