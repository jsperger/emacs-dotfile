;;; my-agent-planning-relay.el --- Cross-provider spec/plan drafting relay -*- lexical-binding: t -*-

(require 'my-agent-relay)
(require 'project)

(defcustom my-agent-planning-relay-writer 'claude-code
  "Identifier of the agent that writes specs and plans.
Any `:identifier' from `agent-shell-agent-configs', e.g. `claude-code',
`codex' or `gemini-cli'."
  :type 'symbol
  :group 'agent-shell)

(defcustom my-agent-planning-relay-reviewer 'codex
  "Identifier of the agent that reviews specs and plans.
See `my-agent-planning-relay-writer'."
  :type 'symbol
  :group 'agent-shell)

(defun my--agent-planning-relay-run (root topic slug writer-config reviewer-config)
  "Draft a spec and plan for TOPIC in ROOT, reviewing each draft.
The agent from WRITER-CONFIG writes; the one from REVIEWER-CONFIG
reviews.  SLUG names the files under docs/superpowers/."
  (let* ((stem (format "%s-%s" (format-time-string "%Y-%m-%d") slug))
         (spec (format "docs/superpowers/specs/%s.md" stem))
         (plan (format "docs/superpowers/plans/%s.md" stem))
         (rev1 (format "docs/superpowers/reviews/%s-spec.md" stem))
         (rev2 (format "docs/superpowers/reviews/%s-plan.md" stem))
         (reviewer (my--agent-relay-new-shell root reviewer-config t))
         (author (my--agent-relay-new-shell root writer-config)))
    (my--agent-relay-chain
     `((,author
        . ,(format "Draft the spec for: %s\n\nWrite it to %s."
                   topic spec))
       (,reviewer
        . ,(format "Review the draft spec %s. Write your review to %s; do not edit the spec."
                   spec rev1))
       (,author
        . ,(format "Address the agent review in %s, then write the implementation plan to %s."
                   rev1 plan))
       (,reviewer
        . ,(format "Review the revised spec %s and implementation plan %s. Write your review to %s; do not edit the spec or plan."
                   spec plan rev2))
       (,author
        . ,(format "Address the agent review in %s." rev2))))))

(defun my--agent-implementation-planning-relay-run (root topic slug writer-config reviewer-config)
  "Write an implementation plan for TOPIC in ROOT, then review it once.
The agent from WRITER-CONFIG writes; the one from REVIEWER-CONFIG
reviews.  SLUG names the files under docs/superpowers/."
  (let* ((stem (format "%s-%s" (format-time-string "%Y-%m-%d") slug))
         (plan (format "docs/superpowers/plans/%s.md" stem))
         (review (format "docs/superpowers/reviews/%s-plan.md" stem))
         (reviewer (my--agent-relay-new-shell root reviewer-config t))
         (author (my--agent-relay-new-shell root writer-config)))
    (my--agent-relay-chain
     `((,author
        . ,(format "Write the implementation plan for: %s\n\nWrite it to %s."
                   topic plan))
       (,reviewer
        . ,(format "Review the implementation plan %s. Write your review to %s; do not edit the plan."
                   plan review))
       (,author
        . ,(format "Address the agent review in %s." review))))))

(defun my--agent-planning-relay-default-slug (text)
  "Suggest a file slug from the first few words of TEXT."
  (let ((words (split-string (downcase text) "[^[:alnum:]]+" t)))
    (string-join (seq-take words 5) "-")))

(defvar-local my--agent-planning-relay-configs nil
  "Compose buffer's (WRITER-CONFIG . REVIEWER-CONFIG).")

(defvar-local my--agent-planning-relay-run-function nil
  "Compose buffer's relay starter.
Called with ROOT, TOPIC, SLUG, WRITER-CONFIG and REVIEWER-CONFIG.")

(defun my--agent-planning-relay-submit ()
  "Start the planning relay with the compose buffer's text."
  (interactive)
  (let ((topic (string-trim (buffer-substring-no-properties
                              (point-min) (point-max))))
        (root default-directory)
        (configs my--agent-planning-relay-configs)
        (run my--agent-planning-relay-run-function))
    (when (string-empty-p topic)
      (user-error "Write the first instruction first"))
    (let ((slug (read-string
                 "File slug: "
                 (my--agent-planning-relay-default-slug topic))))
      (quit-window t)
      (funcall run root topic slug (car configs) (cdr configs)))))

(defun my--agent-planning-relay-cancel ()
  "Discard the planning relay compose buffer."
  (interactive)
  (quit-window t))

(defvar-keymap my--agent-planning-relay-compose-mode-map
  "C-c C-c" #'my--agent-planning-relay-submit
  "C-c C-k" #'my--agent-planning-relay-cancel)

(define-minor-mode my--agent-planning-relay-compose-mode
  "Minor mode for writing a planning relay's first instruction."
  :lighter " Relay")

(defun my--agent-planning-relay-compose (label run pick)
  "Open an org buffer for the first instruction of a planning relay.
LABEL describes the relay in the header line.  RUN starts the relay; see
`my--agent-planning-relay-run-function'.  With PICK, choose both agents."
  (let* ((root (project-root (project-current t)))
         (configs (my--agent-relay-read-configs
                   pick "Writer" "Reviewer"
                   my-agent-planning-relay-writer
                   my-agent-planning-relay-reviewer))
         (buf (generate-new-buffer "*planning-relay*")))
    (with-current-buffer buf
      (org-mode)
      (setq default-directory root)
      (setq my--agent-planning-relay-configs configs
            my--agent-planning-relay-run-function run)
      (my--agent-planning-relay-compose-mode 1)
      (setq header-line-format
            (substitute-command-keys
             (format "%s for %s (%s writes, %s reviews) — \\<my--agent-planning-relay-compose-mode-map>\
\\[my--agent-planning-relay-submit] start, \
\\[my--agent-planning-relay-cancel] cancel"
                     label
                     (abbreviate-file-name root)
                     (map-elt (car configs) :mode-line-name)
                     (map-elt (cdr configs) :mode-line-name)))))
    (pop-to-buffer buf)))

(defun my--agent-planning-relay (&optional pick)
  "Open an org buffer to describe the spec, then start the planning relay.
`my-agent-planning-relay-writer' drafts the spec and plan and
`my-agent-planning-relay-reviewer' reviews each.  With prefix arg PICK,
choose both agents for this run.  Submit with
\\<my--agent-planning-relay-compose-mode-map>\\[my--agent-planning-relay-submit], \
cancel with \\[my--agent-planning-relay-cancel]."
  (interactive "P")
  (my--agent-planning-relay-compose
   "Spec and plan" #'my--agent-planning-relay-run pick))

(defun my--agent-implementation-planning-relay (&optional pick)
  "Open an org buffer to describe the plan, then start a plan-only relay.
`my-agent-planning-relay-writer' writes the implementation plan and
`my-agent-planning-relay-reviewer' reviews it once.  With prefix arg
PICK, choose both agents for this run.  Submit with
\\<my--agent-planning-relay-compose-mode-map>\\[my--agent-planning-relay-submit], \
cancel with \\[my--agent-planning-relay-cancel]."
  (interactive "P")
  (my--agent-planning-relay-compose
   "Plan" #'my--agent-implementation-planning-relay-run pick))

(provide 'my-agent-planning-relay)
;;; my-agent-planning-relay.el ends here
