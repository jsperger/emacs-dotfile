;;; my-agent-implementation-relay.el --- Cross-provider implement/review relay -*- lexical-binding: t -*-

(require 'my-agent-relay)
(require 'project)

(defcustom my-agent-implementation-relay-implementer 'claude-code
  "Identifier of the agent that implements the plan and opens the PR.
Any `:identifier' from `agent-shell-agent-configs', e.g. `claude-code',
`codex' or `gemini-cli'."
  :type 'symbol
  :group 'agent-shell)

(defcustom my-agent-implementation-relay-reviewer 'codex
  "Identifier of the agent that reviews the PR.
See `my-agent-implementation-relay-implementer'."
  :type 'symbol
  :group 'agent-shell)

(defun my--agent-implementation-relay-pr-number (reply)
  "Return the PR number from the last /pull/N link in REPLY.
If there is none, ask; an empty answer returns nil."
  (let ((start 0) number)
    (while (string-match "/pull/\\([0-9]+\\)" reply start)
      (setq number (match-string 1 reply)
            start (match-end 0)))
    (or number
        (let ((answer (string-trim
                       (read-string
                        "No PR link in the implementer's reply. PR number (empty to stop): "))))
          (unless (string-empty-p answer)
            answer)))))

(defun my--agent-implementation-relay-read-plan (root)
  "Read a plan file, defaulting to the current buffer's file or ROOT's plans."
  (let ((plans (expand-file-name "docs/superpowers/plans/" root)))
    (expand-file-name
     (read-file-name "Plan: "
                     (if (file-directory-p plans) plans root)
                     nil t
                     (when-let* ((file buffer-file-name)
                                 ((file-in-directory-p file plans)))
                       (file-name-nondirectory file))))))

(defun my--agent-implementation-relay (&optional pick)
  "Have one agent implement a plan and open a PR while another reviews it.
Asks for the plan file, the execution style and whether to run a second
review round.  `my-agent-implementation-relay-implementer' implements
and `my-agent-implementation-relay-reviewer' reviews.  With prefix arg
PICK, choose both agents for this run."
  (interactive "P")
  (let* ((root (project-root (project-current t)))
         (plan (my--agent-implementation-relay-read-plan root))
         (style (completing-read "Execution: "
                                 '("sub-agent driven" "native") nil t))
         (second-round (y-or-n-p "Run a second review round? "))
         (configs (my--agent-relay-read-configs
                   pick "Implementer" "Reviewer"
                   my-agent-implementation-relay-implementer
                   my-agent-implementation-relay-reviewer))
         (reviews (expand-file-name "docs/superpowers/reviews/" root))
         (stem (file-name-base plan))
         (rev1 (expand-file-name (format "%s-pr-review.md" stem) reviews))
         (rev2 (expand-file-name (format "%s-pr-review-2.md" stem) reviews))
         (reviewer (my--agent-relay-new-shell root (cdr configs) t))
         (implementer (my--agent-relay-new-shell root (car configs)))
         (pr nil))
    (my--agent-relay-chain
     `((,implementer
        . ,(format "Implement the plan %s using %s execution. Open a PR when you're finished."
                   plan style))
       (,reviewer
        . ,(lambda (reply)
             (when (setq pr (my--agent-implementation-relay-pr-number reply))
               (format "Review PR #%s and write your findings to %s" pr rev1))))
       (,implementer
        . ,(format "Address review %s. Commit and push your changes when you're finished."
                   rev1))
       ,@(when second-round
           `((,reviewer
              . ,(lambda (_)
                   (format "Review the revised PR #%s and write your findings to %s"
                           pr rev2)))
             (,implementer
              . ,(format "Address review %s" rev2))))))))

(provide 'my-agent-implementation-relay)
;;; my-agent-implementation-relay.el ends here
