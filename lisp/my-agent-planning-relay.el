;;; my-agent-planning-relay.el --- Cross-provider spec/plan drafting relay -*- lexical-binding: t -*-

(require 'agent-shell)
(require 'map)
(require 'project)

(defun my--agent-planning-relay-when-ready (buf fn)
  "Call FN once agent-shell BUF has finished initializing."
  (if (agent-shell-initialized-p :shell-buffer buf)
      (funcall fn)
    (let (sub)
      (setq sub (agent-shell-subscribe-to
                 :shell-buffer buf :event 'init-finished
                 :on-event (lambda (_)
                             (agent-shell-unsubscribe :subscription sub)
                             (funcall fn)))))))

(defun my--agent-planning-relay-send-then (buf prompt fn)
  "Submit PROMPT to agent-shell BUF; call FN when the turn ends normally."
  (let (sub)
    (setq sub (agent-shell-subscribe-to
               :shell-buffer buf :event 'turn-complete
               :on-event
               (lambda (event)
                 (agent-shell-unsubscribe :subscription sub)
                 (let ((reason (map-nested-elt event '(:data :stop-reason))))
                   (if (equal reason "end_turn")
                       (funcall fn)
                     (message "Planning relay stopped in %s: %s"
                              (buffer-name buf) reason))))))
    (agent-shell-insert :text prompt :submit t :no-focus t :shell-buffer buf)))

(defun my--agent-planning-relay-chain (steps)
  "Run STEPS, a list of (BUFFER . PROMPT), one after another."
  (when-let* ((step (car steps)))
    (my--agent-planning-relay-when-ready
     (car step)
     (lambda ()
       (my--agent-planning-relay-send-then
        (car step) (cdr step)
        (lambda () (my--agent-planning-relay-chain (cdr steps))))))))

(defun my--agent-planning-relay-run (root topic slug)
  "Have Claude draft a spec and plan for TOPIC in ROOT, with Codex reviewing.
SLUG names the files under docs/superpowers/."
  (let* ((stem (format "%s-%s" (format-time-string "%Y-%m-%d") slug))
         (spec (format "docs/superpowers/specs/%s.md" stem))
         (plan (format "docs/superpowers/plans/%s.md" stem))
         (rev1 (format "docs/superpowers/reviews/%s-spec.md" stem))
         (rev2 (format "docs/superpowers/reviews/%s-plan.md" stem))
         ;; `agent-shell--new-shell' always starts a fresh session, so
         ;; `agent-shell-session-strategy' doesn't prompt.
         (author (agent-shell--new-shell
                  :location root
                  :config (agent-shell-anthropic-make-claude-code-config)))
         (reviewer (agent-shell--new-shell
                    :location root
                    :config (agent-shell-openai-make-codex-config))))
    (my--agent-planning-relay-chain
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

(defun my--agent-planning-relay-default-slug (text)
  "Suggest a file slug from the first few words of TEXT."
  (let ((words (split-string (downcase text) "[^[:alnum:]]+" t)))
    (string-join (seq-take words 5) "-")))

(defun my--agent-planning-relay-submit ()
  "Start the planning relay with the compose buffer's text."
  (interactive)
  (let ((topic (string-trim (buffer-string)))
        (root default-directory))
    (when (string-empty-p topic)
      (user-error "Write what the spec is for first"))
    (let ((slug (read-string
                 "File slug: "
                 (my--agent-planning-relay-default-slug topic))))
      (quit-window t)
      (my--agent-planning-relay-run root topic slug))))

(defun my--agent-planning-relay-cancel ()
  "Discard the planning relay compose buffer."
  (interactive)
  (quit-window t))

(defvar-keymap my--agent-planning-relay-compose-mode-map
  "C-c C-c" #'my--agent-planning-relay-submit
  "C-c C-k" #'my--agent-planning-relay-cancel)

(define-minor-mode my--agent-planning-relay-compose-mode
  "Minor mode for writing the planning relay's first instruction."
  :lighter " Relay")

(defun my--agent-planning-relay ()
  "Open an org buffer to describe the spec, then start the planning relay.
Claude drafts the spec and plan; Codex reviews each.  Submit with
\\<my--agent-planning-relay-compose-mode-map>\\[my--agent-planning-relay-submit], \
cancel with \\[my--agent-planning-relay-cancel]."
  (interactive)
  (let ((root (project-root (project-current t)))
        (buf (generate-new-buffer "*planning-relay*")))
    (with-current-buffer buf
      (org-mode)
      (setq default-directory root)
      (my--agent-planning-relay-compose-mode 1)
      (setq header-line-format
            (substitute-command-keys
             (format "Spec for %s — \\<my--agent-planning-relay-compose-mode-map>\
\\[my--agent-planning-relay-submit] start relay, \
\\[my--agent-planning-relay-cancel] cancel"
                     (abbreviate-file-name root)))))
    (pop-to-buffer buf)))

(provide 'my-agent-planning-relay)
;;; my-agent-planning-relay.el ends here
