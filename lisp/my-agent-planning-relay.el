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

(defun my--agent-planning-relay (topic slug)
  "Have Claude draft a spec and plan for TOPIC, with Codex reviewing each.
SLUG names the files under docs/superpowers/ in the current project."
  (interactive "sSpec for: \nsFile slug: ")
  (let* ((default-directory (project-root (project-current t)))
         (stem (format "%s-%s" (format-time-string "%Y-%m-%d") slug))
         (spec (format "docs/superpowers/specs/%s.md" stem))
         (plan (format "docs/superpowers/plans/%s.md" stem))
         (rev1 (format "docs/superpowers/reviews/%s-spec.md" stem))
         (rev2 (format "docs/superpowers/reviews/%s-plan.md" stem))
         (author (agent-shell-start
                  :config (agent-shell-anthropic-make-claude-code-config)))
         (reviewer (agent-shell-start
                    :config (agent-shell-openai-make-codex-config))))
    (my--agent-planning-relay-chain
     `((,author
        . ,(format "Draft the spec for the next milestone: %s. Write it to %s."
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

(provide 'my-agent-planning-relay)
;;; my-agent-planning-relay.el ends here
