;;; my-agent-relay.el --- Relay prompts between agent-shell agents -*- lexical-binding: t -*-

(require 'agent-shell)
(require 'map)

(defun my--agent-relay-config (identifier)
  "Return the agent-shell config whose `:identifier' is IDENTIFIER."
  (or (seq-find (lambda (config)
                  (eq (map-elt config :identifier) identifier))
                (mapcar (lambda (entry)
                          (if (functionp entry) (funcall entry) entry))
                        (if (functionp agent-shell-agent-configs)
                            (funcall agent-shell-agent-configs)
                          agent-shell-agent-configs)))
      (user-error "No agent-shell config with identifier `%s'" identifier)))

(defun my--agent-relay-read-configs (pick first-role second-role first second)
  "Return (FIRST-CONFIG . SECOND-CONFIG) for a relay.
With PICK, prompt for each, naming FIRST-ROLE and SECOND-ROLE.
Otherwise look up identifiers FIRST and SECOND."
  (if pick
      (cons (agent-shell-select-config :prompt (format "%s agent: " first-role))
            (agent-shell-select-config :prompt (format "%s agent: " second-role)))
    (cons (my--agent-relay-config first)
          (my--agent-relay-config second))))

(defun my--agent-relay-new-shell (root config &optional background)
  "Start a fresh agent-shell for CONFIG in ROOT and return its buffer.
The shell is displayed and selected unless BACKGROUND is non-nil."
  ;; `agent-shell--new-shell' always starts a new session, so
  ;; `agent-shell-session-strategy' doesn't prompt.
  (agent-shell--new-shell :location root :config config
                          :no-display background))

(defun my--agent-relay-when-ready (buf fn)
  "Call FN once agent-shell BUF has finished initializing."
  (if (agent-shell-initialized-p :shell-buffer buf)
      (funcall fn)
    (let (sub)
      (setq sub (agent-shell-subscribe-to
                 :shell-buffer buf :event 'init-finished
                 :on-event (lambda (_)
                             (agent-shell-unsubscribe :subscription sub)
                             (funcall fn)))))))

(defun my--agent-relay-send-then (buf prompt fn)
  "Submit PROMPT to agent-shell BUF; call FN when the turn ends normally.
FN receives the agent's last message: the text it streamed after its
final tool call."
  (let (chunks after-tool subs)
    (setq subs
          (list
           (agent-shell-subscribe-to
            :shell-buffer buf :event 'tool-call-update
            :on-event (lambda (_) (setq after-tool t)))
           (agent-shell-subscribe-to
            :shell-buffer buf :event 'agent-message-chunk
            :on-event
            (lambda (event)
              (when-let* ((text (map-nested-elt event '(:data :text-chunk))))
                (when after-tool
                  (setq chunks nil after-tool nil))
                (push text chunks))))
           (agent-shell-subscribe-to
            :shell-buffer buf :event 'turn-complete
            :on-event
            (lambda (event)
              (dolist (sub subs)
                (agent-shell-unsubscribe :subscription sub))
              (let ((reason (map-nested-elt event '(:data :stop-reason))))
                (if (equal reason "end_turn")
                    ;; A turn that ends on a tool call has no last message.
                    (funcall fn (if after-tool
                                    ""
                                  (string-trim
                                   (apply #'concat (nreverse chunks)))))
                  (message "Agent relay stopped in %s: %s"
                           (buffer-name buf) reason)))))))
    (agent-shell-insert :text prompt :submit t :no-focus t :shell-buffer buf)))

(defun my--agent-relay-with-reply (prompt reply)
  "Return PROMPT followed by the other agent's REPLY, if any."
  (if (string-empty-p reply)
      prompt
    (format "%s\n\nThe other agent's last message:\n\n\"\"\"\n%s\n\"\"\""
            prompt reply)))

(defun my--agent-relay-chain (steps &optional reply)
  "Run STEPS, a list of (BUFFER . PROMPT), one after another.
PROMPT is a string, or a function called with the previous agent's
last message that returns the prompt, or nil to stop the relay.  Each
prompt after the first also carries the previous agent's REPLY."
  (when-let* ((step (car steps)))
    (let* ((reply (or reply ""))
           (prompt (if (functionp (cdr step))
                       (funcall (cdr step) reply)
                     (cdr step))))
      (if (not prompt)
          (message "Agent relay stopped before %s" (buffer-name (car step)))
        (my--agent-relay-when-ready
         (car step)
         (lambda ()
           (my--agent-relay-send-then
            (car step)
            (my--agent-relay-with-reply prompt reply)
            (lambda (next-reply)
              (my--agent-relay-chain (cdr steps) next-reply)))))))))

(provide 'my-agent-relay)
;;; my-agent-relay.el ends here
