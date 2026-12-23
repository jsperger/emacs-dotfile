;;; my-agent-shell-freehand.el --- Freehand as an agent-shell agent -*- lexical-binding: t -*-

(require 'agent-shell)

(defcustom my-agent-shell-freehand-openai-key-env "FREEHAND_OPENAI_API_KEY"
  "Variable naming the OpenAI API key for the `openai-api-key' backend.
Freehand looks it up in the environment, then among keys saved with
`freehand login --key-env NAME'.  It must not be OPENAI_API_KEY, or a
ChatGPT sign-in takes precedence over the key."
  :type 'string
  :group 'agent-shell)

(defun my--agent-shell-freehand-backends ()
  "Return the Freehand backends as (ID LABEL ARGS SETUP) lists.
ARGS are the overrides passed to `freehand' ahead of `acp'; SETUP is
the one-time sign-in command."
  `((openai-account "OpenAI (ChatGPT sign-in)"
                    ("--provider" "openai-responses")
                    "freehand login")
    (openai-api-key "OpenAI (API key)"
                    ("--provider" "openai-responses"
                     "--api-key-env" ,my-agent-shell-freehand-openai-key-env)
                    ,(concat "freehand login --key-env "
                             my-agent-shell-freehand-openai-key-env))
    (anthropic-api-key "Anthropic (API key)"
                       ("--provider" "anthropic")
                       "freehand login anthropic")))

(defcustom my-agent-shell-freehand-default-backend 'openai-account
  "Freehand backend `my--agent-shell-freehand-start' uses by default."
  :type '(choice (const :tag "OpenAI, ChatGPT sign-in" openai-account)
                 (const :tag "OpenAI, API key" openai-api-key)
                 (const :tag "Anthropic, API key" anthropic-api-key))
  :group 'agent-shell)

(defcustom my-agent-shell-freehand-extra-args nil
  "Extra arguments passed to `freehand' ahead of `acp'.
For example (\"--model\" \"gpt-6.1-sol\" \"--effort\" \"high\").  They
apply to every backend, so a model chosen here should match the
provider.  When nil, Freehand uses its configured model and effort."
  :type '(repeat string)
  :group 'agent-shell)

(defun my--agent-shell-freehand-make-config (backend)
  "Return an agent-shell config running Freehand with BACKEND.
BACKEND is a symbol from `my--agent-shell-freehand-backends'."
  (pcase-let* ((`(,_ ,label ,args ,setup)
                (or (assq backend (my--agent-shell-freehand-backends))
                    (user-error "Unknown Freehand backend: %s" backend)))
               (params (append args my-agent-shell-freehand-extra-args
                               '("acp"))))
    (agent-shell-make-agent-config
     :identifier 'freehand
     :mode-line-name (format "Freehand[%s]" label)
     :buffer-name (format "Freehand %s" label)
     :shell-prompt "Freehand> "
     :shell-prompt-regexp "Freehand> "
     :client-maker
     (lambda (buffer)
       (agent-shell--make-acp-client
        :command "freehand"
        :command-params params
        :environment-variables
        (agent-shell-make-environment-variables :inherit-env t)
        :context-buffer buffer))
     :install-instructions
     (format "Install with `uv tool install freehand-ai', then sign in: `%s'."
             setup))))

;;;###autoload
(defun my--agent-shell-freehand-start (&optional choose)
  "Start a Freehand agent shell.
Uses `my-agent-shell-freehand-default-backend'.  With prefix argument
CHOOSE, ask which backend to use."
  (interactive "P")
  (let* ((backends (my--agent-shell-freehand-backends))
         (backend
          (if choose
              (let* ((choices (mapcar (lambda (b) (cons (nth 1 b) (car b)))
                                      backends))
                     (default (nth 1 (assq my-agent-shell-freehand-default-backend
                                           backends))))
                (alist-get (completing-read
                            (format-prompt "Freehand backend" default)
                            choices nil t nil nil default)
                           choices nil nil #'equal))
            my-agent-shell-freehand-default-backend)))
    (agent-shell--dwim :config (my--agent-shell-freehand-make-config backend)
                       :new-shell t)))

(provide 'my-agent-shell-freehand)
;;; my-agent-shell-freehand.el ends here
