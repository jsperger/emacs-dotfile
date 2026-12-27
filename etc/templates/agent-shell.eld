;;; agent-shell.eld --- Tempel templates for prompting coding agents -*- mode: lisp-data -*-

;; Built from recurring prompts across best-refactor, hegel-port,
;; doc-renamer, tile-garden, llm-r-skills, hyprover and .emacs.d sessions
;; (Claude Code + Codex, Nov-Dec 2026).
;;
;; Where they work:
;;  - agent-shell-mode (the shell itself; derives from comint-mode, so it
;;    has no tempel capf unless one is added; use SPC i / tempel-insert)
;;  - agent-shell-viewport-edit-mode (the compose buffer; text-mode, so
;;    `<name' completion works)
;;  - the *planning-relay* org buffer (via the :when below)
;;
;; Dynamic bits used below:
;;  - PR / issue pickers: `my--agent-shell-read-gh-item' (lisp/my-llm-helpers.el)
;;  - spec / plan / handoff pickers: `my--agent-shell-read-superpowers-doc'
;;  - one-shot values (pickers, shell calls, kill ring) go through
;;    (p FORM name noinsert) and are inserted as `name'; a bare (FORM) is
;;    re-evaluated whenever another field changes.
;;  - `addr*' templates put the top of the kill ring in a fence, so copy
;;    the other agent's review first.

agent-shell-mode agent-shell-viewport-edit-mode org-mode

:when (or (not (derived-mode-p 'org-mode))
          (bound-and-true-p my--agent-planning-relay-compose-mode))

;;;; Utilities

(today (format-time-string "%Y-%m-%d") :ann "today's date")

(br (p (let ((default-directory (agent-shell-cwd)))
         (string-trim (shell-command-to-string "git branch --show-current")))
       branch noinsert)
    branch
    :ann "current git branch")

(ctx (p (let ((default-directory (agent-shell-cwd)))
          (string-trim (shell-command-to-string "git branch --show-current")))
        branch noinsert)
     (p (let ((default-directory (agent-shell-cwd)))
          (string-trim (shell-command-to-string "git log -1 --format='%h %s'")))
        head noinsert)
     "Context: branch `" branch "`, HEAD is `" head "`. " q
     :ann "branch + HEAD summary")

(cmds "Give me the shell commands to " p ". Group them into a few commands I can paste; don't run them." q)

;;;; Review

(rpr "Review the PR "
     (p (my--agent-shell-read-gh-item "pr") url noinsert) url
     " " q
     :ann "pick an open PR via gh")

(rprf "Review the PR "
      (p (my--agent-shell-read-gh-item "pr") url noinsert) url
      " . Write all of your review findings to docs/superpowers/reviews/"
      (format-time-string "%Y-%m-%d") "-" (p "slug") "-pr.md" q
      :ann "PR review written to a dated file")

(rrev "Review the revised PR" (p "") ". " q :ann "re-review after fixes")

(rbranch "Review the current branch as if it were a PR. The \"PR\" message is in " (p "docs/pr.md") "." q)

(rstack "Review the PR stack " p " . Use Opus subagents to review each individual PR while you coordinate and review the stack overall." q)

(rindep "Do your own independent review first. Only after that, read the existing comments on the PR (Copilot or other agents) and say which you agree with." q
        :ann "own review before reading Copilot")

(post (p (completing-read "Then: "
                          '("Post your findings as comments on the PR."
                            "Post each finding as an inline comment on GitHub."
                            "Post your findings as comments on the PR. Then fix them. Finally reply to the comments with references to the fixes' commits."
                            "Draft the review comments but don't post anything yet.")))
      q :ann "what to do with review findings")

;;;; Address / revise from another agent's review

(addr (p (completing-read "Header: "
                          '("Address this agent review:"
                            "Address these review findings and then merge the PR:"
                            "Revise the spec based on this agent review:"
                            "Revise the plan based on this agent review:"
                            "Revise the spec and plan based on this agent review:"
                            "Assess these comments on the updated spec:")))
      " " (p "Assess the validity of each comment; you can disagree with their suggestions.")
      n n (p (string-trim (or (ignore-errors (current-kill 0 t)) "")) body noinsert) "````" n body n "````" n q
      :ann "header + kill-ring review in a fence")

(addrpr "Here is their reply:" n n (p (string-trim (or (ignore-errors (current-kill 0 t)) "")) body noinsert) "````" n body n "````" n q
        :ann "relay the other agent's reply")

(aprc "Address the comments on the PR " (p "")
      ". Make changes as needed; consider alternative solutions to the ones suggested by the reviewer. "
      "After pushing, reply to each comment with a link to the commit that fixed it or the reason you didn't make a change." q)

(watch "Check the PR for inline comments in " (p "30") " minutes, then address any and respond." q)

(pushback "Consider both the proposed solutions and alternatives; don't just accept the reviewer's suggestions." q)

;;;; Spec -> plan -> implement

(spec "Draft the spec for: " p ". Write it to docs/superpowers/specs/"
      (format-time-string "%Y-%m-%d") "-" (p "slug") ".md and commit it." q)

(specrm "Read the README and write the spec for " (p "PR 1") ", " p ", from the roadmap. Write it to docs/superpowers/specs/"
        (format-time-string "%Y-%m-%d") "-" (p "slug") ".md." q)

(rspec "Review the spec "
       (p (my--agent-shell-read-superpowers-doc "specs")
          spec)
       ". Write your review to docs/superpowers/reviews/"
       (file-name-base spec) "-spec.md; do not edit the spec." q
       :ann "pick spec; review path derived from it")

(rplan "Review the revised spec "
       (p (my--agent-shell-read-superpowers-doc "plans")
          plan noinsert)
       (p (concat "docs/superpowers/specs/" (file-name-nondirectory plan)))
       " and implementation plan " plan
       ". Write your review to docs/superpowers/reviews/" (file-name-base plan)
       "-plan.md; do not edit the spec or plan." q
       :ann "pick plan; spec + review paths derived")

(wplan "Write an implementation plan for " p " based on the revised design spec "
       (p (my--agent-shell-read-superpowers-doc "specs")
          spec)
       ". Write it to docs/superpowers/plans/" (file-name-nondirectory spec)
       ". Commit both documents when done." q)

(impl "Implement the plan "
      (p (my--agent-shell-read-superpowers-doc "plans"))
      " "
      (p (completing-read "Execution: "
                          '("with whichever of subagent-driven or native execution you recommend"
                            "using subagent-driven development"
                            "using native execution")))
      " in a worktree. When you're finished, push and open a PR." q)

(impli "Implement the changes to close out "
       (p (my--agent-shell-read-gh-item "issue") url noinsert) url
       " . Work in a worktree, and push and open a PR when you're done." q
       :ann "pick an open issue via gh")

(plani "Plan how to resolve issue "
       (p (my--agent-shell-read-gh-item "issue") url noinsert) url
       " . If you group changes into multiple PRs, create sub-issues that can be tied to the PRs." q)

(which "Do you recommend subagent-driven or native execution for " (p "this") "?" q)

(fanout "Go ahead and start on " p ". I'll get other agents working on " p ". Use separate worktrees and PRs for each issue." q)

(inflight p " is in flight at the same time and should land first; don't touch what it changes." q)

(landed (p "PR N") " has merged. Make sure your worktree is up to date with main before continuing." q)

;;;; Guardrails (append to a request)

(noe2e (p (completing-read "Guard: "
                           '("Don't rerun the e2e."
                             "Don't rerun anything, just push when fixed."
                             "Don't run any e2e tests until I give you permission; I have a memory/compute-intensive job running."
                             "Push and update the PR without waiting for the e2e.")))
       q)

(cores "You can run the e2e now. Use " (p "10") " cores split between your subagents as desired." q)

(ro "Don't make any changes yet, just investigate what's involved." q)

(nollm "Don't run any LLMs without asking me first." q)

(wt "Work in a worktree; other agents are working in this repo." q)

(owner "You are the owner and long-term maintainer of this codebase. Breaking changes are acceptable; I'm the only user." q)

(nomem "Don't rely too heavily on lessons or memory; verify against the current code." q)

;;;; Git / PR housekeeping

(ship (p (completing-read "Ship: "
                          '("Commit and push."
                            "Push and open a PR."
                            "Commit the changes in logical commits, push, and open a PR."
                            "Commit to a branch, push, and open a draft PR with a note about running the tests before marking it ready for review."
                            "Merge the PR, update local main, and clean up the worktree."
                            "Merge on to main and propose what to address next."
                            "Commit directly to main; I've reviewed it and it's only documentation.")))
      q)

(mainmoved "Main has moved on. Merge main into the branch, resolve conflicts, and update the PR description if anything changed." q)

(cleanwt "Clean up all the git worktrees and branches in the repo that have been merged or are really outdated, and ask me about the rest. Check for uncommitted changes first and save them somewhere so they don't get lost." q)

(bump "Include a version bump and documentation update (including NEWS.md and AGENTS.md if relevant) at the end." q)

(changelog "Update the changelog under an `### Unreleased` heading and commit your changes in logical groupings." q)

;;;; Issues

(issue "Open a GitHub issue for " p " so it doesn't get lost. Don't make any changes now." q)

(triage "Review the open issues on GitHub and assess their current relevance. Rate each issue as definitely close / lean close / lean stay open / definitely stay open, and suggest what to prioritize next." q)

(closable "Investigate the current state of the repo as it relates to these issues. Can any be closed now? If they should stay open, say what's remaining and propose updates." n r q)

;;;; Investigate / decide

(inv "Investigate the source of this error. Don't make any changes yet." n n
     (p (string-trim (or (ignore-errors (current-kill 0 t)) "")) body noinsert) "````" n body n "````" n q
     :ann "kill-ring error in a fence")

(pros "Assess the pros and cons of the different approaches and give a final recommendation with your reasoning." q)

(est "Estimate the difficulty, benefits, and drawbacks of " p "." q)

;;;; Docs upkeep

(docsync "Ensure the README, AGENTS.md, roadmap, and other docs are up to date with the latest merged PRs." q)

(lessons "Review the lessons and CLAUDE.md and propose items for deletion or revision. Resist the urge to keep mountains of context." q)

;;;; Long runs / handoffs

(handoff "After " p " is complete, commit your progress, write a handoff document to docs/superpowers/handoff/"
         (format-time-string "%Y-%m-%d") "-" (p "slug") ".md for resuming the work, and stop." q)

(resume "Continue the work in progress. The handoff document is "
        (p (my--agent-shell-read-superpowers-doc "handoff"))
        "." q)

(away "I'll be away for about " (p "8") " hours. Keep working until you've pushed a PR; don't stop to ask unless you're blocked." q)

(limit "I hit my usage limit while you were working, but it has reset now. Please continue from where you left off." q)

;;;; R conventions I keep restating

(rstyle "Follow my R conventions: verb function names (FitQModel, not QModel); no default arguments; `new_data` for prediction methods; no `df` names; no single-function pipes; classed errors or snapshot tests instead of tests on error wording." q)


;;;; ------------------------------------------------------------------
;;;; best-refactor

agent-shell-mode agent-shell-viewport-edit-mode

:when (string-match-p "best-refactor" (agent-shell-cwd))

(rlibs "In each new shell, run `export R_LIBS=\"$PWD/extdata/R-lib\"` from the worktree root." q)

(bcheck "Run `scripts/check.sh` and then `scripts/e2e_test/run_e2e_test.sh --sanity --parts all` before opening the PR." q)

(brief "Background (from the session that started this one):" n p n n
       "Read `CLAUDE.md` first. Production builds are always mine to run." n n
       "Task:" n p n n
       "This is read-only: don't edit, create or delete files, commit, push, switch branches, install packages, comment on issues or PRs, or build any pipeline (no e2e, no `tar_make()`, no `./run_pipeline.sh`). In each new shell run `export R_LIBS=\"$PWD/extdata/R-lib\"` from the worktree root." q
       :ann "read-only side-session brief")


;;;; ------------------------------------------------------------------
;;;; hegel-port

agent-shell-mode agent-shell-viewport-edit-mode

:when (string-match-p "hegel" (agent-shell-cwd))

(native "Run `sh tools/check-native.sh` from the repository root after any change in hegelR/src." q)

(hcheck "Verify that Air formatting, lintr, and the full test suite pass, including with HEGEL_DEFAULT_PROFILE=workload and HEGEL_UNBOUNDED_CHOICES=1." q)

(ttsrc "The testthat source is available at `~/code/r-pkg-testthat/` for reference if that'd be useful." q)

(untracked "Leave " (p "docs/pr-r-frontend.md") " untracked." q)


;; (context-audit "Audit everything that was in your context before this message, and trace where each piece came from.

;; RULES
;; - Read-only. Don't change, create or delete anything.
;; - Never print passwords, keys, tokens or private environment values. Give the setting's name and write 'hidden'.
;; - Look only in the places listed below. Don't scan my whole home folder.
;; - If something blocks you, don't work around it. Mark it COULDN'T CHECK.
;; - Don't guess. 'I don't know' is a good answer.

;; STEP 1: LIST WHAT YOU CAN SEE
;; Go through your context from the top and list every separate block, including:
;; - system prompt, output style, and any text added to them
;; - project, user and company instructions;- memory
;; - skills, slash commands and agents
;; - tools, both fully loaded and listed by name only
;; - MCP servers and their instructions
;; - hook output and system reminders
;; - git status, date, operating system, folder, model and account details
;; - editor details, such as open files or selected text
;; - a summary or history from an earlier session

;; STEP 2: FIND WHERE EACH ONE CAME FROM
;; If CLAUDE_CONFIG_DIR is set, use that folder in place of ~/.claude.

;; Instruction files:
;; - CLAUDE.md, .claude/CLAUDE.md and CLAUDE.local.md in this folder and every parent folder
;; - CLAUDE.md in ~/.claude
;; - AGENTS.md and .claude/AGENTS.md in this folder and every parent folder. Say whether each loaded and why: no CLAUDE.md exists, it's imported or symlinked, or a setting turns it on
;; - every file these  or are symlinked to, following the whole chain
;; - rules in .claude/rules and ~/.claude/rules
;; - files for other AI tools: GEMINI.md, .cursorrules, .cursor/rules, .windsurfrules, .clinerules, .github/copilot-instructions.md. Say whether anything loads them here

;; Company-managed files (CLAUDE.md, settings and MCP):
;; - Mac: /Library/Application Support/ClaudeCode/
;; - Linux or WSL: /etc/claude-code/
;; - Windows: C:\Program Files\ClaudeCode\

;; Settings and add-ons:
;; - settings.json in ~/.claude, and settings.json and settings.local.json in .claude
;; - hooks, especially ones that run at session start or when I send a message
;; - output styles
;; - skills, commands and agents in .claude and ~/.claude
;; - installed plugins, and everything each one adds
;; - MCP servers from .mcp.json, ~/.claude.json, plugins and claude.ai connectors

;; Memory:
;; - this project's memory folder under ~/.claude/projects, including MEMORY.md

;; How this session started:
;; - the app that launched it: terminal, desktop, web, editor, or another tool
;; - launch flags that add prompts, folders, tools, settings or MCP servers
;; - names of environment variables that change Claude Code's behavior
;; - whether it was resumed, continued or compacted

;; STEP 3: REPORT
;; A. One table, biggest first:
;;    what it is | exact path or source | rough size | who controls it (me, the project, my company, a plugin or connector, the launching app, or Anthropic) | how to change it or turn it off

;; B. Give every row one status:
;;    - CONFIRMED: you see it in context and found its source
;;    - SEEN, SOURCE UNKNOWN: it's in context but you couldn't find the source
;;    - LOADS LATER: it only loads in certain folders, for certain files, or when used
;;    - MENTIONED ONLY: its path or name is in context, but its contents aren't
;;    - ON DISK, NOT LOADED: it exists but isn't in context
;;    - COULDN'T CHECK: you were blocked or lacked access
;;    For anything you say is in context, quote a few harmless words as proof.

;; C. List the places you checked that had nothing.

;; D. List duplicates, instructions that conflict and which one should win, and anything that looks out of date.

;; E. Name the 3 biggest things I could cut, and what I'd lose by cutting each.

;; Label all sizes as estimates. Use plain words and explain any technical term the first time you use it." n )
