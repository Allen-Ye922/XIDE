# XIDE: a lightweight AI agent IDE for Emacs

XIDE uses Emacs side windows to turn Emacs into a multi-agent IDE. The middle stays your normal editing area (`C-x 1` still works and never closes the panels); the XIDE panels sit on the left and right:

```
┌ AGENTS (always shown) ┐                  ┌ CHAT (focused agent) ────────┐
│ XIDE logo             │                  │ status · model · mode · tokens │
│ ◉ NEEDS YOU           │    your code     │ …streaming output…            │
│ ⚙ ACTIVE              │                  │ ❯ input                       │
│ ✓ STANDBY             │                  ├ GIT ──────────────────────────┤
├ LINK (models/usage) ──┤                  │ branch / changes / commit graph │
├ MAP (project map) ────┤                  └───────────────────────────────┘
└───────────────────────┘
```

Requirements: Emacs 29.1 or newer (30 recommended), `git`, and the **Claude Code CLI** (it runs on your Claude subscription, no API key needed). `curl` is only needed for API mode. No third-party Elisp packages are required; if magit is installed, `m` in the Git panel uses it.

## 1. Install (once)

Add to `init.el`:

```elisp
(add-to-list 'load-path "/path/to/emacs_ide/lisp")
(require 'xide)
(global-set-key (kbd "C-c a") 'xide-command-map)
(context-menu-mode 1)            ; optional: "Send selection to XIDE agent" on right click

;; optional: defaults for new agents (default: Claude Code subscription + your plan's default model)
(setq xide-default-model "opus"
      xide-default-effort 'high
      xide-default-mode 'edit)
```

## 2. Everyday use

### One XIDE = one project

XIDE organizes agents by project (the root folder of a product):

- **Open**: `C-c a a` (`M-x xide`). The first time, it asks for a project. The list shows projects XIDE has used (with their agent count), the project you are in, and other projects Emacs knows about; `+ other directory...` picks any folder. All agents of that project that were not destroyed are loaded, the frame title shows `XIDE · <project>`, and the AGENTS panel shows `⌂ <project>` next to the logo.
- **Every agent you create belongs to this project**, whichever branch or worktree it works on.
- **Work on another project**: `C-c a o` (`M-x xide-open-project`) and pick it. XIDE opens **a new Emacs frame in a separate Emacs** (its own XIDE) for that project. The two XIDEs are independent and can run at the same time.
- **A project is never open in two XIDEs at once**: if another XIDE already has it open, you are asked first.
- `C-c a q` hides all panels; agents keep running in the background. `C-c a a` brings them back.

### First run: link a model (your Claude subscription by default)

By default XIDE runs agents through the **Claude Code CLI** on your claude.ai subscription (Pro / Max): **no API key and no per-token billing**, it only uses your plan's quota.

1. Install Claude Code (skip if installed): `curl -fsSL https://claude.ai/install.sh | bash`
2. Sign in: `C-c a l` and pick **Claude Code**. If you are not signed in, XIDE runs `claude auth login`, which opens the browser; after you sign in with your claude.ai account, Emacs comes back to the front. If you are already signed in, your plan is shown right away.
3. The LINK panel shows `PRO · subscription · no API key`, plus how much of the plan's **5-hour** and **weekly** quota is used and when each resets (updated after every turn).

Each agent is one Claude Code session. Every turn starts `claude -p` in the agent's directory and the process exits when the turn ends (idle agents use no memory). The next turn, even after restarting Emacs, continues the same session with `--resume`, so the context is kept.

The chat header has three clickable chips, one for each per-agent setting: **model**, **mode** and **effort**. A change applies from the agent's next turn and is saved with the agent.

```
Claude Code ▸ opus ⇢ Opus 5.5   EDIT   ⚡high
```

**Model** (click the model chip, or `C-c C-m` / `C-c a m`) is picked in two steps: first the family, then the version.

```
Claude Code model:  sonnet    Sonnet - fast everyday coding  [5.5 · 5 · 4.6]
Sonnet version:     latest sonnet   always the newest - now Sonnet 5.5
                    Sonnet 5.5      claude-sonnet-5-5
                    Sonnet 4.6      claude-sonnet-4-6  · effort low/medium/high/max
```

- `latest` always uses the newest version of the family and follows new releases; the header shows the version actually in use after `⇢`.
- A specific version pins the agent to it; the header shows a name like `Sonnet 4.6`.

| Family | Versions | Notes |
|---|---|---|
| `default` | — | chosen by Claude Code for your plan |
| `fable` | 5.2 · 5.1 · 5 | most capable; **on Pro it needs extra usage credits** |
| `opus` | 5.5 · 5 · 4.8 · 4.7 · 4.6 · 4.5 | strongest everyday all-rounder |
| `sonnet` | 5.5 · 5 · 4.6 | fast, everyday coding |
| `haiku` | 5.5 · 4.5 | fastest, lightest on quota |
| `opusplan` | — | Opus while planning, Sonnet while editing |

Every version above was run on a Pro account. Older versions are left out because they are retired: Sonnet 4.5 and Sonnet 4 return an error, and Opus 4.1 silently runs the newest Opus instead.

Older versions accept fewer effort levels: Opus 4.5 only low/medium/high, Opus 4.6 and Sonnet 4.6 have no xhigh, and Haiku 4.5 has no effort setting (the header shows `⚡—`). The effort list only offers the levels the current model accepts; after switching to a model that does not accept the chosen level, the strongest level it does accept is used.

The LINK panel lists models by family. The family in use is highlighted, a pinned version shows as `sonnet · Sonnet 4.6`, and usage is summed over the whole family.

**Effort** is how hard the model thinks, and so how many tokens and how much quota a turn uses. Click the `⚡` chip to pick from a list, or step through the levels with `C-c C-e` / `C-c a e`:

| Effort | Good for |
|---|---|
| `auto` | the model's own default |
| `low` | quick questions; fastest and cheapest |
| `medium` | ordinary tasks |
| `high` | most coding work |
| `xhigh` | hard bugs, long tasks |
| `max` | cost is no object; heaviest on quota |

**Mode** (click the mode chip to pick from a list; `C-c C-t` steps through the modes but never lands on `yolo`):

| XIDE mode | Claude Code | Behavior |
|---|---|---|
| `chat` | no tools | conversation only |
| `plan` | `plan` | read-only; proposes a plan first |
| `edit` | `default` | every edit and command waits for your approval in XIDE (`y`/`a`/`N`) |
| `auto` | `acceptEdits` | edits are accepted; commands still need approval |
| `smart` | `auto` | Claude Code's safety check runs safe actions and still asks about risky ones |
| `yolo` | `bypassPermissions` | everything runs without asking; you confirm when switching to it |

Claude Code's file reads, edits and commands show up as XIDE `⟫ READ / EDIT / SHELL` lines and feed the MAP feature graph: XIDE asks Claude to write a `Feature: <name>` line before changing code, and the changes are grouped under that feature.

**API mode (optional)**: to also use API-key services (Anthropic API, OpenAI, Gemini, DeepSeek, OpenRouter, Kimi, Qwen, GLM) or a local Ollama, pick them with `C-c a l` too. OpenRouter signs in with OAuth and hands the key back automatically; the others open their key page, and once you copy the key XIDE picks it up from the clipboard and stores it. Keys are kept in auth-source.

### New agent

`C-c a n`. The project is the current XIDE's project, so it is not asked again. You answer:

1. **Branch** (git projects):
   - `● main  checked out`: a branch that is already checked out; the agent works in that directory (sharing your working tree).
   - `○ feature/x`: a local branch that is not checked out. XIDE creates a separate git worktree for it, so the agent continues that work without touching your checkout.
   - `☁ origin/y`: a branch that only exists on the remote. XIDE creates a local tracking branch and a worktree.
   - `+ new branch (own worktree)`: type a new branch name, then pick the branch to start from. XIDE creates the branch and a worktree.

   Worktrees go next to the repository by default, as `<repo>-xide-<branch>`; set `xide-worktree-directory` to put them elsewhere. When the project is a subfolder of a bigger repository, the agent works in the matching subfolder of the worktree.
2. **Agent name**: defaults to the branch name.
3. **Model**: family, then version, with your default preselected.
4. **Effort**: only the levels the chosen model accepts.
5. **Mode**: `yolo` asks for confirmation.

Pressing `RET` at each step keeps the default. The cursor then lands in the chat input: type the task and send it with `C-c C-c`. Every agent card shows `project ⎇ branch`.

### Working with agents

- **Approvals**: when an agent needs your approval it moves to the top of the AGENTS panel and blinks (the `NEEDS YOU` strip under the logo), and the mode line shows `XI[◉1]`. In the chat, `C-c C-y` approves, `C-c C-a` always allows that tool, and `C-c C-n` denies; you can also type a new instruction instead of approving. `C-c a w` jumps to the next agent waiting for you.
- **Switching agents**: click a card in the AGENTS panel or press `RET` on it, or use `C-c a s`. The Chat, Git, Map and Link panels all follow.
- **Send code to an agent**: select code and press `C-c a r` (or right click › `Send selection to XIDE agent...`), pick the agent and type a question (plain `RET` asks it to analyze the code). The message includes the file name and line numbers. `C-u C-c a r` puts the code in the chat input so you can write the question first.
- **Folding panels**: click any panel's title bar, or press `z` in the panel; `C-c C-z` in the chat.

### Picking up where you left off

**Start Emacs again, press `C-c a a` (`M-x xide`) and pick the same project** (the most recent project is first, so `RET` is enough). You are back where you were:

- Every agent of the project, including finished ones, is restored with its full conversation, change history (feature → file → function graph), tokens and cost.
- The agent you were looking at in this project is selected again.
- A turn that was still running when Emacs closed cannot be resumed; it shows as `STOPPED · interrupted by restart`. Send "continue" in the chat to carry on; the earlier context is kept.
- Worktrees and branches are ordinary git objects and survive Emacs closing.

Only **destroying** an agent with `k` (or `C-c a k`) deletes its record; if XIDE created its worktree, you are asked whether to delete that too.

All data lives in `~/.emacs.d/xide/`:

| Path | Contents |
|---|---|
| `projects/<project>/agents/<id>.eld` | each agent's conversation, state and change history |
| `projects/<project>/state.eld` | the agent last selected in the project |
| `projects/<project>/project.eld` | the project root and when it was last opened (for the project list) |
| `usage.eld` | tokens and cost per model (shared by all XIDEs; nothing is lost when several run at once) |

Agents saved under `agents/` by older versions are sorted into their projects on first start. To continue on another machine, sync this directory (project paths must match).

## 3. Keys

Global prefix `C-c a`:

| Key | Action | Key | Action |
|---|---|---|---|
| `a` | open XIDE (asks for a project the first time) | `q` | hide panels (agents keep running) |
| `o` | open another project in a new XIDE | `n` | new agent |
| `k` | destroy the focused agent | | |
| `s` | switch agent | `w` | jump to the next agent waiting for you |
| `i` | go to the chat input | `r` | send the selected code to an agent |
| `m` | switch model | `t` / `T` | cycle / pick mode |
| `e` / `E` | cycle / pick effort | `l` | link a model (browser sign-in) |
| `y` / `Y` / `N` | approve / always allow / deny | `z` | fold / unfold panels |
| `c` `g` `p` `u` | show / hide Chat / Git / Map / Link | `x` | export the Mermaid change graph |

Chat: `C-c C-c` send, `C-c C-k` stop, `C-c C-m` model, `C-c C-t` mode, `C-c C-e` effort, `C-c C-y` / `C-c C-a` / `C-c C-n` approve / always allow / deny, `C-c C-z` fold, `M-p` / `M-n` input history. Messages sent while the agent is working are queued and sent when the turn ends.

AGENTS panel: `RET` / click selects, `n` new, `y` / `N` approve / deny, `s` stop, `k` destroy, `r` rename, `j` / `p` move.

GIT panel: `RET` shows the diff, `o` opens the file, `s` / `u` stage / unstage, `m` magit, `g` refresh.

MAP panel: `TAB` expands / collapses a directory, `RET` jumps to the file, `u` finds references to a function, `c` collapses everything, `x` exports Mermaid, `g` refresh.

LINK panel: `l` sign in, `f` fetch the model list, `a` show all models, `r` refresh balances.

In every panel, `C` / `G` / `P` / `U` show / hide Chat / Git / Map / Link, `z` folds and `q` hides.

## 4. Panels

- **AGENTS**: grouped into `NEEDS YOU` (waiting for you; pinned to the top and blinking), `ACTIVE` (running) and `STANDBY` (finished / idle). Cards show the project and branch, model, mode and effort, the current action, elapsed time and a token sparkline.
- **CHAT**: the focused agent's conversation. The header shows status, model, mode, effort, tokens and cost; click the model, mode or effort chip to change it.
- **GIT**: branch, changed files (files the agent changed are marked `◂ai`) and commit graph of the focused agent's directory.
- **MAP**: `LOCK` shows the file and function the agent is looking at; `FEATURE GRAPH` shows feature → file → function; `TOPOLOGY` is the project tree, where directories with agent activity open automatically and show how many changes they hold.
- **LINK**: linked models. Claude Code shows your plan and its 5-hour and weekly quota; API providers show today's and this month's tokens and cost, the remote balance and progress against the monthly budget.

Where "which feature changed, and which files implement it" comes from: the agent's `edit_file` and `write_file` tools must give a `purpose` (the feature label). For every change XIDE records the file, line numbers, lines added and removed, and the function or class the change is in (the nearest definition, found with cross-language regexps). Nothing has to index the repository up front, so the overhead is close to zero.

## 5. Customization

```elisp
(setq xide-panel-layout
      '((agents left 0 0.40) (models left 1 0.22) (map left 2 0.38)
        (chat right 0 0.62) (git right 1 0.38))
      xide-left-width 38
      xide-right-width 86
      xide-initially-hidden-panels '(models)
      xide-worktree-directory "~/worktrees/"   ; put all worktrees here
      xide-theme 'xide-cyber)                    ; nil keeps your own theme
```

Claude Code:

```elisp
(setq xide-claude-program "/path/to/claude"                 ; found automatically by default
      xide-claude-extra-args '("--fallback-model" "sonnet")) ; extra arguments for every run

;; monthly budgets for API mode (USD)
(setq xide-provider-budgets '((anthropic . 50) (openai . 20)))
```

`xide-claude-model-families` holds the model families and versions offered in the picker, with the effort levels each version accepts.

Adding your own OpenAI-compatible service:

```elisp
(add-to-list 'xide-providers
             '(mycorp :name "MyCorp" :protocol openai
                      :url "https://llm.mycorp.com/v1" :env "MYCORP_KEY"
                      :models ("corp-large")))
```

Anthropic API defaults:

- Prompt caching is on (`cache_control: {type: "ephemeral"}`).
- Server-side refusal fallback is on for Opus 5.5, Sonnet 5.5 and Fable 5.x (beta `server-side-fallback-2026-07-01` with `fallbacks: "default"`); turn it off with `(setq xide-anthropic-server-fallbacks nil)`.
- Thinking blocks (with their signatures) are passed back unchanged.
- The agent's effort is sent as `output_config.effort`; `xide-anthropic-effort` sets a fallback for agents without one.

## 6. Responsiveness

- Model requests, git, grep and shell commands are all asynchronous; curl reads its headers from stdin, so keys never show up in `ps`.
- A panel is redrawn only when it is visible and its data changed, and several changes are merged into one refresh; hidden or folded panels cost almost nothing.
- Streaming output is inserted straight into the chat without redrawing the buffer.
- The animation timer only runs while an agent is running or waiting.

## 7. Demos and tests

```sh
emacs -Q -l /path/to/emacs_ide/demo/xide-demo.el         # demo on a local mock model, no API key needed
# opens the billing project (3 agents on 3 branches); C-c a o and pick shop-api for a second XIDE
emacs -Q -l /path/to/emacs_ide/demo/xide-demo-claude.el  # demo on your real Claude Code subscription (haiku)
make test      # ERT tests (local mock SSE server and mock Claude Code CLI)
make compile   # byte-compile with no warnings
```

## Known limitations

- Claude Code's multiple-choice questions (AskUserQuestion) have no dedicated UI in XIDE; Claude is asked to ask in plain text instead.
- A turn that is running when Emacs closes is interrupted; the session itself is kept, so sending "continue" carries on.
- The built-in price table only covers Claude models; other models only count tokens, and you can add prices to `xide-model-prices`.
- Official OpenAI and Anthropic quotas need an admin key and are not wired in; local usage counts are shown instead.
- Symbol detection is a regexp heuristic; it does not use LSP or tree-sitter.
