# XIDE: a lightweight AI agent IDE for Emacs

XIDE uses Emacs side windows to turn Emacs into a multi-agent IDE. The default look is the **cyber-cockpit**: a HUD bar across the top, the agent fleet and the worktree telemetry in a left column of cards, and the focused agent's console (the "PTY") in the main window:

```
 ❯x_ XIDE  AGENT COCKPIT v0.2.1  ·  FLEET 3 active  ·  PTY api  ·  SYS OK  ·  5H 12%  ·  CPU  ·  MEM
                                         
 ▾ ❯x_ AGENT FLEET          ◉ 1 waiting   PTY // api   RUNNING   git:(wt/x)   model  MODE  ⚡ effort
 ╭──────────────────────────────────╮    
 │ ▶ api [CLAUDE]       ⚡ RUNNING  │      ▌ ❯ rewrite the parser                          14:02
 │ task ▮▮▯▯▯ 2/5 · ctx ▮▯▯▯▯ 18%   │        ● Reading the grammar first.
 │ on wt/x  ·  parser.py  +48 −9    │          · Read   src/parser.py, src/lexer.py
 ╰──────────────────────────────────╯          ✎ Edit   src/parser.py  · parser   ✔ +48 −9
  ⏎ Focus   TAB Open   ? Keys              ✔ done · 3 tools · 1 file changed · 4m ──────────
                                         
 ▾ ◈ WORKTREE DIFF & TELEMETRY  (G)        ┌──────────────────────────────────────────────────┐
 BRANCH : wt/x (origin/wt/x)               │ ❯ Ask api…                                       │
 DELTA  : +48 -9 (2 files)                 │   C-c C-c Send   @ File   C-c ? Keys           │
                                           └──────────────────────────────────────────────────┘
  deepest backdrop: panels, status bar      one step lighter: console    lightest: composer card
```

The `❯x_` logo is a prompt in a rounded tile; its underscore is the fleet's status light: green when all is well, blue while an agent works, amber when one waits for you, red on an error. In a graphical Emacs it is drawn as an image and grows with zoom; a terminal shows the same marks as text.

Fleet cards show each agent's name, provider, status badge, task progress (from the agent's own task list: Claude Code's `TodoWrite` / `TaskCreate` / `TaskUpdate`), how full its context window is (tokens of the last request against the model's window), elapsed time, branch, the file it is on and its total diff. The fleet is an accordion: the selected agent and those waiting for you are open cards, every other agent is one line (status, name, what it is doing or its diff, time), and `TAB` opens or closes a card. In a graphical frame the cards' borders are drawn as images, rounded and exactly around their fill; with the fleet focused, the card under the cursor gets a cyan bar on its left (a terminal draws the borders with box characters and tints that card instead). Agents waiting for you (or whose subagents are) get a red-tinted card with a pulsing rim and come first, busy ones next, then the rest by age.

With several projects open, the fleet has a section per project, in the order you opened them, so nothing jumps around. Each section's title shows a small square in the project's color (the same one the HUD shows next to the current project), its name, and on the right how many of its agents run (`▶`), wait for you (`⚠`) and how many there are, with a hairline under it; the agents follow, ordered as above. `TAB` (or a click) on a title folds the section to one line: a status glyph per agent, and the name of one that waits for you. Focusing an agent of a folded project (with `C-c a w`, say) unfolds it. Files you open from XIDE go to a window beside the console, which keeps its place.

The console reads one turn at a time: your prompt on a blue band, the assistant's prose under a `●` (with `code`, **bold**, lists and code blocks styled), and its tool calls indented below it. Reads are dim and consecutive ones share a line; edits and commands stand out, an edit's result (`✔ +2 −1`, added first, as everywhere in XIDE) lands on its own line and command output goes under it. A long reply does not flood the console: past `xide-chat-fold-long` lines (24) it shows its first `xide-chat-fold-keep` (10) and a line `▸ 28 more lines`, even while it streams; click it (or `TAB` in the console) to show all of it, and `▴ show less` under it folds it again. `thinking…` only shows while it lasts, and a single footer closes each turn: `✔ done · 6 tools · 1 file changed · 38k↑ 590↓ · 12s`. Files are links (underlined): the ones the agent read, edited or wrote, and paths in its prose, in your prompts (`@src/a.py`) and in commands and their output. Click one (or put the cursor on it and press `RET`) and it opens in the floating viewer, an edit at the place it changed, `src/a.py:42` at line 42. Markdown tables are lined up into columns, their bars and header rule drawn as faint lines, and bold figures (**10.6x**, **8,898,497**) light up in the accent color. You type in an input box docked under the console: a window of its own, so it never moves while the agent writes, and the console above follows the new output (or stays where you scrolled back to read). The box is a floating card with rounded corners, a shade lighter than the console (lighter still, with a hint of blue, while you type in it), with the key hints below it, like the composer of a chat app. It is as tall as what you type (up to `xide-chat-input-max-height` of the chat) and follows the text size when you zoom. No completion pops up while you type in it. Type `@` to mention a file: a file picker opens in the agent's folder and the box gets `@src/api/routes.py` (relative to that folder); after a letter or digit, as in an e-mail address, `@` is just `@`, and `C-g` keeps a plain `@`. Typing in the console carries on in the box.

**Look.** No divider lines: each panel is a filled card with rounded corners (`xide-ui-corner-radius`, in pixels; 0 for square) on a near-black frame, and three backdrops, each a step lighter, set the parts apart. The side panels and the status bar sit on the deepest one, the console one step up, and the composer and the selected agent card float on the lightest. Few colors, each with one meaning: amber is "needs you" (WAITING, approvals, a question), red is "broke" (errors, failed checks), a quiet teal is "fine" (DONE, passed, SYS OK); work in progress is a muted blue, idle is grey, and everything else is the palette's greys. Diffs keep their green and red. Only an agent's state is colored: in the fleet a tinted label with no outline (the card is the only frame around it), in the console header a filled pill: `FOCUS PTY // name ✓ DONE  …/folder · git:(main) · model · mode · effort · auto`, the context in plain grey text with no backdrop. Title bars keep one neutral color, focused or not (the FOCUS pill says which panel has the keyboard), with a 1-pixel dark line under them. The fleet's title says how big it is (`9 units`) and the line under it how it is doing (`2 running · 1 waiting · 6 idle`); every duration in the fleet, on cards, subagent rows and one-line rows, ends in one right-aligned column. The side panels sit a few percent darker than the console, and their bottom edge is level with the input box's. In the fleet, the cards of the agents that are not selected are faded, all but their status badge, so the selected one holds the eye; cards have two columns of air inside their borders and a little room between them. In the console your messages sit on a block a few percent lighter than the background, a very dark vertical line ties one turn's prose, tool steps and footer together, with only half a line between them, and tool steps (Read, Edit, Run) are a shade under the prose: the files they touch and their `+1 −1` carry the color, so the eye lands on the answer. The cockpit hides the frame's menu bar and tool bar (`xide-hide-menu-bar`; F10 still opens the menus; they come back when XIDE quits), and its windows have no scroll bars, so the HUD is the top of the frame: brand and fleet on the left, system telemetry (SYS, CPU, MEM, Emacs) a step dimmer against the right edge. Key hints show only the everyday keys; `?` in the fleet or `C-c ?` in the input box shows them all (`xide-show-all-keys`). When the console is too narrow for its whole header, the least needed parts drop out first (tokens, automatic pipeline, effort, mode, branch, model, folder), so nothing is cut off at the edge. In a graphical frame, titles, the status bar and key hints use a proportional font (the first of `xide-ui-sans-fonts` installed: Inter, SF Pro, …), agent output and code a monospaced one (`xide-ui-mono-fonts`: Berkeley Mono, JetBrains Mono, Maple Mono, else your default font); the side panels are a little smaller than the console (`xide-ui-layer-heights`), the console has more line spacing, and every XIDE window has `xide-ui-padding` pixels of room at its edges. On a terminal the same layout is drawn in plain cells, in the nearest of the colors it has (256, 16 or 8: grays or black for the backdrops, green and red for diffs). Over ssh or in tmux Emacs may not know that yours shows them all: set `COLORTERM=truecolor` there. Its signs (`─ │ ●`) are one column wide in every locale, as terminals draw them unless told to double characters of ambiguous width; and where no locale is set, in a container say, XIDE takes the terminal for a UTF-8 one.

The worktree panel (branch, diff, touched files, recent commits) appears only when you ask for it: `G` in the fleet, a click on `git:(branch)` in the console header, or `C-c a g` shows it, and `G` in it (or `C-c a g` again) hides it. To have it open from the start, `(setq xide-initially-hidden-panels '(models map))`.

The previous two-column layout is still available: `(setq xide-style 'classic)` before `M-x xide` puts the agents, link and map panels on the left and the chat and git panels on the right.

Requirements: Emacs 29.1 or newer (30 recommended), `git`, and the **Claude Code CLI** (it runs on your Claude subscription, no API key needed). `curl` is only needed for API mode. No third-party Elisp packages are required; if magit is installed, `V` in the Git panel uses it.

## 1. Install (once)

**macOS, in one step:** `curl -fsSL https://raw.githubusercontent.com/Allen-Ye922/XIDE/main/mac/setup.sh | bash` installs what is missing (Homebrew, Emacs.app, the Inter and JetBrains Mono fonts, Claude Code), clones XIDE into `~/XIDE` (`XIDE_DIR=… bash` for elsewhere), compiles it and adds the lines below to your `init.el` (between `;;; XIDE begin` and `;;; XIDE end`, after a backup). Run it again to update.

Or add to `init.el` yourself:

```elisp
(add-to-list 'load-path "/path/to/XIDE/lisp")
;; Load XIDE only the first time you use it: Emacs starts as your plain Emacs.
(autoload 'xide "xide" nil t)
(autoload 'xide-command-map "xide" nil nil 'keymap)
(global-set-key (kbd "C-c a") 'xide-command-map)
(context-menu-mode 1)            ; optional: "Send selection to XIDE agent" on right click

;; optional: defaults for new agents (default: Claude Code subscription + your plan's default model)
(setq xide-default-model "opus"
      xide-default-effort 'high
      xide-default-mode 'edit)
```

Then run `make compile` in `/path/to/XIDE`, and again after each `git pull` (`make compile EMACS=/path/to/emacs` when `emacs` is not on your PATH): XIDE opens in about half the time, and Emacs does not go on using the compiled files of an older version.

### Windows

XIDE for Windows comes with its own GNU Emacs: download `XIDE-<version>-windows-x64-setup.exe` (or the portable `.zip`) from [Releases](https://github.com/Allen-Ye922/XIDE/releases) and start **XIDE** from the Start menu, or right-click a folder in Explorer and pick **Open in XIDE**. The installer needs no administrator rights. The first start compiles XIDE once (a few seconds). If Git for Windows or Claude Code is missing, a setup page installs them (`winget install Git.Git`, and `irm https://claude.ai/install.ps1 | iex` in PowerShell); then `C-c a l` signs you in.

`XIDE.exe` sets `HOME` to your user profile when it is not set, so Emacs, git and Claude Code share one home (`%USERPROFILE%\.emacs.d\init.el`, `%USERPROFILE%\.claude`). If you run XIDE from your own Windows Emacs instead, set `HOME` to `%USERPROFILE%` yourself: otherwise Emacs uses `%APPDATA%` and passes that on, and Claude Code won't find its sign-in. The floating terminal runs cmd in `shell-mode` (Windows Emacs has no pseudo-terminals); `xide-terminal-windows-shell` picks another shell.

Build it on Linux with `make windows` (needs `curl unzip zip emacs imagemagick gcc-mingw-w64-x86-64 nsis`): it downloads the official GNU Emacs Windows build, checks its SHA-256, and writes `dist/XIDE-<version>-windows-x64.zip` and `-setup.exe`. `EMACS_WIN_VERSION` picks the Emacs version (default `31.1_1`). Pushing a tag like `v0.2.0` makes GitHub Actions build both and publish them as a release (`.github/workflows/windows-release.yml`).

## 2. Everyday use

### Projects

XIDE organizes agents by project (the root folder of a product). One XIDE can have several projects open:

- **Open**: `C-c a a` (`M-x xide`). The first time, it asks for a project. The list shows projects XIDE has used (with their agent count), the project you are in, and other projects Emacs knows about; `+ other directory...` picks any folder of this computer (agents run here, so not one behind Tramp). All agents of that project that were not destroyed are loaded, the frame title shows `XIDE · <project>`, and the HUD shows `⌂ <project>`.
- **Add another project**: `C-c a o` (`M-x xide-open-project`, or `o` in the fleet) and pick it. Its agents join the fleet in a section of their own; the frame title reads `XIDE · <project> +1`. With `C-u C-c a o` the project opens in a separate Emacs (its own XIDE) instead.
- **The current project is the focused agent's.** The HUD shows it with its color mark (`⌂ ■ billing +1`). A new agent goes to the current project; `n` in the fleet puts it in the project of the section the cursor is in, and `C-u C-c a n` lets you pick (or open) any project.
- **Close a project**: `C-c a X` (`X` in the fleet). Its agents are saved and leave the fleet; they come back with their conversations when you open it again. If some are still at work, you are asked before they are stopped.
- **A project is never open in two XIDEs at once**: if another XIDE already has it open, you are asked first. Keys you press in another frame, or in the floating viewer, act on the frame that has the panels.
- `C-c a q` leaves XIDE: the panels close and Emacs gets its own theme, window seams and frame title back, so you are in your usual Emacs. Agents keep running in the background (the mode line shows `AI[...]` while they work); `C-c a a` brings the cockpit back.

**Zoom.** `C-x C-+` / `C-x C--` / `C-x C-0` (or Cmd +/-, or Ctrl + mouse wheel) in any XIDE window zooms all of XIDE together: panels, HUD, title bars, console and diffs. Cards, badges and borders are measured in the zoomed text, so nothing spills out, and the HUD drops its least important segments when they no longer fit. `C-c a =`, `C-c a -` and `C-c a 0` do the same from anywhere.

**Where are my keys going?** The panel that has the keyboard shows a `FOCUS` pill in its title bar, and its backdrop is a shade lighter. Move between panels with `C-x o` or a mouse click; `C-c a i` jumps straight to the chat input. `(setq xide-ui-show-focus nil)` turns the marker off.

XIDE never starts by itself: loading it changes nothing on screen until you press `C-c a a`. To keep your own theme even inside XIDE, `(setq xide-theme nil)`.

### First run: link a model (your Claude subscription by default)

By default XIDE runs agents through the **Claude Code CLI** on your claude.ai subscription (Pro / Max): **no API key and no per-token billing**, it only uses your plan's quota.

1. Install Claude Code (skip if installed): `curl -fsSL https://claude.ai/install.sh | bash`
2. Sign in: `C-c a l` and pick **Claude Code**. If you are not signed in, XIDE runs `claude auth login`, which opens the browser; after you sign in with your claude.ai account, Emacs comes back to the front. If you are already signed in, your plan is shown right away.
3. The LINK panel shows `PRO · subscription · no API key`, plus how much of the plan's **5-hour** and **weekly** quota is used and when each resets (updated after every turn).

Each agent is one Claude Code session. A turn runs `claude -p` in the agent's directory; the process starts when you begin to write (so your message does not wait for it, see [Responsiveness](#6-responsiveness)) and exits when the turn ends (idle agents use no memory). The next turn, even after restarting Emacs, continues the same session with `--resume`, so the context is kept.

The chat header has three clickable chips, one for each per-agent setting: **model**, **mode** and **effort**. A change applies from the agent's next turn, also when that is a message already waiting, and is saved with the agent. A stricter mode holds at once, also for an agent at work and for one that left a command running: from `yolo` to `edit`, say, and the next thing it wants to do is asked. (A command that already runs goes on; `S` stops it.) An agent of an API provider obeys `plan` and `chat` at once.

```
Claude Code ▸ opus ⇢ Opus 5.6   EDIT   ⚡high
```

**Model** (click the model chip, or `C-c C-m` / `C-c a m`) is picked in two steps, after the provider if you have linked several: first the family, then the version. `RET` alone keeps what the agent has.

```
Claude Code model:  sonnet    Sonnet - fast everyday coding  [5.6 · 5.5 · 5 · 4.6]
Sonnet version:     latest sonnet   always the newest - now Sonnet 5.6
                    Sonnet 5.6      claude-sonnet-5-6
                    Sonnet 4.6      claude-sonnet-4-6  · effort low/medium/high/max
```

- `latest` always uses the newest version of the family and follows new releases; the header shows the version actually in use after `⇢`.
- A specific version pins the agent to it; the header shows a name like `Sonnet 4.6`.
- A model that is not in the list yet can be typed as Claude Code knows it (its id, with `RET` twice).

| Family | Versions | Notes |
|---|---|---|
| `default` | — | chosen by Claude Code for your plan |
| `fable` | 5.2 · 5.1 · 5 | most capable; **on Pro it needs extra usage credits** |
| `opus` | 5.6 · 5.5 · 5 · 4.8 · 4.7 · 4.6 · 4.5 | strongest everyday all-rounder |
| `sonnet` | 5.6 · 5.5 · 5 · 4.6 | fast, everyday coding |
| `haiku` | 5.5 · 4.5 | fastest, lightest on quota |
| `opusplan` | — | Opus while planning, Sonnet while editing |

Every version above except Opus 5.6 and Sonnet 5.6, added when they came out, was run on a Pro account. Older versions are left out because they are retired: Sonnet 4.5 and Sonnet 4 return an error, and Opus 4.1 silently runs the newest Opus instead.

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
| `plan` | `plan` | read-only; hands in a plan, and carries it out once you approve it |
| `edit` | `default` | every edit and command waits for your approval in XIDE (`y`/`a`/`N`) |
| `auto` | `acceptEdits` | edits in the project are accepted; commands still need approval |
| `smart` | `auto` | Claude Code's safety check runs safe actions and still asks about risky ones |
| `yolo` | `bypassPermissions` | everything runs without asking; you confirm when switching to it |

Leave to edit, by the mode or by "always", is for ordinary files of the project. In every mode but `yolo` you are asked about a file outside it, and about one that programs take commands from (git's hooks and settings, Claude Code's, your shell's start-up files): the card says which with a `⚠`. "Always" on such a card (`C-c C-a`) also allows that one file.

**Plans.** An agent in `plan` mode reads, hands in its plan and waits for you. The chat shows all of the plan, from its top, with three buttons under it: `y` approves it, and the agent goes on in the mode it worked in before (`auto`, if it began with the plan); `a` approves it too, but the other way about edits (asked before each one, or not); `n` refuses it, and nothing is changed. Or type what to change: your words go back with the plan, and the agent hands in the next one in the same turn. As on any approval, a lone `y`, `a` or `n` sent from the input box is the button, and `C-c C-y`, `C-c C-a` and `C-c C-n` work from anywhere in the chat.

Claude Code's file reads, edits and commands show up as `Read / Edit / Run` lines and feed the MAP feature graph: XIDE asks Claude to write a `Feature: <name>` line before changing code, and the changes are grouped under that feature.

**API mode (optional)**: to also use API-key services (Anthropic API, OpenAI, Gemini, DeepSeek, OpenRouter, Kimi, Qwen, GLM) or a local Ollama, pick them with `C-c a l` too. OpenRouter signs in with OAuth and hands the key back automatically; the others open their key page, and once you copy the key XIDE picks it up from the clipboard and stores it. Keys are kept in auth-source (`~/.authinfo` unless you set `auth-sources`); a new key takes the old one's place.

The tools of an API agent are XIDE's own, and stay inside the project: only a link in the repository can lead a path out of it, and then you are asked, also before it reads. An edit keeps the file's line ends and encoding. A command has nothing to read, and is stopped after `xide-shell-timeout` seconds or 100 MB of output.

### New agent

`C-c a n`. The agent belongs to the current project (the focused agent's; `C-u C-c a n` to choose another). You answer:

1. **Branch** (git projects):
   - `● main  checked out`: a branch that is already checked out; the agent works in that directory (sharing your working tree).
   - `○ feature/x`: a local branch that is not checked out. XIDE creates a separate git worktree for it, so the agent continues that work without touching your checkout.
   - `☁ origin/y`: a branch that only exists on the remote. XIDE creates a local tracking branch and a worktree.
   - `+ new branch (own worktree)`: type a new branch name, then pick the branch to start from. XIDE creates the branch and a worktree.

   Worktrees go next to the repository by default, as `<repo>-xide-<branch>`; set `xide-worktree-directory` to put them elsewhere. When the project is a subfolder of a bigger repository, the agent works in the matching subfolder of the worktree. The branch and the worktree are made after your last answer, so `C-g` at any question leaves nothing behind. A repository without a commit has nothing to branch off yet: the agent works in its folder.
2. **Agent name**: defaults to the branch name.
3. **Model**: family, then version, with your default preselected.
4. **Effort**: only the levels the chosen model accepts.
5. **Mode**: `yolo` asks for confirmation.

Any part of a name will do (`login` for `feature/login-page`), `TAB` lists what there is, and `RET` alone takes the default, which the prompt names; so it is wherever XIDE asks for one of several. The cursor then lands in the chat input: type the task and send it with `C-c C-c`. Every agent card shows `project ⎇ branch`, the branch checked out there now.

### Working with agents

- **Approvals**: when an agent needs your approval it moves to the top of the AGENTS panel and blinks (the `NEEDS YOU` strip under the logo), and the mode line shows `XI[◉1]`. Its card there says what it wants to do (`Run npm test`, `Edit src/form.tsx`): `y` allows it, `N` denies. In the chat, `C-c C-y` approves, `C-c C-a` always allows that tool, and `C-c C-n` denies; you can also type a new instruction instead of approving. The card is then a step of the transcript that says whether you approved, without buttons. When an agent wants several things at once, you are asked about one after the other. `C-c a w` jumps to the next agent waiting for you.
- **Questions with options**: when Claude Code wants you to choose (one to four questions, each with a few options; it asks in every mode, `yolo` too), the chat shows a card. Click an option, press `C-c` and its number, or type in the input box: a number, an option's name, or an answer of your own. A single question is answered by the option you choose. Where there are several, or one that takes any number of options, choose first, then `C-c C-c` in the empty box (or `C-c C-y`) sends the answers. `C-c C-n` skips: Claude goes on with what it thinks best and says what it chose. In the fleet, the agent's card shows one question at a time: the number keys choose, `y` goes on to the next question or sends, `N` skips. Only what you type is taken as an answer; a report or another agent's message waits until the turn ends.
- **Switching agents**: click a card in the AGENTS panel or press `RET` on it, or use `C-c a s` and type part of its name (a plain `RET` there goes to the next one). The Chat, Git, Map and Link panels all follow.
- **Send code to an agent**: select code and press `C-c a r` (or right click › `Send selection to XIDE agent...`), pick the agent and type a question (plain `RET` asks it to analyze the code). The message includes the file name and line numbers. `C-u C-c a r` puts the code in the chat input so you can write the question first.
- **Folding panels**: click any panel's title bar, or press `z` in the panel; `C-c C-z` in the chat.

### Subagents and pipelines

Every task can be a pipeline: the agent that writes the code (the parent) plus subagents that check and complete its work. A subagent is an ordinary agent with its own console and session, working in the parent's directory. It starts with a prompt that carries the parent's task, the files it changed (run `git diff` for the details) and the reports of earlier stages, and it ends its reply with `VERDICT: PASS` or `VERDICT: FAIL`. In the fleet, subagents are rows at the bottom of their parent's card, like the `tree` command shows a directory: `├ REVIEW ✔ pass   sonnet · 1m`, `└ TEST ⠋ running`. Click a row (or `RET` on it) to open that subagent's console; its parent's card stays open while it is selected. A closed parent shows one tag per subagent, like `R✔ T✗`. Stages that have not started yet show on the parent's card as `pipe REVIEW ✔ → TEST ⠋ → DOCS ○`.

| Role | What it does | Writes files | Model tier | On FAIL in a pipeline |
|---|---|---|---|---|
| `review` | code review: bugs, edge cases, security, clarity | no (refused) | review | report goes to the parent to fix, then review again |
| `test` | writes tests for the changes and runs them | test files only | chore | a `debug` subagent fixes it, then test again |
| `debug` | finds the root cause of a failure and fixes it | yes (parent's mode) | code | stop |
| `security` | security audit | no (refused) | review | report goes to the parent, then audit again |
| `docs` | updates README, docstrings, comments | yes | chore | stop |
| `explain` | explains the changes for a human reviewer | no (refused) | chore | stop |
| `custom` | your own instructions | parent's mode | same | stop |

**Models by job.** Every agent XIDE starts on its own runs on the model of its job's tier, set in `xide-model-tiers`:

| Tier | Jobs | Default (Claude Code and the Anthropic API) |
|---|---|---|
| `plan` | mission planning, the final check of a mission | Fable 5.2, effort high |
| `code` | mission workers that program, `debug`, merge conflicts | Opus 5.6, effort xhigh |
| `review` | `review`, `security` | Opus 5.6, effort high |
| `chore` | `test`, `docs`, `explain`, `/btw`, the lead, mission items marked chore | Sonnet 5.6, effort medium |

`same` (the `custom` role) is the parent's model and effort. Change a role's tier in `xide-subagent-role-tiers`; a subagent's model can still be switched in its console (`C-c C-m`). Cards show the model each agent runs on. On a Pro subscription, Fable needs extra usage credits.

**Parallel stages.** A pipeline is written as stages separated by commas; roles joined with `+` run at the same time: `review+security,test` runs the reviewer and the security auditor together, then the tester once both are done. When several roles of a stage fail, the parent gets all their reports in one message, and only the roles that failed run again. Example run: `REVIEW ✔ + SECURITY ✗ → SECURITY ✔ → TEST ✗ → DEBUG ✔ → TEST ✔`.

**Automatic pipeline (off by default, chosen per agent).** Click the `⛓ auto off` chip in a main agent's console header (or `C-c C-o` there, `O` in the fleet, `C-c a O`) and pick `review`, `review,test`, `review+security,test`, `review+security,test,docs` or your own stages. From then on, every turn in which that agent changed files starts the pipeline when the turn ends; turns without changes, and the parent's own fix turns inside a pipeline, do not. The card shows `auto ⛓ review+security,test`. Choose `off` to stop it.

- `A` in the fleet (`C-c a A`, `C-c C-s` in a console): start one subagent for the agent at point.
- `v` in the fleet (`C-c a v`, `C-c C-p`): run a pipeline once, default `review,test` (`xide-pipeline-default`, or the agent's automatic stages). If the parent is still working, the pipeline starts when its turn ends.
- `O` in the fleet (`C-c a O`, `C-c C-o`, or click the `⛓` chip): choose the agent's automatic pipeline.
- `F` in the fleet (`C-c a F`, `C-c C-f`): send a subagent's report to its parent.
- `S` in the fleet (`C-c a S`): stop. On an agent whose turn is over, it cancels the pipeline (subagents stay). An agent that you stop at work has its pipeline cancelled as well: nothing of it sends the agent back to work.
- Fix loops are capped by `xide-pipeline-max-fixes` (default 2). Destroying a parent offers to destroy its subagents.
- Read-only roles get no write tools; on Claude Code the CLI is started with `--disallowedTools Edit,Write,MultiEdit,NotebookEdit` and any write request is refused. Each role has a `:shell` allowlist of commands that run without asking (`git diff`/`log`/`status` for reviewers, test runners for `test`); commands that chain programs (`;`, `&&`, `|`, `$(…)`) always ask.
- Roles live in `xide-subagent-roles`: add your own (`:label :color :mode :read-only :shell :on-fail :doc :prompt`, and `:side t` for a role that is no pipeline stage).

### The project's check

Give a project the command that tells whether it is in order, `make test` say, and XIDE runs it on what your agents do. No model has a part in that: a check that passes costs no tokens. `!` on an agent in the fleet (`C-c a !`, `C-c C-v` in its chat) asks for the command the first time, with a guess to confirm, and runs it on that agent's work. From then on it also runs by itself, after each turn in which an agent of the project changed files.

- **When it fails**, the agent gets the end of its output, fixes what it broke, and the check runs again, at most `xide-pipeline-max-fixes` (2) times; then you hear of it. An agent that changes nothing, and says why, is not asked again. What fails when you press `!` is only shown to you, with `send to …` beside it.
- **What you see.** The card says `check make test ⠋ 12s`, then `✔ 14s` or `✗ exit 2`, and the chat says the same. `output` there shows what it printed: `RET` on a line that names a place in a file goes there, `n` / `p` go to the next one or back, and `g` reads it again while the check runs. The phone has it on the agent's page, and is told that the agent has finished once the check is over, with how it went.
- **Where it runs.** In the agent's folder, in your shell, without asking: so it runs what your agents wrote, as `make test` does when you type it yourself. What git ignores (`node_modules`, `.venv`) is not in an agent's worktree; let the command see to that, as in `[ -d node_modules ] || npm ci; npm test`.
- **It stays out of your way.** It gives way to other programs (`nice`), writes into a file, and one runs at a time (`xide-check-parallel`). It waits while an agent works in its folder, and begins anew when one goes on there. It is stopped after ten minutes (`xide-check-timeout`), or by you: `S`, `C-c C-k`, or Stop on the phone. When you stop the agent at work, its check ends, too, and runs again once the agent has gone on and is done.
- **With reviews.** In a pipeline it is a stage like the others: `check,review`. An automatic pipeline has it first, so no reviewer reads what does not even pass, and what was changed after that is checked again in the end. `O` turns it off for an agent, `C-u` before `!` takes another command, or none at all.
- **Before you merge** (`J`), you are told when it failed, and the lead knows how it went. Your agents know that XIDE runs it, and need not run all of it themselves.

A mission's agents run no tests, and nor does XIDE by itself there: `!` on its card runs the check on all that the mission has put together, and `fix it in a new mission` begins one with what it printed. With `xide-mission-run-tests` each item is checked first of all when its worker is done; `check` in `xide-mission-checks` does that without letting the agents run tests.

### Missions: plan, build in parallel, merge

For work that splits into parts, start a mission: `C-c a M` (`M` in the fleet). A floating window opens: write the goal under the line, change `name:` (empty takes it from the goal; any language) and `branch:` (where it starts) if you like, and press **▶ Start mission** (click it, or `RET` on it; `C-c C-c` works too). **✕ Cancel** closes it and keeps the text. Git projects only. Four stages follow, shown on the mission's card as `PLAN ✔ → BUILD 2/4 → MERGE 1/4 → VERIFY`:

1. **PLAN.** A planner (the `plan` tier, read-only) reads the code and splits the goal into items. Each item has its own branch, its scope (the files it owns), the items it depends on, acceptance criteria, a test command and a tier: `code` for real programming, `chore` for mechanical work. Interfaces that several items share are written down as contracts. It reads the code the mission starts from: your checkout, or a worktree of the start branch when you have another one checked out. Workers start from the last commit, so the planner is told which files you have not committed.
2. **You review the plan.** When it is ready the card turns amber (`⚠ REVIEW · plan ready`). Press `D` on it: the plan opens in the floating window as plain text (`## ID` per item, then `title:`, `branch:`, `tier:`, `deps:`, `scope:`, `test:`, `accept:`, `task:`). Change anything, delete items, then press **▶ Build plan** at the top (or `C-c C-c`); **✕ Close** leaves the mission waiting. You can also tell the planner in its console what to change: a new plan in its reply takes the place of this one. Nothing is built before you say so.
3. **BUILD.** Each item gets a git worktree on `xide/<mission>/<item>` and a worker of its tier, at most `xide-mission-parallel` (3) at a time. An item that depends on others waits until they are merged, then starts from the merged result. Workers run in `xide-mission-worker-mode` (`auto`: edits are applied; read-only git runs without asking). When a worker is done, its checks run as a pipeline (`xide-mission-checks`: `review` by default); findings go back to the worker to fix. No agent of a mission runs the tests: you run them yourself. Set `xide-mission-run-tests` to let workers, the merge agent and the verify agent run them; it also brings back the `test` check (`review+test` for code items). A worker that finds the plan cannot work ends with `BLOCKED: <why>`; its item stops there.
4. **MERGE and VERIFY.** Items that pass are committed and merged, one at a time, into `xide/<mission>/integrate`. A conflict goes to a merge agent (the `code` tier) in that worktree. An item counts as merged when git has all its work there, whatever the agents say; if the merge agent gives up, the item fails and `T` merges it again. When every item is merged, a verify agent (the `plan` tier, read-only) checks the result against each item's acceptance criteria and looks for what the branches broke together. If it finds problems, `E` has the planner add items that fix them; or answer it in its console, and it looks again.

**Continue a mission.** To improve or extend what a mission built, press `+` on its card (`M-x xide-mission-continue`) and write only what to do next in the same window, already filled in with the name and the branch. This starts a new mission (`thing` → `thing-2`) from the earlier one's `xide/<mission>/integrate` branch by default (pick `main` instead if you merged it there already). Its planner is told the earlier goal, its items and the verify report, so it builds on that work instead of redoing it. Each round keeps its own plan, cost and verify; the card shows `continues thing`. For a small fix, a plain agent is quicker than a mission.

**Reuse a plan.** `I` in the fleet (`C-c a I`, `M-x xide-mission-import-plan`) starts a mission from a saved plan: pick the plan text file (the text that `D` shows, saved to a file), a name and the start branch. No planner runs and no model is used; the mission is `plan ready` at once, so `D` reviews it and `B` builds it as it is. The start branch must have at least one commit: a fresh `git init` repository needs `git commit --allow-empty -m init` first (a mission asks for it when you start one).

Nothing goes into your own branch until you say so. When a mission is verified, `J` on its card (`M-x xide-mission-merge`) merges `xide/<mission>/integrate` into a branch you pick (the start branch by default). It first shows what comes in (commits, `git diff --stat`) and asks. It stops without changing anything when that branch's checkout has uncommitted changes, and on a conflict, whose files it names. It fast-forwards when it can, else makes a merge commit, and never pushes. Run your tests before you press it, with `!` on the card for instance ([the project's check](#the-projects-check)): no agent of a mission runs them unless `xide-mission-run-tests` is set. The card shows a row per item (its tier as `O`/`S`, its state, its checks like `R✔ T✔`), the total cost of the mission, and what it needs from you. Keys on a mission card: `D` review and build the plan, `T` resume (retries failed and blocked items, continues agents stopped by a restart), `E` re-plan (the planner gets the blocked items' reasons, or what the verify agent found; merged items stay merged), `V` verify again, `J` merge into your branch, `+` continue with a new mission, `k` delete the mission. RET on an item row opens its worker's console.

**A blocked item.** A worker that cannot go on ends with `BLOCKED: <why>`, and the card shows why. Usually it needs an answer from you: RET on that line opens the worker; answer it, and the item is under way again (then checked and merged as usual). If the work is good as it is, `y` marks the item OK (approve, when nothing else waits for approval): its checks run first, or you merge it without them. `y` also takes a failed item you accept, and `T` sends a blocked or failed item back to its worker to try again. An item whose worker you deleted fails too: `T` builds it anew on a branch of its own, `y` merges what the worker left.

**Deleting a mission.** `k` on its card (or `C-c a k` on its planner) deletes every agent of the mission (workers and their checks too), its worktrees, and its `xide/<mission>/` branches. Work that is not committed yet is committed to its branch first, and branches whose work is not in your branch yet are kept unless you say so. (`M-x xide-mission-cleanup` does the same to the worktrees and branches, and keeps the agents.)

### The lead: one agent that keeps track of the others

When you start agents of your own instead of a mission, `h` in the fleet (`C-c a h`) opens the project's **lead**. The lead is an agent that knows the others and acts on them for you. Ask it in your own words: "how far are they?", "what did ui-fix change?", "merge everything that is done into main", "tell api to rebase onto main". A project has one lead: the first `h` makes it, later ones open it again. It runs on the `chore` tier (Sonnet 5.6, effort medium); `C-c C-m` switches its model like any agent's. Its card heads the project's section: `lead [LEAD] … leads 3 agents · on main`.

The lead writes no code. These are its tools:

| Tool | What it does | Asks you |
|---|---|---|
| `fleet` | every agent of the project (not mission workers): what it was asked, its status and task list, the files it edited, its branch against the target branch (commits ahead and behind, uncommitted files), its checks and the end of its last reply; then the missions | no |
| `agent_log` / `agent_diff` | one agent's recent conversation / its changes against the target branch | no |
| `merge_preview` | what merging agents would bring: commits, files (new ones too), fast-forward or merge commit, conflicts. Like `merge_agents`, it takes them one at a time in order, so it also finds two agents that conflict with each other | no |
| `wait_for_agents` | XIDE tells the lead when the agents it names end their turn, so it waits without polling (a lead you stopped is told after its next turn: it does not go on by itself) | no |
| `tell_agent` | a message to an agent (queued while it works), marked as coming from the lead | yes |
| `stop_agent` | stops an agent's turn | yes |
| `merge_agents` | merges agents' work into the target branch | yes |

"Asks you" holds in every mode but `yolo`, and until you always allow that tool (`C-c C-a`). In `plan` mode the lead keeps only the tools that look.

**Merging.** The target is the branch checked out in the project's folder, unless you name another. The lead runs `merge_preview` first and tells you what comes in. `merge_agents` asks you, then merges one agent at a time, in the order given:

- Work an agent left uncommitted in a worktree XIDE made is committed first. In a folder XIDE did not make, the lead asks you to commit it there.
- An agent still working, or waiting for you, is left out.
- Nothing is merged while the target's checkout has uncommitted changes.
- It fast-forwards when it can, else makes a merge commit.
- You can go on meanwhile, in the project's folder too: what you change, stage, commit or merge there stays. If you stop the lead, git finishes what it is at and nothing more is merged; the lead's console says how far it came.
- Git works the merge out in its own store first, so a conflict touches none of your files; it ends that agent's merge and leaves the target branch as it was. The lead can then tell the agent to merge the target into its own branch and resolve the conflict, wait for it, and merge it again.
- Your hooks and settings count. Where a hook looks at merge commits (`pre-merge-commit`, `prepare-commit-msg`, `commit-msg`), or you have set `merge.ff` and the like, git merges in the folder itself, as it does with a git older than 2.38; when the hook refuses, only what git has written for that merge is taken back.
- A file of yours that git ignores (`.env`, say) is not overwritten, as git itself would do without a word, when the branch has one of that name: nothing is merged, and you are told which one to move away.
- It never pushes and runs no tests: run them yourself before you push.

**What the lead does not do.** It does not start agents. It never approves or denies another agent's action: it tells you what the agent waits for. It reports on missions but does not run their workers (`J` merges a mission). Its own approvals work like any agent's: `y` / `n` in Emacs, or on the phone, where its card comes first, tagged `LEAD`, and a message it wants to send is shown in full.

On Claude Code, the lead's tools are an MCP server inside XIDE. The CLI gets `--mcp-config` with a server of type `sdk`, and the MCP messages travel over the session's own pipe, so no port is opened. The tools that look are listed in `--allowedTools`; the others go through XIDE's approval like any tool. On the API providers they are ordinary tools.

### Remote control from your phone

XIDE can serve a page made for a phone: **Needs you** (approvals with the full command or the diff, whole plans, questions with their options, errors, missions waiting for you), the **Fleet** by project, and each agent's conversation with a box to answer. Approve, deny, always allow, reply, stop, change an agent's mode, build a reviewed mission plan, resume or re-plan one. The mode sits on every approval card and in the agent's header: switch to `auto` or `yolo` and you stop approving one by one (`yolo` asks first), and what is waiting is approved at once when the new mode would have let it through. A verified mission can be merged into its start branch from the phone (it shows the commits and files first, and merges exactly what it showed) or continued with a new mission: write what to do next and press Start. The page follows XIDE's colors and can be added to the iPhone home screen like an app.

The server listens on `127.0.0.1` only (`xide-remote-port`, 8765). It is a small process of its own (this same Emacs in batch mode, about 30 MB) that starts and ends with XIDE, so the phone gets an answer also while Emacs is busy. The phone reaches it through [Tailscale](https://tailscale.com), which also gives it HTTPS (an iPhone needs HTTPS to install the page on the home screen):

```bash
# on the machine that runs XIDE, once
curl -fsSL https://tailscale.com/install.sh | sh
sudo tailscale up
tailscale serve --bg 8765        # https://<machine>.<tailnet>.ts.net -> 127.0.0.1:8765
```

Install Tailscale on the iPhone too and sign in to the same account. **Use 1.106.3 or later there:** earlier versions can hang after the phone has slept until you turn Tailscale off and on in its app ([#19504](https://github.com/tailscale/tailscale/issues/19504)), and stop for a minute or two again and again while another computer of your tailnet is offline ([#21773](https://github.com/tailscale/tailscale/issues/21773)). Then:

1. `C-c a R` opens the remote panel; `p` starts the server and opens a pairing for 10 minutes. The panel shows the address (asked from Tailscale; set `xide-remote-url` to choose it), a QR code when `qrencode` is installed, and an 8-character code.
2. On the iPhone, open the address in Safari, Share → **Add to Home Screen**, and open XIDE from the home screen. (Home-screen apps keep their own storage on iOS, so pair from there, not from Safari.)
3. Type the code. The phone gets its own token; XIDE keeps only its hash (`remote-devices.eld`). `C-u p` pairs a phone that can only look; `D` revokes a device, and its open page is cut off at once (within 15 seconds when another open XIDE serves the phones).

**Architecture on the phone.** `◈ Map` in an agent's header (or next to a project in Fleet) shows its project's diagram: the summary, the groups with their components, files and dependencies, and what this agent edited and read. Tap a component to see what it uses and what uses it; the rest fades. A control device can draw it, or draw it again, with one Claude Code run on the computer.

**Replies on the phone.** A reply appears while it is written, as in Emacs: a phone that shows the agent gets the next words up to five times a second. Only what changed is drawn again, so what you read, select or type stays where it is. (Where the page has to do without its WebSocket, a reply appears when it is complete.) As you begin to write to an agent, its Claude Code starts, as it does in Emacs (see [Responsiveness](#6-responsiveness)). What you send an agent at work stands below its reply, marked `queued`, until its turn ends.

**Subagents on the phone.** An agent's subagents (review, test, `/btw`…) are rows of its card in Fleet, as in Emacs: how each did (✔ pass, ✗ fail, ● running, ⚠ needs you), its model and its time; checks of a pipeline that have not started yet are on a `pipe` line. Tap one to open it. An agent's page lists its subagents at the top; a subagent's page leads back to the agent it works for (`↰`) and to the other subagents, itself marked.

**Questions on the phone.** The options Claude Code gives you to choose from are buttons, with their descriptions and previews. A tap answers a single question; where there are several, or one that takes any number of options, choose first and press **Send**. Each question also has a box for an answer of your own, and **Skip** lets Claude go on without one. What you chose is kept on the phone until you send it. A message you were writing when the question came is not taken for the answer unless you say so.

**Tables on the phone.** The columns of a table in a reply line up, with Chinese in them, too. A table gets as narrow as the screen; where that would leave a word or two on a line, swipe it sideways: the first column stays in sight, and the right edge fades as long as there is more. What is drawn with characters in a code block (boxes, `+---+`, columns made with spaces) keeps its columns and scrolls the same way; other code still wraps.

**Blocked items from the phone.** A blocked or failed item shows why, with **Reply** (opens its worker), **Mark OK** (its checks run, then it is merged) and **Merge as is**. Deleting a mission is only done in Emacs.

**After a restart.** Once a phone is paired, the server starts by itself whenever XIDE opens (`xide-remote-start-with-xide`: `paired` by default, `t` always, `nil` only from the panel with `c`). Pairings are kept, so the phone connects again without a new code. While XIDE is closed the phone keeps showing what it had last, and it connects by itself when XIDE is back. When XIDE was updated, the open page takes its new version by itself; what you were typing stays.

**When the connection drops.** A phone that slept, or moved to another network, comes back with a connection that looks open but is dead. The page asks for a sign of life and opens a new connection when none comes within a second, so it is up to date again about two seconds after you look at it. What you tap meanwhile is sent as soon as there is a connection, and never done twice; if there is none for a minute and a half the page says that it was not sent, and a message stays in its box. The page keeps what it showed last, says `reconnecting…` at the top, and explains what takes longer:

| The phone says | What it means |
|---|---|
| `XIDE is busy · 8s` | The connection is fine. Emacs is doing something that holds it up, such as a long command of another package; what you tap is done right after. |
| XIDE is not running on the computer | The computer answers, but XIDE is closed there. |
| The phone's side of XIDE was turned off | `C-c a R`, then `c`, turns it on again. |
| Nothing answers for XIDE | XIDE is closed on the computer, or the phone's network or Tailscale is off; the page cannot tell which. |
| No answer from the computer | Nothing gets through. Turn Tailscale off and on in its app on the phone; if that does not help, the computer sleeps or is offline. |
| This phone has no network | It connects by itself once there is one. |

`C-c a R` shows which phones are online and how the last connections went. `remote-connections.log` in XIDE's data directory keeps more of them: when a phone came back, after how long and why, and when Emacs kept the phones waiting and with what. The panel also says when Tailscale is not connected on the computer, does not pass the phone on to XIDE, or when its key of this computer is about to expire (then no phone gets through).

The server is started again if it ends, and takes the port as soon as another program lets go of it. When it cannot have its own process, or with `(setq xide-remote-relay nil)`, Emacs answers the phones itself, as far as it is not busy. While XIDE is open, its questions are always asked in the minibuffer, also after a mouse click: a dialog box would stop everything in Emacs until you answer it, the agents and the phones included.

Every action from a phone is written to `remote.log` in XIDE's data directory and shown in the agent's console (`📱 Approved from iPhone app: …`). Approving a command shows it in full and asks again. A button answers for the call that its card shows: when the agent no longer waits for that one, nothing is approved and the page says so.

**Notifications.** In the panel, `L` makes a random ntfy topic; subscribe to it in the [ntfy](https://ntfy.sh) app and `B` sends a test. XIDE then pushes "NAME needs approval", "NAME asks you a question", "NAME is waiting for you", "NAME stopped with an error", "NAME finished (3m)" (top-level agents, turns of at least `xide-remote-notify-done-after` seconds) and "Mission X needs you" / "verified" (`xide-remote-notify`). Only the name of the agent or mission goes out, never the project's, code or conversation. Tapping one opens that agent on the phone. Nothing is sent while you are at the keyboard; what needs you then is sent once Emacs had no input for 60 seconds (`xide-remote-notify-away`), if it still does. `xide-remote-ntfy-server` can point at your own ntfy.

**Keeping the machine awake.** A phone cannot reach a computer that sleeps, nor wake it. While the server runs, XIDE keeps the computer awake (`xide-remote-inhibit-sleep`: `t` by default, `always`, or `nil` for never):

- while an agent works or waits for you, and while a phone shows XIDE;
- for 60 minutes after that (`xide-remote-awake-after`, 0 for not at all), so that you can still look and answer once the phone says that an agent is done. Not while you are using Emacs yourself.

It holds `systemd-inhibit --what=sleep:idle` (Linux) or `caffeinate -i` (macOS) for that. A laptop still sleeps when you close its lid. Suspending by hand works too, but Linux then asks for your password first. On Linux, logind allows this to a user logged in at the desktop. Without a desktop session (Emacs started by systemd, reached over SSH), the panel shows "not allowed by the system". Then either turn off automatic suspend, or allow it with a polkit rule (`/etc/polkit-1/rules.d/50-xide-inhibit.rules`, with your user name):

```js
polkit.addRule(function (action, subject) {
  if ((action.id == "org.freedesktop.login1.inhibit-block-sleep" ||
       action.id == "org.freedesktop.login1.inhibit-block-idle") && subject.user == "you")
    return polkit.Result.YES;
});
```

**Running XIDE with no one at the desk (Linux).** Emacs ships a systemd unit:

```bash
systemctl --user enable --now emacs      # emacs --daemon at login
sudo loginctl enable-linger $USER        # ... and at boot, before anyone logs in
```

Then `emacsclient -e '(xide-remote-start)'`, or open XIDE once with `emacsclient -c` (with a paired phone the server starts with it). When the server starts in a daemon that has not opened XIDE, it brings back the projects that were open last time. `emacsclient -c -e '(xide)'` (or `-t` over SSH) shows the same XIDE when you are back. With both open at once, XIDE is drawn for the window you type in: its size, and graphical or not.

### Side questions: `/btw`

Type `/btw QUESTION` in a chat's input box (or `C-c C-b`, `C-c a b`) to ask something on the side without interrupting the agent. A read-only `btw` subagent answers it in the floating window while the agent carries on; nothing of it enters the agent's own conversation. It runs in `yolo` mode, so it never stops for an approval: it has no tool that edits files, and the commands it runs to look things up run without asking (its prompt tells it not to change anything). Set `:mode` of `btw` in `xide-subagent-roles` to `edit` to approve its commands yourself. On Claude Code the side thread starts as a fork of the agent's session (`--resume … --fork-session`), so it knows everything the agent has seen; other providers get the recent conversation as text (up to `xide-btw-context-limit` characters). Type follow-ups in the floating window's own input box; `C-c q` closes it. The next `/btw` replaces a side thread that has finished, so they do not pile up in the fleet.

### Claude Code's own subagents and background commands

Claude Code sends out subagents of its own (its `Agent` tool), and starts commands in the background. Its model ends its turn meanwhile, and goes on by itself once one of them is through. XIDE waits for that:

- **While a subagent is out, the agent is at work.** The line under the turn names what is in the background, and the step that sent a subagent out shows how far it is (`◇ Agent check the tests   7 steps · Running npm test`) and in the end how long it took. When a subagent wants to do something that needs your approval you are asked as usual; the card says which one asks. A message to the agent goes out at once, and the subagents go on.
- **A command left running** (a dev server, a long build) does not hold the agent up. The agent is done, the line under its turn and its fleet card say `still runs: …`, and `S` or `C-c C-k` stops it. If the command ends by itself the agent hears of it and goes on. In a mission or a pipeline the next step waits for such commands, unless the agent has given its verdict, for at most ten minutes (`xide-claude-command-wait`); what still runs then is stopped.
- Both are part of the agent's Claude Code: they end when you stop the agent or destroy it, when it goes on with another provider's model or in `chat` mode (its chat says what was stopped), and when you quit Emacs.

### Your language server, for your agents

Where you work on a project with a language server (eglot, which comes with Emacs, or lsp-mode), the project's agents can ask it, too, instead of searching the files for a name:

- **`definition`** tells where a symbol is defined, with the code there, **`references`** every place that uses it, with its line, and **`diagnostics`** the errors and warnings in the files that the agent has changed, or in a file or folder that it names, without a build. In the chat these steps read `Find`, `Uses` and `Errors`.
- **Nothing to set up.** The agents have them as soon as a server runs for their project: open one of its files and `M-x eglot`. They only look, so you are not asked. XIDE starts no server by itself, and where none runs it does not even load this. Claude Code gets them from inside your Emacs, without another process, and looks them up when it needs them: until then they cost next to no tokens.
- **Emacs does not wait for it.** The server is asked in the background, and one that has not answered after ten seconds is left alone; the agent hears that. A file that you have not open is shown to the server for that moment, without making a buffer.
- **An agent in a worktree of its own** asks the server of the project's folder. It gets the lines as they are in its worktree, and has no `diagnostics`, as the server does not see what it changes there. `M-x eglot` in a file of the worktree gives it a server of its own.

`(setq xide-agents-use-language-server nil)` turns this off.

### When the network drops

A turn cut off because the network went down does not end in an error, and you do not have to say "continue" once it is back. The agent stays at work, marked `↻ OFFLINE` in its console header, on its fleet card and on the phone, and XIDE checks whether its API answers again: after 5 seconds, then 10, 15, and every 30 after that (`xide-net-check-intervals`). Each check is a HEAD request to the API's host, which never holds up Emacs. Once the API answers, the turn carries on by itself. A Claude Code agent resumes its session and is told that the connection was lost and to continue where it stopped (`xide-net-continue-prompt`). An API agent asks again for the reply that was cut off, and drops the part of it that had already arrived. The console says `Offline (…)` when the agent starts waiting and `Network is back (offline for 2m): continuing` when it goes on.

- **What counts as the network.** On Claude Code: the CLI giving up because it could not reach the API (`Can't reach the API server`, `Connection refused`, `Connection dropped`, a request that timed out). On API agents: curl's DNS, connection and timeout errors. These still end the turn with the error, as before:
  - a bad key;
  - an overloaded API (529);
  - a rate limit of an API provider ([your Claude plan's limit](#when-you-reach-your-plans-usage-limit) is another matter);
  - a server on your own machine (a local Ollama) that does not answer.
- **Claude Code retries first.** Claude Code retries by itself first; the console shows `API unreachable - retry 3/10` meanwhile. XIDE starts waiting only once Claude Code has given up.
- **A connection that dies without a word.** A router restarting or a laptop moving to another Wi-Fi can kill a connection mid-reply without any error: the reply just stops coming, and Claude Code would notice only after ten minutes. After `xide-net-stall-seconds` (90) without a word from the model, XIDE checks the network. If the network is down, XIDE gives that reply up and waits as above. If the network works, the model may just be thinking, and it is left alone. A tool that is running (tests, a build) is never suspected.
- **Messages and Stop.** A message you send while the agent waits is queued and sent after the turn, as usual; it also makes XIDE check the network right away. `C-c C-k` (Stop) ends the wait.
- **When XIDE cannot check.** Behind a gateway or proxy that only Claude Code's own settings know, no check of XIDE's gets through. A silent reply is left alone then, and a turn that failed is tried again after 30 seconds, then a minute, two, and so on.
- **When it gives up.** After `xide-net-max-resumes` (5) failures in a row with no answer from the model, the turn ends with the error: something other than the network is wrong.
- **Turning it off.** `(setq xide-net-resume nil)` turns all of this off.

### When you reach your plan's usage limit

Claude Code runs on your plan, which allows so much in five hours and so much in a week. When that is used up, a turn does not end in an error, and you need not come back for it: the agent waits until the limit is reset, and then carries on by itself where it stopped. Until then it is marked `◷ LIMIT` with the time (`resumes at 14:20 · usage limit`) in its console header, on its fleet card and on the phone, and the HUD shows that time beside the 5-hour quota. What comes after it in a mission or a pipeline waits as well. Meanwhile nothing runs and nothing moves: an agent that waits costs nothing.

- **At the reset** the agent resumes its session, and is told that the limit was reached and to check what is already done (`xide-limit-continue-prompt`). Several agents go on one after the other, two seconds apart.
- **Sooner**, when you bought more usage, say: `C-c C-r` in its chat (`T` in the fleet), or a message to it, tries at once. If that gets an answer, all others that wait for the same limit go on, too; if not, it waits as before. Where only one model is used up (Opus, say), choose another with `C-c a m`, and the agent carries on with it right away.
- **When it does not wait.** The turn ends with the error if the reset is more than a day away (the weekly limit, often), if Claude Code does not say when it is, and at the fourth limit in one turn. `T` continues it later. `xide-limit-resumes` (3) is how often a turn goes on by itself; with 0 no agent waits.
- **What it takes.** Emacs has to be open and the computer awake. One that sleeps at that time carries on when it wakes up; after Emacs was closed, [`T` does it](#continuing-a-stopped-agent). `C-c C-k` (Stop) ends the wait.

### Continuing a stopped agent

An agent you stopped (`S`, `C-c C-k`), whose turn failed, or that was at work when Emacs closed goes on with one key: `T` on it in the fleet, `C-c C-r` in its chat, `C-c a T` for the focused agent, or **Continue** on its page on the phone. It is told to continue from where it stopped and to check what is already done (`xide-resume-prompt`), in the same conversation. For an agent of a mission under way, `T` carries the whole mission on. A message you had queued when you stopped it is not sent: it is back in the input box (on your phone, if you stopped the agent there).

Stopping a Claude Code agent also ends the command it is running (tests, a build). Claude Code deletes its conversations after a while (30 days by default); when an agent's is gone, its next message starts a new one, and the chat says so.

### Taking back a turn

`C-c C-u` in an agent's chat takes back what its last turn changed in your files; once more, and the turn before that goes back too. `C-u C-c C-u` brings the changes back. `Z` on the agent in the fleet and `C-c a Z` do the same, and `↶ undo`, under each turn that changed something, takes back that turn alone. An agent at work is stopped first, if you say so.

- **What goes back.** All that changed in the repository while the agent was at work, also what its commands did (a formatter, a code generator, an `rm`), and what its checks added afterwards: tests, docs. The files are as they were when the turn began, with what you had not committed.
- **What stays.** What you saved in Emacs meanwhile, or have not saved yet; what another agent was at in the same folder; and what has changed again since. Where that is in another part of the file, only the turn's own change is taken out. The chat names the files that went back, and those it left alone, with the reason. Commits stay, and your index and stash are left as they are. Where git went to another commit in the turn (a checkout, a pull, a merge), there is no way back, and XIDE says so.
- **The agent hears of it** with your next message.
- **How.** Git takes a snapshot of the files when a turn begins and one when it is over, in the background: nobody waits for it. In a repository of 30,000 files that takes git 0.04 s, or 0.06 s when something has changed, and Emacs 1 ms. They are in the repository's git folder (`.git/xide`), apart from git's own, and only you can read them; those of this week and last week are kept. So you can take back a turn after Emacs was closed, too, up to 20 of each agent.
- **Where not.** Without git there are no snapshots. Files that git ignores, files larger than 5 MB, repositories within the repository and a folder with thousands of new files (a `node_modules` that git does not ignore) are in none, and stay as they are. What another program changed in the repository meanwhile looks like the agent's work, and goes back with it. A mission has a branch of its own, and a commit for each step, instead. `(setq xide-undo-snapshots nil)` turns all this off.

### Reviewing what an agent did

`C-c C-d` in an agent's chat (`d` on it in the fleet, `C-c a d`) shows all that it has changed, side by side. For an agent on a branch of its own that is what differs from the branch it will be merged into, committed or not, new files too; for one in your own folder, what is not committed. `b` switches between all of it and what is not committed, and `C-u` before the key shows only the last turn, as does `◈ diff` under each turn. You say what you think of it right there:

- **`c` makes a remark** on the line at point, on the lines you selected, on a file (on its title, or in the list of files) or on all of it (at the top). It stands under the line until you send it; `c` on it changes it, and an empty text takes it back. Your remarks are kept with the agent, also when you close the diff or Emacs. When the files change meanwhile, a remark goes where its line went.
- **`C-c C-c` sends them all**, in one message, each with the file, the line and the code it is about. An agent at work gets it when its turn ends.
- **`x` takes a change out** of the files again: the lines around the cursor that changed together, or those you selected; on a hunk's `@@` line all of that hunk, and on a file's title, or in the list, that file. It stays in the diff, struck through, and `x` on it puts it back. Whatever else has changed in the file since stays as it is, and the agent hears of it with your next message. So you keep what is good and throw out the rest without a word to the model.
- **`J` merges the work** (`J` in the fleet, `C-c a J`) into the branch of the project's folder; with `C-u`, into another one. What is not committed is committed on the agent's branch first. You choose between merging only, and **merge and clean up**: then the agent, its worktree and its branch go too, if nothing is left in them that is not merged. They stay, and XIDE says why, when there is a git repository of its own in the worktree, or a submodule with commits that were not pushed; and a branch that was there before the agent's worktree always stays. What you would lose with them is named in the question: a message or remarks that you have not sent, and files that git ignores (`.env`, not what a build makes). Where there are conflicts nothing changes, and the chat offers to let the agent resolve them. Nothing is pushed.

A mission is reviewed as a whole with `d` on its card: all it has put together so far. `C-c C-c` there makes your remarks the goal of a [mission that goes on from it](#missions-plan-build-in-parallel-merge). Its changes are committed, so `x` leaves them alone. In a repository of 300 files the diff is there after 0.02 s, in one of 30,000 after 0.1 s, and git works that out in the background. If you type on meanwhile, the diff takes none of your keys: XIDE says that it is ready, and comes up with it when you ask again.

### Picking up where you left off

**Start Emacs again and press `C-c a a` (`M-x xide`).** The projects that were open last time open again (set `xide-restore-projects` to nil to be asked for one instead), with their sections folded as you left them. You are back where you were:

- Every agent of those projects, including finished ones, is restored with its full conversation, change history (feature → file → function graph), tokens and cost.
- The agent you were looking at is selected again, and each project remembers its own last focused agent.
- A turn that was still running when Emacs closed, or waiting for you to approve or answer something in Claude Code, cannot be resumed; it shows as `STOPPED · interrupted by restart`. Press `T` on it in the fleet (or `C-c C-r` in its chat) to carry on; the earlier context is kept. Messages that were still queued, and what you had typed and not sent, are in its input box again when you open its project.
- Agents run as processes of Emacs, so they stop when Emacs exits. Quitting (`C-x C-c`) while an agent is working or waiting for you, or a command that it started still runs, asks first and names the agents (`xide-confirm-kill-emacs`). To keep agents running with no window open, run Emacs as a daemon (`emacs --daemon`, then `emacsclient -c`): closing a client frame leaves them working.
- Worktrees and branches are ordinary git objects and survive Emacs closing. When the folder of a worktree XIDE made is gone, the next message to its agent has git write it again from its branch.

Only **destroying** an agent with `k` (or `C-c a k`) deletes its record; if XIDE created its worktree and no other agent works in it, you are asked whether to delete that too, and told how many files in it are not committed.

All data lives in `~/.emacs.d/xide/`, but for the snapshots of [turns](#taking-back-a-turn):

| Path | Contents |
|---|---|
| `projects/<project>/agents/<id>.eld` | each agent's conversation, state and change history |
| `projects/<project>/state.eld` | the agent last selected in the project |
| `projects/<project>/agents/<id>.check` | what the last [check](#the-projects-check) of its work printed |
| `projects/<project>/project.eld` | the project root, when it was last opened (for the project list), and the command that checks it |
| `session.eld` | the projects open in XIDE, the folded sections and the focused agent |
| `usage.eld` | tokens and cost per model (shared by all XIDEs; nothing is lost when several run at once) |

`<project>` is the project's path in plain letters. Two paths can look the same that way (`~/登录` and `~/支付`, `~/a/b` and `~/a-b`): the second gets a few more digits.

Agents saved under `agents/` by older versions are sorted into their projects on first start. To continue on another machine, sync this directory (project paths must match).

## 3. Keys

Global prefix `C-c a`:

| Key | Action | Key | Action |
|---|---|---|---|
| `a` | open XIDE (asks for a project the first time) | `q` | hide panels (agents keep running) |
| `o` | open another project (`C-u`: in a new XIDE) | `n` | new agent |
| `X` | close a project | `M` / `I` | start a mission (plan, build in parallel, merge) / start one from a saved plan |
| `k` | destroy the focused agent | `c` | go to the console (cockpit) / show or hide Chat (classic) |
| `s` | switch agent | `w` | jump to the next agent waiting for you |
| `i` | go to the chat input | `r` | send the selected code to an agent |
| `m` | switch model | `t` / `C-u t` | cycle / pick mode |
| `e` / `C-u e` | cycle / pick effort | `l` | link a model (browser sign-in) |
| `y` / `Y` / `N` | approve (or send your answers) / always allow / deny (or skip) | `z` | fold / unfold panels |
| `c` `g` `p` `u` | show / hide Chat / Git / Map / Link | `x` | draw the architecture / export Mermaid |
| `` ` `` / `$` | show / hide the floating terminal | `=` `-` `0` | zoom in / out / reset |
| `R` | remote control from a phone (pair, devices) | `A` | start a subagent |
| `v` / `O` | run checks (pipeline) / choose automatic checks | `S` | stop the turn, or else the checks |
| `F` | send a subagent's report to its parent | `b` | ask on the side (`/btw`) |
| `h` | open the project's lead (tracks the agents, merges their work) | `T` | continue a stopped or failed agent, or its mission |
| `Z` / `C-u Z` | take back what the last turn changed / bring it back | `d` / `C-u d` | review all that the agent has changed / its last turn |
| `J` / `C-u J` | merge the agent's work into your branch / into another one | `!` / `C-u !` | run the project's check on the agent's work / with another command |

Chat: `C-c C-c` or `C-RET` send (`RET` is a newline; most terminals send plain `RET` for `C-RET`, so use `C-c C-c` there), `@` mention a file, `/btw QUESTION` ask on the side, `C-c C-k` stop, `C-c C-r` continue a stopped turn, `C-c C-d` review what the agent has changed (`C-u C-c C-d` in its last turn), `C-c C-v` run the project's check on it, `C-c C-u` take back what the last turn changed (`C-u C-c C-u` bring it back), `C-c C-m` model, `C-c C-t` mode, `C-c C-e` effort, `C-c C-y` / `C-c C-a` / `C-c C-n` approve / always allow / deny, `C-c 1`, `C-c 2`… choose an option of a question, `C-c C-z` back to the fleet (cockpit) or fold (classic), `M-p` / `M-n` input history (`M-n` past the newest prompt gives back what you were writing). Messages sent while the agent is working are queued and sent when the turn ends.

You read back without leaving the input box: `PageUp` / `PageDown` (`M-v` / `C-v`) and the wheel scroll the chat above it (a prompt longer than the box first), and from any panel `C-M-v` / `C-M-S-v` do. While the chat shows its end, it goes on with what the agent writes; scrolled back, it stays where you are, until you scroll to the end again or send a message. `C-r` / `C-s` in an empty box search the chat, in folded replies too: `RET` stays where you found it, `C-g` takes you back.

AGENTS panel: `RET` focuses the agent (in the cockpit it also jumps into its console), click selects, `n` new (in the project at the cursor), `y` / `N` approve / deny, `1`, `2`… choose an option of a question, `S` stop, `T` continue a stopped or failed agent, `d` review what it has changed, `J` merge its work, `Z` take back what its last turn changed, `k` destroy, `L` rename, `A` subagent, `v` / `O` checks / automatic checks, `!` the project's check, `x` the architecture picture, `h` the project's lead, `R` remote panel, `[` / `]` previous / next project, `TAB` on a project's title folds or unfolds its section, `o` / `X` open / close a project, `M` start a mission; on a mission card `D` / `B` / `T` / `E` / `V` / `J` / `+` review the plan / build / resume or retry / re-plan / verify / merge / continue, and `y` marks a blocked or failed item OK.

GIT panel: `RET` shows a file's diff, `d` [all that the agent has changed](#reviewing-what-an-agent-did), `f` opens the file, `SPC` / `u` stage / unstage, `V` magit, `g` refresh.

MAP panel: `TAB` expands / collapses a directory or an architecture group, `RET` jumps to the file (on a component: one of its paths), `u` finds references to a function, `c` collapses everything, `D` draws the architecture (again), `x` shows it as a picture (Mermaid; `C-u x` the source), `g` refresh.

LINK panel: `l` sign in, `f` fetch the model list, `*` show all models, `g` refresh balances.

In every panel, `C` / `G` / `P` / `U` show / hide Chat / Git / Map / Link, `z` folds and `q` hides. The console takes keys too while no agent is in it, as in a project you have just opened: `n` new agent, `o` / `X` open / close a project, `h` the lead, `M` / `I` a mission, `R` remote panel, `l` link a model, `RET` to the fleet.

**One key, one meaning.** A key pressed alone in a panel does what `C-c a` and that key does (in the fleet, on the agent at point), or `C-c a` does not use it. The only exception is `c` `g` `p` `u`: after `C-c a` they show the panels, which panels do with `C` `G` `P` `U`, so a panel keeps the small letters for itself (`g` refreshes everywhere). A test keeps it so. The floating diff viewer keeps Emacs's diff keys (`n` / `p` hunks), and the chat has its own `C-c C-…` keys.

## 4. Panels

- **HUD** (cockpit): version, fleet size and how many agents run or wait, the focused agent, the project, errors, Claude plan quota (5-hour and weekly, and the time of the reset once it is used up), CPU and memory of this Emacs, and the Emacs version. Refreshed every `xide-hud-interval` seconds (2), and once a minute while no agent works and you do nothing.
- **AGENTS**: grouped into `NEEDS YOU` (waiting for you; pinned to the top and blinking), `ACTIVE` (running) and `STANDBY` (finished / idle). Cards show the project and branch, model, mode and effort, the current action, elapsed time and a token sparkline.
- **CHAT**: the focused agent's conversation. The header shows status, model, mode, effort, tokens and cost, in a narrow window as many of them as have room; click the model, mode or effort chip to change it.
- **GIT**: branch, changed files (files the agent changed are marked `◂ai`) and commit graph of the focused agent's directory. `RET` on a merge shows what it brought into the branch. In a project that is a subfolder of a repository, files outside it show as `../…`.
- **MAP**: `LOCK` shows the file and function the agent is looking at; `FEATURE GRAPH` shows feature → file → function; `ARCHITECTURE` is the project's parts, by group, with the files each one covers and what it uses (`→`); `TOPOLOGY` is the project tree, where directories with agent activity open automatically and show how many changes they hold; files that a command or you made or removed show up by themselves.

**Architecture.** `D` in MAP asks Claude Code, once, to read the project (read-only: it gets only Read, Glob and Grep) and name its parts: 3 to 7 groups, their components, the files or directories each covers, and the dependencies between them. Every path in the answer is checked against the project's files; wrong ones go back to Claude once to be fixed, and what is still wrong is dropped. The diagram is kept in XIDE's data directory per repository, so every worktree of it (mission workers too) shares it, and it costs nothing until you press `D` again; when HEAD has moved since, the panel says so. The focused agent's work is laid over it: a component shows `●` edits and `○` reads, and each feature in FEATURE GRAPH lists the components it lands on (`⬡`). `x` draws the diagram with the edited parts in amber and the read ones in teal, rendered by [mmdc](https://github.com/mermaid-js/mermaid-cli) when it is installed (`npm i -g @mermaid-js/mermaid-cli`) in a floating window; without it, or with `C-u x`, you get the Mermaid source of the architecture and of the agent's change graph. `xide-arch-model` picks the model (the CLI's default otherwise). The code is read by your own Claude Code; nothing is sent anywhere else.
- **LINK**: linked models. Claude Code shows your plan and its 5-hour and weekly quota; API providers show today's and this month's tokens and cost, the remote balance and progress against the monthly budget.

### Floating viewer and side-by-side diffs

Files and diffs opened from the panels (a file or commit in GIT, `d` for all that an agent has changed, a file in MAP) open in a floating window centered over the frame, so the cockpit stays in place underneath. Diffs are shown side by side: the old version on the left, the new one on the right, with line numbers, tinted changed lines and the changed part of each line emphasized.

A diff that touches several files (a commit, an agent's work) opens on the **list of changed files** (`A` added, `M` modified, `D` deleted, `R` renamed, with lines added and removed). Click a file, or `RET` on it, to see that file's diff alone; `◂ FILES` or `l` goes back to the list.

| Key (diff) | Action |
|---|---|
| `RET` / click | in the file list: show that file's diff; in a diff: open the file at this line (on a hunk's `@@` line, at its first change) |
| `l` | back to the list of changed files |
| `f` | find a changed file by name (with completion) |
| `/` / `?` | search forward / backward in the diff (`C-s` / `C-r` work too; `RET` ends the search) |
| `a` | every file's diff one after another |
| `n` / `p` | next / previous hunk; in the file list, file |
| `N` / `P` | next / previous file (switches files when one is shown alone) |
| `c` | make a [remark](#reviewing-what-an-agent-did) on this line, this file or the selected lines, or change it |
| `C-c C-c` | send the agent all your remarks |
| `x` | take this change out of the files again, or put it back |
| `J` | merge the agent's work, and clean up after it if you like |
| `b` | only what is not committed, or all that the agent has changed |
| `u` | the same diff as a classic unified `diff-mode` buffer; `u` again goes back |
| `g` | refresh |
| `q` / `Esc` | close |

A file in the floating window is the real file buffer, so it can be edited and saved. `C-c q` closes the window, `C-c o` (or the `⤢ main` button) moves the buffer to the main window. What you open from inside the window takes its place there, and `◂ back` (or `C-x ←`) returns to what it was opened from: from a file to the line of the diff you came from, say. Clicking back into the frame below also closes it. In a terminal (`emacs -nw`, over ssh) the window covers the whole screen, and the cockpit is back as it was when you close it. With `(setq xide-float-viewer nil)`, everything opens beside the console instead, or below it in a narrow frame, and `q` closes that window again. `xide-float-size` sets the size as fractions of the frame (default `(0.84 . 0.84)`); `xide-float-close-on-leave` controls closing on focus loss; `xide-sbs-tint` scales the red and green line colors (default `1.0`, lower is softer).

**The cockpit's own windows stay.** While XIDE is on, the HUD, the fleet and the console (with its input box) cannot be closed by accident: `C-x 0`, `C-x 1`, `q` (`quit-window`), `C-x k`, `C-x 4 0` and `C-x ←`/`→` leave them alone and say so in the echo area. XIDE still rearranges them itself (focusing another agent, showing the worktree panel…), and `C-c a q` leaves XIDE as usual, after which these keys work as they always do. To have a file next to the console all the time, press `C-x 3` (or `C-x 2`, for below it) in the input box: the console makes room for the one you were in last. `C-x 5 2` there opens another frame with the same conversation and an input box of its own, for a second screen; `C-x 0` closes a second conversation together with its box, and `C-x 1` what is beside the two. Make the frame wider or narrower, from full screen to half of one, say, and the columns are as wide as if you had opened XIDE there. One that you dragged with the mouse gives way where the console would have less than 60 columns, and has your width again in a wider frame. A new tab (`C-x t 2`) is all yours: the cockpit stays in the tab it was in. `xide-pinned-panels` (default `(hud agents chat)`) says which panels stay.

**Your other buffers float too.** While XIDE is on, any buffer that is not one of XIDE's own opens in the same floating window instead of taking one of the cockpit's windows: `C-x b`, `C-x C-f`, help (`C-h f`), magit, a shell, a backtrace. The panels and the console underneath keep their places. `q` where it normally quits a window (help, dired, magit…) and `C-x k` go back to what was in the floating window before, as in any Emacs window, and close it when there is nothing to go back to. `C-c q` and `C-x 0` close it whatever is in it (only the floating window, never a cockpit window), and `C-c o` (`⤢ main`) moves the buffer into the layout when you do want it there. What a command only shows (`C-h f`, the output of `M-!`, a warning) leaves the keyboard where you type and stays until you are done with it: from there, `C-c q`, `C-x 0`, `C-x 1` or a click beside it closes it, `C-x o` goes into it and `C-M-v` scrolls it. (In a terminal it has the keyboard, as there is nothing else to see; what turns up there without a command of yours, such as a warning, goes beside the console.) Buffers XIDE leaves alone: its own, internal ones (names starting with a space: which-key, transient…), the completion list, those in `xide-float-other-exclude`, side windows a package asks for by name, and what you ask for in another frame or tab (`C-x 5 f`, `C-x t b`). Completion frameworks work as usual while you choose: with vertico/consult, ivy or the default completion, previews show in the floating window and the keyboard stays at the prompt; helm, which would delete the cockpit's other windows, pops up in a frame of its own (`helm-display-buffer-in-own-frame`). What you pick then opens floating. While XIDE is on it sets `switch-to-buffer-obey-display-actions` (so `C-x b` follows the rule) and gives your value back when you leave with `C-c a q`. `(setq xide-float-other-buffers nil)` turns this off.

### Floating terminal

`` C-c a ` `` (or `C-c a $`, or `` ` `` in any panel) opens a terminal floating in the middle of the frame, in the focused agent's working tree (the project root when no agent is focused); with `C-u` it asks for the directory. The same key, or `C-c q`, hides it again, and the shell keeps running: the next time it comes back with its history, one shell per directory it was opened for, wherever you `cd` in it. `C-c o` moves it to the main window. It uses vterm or eat when one of them is installed, Emacs's built-in `ansi-term` otherwise (`xide-terminal-backend`), with the ANSI colors taken from XIDE's palette; `xide-terminal-size` sets its size (default `(0.72 . 0.62)` of the frame).

Where "which feature changed, and which files implement it" comes from: the agent's `edit_file` and `write_file` tools must give a `purpose` (the feature label). For every change XIDE records the file, line numbers, lines added and removed, and the function or class the change is in (the nearest definition, found with cross-language regexps). Nothing has to index the repository up front, so the overhead is close to zero.

## 5. Customization

```elisp
(setq xide-ui-tone 'deep             ; layered deep space (default); 'soft muted, 'neon loud
      xide-ui-palette '((fg . "#b0b8c8"))  ; override single colors of the tone
      xide-style 'cockpit            ; or 'classic
      xide-cockpit-left-width 0.34)  ; cockpit left column: fraction of the frame (less of a narrow one), or columns

;; a custom layout replaces the style's; leave chat out to keep it in the main window
(setq xide-panel-layout
      '((agents left 0 0.40) (models left 1 0.22) (map left 2 0.38)
        (chat right 0 0.62) (git right 1 0.38))
      xide-left-width 38
      xide-right-width 86
      xide-initially-hidden-panels '(models)
      xide-worktree-directory "~/worktrees/"   ; put all worktrees here
      xide-theme 'xide-cyber)                    ; nil keeps your own theme

;; fonts and sizes (graphical frames)
(setq xide-ui-mono-fonts '("JetBrains Mono")     ; nil keeps your default font
      xide-ui-sans-fonts '("Inter")              ; nil: titles stay monospaced
      xide-ui-layer-heights '((base . 0.9) (hud . 0.86) (main . 1.0))
      xide-ui-padding 14                         ; pixels at each window edge
      xide-ui-corner-radius 10)                  ; rounded panels and input box, 0 = square
```

`M-x xide-set-tone` switches between `deep`, `soft` and `neon` while XIDE runs: panels, the editor theme, the floating viewer and diffs are recolored at once.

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
- Server-side refusal fallback is on for Opus 5.6 and 5.5, Sonnet 5.6 and 5.5, and Fable 5.x (beta `server-side-fallback-2026-07-01` with `fallbacks: "default"`); turn it off with `(setq xide-anthropic-server-fallbacks nil)`.
- Thinking blocks (with their signatures) are passed back unchanged.
- The agent's effort is sent as `output_config.effort`; `xide-anthropic-effort` sets a fallback for agents without one.

## 6. Responsiveness

- Model requests, git, grep and shell commands are all asynchronous; curl reads its headers from stdin, so keys never show up in `ps`.
- Claude Code starts while you write, with the first key you type to an agent at rest, in Emacs or on the phone. The model gets your message 0.1 s sooner, and one or more seconds sooner where MCP servers or a `SessionStart` hook start with it. One CLI at a time waits like this (about 60 MB): it asks the API nothing, and ends two minutes after your last key (`xide-claude-start-ahead`; nil starts it only with the message). So a `SessionStart` hook of yours also runs for a message you begin and do not send. A CLI that you stop takes a moment to end, 0.15 s and up to three seconds without a network: what you send meanwhile waits for that, Emacs does not.
- A panel is redrawn only when it is visible and its data changed, and several changes are merged into one refresh; hidden or folded panels cost almost nothing. What you do shows at once; what agents do shows at most every 0.3 s per panel (`xide-refresh-busy-interval`).
- While agents work, git is asked about a project at most every 2 s (`xide-git-refresh-interval`), less often where git itself is slow, and only while the git panel or the map is on screen. Only then are its files listed for the map, too.
- Starting git takes time of its own, on Windows above all, where it is some 40 ms for each command. So XIDE asks it little for what you do often, and side by side where one answer does not wait for another. With 40 ms more for each command a new agent on a new branch is there after 0.14 s (it was 0.37 s), a mission of four items starts within 0.35 s (0.9 s) and is deleted with its worktrees in 0.3 s (2.2 s).
- Git writes a new worktree in the background: in a repository of 30,000 files the new agent is there after 0.03 s instead of 0.9 s, and what you tell it goes out when its files are there. Git writes that many with all processors at once, in half the time (a `checkout.workers` of yours is kept), and a second later XIDE has it note that they are unchanged: a `git status` there then takes 0.03 s instead of 0.3 s, for your agents too. So is an old worktree deleted, and so are a mission's items committed and merged, also when a `pre-commit` hook of yours takes its time over each commit. The lead looks at its agents and merges their work in the background, too. Emacs, when it exits, gives git up to five seconds to finish what it is doing; a merge that takes longer is undone (and a mission's comes again with `T`). A branch that is checked out nowhere needs no folder for a merge: with those 30,000 files `J` takes 0.04 s, where it held Emacs up for 1.5 s.
- Streaming output is inserted straight into the chat without redrawing the buffer. A transcript of thousands of steps is as quick to follow as a short one.
- The animation timer only runs while an agent is running or waiting, and it skips its frames while you type (`xide-ui-animate-pause`, 0.3 s), so a keystroke never waits for a redraw. Spinners turn in place, one character each. Each frame, eight a second, also draws what agents wrote and did since the last one, the chat and the panels in turns: XIDE takes some 10 % of one processor while five agents work, and 7 % while you work in another program, where four frames a second are enough (`xide-ui-frame-interval-away`). Where drawing is slow there are fewer: they get a third of the time at most. `(setq xide-ui-animate nil)` stops all animation.
- While a panel or title bar is drawn, font sizes are measured once and blended colors are remembered, so a redraw allocates little and Emacs collects garbage less often.
- What happens in the fleet is on the phone after 0.1 to 0.2 s. A phone is told only what is different, of an agent as of a reply that goes on, and draws only that: some 30 KB a minute while three agents work, and nothing while none does. The page itself goes there once, packed to 30 KB: opened again it shows at once what it had last, and what has changed since follows less than 1 KB of asking. While no phone looks, Emacs prepares nothing for one more than once in 10 s.
- XIDE opens in about a quarter of a second and adds some 20 MB to your Emacs, with one agent as with thirty: what an agent said in an earlier session is read when you look at it or write to it, and what only some need, like the lookup of API keys, is loaded with its first use.
- Emacs's default `gc-cons-threshold` (800 KB) is small for a UI that redraws while agents work: with five agents streaming, collecting garbage took as much time as everything else together. XIDE raises it to 32 MB while it is open (`xide-gc-cons-threshold`; nil leaves yours alone). A higher value of yours is kept, and `M-x xide-quit` puts yours back. Collecting that much takes some 50 ms, so XIDE has it done while you pause: no key of yours has to wait for it.

## 7. Demos and tests

```sh
emacs -Q -l /path/to/XIDE/demo/xide-demo.el         # demo on a local mock model, no API key needed
# opens billing (3 agents on 3 branches) and shop-api (1 agent) in one XIDE, a fleet section each
emacs -Q -l /path/to/XIDE/demo/xide-demo-claude.el  # demo on your real Claude Code subscription (haiku)
make test      # ERT tests, several at a time (local mock SSE server and mock Claude Code CLI)
make test TESTS=remote JOBS=4   # only those whose names match a regexp; how many at a time
make compile   # byte-compile with no warnings
```

## Known limitations

- A turn that is running when Emacs closes is interrupted; the session itself is kept, so `T` in the fleet (`C-c C-r` in the chat) carries on.
- The built-in price table only covers Claude models; other models only count tokens, and you can add prices to `xide-model-prices`.
- Official OpenAI and Anthropic quotas need an admin key and are not wired in; local usage counts are shown instead.
- The map finds symbols with regexps; it does not use LSP or tree-sitter.
