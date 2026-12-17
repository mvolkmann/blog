---
navigation:
  key: Cline coding agent
layout: topic-layout.njk
---

## Overview

Cline is an open-source AI coding agent that runs in your editor or terminal.
Give it a task in plain language and it can search the project, read files,
propose edits, and run commands such as builds and tests.
For example, you can ask it to find where a command-line option is parsed,
update the help text, and run the relevant tests.
Cline uses the model provider you configure to decide which actions to take.
[Cline source code](https://github.com/cline/cline)

## Installing

For the terminal, install Node.js 20 or later (Cline recommends 22 or later)
and enter the following commands.

```bash
npm install -g cline
cline --version
cline auth
```

In the setup menu, choose **Bring your own provider** and select a model.
See [Configuring Models](#configuring-models) for provider options.
[Cline installation guide](https://docs.cline.bot/getting-started/installing-cline)

For VS Code, open the Extensions view (`Cmd+Shift+X` on macOS or
`Ctrl+Shift+X` on Windows and Linux), search for **Cline**, and click
**Install**. Click the Cline icon in the Activity Bar to open its panel.
[VS Code Marketplace](https://marketplace.visualstudio.com/items?itemName=saoudrizwan.claude-dev)

## Using from Terminal

From the project directory, enter `cline` to open the interactive terminal UI.
Use `Tab` to switch between Plan and Act, and `/help` to list interactive
commands. From the shell, `cline history` opens a session picker. You can
also resume a session by ID with `cline --id <session-id>`.
[Terminal UI](https://docs.cline.bot/usage/tui)
[CLI reference](https://docs.cline.bot/cli/cli-reference)

You can also pass a prompt directly on the command line.
Use `--plan` for an investigation, or `--auto-approve false` to start in Act
mode with tool approvals. A prompt passed on its own enables auto-approval
by default. For scripts, `--json` emits newline-delimited JSON messages.
[CLI reference](https://docs.cline.bot/cli/cli-reference)

```bash
cline --plan "Find where the CLI defines its help text and suggest an update."
```

## Using inside VS Code

Open the project folder in VS Code and enter a task in the Cline panel.
Type `@` and select a file or folder to give Cline a starting point.
For example, select `@/src/cli.ts` and ask Cline to update the help text
for a specific option and run the relevant tests.
[Adding context](https://docs.cline.bot/core-workflows/working-with-files)

With Auto Approve off, review each proposed edit or terminal command
and approve or reject it in the panel. For file edits, use the diff view
to see what the change adds and removes. Use the history button in the
panel to reopen an earlier task.
[IDE workflow](https://docs.cline.bot/usage/ide)
[Task history](https://docs.cline.bot/core-workflows/task-management)

## Configuring Models

In VS Code, click the gear in the Cline panel, choose an **API Provider**,
enter its credentials as prompted, and select a model. In the terminal,
use `cline auth` to configure a provider and `/model` in the interactive UI
to change the active model. For a single CLI run, `--provider` and `--model`
let you select a provider and model explicitly.
[Provider setup](https://docs.cline.bot/getting-started/authorizing-with-cline)
[CLI reference](https://docs.cline.bot/cli/cli-reference)

You can use a cloud provider such as Anthropic, OpenAI, Google Gemini,
or OpenRouter. For example, with an OpenRouter API key, select **OpenRouter**
as the provider and `openrouter/free` as the model to route requests to
available free models.
[OpenRouter setup](https://docs.cline.bot/joining-replit#openrouter)

To run a model on your own hardware, start a local runtime such as Ollama
or LM Studio, then select it and choose an available model in Cline.
[Running models locally](https://docs.cline.bot/running-models-locally/overview)

New Cline account sign-ups closed on December 16, 2026. Existing Cline credits
and ClinePass access end on January 15, 2027. For a new installation, connect
your own provider or use a local model.
[Cline's transition announcement](https://docs.cline.bot/joining-replit)

## Using AGENTS.md

Add `AGENTS.md` at the root of your project to give Cline instructions that
apply across tasks. Include details such as where code belongs, which
commands verify a change, and any conventions the project follows. Commit
the file so everyone working in the repository can use the same instructions.

```markdown
# Project instructions

- Use `npm ci` to install dependencies.
- Keep CLI option definitions in `src/cli.ts`.
- Run `npm test` after changing CLI behavior.
- Update the README when a command or option changes.
```

Cline also reads personal instructions from `~/.agents/AGENTS.md`.
For Cline-specific project rules, put Markdown files in `.clinerules/`
or `.cline/rules/`. In VS Code, click the scale icon beside the model
selector to open the **Rules** panel and toggle individual rules.
[Cline rules](https://docs.cline.bot/customization/cline-rules)

## Configuring Tools

Cline includes tools for reading and searching files, applying edits,
and running terminal commands. In VS Code, use **Auto Approve** to choose
which categories can run without a prompt. For example, enable **Read project
files** while keeping approval prompts for edits and terminal commands.
[Built-in tools](https://docs.cline.bot/tools-reference/all-cline-tools)
[Auto Approve](https://docs.cline.bot/features/auto-approve)

Model Context Protocol (MCP) servers add tools and data sources, such as
an internal documentation search. In VS Code, open **MCP Servers** in the
Cline toolbar. Use **Remote Servers** to add a hosted URL, or open
**Configure → Configure MCP Servers** to enter the command and arguments
for a local server. In the terminal, `cline mcp` opens a setup menu.
Once connected, check that the server exposes the expected tools and try
a simple lookup.
[MCP setup](https://docs.cline.bot/mcp/mcp-overview)

## Adding Skills

A skill packages instructions for a repeatable task. Cline uses each skill's
description to decide when to load its full instructions. Store a shared
skill in `.cline/skills/` within the repository, or a personal skill in
`~/.cline/skills/`. Each skill gets its own directory with a `SKILL.md` file.
The `name` in the YAML frontmatter must match the directory name.
[Cline skills](https://docs.cline.bot/customization/skills)

For example, create `.cline/skills/release-notes/SKILL.md` with this content.

```markdown
---
name: release-notes
description: Draft release notes from Git changes since the previous release tag.
---

1. Identify the previous release tag and review the changes since that tag.
2. Group user-visible changes under Features and Fixes.
3. Call out any changes that require users to update their configuration.
4. Return the draft in Markdown for review.
```

In VS Code, use the **Skills** tab in the Rules panel to enable or disable
skills. Type `/` in chat and select the skill to invoke it explicitly.
[Invoking skills](https://docs.cline.bot/customization/skills#triggering-skills-with-slash-commands)

## Plan vs. Act Mode

**Plan** mode lets Cline read and search the project while you discuss an
approach. File edits and terminal commands are reserved for **Act** mode.
For a change that spans several files, ask Cline to identify what needs to
change and how it will verify the result. Review the plan, switch to **Act**
in the VS Code panel or press `Tab` in the terminal UI, then ask Cline to
implement it. The conversation carries over when you switch modes.
For a straightforward change, you can start in Act mode.
[Plan and Act modes](https://docs.cline.bot/core-workflows/plan-and-act)
[Terminal mode controls](https://docs.cline.bot/usage/tui)

## Git Integration

Use `git status` to see which files changed, `git diff` to review unstaged
edits, and `git diff --staged` to review staged changes. You can ask Cline
to summarize the diff or propose a commit message, then stage and commit
the changes you want to keep. To work in a separate checkout, the CLI's
`--worktree` flag starts the task in a detached Git worktree.
[CLI reference](https://docs.cline.bot/cli/cli-reference)

The VS Code extension also supports checkpoints. Cline saves workspace
snapshots in a separate Git repository. In the task conversation, click
**Compare** to inspect a checkpoint or **Restore** to roll back files,
conversation history, or both. Use Git commits for changes you want to keep
in the project's history.
[Cline checkpoints](https://docs.cline.bot/core-workflows/checkpoints)
