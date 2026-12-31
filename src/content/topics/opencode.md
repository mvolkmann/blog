---
navigation:
  key: OpenCode
layout: topic-layout.njk
---

## Overview

[OpenCode](https://opencode.ai/) is an open-source AI coding agent
with terminal, desktop, and web interfaces.
It's a harness that connects a large language model (LLM) to tools
for searching a codebase, reading and editing files, running shell commands,
and more.

For example, given a request to fix a bug, OpenCode can search for the
relevant code, modify it, run tests, and use the test results to make
further changes.

OpenCode supports models from many providers
including Anthropic, Google, and OpenAI.
It can also use models running on your own computer.
You can change models within a conversation, allowing you to use different
models for planning, implementation, and code review.

The instructions in this post are for OpenCode 2.

## Installing

There are three ways to install and use OpenCode.

### Desktop app

To install the OpenCode desktop app for macOS, Windows, or Linux,
see the Desktop section of the [OpenCode docs](https://opencode.ai/docs/).
Press cmd-p to open the command palette.

### Terminal User Interface (TUI)

This is also referred to as the Command-line Interface CLI.

To install the OpenCode CLI in macOS using Homebrew, enter the following.

```bash
brew install anomalyco/tap/opencode-v2
```

Alternatively, if you have npm installed, enter the following.

```bash
npm install -g @opencode/cli
```

Enter `opencode --version` to verify the installation.

Enter `opencode upgrade` to update to a newer version.

Change to the directory of a project you want to work on
and enter `opencode` to start the CLI.

To toggle between Build and Plan mode, press shift-tab.
Alternatively, enter the `/agents` command and then select "build" or "plan".

To change the model used and its thinking level,
enter `/models`, select a model, and then select its thinking level.

To start a new session, enter `/new` or `/clear` (an alias).
A name for the session cannot be specified.
By default, the name of a session is the first chat message sent in it.
To rename the current session to something more recognizable,
enter `/rename {some new name}`.
This can only be done after the first chat message is sent to the session.
There is a [feature request](https://github.com/anomalyco/opencode/issues/64110)
to fix this.

To interrupt message processing, press the escape key twice.
To continue message processing, enter the `/continue` command.

To switch to a different session, enter `/sessions`.
Use the up and down arrow keys to select a session.
To rename the selected session, press ctrl-r and enter the new name.
To delete the selected session, press ctrl-d twice.
To open the selected session, press the return key.

All open sessions are represented by a separate tab
which can be clicked to work in that session.
Closing a session tab by clicking its "x" doesn't delete the session.

To view the session context, click the circle in the upper-right.
This opens a "Context" tab that displays the
percentage of allowed context that is currently in use.
Below this is breaks the context used into the categories
"Tool catalog", "System", "Skills", "AGENTS.md",
"MCP instructions", and "Unattributed".
This information can be used to determine if
more or less context space should be allocated.
TODO: How do you change that?

To reduce the current context usage by summarizing it, enter `/compact`.
It's generally a good idea to do this periodically in long-running sessions.

Each session can have any number of terminal tabs.
To open a terminal for the current session, enter `/terminal`.
To open additional terminals, click the + to the right of the last terminal tab.

In can be dangerous to have multiple sessions each processing chat messages
that result in modify files in the same project directory.
Each session has its own conversation context and
isn't necessarily aware of what other sessions are doing.
Using Git worktrees provides a solution to this.
See the `/worktrees` command.

### VS Code

To use OpenCode from inside VS Code, first install the OpenCode CLI.
This extension just runs the OpenCode CLI inside VS Code.

Next, install the VS Code extension "opencode" from SST.
Finally, press cmd-shift-esc,
or open the command palette and select "Open opencode".

Use the same keyboard shortcuts and commands as in the CLI.

## Free Models

OpenCode provides access to ten free cloud-based models.
All of these have rate limits, but the details aren't disclosed.

| Model Name             | Description                                               |
|------------------------|-----------------------------------------------------------|
| Big Pickle             | Documentation, planning and simpler coding                |
| DeepSeek V4.1 Flash    | General-purpose agentic coding, debugging and refactoring |
| Flint 1.1              | Routine coding                                            |
| Hy4 flash              | General coding and large codebases                        |
| Iceman                 | Experimental coding                                       |
| MiMo-V2.6-Flash        | Implementation and tool calling                           |
| Muse Ember 1.1         | General coding and planning                               |
| Nemotron 3.5 Lightning | Routine coding tasks                                      |
| Nemotron 3.5 Super VL  | Multimodal coding and screenshot analysis                 |
| SubQ Savant 1.4        | Very large codebases                                      |

The best of these models is reported to be
DeepSeek V4.1, H4 Flash, and MiMo-V2.6-Flash.

Big Pickle and Iceman are stealth models, meaning their
underlying model identities are not publicly disclosed.

## Configuring

### Configuration Files

OpenCode supports configuration files in JSON and JSONC formats.
JSONC allows the addition of comments and trailing commas.

Use `~/.config/opencode/opencode.jsonc` for personal settings
that apply to all projects.
Use `opencode.jsonc` in the root directory of a project
for settings specific to that project.
Project settings override corresponding personal settings.
Project configuration can also be stored in the `.opencode` directory.

For example, the following `opencode.jsonc` specifies a default model.
The `$schema` property enables validation and completion of configuration
properties in editors such as VS Code.

```json
{
  "$schema": "https://opencode.ai/config.json",
  "model": "anthropic/claude-sonnet-5-5"
}
```

See [Configuration](https://opencode.ai/docs/config/) for other options.

### Model Providers

In the OpenCode TUI, enter `/connect` and select a model provider.
Depending on the provider, you can enter an API key
or sign in to an account using a web browser.
After connecting, enter `/models` to select a model.
Enter `opencode models` from the shell to list model IDs
that can be used in the configuration file.
[Provider authentication](https://opencode.ai/docs/cli/providers/)

OpenCode is an agentic coding harness, not an inference engine.
It cannot directly load and use a local LLM.
OpenCode handles prompts, conversation history, tool calling, file editing,
shell command execution, and agentic workflows.
It delegates model inference to a separate service, like oMLX.

To use a local model, start a server such as Ollama, LM Studio, or oMLX.
OpenCode can automatically discover models from these servers
when they are running on their default ports.
Other OpenAI-compatible servers such as oMLX can be configured manually.
Choose a model that supports tool calling so OpenCode
can use it to work with files and run commands.
[Local model configuration](https://opencode.ai/docs/models/#local)

For example, I configured OpenCode to use the model OpenAI "GPT-6.2 Sol".
Then I sent it the following prompt to add oMLX as a model:

"Configure yourself to be able to use oMLX as a model
which is listening on 127.0.0.1:8000."

Then I entered "/models" which listed "oMLX" and all the
actual models added in it, using their aliases if present.
I could then choose any of them.

### Permissions

By default, the built-in Build agent has broad access to the tools
provided by OpenCode, including file edits and shell commands.
Use the `permissions` property in `opencode.jsonc` to control access.
Each rule identifies an action, a resource such as a file path or command,
and an effect (`allow`, `ask`, or `deny`).

For example, the following rules require approval for file edits
and shell commands. A specific rule allows running `npm test`
without approval.

```json
{
  "$schema": "https://opencode.ai/config.json",
  "permissions": [
    { "action": "edit", "resource": "*", "effect": "ask" },
    { "action": "shell", "resource": "*", "effect": "ask" },
    { "action": "shell", "resource": "npm test", "effect": "allow" }
  ]
}
```

The last rule that matches an action and resource takes precedence
within the list.
Permissions can also be specified for individual agents.
[Permissions documentation](https://opencode.ai/docs/permissions/)

I entered the following chat message using "GPT-6.2 Sol".

"Configure yourself so the only directory where you can
read and write files is /Users/mark/Documents/dev/llms/opencode."

This modified `~/Documents/dev/llms/opencode/opencode.jsonc`.

Then I entered "Configure yourself to enable web access."
This modified `~/.config/opencode/opencode.jsonc`.

Then I entered "Configure this project to prompt for permission to
run shell commands and then run them if permission is granted."

### Project Instructions

Create an `AGENTS.md` file in the root directory of a project
to describe conventions that OpenCode should follow.
For example, in a TypeScript project this file might contain the following.

### Themes

Enter the `/themes` command to select a new theme.
As of ? there were 35 predefined themes.
Use the up and down arrows to change the selection.
The UI updates to provide a preview.
Press the return key to select the highlighted theme,
or press the escape key to keep the current theme.

```markdown
# Project instructions

- Use pnpm to manage dependencies.
- Store reusable UI components in `src/components/`.
- Run `pnpm test` after modifying application code.
- Run `pnpm lint` before reporting that a task is complete.
```

You can ask OpenCode to inspect a project and create an initial
`AGENTS.md` file with its findings.
Review the generated instructions and commit the file to the repository.
Instructions that apply to all your projects can be placed in
`~/.config/opencode/AGENTS.md`.
[Instructions documentation](https://opencode.ai/docs/instructions/)

### Agents

Agents are configurations that specify the instructions, model,
and permissions to use for particular kinds of tasks.
OpenCode provides the following built-in agents.

| Agent   | Type     | Purpose                                |
|---------|----------|----------------------------------------|
| Build   | Primary  | Implements changes and runs commands   |
| Plan    | Primary  | Investigates code and proposes changes |
| General | Subagent | Performs delegated tasks               |
| Explore | Subagent | Investigates a codebase                |

The primary agent responds directly to your requests.
It can delegate tasks to subagents, which work in their own sessions
and return their findings to the primary agent.
You can also define custom agents, such as one dedicated to documentation
that uses a specific model and follows your preferred writing style.
Place their Markdown definitions in `.opencode/agents/` for a project
or `~/.config/opencode/agents/` for personal use.
[Agents documentation](https://opencode.ai/docs/agents/)

### Commands

Custom slash commands provide a convenient way to reuse prompts.
For example, create a file named `.opencode/commands/explain.md`
that contains the following.

```markdown
---
description: Explain an area of the codebase
agent: plan
---

Explain how $ARGUMENTS works.
Identify the entry points and the important functions they call.
```

To use this command, enter `/explain user authentication` in the TUI.
OpenCode substitutes the text following the command for `$ARGUMENTS`.
Place commands that are useful in many projects in
`~/.config/opencode/commands/`.
[Commands documentation](https://opencode.ai/docs/commands/)

### Skills

A skill contains instructions for performing a specific task.
For example, a skill might describe the steps for writing a migration
for a database schema change.
OpenCode can load these instructions when they are relevant to a task.

Store global skills in the `~/.config/opencode/skills` directory and
project-specific skills in the project subdirectory `.opencode/skills`.
Each skill is defined by a subdirectory whose name is the skill name.
This contains a `SKILL.md` file and
supporting resources such as templates and scripts.

For example, you can create `.opencode/skills/write-tests/SKILL.md`
with the following content:

```markdown
---
name: write-tests
description: Add automated tests for new or modified functionality.
---

- Read nearby tests to learn the project's test conventions.
- Cover expected behavior and important edge cases.
- Run the affected tests and report their results.
```

To explicitly load this skill, include `@write-tests` in a prompt.
[Skills documentation](https://opencode.ai/docs/skills/)

Many skills can be downloaded from [Skills](https://www.skills.sh/),
the open agent skills ecosystem.
To install the skill "modern-web-guidance" defined there,
enter the following command:

```bash
npx skills add googlechrome/modern-web-guidance --skill modern-web-guidance -a opencode
```

You'll be prompted to choose whether to
install the skill in the current directory project or globally.
This installs over 200 files which seems excessive!
However, all those files aren't added to the context of every prompt.
Agent skills use "progressive disclosure" to minimize context consumption.
Enter `/skills` in an OpenCode session to verify that it was installed.

Try the skill "https://github.com/mattpocock/skills --skill grill-me".
This is an interviewing skill that
stress-tests plans and designs through systematic questioning.
It automatically explores a codebase to answer questions
where code context is available, reducing redundant back-and-forth.
It helps with design reviews, architecture validation, and
pre-implementation planning to prevent downstream issues.

Try [frontend-design](https://www.skills.sh/anthropics/skills/frontend-design)
skill.

Try some of the [obra/superpowers](https://www.skills.sh/obra/superpowers)
skills, especially brainstorming, systematic debugging, and writing-plans.

### MCP Servers

Model Context Protocol (MCP) servers provide access to
additional tools and data sources.

To configure a project to use MCP tools,
enter the `opencode mcp add` command in the project root directory.
This will modify the project `opencode.jsonc` file.

The following are some commonly used examples:

- Chrome DevTools

  ```bash
  opencode mcp add chrome-devtools -- npx -y chrome-devtools-mcp@latest
  ```

- Context7 — up-to-date library/framework docs and code examples

  ```bash
  opencode mcp add context7 -- npx -y @upstash/context7-mcp
  ```

- Exa — semantic web search

  ```bash
  opencode mcp add exa --env API_KEY={env:EXA_API_KEY} -- npx -y exa-mcp-server
  ```

- GitHub — repos, issues, PRs, code search (OAuth)

  ```bash
  opencode mcp add github --url https://api.githubcopilot.com/mcp/
  ```

- Playwright — browser automation, great for E2E-style tasks

  ```bash
  opencode mcp add playwright -- npx -y @playwright/mcp@latest
  ```

- Postgres — pass your connection string as the argument

  ```bash
  opencode mcp add postgres -- npx -y @modelcontextprotocol/server-postgres postgresql://user:pass@localhost:5432/mydb
  ```

- SQLite

  ```bash
  opencode mcp add sqlite -- npx -y mcp-server-sqlite --db-path ./mydb.sqlite
  ```

To list the MCP tools that have been configured, enter `opencode mcp list`.

Enter the `/status` command to see the status of all the configured MCP servers.

Enter `/mcps` within the CLI to manage the server connection
and authenticate when required.

### Plugins

Plugins let you extend OpenCode with custom tools,
commands, and agents, integrate it with other services,
and automate actions when specific events occur.
For example, a plugin could give the agent a tool to
look up issues in your team's bug tracker or
send you a notification when a coding session finishes.

Common uses for plugins include notifications, background work, memory,
saving tokens, planning, model providers, and web access.

See [8 Plugins That Give OpenCode Superpowers (+ Write Your Own)](https://www.youtube.com/watch?v=KnrRkVqFXN0).

TODO: Describe how to use and create these.

## Agentic Coding Flow

OpenCode provides two primary agents named Plan and Build.
Use Plan to investigate a problem and discuss how to address it.
Plan restricts file edits to its own plan files.
Use Build to implement the agreed-upon changes.
Enter `/agents` to select an agent or press `Shift+Tab`
to cycle through the available primary agents.

For example, suppose you want to add a filter to an existing application.

1. From the project directory, run `git status` to check the working tree
   and enter `opencode` to start a session.
2. Select the Plan agent and enter a prompt such as the following.

   ```text
   Add a case-insensitive filter to the product list
   that matches any part of a product name.
   An empty filter should display all products.
   Identify the files to change and propose tests.
   ```

3. Review the proposed approach and discuss any desired changes.
4. Switch to the Build agent and enter "Implement the plan and run the tests."
   The conversation provides the context from the planning process.
5. Review approval prompts for tool calls and the changes made to your files.
6. Enter `!git diff` to inspect the changes from within the TUI.
   Ask OpenCode to address any issues you find.
7. After verifying the results, commit the changes you want to keep.

For small tasks, you can start with the Build agent and describe the
desired change directly.

### TUI Commands

The following are some of the most useful commands and shortcuts.

| Command or Shortcut | Action                                     |
|---------------------|--------------------------------------------|
| `@`                 | Search for a file to include in the prompt |
| `!`                 | Enter shell command mode                   |
| `/`                 | List available slash commands              |
| `/agents`           | Select an agent                            |
| `/models`           | Select a model                             |
| `/new`              | Begin another conversation                 |
| `/sessions`         | Reopen a previous session                  |
| `/undo`             | Revert the most recent prompt and its work |
| `/redo`             | Restore the reverted work                  |
| ctrl-p              | Open the command palette                   |
| shift-enter         | Add a line to the current prompt           |

For example, to see the version of OpenCode being run,
enter `!opencode --version`.

See [TUI documentation](https://opencode.ai/docs/cli/tui/)
and [Keybinds](https://opencode.ai/docs/cli/keybinds/) for more details.

### Running Without the TUI

Use `opencode run` to give OpenCode a task directly from the shell.
This is useful when scripting common tasks.
For example, enter the following from a Git repository.

```bash
opencode run --agent plan "Summarize the changes since the last commit."
```

Add `--continue` to submit a follow-up prompt to the previous session.
For scripts that need to process individual response events,
add `--format json` to get newline-delimited JSON output.
[CLI command reference](https://opencode.ai/docs/cli/commands/)

## Multiple Prompt Options

In the terminal UI, you have three options.

- **Steer** — Press `Enter` during an active response to give the running agent additional instructions.
- **Queue** — In OpenCode v2, press `Ctrl+X`, then `Enter` to process another prompt once the current task finishes.
- **Run in parallel** — Use `/new` to start another session, or launch OpenCode in a second terminal pane. Both sessions can work simultaneously.

If both sessions are modifying the same repository, consider using separate Git worktrees to avoid conflicting edits.

[OpenCode terminal documentation](https://opencode.ai/docs/cli/tui) · [Prompt queue behavior](https://github.com/anomalyco/opencode/issues/5408)

## Preventing Sleep

To prevent your computer from going to sleep while OpenCode is "thinking",
add the following in `~/.config/opencode/opencode.jsonc`:

```json
  "plugins": [
    "opencode-wakelock"
  ],
```

Then restart the OpenCode GUI and/or terminal apps.

While a session is busy (thinking/working), a lock entry exists,
`caffeinate -i` runs, and the Mac won't sleep.
When the session goes idle, the entry is removed,
the inhibitor exits, and normal sleep rules apply.
The lock is deliberately released while blocked on user input
(permission prompts, questions, forms), so the Mac can sleep
while waiting for you. It re-acquires the lock when you respond.

Even though the system won't sleep while OpenCode is thinking,
you will still want to screen to be able to turn off.
Open the OpenCode Settings, select "Pairing" in the sidebar,
and turn off "Keep screen active".

## Pairing from other devices

Pairing an OpenCode session running on a computer
with a mobile device or other computer
allows all the paired devices to see the active chats.
Any device can:

- see a list of existing sessions (tap hamburger menu in upper-left to open a sidebar)
- select an existing session (tap a session in the sidebar)
- enter new chat messages in a session (in input at bottom)
- create new sessions (tap "New Session" button at bottom of list)
- delete a session (long press in list and tap delete in the popup)

Those messages, their responses, and new sessions
will appear on all the devices.

1. Install the OpenCode mobile app on a mobile device.
1. Get a QR code that another device can scan to pair.
   There are two options for getting the QR code.

   Option #1: In the desktop app, enter the `/pair` command in a session,
   then click the "Pair device" button.

   Option #2: Enter `opencode pair` in a terminal.

1. In the OpenCode mobile app, scan the QR code.
1. Select a session in the sidebar.

The way my laptop is configured,
OpenCode on other devices can send chat messages and
they will be processed on the laptop even if the display has gone to sleep.
On my laptop, automatic system sleep is disabled while plugged in,
and "Wake for network access" is enabled.

The OpenCode mobile app isn't the only way to perform pairing.
There are other mobile apps that provide this ability
in a way that works with multiple agentic coding agents.
Examples include [Paseo](https://paseo.sh/) and [HAPI](https://hapi.run/).

To configure the OpenCode mobile app to send notifications
when a response is needed, open its settings, tap "Notifications",
tap "Turn On Notifications", and tap the "Allow" button.
Then tap "Set Up with OpenCode" and
send the message it adds in the chat input.

To pair another computer:

1. Install the OpenCode desktop app on the other computer.
1. On the host computer, enter `/pair`.
1. Note the URL that is displayed.
1. Launch OpenCode on the other computer.
1. Select Settings ... Servers ... Add server.
1. Enter the URL displayed on the host computer.

## Sandbox

OpenCode can be run in a sandbox to limit its file system and network access.
One way is to use the Docker command `sbx`.

To install the `sbx` command:

1. `brew trust docker/tap`
1. `brew install docker/tap/sbx`
1. Verify the install by running `sbx version`

To use the `sbx` command:

1. `sbx login` (requires Docker signin)
1. `cd` to the project directory.

1. For terminal usage:

   1. `sbx run opencode`
   1. Choose one of the following network policies for sandboxes.

      1. Open - all network traffic allowed, no restrictions
      2. Balanced - default deny, with common dev sites allowed
      3. Locked Down - all network traffic blocked unless you allow it

1. For desktop app usage:

   1. Enter the following command:

      ```bash
      sbx run --name blog-sandbox \
        -publish 4096:4096 \
        opencode . -- serve --hostname 0.0.0.0 --port 4096

      open -a OpenCode --args --no-local-server
      ```

   1. In OpenCode, open the server selector and choose "Add server".
   1. For Address, enter `http://127.0.0.1:4096`
   1. For Username, enter `opencode`
   1. For Password, enter the generated server password.

## Resources

- [OpenCode home page](https://opencode.ai/)
- [OpenCode documentation](https://opencode.ai/docs/)
- [OpenCode GitHub repository](https://github.com/anomalyco/opencode)
- [OpenCode 1 documentation](https://opencode.ai/v1/docs/)
- [models.dev](https://models.dev/) - a catalog of models and their capabilities
