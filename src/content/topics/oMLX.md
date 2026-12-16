---
navigation:
  key: oMLX
layout: topic-layout.njk
---

## Overview

Open Machine Learning X [oMLX](https://omlx.ai/)
is an open-source inference server that runs AI models locally.
There's no official explanation of the name as an acronym,
but the "o" likely stands for "optimized" or "open",
and "MLX" likely stands for "Machine Learning eXplore".
The bird in the oMLX logo is a stylized penguin.

oMLX uses Apple's open source MLX array framework
that is designed for machine learning on Apple Silicon.
Use oMLX to chat, summarize documents, analyze images with a vision model,
or supply a local model to an editor or an application.
A macOS menu bar app manages the server, and a
browser dashboard handles model downloads, settings, chat, and benchmarks.
Applications can connect through OpenAI-compatible and Anthropic-compatible
HTTP endpoints. [Project documentation](https://github.com/jundot/omlx)

oMLX can process multiple requests together through continuous batching. It also
stores blocks of the model's key-value (KV) cache in memory and on SSD. When a
later request starts with the same conversation or document text, the server can
reuse matching blocks, even after a restart, to reduce the time before the first
token. [Cache documentation](https://github.com/jundot/omlx#tiered-kv-cache-hot--cold)

## Installing

On Macs with an Apple Silicon processor, running macOS 15 or newer,
download the `.dmg` from the
[oMLX releases page](https://github.com/jundot/omlx/releases/latest).
Open it, drag oMLX to Applications, and launch it.
The welcome screen walks through choosing a model directory,
starting the server, and downloading a first model.

For a command-line installation, use the project's Homebrew tap.

```sh
brew tap jundot/omlx https://github.com/jundot/omlx
brew install jundot/omlx/omlx
```

To build the native Metal kernels with Homebrew, add `--with-custom-kernel` to
the install command. That build requires full Xcode with the Metal toolchain.
The `.dmg` is the simplest way to get the kernels already built.
[Installation documentation](https://github.com/jundot/omlx#install)

To check for updates, run the oMLX app, click "Status" in the left nav,
and scroll down to the "UPDATES" section.

Consider using Splash with oMLX.
See https://chatgpt.com/s/t_6b14003c41b8819187c288e85392f268,
https://github.com/jundot/omlx/blob/main/docs/Splash.md, and
https://youtu.be/KZdY2a5IbOw?is=tDxb3jt5yVtYGNK2.

## Configuring

Open the dashboard by selecting "Open Web Dashboard" from the oMLX menubar menu.
Alternatively, browse `http://localhost:8000/admin`.
Next, click "Settings" at the top, and then
select Global Settings" for server options.

Click "Model Settings" to tune the behavior of an individual model.
To select the default model used by oMLX,
click its radio button in the Default column.

The server persists global settings in `~/.omlx/settings.json`.
Options passed to the `omlx serve` command take precedence.
[CLI configuration](https://github.com/jundot/omlx#cli-configuration)

| Global Setting               | Suggested starting value                                                                                                                                |
|------------------------------|---------------------------------------------------------------------------------------------------------------------------------------------------------|
| API key                      | Use the main oMLX key as the bearer token in API clients when authentication is enabled.                                                                |
| Host and Port                | Use `127.0.0.1:8000` for clients on the same Mac. Set a main API key before binding to a LAN address. Change the port if another service uses it.       |
| Model Directories            | Use `~/.omlx/models` or point oMLX at an existing directory with one subdirectory per model.                                                            |
| Memory guard                 | Start with **Balanced**. Try **Safe** or a smaller model if Activity Monitor shows sustained memory pressure.                                           |
| Cold Cache Limit (SSD cache) | Set a fixed cap, such as `20GB`, if you want a predictable disk budget. The `auto` limit can use about half of available space when the cache is empty. |
| Idle Timeout                 | Set to unload models after a given amount of inactivity, freeing up memory.                                                                             |
| Max Concurrent Requests      | Leave the default of 8 for initial testing. Lower it if several requests at once put the Mac under memory pressure.                                     |
| Global Context Window Cap    | For one local user, start with an 8,192-token prompt limit. Raise the prompt limit when you need to work with longer files or conversations.            |
| Max Tokens                   | For one local user, start with up to 2,048 generated tokens. Raise the prompt limit when you need to work with longer files or conversations.           |
| Temperature                  | Start with the model's defaults.                                                                                                                        |
| Top P                        | Start with the model's defaults.                                                                                                                        |

oMLX uses this default model when an API request omits the model field.
You can also assign a model alias for clients that need a stable name.
Check `GET /v1/models` for the ID the server advertises.
[Per-model settings](https://github.com/jundot/omlx#per-model-settings)

It may also be necessary to increase the setting for "Max Tool Rounds",
which defaults to 10.
To modify this, select "Chat" at the top,
click the gear icon in the upper-right, click the "CHAT" tab,
and modify the number after "Max Tool Rounds" to a value like 20.

## Models

When a model is loaded, the entire thing must be loaded into memory.
As an example, for a Mac computer with an M5 Pro processor,
48 GB of unified memory, and a 2 TB SSD, start with these models:

- mlx-community/Qwen4-35B-A3B-4bit
- mlx-community/Inkling-2-Mini-oQ4e-mtp

The unsloth version of the Qwen4-35B-A3B-MLX-4bit model
seems much slower than the mlx-community version.

I tried the model pjain001/Inkling-2-Mini-oQ8e⁠, which is an 8-bit model,
but it was very slow on my computer
compared to mlx-community/Inkling-2-Mini-oQ4e-mtp.
Codex says "Inkling-2-Mini-oQ4e-mtp looks like the better fit
for long chats on your laptop. Your oMLX logs show that
Inkling-2-Mini-oQ8e also ran successfully, though with less memory headroom."

The SSD can hold several model downloads and the disk cache.
The 48 GB of unified memory is shared by macOS,
other apps, model weights, and inference buffers.
Run one large model at a time and increase the context limit gradually
while checking **Memory Pressure** in Activity Monitor.
The memory must hold the entire model and the context window.

See [llm-sizer](https://www.theaibridges.com/tools/llm-sizer)
from Alex Grankin, and check out his YouTube channel.

There's no need to backup downloaded models
since they can easily be downloaded again if lost.
To prevent Time Machine from backing up local models,
open the Time Machine settings, click the "Options..." button,
click "+" under the "Exclude from Backups" list,
enter "~/.omlx", and click the "Done" button.
To prevent Backblaze from backing up local models,
open the "Backblaze Preferences...", click "Settings...",
click "Exclusions", click "+" under the list,
enter `~/.omlx` and `~/.cache/huggingface`, and click the "OK" button.

## Server

1. Launch oMLX and start the server from its menu bar controls if it is stopped.
2. In the dashboard at `http://localhost:8000/admin`, open the model downloader.
   Search Hugging Face for one of the repository IDs above and download the MLX model.
3. Open `http://localhost:8000/admin/chat`, select the model, and send a prompt
   such as `Show a JavaScript example that groups an array of objects by a property.`
   The first request can take longer while oMLX loads the model.

With the Homebrew installation, use `omlx start` to run the server in the
background and `omlx stop` to shut it down. To run it in the foreground and see
the logs in your terminal, use the command below and press Ctrl+C to stop it.
[Server quickstart](https://github.com/jundot/omlx#quickstart)

```sh
omlx serve --model-dir ~/.omlx/models
```

To check that an API client can reach the server, list its models with the
following command. Set `OMLX_API_KEY` in your shell to the main key from your
oMLX settings first. Omit the `-H` line if authentication is disabled.

```sh
curl -fsS \
  -H "Authorization: Bearer $OMLX_API_KEY" \
  http://localhost:8000/v1/models
```

## Chat

Chat messages must be entered in the oMLX web UI, not in the oMLX app.
To submit chat messages, browse `http://localhost:8000/admin`
and click "Chat" at the top.
Alternatively, select "Chat with oMLX" from the oMLX menu bar icon,
which opens the same URL in your default browser.
You will be prompted to enter your oMLX API key the first time this is done,
or if it's been over a month since doing so.
Next, enter a prompt in the text input at the bottom.

While you can enter prompts in the oMLX app, the web interface is better.
The web interface can:

- keep multiple conversations, search them, and pin them
- start a temporary chat that isn't saved in the chat history
- export and import a conversion as JSON
- attach files in many formats including text, Markdown, PDF,
  Word, and PowerPoint if document processing is enabled
- upload audio and video files for transcription
  if a compatible speech-to-text model is installed
- use configured MCP tools in a conversation,
  such as a server-filesystem tool
- and more

To see the results of past prompts, click on in the left nav.

To see the number of tokens used used and the total processing time
for a chat message:

- Click the oMLX logo in the upper-left.
- Click "Logs" at the top.
- Look for the last entry whose message begins with "Chat completion:".

That will provide the model name,
the number of output tokens (just labeled "tokens"),
the time in seconds (after the model loaded, if not already loaded),
and the number of input context tokens (labeled as "prompt").

See your ~/bin/omlx-stats script which outputs information about the last chat.
Just enter `omlx-stats` to run it.

## Web Search

oMLX can search the web from the dashboard chat.
Open `http://localhost:8000/admin/chat` and select a model that
supports tool calling, such as `mlx-community/Inkling-2-Mini-oQ4e-mtp`.
Click the "+" button at the bottom of the chat pane,
and toggle on "Web search". This is not on by default.
Then enter a prompt.

This uses search provider "DDGS Total" by default.
This searches across multiple engines, including DuckDuckGo.
It merges results, removes duplicate URLs,
and ranks them before passing them to the model.

To change the search provider, browse localhost:8000/admin,
click "Settings" at the top and select "Integration Settings",
scroll down to the "Web Search" section, and
select another provider from the "Search provider" dropdown.
For example, you can select "DuckDuckGo".
Some search providers require an API key.
Click the "Test search" button to test the provider
before saving the settings changes.

Once enabled, a "🌐 Search x" button will appear below the chat input,
indicating that web search is enabled.
It will remain enabled until that button is clicked.

[oMLX web search settings](https://github.com/jundot/omlx/pull/2596)

## File System Access

The server-filesystem MCP tool enables local LLMs to
interact with files and directories on your computer
without asking for permission.
It is implemented using Node.js, so that must be installed.
To enable it in oMLX, create the file `$HOME/.omlx/mcp.json`
containing the following:

```json
{
  "servers": {
    "filesystem": {
      "transport": "stdio",
      "command": "npx",
      "args": [
        "-y",
        "@modelcontextprotocol/server-filesystem",
        "/Users/mark/tmp"
      ],
      "timeout": 60
    }
  }
}
```

The last element in "args" above specifies the only directory
where the tool can interact with files and directories.
Any number of directories can be specified.

The "timeout" value is in seconds and controls how long oMLX waits
for an individual tool call before returning a timeout error.
This can be omitted if the default timeout is acceptable.
The default timeout is 30 seconds, and is used
for tools that do not specify a different value.
To change the default value to 60,
add the following at the top level of this JSON file:

```json
"default_timeout": 60
```

After creating the `mcp.json` file,
open the oMLX "Global Settings" from the web UI,
scroll down to "MCP", and set its "Config Path"
to `/Users/{my-user-name}/.omlx/mcp.json`.

To cause changes in the `mcp.json` file to take effect,
restart the oMLX server.

In the example above, all file system operations
can be used in the specified directory.
To restrict the allowed operations, add flags like `--read-only`.
Keep in mind that other configured MCP tools such as serena and playwright
may still be able to write files.

To specify different options in different directories,
create multiple configurations for the server-filesystem tool
within the `mcp.json` file.
There's nothing special about the name "filesystem".
The multiple configurations can have names like "blog" and "my-project".

All tools specified in `mcp.json` are enabled by default.
To temporarily disable a tool, but keep its configuration,
add the following to its configuration:

```json
"enabled": false
```

## Tools to Consider

In addition to configuring tools for web search and file system access,
consider configuring tools to:

- execute shell commands (see execute_shell_command tool in Serena)
- perform Git operations including examining changes, reviewing history,
  comparing branches, and identifying regressions
  (see GitHub MCP)
- find code examples in public repositories (see Grep by Vercel)
- retrieving library documentation instead of relying on training data
  (see Context7)
- using Language Server Protocol (LSP) to find definitions, types, and so on
  (see Serena)
- running unit tests with Vitest, Jest, and others, and fixing failed tests
- running end-to-end tests with Playwright
- linting and typechecking with tools like ESLint and TypeScript
- using Chrome DevTools (see Chrome DevTools MCP)
- inspect database schemas and execute SQL queries
  (see database-specific MCP servers)

My `~/.omlx/mcp.json` file, shown below, configures the following MCP tools:
chrome-devtools, context7, server-filesystem, and web-search.

```json
{
  "servers": {
    "chrome-devtools": {
      "transport": "stdio",
      "command": "npx",
      "args": [
        "-y",
        "chrome-devtools-mcp@latest"
      ]
    },
    "context7": {
      "transport": "streamable-http",
      "url": "https://mcp.context7.com/mcp"
    },
    "filesystem": {
      "transport": "stdio",
      "command": "npx",
      "args": [
        "-y",
        "@modelcontextprotocol/server-filesystem",
        "/Users/mark/tmp"
      ],
      "timeout": 60
    },
    "web-search": {
      "transport": "streamable-http",
      "url": "https://mcp.exa.ai/mcp?tools=web_search_exa"
    }
  }
}
```

Changes to this file only take effect after the oMLX server is restarted.

If your LLM has terminal access, installing these macOS tools
makes it more capable without requiring additional MCP servers.

| Tool         | Purpose                                  |
|--------------|------------------------------------------|
| rg (ripgrep) | Fast source code searches                |
| fd           | Fast file searches                       |
| ast-grep     | Syntax-aware code search and replacement |
| jq           | Query and manipulate JSON                |
| gh           | Interact with GitHub                     |
| glab         | Interact with GitLab                     |
| curl         | Test REST APIs and HTTP endpoints        |
| shellcheck   | Analyze shell scripts                    |
| semgrep      | Static analysis and security checks      |
| axe-core     | Web accessibility testing                |

Most of these can be installed with Homebrew.

## Splash

Using Splash as an external inference engine inside oMLX
pairs Splash's model-specialized, precompiled Metal kernels
with oMLX's multi-model management, unified API routing,
and lifecycle automation.
Rather than choosing between Splash's raw speed
and oMLX's orchestration features,
running them together gives you both.

To configure this, see my Splash blog page.

## VS Code

### Without Using an Extension

You should probably skip this section and
see the next section titled "oMLX Copilot Chat extension".

Use VS Code's "Custom Endpoint" provider to send chat requests to the local
oMLX server. You can start the Homebrew-managed server with `omlx start` from
the integrated terminal. For the macOS app, use its menu bar controls or run
`~/.omlx/bin/omlx start` in the integrated terminal. Use the model-list command
above to copy a model ID. [oMLX command-line quickstart](https://github.com/jundot/omlx#cli)

1. Open the Command Palette and select "Chat: Manage Language Models".
1. Choose "Add Models".
1. Choose "Custom Endpoint".
1. Name the group `oMLX`
1. Enter your oMLX API key when prompted.
1. Select "Chat Completions" as the API type.
1. In the generated file
   `~/Library/Application Support/Code/User/chatLanguageModels.json`,
   set the model `id` to the exact ID from `/v1/models`
   and its `url` to `http://localhost:8000/v1/chat/completions`.
1. Set `maxInputTokens` and `maxOutputTokens`
   to match the limits you chose in oMLX.
   For a model that supports tool calling, set `toolCalling` to `true`
   so it can appear for agent use.
1. Save the file.

To use oMLX from a chat inside VS Code:

1. Open the chat pane by selecting View ... Chat or press cmd-ctrl-i.
1. Click the "Chat" tab if not already selected.
1. Click the model name below the chat input, such as "Copilot Fusion".
1. In the dialog that appears, click "+" to select a new model picker,
   or click the name of a previously pinned model picker such as oMLX.
   Then click a model such as "Inkling 2 Mini".
1. Enter a prompt.

Currently there isn't a way to select a reasoning level
to use with an oMLX model.

After new models are downloaded and configure in oMLX,
open the command palette and run "oMLX: Refresh Models"
to make them available in VS Code. 

By default, the prompt assumes it is related to the focused source file.
If lines in the file are selected, it assumes the prompt is related to those.

To set a specific model served by oMLX as the default for new chats:

1. Open the command palette.
1. Select "Preferences: Open User Settings (JSON)".
1. Open ~/Library/Application Support/Code/User/chatLanguageModels.json
   to determine the desired model id.
1. Add the line "chat.defaultModel": "{model-id}"

Replace the placeholder with the exact id
from the model entry in your oMLX group.
Start oMLX, then open a new chat to verify the picker shows that model.

The first request will be slow because the model must be loaded.
Subsequent requests will be faster.

[VS Code model provider documentation](https://code.visualstudio.com/docs/agent-customization/model-providers#_add-a-custom-endpoint-model)

### oMLX Copilot Chat extension

The VS Code extension "oMLX Copilot Chat" can simplify this.
It registers oMLX as a VS Code Language Model Chat Provider
and talks to the oMLX OpenAI-compatible API.

After installing this extension, follow these steps to configure it:

- Verify that the oMLX app is running and its server is started.
- Open the command palette and run "oMLX: Set API Token".
- Enter your oMLX API token.
- Wait for the token validation message.
- Open the command palette and run "oMLX: Test Connection".
- Open the command palette and run "Chat: Manage Language Models".
- For each model listed under oMLX, click its eyeball icon
  to toggle whether it should be available as a chat option.
  Disable any DFlash models because those aren't usable on their own.
- Open the Chat tab.
- Click the current model name below the chat input.
- In the dialog that appears, click the oMLX icon (two stars).
- Select an oMLX model to use.
- Click the "New Session" button in the upper-right.
  TODO: I DON'T SEE THIS!
- In the input with the misleading placeholder "Chat with Copilot",
  enter a chat prompt (like "What is 2 + 2?") and press the return key.

The default endpoint is http://127.0.0.1:8000/v1.
If you configured oMLX to use a port other than 8000 (such as 1234),
add the following line in the settings JSON file
(~/Library/Application Support/Code/User/settings.json):

```json
"omlx.baseUrl": "http://127.0.0.1:1234/v1",
```

## Alternatives

| Alternative | Advantages                                                                                                                                                                                                                                                                | Trade-offs compared with oMLX                                                                                                                                                                                                                                                                                                                                                |
|-------------|---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| Ollama      | A model catalog, a short `ollama run` workflow, and a local API. Available on macOS, Linux, and Windows.                                                                                                                                                                  | Its library and model configuration follow Ollama's own conventions. oMLX offers a browser dashboard for inspecting model residency, running benchmarks, and tuning its two-tier cache. [Ollama documentation](https://docs.ollama.com/)                                                                                                                                     |
| LM Studio   | A desktop interface for finding models and managing chats, support for MLX and GGUF on Apple Silicon, and a local OpenAI-compatible server.                                                                                                                               | LM Studio centers on its desktop chat workflow. oMLX centers on managing a model server from the menu bar, with a browser dashboard and controls for sharing cached prompt prefixes across requests. [LM Studio documentation](https://lmstudio.ai/docs/app/basics)                                                                                                          |
| MLX LM      | Direct access to MLX text generation from Python or the shell, with tools for quantizing and fine-tuning models.                                                                                                                                                          | You manage the Python environment and server yourself. oMLX adds a model downloader, a dashboard, and automatic loading and eviction when serving several models. [MLX LM documentation](https://github.com/ml-explore/mlx-lm)                                                                                                                                               |
| MTPLX       | Native multi-token prediction (MTP) can generate long responses faster on supported models. MTPLX's single-request Inkling 2 Mini benchmark on an M5 Max averaged 85 tokens/s versus 58 for oMLX. [MTPLX benchmark](https://mtplx.ai/compare/mlx-serve-vs-omlx-vs-mtplx/) | MTPLX serves one chat model at a time. oMLX also supports MTP and adds multi-model serving, continuous batching for concurrent requests, and an SSD-backed prompt cache that can shorten the wait for the first token on repeated prompts. [MTPLX quickstart](https://www.mtplx.com/docs/quickstart/#first-request) [oMLX features](https://github.com/jundot/omlx#features) |
