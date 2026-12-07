---
navigation:
  key: Splash
layout: topic-layout.njk
---

## Overview

[Splash](https://inco.ai/blog/splash/) is an open-source inference engine
for local compute, built around the model.
Its claim to fame is the number of tokens it can generate per second.
It requires a Mac with an Apple M3 processor or newer and macOS 26.4 or later.

[Splash quick start](https://github.com/incoai/splash#quick-start)

## Installing

To install Splash using Homebrew, open a terminal
and enter `brew install incoai/tap/splash`.

## Models

Splash currently supports the following models:
Qwen4-35B-A3B, Qwen3.8-27B, Qwen3.8-Flash-Next,
Qwen3.6-35B-A3B, Ornith-1.5-122B, Flint, and Inkling-2-Mini.
The project also lists the PQ2_0 builds of Prism ML Ternary Bonsai 2 and 2.5.

Pass a supported Hugging Face repository to `--model`.
For a GGUF repository, append the quantization variant after a colon,
as in the server command below. For an MLX build, use the repository name
on its own, such as `mlx-community/Qwen3.8-27B-4bit`.
Splash selects a matching DFlash2 draft model automatically.

[Supported models and variants](https://github.com/incoai/splash#models)

## Server

To start a Splash server, open a terminal
and enter a command like the following:

```bash
splash serve --model mlx-community/Qwen4-35B-A3B-4bit
```

Another model to consider is Duckets/Inkling-2-Mini-Splash.
However, the Qwen4 model above seems significantly faster in my testing.

If the specified model has not yet been downloaded,
the download process will start automatically.
Depending on the model size, this could take around a half hour to complete.

After the model is downloaded (or if it was already downloaded),
the model will be loaded and
many steps (14) labeled "Warming up" will be logged.
This only takes around 10 seconds.

Wait until the server outputs "Ready" before browsing its web UI.

WARNING: With 48 GB of memory or less, you cannot run two inference engines
(like oMLX and Splash) at the same time.

## Configuring

Splash chooses memory and context limits automatically.
Override them or change other server settings
by adding flags to the `splash serve` command.

| Example option       | When to use                                                                                            |
|----------------------|--------------------------------------------------------------------------------------------------------|
| `--port 8001`        | Use a different port when another server already uses the default port, 8000.                          |
| `--max-memory 28G`   | Cap Metal memory use to leave room for other apps.                                                     |
| `--max-context 32K`  | Limit the number of tokens the model can hold in context.                                              |
| `--idle-release off` | Keep the model loaded between requests. By default, Splash releases it after 10 minutes of inactivity. |

Run `splash serve --help` for the full list.

[Server options](https://github.com/incoai/splash/blob/main/docs/server.md#server-options)

## Chat

Once the server prints `Ready`,
open the chat page (localhost:8000) in a browser,
type a message, and send it.

From a script or terminal, send a POST request
to the OpenAI-compatible Chat Completions endpoint.
For example:

```sh
curl http://127.0.0.1:8000/v1/chat/completions \
  -H 'Content-Type: application/json' \
  -d '{
    "model": "unsloth/Qwen3.8-27B-GGUF:UD-Q4_K_M",
    "messages": [{"role": "user", "content": "What is speculative decoding?"}]
  }'
```

Use the model ID returned by `GET /v1/models` to serve a different model.

[Splash API reference](https://github.com/incoai/splash/blob/main/docs/api.md)

## Web Search

Web search requires a client that can run a search tool.
Splash returns the tool call, and the client runs it and sends back the results.
[Splash tool calling](https://github.com/incoai/splash/blob/main/docs/api.md#tool-calls)

There are several options for clients, including OpenCode and oMLX.

To configure oMLX as a Splash client:

1. Start the oMLX application.
1. Browse its admin dashboard at http://localhost:{port}/admin.
1. Click "Settings" at the top and select "Model Settings".
1. Click the gear icon to the right of the target model,
   such as as mlx-community/Qwen4-35B-A3B-4bit.
1. Under "EXTERNAL ENGINES", verify that Splash is listed
   and marked as "Found automatically."
1. Click "Settings" at the top and select "Model Settings".
1. Under "ACCELERATION", toggle on "DFlash"
   and select "RadixArk/Qwen4-35B-A3B-Dflash2".
1. Untoggle "DFlash" now?
1. Under "ADVANCED SETTINGS", toggle on "Use external engine"
   and select "Splash" as the engine.
1. Click the Save button at the bottom of the dialog.

To use Splash to process a chat message,
select the model being served by Splash
(such as mlx-community/Qwen4-35B-A3B-4bit)
in the dropdown below the chat input.
Then enter a chat message.

oMLX starts its own splash serve process on a free localhost port
when it loads the model.
It is not necessary to manually start a Splash server.

To verify that this is working, examine a log file
in the ~/.omlx/logs/splash directory.

## Writing Files

File writes use the same tool-calling mechanism.
Open a terminal in the directory you want to work in and run `splash opencode`.
In OpenCode's Build mode, ask it to create a file such as `notes.md`
and approve the change if prompted.
OpenCode's `write` tool creates files,
and its `edit` tool changes existing files.
The client's permissions control which writes it can perform.
[OpenCode file tools](https://opencode.ai/docs/tools/#files)

## VS Code

Open your project in VS Code and run `splash opencode`
in the integrated terminal while the Splash server is running.
The launcher configures OpenCode to use the model served by Splash.
If you started Splash on a different port, pass it to the launcher.
For example `splash opencode --port 8001`.
[Splash agent launchers](https://github.com/incoai/splash/blob/main/docs/server.md#agent-launchers)

To use the model in VS Code's Chat view,
run **Chat: Manage Language Models** from the Command Palette,
then choose **Add Models** and **Custom Endpoint**.
Choose **Chat Completions** and enter the server's API key
if you configured one.
In the `chatLanguageModels.json` file that opens, set the model's `url`
to `http://127.0.0.1:8000/v1/chat/completions` and
its `id` to the model ID returned by `GET /v1/models`.
Save the file and select the model in the Chat model picker.
[VS Code custom endpoints](https://code.visualstudio.com/docs/agent-customization/model-providers#add-a-custom-endpoint-model)
