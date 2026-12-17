---
navigation:
  key: Splash
layout: topic-layout.njk
---

## Overview

[Splash](https://inco.ai/blog/splash/) is an
open-source inference engine for Apple silicon.
It uses DFlash2 speculative decoding (which requires additional models)
and model-specific Metal kernels to speed up token generation.
Splash requires an M3 or newer and macOS 26.4 or later.

[Splash quick start](https://github.com/incoai/splash#quick-start)

## Installing

Install the Splash CLI with Homebrew.

```sh
brew install incoai/tap/splash
```

## Models

Splash currently supports the following models:
Qwen4-35B-A3B, Qwen3.8-27B, Qwen3.8-Flash-Next,
Qwen3.6-35B-A3B, Qwen3.5-122B-A10B (including Ornith-1.5-122B),
Flint, and Inkling-2-Mini.
The project also lists the PQ2_0 builds of Prism ML Ternary Bonsai 2 and 2.5.

Pass a supported Hugging Face repository ID to `--model`.
For an MLX model, use the repository ID, such as `mlx-community/Qwen4-35B-A3B-4bit`.
For a GGUF model, add the quantization variant after a colon, as in
`unsloth/Qwen4-35B-A3B-GGUF:UD-Q4_K_M`.

A DFlash2 draft model is a lightweight, specialized neural network
used in block-based speculative decoding to accelerate local LLM inference
without changing the output quality of your main model.
When you run Splash directly,
it selects a matching DFlash2 draft model automatically.

[Supported models and variants](https://github.com/incoai/splash#models)

## Server

Start a standalone Splash server in a terminal.

```bash
splash serve --model mlx-community/Qwen4-35B-A3B-4bit
```

This listens on port 8000 by default, which is the same port used by oMLX.
To use a different port, add `--port {number}` to the `splash` command.

Another option is `Duckets/Inkling-2-Mini-Splash`. In my testing,
the Qwen4 checkpoint above generated tokens faster.

On the first run, Splash downloads the model and its draft.
Depending on the model size, this could take around a half hour to complete.

Later runs reuse the downloaded files.
Wait for the server to print `Ready`.
Warmup takes around 10 seconds.
Leave the terminal open while using Splash.
Press Ctrl+C in that terminal to stop the server.

## Configuring

Standalone Splash chooses memory and context limits automatically.
Override them or change other server settings
by adding flags to the `splash serve` command.

| Example option       | When to use                                                                                            |
|----------------------|--------------------------------------------------------------------------------------------------------|
| `--port 8001`        | Use a different port when another server already uses the default port, 8000.                          |
| `--max-memory 28G`   | Cap Metal memory use to leave room for other apps.                                                     |
| `--max-context 32K`  | Limit the number of tokens the model can hold in context.                                              |
| `--idle-release off` | Keep the model loaded between requests. By default, Splash releases it after 10 minutes of inactivity. |

If you run a standalone Splash server alongside oMLX, both compete for unified
memory. How much they need depends on the models and context limits.
If Splash cannot start, unload the other model or try a smaller context limit.

Run `splash serve --help` for the full list.

[Server options](https://github.com/incoai/splash/blob/main/docs/server.md#server-options)

## Chat

Once the server prints `Ready`,
open the [local chat page](http://127.0.0.1:8000) in a browser
and send a message.
If you set `--port`, use that port in the URL and in the commands below.

From a script or terminal, send a POST request
to the OpenAI-compatible Chat Completions endpoint.
For example:

```sh
curl http://127.0.0.1:8000/v1/chat/completions \
  -H 'Content-Type: application/json' \
  -d '{
    "model": "mlx-community/Qwen4-35B-A3B-4bit",
    "messages": [{"role": "user", "content": "What is speculative decoding?"}]
  }'
```

If you started Splash with another checkpoint,
run `curl http://127.0.0.1:8000/v1/models`
and use the served model ID in the request.
You can also omit `model` to use the currently served model.

[Splash API reference](https://github.com/incoai/splash/blob/main/docs/api.md)

## Using Splash with oMLX

oMLX can use Splash as an external engine for a model in its model list.
This setup can be faster than running either engine on its own.
NOTE: oMLX 0.8.6 and above may be faster than Splash.
oMLX starts its own `splash serve` process on a free local port
when it loads the model.
You can then send chat and API requests to oMLX, which forwards them to Splash.

1. Open the oMLX web dashboard.
   The default admin URL is `http://127.0.0.1:8000/admin`.
1. Open **Settings → Integrations → External engines** and
   confirm that oMLX shows the Splash launcher and version.
   Enter the launcher path if oMLX did not find it.
1. Download a supported checkpoint in oMLX,
   such as `mlx-community/Qwen4-35B-A3B-4bit`.
   This checkpoint requires Splash 1.7.6 or later.
1. Open the checkpoint's **Model Settings → Advanced** and
   use the draft download button to get the matching DFlash2 draft.
   For Qwen4, that is `RadixArk/Qwen4-35B-A3B-Dflash2`.
1. In the same settings, enable **Use external engine**,
   select **Splash**, and save.
   The **DFlash** toggle under **Acceleration**
   configures oMLX's own MLX engines.
1. In the oMLX dashboard chat, select the checkpoint
   and send a message to load it.
   Look for the Splash log in `~/.omlx/logs/splash/` to verify startup.

[oMLX Splash setup](https://github.com/jundot/omlx/blob/main/docs/Splash.md#setup)

## Web Search

Splash returns tool calls for the client to execute.
In the oMLX dashboard chat, select the model configured above,
open the **+** menu below the chat input, and enable **Web search**.
Send a prompt that needs current information.

[oMLX web search settings](/blog/oMLX/#web-search) ·
[Splash tool calling](https://github.com/incoai/splash/blob/main/docs/api.md#tool-calls)

## Writing Files

After configuring Splash as an external engine,
set up the `server-filesystem` MCP server in oMLX
and use the oMLX dashboard chat.
See the "Writing Files" section on the oMLX blog page.
[oMLX file-writing setup](/blog/oMLX/#writing-files)

## VS Code

Configure VS Code to use oMLX as its custom endpoint,
and select the model you configured to run through Splash.
See the "VS Code" section in the oMLX blog page.

The first request after the model has been unloaded
takes longer because oMLX has to load it again.
[oMLX setup for VS Code](/blog/oMLX/#vs-code)
