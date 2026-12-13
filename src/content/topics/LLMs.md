---
navigation:
  key: LLMs and AI
layout: topic-layout.njk
---

## Overview

A large language model (LLM) is a neural network
trained on large amounts of text to learn patterns in language.
Most LLMs used for chat are based on the Transformer architecture
and are trained to predict the next token in a sequence.
Training adjusts the model's numerical parameters, including its weights.
A model labeled `8B` has roughly eight billion parameters.

When a prompt is entered, a tokenizer splits it into
tokens, such as words, parts of words, and punctuation.
During inference, the model uses the prompt and
the tokens it has already generated to predict what could come next.
The inference engine selects a token and
repeats the process to produce a response.
The context window limits how many tokens the model can consider at once,
including the prompt, conversation history supplied by the application,
and generated response.

The context includes:

- the chat conversation, including user prompts and previous model responses
- content from supplied files, including text, images, audio, and video
- instructions that define the model's role, behavior, and constraints
  (TODO: Is this typically the contents of agents.md?)
- tool definitions, including those provided through MCP
- tool call requests and their results
- information retrieved from external sources
- information retained from previous conversations
- tokens generated during the current response

Every model has a limit on the amount of context it can process,
known as its context window size.
Many inference engines can be configured to use a smaller context window
in order to reduce memory requirements.
When the limit is reached and more context needs to be accommodated,
older context data may be removed or summarized.
This can result in information from earlier interactions being forgotten.

For efficient local inference, a computer should have enough
available physical memory to hold the operating system,
all running applications, the entire model, and the context.

Typically, macOS consumes around 4 GB of memory, although this varies
depending on system configuration and running background services.
Typically, Windows 11 consumes 8 to 10 GB
for the operating system and background applications.

![local LLM ecosystem](/blog/assets/local-llm-ecosystem.png "local LLM ecosystem")

## Commercial LLMs

When you use AI services such as Claude or OpenAI Codex
through an API without a subscription,
you generally pay for both input and output tokens.
This is known as pay-as-you-go pricing.

Input tokens include prompts, system instructions, conversation history,
source code, and files supplied to the model.

Output tokens include generated text, source code, and other responses.
Cached input tokens include previously processed input
that can be reused, typically at a discounted rate.
Reasoning tokens include internal thinking performed by reasoning models,
generally billed as output tokens.

Output tokens typically cost considerably more than input tokens.

Prices are typically expressed in dollars per one million tokens,
although you are billed based on actual usage
rather than having to purchase a million tokens at a time.

Here are representative standard API rates as of December 2026,
per million tokens.

| Model            | Input tokens | Cached input tokens | Output tokens |
|------------------|-------------:|--------------------:|--------------:|
| Claude Opus 5.5  |        $4.00 |               $0.20 |           $20 |
| Claude Fable 5.2 |        $8.00 |               $0.20 |        $40.00 |
| GPT-6.2 Sol      |        $2.00 |               $0.10 |        $10.00 |
| GPT-6.2 Astra    |        $8.00 |               $0.40 |        $40.00 |

Longer contexts, cache creation, and certain tools can incur additional charges.

## Local LLMs

Sending prompts using commercial LLM services
can be costly, may expose sensitive data, and requires being online.
Those issues are addressed by using local LLMs,
while giving up some performance and response quality
compared to frontier models like Claude and GPT (used by Codex).
But with so many ways to run LLMs locally,
it can be hard to know where to start.
The best setup depends on your hardware and goals.

Comparing the capabilities of local LLMs to cloud-based frontier models
is similar to comparing slide rules to calculators.
Both can compute the products of floating point numbers.
But it takes longer to do this on a slide rule than a calculator
and the results aren't as accurate.

## Common Tasks

The following is a list of common tasks performed using local LLMs:

- Software development

  This includes code generation, completion, explanation, debugging,
  refactoring, review, and translation to other programming languages.
  It can generate documentation and many kinds of tests.
  Agentic coding can autonomously modify files, execute commands, and run tests.

- Writing and editing

  This includes generating emails, letters, articles, and creative writing.
  It can correct spelling and grammar, rewrite text for clarity,
  adjust tone and reading level, generate outlines, summarize long documents,
  translate between languages, and generate titles and headlines.
  
- Research and learning

  It can answer general knowledge questions, explain complex concepts,
  compare technologies and products, provide step-by-step tutorials,
  generate study guides and flashcards, create practice questions,
  analyze arguments, and conduct web research using external search tools.

- Speech to text

  It can transcribe speech into text and generate speech audio from text.
  In macOS, the easiest way to transcribe speech into text
  is to use the free [Handy app](https://handy.computer).

- Document processing

  It can answer questions about local documents (including PDFs),
  summarize technical documentation, compare multiple documents,
  classify documents by subject,
  convert unstructured text into structured data, and
  extract names, dates, and other data.

- Data analysis

  It can analyze CSV and JSON files, interpret spreadsheet data,
  identify patterns and anomalies, generate regular expressions,
  transform data between formats, generate synthetic test data,
  categorize and label data, generate reports from raw data,
  and perform sentiment analysis.

- Reasoning and problem-solving

  It can solve mathematical problems, solve logic puzzles,
  evaluate alternative approaches, make recommendations,
  break complex problems into smaller tasks, develop implementation plans,
  identify potential risks, and brainstorm solutions.

- Personal productivity

  It can create task lists, develop schedules and itineraries,
  summarize meeting transcripts, extract action items from notes,
  organize personal information, create checklists,
  assist with decision-making, and generate meal plans.

- Image understanding

  It can describe photographs, interpret screenshots,
  extract text from images (OCR), analyze charts and graphs,
  interpret diagrams, review user interface designs,
  generate HTML and CSS from screenshots, and
  diagnose application errors from screenshots.

- Automation and tool usage

  It can process local files (read, create, and modify),
  execute shell commands, search the web, interact with websites,
  query databases, call REST APIs, test web applications with Playwright,
  interact with Git repositories,
  invoke Model Context Protocol (MCP) servers, and
  execute multi-step workflows autonomously.

- Specialized machine learning tasks

  It can perform text classification, named entity recognition,
  information extraction, content moderation, semantic similarity analysis,
  function selection, and tool selection.

## Models

A model file contains weights learned during training,
stored in one or more binary files.
Each weight is represented by a floating point number.
Depending on the format, the files can also include
architecture settings, tokenizer data, and defaults for text generation.

The majority of the data in a model file is weights, but they can also include
metadata about versioning and training, and configuration that
describes the architecture, settings, and generation defaults.

Model files can be quite large.
A good goal is to select models that
fit within half the total memory in your computer.
But it's possible to use models that are larger than this.

Each weight is a floating point number that can be positive or negative.
Most weight values are between -0.2 and 0.2, but they can have any value.
Large values are referred to as outliers.

Most full (unquantized) models use 16-bit weight values (FP16 or BF16),
but some use 32-bit values (FP32).

The name of each model typically indicates the number of parameters it uses.
For example, 35B means the model has around 36 billion parameters,
the vast majority of which are weights.

### Quantization

Smaller versions of full models are produced by
using lower precision values for the weights,
typically only 8 or 4 bits per weight.
The number of weights is not changed.
Such models are referred to as being "quantized".
Quantized models are useful in computers with
insufficient memory to hold their corresponding full model,
but their results are typically less accurate.

With 4-bits per weight, there can only be 16 distinct values.
However, most quantization approaches divide the weights
into groups of 32, 64, or 128 weights.
Each group has a scaling factor that is multiplied by
the weights in the group to get their actual values.
This allows the weights to have a much larger range of values.

Quantization reduces the number of bits used to represent model weights.
This allows you to run larger models locally without requiring as much memory.

The primary trade-off between 4-bit, 6-bit, and 8-bit LLMs
is memory consumption and inference speed versus response quality.

| Characteristic        | 4-bit                 | 6-bit             | 8-bit               |
|-----------------------|-----------------------|-------------------|---------------------|
| Memory usage          | Lowest                | Moderate          | Highest             |
| Generation speed      | Typically fastest     | Intermediate      | Typically slowest   |
| Response quality      | Good                  | Very good         | Near original       |
| Reasoning accuracy    | More degradation      | Minor degradation | Minimal degradation |
| Coding accuracy       | More potential errors | Very good         | Excellent           |
| Download size         | Smallest              | Moderate          | Largest             |
| Long-context headroom | Most                  | Moderate          | Least               |
| Power consumption     | Typically lowest      | Moderate          | Typically highest   |

These comparisons assume the same underlying model
and comparable quantization techniques.
Actual results vary by model architecture and inference engine.

Memory requirements

The following table shows approximate memory requirements,
assuming uniform quantization, for model weights alone,
excluding quantization overhead, context caching, and runtime memory.

| Parameters | 4-bit |   6-bit | 8-bit |
|------------|------:|--------:|------:|
| 8 billion  |  4 GB |    6 GB |  8 GB |
| 14 billion |  7 GB | 10.5 GB | 14 GB |
| 32 billion | 16 GB |   24 GB | 32 GB |
| 70 billion | 35 GB | 52.5 GB | 70 GB |

#### 4-bit models

Pros

- Significantly lower memory requirements.
- Typically faster token generation, especially on memory-bandwidth-limited hardware like Apple Silicon.
- Enable running models with more parameters.
- Leave more memory available for long conversations and other applications.

Cons

- Greater potential for hallucinations and incorrect answers.
- Can struggle more with complex reasoning and mathematics.
- May introduce subtle errors in generated code.
- Can be less reliable at following complicated instructions and producing structured output.

#### 6-bit models

Pros

- Excellent balance between performance and accuracy.
- Often difficult to distinguish from 8-bit models in everyday use.
- Use approximately 25% less weight memory than 8-bit models.
- Generally preserve most of the original model’s capabilities.

Cons

- Require approximately 50% more weight memory than 4-bit models.
- Less commonly available in MLX format.
- Speed improvements over 8-bit depend on inference engine optimizations.

#### 8-bit models

Pros

- Minimal quality loss compared with a full-precision model.
- Better preservation of subtle reasoning capabilities.
- Generally more reliable for complex programming tasks.
- Less risk of quantization-related errors.

Cons

- Twice the theoretical weight memory requirements of 4-bit models.
- Typically slower token generation.
- Less memory available for large context windows.
- May prevent you from running larger, more capable models.
- Larger models versus higher precision

A larger 4-bit model will often outperform a smaller 8-bit model.

For example, assuming comparable model families and training quality:

| Model        | Weight memory | Likely capability                      |
|--------------|--------------:|----------------------------------------|
| 8B at 8-bit  |          8 GB | Good                                   |
| 14B at 4-bit |          7 GB | Better                                 |
| 32B at 4-bit |         16 GB | Significantly better                   |
| 14B at 8-bit |         14 GB | Better precision, but fewer parameters |

Increasing parameter count often provides more benefit
than increasing quantization precision,
although this is not universally true.

### Mixture of Experts

A mixture-of-experts (MoE) model has several sub-networks called experts.
A router decides which experts process each token at certain layers.
The router usually picks one or two experts, and
the layer combines their outputs using weights from the router.

For example, a layer might contain eight experts and use two per token.
Two neighboring tokens can go to different pairs,
and the same word can be routed differently in different contexts.
The experts learn during training and can develop different strengths,
though those strengths rarely map neatly to labels like "coding" or "math".

Some models have names containing something like "35B-A3B".
"35B" means 35 billion total parameters are stored in the model.
"A3B" means it is a "mixture-of-experts" (MoE) model where
only 3 billion parameters are active when processing each token.

The main benefit of an MoE model is that it can have
many more parameters than it uses for any one token.
This gives it more capacity while keeping per-token computation
lower than in a dense model with the same total parameter count.
The trade-off is that the system still needs access to all the expert weights,
and routing adds overhead, especially when experts are spread across GPUs.

## Inference Engines

An inference engine runs a trained model.
It tokenizes input prompts, loads the model weights,
runs the model's computations on a CPU or accelerator such as a GPU,
and uses the model's scores to select the next token.
It typically keeps a key-value (KV) cache so the model can
reuse earlier attention computations as it generates more tokens.
Engines built for serving can also batch work from multiple requests
and stream text back as it is generated.

Text prompts are converted to a sequence of integers
through a process called tokenization.
The tokenizer splits the text into tokens, which can be whole words,
portions of words, punctuation, or whitespace.
Each token is mapped to a unique integer, which is its token ID,
using a predefined vocabulary associated with the model.
The resulting sequence of integers is passed to the model,
which converts each token ID into a vector of numbers called an embedding.
For example, the input prompt "I love programming!" could be
split into the tokens "I", "love", "programming", and "!".
Those tokens could be represented by the token IDs 40, 3021, 15840, and 0.

Many LLM tokenizers use an algorithm called Byte Pair Encoding (BPE),
which builds a vocabulary by repeatedly merging frequently occurring
sequences of bytes or characters during tokenizer training.
Token IDs are just vocabulary indexes.
Their numeric values have no inherent semantic meaning.

<img alt="LLM flow" style="width: 90%"
  src="/blog/assets/llm-flow.png"
  title="LLM flow">

Popular inference engines and libraries include the following.

- **llama.cpp** runs GGUF models locally on CPUs and a range of GPUs.
  It provides command-line tools and an HTTP server.

- **MLX LM** runs language models on Apple Silicon
  using Apple's MLX framework.
  It provides Python and command-line tools for
  generating text, converting models, and quantizing weights.

- **vLLM** serves models for many concurrent requests.
  It uses continuous batching to add new requests while others are generating
  and PagedAttention to manage KV cache memory.
  It includes an OpenAI-compatible HTTP API.

- **SGLang** serves language and multimodal models
  and can reuse cached work from the start of a prompt
  when several requests share the same prefix.

- **TensorRT LLM** is NVIDIA's library for running and serving LLMs on its GPUs.
  It supports execution across multiple GPUs for large models.

- **ONNX Runtime GenAI** runs compatible ONNX model exports and
  provides APIs for text generation.

## Local Model Applications and Servers

The inference engine is the component that runs the model and generates tokens.
A local model application or server uses one or more inference engines and
provides ways to download and manage models, chat with them,
or connect other software through an API.
The roles can overlap within a single project.
For example, `llama.cpp` includes both an inference engine and an HTTP server.

- **Ollama** manages model downloads and gives users
  a command-line interface, a desktop app, and a local API.
  Its server dispatches local requests to a bundled inference backend.
  [Ollama quickstart](https://docs.ollama.com/quickstart)
  [Ollama backend documentation](https://github.com/ollama/ollama/blob/main/docs/development.md#native-build-model)

- **LM Studio** provides a desktop interface for finding, downloading, and
  chatting with models, and can serve them through a local API.
  It uses `llama.cpp` for GGUF models and
  also offers an MLX runtime on Apple Silicon.
  [LM Studio documentation](https://lmstudio.ai/docs/app)

- **oMLX** is an inference server with a macOS menu bar app and a web dashboard.
  It uses MLX LM to run supported language models on Apple Silicon
  and can delegate supported GGUF models to the external Splash engine.
  [oMLX documentation](https://github.com/jundot/omlx#models)

When choosing a model download,
check which runtime the application will use for that model.
For example, in LM Studio, a GGUF download goes to `llama.cpp`,
while a compatible MLX download goes to the MLX runtime.

## Harnesses

An agent harness is the software that connects an LLM to tools
and coordinates the steps it takes to complete a task.
The inference engine generates the model's response.
The harness decides what context to send with each request,
which tools to make available, and whether a requested action is permitted.
It can also save session history and summarize older messages
as the conversation approaches the model's context limit.

When the model requests a tool call, the harness runs the tool
(if the action is allowed) and sends the result back to the model.
The model can then request another tool call or return an answer.
This is called the agent loop.
For example, a coding agent can read a source file, edit it, and run tests.
If a test fails, the model can use the test output to revise the edit
and ask the harness to run the tests again.

Examples of coding agents with harnesses include the following.

- **OpenAI Codex** runs shell and file tools in a sandbox and supports
  tools provided by Model Context Protocol (MCP) servers.
  [Codex harness overview](https://openai.com/index/unlocking-the-codex-harness/)
- **Claude Code** can read and edit project files and run commands
  from a terminal or an editor integration.
  [Claude Code documentation](https://code.claude.com/docs/en/overview)
- **OpenCode** supports models from cloud providers and local servers,
  including Ollama and LM Studio.
  [OpenCode model configuration](https://opencode.ai/docs/models/)
- **Pi** is a minimal terminal-based coding agent that supports multiple
  model providers and lets you add tools and workflows through extensions.
  **Warning:** By default, Pi can edit or overwrite files and
  run shell commands that delete them without asking for approval.
  Its tools run with the permissions of the account that launched Pi,
  so they can also affect files outside the project folder.
  [Pi project site](https://pi.dev/)


When a coding agent uses a local model,
its harness sends requests to a local model server,
which uses an inference engine to run the selected model.
For example, OpenCode can send requests to oMLX
through its OpenAI-compatible API. OpenCode runs the agent loop,
and oMLX serves the model.
For the agent loop to work, the model must be able to produce tool calls
in a format the server can parse and return to the harness.

The oMLX macOS app manages the local model server,
and its built-in web chat can act as a lightweight harness.
With a compatible model and web search enabled,
the chat can run a search requested by the model and send the results back.
The model can then request another search or use the results to answer.

## Model Formats

The same model can be distributed in several formats.
Before downloading one, verify that
your inference engine supports the model architecture,
the way it is packaged, and any quantization scheme it uses.

Popular formats include:

- **Safetensors (`.safetensors`)** stores arrays of model weights.
  Hugging Face Transformers models commonly include one or more weight files,
  a separate `config.json` that describes the architecture, and tokenizer files.
  When the weights are split into multiple files called shards,
  an index maps each weight tensor to its file.
  Keep these files together when downloading the model.

- **GGUF (`.gguf`)** packages model weights with metadata
  about the architecture and tokenizer, usually in one file.
  It stands for GPT-Generated Unified Format.
  It is designed for local inference with engines such as `llama.cpp`
  and supports both floating-point weights
  and quantized variants such as `Q4_K_M`.
  Large releases can be split across files, and
  some multimodal models also need a separate vision projector file.

- **MLX model packages** are built for Apple's MLX framework on Apple Silicon.
  It likely stands for Machine Learning eXplore.
  They typically use `.safetensors` for weights
  and include a configuration and tokenizer files.
  The configuration describes how to load any MLX-quantized weights.
  To run a model through oMLX's MLX backend, look for a release built for MLX,
  such as one from `mlx-community`.
  The `.safetensors` extension alone tells you how the tensors are stored,
  so check the model card for runtime compatibility.

- **PyTorch checkpoints (`.bin`, `.pt`, or `.pth`)**
  typically contain a model's saved parameters.
  A training checkpoint can also include optimizer state so training can resume.
  Older Hugging Face repositories may use `pytorch_model.bin` for their weights.

- **ONNX (`.onnx`)** describes the model as a graph of operations
  for inference with engines such as ONNX Runtime.
  It stands for Open Neural Network Exchange.
  An export can include the weights in the graph file
  or store them in accompanying data files.

Labels such as `GPTQ` and `AWQ` identify quantization methods.
Models using these methods can also be distributed in `.safetensors` files
and need an inference engine that supports the advertised method.

## Popular Models

AI models can be explored and downloaded from
[Hugging Face Hub](https://huggingface.co),
which is a large repository of AI models,
including LLMs that can be downloaded and run locally.
Most are open source and free to run locally,
and are referred to as "open weight models".

Model IDs are comprised of a publisher name, a slash, and a model name.
The model name encodes the number of parameters it uses (in billions)
and other codes that reveal things like its quantization level (ex. 4bit)
and format (ex. mtp or Splash).

Currently, the top open-weight models for coding tasks,
in order from most to least performance on my computer,
include the following:

- Qwen: mlx-community/Qwen4-35B-A3B-4bit

  As of December 2026, this is the best small, open model.
  35B means the model uses 35 billion parameters.
  A3B means 3 billion activated parameters per token.

  The Qwen 4, from Alibaba, model supports SSD offload.
  This allows storing the model's embedding table on an SSD
  rather than in memory, which enables running on a machine
  that otherwise would have insufficient memory.
  For example, this enables the Qwen 4 8-bit model
  to run on a computer with 64 GB of memory.

  > Alibaba Group is a Chinese multinational technology company
  > and one of the largest technology companies in the world.
  > Although originally known for e-commerce, it has become
  > a major player in cloud computing and artificial intelligence.
  >
  > Alibaba's original "Qwen Technical Report"⁠ explains that
  > Qwen is a shortened form of Qianwen,
  > meaning "thousands of prompts".
  >
  > Qian (千) — thousand  
  > Wen (问) — question or to ask  
  >
  > Qwen is pronounced "kwen" which rhymes with "when".
  > It is not an acronym.

- Inkling Splash: Duckets/Inkling-2-Mini-Splash
- Inkling 4-bit: mlx-community/Inkling-2-Mini-oQ4e-mtp 

  oQ4e means the model is quantized using oMLX's oQ format,
  uses 4-bit quantization, and is a "mixture of experts" model.

- Inkling 8-bit: pjain001/Inkling-2-Mini-oQ8e
- DeepSeek: mlx-community/DeepSeek-R1-Distil1-Qwen-32B-4bit 

These models are popular, but do not fit on my computer:

- Gemma: mlx-community/gemma-4-31B-it-qat-4bit 
- GLM: mlx-community/GLM-4.7-Flash-6bit 
- Kimi: mlx-community/Kimi-Linear-48B-A3B-Instruct-5bit

On a Mac with an M5 processor and 48 GB of memory,
the recommended models to try are Qwen 4 4-bit and Inkling 2 Mini 8-bit.

There are many accounts that contribute models to Hugging Face.
Trusted original model accounts include deepseek-ai (DeepSeek),
google (Gemma), openai (GPT-OSS), moonshotai (Kimi), and Qwen.
Trusted publishers of quantized models include
bartowski, lmstudio-community, mlx-community, and unsloth.

## My Recommendation

For a MacBook Pro with an M5 Pro processor and 48 GB of unified memory,
and using oMLX, the following strategy is recommended:

| Use case                           | Preferred quantization |
|------------------------------------|------------------------|
| Everyday questions                 | 4-bit                  |
| Summarizing documents              | 4-bit                  |
| Creative writing                   | 4-bit or 6-bit         |
| Software development               | 6-bit or 8-bit         |
| Complex reasoning                  | 6-bit or 8-bit         |
| Mathematical problems              | 8-bit                  |
| Running the largest possible model | 4-bit                  |

When focusing on software development,
lean toward 6-bit as the default when available,
provided the model fits comfortably in memory.

However, for Inkling 2 Mini specifically,
the original model already uses mixed-precision weights.
An 8-bit conversion does not necessarily mean
all its weights have eight bits of meaningful precision.
The quantization method matters as much as the advertised bit count.

It is not recommended to download multiple quantizations of every model.
Start with 6-bit or 8-bit for models that fit comfortably in your Mac's memory,
and use 4-bit when doing so
enables you to run a substantially more capable model.
