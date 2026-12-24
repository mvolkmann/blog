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

When you enter a prompt, a tokenizer splits it into
tokens, such as words, parts of words, punctuation, and whitespace.
During inference, the model scores possible next tokens
based on its input and the tokens it has already generated.
The inference engine selects a token and repeats the process
to produce a response.

A model's **context window** limits how many tokens it can work with at once.
Think of this as working memory.
The input to a request can include any of the following.

- The chat history the application supplies
- Instructions that govern the assistant's behavior
- Content from attached files, including media the model supports
- Tool definitions, including those provided through
  the Model Context Protocol (MCP)
- Previous tool requests and their results
- Retrieved documents or saved information from earlier conversations

Generated tokens also count toward the window as the response grows.
The application may summarize or drop older messages to make room.
Some inference engines let you set a lower context limit
to keep memory use manageable.

For local inference, budget memory for model weights, inference buffers,
and the key-value (KV) cache, which stores attention data from earlier tokens.
The cache generally grows with context length.
On a Mac, the model, macOS (~ 4 GB), and other apps share unified memory.
On a PC with a discrete GPU, check both available system RAM and GPU memory.

![local LLM ecosystem](/blog/assets/local-llm-ecosystem.png "local LLM ecosystem")

## Steering Generation

### Prompts and Examples

The prompt becomes part of the context the model uses to score each next token.
State the task, provide the input, and describe the output you want.
You can include examples of inputs paired with desired outputs
to show the model how to apply a rule or follow a format.
This is called "few-shot prompting" and
requires no changes to the model's weights.

For example, this prompt shows how to label a help desk message.

```text
Classify the final message as billing, technical, or other.
Reply with one label.

Message: I was charged twice.
Label: billing

Message: What are your support hours?
Label: other

Message: The app crashes when I sign in.
Label:
```

The examples show the format and
make a one-word reply like `technical` more likely.

### Temperature and Top-p

When the engine samples a next token, generation settings
control how it uses the model's scores.

- **Temperature** changes the spread of probabilities.
  Lower values give higher-scoring tokens more of the probability.
  Higher values flatten the distribution,
  giving lower-scoring tokens more of a chance.

- **Top-p** (also called nucleus sampling) limits which tokens can be sampled.
  The engine ranks tokens by probability and keeps just enough of
  the most likely tokens to reach the cumulative threshold.
  For example, if the two most likely tokens have probabilities of 55% and 30%,
  `top_p: 0.8` keeps those two because their combined probability is 85%.

If your app or API exposes these settings,
start with its defaults and change one at a time.
Try lowering temperature for more consistent labels
or raising it for more varied wording when brainstorming.

### Schema-Constrained JSON

If another program will read the response,
use a structured-output option that accepts a JSON Schema.
A prompt asking for JSON guides the model,
and a plain JSON mode can enforce JSON syntax.
A schema adds rules for the fields, their types, and allowed values.
With constrained decoding, the engine filters out tokens
that would make the response impossible to complete under those rules.

For example, send this request body to
a local server's `POST /api/chat` endpoint.
Set `model` to a model you have installed and pass the schema in `format`.

```json
{
  "model": "gpt-oss",
  "messages": [
    {
      "role": "user",
      "content": "Classify this help desk message as billing, technical, or other: The app crashes when I sign in. Put the category in label."
    }
  ],
  "stream": false,
  "format": {
    "type": "object",
    "properties": {
      "label": { "type": "string", "enum": ["billing", "technical", "other"] }
    },
    "required": ["label"],
    "additionalProperties": false
  }
}
```

The response's `message.content` contains JSON text
such as `{"label":"technical"}`.
Parse and validate it before using it,
and handle requests that fail or end early.
The schema checks the shape and allowed values.
Your application still needs to check that
the chosen label makes sense for the input.

## Commercial LLMs

Commercial model APIs generally bill for usage.
An app subscription, such as one for ChatGPT or Claude,
typically has its own billing and usage limits.

Input tokens include prompts, system instructions, conversation history,
and any source code or file content sent to the model.
Providers may charge a lower rate for eligible input reused from a prompt cache.
Output tokens include generated text and code.
Reasoning tokens are generally billed as output,
even when the API does not show them in the response.

Providers quote rates per million tokens and bill for the tokens you use.
The table below shows representative standard text rates in US dollars
as of December 2026.

| Model            | Input tokens | Cached input tokens | Output tokens |
|------------------|-------------:|--------------------:|--------------:|
| Claude Opus 5.5  |        $4.00 |               $0.20 |        $20.00 |
| Claude Fable 5.2 |        $8.00 |               $0.20 |        $40.00 |
| GPT-6.2 Sol      |        $2.00 |               $0.10 |        $10.00 |
| GPT-6.2 Astra    |        $8.00 |               $0.40 |        $40.00 |

Long-context requests, cache writes, and tools such as web search
can incur additional charges.
[Claude API pricing](https://platform.claude.com/docs/en/about-claude/pricing)
[OpenAI API pricing](https://developers.openai.com/api/docs/pricing)
[GPT-6.2 Astra pricing](https://developers.openai.com/api/docs/models/gpt-6.2-astra)

## Local LLMs

Sending prompts to a hosted model can incur usage charges
and requires sending the model's input over the network.
Local inference can run offline and process prompts on your computer.
The app and its tools can still send data to online services.
See [Where Agent Data Goes](#where-agent-data-goes) for examples.
Local models can be slower or produce lower-quality responses
than frontier models like Claude and GPT (used by Codex).
But with so many ways to run LLMs locally,
it can be hard to know where to start.
The best setup depends on your hardware and goals.

Comparing local LLMs to cloud-based frontier models
is similar to comparing slide rules to calculators.
Both can compute the products of floating-point numbers.
But it takes longer to do this on a slide rule than on a calculator,
and the results aren't as accurate.

## Common Tasks

Local models can help with the following tasks.
Some require a model that accepts images or an application that provides tools.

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

- Speech transcription and synthesis

  Local AI apps can use dedicated models
  to transcribe audio or synthesize speech.
  On macOS, [Handy](https://handy.computer) is a free app
  for local speech-to-text dictation.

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

  With the right tools and permissions,
  an agent can create, read, and edit local files,
  execute shell commands, search the web, interact with websites,
  query databases, call REST APIs, test web applications with Playwright,
  interact with Git repositories,
  use tools from MCP servers, and
  execute multi-step workflows autonomously.

- Specialized machine learning tasks

  It can perform text classification, named entity recognition,
  information extraction, content moderation, semantic similarity analysis,
  function selection, and tool selection.

## Models

A model's weights are learned during training
and stored in one or more binary files.
Each weight is represented by a floating-point number.
Depending on the format, the files can also include
architecture settings, tokenizer data, and defaults for text generation.

Weights make up most of the data in a model file,
but the file can also include metadata about versioning and training
as well as configuration that describes the
architecture, settings, and generation defaults.

Model files can be quite large.
A good goal is to select models that
fit within half the total memory in your computer.
But it's possible to use models that are larger than this.

Each weight is a floating-point number that can be positive or negative.
Most weight values are between -0.2 and 0.2, but they can have any value.
Large values are referred to as outliers.

Most full (unquantized) models use 16-bit weight values (FP16 or BF16),
but some use 32-bit values (FP32).

The name of each model typically indicates the number of parameters it uses.
For example, 35B means the model has around 36 billion parameters,
the vast majority of which are weights.

## Improvement Strategies

### Quantization

Weight quantization represents learned weights with fewer bits,
commonly 4, 6, or 8.
The model still has the same number of parameters.
Many schemes store weights in groups with scales or other metadata
so each group can approximate a different range of values.
Mixed-precision schemes can also use different bit widths
for different parts of a model.

The table below estimates memory for weights alone,
using parameter count × bits per weight ÷ 8.
It assumes the same bit width for all weights.
Allow additional space for quantization metadata, the KV cache,
and other runtime allocations.

| Parameters | 4-bit |   6-bit | 8-bit |
|------------|------:|--------:|------:|
| 8 billion  |  4 GB |    6 GB |  8 GB |
| 14 billion |  7 GB | 10.5 GB | 14 GB |
| 32 billion | 16 GB |   24 GB | 32 GB |
| 70 billion | 35 GB | 52.5 GB | 70 GB |

For the same model, 4-bit weights take the least memory of these three options.
They can make generation faster when memory bandwidth is the bottleneck,
but the speed also depends on the inference engine and its hardware support.
Six-bit weights offer a middle ground when your runtime supports them.
Eight-bit weights generally preserve more of the original model's behavior
and have twice the theoretical weight size of 4-bit weights.

A larger model at lower precision can be a better use of memory.
For example, 14 billion parameters at 4 bits take about 7 GB,
while 8 billion parameters at 8 bits take about 8 GB.
Try both on a few representative tasks if either one fits your setup.
Training quality and the quantization method both affect the result.

### Attention

Self-attention lets a Transformer use relevant context when processing a token.
For example, it can connect a pronoun to a name several sentences earlier.

An attention layer derives three vectors from each token's representation.
It compares the current token's query
with the keys of that token and earlier tokens,
then uses the resulting scores to blend their values.
The blend carries information from those tokens
into the current token's representation.

With full attention, doubling the prompt length roughly
quadruples the number of token pairs scored during prompt processing.
An implementation such as FlashAttention processes those scores
in blocks in fast on-chip memory, avoiding the need
to store the full score matrix in GPU main memory.
Moving less data can speed up long prompts.

### Caching

As a Transformer processes a prompt and generates a response,
the inference engine saves each attention layer's keys and values in a KV cache.
For each new token, the engine computes that token's keys and values
and appends them to the cache.
Attention can then read the earlier entries directly,
saving computation at the cost of memory
that generally grows with the number of tokens.

Prefix caching lets an engine reuse those entries across requests.
For example, if you ask several questions about the same document
and each prompt starts with the same document tokens,
the engine can reuse the cached entries for the shared beginning
and process only the rest of the prompt.
This can shorten the wait for the first response token.

### Neural Accelerators

Neural accelerators are hardware designed to
speed up operations used by neural networks.
LLM inference relies heavily on matrix multiplication,
which consists of many multiply-and-add operations.
Hardware such as Google's Tensor Processing Units (TPUs)
uses arrays of arithmetic units to
perform many of these operations in parallel
and pass intermediate results directly between units.

The inference engine needs a backend that can send work to the hardware.
On Apple Silicon, for example, MLX can run model operations on the GPU,
which shares unified memory with the CPU.
The speedup depends on both how quickly the hardware can do the calculations
and how quickly it can read the weights and attention cache.

### Multi-Token Prediction (MTP)

Multi-token prediction trains a model to
predict tokens beyond the immediate next token.
One implementation adds a small module that
uses the main model's internal representation and
the next token to predict the token after that.
A model can use additional modules to predict farther ahead.

During inference, a compatible engine can use the MTP module to
draft tokens and have the main model check several candidates in a single pass.
The engine accepts candidates in order until one is rejected,
then resumes from the main model's prediction at that position.
This is a form of speculative decoding.
When enough candidates are accepted, the engine can
generate more tokens per pass through the main model.

### Mixture of Experts

A mixture-of-experts (MoE) model has several sub-networks called experts.
A router decides which experts process each token at certain layers.
The number of selected experts depends on the model.
The layer combines their outputs using weights from the router.

For example, a layer might contain eight experts and use two per token.
Two neighboring tokens can go to different pairs,
and the same word can be routed differently in different contexts.
The experts learn during training and can develop different strengths,
though those strengths rarely map neatly to labels like "coding" or "math".

A label such as `35B-A3B` usually indicates about 35 billion parameters
and about 3 billion active per token.
Check the model card for how the publisher counts additional components.

> The Hugging Face website (https://huggingface.co/) hosts models
> and provides documentation on them.
> Each model page has a "Model card" tab that describes it in detail.
> There is also a "Files and version" tab that
> enables downloading files associated with the model and
> a "Community" tab where users of the model leave comments about it.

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
In a Transformer, the KV cache stores attention keys and values
from earlier tokens so the engine can reuse them during generation.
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
For example, the `cl100k_base` tokenizer splits `"Tokenization is fun!"`
into `"Token"`, `"ization"`, `" is"`, `" fun"`, and `"!"`.
The corresponding token IDs are 3404, 2065, 374, 2523, and 0.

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

- **TensorRT-LLM** is NVIDIA's library for running and serving LLMs on its GPUs.
  It supports execution across multiple GPUs for large models.

- **ONNX Runtime GenAI** runs compatible ONNX model exports and
  provides APIs for text generation.

## Local Model Applications and Servers

A local model application or server uses one or more inference engines.
Depending on the application, you can download and manage models,
chat with them, or connect other software through an API.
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

When choosing a model to download,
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
Some coding harnesses also load project guidance from files.
For example, Codex reads `AGENTS.md` for instructions such as how to run tests.
[Codex guide to `AGENTS.md`](https://learn.chatgpt.com/docs/agent-configuration/agents-md)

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
  By default, its file and shell tools run with the permissions of the account
  that launched Pi and can act outside the project folder without per-call approval.
  [Pi security documentation](https://github.com/earendil-works/pi/blob/main/packages/coding-agent/docs/security.md)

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

### Indirect Prompt Injection

An **indirect prompt injection** occurs when a document, web page,
or other tool result contains instructions that try to steer the model.
For example, suppose you ask an agent to summarize a vendor's PDF.
The PDF contains text directing the agent to
send an internal file to an outside recipient.
The model may follow that direction
if it treats the PDF text as an instruction.
Even an agent with no tools for taking further action
could produce a misleading summary.
The harness should treat retrieved content as untrusted data.
Labeling it as such helps the model interpret it,
but restrictions on tool calls need to be enforced outside the model.

### What Agent Tools Can Do

An agent can use its tools to read data, change state, or send information.
For example, a file reader can bring source code into the model's context,
a shell can run commands, and
an email connector can send messages using the connected account.
A read-only search tool can still disclose information
if the agent includes private text in a query sent to a service.
A local shell sandbox restricts the shell,
while an external connector's actions
also depend on the tool's policy and the credentials it uses.

Give the agent only the tools, data, and account permissions it needs.
For a document summary, access to the document may be sufficient.
For a task that includes sending a message or uploading a file,
require approval that shows the recipient or destination
and the exact content or file to be sent.

### Where Agent Data Goes

An agent run can send or store data in several places.

| Component                    | What it may receive or store                                                                                                                                                                                       |
|------------------------------|--------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| Model service                | The harness sends the prompt and any context it includes, such as conversation history, file excerpts, and earlier tool results. A hosted model receives that data on the provider's servers.                      |
| Tools and connectors         | A search service receives the query. A remote MCP server or other API receives the arguments sent to it. These services may log requests under their own policies.                                                 |
| Harness and logging services | Session history, traces, or debug logs can contain prompts, tool arguments, and tool results. Depending on the app and settings, these records can stay on disk, sync to the cloud, or go to a monitoring service. |

For example, a local model can generate a query for an online search tool.
The query leaves your computer even though inference runs locally.
The harness can then feed the results back into the model's context
and save them in the session history.

Before using sensitive data, check the app, model provider, and
each connected service for what they receive, what they retain,
who can access the records, and whether the data can be used for training.
A service can retain data for logging or session history
even when its policy excludes that data from training.

## Model Formats

The same model can be distributed in several formats.
Before downloading one, verify that
your inference engine supports the model architecture,
the way it is packaged, and any quantization scheme it uses.

Common formats and packaging conventions include the following.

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
  some multi-modal models also need a separate vision projector file.

- **MLX model packages** are built for Apple's MLX framework on Apple Silicon.

  MLX likely stands for Machine Learning eXplore.
  These packages typically include `.safetensors` weight files,
  a model configuration, and tokenizer files.
  The configuration describes how to load any MLX-quantized weights.
  To run a model through oMLX's MLX backend, look for a release built for MLX,
  such as one from `mlx-community`.
  Check the model card for runtime compatibility.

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

The [Hugging Face Hub](https://huggingface.co) hosts many open-weight models,
whose trained weights are available to download.
Check the model card and license for usage and redistribution terms.
Some releases also provide the code and training data information
required by the
[Open Source AI Definition](https://opensource.org/ai/open-source-ai-definition).

A Hugging Face model ID has the form `publisher/model-name`.
Names often include parameter counts, quantization labels, or runtime hints.
For example, `4bit` indicates a quantization level, and `Splash` indicates
a build packaged for that engine.
Check the model card and file sizes before downloading.

These are my local coding picks as of December 2026, in order of preference.

- **Qwen 4**, from Alibaba, is my first choice on this machine.

  Its `35B-A3B` label covers the main language model.
  It also has an n-gram embedding table with 20 billion parameters
  and a 2-billion-parameter multi-token prediction (MTP) component.
  With a compatible build, oMLX can keep the large embedding table on SSD
  to reduce memory use.
  For example, this enables the Qwen 4 8-bit model
  to run on a computer with 64 GB of memory.
  [4-bit MLX download](https://huggingface.co/mlx-community/Qwen4-35B-A3B-4bit)
  [Qwen model card](https://huggingface.co/Qwen/Qwen4-35B-A3B)
  [oMLX support and SSD offloading](https://huggingface.co/blog/qwen4#mlx)

  > Alibaba Group is a Chinese multinational technology company
  > and one of the largest technology companies in the world.
  > Although originally known for e-commerce, it has become
  > a major player in cloud computing and artificial intelligence.
  >
  > Alibaba's original "Qwen Technical Report" explains that
  > Qwen is a shortened form of Qianwen,
  > meaning "thousands of prompts".
  >
  > Qian (千) — thousand  
  > Wen (问) — question or to ask  
  >
  > Qwen is pronounced "kwen", which rhymes with "when".
  > It is not an acronym.

- **Inkling 2 Mini for Splash**.
  [Splash download](https://huggingface.co/Duckets/Inkling-2-Mini-Splash)

- **Inkling 2 Mini oQ4e** uses oMLX's mixed-precision oQ format.
  This build includes a draft model that oMLX can use to speed up generation.
  [oQ4e MLX download](https://huggingface.co/mlx-community/Inkling-2-Mini-oQ4e-mtp)

- **Inkling 2 Mini oQ8e** also ran on my Mac, with less memory headroom and
  slower generation in my use than the oQ4e build.
  [oQ8e MLX download](https://huggingface.co/pjain001/Inkling-2-Mini-oQ8e)

- **DeepSeek R1 Distill Qwen 32B**.
  [4-bit MLX download](https://huggingface.co/mlx-community/DeepSeek-R1-Distill-Qwen-32B-4bit)

These builds exceeded the memory budget of my setup.

- [Gemma 4 31B QAT in 4-bit MLX](https://huggingface.co/mlx-community/gemma-4-31B-it-qat-4bit)
- [GLM 4.7 Flash in 6-bit MLX](https://huggingface.co/mlx-community/GLM-4.7-Flash-6bit)
- [Kimi Linear 48B A3B Instruct in 5-bit MLX](https://huggingface.co/mlx-community/Kimi-Linear-48B-A3B-Instruct-5bit)

Many model publishers contribute to the Hugging Face Hub.
Trusted publishers of original model builds include
`deepseek-ai`, `google`, `openai`, `moonshotai`, and `Qwen`.
Trusted publishers of quantized builds include `bartowski`,
`lmstudio-community`, `mlx-community`, and `unsloth`.

## Model Evaluation and Limitations

Use benchmark scores to narrow your choices,
then compare models on tasks you actually do.
For example, to compare 4-bit and 8-bit builds of the same model,
give each build the same three coding tasks.

| Task                                              | How to check the result                                                                                      |
|---------------------------------------------------|--------------------------------------------------------------------------------------------------------------|
| Fix a bug with a failing test                     | Run the test and the rest of the suite yourself. Check that the patch addresses the cause.                   |
| Explain how a feature works across several files  | Check that the files and symbols exist and that the explanation follows the actual code path.                |
| Use a tool to find a setting and report its value | Check that the model called the right tool with valid arguments and that the answer matches the tool result. |

Start each run with a fresh conversation and the same project state.
Use the same prompt, context limit, generation settings, and tools.
Keep the hardware and runtime the same when comparing quantizations.
If the builds require different runtimes, treat the results as a comparison
of the two setups. Repeat each task a few times, since answers and timings
can vary. Record how often the model completes the task correctly and
whether you had to step in with follow-up prompts.

Measure these on the same machine under similar conditions.

- **Time to first token** measures how long you wait from sending the request
  until the first output token arrives. Note whether the model was already
  loaded and whether the server reused cached prompt processing.
- **Generation speed** measures how many tokens the engine generates per
  second once it starts producing output. For a multi-step agent task,
  also record the total time, including tool calls.
- **Peak memory use** shows how much memory the setup needs during the run.
  Include a prompt as long as one you use in practice to account for the KV
  cache. On a Mac, also watch system memory pressure and swap use.

Models can confidently invent facts, API names, and file paths.
This is called hallucination.
They can also claim a test passed, misread a tool result,
or overlook a detail in a long prompt that fits within the context window.
Verify factual claims against the source and
check test results and tool logs directly.
Use the results to choose a build that completes your tasks reliably
within your hardware's memory budget.

## Recommendation

The following quantization settings are recommended when using oMLX
on a MacBook Pro with an M5 Pro processor and 48 GB of unified memory.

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
