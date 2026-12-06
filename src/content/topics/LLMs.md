---
navigation:
  key: LLMs and AI
layout: topic-layout.njk
---

## Overview

A large language model (LLM) is a neural network trained on large amounts of
text to learn patterns in language. Most LLMs used for chat are based on the
Transformer architecture and are trained to predict the next token in a
sequence. Training adjusts the model's numerical parameters, including its
weights. A model labeled `8B` has roughly eight billion parameters.
[Hugging Face LLM course](https://huggingface.co/learn/llm-course/chapter1/6)

When you enter a prompt, a tokenizer splits it into tokens, such as words,
parts of words, and punctuation. During inference, the model uses the prompt
and the tokens it has already generated to predict what could come next.
The inference engine selects a token and repeats the process to produce a
response. The context window limits how many tokens the model can consider at
once, including the prompt, conversation history supplied by the application,
and generated response.
[Text generation and context length](https://huggingface.co/learn/llm-course/chapter1/8)

LLMs can draft text, summarize documents, translate languages, and generate
code. They can also produce plausible but incorrect answers. When running a
model locally, you need memory for both its weights and the data the inference
engine keeps as it processes the context. Quantizing the weights can make a
larger model fit on the same computer.

## Formats

The same model can be distributed in several formats. Before downloading it,
check that your inference engine supports the model architecture, the way it
is packaged, and any quantization scheme it uses.

- **Safetensors (`.safetensors`)** stores arrays of model weights. Hugging Face
  Transformers models commonly include one or more weight files, a separate
  `config.json` that describes the architecture, and tokenizer files. When the
  weights are split into multiple files called shards, an index maps each
  weight tensor to its file. Keep these files together when downloading the
  model. [Safetensors documentation](https://huggingface.co/docs/safetensors/index)
  [Transformers model-loading documentation](https://huggingface.co/docs/transformers/en/models)
- **GGUF (`.gguf`)** packages model weights with metadata about the architecture
  and tokenizer, usually in one file. It is designed for local inference with
  engines such as `llama.cpp` and supports both floating-point weights and
  quantized variants such as `Q4_K_M`. Large releases can be split across files,
  and some multimodal models also need a separate vision projector file.
  [GGUF specification](https://github.com/ggml-org/ggml/blob/master/docs/gguf.md)
  [llama.cpp documentation](https://github.com/ggml-org/llama.cpp)
- **MLX model packages** are built for Apple's MLX framework on Apple Silicon.
  They typically use `.safetensors` for weights and include a configuration and
  tokenizer files. The configuration describes how to load any MLX-quantized
  weights. For oMLX's native engine, look for a release built for MLX, such as
  one from `mlx-community`. The `.safetensors` extension alone tells you how
  the tensors are stored, so check the model card for runtime compatibility.
  [MLX LM documentation](https://github.com/ml-explore/mlx-lm)
  [oMLX model documentation](https://github.com/jundot/omlx#models)
- **PyTorch checkpoints (`.bin`, `.pt`, or `.pth`)** typically contain a
  model's saved parameters. A training checkpoint can also include optimizer
  state so training can resume. Older Hugging Face repositories may use
  `pytorch_model.bin` for their weights.
  [PyTorch checkpoint documentation](https://docs.pytorch.org/tutorials/beginner/saving_loading_models.html)
- **ONNX (`.onnx`)** describes the model as a graph of operations for inference
  with engines such as ONNX Runtime. An export can include the weights in the
  graph file or store them in accompanying data files.
  [Hugging Face ONNX export documentation](https://huggingface.co/docs/optimum-onnx/onnx/usage_guides/export_a_model)

Labels such as `GPTQ` and `AWQ` identify quantization methods. Models using
these methods can also be distributed in `.safetensors` files and need an
inference engine that supports the advertised method.
[vLLM quantization documentation](https://docs.vllm.ai/en/latest/features/quantization/)

## Quantization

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

### 4-bit models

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

### 6-bit models

Pros

- Excellent balance between performance and accuracy.
- Often difficult to distinguish from 8-bit models in everyday use.
- Use approximately 25% less weight memory than 8-bit models.
- Generally preserve most of the original model’s capabilities.

Cons

- Require approximately 50% more weight memory than 4-bit models.
- Less commonly available in MLX format.
- Speed improvements over 8-bit depend on inference engine optimizations.

### 8-bit models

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

## My Recommendation

For a MacBook Pro with a M5 Pro processor and 48 GB of unified memory,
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
