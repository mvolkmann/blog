---
navigation:
  key: LLMs and AI
layout: topic-layout.njk
---

## Overview

A Large Language Model (LLM) is ...
TODO: Complete this section.

## Formats

TODO: Describe each of the formats used for models that are currently popular.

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
