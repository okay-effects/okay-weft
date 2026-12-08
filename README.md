# okay-weft

**Weft** is a small language for running language models. A model is a script; the runtime is a
virtual machine of low-level tensor operations; the standard library describes known architectures.

In weaving, the *warp* is the fixed thread (the weights) and the *weft* is the thread that passes
through it (the activations).

## Layers

1. **VM and kernels** (Rust or C): tensor ops, quantization, KV cache, batching.
2. **Core IR**: a small typed language of tensor programs (~30 ops). The graph is data: it can be
   serialized, optimized, run on any backend, and stored in a repository.
3. **DSL** (Scala 3): blocks, repeated layers, parametrized architectures; compiles to Core IR.
4. **Standard library**: Llama, Qwen, Mistral, Gemma, DeepSeek-MoE, Mamba, each in tens of lines.
5. **Remote scripts**: a script, weights (safetensors/GGUF) and tokenizer fetched by hash.

Following the okay-effects rule: the data model is effects, implementations are handlers
(mlx-scala, CPU, WebGPU), run in one line. Remote scripts get no file or network access except as
explicit effects.

## Status

Idea stage. First milestone: `SPEC.md` with the Core IR, then Qwen3-0.6B expressed in it and checked
numerically against mlx-scala on one prompt.
