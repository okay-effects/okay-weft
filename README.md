# okay-weft

**Weft** is a small language for running language models. A model is a script; the standard library
describes known architectures; the low-level kernels are external libraries declared in the language
itself.

In weaving, the *warp* is the fixed thread (the weights) and the *weft* is the thread that passes
through it (the activations).

## The language core is tiny and closed

The core knows only:

- scalar and index types, tensor types (dtype, symbolic shape, layout), functions, modules, effects;
- graphs of operations (as data);
- one way to **declare an external operation** and one C ABI to call it.

The core contains no `matmul`, no `softmax`, no `attention`. Every operation, dtype, quantization
format, backend, optimization, model, loader, tokenizer and sampler is a library. Extending Weft in
any direction never changes the core.

## An operation is a declaration with four parts

```
op matmul[T: Float](a: Tensor[T, M, K], b: Tensor[T, K, N]): Tensor[T, M, N]
  shape   = (M, N)                       -- the shape rule, checked at build time
  reference(a, b) = sum(k)(a(m, k) * b(k, n))   -- the meaning, written in Weft; slow but exact
  laws    = [ linear in a, linear in b, matmul(I, b) == b ]
```

and zero or more **kernel bindings**, shipped separately:

```
kernel matmul[f16] on metal  = "libweft_metal"::matmul_f16     where K % 8 == 0   priority 10
kernel matmul[q4_0] on cpu   = "libweft_cpu"::matmul_q4_0
```

- the **signature and shape rule** type-check the model script before anything runs;
- the **reference** is the oracle: every kernel is tested against it automatically, and it is the
  fallback when no kernel matches (so a new backend can start with nothing and still run);
- the **bindings** pick an implementation by backend, dtype and shape predicate; a kernel is a plain
  function over tensor descriptors (pointer, dtype, shape, strides) with a C ABI, written in Rust, C,
  Metal, CUDA, WGSL, anything;
- the **laws** are properties checked on every backend.

Following the okay-effects rule: the operation is an effect (data), the kernel is a handler, the
program runs in one line. A backend is a set of kernel bindings.

## What is a library, not the core

| Direction | How it is added |
|---|---|
| New operation (attention variant, SSM scan, MoE route) | `op` declaration + reference in a library |
| New fast kernel | `kernel` binding in a separate package, no change to the op |
| New backend (Metal, CUDA, WebGPU, CPU SIMD) | a package of bindings |
| New dtype or quantization (q4_k, fp8, mxfp4) | `dtype` declaration: packing layout + conversion ops |
| New optimization (fusion) | `rewrite` rule as data: pattern to fused op, shipped with its kernel |
| New model | a script over ops, in the standard library or a remote repository |
| New weights format, tokenizer, sampler | library effects with handlers |

## Layers

1. **Core**: types, graphs, `op` / `kernel` / `rewrite` / `dtype` declarations, the C ABI.
2. **Core library** (`weft-std`): the ops of a transformer, written as declarations with references.
3. **Backend packages**: bindings to native kernels, each its own package.
4. **DSL** (Scala 3): blocks, repeated layers, parametrized architectures, compiled to a graph.
5. **Model library**: Llama, Qwen, Mistral, Gemma, DeepSeek-MoE, Mamba, each in tens of lines.
6. **Remote scripts**: a script plus weights (safetensors/GGUF) fetched by hash.

## Trust

A kernel library is native code. A remote script may only *name* ops and kernels; it cannot bring
binaries. Kernel packages are installed by the user, pinned by hash. Scripts get no file or network
access except as explicit effects.

## Status

Idea stage. First milestone: `SPEC.md` for the core (types, `op`, `kernel`, ABI) and `weft-std`
with ~30 ops, then Qwen3-0.6B expressed in it and checked numerically against mlx-scala on one
prompt, using references only, then one real kernel binding checked against the references.
