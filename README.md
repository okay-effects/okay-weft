# okay-weft

**Weft** is a small language for running language models. A model is a script; the runtime, the
kernels and the standard library are all written in the language itself, down to a thin line of
external native functions.

In weaving, the *warp* is the fixed thread (the weights) and the *weft* is the thread that passes
through it (the activations).

## The core: three things

1. **Effects**: declared operations with typed signatures (`Tensor`, `Device`, `Load`, ...).
2. **Handlers**: programs in Weft that give an effect its meaning.
3. **`extern`**: a typed declaration of a native function (C ABI). The only place where code outside
   Weft is reached.

Plus types (scalars, tensors with dtype, symbolic shape and layout) and graphs as data. The core has
no `matmul`, no `attention`, no VM. Everything else is an effect or a handler in a library.

## Everything is an effect, and every effect has a handler

A model script uses a high-level effect. A handler gives it meaning by using lower effects, until a
handler calls an `extern`:

```
effect Tensor:                                   -- what a model asks for
  matmul[T](a: Tensor[T, M, K], b: Tensor[T, K, N]): Tensor[T, M, N]
  softmax[T](x: Tensor[T, ..S], axis: Int): Tensor[T, ..S]

effect Device:                                   -- the "virtual machine"
  alloc(dtype, shape): Buf
  launch(kernel: Kernel, args: List[Buf]): Unit
  copy(src: Buf, dst: Buf): Unit
  sync(): Unit

handler matmulRef: Tensor.matmul = sum(k)(a(m, k) * b(k, n))        -- reference, pure Weft
handler matmulMetal: Tensor.matmul[f16] =                           -- kernel, via Device
  launch(metal_matmul_f16, a, b, out = alloc(f16, (M, N)))
handler deviceMetal: Device = ...extern metal_launch(...)           -- the only native call
```

- The **VM** is the `Device` effect and its handler. A new backend is a new `Device` handler.
- A **kernel** is a handler for a `Tensor` operation that uses `Device`, or an `extern` directly.
- The **reference** is a handler written in pure Weft. It is the oracle: every kernel handler is
  tested against it, and it is the fallback when no kernel is installed.
- **Fusion** and other optimizations are handlers over a graph of `Tensor` operations: they collect
  the operations, rewrite the graph, then forward it to the next handler.
- **Selection** of a handler by backend, dtype or shape is handler composition with a guard; the
  first handler whose guard holds wins.

Handlers stack: `model | trace | fuse | matmulMetal | deviceMetal`. Tracing, auditing, caching and
recording are handlers too, with no change to the model or the kernels.

## What is a library, not the core

| Direction | How it is added |
|---|---|
| New operation | an effect operation + a reference handler |
| New fast kernel | a handler, in a separate package |
| New backend | a `Device` handler (and kernels over it) |
| New dtype or quantization | a type declaration + conversion handlers |
| New optimization | a handler over graphs |
| New model | a script over `Tensor` and friends, in the library or a remote repository |
| Weights format, tokenizer, sampler | effects with handlers |

## Staging: handlers run on graphs, not on elements

A handler for `matmul` is called once per operation, not once per number. A model script builds a
graph of effect calls; handlers rewrite and run that graph. The per-element work is inside the
`extern` kernels. This is what keeps the language high-level without paying interpretation cost per
scalar.

## Layers

1. **Core**: effects, handlers, `extern` with a C ABI over tensor descriptors (pointer, dtype,
   shape, strides), types, graphs.
2. **`weft-std`**: the `Tensor`, `Device`, `Load` effects and reference handlers; ~30 operations.
3. **Backend packages**: `Device` handlers and kernel handlers over native libraries.
4. **DSL** (Scala 3): blocks, repeated layers, parametrized architectures, compiled to graphs.
5. **Model library**: Llama, Qwen, Mistral, Gemma, DeepSeek-MoE, Mamba, each in tens of lines.
6. **Remote scripts**: a script plus weights (safetensors/GGUF) fetched by hash.

## Trust

A native library behind an `extern` is native code. A remote script may only *use* effects; it
cannot declare an `extern` or bring a binary. Backend packages are installed by the user and pinned
by hash. The handler stack is chosen by the one who runs the script, never by the script. Scripts get
no file or network access except through effects the runner provides.

## Status

Idea stage. First milestone: `SPEC.md` for the core (effects, handlers, `extern`, the C ABI) and
`weft-std`, then Qwen3-0.6B expressed in it and checked numerically against mlx-scala on one prompt
using reference handlers only, then one real kernel handler checked against the references.
