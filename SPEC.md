# Weft core specification

Status: **draft 0**. Nothing here is implemented yet. This file is the contract the implementation is
written against; where the code and this file differ, one of them is a bug and is fixed in the same commit.
The concrete (textual) syntax is provisional; the abstract syntax (§2), the semantics (§3–§5) and the
ABI (§6) are the contract.

Vocabulary is the okay-effects family's ([CONCEPT.md](../okay-effects/CONCEPT.md)): an **operation** is
data, a **handler** answers the operations of one effect, a **program** asks operations and does nothing
else to the world, its type lists what it may ask: its **row**. `k` is the continuation; multi-shot is
never replay.

## 1. What the core is, and is not

The core defines:

1. **Types**: scalars, dtypes, shapes, tensors (§2).
2. **Effects, operations, handlers, programs, rows** (§3).
3. **Lazy tensors**: how programs describe computation without doing it (§4).
4. **`extern`** and the C ABI: the only way to reach code outside Weft (§5, §6).
5. **Declarations and packages** (§7), **bundles and versions** (§8), **conformance** (§9).

The core contains **no tensor operation, no dtype other than the scalar ones, no backend, no model**. Those
are libraries written in Weft (`weft-std` and the packages above it). A change to the core is a change to
this file; a change to a library is not.

## 2. Abstract syntax

A Weft program is data. Every front (the textual syntax, the Scala 3 embedding, an agent writing a patch)
produces the same abstract syntax, and everything below works on it. It is serialized in one canonical
form (§8) used for hashing, storage and the wire.

```
Module   = name, version, imports, Decl*
Decl     = EffectDecl | HandlerDecl | ExternDecl | DTypeDecl | FnDecl | ModelDecl

Type     = Scalar | Tensor(DType, Shape) | Fn(Type*, Row, Type) | Data(name, Type*)
Scalar   = i8 i16 i32 i64 u8 u16 u32 u64 f16 bf16 f32 f64 bool index
Shape    = Dim*                       -- Dim = literal | variable | Dim + Dim | Dim * Dim | Dim / literal
Row      = set of effect names        -- of a program
Stack    = ordered list of handlers   -- of a run

Term     = literal | var | Fn | Apply | Let | If | Match | Ask(op) | Handle(handler, Term)
```

- **Shapes are symbolic.** A dimension is a number, a name, or a small arithmetic expression over them
  (`B`, `S + 1`, `H * D`, `N / 2`). Shape rules are checked at build time by solving these equalities;
  a program whose shapes cannot be proved equal is rejected before anything runs. Named dimensions are
  bound at run time from the weights and the input.
- **A dtype is a declaration** (§7), not a core type, except the scalar ones above. The core only knows
  that a dtype has a name, a size in bits per element (or per block) and a storage layout.
- **Layout** is part of a tensor type (`row-major`, `strided`, or a library-declared layout such as a
  quantization block layout). Strides are explicit in the ABI.

## 3. Effects, handlers, programs

### 3.1 Effects

An **effect** is a closed family of operations. An **operation** is a value; its type names the type of
its answer.

```
effect Tensor
  matmul[T](a: Tensor[T, M x K], b: Tensor[T, K x N]): Tensor[T, M x N]
```

Invariants (the family's, CONCEPT §2): an operation is data with its answer's type in its type; an effect
is closed and a handler exhaustive; the row of a program is a type; real resources (files, clock, random,
network, devices) exist only behind effects whose handlers the host installs.

### 3.2 Handlers

A handler answers the operations of one effect, in one of two shapes:

- **in place**: the answer is computed at once, `k` is not taken. Kernels and almost every handler in
  `weft-std` are in place;
- **general**: the clause receives `k` as a value and resumes it once, many times, or never.

**Multi-shot is never replay.** A `k` resumed many times is copied (frames, levels), never the program
run again from its start. This is what makes beam search, speculative decoding and tree search honest:
`Choose` over `generate`, with the KV cache copy-on-write behind the `Device` handler, so a fork shares
the prefix instead of recomputing it. An implementation that cannot copy `k` is one-shot and says so in
a type, not by failing late.

### 3.3 Programs and rows

A program says the effects it asks as a set (any order); a stack of handlers is an ordered list, written
once where the program is run. The nearest handler of an effect answers it. Order of handlers is meaning
and is in the stack's type. Only a program whose row is empty runs.

```
run( modelHandler | trace | fuse | matmulMetal | deviceMetal  <|  program )
```

### 3.4 Interception

`observe` (see, do not change), `intercept` (check or change) and `around` stand between a program and an
effect's handler. They are how tracing, auditing, caching, recording and sandbox limits are built; none
needs a change to the program or to the handler under it. An effect declared **Sensitive** (`Native`,
`Promote`, anything that changes what runs or reaches the outside) is answered only under `audit`.

## 4. Lazy tensors

A handler is called once per operation. To keep that cheap and still allow fusion and batching, the
answer of a `Tensor` operation is **not the data but a node**:

- `Tensor.matmul(a, b)` answers a **tensor value** that is a node of the graph being built (a reference
  to the operation and its inputs), already typed with its dtype and shape;
- nothing is computed until a **forcing** operation asks for the data: `Tensor.read(t)`, `Tensor.sync()`,
  or an operation the program needs the value of (a branch on a number, the sampled token);
- a handler for `Tensor` may **answer lazily** (build the node and return) or **answer eagerly** (run the
  kernel and return a node that already holds its buffer); both are the same effect;
- a **graph handler** (fusion, scheduling, batching) is an ordinary handler that collects nodes until a
  forcing operation, rewrites the graph (fuses, reorders, batches), and forwards the result to the
  handler below.

Consequences: the program is written as if each operation were immediate; the per-element work is in
`extern` kernels; a node is data, so a graph can be traced, hashed, compared with the reference, stored
and replayed on another backend.

## 5. `extern`

```
extern metal_matmul_f16 : (a: Tensor[f16, M x K], b: Tensor[f16, K x N],
                           out: Tensor[f16, M x N]) -> Status
  library "weft_metal"
  symbol  "weft_matmul_f16"
```

An `extern` declaration gives a native function a Weft type and names where it lives. Rules:

1. **Typed boundary.** The caller is checked against the declared signature; the native side receives
   tensors as descriptors (§6) and must not read outside them.
2. **The only native door.** There is no other way to call native code. A kernel handler calls an
   `extern` directly or through the `Device` effect.
3. **Declared effects.** An `extern` is called only from a handler, never from a program. Programs ask
   operations; handlers do the calling. (CONCEPT §2.8: real resources only in handlers.)
4. **Trust.** Declaring an `extern` and naming its library is **native code execution**. It is allowed
   only in a package the *runner* installed and pinned by hash. A model script (local or remote) and an
   agent's draft cannot declare an `extern`; they can only ask operations.
5. **Status.** A kernel returns a `Status` (ok, out of memory, unsupported shape, device error); a
   handler turns it into a `Throws` or a fallback to the next handler of the stack.

## 6. The C ABI

Plain C, stable, versioned, no C++ and no callbacks into the host language beyond what is listed.

```c
#define WEFT_ABI_VERSION 1

typedef struct weft_tensor {
  void*          data;      /* device or host pointer, as the backend defines            */
  uint32_t       dtype;     /* a dtype id: scalar ids below, library ids from 1024       */
  uint32_t       rank;
  const int64_t* shape;     /* rank entries, in elements                                  */
  const int64_t* strides;   /* rank entries, in elements; for packed dtypes, in blocks    */
  uint64_t       layout;    /* 0 = strided; library layouts declare their own ids         */
} weft_tensor;

typedef struct weft_attr { const char* name; int64_t i; double f; const char* s; } weft_attr;

typedef int32_t weft_status;   /* 0 = ok; see the status table */

typedef weft_status (*weft_kernel)(
    void* ctx,
    const weft_tensor* in,  uint32_t n_in,
    weft_tensor*       out, uint32_t n_out,
    const weft_attr*   attrs, uint32_t n_attrs);

uint32_t weft_abi_version(void);     /* a library exports this; the runner checks it       */
```

- **Scalar dtype ids** are fixed in this file (`i8`=1 ... `bool`=16); ids from 1024 are assigned by
  `DTypeDecl`s and written into the library's manifest, so a native library and a Weft declaration agree
  by name and are checked at load time.
- A kernel never allocates behind the runtime's back: outputs are given. Scratch memory is asked from
  `ctx`.
- A library is loaded by the runner, its `weft_abi_version` checked, its symbols resolved against the
  `extern` declarations that name it. A library with an unresolved or mismatched symbol is rejected, not
  partly used.
- A native library has a **manifest** (name, version, hash, the `extern`s it provides, the dtypes it
  declares). The manifest is data in the same canonical form.

## 7. Declarations and packages

A **package** is a set of modules with a manifest (name, version, dependencies by hash, what it declares).
Declarations:

| Declaration | Meaning |
|---|---|
| `effect` | a closed family of operations |
| `handler` | a handler for the operations of one effect; may carry a **guard** (backend, dtype, shape predicate) |
| `extern` | a native function (trusted packages only) |
| `dtype` | a name, bits per element or block, storage layout, conversion handlers |
| `fn` | a function over Weft terms |
| `model` | a program over effects, with weights referenced by hash |

**Selecting handlers.** A set of handlers for one operation is tried in priority order: the first whose
guard holds answers; if a kernel returns `unsupported`, the next one is tried; the last is the reference
handler, which has no guard. A backend is a package of such handlers.

**Closed-world check.** The runner can ask: for this model and this stack, is every operation answered by
some handler? A model whose stack does not cover its operations is rejected at load, not at the first
token.

## 8. Bundles, canonical form, versions

- **Canonical form**: one deterministic serialization of abstract syntax (field order fixed, no
  insignificant whitespace, numbers in one representation, names resolved). Equal programs have equal
  bytes.
- A **bundle** is a model: its canonical modules plus references to weights, tokenizer and package
  versions, all by hash. The bundle's hash is its identity; a bundle never changes.
- A **version** is a bundle's hash; an **alias** is a mutable name that points to a version. The log of
  alias changes is append-only. `promote` and `rollback` (the agent layer, README) are alias changes and
  nothing else.

## 9. Conformance

- **Reference first.** Every operation of `weft-std` has a reference handler in pure Weft. It defines
  the meaning.
- **Kernel check.** A kernel handler is checked against the reference on generated inputs, per dtype,
  with a tolerance declared by the dtype (exact for integers and layout moves; a bound in ULPs or a
  relative error for floats and quantized types).
- **Laws.** Declared properties of an operation (linearity, identities, shape laws) are checked on every
  backend.
- **TCK.** A conformance kit with a digest, as in okay-effects: an implementation of the core runs the
  kit and must produce the same digest. A second implementation (for example a Rust runtime) is a
  conformant Weft if and only if its digest matches.

## 10. Open questions

1. **Surface syntax.** A standalone textual language, or the Scala 3 embedding as the only front for now
   (with the abstract syntax as the exchange format)? The spec works for both; the order of work is the
   question. Default: the abstract syntax and a Scala 3 embedding first, the textual syntax after the
   core is tested.
2. **Shape solver.** How much arithmetic is decided exactly, and what is deferred to a run-time check
   (`S + 1` against `S`, divisibility). Default: linear arithmetic with literals decided exactly,
   everything else a run-time check.
3. **Mutation.** In-place update of a buffer (the KV cache) behind a pure `Tensor` effect: a `Cache`
   effect with linear access, or a `Device` operation that is visibly stateful. Default: `Device`
   operations are stateful and `Tensor` operations are pure; the KV cache is a `Device` object.
4. **Streams and async.** Token streaming and overlapped device work as an effect (`Emit`, `Async` of
   the family) versus built into `Device`. Default: effects of the family, no new machinery.
5. **Where `k` lives for device work.** Copying `k` is cheap; copying device buffers is not. The rule
   for copy-on-write buffers under multi-shot needs its own section once `Device` is specified.
