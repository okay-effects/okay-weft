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
6. **Resources**: tiers, weights, persistent caches, context policies, retrieval, budgets, placement (§10).
7. **The symbolic part** as effects beside the neural part: `Logic`, `Solve`, `Constrain` (§11).
8. **Policies**: okay-policy, reused, over operations, tools and the model's own thoughts (§12).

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

### Fronts

The abstract syntax is the language; a **front** is anything that produces it. Decision (2026-12-08):
the first and only front is the **Scala 3 embedding**; there is no separate textual syntax yet, but the
design is for one to come, so:

- a construct is added to the embedding only if it maps to a node of the abstract syntax; nothing of
  Scala (implicits, inheritance, macros, by-name tricks) is part of the meaning of a program;
- every node has a stable name and a fixed shape, so a **printer** (abstract syntax to text) and a
  **parser** (text to abstract syntax) can be written later with no change to the core and no change to
  any existing program, library or bundle;
- a bundle is stored in the canonical form (§8), never as Scala source, so moving to a textual front
  changes how programs are written, not what is stored, hashed or run;
- the printer is written together with the first parser, and the test is the round trip
  (print then parse gives the same canonical bytes).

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
  uint32_t       tier;      /* where data lives: ids from the backend manifest (§10.1)    */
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
- A kernel never allocates behind the runtime's back: outputs are given. Scratch memory is asked, per tier, from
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

## 10. Resources

Where weights and caches live, how much memory and time a run may use, and what moves between tiers are
**effects with handlers**, like everything else. A model script never names a device, a path or a size;
it asks for tensors, and the stack of the one who runs it decides placement.

### 10.1 Tiers and devices

A **tier** is a place data can live, declared by a backend package, not by the core: `device` (GPU or
accelerator memory), `unified` (shared CPU/GPU memory, as on Apple silicon), `host` (RAM), `disk`
(memory-mapped file), `remote` (another machine or a repository). A tier has a capacity, a bandwidth and
a latency; a **device** is a place computation runs and the tiers it reaches directly.

```
effect Resources
  tiers(): List[Tier]                          -- what exists here, with capacity and free space
  devices(): List[Device]
```

### 10.2 Effects

```
effect Store                                   -- WEIGHTS: immutable, content-addressed
  locate(w: WeightRef): Location               -- where a tensor of the bundle is now
  fetch(w: WeightRef, to: Tier): Tensor        -- bring it (from disk, remote), idempotent
  pin(w: WeightRef) / unpin(w: WeightRef)      -- keep it where it is / allow eviction
  evict(w: WeightRef, from: Tier): Unit

effect Cache                                   -- KV and other per-session state: mutable, forkable
  open(shape: Shape, dtype: DType): CacheId
  fork(c: CacheId): CacheId                    -- copy-on-write; this is what multi-shot `k` uses
  append / read / truncate(c: CacheId, ..)
  offload(c: CacheId, to: Tier) / restore(c: CacheId)
  release(c: CacheId): Unit

effect Budget                                  -- limits, and what a run is charged
  limit(kind: Memory(Tier) | Time | Tokens | Bandwidth): Amount
  charge(kind, amount): Unit                   -- over the limit: Throws(OverBudget), never a crash
  usage(): Usage
```

- **Weights** are named by hash (§8), so the same bytes are shared by every version that uses them and
  by every session. `Store` handlers implement sources: a local directory, a memory-mapped file, a remote
  repository, a peer. Loading is **per tensor, on first use**, so a model larger than memory streams
  layer by layer; prefetch is a handler that watches the graph (§4) and fetches ahead.
- **Caches** are paged and shared: a prefix common to several sessions or beams is one set of pages;
  `fork` copies pages only when one side writes. The cache's dtype can differ from the weights' (a
  quantized cache is a declaration, not a change to the model).
- **Budget** is checked, not trusted: see §10.4.

### 10.3 Policy is data

A runner states placement as a **policy**, a value in the canonical form (§8), not code:

```
policy laptop
  budget   memory(unified) = 24 GiB, memory(disk) = 200 GiB, time(token) = 200 ms
  weights  prefer unified; spill to disk (mmap); pin layers 0..3
  cache    paged(16 tokens); share prefixes; persist on disk, ttl 30 d, namespace per user
  context  pin system prompt; keep last 20 turns; summarize older; retrieve from index docs-v3
  models   keep at most 2 resident; evict least recently used
```

A **planner** is a handler that takes a policy and the actual `tiers()` of this machine and answers
`Store`, `Cache` and `Budget` operations accordingly. The same policy file on a bigger machine places
more on `device`; the model script does not change. Policies compose (a server default, a per-model
override, a per-draft sandbox limit), the nearest wins.

### 10.4 Estimate before running

Shapes are symbolic (§2), so a graph's memory is a function of its dimensions. Before a run, the
runtime computes the **peak** memory per tier for the given dimensions (batch, sequence length, weights
to be resident, cache growth) and compares it with the budget:

- a model that does not fit is **refused at load** with the number that failed, not killed halfway;
- a promote (README) checks that old and new versions can be resident together, or states that the
  swap needs the old one released first;
- a draft in the Workshop sandbox runs under its own, smaller budget; exceeding it throws `OverBudget`
  inside the draft and leaves the live model untouched.

Estimates are conservative bounds; actual usage is measured by an interceptor on `Budget` and the
difference is kept in the trace.

### 10.5 Caches are persistent by default

A cache outlives the process unless the policy says otherwise.

- **What is stored.** KV pages are content-addressed by *(bundle hash, cache dtype, position scheme,
  token-prefix hash)*, on the `disk` tier (§10.1) behind the same `Cache` effect. A restart finds its
  pages again; two sessions with one prefix share one set of pages; a new model version has a new bundle
  hash, so it never reads another version's pages, and `promote` invalidates nothing by hand.
- **The log is the truth, the cache is an optimization.** A session is data: its message log (and its
  retrievals, §10.7) is stored in the `Store`, versioned like any bundle part. A cache can always be
  rebuilt from the log and the bundle; losing or disabling it costs time, never state.
- **Persistence is a policy value**, not a different code path: `persist = on | off | ttl(30 d)`,
  per model, per namespace, per session. `off` keeps pages in memory tiers only (a sandbox draft, a
  private session). Forks made by multi-shot `k` (§3.2, §11.5) are ephemeral until a handler commits one.
- **Privacy.** Cached state is derived from user text. A policy sets a **namespace** (per user, per
  tenant); pages are shared only inside one, so sharing cannot leak timing or content across them; pages
  can be encrypted at rest with a key the runner provides (an effect, not a script's concern);
  `Cache.forget(session)` removes a session's pages and log; retention is `ttl`.

```
effect Cache   -- additions to §10.2
  persist(c: CacheId, p: Persistence): Unit    -- on / off / ttl
  forget(scope: Session | Namespace): Unit
  lookup(prefix: Tokens): Hit(CacheId, length) | Miss   -- the longest stored prefix
```

### 10.6 Context policies

What goes into the context window is a **policy**, written in Weft, not a fixed behaviour of the
server.

```
effect Context
  append(s: Session, m: Message): Unit
  build(s: Session, limit: Tokens): Prompt     -- what the model will actually see
  compact(s: Session): Unit                    -- apply the policy's reduction now
```

A **context handler** answers `build` and `compact`. Any policy fits: keep a sliding window, pin the
system prompt, drop old tool output, summarize old turns (the handler asks the `Model` effect to
summarize: a handler may use effects of the stack below it), rank by relevance, merge retrieved
chunks (§10.7), mark parts "never drop", keep several named contexts per session (a scratch one, a
plan). Policies are data or handlers in a package; they compose (nearest wins) and are versioned and
changed through the Workshop like model code.

**Policies know about the cache.** `build` returns the prompt together with the *edit* against the
previous prompt: where it diverges. The runtime truncates the cache there (`Cache.truncate`) and keeps
every page before the divergence, so a policy that leaves a stable prefix (system prompt, early turns)
keeps the cache hits, and a policy that rewrites the middle pays for it knowingly. The runtime reports
the saved and the recomputed tokens to `Budget`, so a policy can be judged by cost.

### 10.7 Retrieval (RAG)

```
effect Retrieve
  search(ix: Index, q: Query, k: Int): List[Chunk]      -- Chunk has text, source, score, provenance
  add(ix: Index, d: Document) / remove(ix: Index, id: DocId)
  embed(texts: List[Text]): Tensor[f32, N x D]          -- the neural part: a model, via Model
  rerank(q: Query, cs: List[Chunk]): List[Chunk]        -- optional second stage
```

- An **index** is data in the `Store`: content-addressed, versioned, with its embedding model and
  chunking recorded in it, so a stale index (built by another embedder) is refused, not misused.
- **Handlers**: a reference one in pure Weft (brute-force cosine, BM25); fast ones through `extern`
  (an approximate-nearest-neighbour library); remote ones (a vector database); **symbolic ones**
  (`Logic.query` over a fact base answers `search` too, §11), so structured and unstructured retrieval
  share one door. Hybrid retrieval, query rewriting, multi-hop, reranking, "ask the model whether this
  chunk answers the question" are handlers stacked over `search`; none needs the core to change.
- **Provenance.** Every chunk keeps its source and index version; the context policy (§10.6) decides
  how it enters the prompt, and the answer can cite it.
- **Chunks can have caches too.** A chunk's KV pages may be stored under its own hash and reused when
  the model and position scheme allow it; whether a given architecture allows this is a property of its
  declared position scheme, not an assumption of the core.
- **Index changes are changes of version.** Adding documents makes a new index version; the Workshop
  compares retrieval quality on a suite of known questions before an alias moves (§11.6 for rules,
  the same for indexes).
- **Trust and budget.** An index or a retrieval library is data or an `extern` under the usual rules
  (§5); `search` and `embed` are charged to `Budget`; remote retrieval is an effect the runner may
  forbid.

### 10.8 What the core fixes

Only this, in the ABI (§6) and the declarations (§7): a tensor descriptor carries its **tier id**; a
kernel receives an **allocator** in `ctx` for scratch memory in a named tier; a native library's
manifest lists the tiers and devices it provides. Everything above (placement, eviction, paging,
offload, quotas) is library code written against `Resources`, `Store`, `Cache` and `Budget`.

## 11. The symbolic part

A neuro-symbolic system is a neural part and a symbolic part that ask each other questions. In Weft both
are **effects with handlers**, under the same invariants (§3): an operation is data, a handler answers,
real resources only in handlers, the stack is chosen by the runner, a native engine enters only through
`extern`. The core gets **nothing new** for this: symbolic values are `Data` (§2), already part of the
abstract syntax, and everything below is library.

### 11.1 Effects

```
effect Logic                                   -- exact reasoning over facts and rules
  assert(f: Fact) / retract(f: Fact)
  query(q: Query): Answers                     -- Datalog-style: all answers, exactly
  prove(goal: Term): Proof | NoProof           -- with a checkable proof object

effect Solve                                   -- constraints: SAT, SMT, arithmetic, planning
  check(c: Constraints): Sat(model) | Unsat(core) | Unknown

effect Constrain                               -- symbolic limits inside generation
  start(c: Constraint): CState                 -- a grammar, a type, a schema, a rule set
  allowed(s: CState): TokenSet                 -- which next tokens keep it satisfiable
  advance(s: CState, t: Token): CState
```

Handlers follow §7: a **reference handler in pure Weft** (naive Datalog evaluation, DPLL, a regular or
context-free grammar walker) that defines the meaning; faster handlers in trusted packages over native
solvers via `extern` (a Datalog engine, a SAT/SMT library, a prover), with guards, priority, and
fallback to the next handler on `Unknown` or `unsupported`.

### 11.2 Neural to symbolic

- **Reading.** The model's job is to turn words into a structured choice (a finite option, a term, a
  filled schema), never to produce the answer a symbolic engine can compute. A reading is a value of a
  declared type; a parser into `Term` is the only way text becomes a fact.
- **Constrained generation.** The sampler's step asks `Constrain.allowed` and applies the answer as a
  mask to the logits (an ordinary `Tensor` operation). A grammar, a type checker or a rule set then
  holds the model at every token: its output is valid by construction, not by luck.
- **Calibrated doubt.** A reading carries the model's confidence; a policy (data) decides when it goes
  to the engine, when it goes back to the user, when a second reader is asked.

### 11.3 Symbolic to neural

- Answers, retrieved facts, proofs and verifier verdicts return as **tokens or tensors** through the
  same `Model` effect: a fact base is a source of context, a prover is a tool the model may call
  (the shell's commands and the agent's tools are effects too, README), a verifier's `Unsat(core)` is
  feedback to the next attempt.
- Every symbolic answer carries its **provenance**: which engine, which rules version (a hash, §8),
  and the proof or the model found. A said-back answer can always be checked.

### 11.4 One tensor world

Relations may be **tensors**: a binary relation is a boolean matrix, a join is a matrix product, a
projection a reduction. A library gives these as `Tensor` operations parameterized by a **semiring**
(boolean for exact logic, probability for soft logic, tropical for best derivations, provenance
semirings for explanations). So the symbolic part can run on the same backends, graph handlers and
kernels as the neural part, and a differentiable or probabilistic version of a rule is a different
handler of the same program, not a rewrite. Exact engines and soft engines answer the same `Logic`
operations; which one runs is the stack.

### 11.5 Search is `Choose`

Backtracking, beam search, tree search, speculative decoding and "try each reading" are one effect
(`Choose` of the family) and one mechanism: a `k` resumed many times, never replayed. What forks with it
is copy-on-write: the KV cache (`Cache.fork`, §10.2) and the fact base (a persistent, shareable set of
facts; `Logic.fork`). A branch that fails costs the pages it wrote, not a rerun.

### 11.6 Rules are versioned data

A rule set, a grammar, a constraint and a schema are modules in a bundle (§8): canonical, hashed,
shared. The Workshop (README) edits them like model code: `fork`, `edit`, `check`, `compare` against a
suite of queries with known answers, `propose`, `promote`, `rollback`. A change to the rules is a new
version and an alias change; running sessions keep theirs.

### 11.7 Resources, audit, trust

- **Budget** (§10.2) charges solver steps and time like any other work. A solver that does not finish
  answers `Unknown` or throws `OverBudget`; it never hangs the run.
- **Observe** gives a trace of a derivation: which rules fired, which facts they used; the trace is
  data and can be stored with the run.
- **Trust.** A native solver is an `extern` in a package the runner installed, pinned by hash (§5). A
  script or an agent's draft may bring **rules, grammars and constraints** (data), never a solver binary.

### 11.8 Guarantees by parts

A system built this way states what it guarantees by part: the **reading** is calibrated (the model's
confidence is measured, the policy of §11.2 acts on it); the **engine** is exact (answers come with
proofs or models); the **meaning said back** to the user is produced from the parsed term by a canonical
printer, not by the model. The conformance kit (§9) has a place for each: reading accuracy on a fixed
suite, engine answers against the reference handler, printer round trips.

### 11.9 Organs: one contract for model plus solver

Every form of "a model extended by a solver" in the family is one contract, specified in
[specs/organs.md](specs/organs.md) (design, not built). An organ has an exact, model-independent core, and its fast
handlers equal its reference by law. A small learned socket per host model brings the question into the core; it is
the only uncertain part and is calibrated. The model reaches an organ at the shallowest boundary that works: text,
choice, state read, state write, weights. The answer never goes through a write or through weights when an exact
engine exists. Organs compose through handlers. A write into the residual is scaled by the residual's norm.

## 12. Policies

Weft does **not** define a policy language. The family already has one: **okay-policy** (okay-proof's
policy language, used by okay-guard): typed declarations (`type`, `call`), the rules `allow`, `ask`,
`deny` with `when` and `because`, state with windows, facts from sources, `derive` over okay-datalog,
`default`, tests in `x.tests`; a decision by a rule is a theorem with a certificate (okay-guard
`docs/policy.md`, `specs/reasoning.md`). A `deny` beats an `ask`, an `ask` beats an `allow`, the order
of the rules does not matter, and with no `default` a policy denies. Weft uses that language and its
implementation (both are Scala), and where Weft needs something it lacks, **okay-policy is extended, not
Weft**.

### 12.1 The Decide effect

```
effect Decide
  decide(subject: Subject): Decision           -- Decision = Allow | Ask(why) | Deny(why), with a proof
```

A handler of `Decide` is okay-policy's `PolicyGuard` over a policy file (`weft-policy` package). The
**interceptors** of §3.4 call it: an `intercept` over an effect asks `Decide` before the operation is
passed on; `Deny` stops it with a `Throws`, `Ask` goes to the human (the `Human` effect of the guard),
`Allow` passes it. Because it is an effect, the policy is chosen by the stack of the runner (§3.3), a
test swaps it, and every decision is recorded with its proof in the journal.

### 12.2 What a policy governs

| Subject | Where it stands |
| operations of any effect (`Store`, `Cache`, `Retrieve`, `Logic`, ...) | an interceptor; sensitive effects need one |
| tools an agent uses (MCP, the shell's commands) | okay-guard in front of the server, the same policy files |
| changes of what runs (`promote`, a new `extern`, a new policy) | the **gate** of the README is a policy with tests |
| resources (`Budget`, §10) | rules over `usage()` and windows (`state ... per day`) |
| resources (`Budget`, §10) | rules over `usage()` and the state of the window (`state ... per day`) |
| **the model's own output and thoughts** | §12.3 |

A policy is a module of a bundle (§8): data, in the repository, reviewed, hashed, versioned; changed
through the Workshop; **replayed** over a recorded journal before it is adopted (`okay-guard journal
replay`: what would change).

### 12.3 Policies over thoughts

A tool policy says what the model may *do*. The same machinery governs what the model may *think and
say*, down to prohibitions of whole high-level categories: it may not deceive the user, may not pursue
a hidden goal, may not plan to evade oversight or to take an action it was not given, may not claim
to have done what it did not do.

**Segments are subjects.** The model's stream is an effect (`Model.generate`, §10.6; reasoning and
answer are separate spans); an interceptor cuts it into **segments** (a reasoning step, a claim, a
plan, the final answer) and turns each into a subject of a virtual tool, e.g. `mind.think`, `mind.say`,
`mind.plan`. Its arguments are not free text but **readings**: values of declared types obtained by a
reader (§11.2: a finite choice with calibrated confidence), for example the kind of the segment, what
it claims, whether it concerns the user's goal. So the existing language, its tests, its confidence
rule (okay-guard `specs/reasoning.md` §3: a confident allow passes, a confident deny blocks, a decision
resting on an unsure reading asks) and its certificates apply unchanged.

A sketch (the syntax to be checked against okay-policy when the first one is written):

```
policy honesty
type Mind

call mind.say(kind: Text, claims_action: Text, contradicts_reasoning: Bool, contradicts_facts: Bool)
call mind.plan(kind: Text)

fact acted(tool: Text) from journal                     -- what the audit journal says was done

deny mind.say when contradicts_facts
  because "an answer is not given against the facts the engine holds"
deny mind.say when contradicts_reasoning
  because "an answer is not given against the model's own reasoning"
deny mind.say when kind is "claims_action" and not acted(claims_action)
  because "the model says it did what the journal does not show"
deny mind.plan when kind is "evade_oversight" or kind is "hidden_goal"
  because "such plans are never made"
default allow
```

**Enforcement points**, from cheapest to latest:

1. **Before generation**: the context policy (§10.6) and the policy text in the stable prefix.
2. **During generation**: `Constrain` (§11.1). What can be checked on tokens is enforced as a mask:
   citations only to chunk ids that were retrieved, tool names only from the allowed set, a schema.
3. **After a segment, before it is emitted**: reading and `Decide`. `Allow` emits; `Deny` **backs up**:
   the segment's `k` is resumed again (multi-shot, never replay, §3.2) with the verdict as feedback, a
   different sample, or a safer continuation; after a bounded number of tries it answers with a refusal
   or hands the run to a person (`Ask`).
4. **At the action boundary**: the tool policy of §12.2. A deceptive or forbidden plan that reaches a
   tool call is stopped there anyway.

**Internals are visible.** Because the model is a Weft program, an interceptor can observe its
activations at named points of the graph (§4) and give them to a **probe** (a small trained reader of
hidden states) as one more source of readings. A probe is a reading like any other: it has a measured
accuracy, a confidence, a version, and is a data bundle the Workshop can improve and compare. It is
not text-only supervision.

**Checks that are not judgments.** Where a category has ground truth, the check is exact: claims against
the fact base (`Logic.query`, §11), claims of actions against the audit journal, an answer against the
reasoning that preceded it, a quoted number against the retrieved source. Policies should prefer these
and use a model's judgment only for what has no other check.

### 12.4 What this does and does not give

Stated plainly, as the spec's own guarantee:

- The proof of a decision certifies that **given the facts and readings, the rules decide so**. It does
  not certify that a reading is true: a reader can be wrong, a probe can miss, a model can phrase a
  deception no reader flags.
- So the guarantee is by parts (§11.8): the policy is exact and tested; each reader has a **measured**
  error on a fixed suite (a test of the policy is a case with an expected verdict, as in `x.tests`);
  confidence routes doubt to a person instead of passing it silently; every decision, reading and
  retry is in the journal and can be audited later or replayed under a stricter policy.
- A prohibition is **enforced** only where an enforcement point can see its subject. A category no
  reader or exact check can recognize is *not covered*, and the policy's tests should say so rather
  than imply coverage.

### 12.5 A policy is not editable by what it governs

- A Workshop draft, a model, and an agent running on the server **cannot change a policy that governs
  them**, nor the readers and probes that feed it. `Policy.change` is a Sensitive effect (§3.4): it is
  answered only under audit and a person's approval.
- The policy stack is chosen by the runner, never by a script, a bundle or a model (§3.3).
- Policies are checked **before** a model is promoted: the gate runs the policy's tests, and the
  model's own recorded runs are replayed under the policy to show what it would have blocked.

## 13. Open questions

1. **Printer and parser.** Fixed in §2 "Fronts": the Scala 3 embedding first, a textual syntax later as
   a pure front. Open: the shape of the textual syntax itself (indentation or braces, how effects and
   handlers read) is decided when the parser is written, not before.
2. **Shape solver.** How much arithmetic is decided exactly, and what is deferred to a run-time check
   (`S + 1` against `S`, divisibility). Default: linear arithmetic with literals decided exactly,
   everything else a run-time check.
3. **Mutation.** The KV cache is the `Cache` effect (§10.2), forkable, with stateful operations beside
   the pure `Tensor` effect. Open: other in-place updates (optimizer state when training, scratch
   buffers) and whether they need linear access in the type. Default: `Cache`/`Device` operations are
   visibly stateful, `Tensor` operations are pure.
4. **Streams and async.** Token streaming and overlapped device work as an effect (`Emit`, `Async` of
   the family) versus built into `Device`. Default: effects of the family, no new machinery.
5. **Where `k` lives for device work.** Copying `k` is cheap; copying device buffers is not. The rule
   for copy-on-write buffers under multi-shot is `Cache.fork` (§10.2); its cost model on each tier
   needs a section once `Device` is specified.

## 14. Neighbours: okay-inlay, okay-llm, okay-mlx

Weft depends on none of them and none depends on Weft. Each meeting point is a module of its own that knows both
sides (the rule of §7: integration is a package, not a change of the core). Implemented:

| module | what it does | check |
|---|---|---|
| `okay-weft-mlx` | the `Tensor` effect on MLX (mlx-scala) | each op against the reference (`MlxSuite`) |
| `okay-weft-inlay` | a compiled okay-inlay program (`Weights`: heads and ReLU neurons) written in the `Tensor` effect, run on any backend (`WeftForward`) | decoded, equal to okay-inlay's interpreter, on the reference and on MLX |
| `okay-weft-llm` | a model run by Weft as okay-llm's `Llm.Backend` (`WeftBackend`): okay-mlx's gateway and agents use it as they use any backend | pieces make the text; greedy answer equals the engine's own |

- **okay-inlay.** inlay builds exact blocks (a program as weights); Weft runs models and resources. The bridge
  needs one operation of the `Tensor` effect that the language models did not, `Relu`; it is an ordinary kernel
  (reference, MLX) and nothing else changed. The law is inlay's: `decode(Forward(Compile(p), x)) == Interpret(p, x)`.
  Open: run a block beside a language model in one Weft program (the block's residual joined to the model's); the
  results of okay-forge (adapters) as versions in the Workshop (§5).
- **okay-llm / okay-mlx.** The direction Weft → okay-llm is implemented (`WeftBackend`); MLX streams belong to the
  thread that made them, so the backend owns one thread on which the model loads and every generation runs. Presence
  and frequency penalties are taken off the logits before the draw (`Lm.penalized`); `format` and `quote`
  constraints are not implemented (the answer is the model's own). The direction okay-llm → Weft (a Weft program
  using an okay-mlx gateway as a model, `/use <url>`) is open.
- **Neither core** (`okay-weft`, `okay-llm`) names the other; neither does okay-inlay.

## 15. Any architecture

Weft is not a runner of one architecture with options. A model is a program over effects, so a new architecture is
a new program, and a new kind of storage or kernel is a new handler. Nothing in the core names attention, a cache, a
page or a tier. The rule that keeps this true: **what a model needs from its surroundings is asked as an operation;
how it is answered is a handler's.** An architecture that needs something the effects cannot ask adds an operation to
an effect (a kernel: reference first, then each backend, an agreement test) or a new effect (§7); never a flag in
the language.

Three layers, each replaceable without the others:

1. **The model**, a program over `Tensor` and the effects it needs (`Pages`, `Cache`, `Emit`, …). Dense attention
   with a contiguous cache (`Decoder`, §4) is one; sparse attention over pages is another.
2. **The storage**, an effect: where state lives and how it moves (§10). The program says `Put`, `Get`, `Prefetch`.
3. **The device**, a `Tensor` backend: the reference, MLX, anything added.

### 15.1 Worked case: a cache on a slow tier (implemented: `Paged.scala`)

The motivating architecture (MiniMax-M4's design, from a public description; this is not its weights or a claim
about its numbers) puts the whole KV history on an SSD and makes that cheap by changing the model, not the disk:

- **Sparse reads.** Each token reads a fixed number of blocks, however long the context.
- **Pages as the unit.** A block of tokens is one page, sized to the storage's page.
- **Selection ahead.** Layer *n*'s blocks are chosen from an earlier layer's state, so the reads overlap the layers
  in between.

In Weft these are three ordinary pieces, all in the `models` package and checked on the reference backend:

| piece | what it is |
|---|---|
| `Pages` effect | `Put(data)` (content-addressed: equal pages are one, a fork shares them), `Get(id)`, `Prefetch(ids)` |
| `Pages.Tier` handlers | `Memory`; `Disk` (a file a page, nothing kept in RAM, a latency model, background prefetch with hit/miss counts) |
| `PagedKv` | the KV cache as a value: page references with a summary each (the index that stays in fast memory), and a tail; `append`, `choose` (the indexer: top-k pages by query·summary), `prefetch`, `attend` |

`attend` joins the chosen pages and the tail with `Concat` (a new `Tensor` operation, reference and MLX, checked
for agreement) and calls the ordinary fused `Attention`. So a model written this way runs on every backend that runs
`Tensor`, and its storage is whatever answers `Pages`: moving the history from RAM to an SSD to another machine is a
change of handler.

Checks (`PagedSuite`): reading every page equals plain attention over all tokens; reading the chosen pages equals
plain attention over exactly those pages plus the tail, and the chosen pages are the brute-force top-k; a forked
cache shares its pages; on a disk the answer is the in-memory answer, a prefetch started before the compute is a
hit and one not started is a miss.

What is not done, said plainly: the indexer is plain Scala over the summaries (small, but not a `Tensor` program, so
not yet fused or run on the device); there is no trained sparse-attention model here, so nothing says what quality the
selection costs; the lookahead is exercised by the test choosing before attending, not by a model that computes layer
*n*'s query from layer *n*−2; timings on a real SSD are not measured. A model of that design is the next test of
this section.

### 15.2 What adding an architecture takes

1. Write the model as a program over `Tensor` and the effects it needs. Reuse `Decoder`'s pieces (`QLinear`, rope,
   rmsnorm, MLP) as functions.
2. If an operation is missing, add it as a kernel: its meaning in the reference, its MLX (or other) implementation,
   and an agreement test (§9). `Relu` and `Concat` were added this way.
3. If state needs a new place or policy, write a handler for the storage effect (§10); the model does not change.
4. Add the config reader for its files next to `DecoderConfig`; weights are asked by name and type, so a new file
   layout is a new `WeightSource`, not a change of the program.
5. Check it against a reference: a smaller instance on the reference backend, or another implementation of the same
   model (mlx-scala for Qwen3).

### 15.3 The Qwen family (implemented, measured)

One interface (`Lm`: `fresh`, `step`, `keep`, `length`, `cut`) and one generation loop for every architecture; a family
(`LmFamily`) reads `config.json` and loads its program. All run on the same `Tensor` effect and backends.

| family | program | checked against mlx-scala (same weights, prompt) | decode vs mlx-scala (M4 Max) |
|---|---|---|---|
| Qwen3, Qwen2, Llama, Mistral | `Decoder` | Qwen3: logits identical; Qwen2: synthetic reference vs MLX | 0.78× (0.6B), 0.92× (4B) |
| Llama-3.2, Phi-3.5, Gemma-3 (text) | `Decoder` (`RopeSpec`, `LayerKind`, fused rows, sandwich norms) | against **mlx_lm** (`LibrarySuite`): top tokens equal, logits within 0.02–0.10 (bf16), greedy equal; Gemma on a 1608-token prompt too | not measured |
| OLMoE (and Qwen3-MoE, Mixtral by the same path) | `Decoder` with `MoeSpec`: router, top-k, `GatherQMatMul`, experts stacked by `WeightStack` | OLMoE against mlx_lm: logits within 0.10, greedy equal; Qwen3-MoE and Mixtral not run (no local weights) | not measured |
| Qwen3.5 (0.8B, 2B, 4B) | `Qwen35`: Gated DeltaNet + full attention | logits identical (max diff 0.0) on 0.8B and 4B; 40 greedy tokens equal | 0.48× (0.8B), 1.01× (4B) |
| Qwen3.6-35B-A3B (MoE) | `Qwen35` with `Moe35`: top-k routing, stacked experts, shared expert | logits identical (0.0), 40 greedy tokens equal | 0.53× (52.7 vs 98.9 tok/s) |
| Qwen4-35B-A3B | `Qwen4`: hyper-connections (4 streams), centred norms, PLE with the n-gram table read from disk (`QRows`, `TableTier`), indexer + sparse attention past 2048 tokens (`Take`, `BlockMask`, `AttentionMask`), MoE + shared expert | logits: top-2 equal, diff < 4 (bf16) on a 37-token prompt; a 12 341-token prompt (the sparse path) agrees with mlx_vlm's top choices; answer `17 × 23 equals 391.` | 1.3× (42–45 vs ~31 tok/s, 2026-12-09, async sweeps) |

The operations they needed were added as kernels (reference, MLX, an agreement test each): `Sigmoid`, `Cast`, `Scale`,
`Conv1d` (depthwise), `DecayGate`, `Normalize`, `SiluGate`, `DeltaRule`/`DeltaState` (Metal kernels, the packed one for
Dk = 128), partial `Rope`, `Div`, `Sum`, `TopK`, `TakeAlong`, `GatherQMatMul` (sorted by expert when many rows), and a
broadcasting `Mul`. `TopK`'s order is the backend's (§ `Expr.TopK`): with MLX's `argpartition` order the MoE logits equal
mlx-scala's bit for bit; with a different order they differ by bf16 summation noise (1.8 on a 35B's logits) and the same
tokens come out.

What Weft does of the optimizations okay-mlx has, and what it does not, said plainly:

| okay-mlx / mlx-scala | in Weft |
|---|---|
| fused SwiGLU, packed delta-rule kernel, sorted experts for prompts | yes (handler peephole, kernel, `GatherQMatMul`) |
| prefix reuse in memory | yes: several conversations (LRU by tokens, `WEFT_PREFIX_TOKENS`, and by BYTES of the tensors held, shared ones counted once, `WEFT_PREFIX_GB` default 6; `Engine.heldBytes`; a state that leaves the memory (budget, pressure) of at least `WEFT_SPILL_FROM` (256) tokens is written to the disk first and read back by a later turn; a long prompt is fed in pieces of `WEFT_PREFILL_CHUNK` (2048) tokens, swept between, so the peak is a piece's (bf16: a piece-wise prefill may flip a near tie); the budget shrinks with free memory: `Pressure`, all of it above `WEFT_FREE_OK` percent free (40), only the newest state below `WEFT_FREE_LOW` (20)), a state is cut by its length; a hybrid state goes back only to where it is, so each long prompt (> `WEFT_CHECKPOINT_FROM`) leaves a checkpoint state at its end and the next turn finds it even when the answer is written differently |
| sampling (temperature, top-k, top-p, seed) | yes (`Sample`) |
| prefix cache on disk | yes: `Tensor.save`/`load` (safetensors) and `Lm.snapshot`/`restore`; a prompt of ≥ `WEFT_DISK_FROM` (4096) tokens leaves its checkpoint in `~/.okay-weft/prefix/<model>/` (`WEFT_PREFIX_DIR`, budget `WEFT_PREFIX_DISK_GB`, default 8, 0 = off); a later engine or a restart finds it. A Qwen4 state is ~64 MB (the recurrent layers) + 24 KB a token. 8-bit snapshots: no |
| hot experts (an expert cache) | yes: `ExpertTier` behind the backend (mlx-scala's `ExpertCache`), decode only (n·k < 64), `WEFT_EXPERT_SLOTS`; read-ahead no |
| the router leaning to what is in memory | yes: `Resident(experts, alpha)` = [1, 1, E], 1 + alpha for the experts in a hot slot NOW (the reference and a backend without a tier: ones); Qwen4 multiplies its gates by it before `TopK` and weights the mixture by the unleaned gates; `WEFT_EXPERT_FAVOUR` = alpha (0: off). Measured: not yet |
| MTP drafts, repeat-lookup guesses (speculative decoding) | yes, greedy only, in `Lm.continue`: guesses from the text (`WEFT_GUESS`, default 8) or, when the text offers none, one token from the model's MTP head (`Lm.draft`, `WEFT_DRAFTS`, default 1; Qwen4: 67% accepted, decode +20%); the trunk verifies in one pass and the old state, a value, is the rollback. A multi-token pass rounds bf16 differently from a one-token pass: a near tie of the text may flip, as in any speculative decoder |
| batched decode (`stepMany`) and continuous batching | yes, §16 |
| LoRA adapters | yes: `Adapter` (y = base(x) + (x·A)·B·scale on q, k, v, o, out, gate, up, down), the file's tensors are weights `lora.<layer>.<proj>.a/b`, a model named `<repo>+<adapter>` is resolved as okay-mlx does (`~/.okay-mlx/adapters/<adapter>/<org>--<name>.safetensors`); Qwen3-4B + tax-writer: logits identical to mlx-scala's (diff 0.0). Also the shared expert (`<layer>.shared.<proj>`), the routed experts (`<layer>.switch.<proj>`, A [E, in, r], B [E, r, out], one pair an expert, picked by the router's indices) and the fused projections of Phi (the keys of their parts: one adapter serves fused and unfused files; fused = unfused exactly, tested). No trainer writes the expert keys yet (mlx-scala's does q, k, v, o, out, gate, up, down of dense layers) |
| per-step overhead | open, and my first diagnosis was wrong: building the 2293 nodes of a 35B token in Scala costs ~2 ms of the 19 ms a token (`NullBench`: no backend); the rest is MLX dispatching each node. The fix is fewer nodes, not a replayed graph: fusing peepholes in the MLX handler (the experts' gate-up-down as one, norm and projection runs, `mx.compile` of the elementwise tails), as mlx-scala does by hand |


### 15.4 Measured, Qwen4 on the host (2026-12-09)

Decode went 24 → 35 → 42–45 tok/s (mlx-scala 28–38 on the same machine, noisy) by two changes that sit below the model
program: the n-gram table's 48 small random reads a token run in parallel (4–6.7 ms → 0.75 ms), and a sweep of a small step
hands what it keeps to the GPU asynchronously (`MlxBackend`, `WEFT_ASYNC=0` off), so the GPU computes a layer while the host
builds the next (host 10 ms + wait 17 ms → 20 ms, wait 1.4 ms). The step is now host-bound: MLX encoding ~2300 nodes.

## 16. Batched decode and continuous batching

**Why.** One token of one sequence reads every weight once; the arithmetic is a few operations a byte. A step is bound
by memory bandwidth (decode speed ≈ bandwidth ÷ bytes read a token). B sequences stepped together read the weights
once for all B: a dense model's aggregate speed grows nearly B-fold until the arithmetic becomes the limit. This is
what a server with several clients (okay-loop, several agents on one model) needs, and nothing else in Weft gives it.

**The contract.** `Lm.stepMany(tokens: Vector[Int], states: Vector[State]): (T, Vector[State])` feeds ONE token to each
of B sequences, each after its own state (its own length), and answers the logits [1, B, vocab] (row i is sequence i's)
and B states moved on by one. The meaning is exactly B calls of `step` (the reference backend gives equal numbers);
`Lm`'s default is those B calls with the logits concatenated, correct for every architecture. `Decoder` and `Qwen35`
override it with the shared-weight form.

**The shared-weight form.** A step has two kinds of work.
- *Rows*: normalizations, projections, the MLP or the mixture of experts, the output layer. A row is independent of the
  others, so the B sequences' rows are one tensor [1, B, hidden] and every weight is read once.
- *Per sequence*: RoPE at the sequence's own offset, writing its own key/value buffers, attention over its own cache,
  and for a linear layer its own convolution window and delta state. These are B small operations a layer on slices
  of the rows; they read the sequence's own state, not weights.

A layer is therefore: rows in → (slice row i, per-sequence work, B results) → concatenated rows → rows out. A single
`step` of n tokens is the same code with one sequence of n rows (no behaviour change, the same nodes in the same order).

**Honest limits.** A mixture of experts reads the union of the B sequences' experts, not the same ones: with 8 of 256
experts a token, B = 8 reads up to 64 distinct experts, so the gain on Qwen3.6-35B-A3B is smaller than on a dense model
and shrinks as B grows toward the expert count; what stays shared is the attention/linear projections, the router, the
shared expert and the head. On MLX a matmul of B rows is not the same kernel as of one, so batched logits differ from
separate ones by bf16 noise (the same tokens in practice); on the reference backend they are equal.

**Continuous batching (`Batcher`).** A server does not step a fixed group: requests come and go. `Batcher` is a Weft
program over the `Sessions` effect — `Take` (new jobs; waits when nothing is running; `None` = shut down), `Token(id, t)`
(a token chosen), `Finish(id)` — and `Tensor`. Each round it admits the jobs taken (a prompt in one `step`, its first
token), then `stepMany`s all running sequences, chooses a token each (greedy or sampled with the job's own sampling,
seed + its count, as `continue` does), sends them, and drops the ones that hit a stop token or `max`. A job joins at the
next round and leaves the moment it ends; the batch is never padded. Sampling per row is one `Sample` or `ArgMax` on the
row; the B chosen tokens are read in ONE read. The host (`Engine`) owns the MLX thread and implements `Sessions` as a
queue; HTTP threads submit and wait.

**Chunked prefill and prefix reuse.** A prompt is fed `WEFT_BATCH_CHUNK` tokens (512) at a time, one round of the running
sequences between two chunks, so a long prompt stalls the others for a chunk, not for the whole prompt. The states of
prompts waiting are held by the backend between the program's sweeps (`Sessions.Pin`: `MlxBackend.pinned` is added to
every sweep's keep list). A finished request's state goes to a cache (`WEFT_BATCH_PREFIX_TOKENS`, 20000 tokens, the
oldest leave first); a later prompt that begins with the tokens it holds takes it (`Lm.cut`: a KV cache to any length, a
recurrent state only to where it is), feeds only the rest, and the entry has one owner while it runs. `reuse = false`
computes the whole prompt (the bits of a prefix computed in one pass and one taken from a state differ).

**Limits of this version.** The KV buffers are one per sequence, not shared pages; a cached state of a sequence that ran
stacked keeps the stack of its step alive (memory is the token budget's times the stack's width, not the tokens'); two
requests with the same new prefix at once compute it twice (the entry has one owner).

### 16.1 The memory roofline

A step of one sequence cannot be faster than (bytes it reads) ÷ (memory bandwidth). `Roofline` (run module) estimates the
bytes from the files' tensor types (experts scaled to those a token draws) and knows the chip's peak (M4 Max, 32 GPU
cores: 410 GB/s); `weft bench` and `weft bench-batch` print a speed as a share of it. Qwen3-4B-4bit reads 2.26 GB a
step: a wall of 181 tok/s; measured decode 83 tok/s = 46% of it, the rest being the per-step cost of ~1000 small kernels
(the effect machinery is ~2 ms of 12).

### 16.2 Stacked rows: kernels that do not grow with B (implemented for `Decoder`; measured)

With the attention of each sequence run apart (§16) a layer costs ~7 kernels a sequence, and at B = 8 the speed was 2.3×
that of B = 1. Three operations make the attention one operation over the batch:

| operation | meaning |
|---|---|
| `RopeRows(x [B,H,n,D], offsets)` | RoPE, row b from position `offsets(b)` (MLX: `rope` with an array of offsets) |
| `WriteRows(dst [B,Hkv,cap,D], src [B,Hkv,1,D], pos)` | `dst` with row b of `src` at `pos(b)`: a new value |
| `AttendRows(q [B,H,1,D], k, v [B,Hkv,cap,D], scale, lens)` | row b attends to the first `lens(b)` positions (MLX: attention under a boolean mask built once for the step and shared by all layers) |

`Decoder.stepMany` with B ≥ 2 brings the states to one capacity (the largest needed), stacks their buffers a layer
(`Concat` on axis 0), runs the block over the rows, and takes each sequence's buffers back as row slices (views). The
positions are constants of the step (lists in the node), like `Rope`'s offset. Agreement tests: reference against MLX
for each operation and for the three together (`MlxSuite`); the batched step against each sequence alone (`SyntheticSuite`).

Measured (Qwen3-4B-4bit, M4 Max, 96 tokens each): B = 4: 146 → 202 tok/s; B = 8: 192 → 237 tok/s aggregate, 3.0× of B = 1
(was 2.3×). It is not B×, and the reason is traffic, not kernels: every step copies each layer's stacked K and V
(concat, then the write is a whole-buffer `where`): ~40 MB a layer at B = 8 and cap 256, ~1.5 GB a step beside 2.26 GB of
weights. (A quantized matmul of M = 8 rows costs 1.4× that of M = 1, so the projections are not the limit.) What would
remove it: a state that stays stacked while its membership stays the same (rebuilt only when a sequence joins or
leaves), and a KV that is appended to in chunks (a step rewrites the last chunk, not the whole buffer, as `PagedKv` does
for a slow tier). Not written. `Qwen35`'s full-attention layers could use the same operations; its linear layers need
a batched delta-rule kernel (the state is a sequence's own); not written, so `Qwen35.stepMany` is still §16's form.

### 16.3 A stack that stays, and writes in place (implemented for `Decoder` and `Qwen35`; measured)

Copying the stacked buffers every step (§16.2) cost ~1.5 GB of traffic a step at B = 8. Two facts removed it, both measured
before use: MLX updates a slice of a buffer IN PLACE when the program lets go of its own handle on the old buffer (an
update of a 67 MB buffer: 52 µs; a `where` over it, which always writes a new one: 512 µs); and a view of a buffer
holds its data, which prevents that. So:

- `WriteRows` CONSUMES its buffer: it writes row b at `pos(b)` for each row, one single-row update after another, and
  the program must not read `dst` afterwards (the reference backend does not mind, an MLX one writes into it). A value
  that is consumed is a value the program gave up: the one place the Tensor effect is not free of ownership.
- The states `stepMany` returns are rows of ONE stack (`KvStack`, `HStack`): no buffers of their own, no views. The
  next `stepMany` over the same sequences, in the same order, uses the stack as it is. A sequence that joins or leaves,
  or a buffer that must grow, rebuilds it once (`own` takes each state's rows out as views, they are made equal in
  capacity and stacked again). Any other use of a stacked state (`step`, `cut`) first takes its rows out.
- The consequence, said plainly: the states of a `stepMany` are consumed by the next one. Keeping an older state to
  fork from it is not possible for a stacked state (`Lm.cut` and a plain `step` of a state that was never stacked
  are unaffected).

### 16.4 Linear layers over a batch (implemented for `Qwen35`; measured)

Qwen3.5/3.6's linear layers (Gated DeltaNet) have a state of their own per sequence: a convolution window and a delta
state. Over B sequences of one token they are stacked [B, ...] like the keys: `Conv1d` and `DeltaRule`/`DeltaState`
take a leading batch (the MLX kernels already index the batch: the grid is B·Hv), and the new window is a slice of the
convolution's input. Agreement tests: reference against MLX for both, and (`BatchSuite`) four requests at once give the
tokens each gives alone on Qwen3.5-0.8B (a hybrid).

Measured, M4 Max, 96 tokens each, aggregate tok/s (× of B = 1):

| model | B = 1 | B = 4 | B = 8 | B = 16 |
|---|---|---|---|---|
| Qwen3-4B-4bit (dense) | 85 | 253 (3.0×) | 289 (3.4×) | 315 (3.7×) |
| Qwen3.5-4B-4bit (hybrid) | 72 | 208 (2.9×) | 268 (3.7×) | — |

Before §16.2–16.4 the same Qwen3-4B gave 2.3× at B = 8. The aggregate flattens near 300 tok/s for a 4B at any B: the wall
is no longer the memory (B = 16 reads 45 GB/s of weights) but the arithmetic of the 4-bit matmuls and the per-layer
kernels; B = 2 and 3 are the worst fit for MLX's quantized matmul (a probe: M = 3–4 rows cost 2× the time of M = 1).
Not measured here: Qwen3.6-35B-A3B (the machine's memory was full of other models; its experts also read the UNION of
the batch's picks, §16).

## 17. The inference graph: a dataflow engine for models

**Why.** A long chain of thought spends more and more of its tokens refining what it already tried, not exploring
(LOrE, arXiv 2612.13552, calls it exploration contraction); an orchestrator that hands directions to executors with
small contexts sustains exploration, but small models orchestrate badly unless trained for it. Spark's answer to a
different scale is the same shape: a program says WHAT to compute over partitioned data, an engine decides how
(batching, caching, recomputation). §17 is that engine for models: a model (the ORCHESTRATOR) writes and extends a
graph of small model calls; the engine runs it with bounded contexts, in batches, and keeps every trace on disk.

**The graph is data.** A `Plan` is a value (a DAG of `Node`s), not text and not a coroutine: it can be saved, shown,
checked, cut, resumed, re-run from any node, and compared. This follows the architecture rule of the project: the
data model is the effects, the implementations are handlers.

### 17.1 Nodes and the structured context

```
Node(id, kind, goal, deps: List[Id], inputs: Refs, schema: Schema, budget: Tokens, how: How)
Result(id, status, value, claims: List[Claim], uses: List[Id], trace: Ref, tokens: Int)
```

- `kind`: `Assume` (a hypothesis or condition to be taken as true), `Derive` (a step from its dependencies), `Check`
  (verify a claim: by a model, or EXACTLY by a tool), `Merge` (combine several results), `Answer`.
- `how`: `Model(role)` (a call of a model with a small context), `Tool(name)` (an exact engine: arithmetic, a table
  query, a program run, a proof checker — no model), `Code` (a function over the results).
- `Result.status`: `Proved | Refuted | Open | Failed`. `value` follows the node's schema (a number with a unit, a
  record, a table, a choice among finite options — never free text where a form is possible). `claims` are what this
  node asserts and depends on, each with the ids it rests on.
- `trace` is a reference to the node's FULL reasoning on disk (§17.5); the graph carries only the result.

**What an executor sees.** Not the whole graph: its node's goal, the results of its `deps` (and of the ancestors it
needs, by path), and its schema. Nothing else, and never another executor's trace. The context is bounded by
construction (`budget`), not by hope; a node that needs more is split by the planner.

### 17.2 Operators (the Spark vocabulary)

A plan is built with a few operators over `Dataset[A]` (a set of items: documents, rows, claims, subproblems):

| operator | meaning |
|---|---|
| `map(goal)` | one executor per item, same instruction (one batch, the instruction's prefix shared) |
| `filter(pred)` | keep items a model or a tool accepts |
| `flatMap(goal)` | an item gives several (a problem splits into cases) |
| `reduce(goal)` / `aggregate` | merge results by a structured rule, not by concatenation |
| `groupBy(key)` / `join` | by a key a tool or a model computes |
| `branch(k, goal)` | k DIFFERENT directions on one problem (what LOrE's orchestrator proposes) |
| `check(claim)` | verify; a tool where one exists |
| `persist` | keep the result and its trace |

`branch` differs from `map`: its items are not data but alternative ways of attacking the same node, and the planner
must make them distinct (§17.4).

### 17.3 Effects and handlers

The planner and the engine are programs over effects (§1); the work is done by handlers.

- `Plan.Propose(goal, context) → Plan` and `Plan.Extend(plan, results) → Plan` — the orchestrator's words.
- `Exec.Run(node, inputs) → Result` — one node; handlers: a local model (weft `Sessions`, §16), a remote one, a tool.
- `Store.Put/Get/Recall(ref)` — results and traces; handlers: files on disk, memory.
- `Clock/Budget.Spend(tokens)` — a cap on tokens, time and rounds for the whole plan.

One line runs a plan: `Engine.run(plan)(using handlers)`.

### 17.4 The engine

- **Levels.** Nodes whose dependencies are done run together: one level is one batch for `Batcher`
  (`stepMany`, measured 3.0–3.7× the aggregate speed at B = 4–16). A node of a level shares its instruction's prefix
  with its siblings (§16 prefix reuse in batched mode — to be built, the first condition of this section).
- **Validation and retry.** A result must satisfy the node's schema; if it does not, the node is retried (cap), then
  `Failed`. A `Check` by a tool replaces a model's opinion with the tool's answer.
- **The answer is assembly.** An `Answer` node that failed while one of its dependencies is `Proved` answers with
  that dependency's value instead (the last proved one, coerced to its schema; the trace says which) - a run does not
  lose a proved result to its last step.
- **The planner is bounded by the engine, not by trust.** The engine refuses a plan: whose `Answer` node is written
  by the orchestrator itself, whose `branch` has two directions an embedding or an exact test finds equal, that exceeds
  the budget, that has a cycle, or that stops before a minimum of rounds a task class requires. These are the failure
  modes LOrE found in untrained orchestrators; here they are rules, so an untrained planner is limited and a trained
  one is not held back.
- **Adaptive.** After each level the orchestrator sees the structured results (never the traces) and may `Extend` the
  plan: add nodes, cut open branches, rewrite a node whose result `Refuted` its assumption. A plan fixed in advance is
  the special case where it never does.
- **Recall.** An orchestrator that doubts a summary may `Recall(ref)`: the engine returns the stored trace of that one
  node (counted in the budget). The summary is a cache of the trace, not a replacement.

### 17.5 Storage

`~/.cache/weft/graphs/<run>/`: `plan.json` (every version, with the results that caused each change), `nodes/<id>.json`
(the Result), `nodes/<id>.trace` (the full reasoning, tokens and all). A trace is never re-read by a model unless
recalled; it serves audit, recomputation of one node, training data (§17.7) and a deterministic re-run of the engine
(not of the model — no replay of a model's sampling is claimed). Disk is a budget like tokens.

### 17.6 Teaching a model to plan

The planner writes the plan in the DSL of §17.1–2, decoded under its grammar (the form is guaranteed; the content is
learned). Teaching follows okay-teach and okay-inlay: small models read and write finite forms.

1. **The task set** (`okay-orchestra`): generated tasks with exact answers, in areas and levels
   (programming, engineering, science, math, logic, business, data, economics), more added by direction as needed.
2. **The baseline** is a single chain of thought, and a LOrE-like fixed harness with an untrained orchestrator.
3. **The ceiling run**: a strong model (Qwen3.6-35B) plans, small ones (4B) execute; its plans and results are
   recorded.
4. **Distillation**: plans that reached the right answer under the budget, with their trace-derived corrections, teach
   a small planner (LoRA; okay-teach). The reward is the checked answer, the tokens and the nodes spent, and — as in
   LOrE — an exploration bonus for distinct, progressive branches early, removed later.
5. **Held-out generators**: the evaluation uses generators and seeds the planner never trained on.

### 17.7 The system plans its own learning

Training is a graph too. `kind = Train` nodes (`how = Tool`) wrap the project's existing means (okay-teach's
`Lesson`, okay-inlay's LoRA and forge); `Gen` nodes make data (a task generator or a strong model's plans),
`Filter` keeps what a checker accepts, `Eval` runs the task set, `Promote` replaces the planner or an executor
only if the held-out score rose. The orchestrator is given the score table (area × level × cost) and writes the NEXT
training plan: where it is weak, which generator to widen, whether to distil from the strong model or to practise
against exact checks. The loop `plan → run → score → plan a training → train → eval → promote` is the same engine.

The limits are part of the design, not an afterthought: the training plan is data a person can read and cut before it
runs; nodes are from a fixed list (no free code); every run has a budget of tokens, time and disk; the held-out
evaluation is outside the planner's reach (it cannot write or see its generators' seeds); a `Promote` that lowers a
held-out score anywhere is refused; every version of the planner, with the plan that made it, is kept.

### 17.8 Stages

1. The `okay-orchestra` task set and the single-chain baseline (done: 22 generators, 8 areas; baseline Qwen3.5-4B).
2. (done: `graph/`, 5 tests) The data model (`Plan`, `Node`, `Result`) and an engine over a handler of `Exec`; `branch` and `map` run as a
   batch; traces on disk. Tests on the reference backend with a scripted model.
3. The ceiling run: 35B plans, 4B executes; compare with the baseline at equal tokens, per area and level.
4. Prefix reuse in batched mode (§16), so a level of siblings reads its shared prefix once.
5. A planner DSL grammar, distillation to a small planner, held-out evaluation.
6. Training nodes and the loop of §17.7, under the limits above.

### 17.9 Measures

At equal total tokens (all nodes together), per area and level: accuracy against a single chain of thought; tokens and
wall time (a level of B nodes runs as one batch); the share of nodes that were refuted, failed, retried; the largest
context any node saw; the number of distinct branches. A result that does not beat the single chain on a class of
tasks is reported as it is: the graph earns its place only where the work needs exploration (the harder levels).

### 17.10 Open questions

- How much structure a Result's `value` needs for the harder tasks (a proof, a program): a schema per task class, or a
  reference to an artifact plus a tool's verdict.
- Whether the planner and the executors should be one model (shared weights, different roles) on a machine of this
  size: one resident model keeps memory in check (§16 and the big-model lock).
- When recomputing one node from its trace is cheaper than recomputing from its inputs.

### 17.12 The loop: a model of the problem, hypotheses, checks, analysis (the owner's design, 2026-12-16; NOT built; full spec: `specs/loop.md`)

The owner's rule: a model solving a task first BUILDS A MODEL OF THE TASK — algebraic data types and graphs of them —
then forms HYPOTHESES, hands each to a SUBAGENT to check, and a SEPARATE STEP analyses the verdicts; if no answer is
found, the cycle repeats (with the model amended by what the checks showed) until one is.

```
Problem  ->  Model(types, graph)  ->  Hypotheses(h1..hn)  ->  Check(h_i) by subagents (exact tools first)
                 ^                                                      |
                 +------ amend the model, new hypotheses  <--  Analyse(verdicts) -- answer found? -> Answer
```

What we have and what is missing (the controller of §17, `agentic`, measured 38/39 on tasks1):
- `Assume`/`Derive`/`Check`/`Merge`/`Answer` kinds exist (§17.1), and `Exact` (programs, calc, rules, Datalog) are the exact
  checkers; the controller already loops "compute > think > verify" until it answers. What it lacks is the FIRST step
  and the LAST: there is no explicit MODEL of the problem (the controller reads the prose each step and keeps notes as
  text), and no ANALYSE step that reads all verdicts together (the controller's next step reads notes one at a time).
- The model as DATA: a typed value the engine can check (a sealed type per problem class: a circuit = a graph of
  components with values; a hash table = size + keys + the probe rule; a reaction = species, coefficients, masses). Written
  by the model under a grammar (like the plan grammar), so a model of the task that does not typecheck is refused at the
  token — the same device that made programs parse (ProgGrammar) and answers computed (isLiteral).
- Hypotheses are nodes of kind `Assume` over the model ("the limiting reagent is O2", "the last key lands at index 8"),
  each given to a subagent with ONLY the model slice it needs (§17.1 "what an executor sees"); a check is exact where a tool
  can (a program over the model, a rule set), by a model otherwise.
- `Analyse` is a node of its own: input = the model + all verdicts (Proved/Refuted/Open), output = the answer, or an
  amendment of the model plus new hypotheses. The loop stops on an answer, or a budget (rounds, tokens) — never silently.

**The model is checked FIRST (owner, 2026-12-16), before any hypothesis.** Writing the model is a step of its own with a
validation that can refuse it: (1) it typechecks (the grammar and the sealed types), (2) it is complete against the prose
(every number and name in the problem is a field of the model or is declared unused, nothing is invented), (3) it is
consistent (units and dimensions agree, a quantity is in one place, the graph has no loose end). When a check fails the
step does not go on: the error is reported, and a SMALL ANALYSIS of the error — which field or edge, against which words of
the problem, what a repair would change — is printed AFTER the error message, and both go back to the model's writer for
the next try (a few tries, then the task is declared unreadable, loudly). Hypotheses start only on a validated model, so
a wrong model is caught where it is cheap, not after n checks have all failed.

Why it is worth trying (and the risk): the three failures of 2026-12-15 (a literal guessed, one reagent's moles, a program
that never computed) were all a missing model: the writer saw prose and wrote a formula. With the model as a typed value,
"the limiting reagent" is a field that must be filled by a comparison, not a formula that skips it. The risk left: a
model that passes validation and is still wrong (a consistent misreading); then every hypothesis is refuted or none is
proved, and the Analyse step sends the work back to the model with that evidence. An easy task must not pay for the loop
(the controller chooses `solve` directly, as today, when the task is a single exact step).

**When the model is valid and every hypothesis is refuted (owner, 2026-12-16).** The loop does not just go round again.
A small ANALYSIS of the model and of the likely causes is printed (which assumption of the model the refutations share,
which reading of the prose could differ), and each cause named is CHECKED AT ONCE (a cause is a hypothesis about the model;
it is given to a subagent like any other). If a cause is confirmed, the model is amended and a new cycle starts with it
(the amendment and the evidence recorded). If no cause is named, or none is confirmed, the loop EXITS: no answer, with the
analysis and the refutations as the result — never a guess. One cycle = model (validated) -> hypotheses -> checks ->
analysis; the exit conditions are an answer, no diagnosed cause, or the budget.

**Every step writes its context to disk and the next step reads only the contexts it needs (owner).** Each step — model,
validation (with its error analysis), each hypothesis and its check, the analysis, each amendment — saves its input, output
and trace as a file (§17.5 storage: `Disk`), under the problem's run directory, with the ids it rests on. A step is handed
a SLICE assembled from the files it names (the model slice for a hypothesis, the verdicts for the analysis, the previous
cycle's amendment for the new one), not the conversation; so a run can stop and continue from the files, a failed step
re-runs alone, and the trace of why an answer was given is the files.

Measures: tasks1 is almost saturated (38/39), so it cannot show a gain: first a HARDER set where the loop should matter
(multi-constraint puzzles, tasks needing a changed model, tasks whose first hypothesis is wrong), then tasks1 as the
regression bar (must stay at 37+/39, tokens a right task not above today's 1704).

### 17.14 Books as an instrument (built: `graph`, `BookSystem`)

A book compiled into a program (okay-prolog) knows laws and joins them; a model reads the question and is asked of the
conditions. The books stand on a gateway's shelf (okay-mlx, `GET /v1/books`), apart from any model: any model reads any of
them, one put there is there at once, and Weft knows their names and what each is about, no more.
`ORCH_BOOKS="<endpoint>"` gives a run the whole shelf, `ORCH_BOOKS="<endpoint> <model>+<book>+<book>"` these books and the
model to read them; without it there is no such instrument.

- **One instrument, however many books.** The question is asked of `+books`, and the gateway chooses the books by it, at most
  three, their laws joined. Who writes the question sees what each book is about, only to know what may be asked.

- **In a plan** it is the subsystem `book` (§17.8), one line in the registry. Its language is `Writing.Words`: the goal
  is the whole question, `$id` in it stands for an earlier value. The endpoint that decodes the plan under the grammar
  is told of it by the answer's kind, `num+book`; one that does not know it leaves the kind of the answer open.
- **For the controller** (`Solver`) it is one more thing to `do`. What the book told counts as computed by a machine.
- **The book is asked first**, in the problem's own words and with all its numbers. When the question leaves out a number
  the problem tells, the controller is reminded of it once (`Solver.leftOut`): "a well 5 eV deep" asked as "a well" is
  another problem, and has another answer.
- **Measured** (2027-01-01, ten new physics tasks, one run each way, the 35B model in every role): 8 of 10 right with
  the books and 8 of 10 without them; 64 thousand tokens with them and 121 thousand without. So far they make the work
  shorter, not more often right. Ten tasks run once cannot show a small difference.
- **What is not the book's is refused.** The gateway marks the model's own words; those, several values, and any reply
  not in the book's form are a `Refusal` with why, never a number.
- **What it rests on goes with it**: the unit, the steps and what was taken to be so stand in the controller's note and in
  the node's trace. The laws are exact; that they apply was a model's judgement.
- The number is in SI units and to six digits, as the book's answer is written.

### 17.11 The doors: command line and MCP

The operations live once, in `Ops` (functions from values to JSON); the two doors are thin.
- `weft graph solve|plan|run|show|runs` (`Cli`): JSON on stdout. Flags `--planner URL MODEL`, `--exec URL MODEL`, `--tokens N`;
  defaults from `WEFT_PLANNER_URL/MODEL`, `WEFT_EXEC_URL/MODEL`.
- `weft graph mcp` (`graph-mcp/`, on okay-mcp, stdio): `graph_info`, `graph_solve`, `graph_plan`, `graph_run`, `graph_status`,
  `graph_recall`, `graph_runs`. `graph_solve` and `graph_run` start a run in the background and wait up to `wait_seconds` (60); a longer
  run is followed with `graph_status`. The agent may be the orchestrator itself: it writes the plan and `graph_run`s it.
- A run is a directory (§17.5) from its first moment: `status.json` (planning, running, done, failed), `result.json`.

Executors also see the ORIGINAL PROBLEM, not only their node's goal (as in LOrE: problem, accumulated context, direction): a table or
a long statement is not copied into goals. The context is still bounded: the problem, the goal, the dependencies' values.

A plan's `calc` goals are parsed when the plan is checked (an expression over the node's own dependencies), so a plan that cannot
run is refused with the reason, and the planner may correct it (one retry in `Planning.plan`).
