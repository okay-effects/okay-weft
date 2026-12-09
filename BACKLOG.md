# BACKLOG — okay-weft

- **Hot-experts read-ahead**: the last speed item of the Qwen4 list — read the next layer's likely experts while this
  one computes (the tier's miss is ~70 reads a token).
- **Qwen3.6 re-measured** against mlx-scala on a quiet machine (the owner postponed it, 2026-12).
- **Program jars on native without the data form**: a JVM sidecar for old models, if the data form does not cover them.
- **Chunked experts adapters inside one layer** (not only prefill pieces) for families with huge top-k.
- **Memory pressure signal from okay-mlx** to Weft children (today each reads the system's percentage itself).
- **Richer patches, the rest**: `logit_softcap` and `token_bias` are done (2026-12-10). Left: per-layer residual scales
  (inside the families), a chat-template override (the tokenizer's, in mlx-scala's `Chat`), and a cheaper token bias (the
  vocab-sized constant is built each step: decode 94 → 37 tok/s on Qwen3-0.6B; keep it on the device between steps).
