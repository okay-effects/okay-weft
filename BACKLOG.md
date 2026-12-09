# BACKLOG — okay-weft

- **Hot-experts read-ahead**: the last speed item of the Qwen4 list — read the next layer's likely experts while this
  one computes (the tier's miss is ~70 reads a token).
- **Qwen3.6 re-measured** against mlx-scala on a quiet machine (the owner postponed it, 2026-12).
- **Program jars on native without the data form**: a JVM sidecar for old models, if the data form does not cover them.
- **Chunked experts adapters inside one layer** (not only prefill pieces) for families with huge top-k.
- **Memory pressure signal from okay-mlx** to Weft children (today each reads the system's percentage itself).
- **Richer patches (`okay_patch`)**: token bias, logit softcap (needs a tanh op in the core), per-layer residual
  scales, a chat-template override — each as data a family interprets, so a created model is the same on every platform.
