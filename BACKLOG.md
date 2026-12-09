# BACKLOG — okay-weft

- **Hot-experts read-ahead**: the last speed item of the Qwen4 list — read the next layer's likely experts while this
  one computes (the tier's miss is ~70 reads a token).
- **Qwen3.6 re-measured** against mlx-scala on a quiet machine (the owner postponed it, 2026-12).
- **Program jars on native without the data form**: a JVM sidecar for old models, if the data form does not cover them.
- **Chunked experts adapters inside one layer** (not only prefill pieces) for families with huge top-k.
- **Memory pressure signal from okay-mlx** to Weft children (today each reads the system's percentage itself).
- **Richer patches, the rest**: DONE 2026-12-10 — `logit_softcap`, `token_bias` (a few tokens: zeros updated in place, many: one
  row), `layer_scale` (decoder families; hybrid/Qwen4 refused at create), `weft create patch --template` (chat_template.jinja).
  Left: `layer_scale` for Qwen3.5/3.6 and Qwen4 (their blocks have no single residual).
