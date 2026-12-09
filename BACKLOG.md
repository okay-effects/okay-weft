# BACKLOG — okay-weft

- **Hot-experts read-ahead**: the last speed item of the Qwen4 list — read the next layer's likely experts while this
  one computes (the tier's miss is ~70 reads a token).
- **Qwen3.6 re-measured** against mlx-scala on a quiet machine (the owner postponed it, 2026-12).
- **Memory pressure signal from okay-mlx**: Weft side done (`Pressure.hint`); okay-mlx sets it from its ceiling (Ceiling.pressureHint, uncommitted until Weft 0.1.0 is republished).
- **Richer patches, the rest**: DONE 2026-12-10 — `logit_softcap`, `token_bias` (a few tokens: zeros updated in place, many: one
  row), `layer_scale` (decoder families; hybrid/Qwen4 refused at create), `weft create patch --template` (chat_template.jinja).
  Left: `layer_scale` for Qwen3.5/3.6 and Qwen4 (their blocks have no single residual).
- (done 2026-12-10) Program jars on native: the native build hands the command to the JVM build (Sidecar).
- (done 2026-12-10) Chunked experts adapters inside one layer: `WEFT_ADAPTER_CHUNK` (256) tokens at a time; AdapterSuite exact at chunk 1, 2 and 256.
