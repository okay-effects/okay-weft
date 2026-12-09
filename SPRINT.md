# SPRINT — okay-weft

## Now: memory and native (opened 2026-12-09, the owner: "the memory ceiling, cold prefixes to disk, programs as data;
## the rest into the sprint and the backlog")

In order; each: its test, commit + push, `sbt appNative/nativeLink`, the okay-mlx children restarted
(`pkill -f "okay-weft-run serve"`), docs (SPEC/README) in the same commit.

- [x] **A memory ceiling in okay-mlx** (DONE 2026-12-09, okay-mlx ff03958: Ceiling.scala, 503 memory_ceiling, /admin/status ceiling) (okay-mlx repo): today two different big models refuse each other (BigModel
  lock) and the gateway never unloads an idle one for another. Wanted: ONE ceiling for everything the gateway and its
  weft children hold (weights pages, caches, prefix stores) — `OKAY_MLX_MEMORY_GB` or a share of RAM; a request that
  does not fit makes the idle holders give back (unload the idle model, shrink prefix stores, `/admin/unload` of a weft
  child) before it is refused; refused only when what is busy is already over. Done when: Qwen4 busy + a request for
  another big model waits or answers 503 with who holds what (not a stack trace); an idle Qwen4 is unloaded for it;
  `/admin/status` shows the ceiling and each holder's share.
- [x] **Cold prefixes to disk under pressure** (DONE 2026-12-09: Engine.remember spills evicted states, Pressure.forced for tests, DiskPrefixes keeps shorter checkpoints; Qwen4Suite test) (okay-weft Engine): when `Pressure.share` drops, the held states that
  would be thrown away are written to `DiskPrefixes` first (oldest first, those over `WEFT_DISK_FROM` tokens) and only
  then released; a later turn reads them back. Done when: a test with a forced low share (the share is injectable)
  shows entries leaving memory AND a following generate reusing the saved prefix (`reused` > 0, same tokens).
- [x] **Model programs as data** (DONE 2026-12-09 as the smallest form: `okay_patch` {eos, add_eos, logit_scale}, Patch.scala, `weft create patch`; same tokens native and JVM; richer patches — token bias, softcap, per-layer scales — need ops the core lacks (tanh) and go to the backlog; jars stay JVM) (okay-weft models/run): a model's own program (`okay_program` in config.json:
  {"jar","class"}) is a JVM class loader — JVM only. Wanted: the program as DATA the same on JVM and native — a
  `Tensor`-effect program description the family interprets (the reading of `weft create program`'s output as a value,
  not a class). First: read how programs are used (Create.scala, LmFamily.parse, CreateSuite) and write the smallest
  data form that covers them in specs; then the interpreter, then `weft create` writing it; the jar path stays for
  old models. Done when: a created program runs under `bin/weft-native` with the same tokens as under the JVM.

## Next (in order, from the 2026-12-09 review)

- [~] Native build checked: core/models/app suites pass on native (2026-12-09: 29+16+4); speed vs JVM on a quiet machine still to measure.
- [ ] The shared BigModel lock seen live: Qwen4 in stable and next at once; RSS/swap not doubled.
- [x] okay-mlx `channels.sh build` relinks the native weft (2026-12-09).
- [x] Docs: README of Weft — cross build, bin/weft-native, memory knobs (2026-12-09).
- [ ] MTP drafts re-measured on a quiet machine (a script that refuses under load); off by default if no gain.
