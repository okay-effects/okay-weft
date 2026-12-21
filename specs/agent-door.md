# The agent door: what an agent can do with Weft, what is built, what is not, and why it is needed

Status: written 2026-12-18 after a check by running it (not by reading the docs). Companion to README "Agents are part of the
language" and SPEC §17. The loop (`specs/loop.md`) is a separate line of work, see section 5.

## 1. Verified today

Checked by calling it, 2026-12-18:

| What | How it was checked | Result |
|---|---|---|
| `weft graph mcp` (stdio) | `initialize`, `tools/list`, `tools/call graph_runs`, `loop_solve` | works, 9 tools |
| An agent writes the plan (`graph_run`) | a plan of two `calc` nodes and one `pick`, no model | answered `450/29` exactly, 0 tokens, 3 rounds |
| okay-mlx gateway `/mcp` | `tools/list` on :8090 | 15 tools: `status`, `lessons_*` (11), `workshop_create`, `workshop_jobs` |
| `weft serve` | read the code (`Serve`), no `mcp` anywhere in `run/` | OpenAI-compatible HTTP only |
| `weft skill install` | was claimed by the README, absent from `Main` | **now built** (`SkillInstall`, a test) |
| The skill knew the graph | `grep graph skills/weft/SKILL.md` | it did not; **now it does** |

Not run: `graph_solve` and `graph_plan` (they need a planner model and executors, and the machine had no room for a second
model: the gateway answered `507 no room`). They are covered by the engine's tests with scripted models, not by a live
call of the door. A smoke of the door with a stub endpoint is item 7 below.

## 2. What a stock model (no fine-tuning) can do now

With the skill and the graph door, any agent that speaks MCP or runs shell commands can:

1. run and serve local models (`weft run`, `weft serve`, `weft chat`): a plain model behind an OpenAI-compatible API;
2. hand a problem to the graph (`graph_solve`): small local models read, exact tools compute, the agent reads a short answer
   and may open the reasoning of any node (`graph_recall`);
3. be the orchestrator (`graph_run`): write the plan itself (JSON, checked by the engine's rules), with `calc` nodes for ALL
   arithmetic - exact, rational, no model;
4. through the okay-mlx gateway (not Weft): make new models (`workshop_create`: derive, program, train) and manage lessons.

It cannot yet: edit a model's source safely, compare versions, promote or roll back an alias, run a draft in a sandbox, or
list/run models through MCP. The model does not "work in Weft" as a language it writes and executes; it calls Weft's tools.

## 3. Not built, and why each is needed

### 3.1 MCP tools for models - BUILT 2026-12-18 in the okay-mlx gateway (`models`, `model_run`, `/mcp`)
Needed because: an agent that has MCP but no shell (a desktop assistant, a sandboxed agent) cannot use `weft run`. With
`models_list` and `model_run` it could delegate cheap sub-tasks (summaries, extraction, a second opinion) to a local model and
keep its own context small. Design question first: okay-mlx already owns serving and has an MCP endpoint, so these tools
belong THERE (proxied to the Weft process) or in `graph-mcp` as a second door - not as a third server. One server per concern:
decide before writing. Done when: an MCP-only client lists models and gets a reply from one, with a token budget in the call.

### 3.2 The Workshop (fork, edit, check, run, trace, compare, propose, promote, rollback) - step 1 BUILT 2026-12-20
`run/.../app/Workshop.scala`: content-addressed versions, aliases folded from an append-only `log.jsonl`, rollback as an event, a `Gate` hook (default open). Step 2 BUILT 2026-12-20: `Draft.scala` (a draft is a recipe as data: derive / patch / program; `check` validates without making
anything; `run` makes the model under `local/draft-<version>`, asks it in a budgeted child process, removes it) and
`Sandbox.scala` (a process with a time limit that kills the tree, a heap limit, an output cap). Step 3 BUILT: `Compare.scala` (a suite is data; per-case pass, regressions, gains, `noWorse`). Step 4 BUILT: `Workshop.Policy`
(chosen by the server's owner): `Standard` lets `live` take only a version whose last compare is no worse, a `program` also needs an
owner's approval (the agent cannot approve); rollback is never gated. Step 5 BUILT: `WorkshopDoor.scala`, `weft workshop mcp` (9 tools, all logged as `agent`; no approve tool) and the owner's CLI `weft workshop approve|rollback|aliases|log`. Not done: compare of a `program` draft compiles with scala-cli (slow, untested here beyond the check), native (`appNative`) has the code but the sandbox child is the JVM launcher; sessions keep their version: BUILT 2026-12-20 in the okay-mlx gateway (`Aliases.scala`): `weft/@<alias>` is a model name, a promotion makes the model `local/ws-<version>` first, the first request of a session (client + head of the conversation) pins the version, a new session gets the new target, a pin is dropped after 6 h idle; checked live on :8091 (two versions behind one alias, both loaded) and promoted to :8090.
Needed because: this is the point of "agents are part of the language" - an agent that can change the model it uses without
being able to break it. Today the only way to change a model is `weft create` (derive/program/patch) from a command line, and
okay-mlx's `workshop_create` starts such a job; there is no draft that can fail safely, no content-addressed version, no alias,
no gate, no way back. Prerequisites: programs as data the same on JVM and native (SPRINT: only the smallest form, `okay_patch`,
is done), a sandbox with a time and memory budget (the gateway's `Ceiling` is the memory half), the gate chosen by the server's
owner (okay-guard for approval). Build in this order: (1) versions + aliases + the append-only log, no agent yet; (2) `check`
and `run` of a draft in a separate handler stack; (3) `compare` against a reference with a suite; (4) `promote` through a gate,
`rollback`; (5) the MCP tools over them. Done when: an agent forks a model, breaks it on purpose, and the live alias is
unchanged; a passing draft is promoted and rolled back with the log showing both.

### 3.3 MCP on `weft serve`
Not recommended. `weft serve` is a process the gateway starts and stops; an MCP surface on every such process would multiply
doors. The README said "OpenAI API + MCP"; it is corrected to what exists. If 3.1 is built in the gateway, `weft serve` stays
OpenAI-only.

### 3.4 The loop on the door - BUILT 2026-12-21 (`loop_solve`, `loop_status`; `LoopDoor`, `LoopDoorSuite`)
Built once the loop was measured (tasks1 38/39, held-out s12b 68/72, tables by queries 24/24 on a new seed; okay-orchestra/RESULTS.md). `loop_solve {problem, wait_seconds?}` runs `Loop.run` on WEFT_LOOP_URL/MODEL (else the
planner's endpoint), keeps the trace under WEFT_LOOP_DIR (else ~/.cache/weft/loops) and returns the answer, its reasons
and the trace's directory, or a run id to follow with `loop_status {run}`. The graph tools are unchanged. What was here:
The graph door's `graph_solve` uses a planner model that writes a plan. `specs/loop.md` replaces "the planner writes a plan" with
"a model of the task as typed data, validated, hypotheses checked by subagents, an analysis step". Until the loop is measured
against `agentic` on both sets (loop L5), exposing it as tools would freeze an unproven shape. Keep the graph tools' names
and arguments stable; add `loop_*` only after L5, as an addition.

### 3.5 Reconnecting runs, and a smoke of the door - BUILT (`Fork.guarded`; `OpsSuite` drives `Ops.solve`/`Ops.plan` against a stand-in endpoint)
Reconnection of a run to a gone fork is built (`Fork.guarded`, probed with `kill -9`). Not built: a smoke script that starts
a stub OpenAI endpoint and drives `graph_solve`/`graph_plan` through the door, so the door is tested end to end without a model.

## 4. Why the order

3.1 is small and unblocks MCP-only agents; 3.2 is large and is the real goal; 3.3 is a decision (no); 3.4 waits for a
measurement owned by another line of work; 3.5 is cheap and should come first because a door nobody tests rots.

## 5. What the parallel work changes (state on 2026-12-18)

- **The loop (this repository, `graph/.../loop/`, committed straight to main by another session; uncommitted in the
  `types-dep` worktree: `Data`, `Folds`, `Model`, `ModelGrammar`, `Tree`, new `Dependent`).** It builds beside the solver in files
  the solver does not edit, so it does not conflict with the fixes of 2026-12-13 (`Solver`, `Remote`, `Exact`, `Fork`). It
  overlaps in PURPOSE: "answers in the asked type (coerce)", exact classes for beam, projectile, memory hierarchy, genetics,
  subnet, modpow (from the same failures) do what the interim prompt rules do (copy digits, hide an allowed rounding, send back a
  bare numeric answer). Consequences: (a) the 10/10 of the agentic7 failures measures the controller + fixes, not the loop;
  both must be measured on a NEW seed before either is claimed; (b) when the loop's typed answers are on, the interim rules may
  be removed - decide on the measurement, do not delete them now; (c) `Fork.guarded` is infrastructure the loop uses too
  (it is inside `Chat.ask`), so it stays; (d) the door grows `loop_*` tools only after L5 (3.4).
- **Other Weft worktrees** (`twins`, `penalty-opt`, `orch-*`, `hyb`, `perf`, `sft-collect`) have nothing ahead of main: they are
  merged, kept as places to work. `types-dep` is the only one with unmerged work.
- **okay-mlx** (master 3691d9c plus my `17c41af` user counts): unmerged worktrees `adaptive-memory`, `parallel-agents`,
  `qwen4-no-reload`, `ladder-room`, `lessons-sequence`, `optimal`, `combined-install`; the working tree also holds an
  uncommitted `specs/qwen4-parallel-bottlenecks.md` and a `scripts/channels.sh` edit that REMOVES the `AbandonProcessGroup`
  restart (the fix that lets forked children survive a promotion) and moves the small service back to :8092. If that edit is
  committed, a freshly set-up plist would again kill forked children on a promotion. Check it before it lands.
- **Memory** decides whether a fork can start at all: with Qwen4 resident and another session's 4B on :8093 the gateway
  answers `507 no room` and the run waits. The adaptive-memory and parallel-agents lines are the ones that change this.
- **mlx-scala**: `Port.check` (the lazy grammar mask) is in `feature/qwen4`; the orchestra's speed depends on it.

## 6. The Workshop on the gateway's /mcp (2026-12-20)

The nine `workshop_*` tools are also on the okay-mlx gateway's `/mcp` (`WorkshopPort`, over Weft's transport-free `WorkshopTools`), so an agent with MCP and no shell uses one server for models, lessons and the Workshop. Checked live on :8091 and promoted to :8090: commit, run (a draft asked in a child process through the native `weft` launcher, 1 s), compare (2/2 against the reference, noWorse), promote (a free alias and `live`, the gate passing a no-worse patch). Limits: a `program` draft does not compile there (no JVM classpath in a native gateway); the child's heap limit is through JAVA_TOOL_OPTIONS and does not bind the native launcher; SHA-256 is plain Scala (`Sha256`) because Scala Native has no MessageDigest. The live test left the alias `live` pointing at the test version a0a154c64b243c59 in ~/.cache/weft/workshop (the log is append-only).
