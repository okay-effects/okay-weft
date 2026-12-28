# The composite model: one local model that any agent can use

**Superseded by [abilities.md](abilities.md)** (2026-12-27): the gateway itself (`Abled`, okay-llm; okay-mlx) chooses before
the model answers and gives it hidden tools, with no model id of its own and no second server. What of this one went
there: the OpenAI Responses API for codex (okay-llm `Responses`), codex's `<environment_context>` not read as the
question, and the four-agent measure (okay-orchestra RESULTS "composite", "abilities": 12/13 in each agent there, the
13th an ambiguous task refused, at 2–7 s a task against 11–48 s here). `weft composite` stays for comparison only.

Opened 2026-12-23 (the owner: "a local composite model that works right in any agent — opencode, claude, codex,
okay-agent"). Measured before it (okay-orchestra RESULTS "agent", "agent-light", "agent-door2", "agent-solve"): the
loop answers 12/13 of the L2 tasks, but an agent calls it only when its own prompt sends it there — opencode's
default agent called `loop_solve` on 0 of 13, okay-agent on 13 of 14, opencode with an agent of its own on 13 of 13.
A tool offered to the client is a request to the client's prompt; the client's prompt wins.

## 1. The claim

The decision moves from the client to the model. The composite is a MODEL behind the APIs agents already speak; it
decides each turn itself whether the turn is a task with an exact answer, and if so answers it through the loop. The
client is configured as for any OpenAI- or Anthropic-compatible provider and nothing else: no tool, no prompt, no
agent of its own.

## 2. Where it runs

`weft composite [port]` (okay-weft `run` module, `weft.app.Composite`; default port 8095): a front in front of the
okay-mlx gateway (`WEFT_COMPOSITE_URL`, default http://127.0.0.1:8090) that the loop already calls. The loop lives
in okay-weft (`weft.graph.loop`); okay-mlx stays a gateway of models. The composite's model id is `okay/composite`
(any other id asked is passed through as it is); the model behind it `WEFT_COMPOSITE_MODEL` (Qwen4).

## 3. A turn

A request is a CANDIDATE when its last message is the user's (not a tool result: a turn in the middle of the agent's
own work is never taken) and either it offers tools (an agent's main turn) or it has no system message (a plain
chat). A request with a system message and no tools — an agent's side request: a title, a summary — is never a
candidate (opencode asks a title of the very task text).

A candidate is ROUTED by two questions to the model behind, each a short system prompt with the user's text and one
word under the gateway's options grammar (its prefix cached):
1. `yes` / `no`: does doing what the message asks need the agent's tools — to read, create, change, save, run or show
   a file, a script, a command, a test, a repository — even when what it should produce is computed? `yes`: `pass`.
2. `solve` / `pass`: is it a self-contained task with an exact answer computable from data given in the message (a
   number, a quantity, a count, a value from a table given, a program's output given its code, a logic puzzle's
   choice among the names or options it lists)? Anything else — code to write or explain, a conversation — `pass`.
Asked apart, each is one plain distinction: a message to create fib.txt with Fibonacci numbers needs tools. The
two, on okay-orchestra's router/cases.tsv (20 tasks, 15 coding, workspace and chat messages): the first `no` on all
20 tasks and `yes` on all 12 messages that need files; the second right on all but one (a logic puzzle, `pass` on
some runs: a miss is safe, the model behind answers it).

`solve`: the loop runs on the user's text (`LoopDoor.solve`, waited for to the end). Its answer becomes the turn's
assistant message: the answer on its first line, then why (`because`), proved by a solver or by a model check, said
so. A refusal (`exited`) becomes the message "could not be proved", with the reason: never a guess.
`pass` (and any error of the router): the request goes to the gateway as it came, its response back as it comes
(streamed bytes, its headers' content type), the model id replaced by the one behind.

While the loop runs a streaming client gets the response head at once and an SSE comment every 10 s (it sees a live
stream, not a timeout); the answer comes as one content delta, then the finish and `[DONE]`.

## 4. The APIs

1. OpenAI Chat Completions (`/v1/chat/completions`): opencode, okay-agent, most agents.
2. Anthropic Messages (`/v1/messages`): Claude Code (`ANTHROPIC_BASE_URL`). The same turn; the answer as Anthropic's
   events (`message_start`, a text block, `message_stop`). Claude Code puts its environment as a `system` message
   after the user's: the turn is the last message that is not a system one.
3. OpenAI Responses (`/v1/responses`): codex (it speaks no other wire since `wire_api = "chat"` was removed). The
   request is translated to chat completions (`instructions` and `developer` a system message, `function_call` /
   `function_call_output` items tool calls and tool messages, a `custom` tool such as `apply_patch` a function of one
   `input` string, reasoning items, tool namespaces and hosted tools dropped); the gateway's answer, not streamed, is
   translated back to output items and, for a stream, the events `response.created`, `response.output_item.added` /
   `.done`, `response.output_text.delta`, `response.completed`, with keep-alive comments while it is computed.
4. `/v1/models`: `okay/composite` and the gateway's own.

## 5. Done when

- The 13 L2 tasks through opencode's DEFAULT agent, okay-agent, Claude Code and codex, each pointed at `okay/composite`
  with nothing else configured: right 12/13 or better in each.
- Coding work is not hurt: a coding task in each agent is passed through (no `solve`), its result as with the model
  behind; the router's `solve` on none of a set of coding/workspace prompts.

## 6. Not claimed

The router is the model's choice: it can take a message that needs tools for a task, or miss a task. The
loop's own limits stay (specs/loop.md). A turn after the loop answered is the agent's again: a follow-up that needs
the loop must be a task of its own.
