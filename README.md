# pi-agent-ocaml

An OCaml port of the core ideas in
[`@earendil-works/pi-agent-core`](https://github.com/earendil-works/pi/tree/main/packages/agent),
built on [Eio](https://github.com/ocaml-multicore/eio) with Jane Street's
[Core](https://github.com/janestreet/core) as the standard library. The code
follows Jane Street conventions and is formatted with the `janestreet`
ocamlformat profile.

It is a small, readable agent runtime rather than a full product:

- a typed transcript (`system`, `user`, `assistant`, `toolResult`, plus custom messages)
- a streaming assistant protocol (`Assistant_start` → `Text_delta` → `Toolcall_end` → `Assistant_done`)
- a turn loop with tool execution, hooks, steering, follow-up queues, and early termination
- sequential and parallel tool execution with Eio fibers
- a stateful `Agent` wrapper with event subscription, queueing, and cooperative abort
- an OpenAI-compatible streaming provider
- filesystem/shell tools (`read_file`, `write_file`, `bash`)
- `mlx_native`: an OCaml binding to Apple MLX with local Qwen3 models —
  embeddings, reranking, and generation fully on-device (Apple Silicon)
- `duckdb_native`: an OCaml binding to the DuckDB C API (user-facing
  surface) — in-memory or file-backed SQL with typed values, prepared
  statements, and eager materialized results
- 108 tests: 15 agent-runtime, 83 TUI, and 10 baymax tests, plus the
  `mlx_native` regression suites (tokenizer reference 45/45, hub, 4-bit,
  batch, generate) and the `duckdb_native` regression suite
- `Core` throughout, with Eio for I/O and concurrency

## Quick start

Configuration is read from the environment and, as a fallback, from a `.env`
file in the working directory (real environment variables win):

```sh
# .env
API_KEY=sk-...
MODEL=gpt-4.1-mini
# optional; an API root or a full .../chat/completions URL:
BASE_URL=https://api.openai.com/v1
# optional; enables the `web_search` tool (Tavily):
TAVILY_API_KEY=tvly-...
```

(`OPENAI_API_KEY`, `PI_MODEL` and `OPENAI_BASE_URL` are also accepted.)

```sh
dune build
dune runtest
dune fmt          # janestreet ocamlformat profile
dune exec bin/baymax.exe     # full-screen personal agent chat (needs a TTY)
dune exec bin/qwen.exe       # mlx_native CLI: local Qwen3 embed/rerank/generate
```

## Project layout

```
.
├── .ocamlformat          # profile = janestreet
├── dune-project          # six dune packages: agent_core, agent_llm, agent_tui, baymax, mlx_native, duckdb_native
├── agent_core/           # fundamental agent building blocks
│   ├── dune              # include_subdirs unqualified pulls in builtin_tool/
│   ├── types.ml          # transcript, tools, stream protocol, events
│   ├── json_schema.ml    # small JSON Schema validator for tool arguments
│   ├── schema.ml         # JSON Schema builders used by tool definitions
│   ├── agent.ml          # the loop + stateful Agent
│   ├── builtin_tools.ml  # assembles the default tool set
│   └── builtin_tool/     # one file per tool
│       ├── tool_helpers.ml  # shared arg access + path resolution
│       ├── read_file.ml
│       ├── write_file.ml
│       └── bash.ml
├── agent_llm/            # connects LLMs to the agent (depends on agent_core)
│   ├── dune
│   ├── dotenv.ml         # minimal .env loader (KEY=VALUE, comments, quotes)
│   └── openai.ml         # streaming Chat Completions provider
├── agent_tui/            # OCaml port of pi's terminal UI
│   ├── dune              # core, eio, eio.unix, cstruct, uucp, uuseg
│   ├── terminal.ml       # raw terminal: altscreen-free, cursor/style writes
│   ├── virtual_terminal.ml  # in-memory terminal for tests
│   ├── tui.ml            # the Tui app: render loop, focus, input listeners
│   ├── tui_alt_screen.ml # alt-screen TUI subclass (1049/2026, sync output)
│   ├── component.ml      # base component class + container
│   ├── layout.ml         # explicit layout tree + scroll + per-line compositing
│   ├── scroll_view.ml    # scroll state (follow-end, clamping, paging)
│   ├── theme.ml          # truecolor palette + ANSI-safe line painting
│   ├── markdown.ml       # markdown renderer (incl. GFM tables) + component
│   ├── bordered.ml       # rounded box with optional title around a child
│   ├── sidebar.ml        # right rail: title, context, session, tools
│   ├── composer.ml       # input box with accent prompt and footer slots
│   ├── message_panel.ml  # left-rail, raised background for transcript blocks
│   ├── status_bar.ml     # readiness, context usage, cost, and key hints
│   └── ...               # text, truncated_text, box, spacer, loader,
│                          # select_list, input, editor, keybindings, keys, ...
├── baymax/               # the baymax app package
│   ├── dune              # include_subdirs unqualified pulls in tool/
│   ├── config.ml         # env/.env → model + stream_fn
│   ├── fmt.ml            # styling aliases + duration/home formatting
│   ├── palette_view.ml   # command palette: filter input + select list
│   ├── transcript.ml     # streaming transcript view over agent events
│   ├── app.ml            # composition root: components, layout, run loop
│   └── tool/             # app-level tools
│       └── web_search.ml # Tavily web search (registered when a key is set)
├── mlx_native/           # OCaml binding to Apple MLX + local Qwen3 models
│   ├── mlx/              # MLX C++ shim (the only file including MLX headers) + binding
│   ├── hub/              # Hugging Face snapshot lookup/download
│   ├── tokenizer/        # GPT-2-style BPE tokenizer (HF tokenizer.json compatible)
│   ├── qwen/             # Qwen3 transformer core + embed/rerank/generate tasks
│   └── README.md         # details, CLI usage, environment variables
├── duckdb_native/        # OCaml binding to the DuckDB C API (user-facing surface)
│   └── duckdb/           # Duckdb module: database/connection/statement/result
│                         # + duckdb_stubs.c (the only file calling DuckDB C)
├── bin/
│   ├── baymax.ml         # bootstrap entry: starts Baymax.App.run
│   └── qwen.ml           # CLI for the mlx_native Qwen3 tasks (embed/rerank/generate)
└── test/
    ├── test_agent.ml     # Alcotest suite (15 tests)
    ├── baymax/test_baymax.ml  # Alcotest suite for the baymax package (10 tests)
    ├── agent_tui/test_tui.ml   # Alcotest suite for the agent_tui package (83 tests)
    ├── mlx_native/       # mlx_native regression suites (tokenizer reference, quant, batch, generate, ...)
    └── duckdb_native/    # duckdb_native regression suite (values, prepared statements, lifecycle, file DB)
```

## agent_tui

`agent_tui/` is a port of the core of
[`@earendil-works/pi`'s `tui` package](https://github.com/earendil-works/pi/tree/main/packages/tui/src)
to OCaml objects + Eio. It is the same architecture, translated:

- **`Tui.tui`** owns the render loop (60ms interval by default, diff-free full
  repaint), a component tree, a focus target, and raw-mode stdin. Components
  call `request_render`; input listeners can `Consume`/`Rewrite`/`Continue`
  key sequences before the focused component sees them.
- **`Component.component`** is the base class (`render`, `height`, `handles_input`,
  `handle_input`, ...). Containers (`Component.container`, `Tui.tui`, `Box.box`)
  accept any subclass via `add_child`.
- **Widgets**: `Text`, `Truncated_text`, `Box`, `Spacer`, `Loader`, `Select_list`,
  `Input`, `Editor` (multi-line, word wrap, scrolling, visual-column movement).
- **Rendering model**: components return styled strings; `Tui` prefixes the
  cursor line with `\x1b_pi:c\x07` and post-processes it into a real terminal
  cursor move, so components never position the cursor themselves.
- **Input**: `Keys` parses legacy escape sequences; `Keybindings` matches raw
  sequences against named bindings (backspace, ctrl+left, ...). The Kitty
  keyboard protocol and click handling are out of scope for now; SGR and
  legacy X10 mouse reports are buffered and the wheel scrolls the primary
  viewport.

**Alt-screen stack** (used by the `baymax` app):

- **`Tui_alt_screen.tui_alt_screen`** subclasses `Tui.tui` and swaps the
  inline renderer for a fixed-viewport one: enter/exit writes the 1049
  alt-screen, autowrap-off, SGR mouse tracking (1000/1006), and
  synced-output (2026) sequences; each frame
  diffs against the previous screen and rewrites only changed rows.
- **`Layout.tree`** is an explicit layout tree (`Leaf` / `Vstack` /
  `Scroll`). `Layout.render_layout_frame` measures children, allocates
  stack sizes (grow/shrink weighted, like flexbox), translates scroll
  children by their scroll offset, and composites styled lines with
  clipping. Visibility closures are evaluated per frame.
- **`Scroll_view.scroll_view`** is pure scroll state: follow-end, clamping,
  and `scroll_by`/`scroll_to` semantics ported from upstream. The alt-screen
  TUI binds pageUp/pageDown/ctrl+home/ctrl+end and the mouse wheel (SGR and
  legacy X10 encodings, 3 lines per notch) to the primary scroll view.
- **`Markdown.markdown_text`** renders a CommonMark subset (headings, fenced
  code, lists, quotes, rules, bold/italic/inline code/links) plus GFM tables
  (box borders, header rule, per-column alignment, escaped pipes, inline
  code, and a narrow-width fallback) with word wrapping and a per-width
  render cache.
- **`Bordered.bordered`** draws a rounded box (with optional title) around
  any component.
- **`Theme`** is the shared truecolor palette (Tokyo Night-style dark
  blue-gray with orange, blue, and pink accents) plus `paint_line`, which
  re-opens a base style after every SGR reset so a painted row never falls
  back to the terminal's own colors. `Tui_alt_screen` applies
  `Theme.default_style` to every row by default.
- **`Sidebar.sidebar`** is the right rail: conversation title, context
  tokens/percent/cost, session time, tools, workspace, and version, all read
  from a live data closure each render.
- **`Composer.composer`** is the input box: a borderless panel with an accent
  prompt, configurable inner padding (`padding_x` around the prompt and text,
  `padding_right` extra inset on the trailing edge, `padding_y` blank rows
  above and below), an embedded child component (usually the `Editor`), a
  footer line inside the block for key hints and the active model, and
  `margin_bottom` rows below the block painted with `margin_style`.
- **`Message_panel.message_panel`** gives transcript blocks a colored left
  rail and a raised background (plus a styleable bottom gap), used for user
  prompts, assistant replies, and error messages.
- **`Status_bar.status_bar`** is a full-width filled bar: readiness, token
  usage, and cost on the left; key hints on the right. It shrinks
  gracefully on narrow widths (not currently used by the baymax app).

## baymax

The `baymax` package is the personal agent: an opencode-style full-screen chat
client over the same
`Agent` runtime (`bin/baymax.ml` is a bootstrap entry that starts it):

```
┌ transcript (scrollable, markdown) ──┐  ┌ session title ──────┐
│ ▌ user prompt                       │  │ Context             │
│ ▌ assistant reply + GFM tables      │  │  32.0K   25%  $0.05 │
│ ✓ tool rows                         │  │ Session   1m 03s    │
│                                     │  │ Tools               │
│                                     │  │  ● read_file        │
│                                     │  │ Workspace           │
│                                     │  │  ~/code/ocaml/pi    │
❯ input editor                        │  └─────────────────────┘
  BUILD · enter send        model name│
└─────────────────────────────────────┘
```

The left column is painted on a slightly lighter background than the rest
of the terminal (`Theme.panel_alt_style`), which sets it apart from the sidebar;
the gap between the two columns keeps the default background and acts as
a divider.

- streaming markdown rendering of assistant replies, including GFM tables
- the `Thinking…` loader remains after a turn as a static `✻ Thought (Xs)`
  record above the composer until the next message
- thought blocks keep their streamed reasoning text in the transcript,
  under a `✻ Thought (duration)` header
- the builtin tools (`read_file`, `write_file`, `bash`) plus `web_search`
  (when `TAVILY_API_KEY` is set) rendered as pending/ok/error rows
- a right sidebar with live context tokens, percent, cost, session time,
  tools, and workspace (real runtime data from assistant `usage`)
- `Ctrl+P` command palette (`/help`, `/clear`, `/quit`) — scrollback via
  mouse wheel and pageUp/pageDown/ctrl+home/ctrl+end
- `Esc` aborts a running turn: the task is marked aborted at once and the
  composer is ready for the next message
- errors and aborts rendered in place (red), Ctrl+C exits

It is a thin composition: an `Hstack` of the chat column and a 42-column
sidebar. The chat column is a fixed `Layout.Vstack`
(`Scroll[transcript]` + loader + palette + composer) whose entries'
visibility is driven by `ref` flags, plus an `Agent.subscribe` handler
that appends components to the transcript container.

Differences from the TypeScript original, by design:

- keybindings are OCaml values, not user-rebindable objects;
- word wrapping uses `uuseg` grapheme segmentation (no `Intl.Segmenter`);
- Unicode width uses `Uucp` properties; "visual columns" are bytes, not UTF-16
  code units;
- no kitty images yet (mouse wheel scrolling is supported; click handling
  is not).

## mlx_native

`mlx_native/` is a self-contained local-model stack: an OCaml binding to
Apple [MLX](https://github.com/ml-explore/mlx) plus the Qwen3 model family
running fully on-device via Metal — no Python and no Rust at runtime, just
OCaml and C++. It ships four unwrapped libraries:

- **`Mlx`** — arrays with custom ops bridging to `mx::array` (bf16/fp32/fp16,
  matmul, softmax, RMSNorm, RoPE, SDPA, safetensors I/O, 4-bit
  quantized matmul). All MLX C++ includes are confined to
  `mlx_native/mlx/mlx_shim.cpp`; OCaml code only uses the `Mlx` module.
- **`Tokenizer`** — GPT-2-style BPE with byte-level fallback, NFC
  normalization, HF `tokenizer.json` compatible (verified 45/45 against a
  Python-generated reference suite).
- **`Hub`** — Hugging Face snapshot lookup/download into `~/.cache/mlx-native`.
- **`Qwen`** — the Qwen3 dense transformer (GQA with q/k norms, pre-norm
  RMSNorm, RoPE, SwiGLU) with three tasks: `embed`/`embed_batch`
  (Qwen3-Embedding-0.6B, last-token pooling), `rerank`/`rerank_batch`
  (Qwen3-Reranker-0.6B), and `generate` (Qwen3-0.6B with KV cache, greedy or
  top-k/top-p sampling, streaming). 4-bit DWQ checkpoints are supported via
  `--4bit`.

Prerequisites: Apple Silicon, MLX 0.32.5+ installed via Homebrew
(`MLX_PREFIX`, default `/opt/homebrew`). The `dune exec bin/qwen.exe` CLI
exposes embed/rerank/generate/demo; weights resolve from the local HF cache
or download on first use. Details, flags, and environment variables are in
[`mlx_native/README.md`](mlx_native/README.md).

## duckdb_native

`duckdb_native/` is a thin OCaml binding to the DuckDB C API, covering the
user-facing surface only: databases (in-memory or file), connections,
one-shot queries, prepared statements with binding, and eagerly
materialized results. It ships one unwrapped library, `Duckdb`.

- typed values: `Null`, `Bool`, `Int` (all int-family widths), `Float`
  (DOUBLE), `Text` (VARCHAR), `Blob` (BLOB)
- fallback types (DATE, TIMESTAMP/TZ, TIME, INTERVAL, DECIMAL, HUGEINT,
  UUID, ENUM) come back as `Text` via DuckDB's own varchar rendering
- unsupported nested types (LIST, STRUCT, MAP, ARRAY, UNION, ...) raise
  `Duckdb.Error` advising a SQL `CAST` to VARCHAR
- prepared statements: `prepare` / `bind` / `execute` / `clear_bindings`,
  with `rows_changed` for DML results

Prerequisites: DuckDB 2.0+ installed via Homebrew (`DUCKDB_PREFIX`,
default `/opt/homebrew/opt/duckdb`). Usage examples and the type-mapping
table are in [`duckdb_native/README.md`](duckdb_native/README.md).

## The mental model

The port keeps pi's two most important boundaries:

```
AgentMessage[] ──transform_context──▶ AgentMessage[]
              ──convert_to_llm─────▶ LLM messages ──stream_fn──▶ provider
```

1. **`message`** is the flexible transcript type. It can hold app-specific
   `Custom` messages. `convert_to_llm` filters or rewrites them.
2. **`stream_fn`** is the only provider-facing interface. It receives an
   `llm_context` (messages + tools) and pushes `assistant_event`s through a
   callback. It must never raise: failures are returned as an assistant message
   with `stop_reason = Error` or `Aborted`.
3. **The loop** owns turn scheduling, tool execution, and event emission.
4. **`Agent`** owns mutable state, listeners, and the steering/follow-up queues.

### TypeScript → OCaml mapping

| pi-agent-core | this project |
| --- | --- |
| `AgentMessage` union | `Types.message` variant |
| `AssistantMessage` | `Types.assistant_message` |
| `AgentTool` | `Types.tool` |
| `StreamFn` | `Types.stream_fn` |
| `AgentEvent` | `Types.agent_event` |
| `AssistantMessageEvent` | `Types.assistant_event` |
| `agentLoop()` / `agentLoopContinue()` | `Agent.run_agent_loop` / `run_agent_loop_continue` |
| `class Agent` | `Agent.t` + functions |
| `AbortSignal` | `Types.abort` (cooperative flag) |
| `Array` append / `Set` | lists / `Hashtbl` |
| `Promise.all` for tools | `Eio.Fiber.all` + `Eio.Promise` |

OCaml variants replace declaration merging for custom messages. Add a case to
`Types.message` or use the existing `Custom of { kind; payload; timestamp }`
escape hatch.

## A minimal agent

```ocaml
open Core
open Agent_core
open Types
open Agent_llm

let model =
  { default_model with
    model_id = "gpt-4.1-mini";
    model_name = "GPT-4.1 mini";
    provider = "openai";
    api = "openai";
    base_url = "https://api.openai.com/v1"
  }
;;

let () =
  Eio_main.run
  @@ fun env ->
  let stream_fn = Openai.create ~env () in
  let agent =
    Agent.create
      ~system_prompt:"You are a concise coding agent."
      ~model
      ~tools:(Builtin_tools.create ~env ())
      ~stream_fn
      ()
  in
  let unsubscribe =
    Agent.subscribe agent (function
      | Message_update { assistant_event = Text_delta { delta; _ }; _ } ->
        Out_channel.output_string stdout delta;
        Out_channel.flush stdout
      | Tool_execution_start { tool_name; args; _ } ->
        Printf.printf "\n[tool] %s %s\n%!" tool_name (Yojson.Safe.to_string args)
      | Message_end (Assistant message) ->
        Out_channel.newline stdout;
        ignore message
      | _ -> ())
  in
  Agent.prompt agent "List the files in this directory.";
  unsubscribe ()
;;
```

`Openai.create` defaults `~api_key` to `Sys.getenv "OPENAI_API_KEY"`.
The `Agent` can also supply a key per run via `~api_key` or `~get_api_key`;
the provider prefers the per-run value when present. The demo CLI resolves
`API_KEY` / `BASE_URL` / `MODEL` from the environment with a `.env` fallback
(see `Dotenv`).

## Defining a tool

A tool is a JSON Schema plus a function:

```ocaml
open Core
open Agent_core
open Types

let word_count =
  make_tool ~name:"word_count" ~label:"Word count"
    ~description:"Count the words in a UTF-8 file."
    ~parameters:
      (Schema.obj ~required:[ "path" ] [ "path", Schema.str ~description:"File path" () ])
    (fun context ->
      let path =
        match context.args with
        | `Assoc fields -> (
          match List.Assoc.find ~equal:String.equal fields "path" with
          | Some (`String path) -> path
          | _ -> raise_s [%message "path must be a string"])
        | _ -> raise_s [%message "arguments must be an object"]
      in
      let content = In_channel.read_all path in
      let words =
        String.split ~on:' ' content
        |> List.filter ~f:(fun word -> not (String.is_empty (String.strip word)))
        |> List.length
      in
      tool_textf ~details:(`Assoc [ "words", `Int words ]) "%d words" words)
;;
```

Tools can:

- return `tool_text`, `tool_textf`, or construct `tool_result` directly;
- set `~is_error:true` without throwing;
- set `~terminate:true` to stop the loop when **every** result in the batch does;
- stream progress by calling `context.on_update` with a partial `tool_result`;
- block in Eio (`Eio.Time.sleep`, `Eio.Process.spawn`, HTTP, ...);
- throw on failure — the loop converts the exception into an error tool result.

Argument validation happens before `execute`. The bundled validator supports
`type`, `required`, `properties`, `additionalProperties`, `items`, `enum`,
`const`, numeric bounds, string lengths, `allOf`, and `anyOf`. It is intentionally
small; swap in a full JSON Schema library if you need one.

Per-tool `execution_mode`:

```ocaml
make_tool ~execution_mode:Sequential ...  (* forces the whole batch sequential *)
```

## Event flow

A text-only prompt:

```
agent_start
turn_start
message_start/end   user
message_start       assistant
message_update ...  text deltas
message_end         assistant
turn_end
agent_end
```

A tool-using prompt:

```
...
message_end         assistant (contains tool calls)
tool_execution_start
tool_execution_end
message_start/end   toolResult
turn_start          next turn
message_start/end   assistant
turn_end
agent_end
```

Notes:

- `message_update` is emitted only for assistant messages.
- `agent_end` is the last event; Awaiting subscribers in OCaml is synchronous
  because listeners are plain functions.
- `Agent.subscribe` returns an unsubscribe function.
- `Agent.is_streaming`, `Agent.streaming_message`, and
  `Agent.pending_tool_calls` are updated before listeners run.

## Hooks

```ocaml
let agent =
  Agent.create ~model ~stream_fn
    ~before_tool_call:(fun context _signal ->
      if String.equal context.bt_call.name "bash"
      then
        Some
          { block = true
          ; block_reason = Some "bash is disabled"
          ; block_terminate = false
          }
      else None)
    ~after_tool_call:(fun context _signal ->
      if context.at_is_error then None
      else
        Some { u_content = None;
               u_details = Some (`Assoc [ ("audited", `Bool true) ]);
               u_structured_content = None;
               u_is_error = None;
               u_terminate = None })
    ~finish_turn:(fun _turn _signal ->
      (* End the run after the first completed turn. *)
      Some End)
    ()
```

`finish_turn` mirrors pi's decisions:

- `Some End` — stop after `turn_end`.
- `Some Continue` — make sure one more provider request happens.
- `None` — normal scheduling.

The low-level loop also accepts `transform_context` (prune/compact/inject before
conversion) and `convert_to_llm` (drop UI-only messages).

## Steering and follow-up queues

```ocaml
Agent.steer agent (user "Stop and do this instead.");
Agent.follow_up agent (user "After you finish, write a summary.");
Agent.prompt agent "Start the task.";

Agent.clear_steering_queue agent;
Agent.clear_follow_up_queue agent;
Agent.clear_all_queues agent
```

Queue modes:

- `One_at_a_time` (default): inject one queued message per drain point.
- `All`: inject every queued message at once.

Set them with `~steering_mode` / `~follow_up_mode` at creation, or
`Agent.set_steering_mode` / `Agent.set_follow_up_mode`.

Steering is polled after a turn's tool results. Follow-up is polled only when
the agent would otherwise stop. This is the same two-queue design as pi.

## Low-level API

If you do not want the stateful wrapper:

```ocaml
let config : loop_config = {
  model;
  stream_fn;
  stream_options = default_stream_options;
  convert_to_llm = default_convert_to_llm;
  transform_context = None;
  before_tool_call = None;
  after_tool_call = None;
  finish_turn = None;
  get_steering_messages = None;
  get_follow_up_messages = None;
  tool_execution = Parallel;
  max_turns = 100;
}

let signal = create_abort () in
let context = { messages = []; tools = [] } in
let messages =
  run_agent_loop ~config ~context ~signal
    ~emit:(fun event -> ignore event)
    [ user "Hello" ]
in
ignore messages
```

`run_agent_loop_continue` resumes from the existing transcript (the tail must not
be an assistant message).

## Adding a provider

A provider is just a function. The Anthropic Messages API, for example, can be
implemented by translating the transcript, sending an SSE request, and emitting
the same events:

```ocaml
let my_provider ~env : stream_fn =
  fun model context options emit ->
    (* 1. convert context.messages to the provider wire format
       2. stream the response
       3. emit Assistant_start / Text_start / Text_delta / ...
       4. return the final assistant_message
       Never raise: encode failures as stop_reason = Error/Aborted. *)
    raise_s [%message "implement me"]
```

The OpenAI provider in `agent_llm/openai.ml` is a complete reference (~500 lines,
including SSE parsing, tool-call accumulation, usage mapping, and TLS setup).
The test suite contains a small scripted provider (`Scripted` in
`test/test_agent.ml`) that shows the smallest possible implementation.

## Style and toolchain

The project is intentionally idiomatic Jane Street OCaml:

- every module opens `Core`; list, option, and hashtable code uses Core's
  labeled APIs (`List.map ~f`, `Option.value`, `Hashtbl.create (module String)`)
- Core makes the polymorphic comparison operators int-only; use
  `String.equal`, derived `equal_<type>` functions, or `Float.( < )` instead
- escaping errors use `raise_s [%message ...]` from `ppx_jane`; tool failures
  stay inside the tool-result protocol
- Eio supplies all I/O and concurrency; the loop runs in the caller's fiber and
  forks fibers only for parallel tool calls
- `.ocamlformat` pins `profile = janestreet`; run `dune fmt` before committing

Dependencies (plus a recent OCaml/dune toolchain; `mlx_native` additionally
needs Apple Silicon + MLX 0.32.5+ via Homebrew, and `duckdb_native` needs
DuckDB 2.0+ via Homebrew):

```sh
opam install core core_unix eio eio_main cohttp-eio tls-eio ca-certs \
  mirage-crypto-rng uri cstruct mtime uucp uunf uuseg uutf yojson \
  alcotest ppx_jane ocamlformat
```

## Design notes and differences from pi

These are deliberate scope choices, not accidents:

- **Tool declarations live on the request context** (`llm_context.tools`) rather
  than in system messages with add/remove patches. This is simpler and works
  across providers. Dynamic tool-loadout announcements are future work.
- **`prepareRequest` / `prepareNextTurn` are not implemented.**
  `finishTurn` decisions are supported.
- **Abort is cooperative.** `Types.abort` is a flag checked by providers and
  tools; it is not an Eio cancellation context. The loop still checks it between
  tool calls and stream chunks.
- **JSON Schema validation is a subset**, not a full implementation.
- **Costs are not computed.** Token usage is tracked; `cost_usd` is zero.
- **No MCP, codemode, proxy, session persistence, or retries yet.** Those are
  natural next modules.

The loop is intentionally synchronous inside an Eio fiber. Parallel tool calls
are the only place where fibers are forked. This keeps event ordering easy to
reason about: `tool_execution_end` follows completion order, while persisted
tool-result messages remain in assistant source order, matching pi.

## Next steps

1. **Session persistence** — serialize `agent.messages` to JSONL/SQLite and
   reload it on startup.
2. **Anthropic provider** — reuse `stream_fn`; map thinking blocks and tool use.
3. **Context compaction** — implement `transform_context` with token estimates.
4. **MCP** — wrap MCP tools as `Types.tool` values.
5. **Retries/backoff** — wrap `stream_fn`; keep the no-raise contract.
6. **Cancellation** — replace the flag with `Eio.Switch` cancellation plus an
   `abort` adapter.
7. **More tools** — `edit_file`, `glob`, `grep`, `apply_patch`.

## License

MIT (same as pi).
