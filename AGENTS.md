# AGENTS.md — project conventions for pi (baymax)

An OCaml port of `@earendil-works/pi-agent-core` (agent runtime + TUI), and
the `baymax` app package, a smart personal agent. Follow these rules in every
change.

## Packages

Six dune packages (declared in `dune-project`), one directory each:

```
agent_core/   fundamental agent building: Types, Agent (loop + state),
              Schema, Json_schema, Builtin_tools (aggregating the one
              file per tool in builtin_tool/)
agent_llm/    connects LLMs to the agent: Openai (stream_fn provider),
              Dotenv; depends on agent_core
agent_tui/     the terminal UI: Component, Tui, Layout, Editor, Markdown,
               ...; depends on neither agent package
baymax/       the app: Config (env/.env → provider), Fmt (styling +
              formatting), Palette_view, Transcript (streaming view over
              agent events), App (composition root + run loop), and
              tool/ (app-level tools: Web_search); depends on agent_core,
              agent_llm, and agent_tui
mlx_native/   OCaml native binding to Apple MLX + local Qwen3 models:
              Mlx (C++ shim + binding), Hub (HF snapshot lookup/download),
              Tokenizer (BPE), Qwen (transformer + embed/rerank/generate);
              Apple Silicon only, MLX 0.32.5+ via Homebrew (`MLX_PREFIX`)
duckdb_native/ OCaml binding to the DuckDB C API (user-facing surface
              only): Duckdb (database/connection/statement/result over
              the modern non-deprecated DuckDB 2.x API); DuckDB 2.0+
              via Homebrew (`DUCKDB_PREFIX`)
bin/          executables: baymax.ml is only a bootstrap entry calling
              Baymax.App.run; qwen.ml is the mlx_native CLI
```

- `agent_core`, `agent_llm`, and `baymax` are wrapped libraries:
  consumers use `open Agent_core` / `open Agent_llm` / `open Baymax`
  (module `Types` is `Agent_core.Types`).
- `agent_tui` is `(wrapped false)`: its modules (`Tui`, `Component`, `Utils`, ...)
  are top-level and need no `open`.
- `mlx_native` ships four unwrapped libraries (`Mlx`, `Hub`, `Tokenizer`,
  `Qwen`); every module is an `xx.ml`/`xx.mli` pair, and all MLX C++
  includes stay confined to `mlx_native/mlx/mlx_shim.cpp` — OCaml code
  only uses the `Mlx` module. Runtime dependencies stay pure OCaml/C++
  (no Python, no Rust). See `mlx_native/README.md`.
- `duckdb_native` ships one unwrapped library (`Duckdb`); all DuckDB C
  calls stay confined to `duckdb_native/duckdb/duckdb_stubs.c` — OCaml
  code only uses the `Duckdb` module. It binds only the modern
  non-deprecated DuckDB 2.x C API (chunk/vector + value interfaces);
  deprecated per-cell accessors are never used. See
  `duckdb_native/README.md`.

## Commands

```sh
dune build            # compile
dune runtest          # all suites (agent + agent_tui + baymax + mlx_native
                      # + duckdb_native)
dune fmt              # MUST be clean before finishing; profile = janestreet
dune exec bin/baymax.exe   # the app (needs a TTY)
dune exec bin/qwen.exe     # the mlx_native CLI (Apple Silicon + MLX)
```

`dune fmt` uses the `janestreet` ocamlformat profile pinned in `.ocamlformat`.
Never hand-format; run `dune fmt`.

## Style: Jane Street OCaml

- `open Core` at the top of every module; **Core is the standard library**.
  Prefer `Core.String`, `Core.List`, `Core.Option`, `Core.Hashtbl` over stdlib.
- Labeled arguments everywhere Core offers them: `List.map ~f:`,
  `Option.value ~default:`, `Hashtbl.set ~key: ~data:`,
  `Hashtbl.create (module String)`, `List.Assoc.find ~equal:String.equal`.
- Core makes polymorphic comparison operators int-only. Use
  `String.equal`, `Float.( < )`, `Int.equal`, derived `equal_*` functions
  (e.g. `equal_stop_reason`), or explicit compare functions. Never `a = b`
  on strings/floats, never `==`/`!=` on structures.
- Errors:
  - Escaping / programmer errors: `raise_s [%message "..." (x : ty)]`
    (ppx_jane, enabled in every dune stanza).
  - Tool failures: stay inside the tool-result protocol
    (`tool_text ~is_error:true`), never raise out of `execute`.
  - Providers (`stream_fn`): **must never raise**; encode failures as an
    assistant message with `stop_reason = Error` or `Aborted`.
- Do not write comments in code.
- Do not leave useless or dead code: when a change makes a binding or
  branch obsolete, delete it in the same change. Exception: `agent_tui`'s
  ported public API surface (modules, methods, and setters kept for
  upstream pi-agent-core parity, e.g. `style.ml` or test-only components)
  is deliberate, not dead code.
- Prefer explicit type annotations on public `let`s and object methods when
  they aid readability; OCaml infers the rest.

## Concurrency and IO: Eio, direct style

- All I/O and concurrency goes through **Eio, direct style** — no
  `In_channel`/`Out_channel`, no `Unix`, no lwt/async, no threads.
- File IO: `Eio.Path.load` / `Eio.Path.save` / `Eio.Path.read_dir` with
  `Eio.Stdenv.fs` / `Eio.Stdenv.cwd` (see `agent_core/builtin_tools.ml`).
- Processes: `Eio.Process.spawn` + `Eio.Process.await` inside
  `Eio.Switch.run` (see the `bash` tool).
- The agent loop is synchronous inside the caller's fiber; fork fibers only
  for parallel tool calls (`Eio.Fiber.all`, `Eio.Promise`). Event ordering
  matters: `tool_execution_end` follows completion order while persisted
  tool results keep assistant source order.
- Blocking sleep/clock: `Eio.Time.Mono.sleep mono_clock` — always thread
  the clock/env in; never `Unix.sleep`.
- Abort is cooperative (`Types.abort` flag checked by providers/tools), not
  Eio cancellation.

## Architecture boundaries (keep them)

```
AgentMessage[] ──transform_context──▶ AgentMessage[]
               ──convert_to_llm─────▶ LLM messages ──stream_fn──▶ provider
```

- `Types.message` is the transcript type; custom app messages go through
  the `Custom of { kind; payload; timestamp }` escape hatch.
- `stream_fn` is the only provider-facing interface; adding a provider
  means writing one (see `agent_llm/openai.ml`, and `Scripted` in
  `test/test_agent.ml` for the minimal example).
- The loop (`Agent.run_agent_loop*`) owns turn scheduling and tool
  execution; `Agent.t` owns mutable state, listeners, and the
  steering/follow-up queues. Don't leak loop internals into UI code;
  UIs subscribe via `Agent.subscribe` and render `agent_event`s.
- Tools are `Types.tool` values: JSON Schema (`agent_core/schema.ml`) + an
  `execute : tool_context -> tool_result` function. Argument validation
  (`agent_core/json_schema.ml`) runs before `execute`.

## TUI rules (`agent_tui/`, the `baymax` package)

- Components subclass `Component.component` and implement
  `render : int -> string array`; `render` may return a cached array —
  callers treat it as read-only; drop caches in `invalidate`.
- Rendering model: components return styled strings and never position the
  cursor; the cursor line carries `Tui.cursor_marker` and `Tui` resolves it.
- Layout is the explicit tree in `agent_tui/layout.ml`:
  `Leaf` / `Vstack` / `Hstack` / `Scroll` with `Layout.opts`
  (`basis`/`grow`/`shrink`/`visible` closures). Visibility is decided per
  frame by closures over `ref` state — never rebuild the tree per update.
- Sizing: components only know height. In `Hstack`, children get width via
  `basis` (fixed) or `grow`/`shrink` weights; there is no intrinsic width.
- Inline TUI (`Tui.tui`) paints into scrollback; the alt-screen subclass
  (`Tui_alt_screen.tui_alt_screen`) paints a fixed viewport with row
  diffs. The baymax app uses the alt-screen stack exclusively.
- The alt-screen TUI renders **only on `request_render`**; anything that
  must tick (clocks, loaders) calls `request_render` from a fiber
  (`tui#fork_fiber`) or event handler.
- ANSI styling in the baymax app goes through the `Fmt` aliases in
  `baymax/fmt.ml` (`accent`/`dim`/`green`/`red`/`yellow`); measure text with
  `Utils.visible_width`, wrap/slice with the `Utils.*` helpers — never
  `String.length` on styled strings.
- `Keys.matches_key` / `Keybindings.matches` for input matching; new
  bindings belong in `agent_tui/keybindings.ml`, not ad-hoc byte compares.

## Testing

- Alcotest suites live in `test/` (agent runtime), `test/agent_tui/`, and
  `test/baymax/` (config, formatting, palette).
- mlx_native regression suites live in `test/mlx_native/` (tokenizer
  reference, unit, hub, quant, batch, generate, smoke) as plain `runtest`
  executables; model-dependent tests skip automatically when checkpoints
  are not cached locally.
- duckdb_native regression suite lives in `test/duckdb_native/` as a
  plain `runtest` executable; it runs entirely in-memory except for one
  temp-file database round-trip and needs a local DuckDB install.
- Agent tests use the `Scripted` provider (deterministic `stream_fn`) —
  never hit the network in tests.
- TUI tests use `Virtual_terminal` / component `render` against
  `string array`s; assert on rendered lines or `Utils.visible_width`,
  never on raw composited alt-screen output (it contains ANSI resets).
- Every new `Layout` node, component, or `Agent` feature needs a test in
  the matching suite; run `dune runtest` before finishing.
- When updating code, keep everything around it consistent in the same
  change: verify the affected behavior still works (`dune build` /
  `dune runtest`), fix anything the change broke, and update the related
  documentation (README, help text) so it never describes stale behavior.

## Things that are deliberately out of scope

No MCP, no session persistence, no retries/backoff, no Anthropic provider,
no context compaction yet (see README "Next steps"). If a task touches one
of those, confirm scope before building it.
