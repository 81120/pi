# duckdb_native

OCaml binding to the [DuckDB](https://duckdb.org/) C API, covering the
user-facing surface only: databases, connections, queries, prepared
statements, and eagerly materialized results.

All DuckDB C calls stay confined to `duckdb_native/duckdb/duckdb_stubs.c`;
OCaml code only uses the `Duckdb` module. The binding targets the modern,
non-deprecated DuckDB 2.x C API (chunk/vector and value interfaces) —
deprecated per-cell accessors (`duckdb_value_*`, `duckdb_row_count`,
`duckdb_result_value`) are never used.

## Layout

```
duckdb_native/duckdb/duckdb_stubs.c  the only file calling the DuckDB C API
duckdb_native/duckdb/duckdb.ml       OCaml API (unwrapped library: `Duckdb`)
duckdb_native/duckdb/duckdb.mli
test/duckdb_native/                  regression suite (plain runtest executable)
```

## Prerequisites

- DuckDB 2.0+ installed via Homebrew
  (headers at `$DUCKDB_PREFIX/include`, library at `$DUCKDB_PREFIX/lib`,
  default `DUCKDB_PREFIX=/opt/homebrew/opt/duckdb`)
- OCaml toolchain with dune, core, ppx_jane

## Build and test

From the repository root:

```sh
dune build
dune runtest          # includes test/duckdb_native
```

The suite runs entirely in-memory except for one temp-file database
round-trip.

## Usage

```ocaml
open Core

let () =
  let db = Duckdb.create_database () in          (* in-memory; ?path:"file.db" for a file *)
  let con = Duckdb.connect db in
  let r = Duckdb.query con ~sql:"SELECT 1 AS x, 'hi' AS s" in
  assert (Int.equal (Duckdb.row_count r) 1);
  let ok = Duckdb.equal_value (Duckdb.Int 1) (Duckdb.get r ~row:0 ~col:0) in
  assert ok;
  let ins = Duckdb.prepare con ~sql:"INSERT INTO t VALUES (?, ?)" in
  Duckdb.bind ins ~params:[ Duckdb.Int 1; Duckdb.Text "alice" ];
  let r = Duckdb.execute ins in
  Printf.printf "rows changed: %d\n" r.rows_changed;
  Duckdb.close_statement ins;
  Duckdb.disconnect con;
  Duckdb.close_database db
;;
```

Values are compared with `Duckdb.equal_value` (derived from `[@@deriving
equal]`), not `=` — Core makes polymorphic comparison int-only.

### API surface

| Function | Purpose |
| --- | --- |
| `create_database ?path ()` | open an in-memory (`?path` absent) or file-backed database |
| `close_database` | close (idempotent; a `Gc` finaliser backstops leaks) |
| `connect` / `disconnect` | connection lifecycle (idempotent disconnect) |
| `query con ~sql` | one-shot query, result eagerly materialized |
| `prepare con ~sql` | prepared statement |
| `param_count` / `clear_bindings` / `bind ~params` / `execute` | statement binding and execution |
| `close_statement` | destroy the statement (idempotent; `Gc` finaliser backstop) |
| `row_count` / `column_count` / `get ~row ~col` / `get_row ~row` | access to a materialized `result` |

`result` is an immutable record:

```ocaml
type result =
  { columns : string array      (* column names *)
  ; data : value array array    (* row-major: data.(row).(col) *)
  ; rows_changed : int          (* DuckDB's rows-changed count for DML *)
  }
```

### Type mapping

| DuckDB type | `Duckdb.value` |
| --- | --- |
| NULL | `Null` |
| BOOLEAN | `Bool` |
| TINYINT..BIGINT, UTINYINT..UBIGINT | `Int` |
| DOUBLE | `Float` |
| VARCHAR | `Text` |
| BLOB | `Blob` |
| DATE, TIME, TIMESTAMP (+TZ), INTERVAL, DECIMAL, HUGEINT/UHUGEINT, UUID, ENUM | `Text` (rendered by DuckDB's varchar conversion, e.g. `"2026-01-02"`, `"1.50"`) |
| LIST, STRUCT, MAP, ARRAY, UNION, BIT, and other nested/exotic types | raises `Duckdb.Error` — cast in SQL instead: `CAST(xs AS VARCHAR)` |

Errors (SQL syntax, missing tables, unbound parameters, unsupported column
types, use-after-close) raise `Duckdb.Error of string`.

## Environment

- `DUCKDB_PREFIX` — where Homebrew installed DuckDB
  (default `/opt/homebrew/opt/duckdb`; must contain `include/` and `lib/`).
