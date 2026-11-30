(lang dune 3.17)
(name pi)

(package
 (name agent_core)
 (depends ocaml core core_unix eio yojson))

(package
 (name agent_llm)
 (depends ocaml core eio yojson cohttp-eio tls-eio ca-certs
          mirage-crypto-rng uri agent_core))

(package
 (name agent_tui)
 (depends ocaml core eio cstruct mtime uucp uuseg))

(package
 (name baymax)
 (depends ocaml core eio agent_core agent_llm agent_tui))

(package
 (name mlx_native)
 (synopsis "OCaml native binding to Apple MLX with Qwen3 embedding/reranker models")
 (allow_empty)
 (depends ocaml core yojson uucp uunf uutf))

(package
 (name duckdb_native)
 (synopsis "OCaml binding to the DuckDB C API, user-facing surface")
 (allow_empty)
 (depends ocaml core))
