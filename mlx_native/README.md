# mlx_native

OCaml native binding to Apple [MLX](https://github.com/ml-explore/mlx), plus local
implementations of the Qwen3 model family running fully on-device via Metal.

No Python, no Rust at runtime — the stack is OCaml and C++ only.

## Features

- **MLX binding** (`Mlx`): array type with custom ops bridging to `mx::array`
  (bf16/fp32/fp16, matmul, softmax, RMSNorm, RoPE, SDPA, safetensors I/O,
  4-bit `quantized_matmul`/`dequantize`).
- **Qwen3 dense transformer** (`Qwen.Transformer`): GQA with q/k norms, pre-norm
  RMSNorm, RoPE, SwiGLU — one architecture core shared by all tasks.
- **Tasks** (`Qwen.Model`):
  - `embed` / `embed_batch` — Qwen3-Embedding-0.6B (last-token pooling)
  - `rerank` / `rerank_batch` — Qwen3-Reranker-0.6B
  - `generate` — Qwen3-0.6B raw-completion LLM with KV cache, greedy or
    top-k/top-p sampling, streaming output
- **4-bit quantized checkpoints** (`--4bit`): mlx-community DWQ 4-bit variants,
  quantized matmul dispatch plus dequantize-at-load embeddings.
- **Tokenizer** (`Tokenizer`): GPT-2-style BPE with byte-level fallback, NFC
  normalization, HF `tokenizer.json` compatible; verified 45/45 against a
  Python-generated reference suite (encode, decode, round-trip).
- **Model hub** (`Hub`): locates Hugging Face snapshots, downloads missing
  models into `~/.cache/mlx-native`.

## Layout

```
mlx_native/mlx/        MLX C++ shim (the only file including MLX headers) + OCaml binding
mlx_native/hub/        Hugging Face snapshot lookup/download (generic)
mlx_native/tokenizer/  BPE byte-level tokenizer (generic)
mlx_native/qwen/       Qwen3 transformer core + embedding/rerank/generate task layer
bin/qwen.ml            qwen CLI
test/mlx_native/       regression suites (tokenizer reference, quant, batch, generate, ...)
```

## Prerequisites

- Apple Silicon Mac
- MLX 0.32.5+ installed via Homebrew
  (headers at `$MLX_PREFIX/include`, default `MLX_PREFIX=/opt/homebrew`;
  the SDPA binding uses the `window_size` parameter introduced in 0.32.5)
- OCaml toolchain with dune, core, ppx_jane, yojson, uucp, uunf, uutf

```sh
opam install core ppx_jane yojson uucp uunf uutf
```

## Build and test

From the repository root:

```sh
dune build
dune runtest
```

Tests that need model weights skip automatically when the checkpoints are not
cached locally.

## CLI

```sh
dune exec bin/qwen.exe -- embed "What is the capital of China?"
dune exec bin/qwen.exe -- embed --instruct "Given a web search query, retrieve relevant passages" "What is gravity?"
dune exec bin/qwen.exe -- rerank "What is the capital of China?" "The capital of China is Beijing." "Paris is the capital of France."
dune exec bin/qwen.exe -- generate "The capital of China is"
dune exec bin/qwen.exe -- generate --4bit --max-tokens 60 --temp 0.8 --seed 7 "Once upon a time"
dune exec bin/qwen.exe -- demo
```

Flags: `--instruct=TASK` (embedding instruction), `--4bit` (quantized
checkpoints), `--max-tokens=N`, `--temp=T`, `--seed=N` (generation).

Weights are resolved from the local Hugging Face cache
(`~/.cache/huggingface/hub`) or downloaded to `~/.cache/mlx-native` on first
use.

## Library example

```ocaml
let model = Qwen.Model.load "Qwen/Qwen3-Embedding-0.6B" in
let v = Qwen.Model.embed model "hello world"
```

## Environment

| Variable          | Default            | Purpose                          |
|-------------------|--------------------|----------------------------------|
| `MLX_PREFIX`      | `/opt/homebrew`    | MLX include/lib location         |
| `MLX_NATIVE_CACHE`| `~/.cache/mlx-native` | model download cache          |
