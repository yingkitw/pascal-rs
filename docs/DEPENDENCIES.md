# Dependency Audit

This document describes the pascal-rs dependency tree and notable transitive dependencies.

## Direct Dependencies

| Crate | Purpose |
|-------|---------|
| clap | CLI argument parsing |
| anyhow | Application-level error handling |
| thiserror | Custom error types |
| logos | Lexer / tokenization |
| serde, serde_json, toml | Manifest, config, and MCP-type serialization |
| postcard 1 | Binary serialization (PPU cache; serde-based, varint, no COBS framing needed but `cobs` is an unconditional dep in 1.2) |
| rayon | Parallel compilation |
| sha2 | Checksums for lock file |
| colored | CLI output styling |
| num_cpus | Parallel thread count |
| strsim | "Did you mean …?" error suggestions |
| pulldown-cmark | Markdown rendering (`pascal doc`) |
| notify | File watcher (`pascal run --watch`) |
| rand | Built-in `random` |

## Optional Dependencies (Feature-Gated)

| Feature | Crates | Purpose |
|---------|--------|---------|
| `lsp` | tower-lsp, tokio | Language Server Protocol |
| `async` | tokio | Async module loading trait |
| `gui` | eframe, rfd | Desktop GUI IDE (`pascal gui`, editor + form designer) |
| `profile` | pprof | CPU profiling; `pascal run --profile` writes flamegraph.svg |
| `mcp` | — (no extra crates; gates `src/mcp_server.rs` + `pascal mcp-server`) | MCP server |
| `full` | lsp + mcp + gui | All optional features |

## Transitive Dependencies (Notable)

- **uuid** (via `debugid` ← `symbolic-common` ← `symbolic-demangle` ← `inferno` ← `pprof`): UUID generation for debug IDs; only compiled with the `profile` feature.
- **addr2line / object / gimli 0.32** (via `backtrace`): DWARF unwinding for panic backtraces.

## wasm-bindgen

`wasm-bindgen` appears in `Cargo.lock` as a transitive dependency of:
- getrandom (for wasm32 target; pulled by `rand`)
- uuid (for wasm32 target)
- plotters (for wasm32 target; `criterion` dev-dependency only)

These are **target-specific**: when building for native targets (e.g. x86_64-apple-darwin), wasm-bindgen is not compiled. It remains in the lock file because Cargo resolves the full dependency graph for all possible targets.

## Minimal Build

Default build (`cargo build`) uses no optional features. For all features:
```bash
cargo build --features full
```
