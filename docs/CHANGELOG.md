# Changelog

All notable changes to pascal-rs are documented here. Versions follow [Semantic Versioning](https://semver.org/). Project is at **v0.1.8**.

## [Unreleased]

### Added
- `MEMORY.md` for institutional knowledge and pattern library
- `AGENTS.md` rewritten around the development loop (consult MEMORY.md → TODO → test → harvest → score → research)

### Changed
- README/SPEC/ARCHITECTURE/TODO test counts reconciled to actual `cargo test` output (355 tests)

## [0.1.8] — 2025

### Added
- LSP-based setup guides for JetBrains IDEs (`editors/jetbrains/README.md`)
- 10th example program (`examples/10_comprehensive.pas`)
- `setlength(var, n)` statement form actually resizes strings and arrays
- Missing builtins: `sqr`, `round`, `trunc`, `power`, `concat`, `upcase`, `lowercase`, `inttostr`, `strtoint`, `odd`, `succ`, `pred`, `halt`

### Fixed
- Variadic `writeln`/`write` no longer silently drops args after the first
- `examples/04_arrays.pas` (declared `arr: integer` but used as an array)
- x86-64 codegen: every unit-level variable was sharing `rbp - 8` (clobbered each other). Each variable now gets a unique stack offset (8, 16, 24, …). Added `generate_program` API
- x86-64 codegen: `arr[i] := val` no longer aborts; emits a placeholder comment and continues
- `pascal check`: previously returned "Success" on syntactically broken programs the parser recovered from. Now reports recovered errors and exits 1
- `pascal repl`: bare expressions like `1+2` or `'hello'` now evaluate and print the result

## [0.1.7] — 2025

### Added
- Proptest fuzz targets for the lexer and parser (`tests/proptest_lexer.rs`, `tests/proptest_parser.rs`)
- Criterion benchmark harness (`benches/interpreter_bench.rs`)
- Heap leak check (`pascal leak-check`, `--strict` mode, `pascal run --leak-check`)
- `pascal run --watch` (file watcher via `notify`)
- `pascal run --profile` (pprof flamegraph; requires `--features profile`)
- LSP language server (`pascal lsp`, requires `--features lsp`)
- MCP server types (`pascal::McpServer`, `McpServerBuilder`, `CompileRequest`, `CompileResponse`, `StatusRequest`, `StatusResponse`; requires `--features mcp`)
- Editor integrations: `editors/vscode/` (TextMate grammar + LSP), `editors/neovim/lspconfig.lua`, `editors/emacs/pascal-lsp.el`, `editors/jetbrains/README.md`
- Tree-sitter-free emacs LSP client; pascalfmt.toml config file

### Changed
- Build system: SHA-256 incremental cache, `--parallel` flag, `--threads N`
- Lexer/parser: error messages include source line/column via `enhanced_error.rs`

## [0.1.6] — 2025

- Interpreter Object Pascal support, build system, CLI tooling

---

Test counts at each release are recorded in `SPEC.md` (current: 355). Run `cargo test` to verify.