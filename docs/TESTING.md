# Test Suite

pascal-rs uses a layered test strategy: **inline unit tests** in `src/`, **integration tests** under `tests/`, **property-based fuzzing** with `proptest`, and **Criterion benchmarks** under `benches/`. Total: **323 passing** as of v0.1.8 (167 unit + 153 integration + 3 doctests).

## Test Counts (verified by `cargo test`)

### Library unit tests (`src/lib.rs`)

167 inline tests, organized by module:

| Module area | Notes |
|---|---|
| `lexer.rs` / `tokens.rs` | token classification, source location, comment / directive stripping |
| `parser/` | statement, expression, declaration parsers; precedence; recovery |
| `ast.rs` | AST construction, source spans |
| `interpreter/` | Value, Scope, builtins, scope manager, function registry, runtime |
| `optimizer/` | const fold, DCE, CSE, inlining, strength reduction |
| `unit_codegen.rs` | stack-frame allocation, expression codegen, calling convention |
| `register_allocator.rs` | graph coloring, callee-saved set |
| `type_checker.rs`, `symbol_table.rs`, `optimized_symbol_table.rs` | type validation, scope resolution |
| `build_system.rs`, `deps.rs`, `ppu.rs`, `incremental.rs` | manifest parsing, dep resolution, PPU serialization, cache invalidation |
| `enhanced_error.rs`, `error_suggestions.rs`, `error_conversions.rs` | diagnostics, "did you mean …" suggestions |
| `formatter/` | canonicalization |
| `debugger.rs`, `leak_check.rs`, `repl.rs` | debugging primitives |
| `conditional_compile.rs`, `constant_eval.rs`, `advanced_types.rs` | `$IFDEF` handling, generics |
| `interfaces.rs`, `reflection.rs`, `ffi.rs` | interfaces, runtime type info, FFI |
| `parallel.rs`, `loader.rs` | thread safety |
| `wasm.rs`, `simd.rs`, `profile.rs`, `memory_pool.rs` | target / runtime primitives |
| `traits/`, `utils/` | trait abstractions, AST helpers |

### Integration tests (`tests/*.rs`, 153 total)

| Test file | Count | Coverage |
|---|---|---|
| `run_example_tests.rs` | 19 | Full pipeline for `examples/01..10` + extras |
| `run_interpreter_tests.rs` | 30 | Interpreter end-to-end |
| `run_simple_compiler_tests.rs` | 18 | Parser-only smoke tests |
| `run_compiler_tests.rs` | 13 | x86-64 codegen output |
| `run_simple_interpreter_tests.rs` | 13 | Simple interpreter smoke tests |
| `run_integration_tests.rs` | 10 | CLI surface (compile / run / check / fmt) |
| `run_type_checker_tests.rs` | 10 | Type validation |
| `run_complex_validation_tests.rs` | 9 | Complex programs (classes, generics, exceptions) |
| `advanced_features_tests.rs` | 8 | Object Pascal features |
| `test_harness.rs` | 5 | Test runner helpers (`BenchmarkResult`, `TestConfig`, etc.) |
| `run_generics_tests.rs` | 4 | Generic type instantiation |
| `contract_tests.rs` | 3 | Public API contracts |
| `interpreter_edge_cases.rs` | 3 | Boundary inputs |
| `load_compile_test.rs` | 2 | Unit loading from disk |
| `basic_test.rs` | 1 | Smoke test |
| `main_validation.rs` | 1 | CLI entry validation |
| `proptest_lexer.rs` | 2 | Property-based lexer fuzzing |
| `proptest_parser.rs` | 2 | Property-based parser fuzzing |
| **Total integration** | **153** | |

### Doctests (`cargo test --doc`)

3 doctests in `src/formatter/mod.rs` (`format_file`, `create_default_config`, `format_string`).

## How Tests Are Run

```bash
cargo test                                # All 323 tests
cargo test --lib                          # 167 unit tests
cargo test --test run_example_tests        # One integration file
cargo test --test proptest_lexer          # One proptest file
cargo test --doc                          # 3 doctests
cargo test --examples                     # Examples compile + run

cargo bench --no-run                      # Build (but don't run) benchmarks
cargo bench --bench interpreter_bench     # Run interpreter benchmark
```

## Test Conventions

- **Inline unit tests**: `#[cfg(test)] mod tests` in the source file they exercise. Prefer end-to-end over mocks where the module is small.
- **Integration tests**: one file per concern (interpreter / codegen / parser / type checker / etc.). Use `assert_cmd` + `predicates` for CLI smoke tests.
- **Property tests** (`proptest`): live in `tests/proptest_lexer.rs` and `tests/proptest_parser.rs`. Use `proptest!` macros; shrinking is on by default. A regression corpus lives at `tests/proptest_parser.proptest-regressions`.
- **Benchmarks**: Criterion benchmarks under `benches/interpreter_bench.rs`.
- **Fixtures**: shared `.pas` files for integration tests live under `tests/integration/` and `tests/unit/`.

## Adding a Test

1. **New feature in `src/foo.rs`** → add `#[cfg(test)] mod tests { ... }` at the bottom of that file, exercising the new path end-to-end.
2. **New CLI surface / parser case / codegen path** → add a test in the matching `tests/run_*.rs` file.
3. **New lexer / parser surface** → add a `proptest!` case in `tests/proptest_lexer.rs` / `tests/proptest_parser.rs`.
4. **New user-facing capability** → add a minimal example under `examples/`.
5. After adding tests, run `cargo test --no-run` to confirm the suite still compiles, then `cargo test`.

## Updating Test Counts

Test counts in `README.md`, `SPEC.md`, `TODO.md`, and `AGENTS.md` must agree with the actual `cargo test` output. Update all four (and `ARCHITECTURE.md` if it has a count) whenever you add or remove tests. The mathr sibling project enforces this via `tests/docs_sync.rs`; see `TODO.md` for the corresponding item in pascal-rs.

## Coverage

Coverage is not yet instrumented in CI. To get a local coverage report:

```bash
cargo install cargo-llvm-cov
cargo llvm-cov --html --open
```

## See also

- `AGENTS.md` — CRAP score + coverage guidance for risk-aware changes
- `FUZZ_TESTING.md` — `cargo-fuzz` setup guide (not yet wired)
- `MIGRATION.md` — porting tests when refactoring modules