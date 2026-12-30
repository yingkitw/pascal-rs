# Test Suite

pascal-rs uses a layered test strategy: **inline unit tests** in `src/`, **integration tests** under `tests/`, **property-based fuzzing** with `proptest`, and **Criterion benchmarks** under `benches/`. Total: **435 passing** (214 unit + 218 integration + 3 doctests), enforced across the root docs by `tests/docs_sync.rs`.

## Test Counts (verified by `cargo test`)

### Library unit tests (`src/`, `#[cfg(test)] mod tests`)

178 inline tests, organized by module:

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

### Integration tests (`tests/*.rs`, 174 total across 19 files)

| Test file | Count | Coverage |
|---|---|---|
| `run_example_tests.rs` | 19 | Full pipeline for `examples/01..10` + extras |
| `run_interpreter_tests.rs` | 38 | Interpreter end-to-end |
| `run_simple_compiler_tests.rs` | 22 | Parser-only smoke tests |
| `run_compiler_tests.rs` | 13 | x86-64 codegen output |
| `run_simple_interpreter_tests.rs` | 13 | Simple interpreter smoke tests |
| `run_integration_tests.rs` | 10 | CLI surface (compile / run / check / fmt) |
| `run_type_checker_tests.rs` | 10 | Type validation |
| `run_complex_validation_tests.rs` | 9 | Complex programs (classes, generics, exceptions) |
| `docs_sync.rs` | 9 | Doc-consistency: test counts, CLI surface, stdlib count |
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
| **Total integration** | **174** | |

### Doctests (`cargo test --doc`)

3 doctests in `src/formatter/mod.rs` (`format_file`, `create_default_config`, `format_string`).

## How Tests Are Run

```bash
cargo test                                # All 355 tests
cargo test --lib                          # 178 unit tests
cargo test --test run_example_tests        # One integration file
cargo test --test proptest_lexer          # One proptest file
cargo test --test docs_sync               # Doc-consistency tests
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
- **Fixtures**: shared `.pas` fixtures for integration tests live inline in the `tests/*.rs` target that uses them (via `include_str!`).

## Adding a Test

1. **New feature in `src/foo.rs`** → add `#[cfg(test)] mod tests { ... }` at the bottom of that file, exercising the new path end-to-end.
2. **New CLI surface / parser case / codegen path** → add a test in the matching `tests/run_*.rs` file.
3. **New lexer / parser surface** → add a `proptest!` case in `tests/proptest_lexer.rs` / `tests/proptest_parser.rs`.
4. **New user-facing capability** → add a minimal example under `examples/`.
5. After adding tests, run `cargo test --no-run` to confirm the suite still compiles, then `cargo test`.

## Updating Test Counts

Test counts in `README.md`, `SPEC.md`, `TODO.md`, `ARCHITECTURE.md`, and `MEMORY.md` must agree with the actual `cargo test` output. `tests/docs_sync.rs` fails the suite if they drift — update all five docs **and** its `EXPECTED_*` constants together whenever you add or remove tests. The crate `description` in `Cargo.toml` is also checked (it is outside the usual `.md` sweep), as is feature liveness: every declared feature / optional dependency must be referenced somewhere in `src/`, another feature, or the alias allowlist in `docs_sync.rs` — the dead `debug = ["gimli"]` feature shipped for months before this guard existed.

## Coverage

Coverage is not yet instrumented in CI. To get a local coverage report:

```bash
cargo install cargo-llvm-cov
cargo llvm-cov --html --open
```

## Mutation testing

`cargo-mutants` measures test quality by mutating source logic and checking whether the suite catches it — the complement of coverage (coverage says code *runs*; mutation testing says tests *assert* on it).

The repo ships a scoped `mutants.toml` (excludes clap dispatch, GUI/LSP/MCP code that is compiled out of the default test build, and WASM/SIMD/bench/profiler scaffolding). Results land in `mutants.out/` (gitignored).

```bash
cargo install cargo-mutants
cargo mutants --file src/constant_eval.rs   # scoped run — preferred
cargo mutants                                # full run — very slow (~25s suite per mutant)
```

Each mutant rebuilds and reruns the test suite, so a full run takes hours; scope with `--file` (repeatable) to the module you changed or audited. Interpretation:

- **Caught** — a test failed under the mutant (good: the suite asserts on that logic)
- **Missed** — all tests still passed (gap: add a targeted inline test)
- **Timeout / unviable** — mutant hung or didn't compile (usually equivalent mutants or missing test wiring; inspect the log in `mutants.out/log/`)

Baseline (2026-12-28, `cargo mutants --file src/constant_eval.rs`, interrupted at 68/187 mutants): **7 caught / 59 missed (~11% kill rate)**. The file's tests only exercised `+` on integers and literal pass-through. Fix: table-driven inline tests added the same day covering every operator, guard, mixed-type arm, unary op, and error path — 3 → 23 inline tests in the file. A post-fix re-run is pending (do it locally as periodic verification — see the anti-pattern in `MEMORY.md` §11 about unbounded runs).

Use mutation results to target *new tests*, not to force refactors (see Mature Module Policy in `AGENTS.md`).

## See also

- `AGENTS.md` — CRAP score + coverage guidance for risk-aware changes
- `FUZZ_TESTING.md` — `cargo-fuzz` setup guide (not yet wired)
- `MIGRATION.md` — porting tests when refactoring modules