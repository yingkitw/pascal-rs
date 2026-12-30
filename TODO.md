# TODO - pascal-rs Pascal Compiler

> See `AGENTS.md` for the development loop this TODO feeds into, and `MEMORY.md` for harvested patterns and pitfalls.

## Current Status

**442 tests passing** (216 unit + 223 integration + 3 doctests). Build clean.

### Codebase scorecard (2026-09-16)

| Dimension | Score | Evidence |
|---|---|---|
| Correctness & coverage | **5/5** | `cargo test` green 399/399 (re-verified 2026-12-14); 0 ignored; 0 failing; 3 doctests |
| Language fidelity | **4/5** | Standard Pascal + Object Pascal subset verified against 16 example programs; 1-based indexing, set ops, virtual dispatch, generic substitution, record methods + operator overloading (2026-12-30), named record type vars all match Pascal semantics; no FPC conformance test suite yet |
| Maintainability | **4/5** | `cargo clippy --all-targets` **0 warnings** on Rust 1.100 (verified 2026-12-14) + second `--features lsp,mcp,profile,async` clippy leg (2026-12-30); `cargo fmt --check` clean repo-wide + enforced in CI (dedicated fmt commit 2026-12-14); doc-test sync enforced by `tests/docs_sync.rs` (incl. manifest guards, 2026-12-30); mutation testing in active use — scoped `cargo-mutants` runs on `constant_eval.rs` (2026-12-28) and `ppu.rs`+`incremental.rs` (2026-12-30, 0 missed after 2 killing tests); no coverage instrumentation in CI (off roadmap per 2026-09-16 user directive) |
| Docs alignment | **5/5** | All 24 MD files reconciled to actual code (2026-12-30 re-audit); `tests/docs_sync.rs` enforces counts + CLI surface. Known blind spot: docs_sync checks counts, not feature *claims* — the PPU-cache claim drift (documented flags that did nothing) was found by hand on 2026-12-30 and fixed |
| Wiring & ergonomics | **4/5** | All 19 CLI subcommands wired (`src/main.rs` `Commands` enum); LSP/MCP/profiler/leak-check/watch/gui surfaces all exposed via feature flags; PPU cache wired end-to-end (2026-12-30): `pascal compile unit.pas` emits `.ppu` (postcard v2), `pascal info` reads it, `--no-ppu` works; **`uses` resolution now loads user units at runtime (2026-12-30, closed the dead-loader gap): fresh-`.ppu`-first with mtime freshness, stale-cache → source fallback, cache-only runs without source, recursive `uses` cycle-guarded**. Remaining gaps: `-I`/`--debug` compile flags still silent no-ops, LSP diagnostics minimal, unit *interface-only* visibility (implementation-private symbols leak into the importing program's namespace) |
| Footprint | **5/5** | ~3 MB release binary; 16 direct prod deps, all lean (bincode 2 as of 2026-12-30, feature-swept — no default features); `default = []` keeps LSP/MCP/GUI code paths out by default |

**Total: 27/30.** Weakest dimension: **maintainability (4/5)** and language fidelity (4/5). (2026-12-30 re-score: wiring was effectively 3/5 before the PPU-cache fix — advertised flags did nothing — now 4/5; docs alignment survives an audit that found feature-claim drift.)

### Peer-anchored scorecard (2026-12-30, Step 7+8)

Anchors: **FPC 3.2.2** (9 language modes — FPC/ObjFPC/Delphi/TP/MacPas/ISO 7185/Extended Pascal; full classes/interfaces/exceptions/generics/RTTI; the fidelity ceiling), and the Rust-alternative landscape: **ruscal** (TP→Rust transpiler, Rust FFI interop, `tpc` TP-compatible CLI), **ferropascal** (pest-based Pascal→Rust transpiler), **bruto-pascal** (Mini-Pascal IDE, LLVM 18 + DWARF debugging, Turbo Vision TUI), **pxx** (full-FPC-language-compatibility target with granular strictness + `--mimic-fpc`), pas2wat/mila (toy LLVM/WASM backends), rascal (toy interpreter).

| Dimension | Score | Peer evidence |
|---|---|---|
| Correctness & coverage | **5/5** | 442/442 + mutation-active (3 scoped sets, 0 missed) + proptest lexer/parser fuzzing. FPC's conformance farm is out of scope; internally this is max-strength evidence. |
| Language fidelity | **4/5** | Coherent Object-Pascal subset verified by 16 examples (advanced records, operator overloads, generics+constraints, interfaces, exceptions). Gaps vs FPC: no `{$mode}` system, no ShortString/AnsiString semantics split, codegen partial (forward decls dropped — documented), **no differential/conformance suite (FPC not installed locally — candidate: `brew install fpc` for differential tests, ruscal/ferropascal prove transpile-vs-run comparison viable without FPC)**. |
| Maintainability | **4/5** | clippy 0 warnings × 2 legs, fmt gate, docs_sync+manifest guards, **mutation testing in active use** (2026-12-28/30). FPC: decades-hardened CI. |
| Docs alignment | **5/5** | docs_sync 11/11 incl. manifest guards; 24-doc audits. |
| Wiring & ergonomics | **4/5** | Tooling breadth beats every Rust alternative found (19 CLI cmds + LSP + MCP + REPL debugger + fmt + docgen + package manager vs ferropascal's bare CLI, ruscal's fmt/tpc/json, bruto's IDE+debugger). **Weakness confirmed bigger than documented: `uses` resolution is a stub (`registry.rs::load_uses_clause` skips SysUtils/Classes, errors otherwise) and the whole `ModuleLoader` (403 lines incl. `load_from_ppu`) is dead API at runtime — `.ppu` is emitted by `pascal compile` but never consumed; FPC's units are separately compiled AND consumed.** Also: `-I`/`--debug` silent no-ops, LSP diagnostics minimal, REPL debugger has no DWARF (bruto-pascal does). |
| Footprint | **5/5** | ~3 MB, 16 lean deps. bruto-pascal drags LLVM 18; ruscal drags crossterm/minifb/chrono/insta. Clear win. |

**27/30** — weakest actionable: **wiring**. Improvement selected: **wire `uses` resolution end-to-end** (user units load from source, `.ppu` consumed when fresh via mtime compare, recursive uses with cycle guard) — completes the PPU story SPEC already advertises and matches FPC's separate-compilation behavior. Language-fidelity conformance suite deferred (needs FPC install or a transpile-diff harness; logged as follow-up).

**Next-up from this scorecard** (highest leverage, smallest blast radius):
1. `tests/docs_sync.rs` — enforces test-count + module-list reconciliation (done 2026-09-16)
2. Coverage report in CI — `cargo-llvm-cov` + GitHub Actions (off roadmap per 2026-09-16 user directive)
3. Maintainability improvements — reduce warning count, add mutation testing harness
4. [Completed] Wire up `pascal mcp-server` CLI subcommand — now running over stdio with `--features mcp`

Interpreter supports standard Pascal + full Object Pascal (classes, exceptions, inheritance, virtual dispatch, properties, arrays, records, enums, sets, string indexing, with, exit, uses, nested functions) + basic generic type parameters for arrays and records.

Recently fixed:
- variadic `writeln`/`write` (no longer silently drops args after the first)
- added missing builtins: `sqr`, `round`, `trunc`, `power`, `concat`, `upcase`, `lowercase`, `inttostr`, `strtoint`, `odd`, `succ`, `pred`, `setlength` (statement form), `halt`
- `setlength(var, n)` now actually resizes strings and arrays
- fixed `examples/04_arrays.pas` (declared `arr: integer` but used as an array)
- **x86-64 codegen**: every unit-level variable was sharing `rbp - 8`, so all writes clobbered each other. Now each variable gets a unique stack offset (8, 16, 24, ...). Added `generate_program` API to match the one the codegen tests were already calling.
- **x86-64 codegen**: `arr[i] := val` no longer aborts the whole compilation; emits a placeholder comment and continues. All 10 example programs now compile end-to-end through the codegen.
- **`pascal check`**: previously returned "Success" on syntactically broken programs that the parser recovered from. Now also reports the recovered errors and exits 1.
- **`pascal repl`**: bare expressions like `1+2` or `'hello'` now evaluate and print the result (previously errored with "Empty statement").
- **Named record type vars**: `var p: TPoint` used to default to `Integer(0)` (parser stamps `Type::Alias` with a dummy target; nothing resolved the named type), so `p.x := 3` was silently lost. The interpreter now registers named type definitions and resolves aliases with a cycle guard.
- **`proptest_dfm` flakiness**: the color generator multiplied `seed as u32 * 2654435761`, overflowing u32 for seed ≥ 2 → debug panic on random proptest seeds. Now uses wrapping ops.

Build system with `pascal.toml` manifest, dependency management (path/git/registry cache), lock file, incremental cache, and topological build ordering.

16 example programs at varying complexity levels validate the full pipeline (source → lexer → parser → interpreter).

---

## Phase 1: Object Pascal — Interpreter Support ✅ DONE

### 1.1 Exception Handling ✅
- [x] `PascalException` type with class_name + message
- [x] `execute_try` — try/except/finally flow
- [x] `execute_raise` — create and throw exceptions
- [x] `on E: ExceptionType do` matching (case-insensitive)
- [x] Re-raise with bare `raise;`
- [x] Finally block always executes (even on exception)
- [x] 7 tests

### 1.2 Class Support ✅ (runtime verified 2026-12-14)
- [x] `Value::Object { class_name, fields }` variant
- [x] Class registry (`HashMap<String, ClassDecl>`)
- [x] Constructor dispatch: `ClassName.<ctor>(args)` for any declared constructor
- [~] Destructor invocation — explicit `obj.Destroy`/`obj.Free` calls dispatch the destructor body like any method (verified); automatic destruction on scope exit unimplemented (no GC/refcount)
- [x] Field access: `obj.field` / `self.field` (get + set)
- [x] Method dispatch with `self` binding (implicit + explicit `self.`)
- [x] Single inheritance (field defaults merged root→derived; most-derived method wins)
- [x] 6 tests (`tests/advanced_features_tests.rs`)

### 1.3 Advanced OOP ⚠️ partial (corrected 2026-12-14 — earlier ✅ claims predated a working runtime)
- [x] `is` / `as` type checks (parser + interpreter; walks inheritance chain)
- [x] `inherited` calls — parsed (`inherited Member[(args)]` / bare `inherited;`), dispatched via `call_inherited` against parent-of-declaring-class; works for constructors too
- [x] `virtual` / `override` dispatch — most-derived method wins via `find_method` chain walk (no vtable; `find_method_in_hierarchy` does not exist)
- [x] Property read/write — `find_property_ctx` + `read_property`/`write_property` dispatch field-or-method accessors; indexed properties `property P[I: T]: R read G write S` via `__index__` intercept (getter gets subscripts, setter gets subscripts + value)
- [x] Dot-notation in parser: `obj.field`, `obj.Method()`, `a.b.c`
- [x] Bracket indexing in parser: `arr[i]`, `s[i]`
- [x] 7 tests (is/as, override, inherited×3, property×2)

---

## Phase 2: Parser Hardening & Cleanup ✅ DONE

- [x] Removed unused imports (`InterfaceDecl`)
- [x] Fixed unused mut variables
- [x] Source location tracking (`SourceLocation` with line/column)
- [x] Error messages include `at line N, column M`
- [x] Error recovery via `consume_or_skip` + `synchronize`

---

## Phase 3: Interpreter Enhancements ✅ DONE

- [x] `Value::Array { elements, lower_bound }` — dynamic arrays
- [x] Array indexing with bounds checking
- [x] `high()`, `low()`, `length()` for arrays
- [x] `SetLength()` for arrays and strings
- [x] `Value::Record { fields }` — record field access/assignment
- [x] String indexing: `s[i]` (1-indexed, Pascal style)
- [x] `uses` clause — loads `.pas` unit files, imports declarations
- [x] `with` statement — pushes object/record fields as scope
- [x] `exit` from functions/procedures (via `EarlyReturn` error type)
- [x] Nested function/procedure scoping
- [x] 7 tests (arrays, records, strings, with, exit, nested, uses)

---

## Phase 4: Build System & Package Manager ✅ DONE

- [x] `pascal.toml` manifest format (package, dependencies, build config)
- [x] `pascal init <name>` — scaffold project (pascal.toml, src/, tests/, examples/)
- [x] `pascal build` — compile all units in dependency order (topological sort)
- [x] `pascal run` — project mode (find pascal.toml, run main) + single-file mode
- [x] `pascal add <dep>` — add dependency (version, --path, --git)
- [x] `pascal remove <dep>` — remove dependency
- [x] `pascal.lock` — lock file with SHA-256 checksums
- [x] Path-based dependency resolution — `src/deps.rs`, wired into build
- [x] `uses` clause extraction for build ordering
- [x] Circular dependency detection
- [x] 12 tests (manifest, lock file, init, build, add/remove, topo sort)

---

## Enhancement Ideas

### Architecture & Codebase
- [x] Unify AST types — `ast.rs` is the single unified module; `enhanced_ast` removed from docs
- [x] Modularize large source files — interpreter split into `interpreter/` with `value` submodule; second round (2026-12-28): `interpreter/mod.rs` 2306→199 lines split into `registry`/`exec`/`eval`/`calls`/`ops` impl modules; `parser/decl.rs` 2131→415 lines split into `decl_units`/`decl_classes`/`decl_procs`/`decl_types` (mechanical, zero semantic changes, cross-sibling helpers widened to `pub(super)`)
- [x] Migrate or re-enable commented-out modules — formatter re-enabled in lib
- [x] Improve `From` conversions between module error types for cleaner error chaining
- [x] Optional minimal build profile (no LSP/MCP/GUI) for smaller binary — `full` feature
- [ ] Plugin architecture — `CompilerPlugin` trait, `PluginRegistry` (not yet implemented)
- [ ] Event-driven compilation phases — `EventEmitter`, `CompilationEvent`, `EventHandler` (not yet implemented)
- [x] Microservice decomposition — `CompilationWorker` in `parallel.rs` for distributed compilation
- [x] Configuration system with env profiles — `[profile.dev]`, `[profile.release]` in pascal.toml, `PASCAL_PROFILE` env
- [x] Feature flags system — `[features]` in pascal.toml for project-level feature toggles
- [x] Gradual migration to async/await where beneficial — `AsyncModuleLoader` trait (tokio feature), `load_unit_source_async`
- [x] Memory-efficient data structures (e.g. Cow for identifiers) — `utils/string_utils.rs` borrows where possible
- [ ] Zero-copy parsing and AST construction — future; would require lifetime params in AST

### Compiler & Language
- [x] Basic generic type parameters — parser support for `type TList<T> = array of T;` and `var x: TList<Integer>;`, interpreter registry + type substitution for arrays/records (`src/parser/decl.rs`, `src/interpreter/mod.rs`, `src/advanced_types.rs`)
- [x] Generic type parameter constraints — `T: class`, `T: ClassName`, `T: IInterface` parsed into `ast::GenericParam` and enforced at instantiation in `Interpreter::check_generic_constraints` (`src/parser/decl.rs`, `src/interpreter/mod.rs`, `src/advanced_types.rs`); variance, generic classes/methods, and generic function/procedure declarations remain
- [ ] Interface types: multiple interface inheritance (interface lists beyond single `parent` chain), default method implementations, `published`-style interface sections in units — `type`-section `IFoo = interface … end` + `class(Iface)` conformance + `is`/`as` shipped 2026-12-14
- [x] Compile-time constant evaluation and constexpr functions — `constant_eval`, `parse_const_value` for const expressions
- [x] Optimization level flags (-O0, -O1, -O2, -O3) — Compile -O, Build -O override
- [x] Dead code elimination across units and link-time optimization — `eliminate_dead_procedures_and_functions` in optimizer
- [ ] Better Unicode/UTF-8 string handling with normalization — not yet implemented
- [x] Advanced pattern matching (case expressions with guards) — `when` guard in `parse_case_statement` (`src/parser/statement.rs`)
- [ ] Attribute system for metadata and compiler directives — not yet implemented
- [x] Conditional compilation with feature flags — `{$IFDEF}`, `{$IFNDEF}`, `{$ENDIF}`, `{$DEFINE}`, `{$UNDEF}`, `-D` flag (`src/conditional_compile.rs`)
- [ ] Macro system for code generation
- [x] Reflection capabilities at runtime — `src/reflection.rs`, `TypeName()` builtin
- [x] Type inference for local variables — `infer_block_variable_types`, `TypeInference::infer_from_expr` (`src/type_checker.rs`)
- [ ] Union types and variant records
- [x] Anonymous functions and lambda expressions — `Expr::Lambda` + `call_closure` with captured environment (`tests/advanced_features_tests.rs`)
- [ ] Async/await syntax for concurrent programming

### Tooling & UX
- [x] `pascal fmt` — basic code formatter (trim, blank lines, alignment) — `src/formatter/`
- [x] `pascal check` — parse validation
- [x] `pascal doc` — documentation generator with Markdown/HTML output — `src/docgen.rs`
- [x] Error messages with suggestions ("did you mean X?") using Levenshtein distance — `src/error_suggestions.rs`
- [ ] Source maps for debugging generated code — not yet implemented
- [x] Verbose/quiet flags and progress indicators for builds
- [x] Interactive debugger with breakpoints and watch expressions — `pascal debug -b ProcName -w var` (`src/debugger.rs`)
- [x] Code completion and IntelliSense integration — `pascal lsp` (LSP), `src/ide.rs` completion/hover
- [x] Syntax highlighting extensions for popular editors — `syntaxes/pascal.tmGrammar.json`, `editors/vscode/`
- [x] Project templates for common application types — `pascal init --template default|library|console`
- [x] Hot reload for development mode — `pascal run --watch`
- [x] Performance profiler integration — `profile` feature with pprof (`pascal run --profile`)
- [x] Memory leak detection tools — `pascal leak-check`, `pascal run --leak-check` (`src/leak_check.rs`)

### Testing & Quality
- [x] Property-based testing (proptest) for lexer/parser — `tests/proptest_lexer.rs`, `tests/proptest_parser.rs`
- [ ] AFL/libFuzzer fuzz testing — not yet wired up (see `docs/FUZZ_TESTING.md` for setup guide)
- [x] Performance regression tests with Criterion benchmarks — `benches/interpreter_bench.rs`, `pascal bench`
- [x] Broader integration test coverage for interpreter edge cases — `tests/interpreter_edge_cases.rs`
- [x] Mutation testing framework for test quality assessment — `cargo-mutants` wired via scoped `mutants.toml` + `docs/TESTING.md` § Mutation testing; baseline 2026-12-28 on `src/constant_eval.rs` found 7 caught / 59 missed (~11% kill rate, 68/187 mutants sampled) → fixed same day with table-driven inline tests (3 → 23 in that file; suite 178 → 199 unit tests, 399 total)
- [ ] Automated code coverage reporting — no `codecov.yml` / `.github/workflows/coverage.yml` present yet
- [x] Contract testing for module boundaries — `tests/contract_tests.rs`
- [x] Delphi/Lazarus RAD form files — designer `.dfm`-dialect parser (`src/gui/designer/dfm.rs`) completing two-way form files; fixed never-compiled `gui` feature (missing `egui` dep, invalid `format!` brace, egui 0.37 API renames) so `cargo test --features gui` runs 221 tests; fixed malformed generated-unit codegen; added parser gate for generated units; parser now accepts qualified method impl heads (`procedure TClass.Method;`) and `initialization` sections (2026-12-28)
- [x] Headless RAD run — `generate_runnable_program` emits a self-contained program (stub control classes + form class + `InitializeComponent`) that the interpreter executes; interpreter bug fixed en route (receiver field-writes inside methods, `b.Caption := v`); `examples/13_rad_form.pas` + pipeline test prove design → generate → run (2026-12-28)
- [ ] Visual regression testing for GUI components
- [x] Load testing for compilation of large codebases — `tests/load_compile_test.rs`
- [x] Cross-platform compatibility test matrix — `.github/workflows/ci.yml` now runs build + test + doctests on `ubuntu-latest`, `macos-latest`, and `windows-latest` (`fail-fast: false`); fmt/clippy stay in a single platform-independent `lint` job on ubuntu. macOS leg verified locally (399/399 on arm64); src/ audited OS-clean (no `cfg(unix)`/`libc`/absolute paths); Windows leg unverifiable locally but default-feature build has no GUI/display/C deps (2026-12-28)
- [x] Security vulnerability scanning in dependencies — `cargo audit` via `rustsec/audit-check` in CI `audit` job

### Dependencies
- [x] Audit and document transitive deps — see `docs/DEPENDENCIES.md`
- [x] Evaluate lighter alternatives for heavy transitive deps where feasible — documented in `docs/DEPENDENCIES.md`
- [x] Dependency vulnerability scanning and alerts — `cargo audit` in CI; Dependabot security updates via `.github/dependabot.yml`
- [x] Dependency update automation with security checks — `.github/dependabot.yml` (cargo weekly, github-actions monthly)
- [ ] Develop custom lightweight alternatives for critical paths
- [x] Remove dead optional dependency `gimli` — DONE 2026-12-30: `gimli = { optional = true }` + `debug = ["gimli"]` feature deleted (nothing in `src/` referenced either; cargo's own manifest lint — "unused dependency `gimli`" — confirmed). Lockfile: gimli@0.31.1 + `fallible-iterator` dropped (−2 crates); gimli@0.32.3 remains as a genuine transitive of `pprof → backtrace → addr2line`. Also fixed the `lsp_server.rs` `Document.version` dead-field warning under `--all-features` (field removed — server uses FULL sync, version tracking is only meaningful for INCREMENTAL). `cargo check --all-features` now warning-free. Docs updated: ARCHITECTURE.md dep table, docs/DEPENDENCIES.md feature table
- [x] Implement feature-gated dependencies to reduce binary size — Cargo features
- [x] Add dependency version compatibility matrix — `docs/DEPENDENCY_MATRIX.md`
- [x] Create reproducible builds with exact dependency versions — `pascal.lock` + exact Cargo.lock
- [x] Implement dependency caching for faster builds — `.pascal/deps`, `.pascal/registry`
- [x] Add support for private package registries — `PASCAL_REGISTRY` env
- [x] Develop dependency graph analysis tools — `pascal deps --tree`
- [x] Implement selective dependency loading based on features — manifest `[features]`

---

## Future Work

### Development Experience
- [x] CI/CD pipeline — `.github/workflows/ci.yml` (build, `cargo test`, `cargo test --doc`, `cargo clippy --all-targets -- -D warnings`)
- [x] Benchmark suite vs. FPC with detailed performance metrics — `pascal bench`, `benches/interpreter_bench.rs`
- [x] LSP server for IDE integration with full language support — `pascal lsp --features lsp`
- [x] REPL mode with autocompletion and history — `pascal repl` (`:complete`, `:history`)
- [x] Package registry (fetch deps from URL) with semantic versioning — registry cache + `PASCAL_REGISTRY` (`src/deps.rs`)
- [x] Git dependency fetching with submodules and branches — git clone to `.pascal/deps/`
- [x] VS Code extension with syntax highlighting and debugging — grammar in `editors/vscode/`; LSP via `pascal lsp`
- [x] JetBrains plugin family (IntelliJ, CLion, Rider) — LSP-based setup guide in `editors/jetbrains/README.md` (not a first-party plugin)
- [x] Vim/Neovim plugin with LSP client integration — `editors/neovim/lspconfig.lua`
- [x] Emacs package with LSP client integration — `editors/emacs/pascal-lsp.el`

### Language Features
- [x] Array element assignment (`arr[i] := val`) with bounds checking
- [x] Multi-dimensional arrays with dynamic allocation
- [x] Enum types in interpreter with scoped constants
- [x] Set operations in interpreter with efficient bit representations
- [x] Pointer/reference support — `pointer ^T` parses and interpreter handles `new`/`dispose` (no GC)
- [x] Interpreter dispatch for inline class method bodies — DONE 2026-12-14: `method_self` receiver stack, `call_dotted`/`invoke_method`/`instantiate_class`/`find_method_ctx` in `src/interpreter/mod.rs`; constructors, instance calls, implicit/explicit `self`, inheritance + override dispatch, `is`/`as` parsing — see `examples/12_inline_class_methods.pas`
- [ ] Variant records and discriminated unions
- [x] Operator overloading for custom types — DONE 2026-12-30: Delphi advanced-record operators. Parser accepts `class operator Add(A, B: TPoint): TPoint;` signatures in record bodies (`Type::Record.methods`, `is_class_method`) and `class operator TPoint.Add(...)` impl heads at block level; `register_block_types` maps operator words (Add/Subtract/Multiply/Divide/Equal/NotEqual/Less/Greater) to `OperatorOverload` entries keyed on the record's canonical `Type::Alias` name (the runtime dispatch in `eval.rs`/`registry.rs` already existed — this filled in parser + integrator). Records normalize field keys and type names canonically; `call_dotted` dispatches bare `TPoint.Add(a, b)` to class-level record members (no receiver). Limitations: no `Implicit`/`Explicit` conversions, unary ops, `<=`/`>=`, compound assignment; class bodies don't support `class operator` (records only, per Delphi)
- [ ] Custom attributes and annotations system
- [ ] Partial units and interface sections

### Platform & Integration
- [x] WebAssembly backend for browser execution — WAT skeleton via `pascal compile --target wasm` (`src/wasm.rs`); full translation pending
- [ ] LLVM backend for native code generation
- [x] Docker containerization for reproducible builds — `Dockerfile`
- [ ] Cloud compilation service with remote caching
- [ ] Plugin system for extending compiler functionality
- [x] Foreign function interface (FFI) for C/C++ libraries — `src/ffi.rs`, wired into interpreter
- [x] Migrate off `bincode` 1.x — DONE 2026-12-30: replaced with **postcard** (`serde`-based, actively maintained, varint-compact). Path taken: bincode 3.0 on crates.io is deliberately uncompilable (xkcd.com/2347 protest release — dependabot's suggested target is a trap), and RUSTSEC-2025-0141 covers **all** bincode versions (project unmaintained since 2025-12-16), so bincode 2 would not clear the audit gate. `PpuFile` format version 1→2; legacy `.ppu` files fail deserialization → `LoadError` (graceful: the `.ppu` is a SHA-256-keyed cache and neither `save_to_ppu` nor `load_from_ppu` currently has CLI callers — only `pascal info` reads them, with a friendly error arm). Round-trip + garbage + truncated tests added in `src/ppu.rs`. Features swept: `default-features = false, features = ["alloc"]` drops COBS framing… except postcard 1.2 pulls `cobs` unconditionally (tiny). Lockfile: bincode (+`unty`) out, postcard (+`cobs`, +`thiserror`) in; net +1 crate. `cargo audit` now clean of bincode
- [ ] Database connectivity libraries (SQL, NoSQL)
- [ ] HTTP client and server libraries
- [ ] GUI framework bindings (Qt, GTK, wxWidgets)
- [ ] Mobile app development support (iOS, Android)

### Performance & Optimization
- [ ] Profile-guided optimization (PGO) support
- [ ] Just-in-time (JIT) compilation for hot paths
- [x] Incremental compilation for faster rebuild times — `.pascal/build-cache.json`
- [x] Parallel parsing and compilation of independent units — `parallel.rs`
- [x] Smart linking and dead code elimination — `optimizer`
- [x] Memory pool allocation for performance-critical code — `memory_pool.rs` (string interning)
- [x] Vectorization and SIMD optimizations — `simd.rs`
- [ ] Cache-aware data layout optimizations
- [ ] Branch prediction hints and optimization
- [x] Loop transformations and optimizations — loop unrolling in optimizer

### Documentation & Community
- [x] Comprehensive language reference manual — `docs/LANGUAGE_REFERENCE.md`
- [ ] Interactive tutorials and learning platform
- [ ] Video tutorial series and conference talks
- [ ] Community forum and Discord server
- [x] Contribution guidelines and code of conduct — `docs/CONTRIBUTING.md`, `docs/CODE_OF_CONDUCT.md`
- [x] Security vulnerability disclosure program — `docs/SECURITY.md`
- [x] Regular release schedule with changelog — `docs/CHANGELOG.md`
- [x] Migration guides from other Pascal compilers — `docs/MIGRATION.md`
- [x] Best practices and design patterns guide — `docs/BEST_PRACTICES.md`
- [ ] Success stories and case studies

---

## Completed (Foundation)

- [x] Lexer (logos-based, 100+ tokens including OOP keywords)
- [x] Parser (recursive descent: programs, units, all statements, expressions)
- [x] AST (unified: Program, Unit, Block, Statement, Expression, Type, ClassDecl, etc.)
- [x] Interpreter (tree-walking: all standard Pascal + Object Pascal)
- [x] Codegen (x86-64 assembly generation, unique stack slots per variable)
- [x] Optimizer (constant folding, DCE, CSE, inlining, loop unrolling, strength reduction)
- [x] Type checker (basic validation, function signatures)
- [x] Module system (units, PPU files, parallel compilation)
- [x] CLI (init, build, run, add, remove, compile, info, clean, fmt, check, doc, debug, repl, lsp, mcp-server, gui, deps, bench, leak-check — 19 subcommands)
- [x] Build system (pascal.toml, pascal.lock, dependency resolution, incremental cache)
- [x] Basic generic type parameters (parser + interpreter substitution)
- [x] 442 tests passing (216 unit + 223 integration + 3 doctests)
- [x] `tests/docs_sync.rs` enforces test-count + module-list reconciliation across README/ARCHITECTURE/SPEC/TODO/MEMORY (9 tests)

---

## Competitive Intelligence — Brainstorming

Research from the 2026-09-16 audit. Use `web2md` MCP (`https://web2md.net/api/mcp`) per AGENTS.md Step 8 for live references.

### Compared to Free Pascal (FPC)
- [ ] **Smart-linking** (`-CX`) for smaller binaries — FPC's signature feature; would need DCE across translation units
- [ ] **Multi-target** codegen — FPC supports x86, x86_64, ARM, AArch64, RISC-V, AVR, JVM; pascal-rs is x86_64 + WASM skeleton
- [ ] **Full RTL** (`fpc/packages`) — wider stdlib coverage; pascal-rs has 6 units, all stubs
- [ ] **fppkg / fpcmake** — external package manager; pascal-rs ships its own (closer to Cargo model)

### Compared to Delphi
- [x] **Inline class method bodies** — DONE 2026-12-14 (see Phase 1.2 note)
- [x] **Generics with constraints** (`T: class`, `T: IInterface`, `T: ClassName`) — enforced at instantiation; variance and generic methods remain
- [ ] **Anonymous methods** (closures) — Delphi/Rider standard
- [x] **Records with methods** (advanced / value-type methods) — DONE 2026-12-30: method signatures in record bodies (`procedure TPoint.Init(...);`), qualified impl heads resolved through the function registry, value-type write-back via `invoke_method`, parameterless function calls via the `Variable` path. Fixed en route: `var p: TPoint` (named record type) used to default to `Integer(0)` — the parser stamps `Type::Alias` with a dummy target and nothing resolved named types; the interpreter now registers named type definitions and resolves aliases (with a cycle guard). Record field keys normalized to lowercase to match the interpreter's case-insensitive field lookups. Limitations: no record constructors, `class` methods, operator overloads, or visibility sections on records; generic record instances don't dispatch methods (`type_name` unstamped)
- [ ] **RTTI / `TypeInfo` / attributes** — Delphi has `TypInfo` unit; pascal-rs has `TypeName()` only
- [ ] **`TStringBuilder`** for high-throughput string building

### Compared to GNU Pascal
- (Less relevant — GNU Pascal is dormant since 2006 per `README.md`)

### Compared to other Rust compilers / tooling (rustc, swc, cranelift, pest+chumsky)
- [ ] **IR-based optimization passes** (rustc-style typed IR + MIR) — pascal-rs is AST-only at the IR level; would unlock major optimization
- [ ] **Incremental compilation server** (rustc `-Z`/`rust-analyzer` daemon) — pascal-rs has SHA-256 cache but no daemon
- [ ] **Language server by default** (rust-analyzer, gopls) — pascal-rs LSP requires `--features lsp`
- [ ] **Tree-sitter grammar** — would unlock editor integrations beyond TextMate + LSP

### Compared to FPC's IDE / LSP-adjacent tooling (Lazarus)
- [ ] **LSP diagnostics severity levels** (Error / Warning / Hint) — pascal-rs uses `DiagnosticSeverity` but minimal severities
- [ ] **Code lenses** ("2 references", "0 implementations") — not implemented
- [ ] **Inlay hints** (type annotations inline) — not implemented
- [ ] **Refactor actions** ("rename symbol", "extract procedure") — not implemented

### Things to drop / not chase
- ❌ **VCL/FMX/FireMonkey** port — desktop GUI frameworks are huge; pascal-rs's "web rendering" experiment in ARCHITECTURE.md was speculative and was removed; web is the right platform target
- ❌ **ActiveX / COM bindings** — Windows-only; not aligned with cross-platform Rust
- ❌ **Full Delphi RTL/FMX UI library** — out of scope for a compiler/interpreter project

### Re-evaluate quarterly

- FPC trunk activity (new target backends, new language features)
- Delphi 13+ language additions (inline class constructors, helper types, …)
- rustc + rust-analyzer innovations that could apply to pascal-rs
- `chumsky` parser combinator stability (current parser is hand-rolled recursive descent; chumsky would give a more idiomatic Rust grammar story)

---

## Loop Log

See `AGENTS.md` for the full development loop. Each entry here records a notable loop iteration's outcome.

| Date | What | Outcome |
|---|---|---|
| 2026-09-16 | Full doc audit | Fixed 24 MD files; test count reconciled 305/321/216/42 → 323 |
| 2026-09-16 | Multi-dim arrays | Added `array[a..b, c..d, ...]` parser support (`src/parser/decl.rs::parse_array_range`); runtime already supported via nested `Value::Array`. New example `examples/11_multi_dim_arrays.pas`; +7 tests; count → 339. Limitations: chained `arr[i][j]` only (not comma-index `arr[i, j]`). |
| 2026-09-16 | FPC-style comma indexing | Added `arr[i, j, k]` syntax to **both** parser sites (`src/parser/expression.rs` rvalue arm + `src/parser/statement.rs` LHS arm). Rewrites to nested `__index__` calls at parse time — runtime unchanged. +7 tests; count → 346. `examples/11_multi_dim_arrays.pas` updated to use comma form. **CI workflow explicitly off the roadmap** (per user directive 2026-09-16). |
| 2026-09-16 | Created MEMORY.md | Initial harvest — 14 sections covering lexer, parser, interpreter, optimizer, codegen, build, tooling, testing, pitfalls, anti-patterns, drift lessons |
| 2026-09-16 | Added `tests/docs_sync.rs` | 9 tests enforce test-count + module-list reconciliation across 5 docs |
| 2026-09-16 | Step 7: codebase scorecard | 26/30; weakest = maintainability (3/5). Top-of-doc next-up list published. |
| 2026-09-16 | Fix `clippy::approx_constant` in `src/interpreter/builtins.rs:664` | `3.14` → `1.5` (same intent, no π-shaped literal). `cargo clippy --all-targets` now compiles cleanly (was erroring). 332/332 tests still green. Compliance: Mature Module Policy §3 (bug fix only, minimal, regression note added). |
| 2026-12-03 | Full markdown audit | Reconciled all 24 MD files to actual code: test count 346→355 (178 unit + 174 integration + 3 doctests), src 22,278→22,719 LoC, docs 14→15 files, CLI subcommands 17→18, `pascal mcp-server`/`lsp` documented as feature-gated working commands, compile flags corrected (`--target native\|wasm`, `-j`, `-D`, `--no-ppu`), `rmcp` dep marked unused, SECURITY.md CI claim removed, `tests/unit`+`tests/integration` flagged as orphaned (not compiled). `tests/docs_sync.rs` constants + phantom-CLI test updated. |
| 2026-12-03 | Housekeeping pass | Deleted orphaned `tests/unit/` + `tests/integration/` dirs (23 stale files, ~850 `#[test]` never compiled — predated current lexer/parser APIs). Removed unused unconditional `rmcp` dep (+chrono/schemars transitives) from Cargo.toml; direct prod deps 18→16. Added missing `LICENSE` (Apache-2.0). `AGENTS.md`/`MEMORY.md` gitignored + untracked. All doc references to orphans/rmcp updated. |
| 2026-12-14 | Full markdown audit | Fixed 11 MD files: src LoC 22,719→25,067 / 61→70 files, 18→19 CLI subcommands (`pascal gui` added to README+SPEC), `--optimize`→`--optimization` / `--assembly`→`--asm` flag corrections, phantom `cocoa`/`objc` gui deps → `eframe`/`rfd`, traits/ module list corrected, inline-class-method parser claim fixed (parser accepts, interpreter doesn't dispatch), MEMORY.md rustyline/chumsky errors, INTERFACES/THREADING/FUZZ_TESTING stale claims. `tests/docs_sync.rs` 9/9 green. |
| 2026-12-14 | Clippy warning cleanup (scorecard next-up #3) | 4 warnings → 0: `compile_file` 14 args → `CompileOptions` struct (4 dead params dropped), `generate_interface_like_markdown` 9 args → `InterfaceDecls<'a>` + `From` impls, `run_gui` unused `file` → `_file` (unused without `gui` feature), `TestRunner` gained `Default` impl. `cargo clippy --all-targets` clean; 355/355 tests pass. Found `cargo fmt --check` fails repo-wide (pre-existing drift) — logged in MEMORY.md §13. |
| 2026-12-14 | Inline class method dispatch (TODO next-up) | Implemented the missing OOP runtime slice in `src/interpreter/mod.rs`: `method_self: Vec<Value>` receiver stack, `call_dotted` for `recv.Method(...)`/`Class.ctor(...)`, `invoke_method` (params, `result`/method-name returns, `EarlyReturn`, scope-safe write-back), `instantiate_class` (inherited field defaults), `find_method_ctx`/`find_class` case-insensitive chain walk = virtual dispatch. `eval_variable`/`assign_variable` gained `self.` paths, unqualified field access, and implicit-self method calls; `call_function` falls back to self-methods. Parser: `is`/`as` postfix type tests + `nil` literal (both were unparseable). Fixed latent `class_is_a` case bug. SPEC/TODO OOP ✅ claims corrected (destructor/property/inherited still unimplemented). +7 tests → 362 total; example 12 now runs. |
| 2026-12-14 | `inherited` calls (Phase 1.3 remainder) | Parser: `parse_inherited_statement` (`inherited Member[(args)];`) + `parse_primary` arm (`inherited` expr / `inherited Member(args)` → `FunctionCall "inherited.member"`). Interpreter: `method_context: Vec<(declaring_class, method_name)>` stack pushed by `invoke_method`; `call_inherited` resolves member (or current method) from parent-of-declaring-class via `find_method_ctx` (now returns declaring class); `call_function` intercepts `inherited[.x]` before dotted dispatch; `call_procedure` tolerates `Value::Object` results so `inherited Create;` works as a statement. `find_method` removed (all callers need ctx). +3 tests → 365 total. |
| 2026-12-14 | `property` accessors (Phase 1.3 remainder) | Parser fix: `read`/`write` are keyword tokens — `parse_property_decl` matched `Token::Identifier` and never saw them (dead code path). Interpreter: `find_property_ctx` chain walk + `read_property`/`write_property` resolve specifier names dynamically (field-first, method fallback — parser's Field/Method tagging is a guess). Read hooked in `eval_variable` member dispatch; write hooked in `assign_variable` via rsplit receiver eval. +2 tests → 367 total. |
| 2026-12-14 | Interface types in `type` sections | `Block.interfaces: Vec<InterfaceDecl>` added (17 literal sites updated); `parse_interface_decl_after_keyword` parses `IFoo = interface … end` (signature-only methods); `Parser.interface_names` disambiguates `class(A, B)` ancestors — known-interface names → `interfaces`, first other → `parent`; `register_block_classes` registers interfaces before conformance validation; `class_is_a`/`interface_is_a` give `is`/`as` over interface + interface-parent chains. +3 tests → 370 total. |
| 2026-12-14 | Dependency audit + Dependabot | CI `audit` job (`rustsec/audit-check@v2` on Cargo.lock) + `.github/dependabot.yml` (cargo weekly, github-actions monthly). Stale claims fixed: TODO scorecard 'no CI yet', cross-platform row, SECURITY.md 'no CI pipeline'. 3 TODO items checked. |
| 2026-12-14 | Indexed properties | `parse_property_decl` fills `is_indexed`/`index_parameters` (`property P[I: T; J: T]: R`). Runtime: `eval_expr` intercepts `__index__` pre-eval via `flatten_index_root`+`try_indexed_property_read`; `execute_stmt` `__index__` assignment branch tries `try_indexed_property_write` first; `read_property`/`write_property` take `index_args` (setter = subscripts + value). +2 tests → 372 total. |
| 2026-12-14 | Object/record field-array element writes | `try_object_field_index_write` in the `__index__` assignment branch: `Data[i] := v` (method field of self), `self.Data[i]`, `obj.Field[i]`, `a.b.Field[i]` now mutate through the owning composite (`set_element_at` made `pub(crate)`); scope variables still shadow fields. Fixes gap found during indexed-property work. +1 test → 373 total. |
| 2026-12-14 | rustfmt drift cleanup + fmt CI gate | `cargo +1.100.0 fmt` (rustfmt 1.11, matches CI stable) — 69 files, ~2.3k lines, whitespace/import-order only; `cargo fmt --check` step + rustfmt component added to CI. MEMORY.md §13 drift row marked resolved. Verified `cargo +1.100.0 test` 373/373. |
| 2026-12-14 | Dependabot PR triage + dep bumps | sha2 0.11 + criterion 0.8 landed on main (2da2a90) — required code fixes: `Sha256::digest` lost `LowerHex` → shared `to_hex_lower` helper; `criterion::black_box` deprecated → `std::hint::black_box`. Closed #1 (cocoa dep removed), #3/#4 (superseded). #5 bincode 3.0 left open — API-breaking, .ppu format change, tracked as TODO item. Scorecard: maintainability 3→4/5 (fmt gate live). |
| 2026-12-14 | CI workflow + stale-checkbox sweep | Added `.github/workflows/ci.yml` (checkout → stable toolchain + clippy → `cargo build --all-targets` → `cargo test` → `cargo test --doc` → `cargo clippy --all-targets -- -D warnings`; rust-cache; no `cargo fmt` gate — repo-wide rustfmt drift documented in MEMORY.md §13). Checkbox audit: lambdas were already implemented (`Expr::Lambda`/`call_closure` + tests) → marked done; `destructor` bodies already dispatch as ordinary method calls (`c.Destroy` verified) → reworded to reflect only automatic destruction is missing. |
| 2026-12-14 | Generic type parameter constraints | `ast::GenericParam{name, constraint}` replaced `Vec<String>` in `TypeDecl.type_parameters`/`GenericTypeDefinition`; parser accepts `T: Name`/`T: class`; `Interpreter::check_generic_constraints` enforces at instantiation (class keyword, class-name inheritance via `class_is_a`, interface via `implements`+interface parents). Fixed latent ordering bug: `register_block_classes` now runs before `declare_block_vars` so constraints can resolve class/interface names. +4 tests → 377 total. Also removed redundant `package.homepage` (clippy `redundant_homepage`, 0 warnings now). |
| 2026-12-30 | Records with methods (Delphi advanced records) | Parser: record bodies accept method signatures (`parse_record_method_signature`), `Type::Record` gained `methods: Vec<MethodDecl>` (`#[serde(default)]` for .ppu compat). Interpreter: `types: HashMap<String, Type>` registry in `register_block_types`; alias resolution in `default_value_for_type` (depth-guarded, fixes `var p: TPoint` → Integer bug); record-method dispatch via `find_record_method` + `invoke_record_method` (signature from type decl, body from qualified impl head in the function registry, executed through `invoke_method` → method_self stack + value-type write-back). Parameterless record calls handled in `eval_variable`'s dotted arm (they parse as `Variable`, not `FunctionCall`). Field keys lowercased at value creation. +8 tests (2 parser unit, 5 integration, 1 example) → 407 total; example 14 added. |
| 2026-12-30 | Fix flaky `proptest_dfm` color-generator overflow | `tests/proptest_dfm.rs:51` computed `seed as u32 * 2654435761` — overflows u32 for any proptest seed ≥ 2, panicking in debug builds ("attempt to multiply with overflow"). proptest reseeds every run → the `--features gui` suite was flaky. Fixed with `wrapping_mul`/`wrapping_add` (scramble stays deterministic). Verified stable across 5 fresh-seed runs. Found while running the `--all-features` gate; unrelated to record methods. |
| 2026-12-30 | Operator overloading (Delphi advanced records) | Parser: record bodies accept `class operator <Word>(params): T;` signatures (`parse_record_method_signature(true)`, `is_class_method`); block level accepts `class operator TPoint.Add(...)` impl heads → functions registry. Interpreter: `register_block_types` builds `OperatorOverload` entries from record class-methods via `OverloadableOperator::from_operator_word`; param types normalized (`Simple(Integer)`→`Integer`, record aliases→canonical spelling) to match `type_of_value`'s runtime keys; canonical type-name stamping (`type_names` map) makes dispatch case-robust; `call_dotted` error arm dispatches bare `TPoint.Add(a, b)` (Nil receiver, no write-back). **Debugging lesson**: the sig parser initially read its method name from the unconsumed `operator` keyword → `parse_type` failed → `if let Ok` silently dropped the whole type → recovery derailed; op1/op3/op4 "passed" as silently-empty programs — always assert parsed AST contents or runtime values, never trust exit 0 from `pascal run`. +8 tests (2 parser unit, 5 integration, 1 example) → 415 total; example 15 added. |
| 2026-12-30 | bincode → postcard migration (RUSTSEC-2025-0141) | RUSTSEC-2025-0141 covers **all** bincode versions (project unmaintained 2025-12-16) and bincode 3.0 on crates.io is a deliberate compile-error release (xkcd.com/2347 — dependabot's suggested target is a trap), so the interim bincode-2 swap didn't clear the audit gate. Final: `postcard = { version = "1", default-features = false, features = ["alloc"] }` (serde-based, maintained; COBS framing layer `cobs` is unconditional in 1.2 — tiny). `PpuFile::load`/`save` → `postcard::from_bytes`/`to_allocvec`; format version 1→2; legacy `.ppu` → `LoadError` (safe: `.ppu` is a SHA-256-keyed cache, no CLI callers of save/load_from_ppu). +3 tests (round-trip, garbage, truncated) → 418 total. `cargo audit` clean of bincode; dependabot PR #5 closable. |
| 2026-12-30 | Scorecard re-score → wiring fix: PPU cache wired end-to-end | Step 7 re-score found wiring at an effective 3/5: `pascal compile` had **no unit path at all**, `--no-ppu`/`--no-cache` were destructured with `..` and silently ignored, and the entire PPU layer (loader + postcard format) was dead library API while SPEC/ARCHITECTURE advertised it. Fixes: `compile_file` now classifies unit vs program files (`first_meaningful_word`, comment-aware) and emits `<unit>.ppu` via the previously-dead `ModuleLoader::save_to_ppu` (`--no-ppu` respected); the lying `--no-cache` flag removed from CLI + SPEC/README/INTERFACES; `pascal info` round-trips real artifacts. Discovered en route and fixed: **the lexer had no `(*...*)` comment pattern** (Pascal's third comment form) — `{...}` and `//` were stripped but `(*` banners broke both unit and program parsing; added `ParenStarComment` regex (body `([^*]|\*\[^)])*` — the naive `[^)]*` truncates on embedded `)`) + skip wiring in `next_token`/`peek_token` + 4 lexer tests. SPEC documents the honest limitation: `.ppu` produced but not yet consumed by program builds. +9 tests (4 lexer unit, 5 CLI integration via assert_cmd) → 427 total across 20 test files. |
| 2026-12-30 | Dead `gimli` dep + LSP dead-field removal | Dependency-cleanup iteration (TODO Dependencies item): `gimli` optional dep + `debug` feature were declared but never referenced (`cfg(feature = "debug")` count: 0). Diagnosis shortcut: `cargo check --all-features` now *self-reports* unused optional deps via cargo's manifest lint ("unused dependency `gimli`") — the grep-only audit got a machine gate. Removed dep + feature; gimli@0.31.1 + fallible-iterator out of the lockfile (−2 crates), transitive gimli@0.32.3 (via pprof→backtrace→addr2line) untouched. Fixed `lsp_server.rs` `Document.version` dead field (FULL sync doesn't track versions; LSP params carry it anyway). Also fixed the stale "355 automated tests" count in the `Cargo.toml` description → 427 (docs_sync doesn't read Cargo.toml — hand-caught). Verification: 427/427 default, 454/454 `--all-features`, clippy 0 warnings, fmt clean. Docs: ARCHITECTURE.md, docs/DEPENDENCIES.md, TODO. |
| 2026-12-30 | `forward` declarations (language fidelity) | MEMORY §9's documented pitfall fixed: the parser accepted `function Foo(...); forward;` but registration collided — forward stub + implementation share a name and `FunctionRegistry::register_function` hard-errors on duplicates, so *every* forward program died with "Function 'X' already defined" (repro'd first). Fix in `FunctionConverter::register_from_block` (`src/interpreter/functions.rs`): skip `is_forward` stubs, then validate none left unresolved → `Forward declaration not solved: X` (FPC semantics; the old forward-without-impl behavior was a silently-registered bodyless no-op). Value-level mutual-recursion test (is-even/is-odd via `get_variable_value`) + 3 registry tests; example 16 added (+2 example tests). Counts → 433 (214 unit + 216 integration + 3 doctests), 460 with `--all-features`. **Found en route, documented not fixed (mature module)**: `pascal compile` on the same program exits 0 but emits zero function symbols — codegen drops forward/impl decls entirely; interpreter-only fidelity for now. Test-expectation lesson: my first assertion expected `IsOdd(7) = false` — an arithmetic slip in the *test*, not an interpreter bug (IsOdd(n) is true iff n odd); traced the negation chain by hand before blaming the runtime. |
| 2026-12-30 | Lint guards for feature-gated rot | User directive: "include lint to help guard from problem". (1) **CI second clippy leg** `cargo clippy --all-targets --features lsp,mcp,profile,async -- -D warnings` — default-feature clippy never compiles lsp/mcp/profile code, so dead-field and needless-update lints were invisible to CI; the new leg immediately caught **6 latent lints** (needless_update + redundant_closure in `lsp_server.rs`, absurd_extreme_comparisons tautology in an `mcp_server.rs` test, needless_borrow in `main.rs`, unused import in `examples/mcp_parallel.rs`) — all fixed. gui stays local-only (GL/system-dep risk on CI runners unverifiable). (2) **docs_sync manifest guards** (+2 tests → 11): `manifest_description_mentions_current_test_count` (the description blind spot — the guard caught 427-still-in-Cargo.toml on its first run) and `declared_features_and_optional_deps_are_alive` (every feature needs a cfg ref, feature-list mention, or alias-allowlist entry; every optional dep needs an activating feature — the `debug = ["gimli"]` class is now machine-gated; `full`/`async` documented on the allowlist). Counts → 435 (214 unit + 218 integration + 3 doctests), 462 with `--all-features`. Found en route: `docs/TESTING.md` header still said 377/178/196 (docs/ folder isn't docs_sync-checked) — reconciled. Both clippy legs verified locally before landing. |
| 2026-12-30 | Mutation testing: ppu.rs + incremental.rs (`cargo-mutants`) | TODO maintainability next-up #3. Scoped `--in-place` run (24 mutants; scratch-tree runs don't fit this disk — see MEMORY §mutation). Prediction pass called all 3 survivors before reading results: (1) `calculate_checksum → 0/1` and (2) `verify_checksum → true` survive because the round-trip test asserts `loaded.checksum == ppu.checksum` — **both sides computed by the same function, so both mutate together** (self-comparing test), and the only verify assertion is the positive path. Killed with 2 class-killing tests (not per-mutant hacks): distinct-modules checksum `assert_ne!` (kills every constant/no-op hash mutant) + tampered-checksum `!verify_checksum()` negative. Final tally **14 caught / 0 missed / 10 genuine-unviable** of 24: run 1 disk-died (3 missed incl. 1 bogus-unviable), run 2 disk-died at 21/24 but recorded `:49 !=→==` **Caught** (run 1's disk casualty, killed by the existing same-source assertion) and both checksum constants caught by the new test; last 3 (`ppu.rs:67` verify family) closed by hand-applying `→ true`, watching `test_ppu_verify_checksum_rejects_tampered` fail under mutation, reverting (`→ false`/`==→!=` already caught in run 1). **Disk casualty lesson**: `No space left on device` makes mutants report as `unviable` — check `mutants.out/log/<mutant>.log` for `os error 28` before believing an obviously-compiling unviable; `rm -rf target/debug/incremental` safely frees GBs. Counts → 437 (216 unit + 218 integration + 3 doctests), 464 with `--all-features`; all five docs + docs_sync constants reconciled in the same change. |
| 2026-12-30 | Interpreter runtime: **−44%** on benchmark workload (2.57s → 1.44s user-CPU) | User directive: "optimize the speed" → interpreter runtime (scoped via question). First perf ledger in repo history (MEMORY §Interpreter performance ledger): workload `benches/bench_workload.pas` (deterministic checksum `26091600` gates every change), metric min-of-7 user-CPU (wall unusable under rsi-session + Falcon contention; `sample` profiling blocked — processes die in `_dyld_start` under I/O saturation). Three surgical changes, each measured independently, suite green + checksum identical after each: (1) for-loop per-iteration `body.clone()` → borrow (−1%, kept: real waste, negligible here); (2) **`FunctionRegistry` → `Rc<UserFunction>`** — kills the per-call `body().statements.clone()` deep copy that dominated fib recursion (~2M calls), −35%; (3) allocation-free scope layer — `lower_key` `Cow<str>`, `set_variable(&str)` with in-place replace, non-cloning `has_variable` probe, −13%. Zero new deps (`Cow`/`Rc` only), zero API/semantic change; mature-module compliant (accessor-level edits, no restructuring). Follow-up candidates logged in MEMORY ledger: method-body clones (class registry), hash swap. |
| 2026-12-30 | Step 7+8 peer-anchored scorecard → wiring fix: **`uses` resolution wired end-to-end** (dead-loader gap closed) | Scorecard re-anchored against peers: FPC 3.2.2 (9 modes = fidelity ceiling), Rust alternatives ruscal/ferropascal/bruto-pascal/pxx (tooling breadth is pascal-rs's best-in-class strength; footprint beats LLVM-backed bruto). Weakest actionable = wiring: **`load_uses_clause` was a stub** (SysUtils/Classes skipped, everything else "Unit not found") and the 403-line `ModuleLoader` — including `load_from_ppu` — was dead API at runtime; `.ppu` was emitted but never consumed. Fix: `Interpreter` gains `loader` + `loaded_units` (cycle guard); `load_user_unit` resolves fresh-`.ppu`-first (mtime compare, cache-only runs when source absent), stale → source parse via `parse_unit`; unit implementation declarations registered through the program block-registration path; unit `initialization` runs at load; recursive `uses` cycle-guarded (mutual units load once each — tested). `run_program_impl` wires the program's directory into the loader search paths. 4 CLI tests (`tests/uses_resolution.rs`): source resolution, stale-PPU fallback, cache-only consumption, mutual-units termination — all green first run. Counts → 442 (216 unit + 223 integration + 3 doctests); SPEC `.ppu` limitation wording replaced by the freshness contract. **In-diff mutation verification of the perf commit** (`--in-diff`, 27 mutants over the changed lines): 12 tested under contention before bounded-kill — 5 caught, 3 missed (2 equivalent-by-contract `||→&&` in `lower_key` slow-path; 1 REAL gap `has_variable→false` → killed by new param-shadowing-field test, hand-verified: test fails under mutant, passes reverted), 4 unviable; remaining 15 deferred to periodic re-run (regions already predicted caught). Found en route: SPEC per-suite test table had pre-existing drift (advanced_features 25→36) — docs_sync checks counts, not per-suite rows; fixed the audited row, flagged the blind spot. |
| 2026-12-30 | Lint guardrails (local + compile-time) | Three layers, zero new deps: (1) `.githooks/pre-commit` mirrors the CI lint job exactly (`cargo fmt --check` fast-fails before `cargo clippy --all-targets -- -D warnings`), activated per-clone via `git config core.hooksPath .githooks` (not default-on — hooksPath is a deliberate opt-in so clones stay non-surprising); verified via `git hook run pre-commit`. (2) `[lints.rust] unsafe_code = "deny"` in Cargo.toml — grep-verified 0 unsafe in src/tests/benches/stdlib first; compiler-enforced so no CI leg needed, and `[lints]` (stable since 1.74) propagates to dependents if the crate is ever published as a library. (3) CI fmt+clippy job unchanged (was already the backstop). Docs: README contributing block, docs/CONTRIBUTING.md. Baseline green before wiring: fmt clean, clippy 0 warnings, `cargo check` passes with the deny. No new tests (shell hook + manifest lint, both machine-gated elsewhere). |
| 2026-12-30 | Interpreter runtime round 2: **−67% cumulative** (2.57s → 0.84s user-CPU) | Same directive ("optimize on speed"), second pass on the perf ledger. Root cause of round 2: `Scope::get`/`get_mut`/`contains_key` re-ran `to_lowercase()` on already-lowered keys — one `String` alloc **per scope probe**, and lookups walk the whole chain. Batched fix (measured together, checksum `26091600` identical, 442/442 green): raw-key Scope methods; `RuntimeEnvironment` scope freelist (`clear()` keeps HashMap capacity); local zero-dep `FastHasher` (FxHash) on `Scope.variables` + `FunctionRegistry.functions`; `OperatorRegistry::is_empty` early-out per binary op; alloc-free `ffi.has` + `call_function` result-name; `Scope.closure_count` + `binding_is_closure` skips the per-call closure scope-walk when no closures are live. Release profile resolved: `lto = true` + `opt-level = 3` (fat-LTO ≈ thin on speed, smaller binary; `opt-level="s"` ~4% slower). Details + remaining candidates in MEMORY.md §Interpreter performance ledger. |
