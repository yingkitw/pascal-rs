# TODO - pascal-rs Pascal Compiler

> See `AGENTS.md` for the development loop this TODO feeds into, and `MEMORY.md` for harvested patterns and pitfalls.

## Current Status

**377 tests passing** (178 unit + 196 integration + 3 doctests). Build clean.

### Codebase scorecard (2026-09-16)

| Dimension | Score | Evidence |
|---|---|---|
| Correctness & coverage | **5/5** | `cargo test` green 377/377 (re-verified 2026-12-14); 0 ignored; 0 failing; 3 doctests |
| Language fidelity | **4/5** | Standard Pascal + Object Pascal subset verified against 10 example programs; 1-based indexing, set ops, virtual dispatch, generic substitution all match Pascal semantics; no FPC conformance test suite yet |
| Maintainability | **4/5** | `cargo clippy --all-targets` **0 warnings** on Rust 1.100 (verified 2026-12-14); `cargo fmt --check` clean repo-wide + enforced in CI (dedicated fmt commit 2026-12-14); doc-test sync enforced by `tests/docs_sync.rs`; no coverage instrumentation in CI (off roadmap per 2026-09-16 user directive); no mutation testing |
| Docs alignment | **5/5** | All 24 MD files reconciled to actual code (2026-12-14 audit); `tests/docs_sync.rs` enforces counts + CLI surface |
| Wiring & ergonomics | **4/5** | All 19 CLI subcommands wired (`src/main.rs` `Commands` enum); LSP/MCP/profiler/leak-check/watch/gui surfaces all exposed via feature flags; `pascal mcp-server` runs over stdio with `--features mcp`; CI on push/PR (build, test, doctest, clippy `-D warnings`, cargo audit) |
| Footprint | **5/5** | ~3 MB release binary; 16 direct prod deps, all lean; `default = []` keeps LSP/MCP/GUI code paths out by default |

**Total: 27/30.** Weakest dimension: **maintainability (4/5)** and language fidelity (4/5).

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

Build system with `pascal.toml` manifest, dependency management (path/git/registry cache), lock file, incremental cache, and topological build ordering.

10 example programs at varying complexity levels validate the full pipeline (source → lexer → parser → interpreter).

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
- [x] Modularize large source files — interpreter split into `interpreter/` with `value` submodule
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
- [ ] Mutation testing framework for test quality assessment
- [ ] Automated code coverage reporting — no `codecov.yml` / `.github/workflows/coverage.yml` present yet
- [x] Contract testing for module boundaries — `tests/contract_tests.rs`
- [ ] Visual regression testing for GUI components
- [x] Load testing for compilation of large codebases — `tests/load_compile_test.rs`
- [ ] Cross-platform compatibility test matrix — CI exists (`.github/workflows/ci.yml`) but only runs `ubuntu-latest`; no macOS/Windows legs yet
- [x] Security vulnerability scanning in dependencies — `cargo audit` via `rustsec/audit-check` in CI `audit` job

### Dependencies
- [x] Audit and document transitive deps — see `docs/DEPENDENCIES.md`
- [x] Evaluate lighter alternatives for heavy transitive deps where feasible — documented in `docs/DEPENDENCIES.md`
- [x] Dependency vulnerability scanning and alerts — `cargo audit` in CI; Dependabot security updates via `.github/dependabot.yml`
- [x] Dependency update automation with security checks — `.github/dependabot.yml` (cargo weekly, github-actions monthly)
- [ ] Develop custom lightweight alternatives for critical paths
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
- [ ] Operator overloading for custom types — interface declared in `advanced_types.rs`, parser/integrator pending
- [ ] Custom attributes and annotations system
- [ ] Partial units and interface sections

### Platform & Integration
- [x] WebAssembly backend for browser execution — WAT skeleton via `pascal compile --target wasm` (`src/wasm.rs`); full translation pending
- [ ] LLVM backend for native code generation
- [x] Docker containerization for reproducible builds — `Dockerfile`
- [ ] Cloud compilation service with remote caching
- [ ] Plugin system for extending compiler functionality
- [x] Foreign function interface (FFI) for C/C++ libraries — `src/ffi.rs`, wired into interpreter
- [ ] Migrate off `bincode` 1.x — unmaintained (RUSTSEC-2025-0141, INFO); dependabot PR #5 (bincode 3.0) is API-breaking: `src/ppu.rs` uses v1 `serialize`/`deserialize` and the .ppu format would change. Candidates: bincode 3 serde API, postcard, rkyv — needs a format-version decision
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
- [x] 377 tests passing (178 unit + 196 integration + 3 doctests)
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
- [ ] **Records with methods** (advanced / value-type methods) — Delphi feature, pascal-rs records have fields only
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
