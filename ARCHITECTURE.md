# Architecture - pascal-rs Pascal Compiler

## Overview

pascal-rs is a Pascal compiler and interpreter in a single Rust crate. It provides lexing, parsing, optimization, x86-64 code generation, and a tree-walking interpreter. The project is incrementally adding Object Pascal (Delphi/Lazarus) features.

## Project Structure

```
pascal-rs/
├── src/                           # 25,435 lines of Rust across 70 files
│   ├── main.rs                    # CLI entry point (clap dispatch: 19 subcommands)
│   ├── lib.rs                     # Library root, re-exports, public API
│   │
│   ├── lexer.rs                   # Lexer (logos-based, single-quoted strings, 100+ tokens)
│   ├── tokens.rs                  # Token definitions (TokenKind + helpers)
│   ├── ast.rs                     # Unified AST (Program, Unit, Block, Statement, Expression, Type, ClassDecl)
│   ├── error.rs                   # Error types: CompilerError, ParseError, CompileResult
│   ├── enhanced_error.rs          # Diagnostic infrastructure: SourceManager, Diagnostic, ErrorReporter
│   ├── error_suggestions.rs       # "Did you mean …?" suggestions via strsim
│   ├── error_conversions.rs       # Error type adapters
│   │
│   ├── parser/                    # Recursive descent parser
│   │   ├── mod.rs                 # Parser core: advance, peek, check, consume, synchronize
│   │   ├── expression.rs          # Precedence-climbing expression parser (binary, unary, primary)
│   │   ├── statement.rs           # Statement parser (if, while, for, repeat, case, try, raise, begin/end)
│   │   └── decl.rs                # Declaration parser (program, unit, const, type, var, function, procedure, class)
│   │
│   ├── interpreter/               # Tree-walking interpreter
│   │   ├── mod.rs                 # Interpreter core (Interpreter { scopes, functions, … })
│   │   ├── value.rs               # Value enum + Scope + FunctionValue
│   │   ├── runtime.rs             # RuntimeEnvironment
│   │   ├── scoping.rs             # ScopeManager (push/pop/resolution)
│   │   ├── functions.rs           # UserFunction, FunctionRegistry
│   │   └── builtins.rs            # BuiltinRegistry + Builtins + create_default_registry
│   │
│   ├── optimizer/                 # Optimization passes (modular pipeline)
│   │   ├── mod.rs                 # Optimizer (const fold, DCE)
│   │   ├── passes.rs              # Concrete pass implementations
│   │   ├── advanced.rs            # CSE, inlining, loop opts, strength reduction
│   │   └── modular_pipeline.rs    # OptimizationPipeline, OptimizationPass trait
│   │
│   ├── unit_codegen.rs            # x86-64 Intel-syntax assembly generation
│   ├── register_allocator.rs      # Graph-coloring register allocation
│   │
│   ├── type_checker.rs            # Type validation
│   ├── symbol_table.rs            # Symbol scope management
│   ├── optimized_symbol_table.rs  # Fast-path symbol table
│   ├── advanced_types.rs          # Generics, arrays, records, operator overloading
│   ├── constant_eval.rs           # Compile-time constant folding
│   ├── conditional_compile.rs     # {$ifdef}/{$define} directive handling
│   │
│   ├── build_system.rs            # Package manager & build system
│   ├── deps.rs                    # Dependency resolution (path/git/version)
│   ├── ppu.rs                     # Precompiled unit cache (.ppu format, postcard)
│   ├── incremental.rs             # SHA-256 cache invalidation
│   ├── loader.rs                  # Unit / module loader (thread-safe)
│   ├── parallel.rs                # rayon-based parallel compilation (ParallelConfig, ParallelCompiler, ProgressTracker, CompilationWorker)
│   │
│   ├── formatter/                 # Code formatter (`pascal fmt`)
│   ├── docgen.rs                  # Documentation generator (`pascal doc`)
│   ├── debugger.rs                # REPL debugger (breakpoints, watch)
│   ├── leak_check.rs              # Heap leak analysis
│   ├── repl.rs                    # Interactive read-eval-print loop
│   ├── ide.rs                     # IDE-facing helpers (completion/hover for LSP)
│   ├── interfaces.rs              # Interface declaration parsing
│   ├── reflection.rs              # Runtime type introspection (TypeName())
│   ├── ffi.rs                     # Foreign function interface
│   ├── memory_pool.rs             # String interning pool
│   ├── wasm.rs                    # WebAssembly target scaffolding (WAT skeleton)
│   ├── profile.rs                 # CPU profiling via pprof (feature-gated)
│   ├── simd.rs                    # SIMD intrinsics
│   ├── bench.rs                   # Interpreter benchmark harness
│   │
│   ├── lsp_server.rs              # Language server (feature-gated: `--features lsp`)
│   ├── mcp_server.rs              # MCP server types (feature-gated: `--features mcp`)
│   ├── gui/                       # Visual IDE (feature-gated: `--features gui`)
│   │   ├── mod.rs                 # GUI entry point
│   │   ├── editor.rs              # Code editor pane
│   │   ├── runner.rs              # Run/compile integration
│   │   └── designer/              # Form designer (canvas, codegen, inspector, model, preview)
│   │
│   ├── traits/                    # Public trait abstractions
│   │   ├── mod.rs
│   │   └── lexer.rs               # LexerCapability, TokenValidator, TokenStream traits
│   └── utils/                     # Helpers (ast_helpers, block, string_utils)
│       ├── mod.rs
│       ├── ast_helpers.rs         # binop(), unop(), var(), call(), literal helpers
│       ├── block.rs               # Block::empty(), Block::with_statements()
│       └── string_utils.rs        # escape, unescape, case conversion
│
├── tests/                         # 218 integration tests across 20 files
│   ├── run_example_tests.rs       # 21 example-pipeline tests
│   ├── run_integration_tests.rs   # 10 end-to-end CLI tests
│   ├── run_compiler_tests.rs      # 13 codegen tests
│   ├── run_complex_validation_tests.rs # 9 complex validation tests
│   ├── run_interpreter_tests.rs   # 38 interpreter tests
│   ├── run_simple_compiler_tests.rs    # 22 parser tests
│   ├── run_simple_interpreter_tests.rs # 13 simple interpreter tests
│   ├── run_type_checker_tests.rs  # 10 type checker tests
│   ├── run_generics_tests.rs      # 4 generics tests
│   ├── proptest_lexer.rs          # Property-based lexer fuzzing (2 tests)
│   ├── proptest_parser.rs         # Property-based parser fuzzing (2 tests)
│   ├── advanced_features_tests.rs # 19 Object Pascal feature tests
│   ├── interpreter_edge_cases.rs  # 3 boundary tests
│   ├── contract_tests.rs          # 3 contract / API tests
│   ├── basic_test.rs              # 1 smoke test
│   ├── load_compile_test.rs       # 2 unit loading tests
│   ├── main_validation.rs         # 1 CLI entry validation
│   ├── test_harness.rs            # 5 test harness helpers
│   ├── docs_sync.rs               # 9 doc-consistency tests (test counts, CLI surface)
│
├── examples/                      # 16 numbered end-to-end .pas programs + extras
├── stdlib/                        # Standard library units (System, SysUtils, Math, Strings, Classes, Core)
├── docs/                          # 15 supplementary docs (best practices, fuzz, …)
├── benches/                       # Criterion benchmarks (interpreter_bench.rs)
├── editors/                       # Editor integrations (vscode, neovim, emacs, jetbrains)
├── syntaxes/                      # TextMate grammar (pascal.tmGrammar.json)
├── runtime/                       # Runtime support (minipas_runtime.{c,h})
├── Cargo.toml                     # Package metadata + features (lsp, mcp, gui, profile, debug, async, full)
├── Cargo.lock
├── pascalfmt.toml                 # Default formatter config
├── Dockerfile                     # Reproducible build container
├── README.md
├── LICENSE
├── ARCHITECTURE.md                # This file
├── SPEC.md                        # Language and CLI specification
├── TODO.md                        # Development roadmap
├── MEMORY.md                      # Institutional knowledge and pattern library
└── AGENTS.md                      # Agent development loop
```

## Compilation Pipeline

```
Source (.pas) → Lexer (logos) → Parser (recursive descent) → AST
                                                          │
                                  ┌───────────────────────┼────────────────────────┐
                                  ▼                       ▼                        ▼
                            Interpreter             Optimizer                 Type Checker
                         (tree-walking)         (const fold, DCE, CSE,        (basic validation)
                          Value, Scope,          inlining, strength reduction)
                          BuiltinRegistry)                │
                                  │                        │
                                  ▼                        ▼
                            Direct Output         Code Generator → x86-64 Assembly (.s)
                                                  (unit_codegen.rs +
                                                   register_allocator.rs)
                                                          │
                                                          ▼
                                                  NASM/GCC → binary
                                                          │
                                                          ▼
                                                   PPU cache (postcard)
                                                   for downstream units
```

## Key Types

### AST (`src/ast.rs`)
- `Program { name, uses, block }` — top-level program
- `Unit { name, uses, interface, implementation }` — Pascal unit
- `Block { consts, types, vars, procedures, functions, statements }` — declaration block
- `Statement` — enum: Assignment, If, While, For, Repeat, Case, ProcedureCall, Block, Try, Raise, Exit, With, Break, etc.
- `Expression` — enum: Literal, Variable, BinaryOp, UnaryOp, FunctionCall, Inherited, Is, As, ArrayIndex, FieldAccess, etc.
- `Type` — enum: Simple, Array, Record, Pointer, Alias, Set, Class, Generic, GenericInstance, …
- `ClassDecl { name, parent, interfaces, fields, methods, properties }` — Object Pascal class
- `MethodDecl` — method with virtual/override/abstract/constructor/destructor flags
- `PropertyDecl` — property with read/write specifiers
- `TypeDecl { name, type_definition, visibility, type_parameters }` — type declaration; `type_parameters` enables generic types such as `TList<T> = array of T`
- `Type::Generic { name, constraints }` and `Type::GenericInstance { base_type, type_arguments }` — generic type parameter and concrete instantiation
- `ExceptClause { exception_type, variable, body }` — exception handler

### Lexer (`src/lexer.rs`, `src/tokens.rs`)
- `Lexer<'a>` — logos-based tokenizer with `SourceLocation` (line/column)
- 100+ `TokenKind` variants covering keywords, operators, literals, delimiters
- Single-quoted strings, all Pascal numeric literal forms

### Parser (`src/parser/`)
- `Parser<'a>` — recursive descent parser with single-token lookahead
- `parse_program()` → `Program`
- `parse_unit()` → `Unit`
- `parse_block()` → `Block` (const, type, var, function, procedure sections)
- `parse_statement()` → dispatches to if/while/for/repeat/case/try/raise/with/exit/break/begin/identifier
- `parse_expression()` → precedence-climbing with binary/unary/primary
- `parse_class_decl()` → class with visibility sections, methods, properties

### Interpreter (`src/interpreter/`)
- `Interpreter { scopes, functions, builtin_registry, classes, generic_types, … }` — interpreter state
- `Value` — enum: Integer, Real, Boolean, Char, String, Nil, Array, Record, Object, Set
- `Scope { variables }` — variable scope with HashMap
- `ScopeManager` — push/pop scope with chain resolution
- `BuiltinRegistry` — registered built-in procedures and functions (write/writeln/readln/inc/dec/halt/abs/sqr/sqrt/sin/cos/ln/exp/round/trunc/ord/chr/length/copy/concat/pos/upcase/lowercase/inttostr/strtoint/odd/succ/pred/power/setlength/high/low/random/…)
- `EarlyReturn` — exception-as-control-flow for `exit(value)`
- Method dispatch via `method_self` receiver stack + `find_method` inheritance-chain walk (most-derived wins); no vtable — see `src/interpreter/mod.rs`
- `is`/`as` walks inheritance chain

### Code Generator (`src/unit_codegen.rs`)
- `UnitCodeGenerator` — generates x86-64 Intel-syntax assembly
- **Stack-frame allocation rule**: each unit-level variable gets a unique stack offset (8, 16, 24, …); never share `rbp - N`
- Float support (XMM registers), string support (`.data` section)
- `generate_program` API for top-level compilation
- `arr[i] := val` emits a placeholder comment and continues (full indexing TBD)

### Optimizer (`src/optimizer/`)
- `Optimizer` — top-level entry point
- `OptimizationPass` trait in `modular_pipeline.rs`
- `OptimizationPipeline` — ordered run of passes
- Passes: const fold, DCE, CSE, inlining, strength reduction, loop unrolling
- `-O0` (none) through `-O3` (aggressive)

### Build System (`src/build_system.rs`)
- `BuildSystem` — coordinates `pascal.toml` manifest, dependency resolution, topological build order
- `pascal.toml` schema: `[package]`, `[dependencies]`, `[build]`, `[profile.dev]`, `[profile.release]`, `[features]`
- `pascal.lock` lockfile with SHA-256 source checksums
- `.pascal/build-cache.json` for incremental compilation
- `.pascal/deps/<name>` for git deps; `.pascal/registry/<name>-<version>/` for registry cache
- `PASCAL_PROFILE` and `PASCAL_REGISTRY` env vars override defaults

## Design Principles

- **DRY**: Single unified `ast.rs`; `interpreter/` modularized into value / runtime / scoping / functions / builtins + registry / exec / eval / calls / ops impl splits; parser declarations split into decl / decl_units / decl_classes / decl_procs / decl_types
- **KISS**: Single crate, simple module boundaries, trait-based extensibility
- **Testability**: 214 inline unit tests + 218 integration tests + 3 doctests = 435 tests; trait-based interfaces for swappable backends
- **Performance**: `logos` for lexing, `rayon` for parallel compilation, SHA-256 incremental cache
- **Mature module policy**: lexer, parser, ast, interpreter/value, optimizer, unit_codegen, build_system are frozen — extend via new modules, don't reshape

## Dependencies

| Crate | Purpose |
|---|---|
| `logos` | Lexer / tokenization |
| `clap` | CLI argument parsing (derive) |
| `anyhow` / `thiserror` | Error handling |
| `serde` / `serde_json` / `postcard` / `toml` | Serialization (PPU, manifests, lockfile, MCP types) |
| `rayon` / `num_cpus` | Parallel compilation |
| `colored` | Terminal output styling |
| `strsim` | "Did you mean …?" suggestions |
| `sha2` | Lock-file checksums |
| `rand` | Built-in `random` |
| `pulldown-cmark` | Markdown rendering (docgen) |
| `notify` | File-watcher for `--watch` mode |
| `tower-lsp`, `tokio` | Language server (optional, `lsp` feature) |
| `eframe`, `rfd` | Desktop GUI IDE (optional, `gui` feature) |
| `pprof` | CPU profiling flamegraph (optional, `profile` feature) |

Dev: `assert_cmd`, `predicates`, `tempfile`, `assert_matches`, `proptest`, `criterion`.

## Related Documentation

- [SPEC.md](./SPEC.md) — Language and CLI specification
- [TODO.md](./TODO.md) — Development roadmap and backlog
- [MEMORY.md](./MEMORY.md) — Institutional knowledge and pattern library
- [README.md](./README.md) — Project introduction and quick start
- [AGENTS.md](./AGENTS.md) — Agent development loop
- [docs/](./docs/) — Supplementary docs (best practices, dependency matrix, language reference, security, testing, threading, interfaces, MCP integration, fuzz testing, migration)
