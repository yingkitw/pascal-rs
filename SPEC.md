# SPEC - pascal-rs Pascal Compiler

## Overview

pascal-rs is a Pascal compiler and interpreter written in Rust. It provides:
- **Interpreter** (`pascal run`) — tree-walking execution of Pascal programs (primary mode)
- **Compiler** (`pascal compile`) — x86-64 assembly generation (secondary mode)
- **Build system** (`pascal init` / `build` / `add` / `remove`) — package manager over `pascal.toml` and `pascal.lock`

The project is incrementally adding **Object Pascal** (Delphi/Lazarus) features: classes, inheritance, exceptions, and generics.

## CLI Commands

| Command | Description | Status |
|---------|-------------|--------|
| `pascal init <name> [--template default\|library\|console]` | Scaffold a new project | ✅ Working |
| `pascal build [-v\|--quiet] [--optimize N]` | Compile all units in topological order | ✅ Working |
| `pascal run [file]` | Interpret a file, or build + run project | ✅ Working |
| `pascal run --watch` | Re-run on file change | ✅ Working |
| `pascal run --profile [--profile-output cpu.svg]` | Generate pprof flamegraph (requires `--features profile`) | ✅ Working |
| `pascal run --leak-check` | Detect unreleased heap values | ✅ Working |
| `pascal compile <file> -S` | Emit x86-64 Intel-syntax assembly | ✅ Working |
| `pascal add <dep> [-V ver \| --path p \| --git url]` | Add dependency to manifest + lock | ✅ Working |
| `pascal remove <dep>` | Remove dependency | ✅ Working |
| `pascal info <file.ppu>` | Inspect a PPU file | ✅ Working |
| `pascal clean [dir]` | Remove build artifacts | ✅ Working |
| `pascal check <file>` | Parse-only validation | ✅ Working |
| `pascal fmt [paths] [--check]` | Format or check formatting | ✅ Working |
| `pascal doc [--format md\|html]` | Generate documentation | ✅ Working |
| `pascal debug <file> [-b proc] [-w var]` | REPL debugger (breakpoints, watch) | ✅ Working |
| `pascal repl` | Interactive read-eval-print loop | ✅ Working |
| `pascal lsp` | Language server on stdio (requires `--features lsp`) | ✅ Working |
| `pascal deps [--tree]` | Show project dependencies / graph | ✅ Working |
| `pascal bench <file> [-n iters] [-v]` | Run interpreter benchmarks | ✅ Working |
| `pascal leak-check <file> [--strict] [-v]` | Static heap leak analysis | ✅ Working |
| `pascal mcp-server` | **Planned** — MCP server is currently exposed as a Rust API (`pascal::McpServer`, with `--features mcp`); see `examples/mcp_parallel.rs` | ⚠️ Library-only |

### Global Flags

| Flag | Description |
|------|-------------|
| `-o, --output <DIR>` | Output directory |
| `-O, --optimize <0..3>` | Optimization level |
| `-v, --verbose` | Verbose output |
| `-q, --quiet` | Minimal output |
| `-S, --assembly` | Generate assembly output |
| `-d, --debug` | Debug information |
| `-I, --include <DIR>` | Add unit search path |
| `--no-cache` | Disable PPU caching |
| `--parallel` | Parallel compilation |
| `--threads <N>` | Number of compilation threads (0 = auto) |
| `-t, --target <x86_64\|wasm>` | Codegen target |

---

## Language Features

### Data Types (Parser + Interpreter)

| Type | Parser | Interpreter | Codegen |
|------|--------|-------------|---------|
| `integer` (i64) | ✅ | ✅ | ✅ |
| `real` (f64) | ✅ | ✅ | ✅ |
| `boolean` | ✅ | ✅ | ✅ |
| `char` | ✅ | ✅ | ⚠️ partial |
| `string` | ✅ | ✅ | ✅ |
| `array` (dynamic, multi-dim via chained indexing `arr[i][j]`) | ✅ | ✅ | ⚠️ partial |
| `record ... end` | ✅ | ✅ | ⚠️ partial |
| `set of T` | ✅ | ✅ | ❌ |
| `enum` | ✅ | ✅ | ❌ |
| `pointer ^T` | ✅ | ✅ | ❌ |
| `class` (single inheritance) | ✅ | ✅ | ❌ |
| `file of T` | ✅ AST only | ❌ | ❌ |
| generic `TList<T>` (arrays/records) | ✅ | ✅ basic | ❌ |

### Statements (Parser + Interpreter)

| Statement | Parser | Interpreter |
|-----------|--------|-------------|
| `:=` assignment | ✅ | ✅ |
| `if/then/else` | ✅ | ✅ |
| `while/do` | ✅ | ✅ |
| `for/to/downto/do` | ✅ | ✅ |
| `repeat/until` | ✅ | ✅ |
| `case/of/else/end` (with `when` guards) | ✅ | ✅ |
| `begin/end` block | ✅ | ✅ |
| procedure call | ✅ | ✅ |
| `record.field` / `obj.field` / `obj.Method()` access | ✅ | ✅ |
| `arr[i]` / `s[i]` indexing | ✅ | ✅ |
| `try/except/finally` | ✅ | ✅ |
| `raise` / bare `raise;` re-raise | ✅ | ✅ |
| `with` | ✅ | ✅ |
| `exit` / `exit(value)` | ✅ | ✅ |
| `break` | ✅ | ✅ |
| `goto/label` | ✅ AST only | ❌ |

### Expressions

| Expression | Parser | Interpreter |
|------------|--------|-------------|
| Arithmetic: `+`, `-`, `*`, `/`, `div`, `mod` | ✅ | ✅ |
| Comparison: `=`, `<>`, `<`, `>`, `<=`, `>=` | ✅ | ✅ |
| Logical: `and`, `or`, `not`, `xor` | ✅ | ✅ |
| Bitwise: `shl`, `shr` | ✅ | ✅ |
| String concatenation: `+` | ✅ | ✅ |
| String indexing: `s[i]` (1-indexed) | ✅ | ✅ |
| Array indexing: `arr[i]` | ✅ | ✅ |
| Multi-dim array indexing: `arr[i, j]` (FPC-style comma, any depth) | ✅ | ✅ |
| Unary: `-`, `+`, `not` | ✅ | ✅ |
| Function calls (incl. variadic `writeln`) | ✅ | ✅ |
| Parenthesized `(expr)` | ✅ | ✅ |
| `inherited` calls | ✅ | ✅ |
| `is` / `as` runtime type checks | ✅ | ✅ |
| `sizeof` | ✅ AST only | ❌ |
| `@` (address-of) | ✅ AST only | ❌ |

### Declarations

| Declaration | Parser | Interpreter |
|-------------|--------|-------------|
| `program` header | ✅ | ✅ |
| `uses` clause | ✅ | ✅ |
| `const` section | ✅ | ✅ |
| `type` section | ✅ | ✅ |
| `var` section (comma names) | ✅ | ✅ |
| `function` with params/return | ✅ | ✅ |
| `procedure` with params | ✅ | ✅ |
| nested functions/procedures | ✅ | ✅ |
| `forward` declarations | ✅ | ❌ |
| `unit` (interface/implementation) | ✅ | ✅ |

### Object Pascal

| Feature | Parser | Interpreter |
|---------|--------|-------------|
| `class` declaration | ✅ | ✅ |
| `constructor` / `destructor` | ✅ | ✅ |
| `virtual` / `override` / `abstract` | ✅ | ✅ (vtable dispatch) |
| `private` / `protected` / `public` / `published` | ✅ | ⚠️ parsed, not enforced |
| `property` with `read` / `write` | ✅ | ✅ |
| `interface` declarations | ✅ (AST) | ⚠️ partial |
| inheritance `class(TParent)` | ✅ | ✅ |
| `try` / `except` / `finally` | ✅ | ✅ |
| `raise` | ✅ | ✅ |
| `ClassName.Create(args)` instantiation | ✅ | ✅ |
| `is` / `as` runtime type checks | ✅ | ✅ |
| `inherited` calls | ✅ | ✅ |
| inline class method bodies in `type` | ✅ | ❌ (parser only — interpreter dispatch is pending) |

---

## Interpreter Built-ins

### Procedures
- `write(args...)` — output without newline
- `writeln(args...)` — output with newline (variadic; no longer drops args)
- `readln(var)` — read line from stdin
- `read(var)` — read value from stdin
- `inc(var [, amount])` — increment
- `dec(var [, amount])` — decrement
- `setlength(var, n)` — resize string or array
- `halt([code])` — exit program
- `new(p)` / `dispose(p)` — pointer allocation

### Functions
- **Math**: `abs`, `sqr`, `sqrt`, `sin`, `cos`, `ln`, `exp`, `power`
- **Rounding / numeric**: `round`, `trunc`, `odd`, `succ`, `pred`
- **Conversion**: `ord`, `chr`, `inttostr`, `strtoint`
- **String**: `length`, `concat`, `copy`, `pos`, `upcase`, `lowercase`
- **Array**: `length`, `high`, `low`
- **Type**: `typename`, `sizeof` (AST only)
- **Random**: `random`, `randomize`
- **Control**: `exit(value)`

---

## Compilation Pipeline

```
Source (.pas) → Lexer (logos) → Parser (recursive descent) → AST
                                                              │
                                  ┌───────────────────────────┼───────────────────┐
                                  ▼                           ▼                   ▼
                            Interpreter               Optimizer            Type Checker
                         (tree-walking)         (const fold, DCE, CSE,    (basic validation)
                          Value, Scope,          inlining, strength red.)
                          BuiltinRegistry)               │
                                  │                       │
                                  ▼                       ▼
                            Direct Output        Code Generator → Assembly (.s)
                                                  + register allocator
                                                          │
                                                          ▼
                                                  PPU cache (bincode)
                                                  for downstream units
```

## Module System

- Units with `interface` and `implementation` sections
- PPU (Precompiled Unit) files for caching (`bincode` serialization, `.ppu` extension)
- Module dependency resolution via `loader.rs` (thread-safe) + `deps.rs`
- Parallel compilation support via `rayon` (`parallel.rs`)
- SHA-256-based cache invalidation (`incremental.rs`)

## Conditional Compilation Directives

`{$IFDEF NAME} … {$ELSE} … {$ENDIF}`, `{$IFNDEF}`, `{$DEFINE}`, `{$UNDEF}`, `-D NAME` CLI flag.

## Test Suite

| Category | Count | Status |
|----------|-------|--------|
| Library unit tests (`src/lib.rs`) | 167 | ✅ All passing |
| `run_example_tests` | 19 | ✅ All passing |
| `run_integration_tests` | 10 | ✅ All passing |
| `run_compiler_tests` (codegen) | 13 | ✅ All passing |
| `run_complex_validation_tests` | 9 | ✅ All passing |
| `run_interpreter_tests` | 30 | ✅ All passing |
| `run_simple_compiler_tests` (parser) | 18 | ✅ All passing |
| `run_simple_interpreter_tests` | 13 | ✅ All passing |
| `run_type_checker_tests` | 10 | ✅ All passing |
| `run_generics_tests` | 4 | ✅ All passing |
| `advanced_features_tests` | 8 | ✅ All passing |
| `interpreter_edge_cases` | 3 | ✅ All passing |
| `contract_tests` | 3 | ✅ All passing |
| `load_compile_test` | 2 | ✅ All passing |
| `main_validation` | 1 | ✅ All passing |
| `test_harness` | 5 | ✅ All passing |
| `basic_test` | 1 | ✅ All passing |
| `proptest_lexer` | 2 | ✅ All passing |
| `proptest_parser` | 2 | ✅ All passing |
| Doctests (`cargo test --doc`) | 3 | ✅ All passing |
| **Total** | **346** | **✅ All passing** |

Run with `cargo test`. Test counts are enforced by `cargo test` output, not by a separate sync test (see TODO for adding `tests/docs_sync.rs`).
