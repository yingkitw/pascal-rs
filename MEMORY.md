# MEMORY.md — pascal-rs institutional knowledge

> **Purpose**: patterns, anti-patterns, and domain knowledge harvested from working on pascal-rs. Consult this before starting work (AGENTS.md Step 0). Update it after each completed feature (AGENTS.md Step 4).
>
> **Last harvested**: 2026-09-16 (v0.1.8, 346 tests passing).

---

## 1. Lexer & Tokens

### `logos` is the right choice for Pascal lexing

`src/lexer.rs` uses `logos` (the procedural-macro DFA generator). It handles all of Pascal's keyword set (100+ tokens including Object Pascal: `class`, `inherited`, `virtual`, `override`, `property`, `published`, `try`, `except`, `finally`, etc.) and produces tokens with span info. Don't replace with a hand-rolled DFA — the `logos` callbacks give us stable source-location tracking for free.

### Single-quoted strings

Pascal uses `'…'` for both chars and strings; the lexer must accept `'a'` and `'hello'` identically. The type checker / parser disambiguates by context (declared type).

### Comments and directives are stripped at lex time

`{ … }`, `(* … *)`, and `// …` are comments. `{$IFDEF X}`, `{$DEFINE X}`, `{$ENDIF}` are directives and are *not* stripped — `src/conditional_compile.rs` consumes them before parsing.

---

## 2. Parser & AST

### Recursive descent with precedence climbing

`src/parser/` is structured as:
- `mod.rs` — core (advance/peek/check/consume/synchronize)
- `expression.rs` — precedence-climbing
- `statement.rs` — statement dispatch
- `decl.rs` — declarations (var/const/type/program/unit/function/procedure/class)

Don't add precedence to the recursive-descent call sites; keep it inside `parse_expression`.

### Error recovery via `consume_or_skip` + `synchronize`

When a parse error occurs, `consume_or_skip` advances past the bad token and `synchronize` jumps to a statement boundary (next `;` or `begin`/`end`). This lets one bad line not abort the whole parse.

### AST is immutable with source spans

`src/ast.rs` — every node carries a `SourceLocation` (line + column) via `chumsky`/manual wrapping. The `SourceManager` in `src/enhanced_error.rs` joins locations to source text for diagnostics.

### `Box<T>` for recursive variants

Variants like `Statement::If { then_branch: Box<Statement>, else_branch: Option<Box<Statement>> }` use `Box` to keep enum variants sized. Don't try to flatten this — `Box` is the idiomatic Rust pattern for recursive types.

### Multi-dimensional arrays nest `Type::Array`

`array[1..3, 1..4] of integer` is **not** a flat struct — it's `Type::Array { range: (1,3), element_type: Box<Type::Array { range: (1,4), element_type: Box<Type::Simple(Integer)> }> }`. Parser iterates ranges in reverse to build the nest from innermost outward (`src/parser/decl.rs::parse_array_range`, see the `Some(Token::Array)` arm). At runtime, `Value::Array { elements, lower_bound }` recursively holds sub-arrays in `elements`, and `set_nested_element` / `get_nested_element` (`src/interpreter/runtime.rs`) recurse through `indices`.

**Lesson (2026-09-16)**: The runtime already supported multi-dim — the parser was the only blocker. Always check both layers before claiming a feature is missing. Indexing syntax is `arr[i, j, k]` (FPC-style comma, preferred) or `arr[i][j][k]` (chained). Both rewrite to nested `__index__` calls at parse time — runtime is unchanged. **Two parser sites** must be updated together: the rvalue arm in `src/parser/expression.rs` (~line 136) AND the LHS arm in `src/parser/statement.rs` (~line 72). Updating only one yields "expected RightBracket, found Comma" at the other. `collect_index_chain` in `src/interpreter/mod.rs` already flattens nested `__index__` calls into a single `Vec<i64>` for `set_nested_element`.

---

## 3. Interpreter

### `Value` enum is the runtime currency

`src/interpreter/value.rs`:
```rust
var enum Value {
    Integer(i64), Real(f64), Boolean(bool), Char(char), String(String),
    Nil,
    Array { elements: Vec<Value>, lower_bound: i64 },
    Record { fields: HashMap<String, Value> },
    Object { class_name: String, fields: HashMap<String, Value> },
    Set(BTreeSet<i64>),
}
```

**Anti-pattern**: don't add a `Pointer` variant — pointers are tracked through `RuntimeEnvironment` state, not as a Value variant. See `src/interpreter/runtime.rs`.

### `EarlyReturn` exception-as-control-flow

`exit(value)` inside a function is implemented as `return Err(EarlyReturn(value.into()))`. The interpreter call sites match on the result and unwrap. This is *intentional* — exceptions are a Pascal-language feature, not just for errors. See `src/interpreter/functions.rs`.

### `BuiltinRegistry` extension pattern

`src/interpreter/builtins.rs::create_default_registry` is the single source of truth for what builtins actually run. To add a new builtin:

1. Add a `BuiltinSignature { name, num_params, return_type }` entry
2. Add a dispatch arm in the relevant dispatch function (`write_builtin_call`, `call_builtin`, etc.)
3. Add an inline unit test in the same file
4. If the symbol is in `stdlib/*.pas`, no source change needed there

### Object dispatch: vtable + `find_method_in_hierarchy`

`virtual`/`override` works via `find_method_in_hierarchy(class_name, method_name)` walking the parent chain. `is`/`as` use the same chain. Class registry is a `HashMap<String, ClassDecl>` on the interpreter.

---

## 4. Optimizer

### Pass trait + pipeline

`src/optimizer/modular_pipeline.rs`:
```rust
pub trait OptimizationPass {
    fn name(&self) -> &str;
    fn run(&self, ir: &mut Ir) -> Result<(), OptimizerError>;
}
```

`OptimizationPipeline` runs passes in order. **Order matters**: const fold → DCE → CSE → inlining → strength reduction → loop opts. Don't reorder without justification.

### Constant folding rules

- Pure integer arithmetic on `Literal::Integer`
- Constant boolean folding (`and`, `or`, `not`, `xor`)
- Constant string concatenation
- **Don't fold** anything that can throw (`div` by zero, `setlength` on non-array)

---

## 5. Code Generation

### Stack-frame allocation rule (CRITICAL)

**Each unit-level variable gets a unique stack offset — never share `rbp - N`.** This was a real bug (v0.1.8 changelog): when all unit-level variables shared `rbp - 8`, writes clobbered each other. See `src/unit_codegen.rs` `generate_program` and the offset allocator. **Mature module — don't reshape without explicit approval.**

### Register allocation

`src/register_allocator.rs` uses graph coloring. Callee-saved set: `rbx`, `r12`–`r15` on x86-64. Argument passing: `rdi`, `rsi`, `rdx`, `rcx`, `r8`, `r9` (System V AMD64).

### PPU cache layout

`src/ppu.rs` — bincode-serialized `Vec<u8>` keyed by source SHA-256. SHA-256 computation lives in `src/incremental.rs`. Cache dir: `.pascal/build-cache.json` (single file, not a directory of `.ppu` files for the project-wide cache; per-unit `.ppu` files live next to the source after `pascal compile`).

### WASM scaffolding is partial

`src/wasm.rs` emits a WAT skeleton via `pascal compile --target wasm`. Full translation is on `TODO.md` Phase "Platform & Integration" → "WebAssembly backend". Don't claim WASM works beyond emitting the skeleton.

---

## 6. Build System

### `pascal.toml` schema

`src/build_system.rs` parses:
```toml
[package]
name = "..."
version = "..."
src = "src"
main = "main.pas"

[dependencies]
foo = "1.0"                  # registry version
bar = { path = "../bar" }    # local path
baz = { git = "https://…", branch = "main" }  # git

[build]
optimization = 2
output = "build"

[profile.dev]
[profile.release]

[features]
my_feature = []
```

### Dependency resolution

`src/deps.rs`:
- version constraint: registry cache at `.pascal/registry/<name>-<version>/`
- path: validated and added to search paths
- git: cloned to `.pascal/deps/<name>`

`PASCAL_REGISTRY` env var overrides registry URL.

### Topological build order

`uses` clause extraction + circular-dependency detection. See `build_system.rs::build_order`.

### Lock file

`pascal.lock` records source SHA-256 for each dep so reproducible builds work. Regenerate via `pascal add` / `pascal build`.

---

## 7. Tooling Surfaces

### LSP — `tower-lsp`

`src/lsp_server.rs` provides completion, hover, and diagnostics over stdio. Build with `--features lsp`. Don't try to replace `tower-lsp` — switching async runtimes mid-protocol is a recipe for pain.

### MCP — `rmcp` types, library only

`src/mcp_server.rs` provides `pascal::McpServer`, `McpServerBuilder`, `CompileRequest`, `CompileResponse`, `StatusRequest`, `StatusResponse`. **There is no `pascal mcp-server` CLI subcommand** — it's library-only. See `examples/mcp_parallel.rs` for usage. Build with `--features mcp`.

### REPL

`src/repl.rs` — rustyline-based. Commands: `:help`, `:quit`, `:clear`, `:history`, `:complete <prefix>`. Bare expressions evaluate and print the result (fixed in 0.1.8 — previously errored with "Empty statement").

### Formatter

`src/formatter/` — AST-aware canonicalization. Default config in `pascalfmt.toml` (indent 2, LF, 120 col). Test with `pascal fmt --check`.

### Debugger

`src/debugger.rs` — `pascal debug file.pas -b ProcName -w var`. Breakpoints + watch expressions.

---

## 8. Testing Patterns

### Inline unit tests in the same module

`#[cfg(test)] mod tests { ... }` at the bottom of each `src/foo.rs`. End-to-end preferred over mocks.

### Integration tests by concern

`tests/run_*.rs` — one file per surface (parser / interpreter / codegen / type checker). Use `assert_cmd` + `predicates` for CLI smoke tests.

### Property-based tests

`tests/proptest_lexer.rs` and `tests/proptest_parser.rs` — `proptest!` macros, shrinking on. Regression corpus at `tests/proptest_parser.proptest-regressions`.

### Test count discipline

`cargo test` output is the source of truth. Update `README.md`, `SPEC.md`, `TODO.md`, `ARCHITECTURE.md` whenever you add/remove tests. Don't trust any one of those docs over the others — reconcile them. (TODO: add a `tests/docs_sync.rs` per the mathr pattern that fails `cargo test` if the counts drift.)

---

## 9. Domain pitfalls

### Pascal has 1-based string/array indexing

`s[1]` is the first character, `arr[1]` is the first array element. Don't translate to 0-based in the interpreter — language fidelity matters.

### `forward` declarations are parsed but not implemented

The parser accepts `function Foo(...); forward;` but the interpreter doesn't honor the two-pass semantics. Workaround: declare functions in dependency order.

### `published` visibility is parsed but not enforced

`class field Foo: integer; published` parses but the interpreter doesn't gate access. Don't ship code that relies on `published`-only access being blocked.

### Set types in the interpreter use `BTreeSet<i64>`

For element types other than integer (subrange, enum), the runtime casts to `i64` at parse time. Verify the cast range.

### `pascal check` previously returned "Success" on broken programs

Fixed in 0.1.8: it now reports recovered parser errors and exits 1. Don't rely on exit 0 ⇒ parse-clean for any pre-0.1.8 build.

### `writeln` is variadic

`writeln(a, b, c, d)` must print all args (fixed in 0.1.8 — previously dropped after the first). The Rust side lives in `src/interpreter/builtins.rs`.

---

## 10. Tooling conventions

### Rust 2024 edition

MSRV 1.85. Don't use edition 2021 idioms that have 2024-specific replacements.

### Errors: `thiserror` for libraries, `anyhow` at the top

- Library crates: `thiserror` with explicit variants in `src/error.rs`, `src/enhanced_error.rs`
- Binaries (`src/main.rs`): `anyhow::Result` at the top level

### CLI: `clap` derive

`src/main.rs` uses `#[derive(Subcommand)]` with one `enum Commands { … }` and per-variant `#[arg(…)]` attributes. Don't introduce a builder-based subcommand pattern.

### Serialization: `serde` + `bincode` for PPU; `serde` + `toml` for manifests

PPU is `bincode` (compact, fast). Manifests are `serde` + `toml`. Don't switch PPU to JSON — it's slower and not what bincode is for.

---

## 11. Anti-patterns (don't)

- **Don't add `unsafe`** to production code. The project is intentionally `unsafe`-free in `src/`.
- **Don't share `rbp - N` slots** between unit-level variables in codegen — see §5.
- **Don't drop unused enum variants** in `Statement` / `Expression` / `Type` without checking every match site — the parser and the interpreter each have their own match block.
- **Don't claim a `pascal mcp-server` CLI subcommand** exists — it doesn't. Use the library API or `examples/mcp_parallel.rs`.
- **Don't introduce new dependencies without a Cargo feature flag** — keep the default build small (~3.6 MB binary; actually 2.5 MB as of v0.1.8).
- **Don't write tests in `tests/unit/<area>/`** — the project uses flat `tests/run_*.rs` and `tests/<area>_tests.rs` files; the `tests/unit/` and `tests/integration/` subdirs are shared *fixtures*, not test files (despite what `docs/TESTING.md` historically claimed).
- **Don't add inline class method bodies** (`type TFoo = class … method Bar; begin … end; end;`) — the parser rejects them. Use a separate `procedure` declaration instead.
- **Don't mark checkboxes in `TODO.md`** for things whose backing code doesn't exist — see §13.
- **Don't use π-adjacent magic numbers in tests** — `3.14`, `3.141`, `2.71828` etc. trip `clippy::approx_constant`. Use `1.5`, `2.5`, `1.25` etc. for "non-trivial decimal" assertions. Lesson from 2026-09-16: `src/interpreter/builtins.rs:664` originally had `Value::Real(3.14)` which `cargo clippy --all-targets` rejected as an error (test compile failed). Replaced with `1.5` — same intent, no warning.

---

## 12. Success patterns (do)

- **Inline `#[cfg(test)] mod tests`** for new code in `src/foo.rs`.
- **Add a `proptest!` case** for every new lexer / parser surface.
- **Update `MEMORY.md` immediately** after fixing a tricky bug, with the file:line reference.
- **Add a `pascal.toml` example** when you add a new manifest feature.
- **Use `pascalfmt.toml` defaults** rather than fighting the formatter.
- **Prefer `usize`-sized offsets** in codegen — they're natural for `rbp - 8*N` math.
- **Quote source location in error messages** via `enhanced_error::SourceManager`.

---

## 13. Drift incidents (lessons from this audit)

The full doc audit (2026-09-16, v0.1.8) found the following drift classes — watch for these in future audits:

| Drift class | Example | Mitigation |
|---|---|---|
| Stale test counts | README said 305, TODO said 321, actual was 323 | Update all four doc files from `cargo test` output in one commit; add `tests/docs_sync.rs` |
| Stale module layout | ARCHITECTURE.md listed flat `interpreter.rs` after it became a directory | Tree-extract project structure in `AGENTS.md` Project Structure section; keep in sync |
| Aspirational checkboxes | TODO.md had `[x]` for `attributes.rs`, `plugin.rs`, `unicode.rs`, `source_map.rs`, `compilation_events.rs`, `utils/cow_ident.rs` — none exist | Verify each `[x]` against `ls src/`; revert false positives |
| Phantom CLI commands | README claimed `pascal mcp-server` exists | Verify every command in `Commands` enum (`src/main.rs:19`) |
| Phantom flags | SPEC/INTERFACES documented `-j`, `--asm`, `--no-ppu`, `--optimization` — none exist | Verify every flag in `Commands` variants and clap attrs |
| Stale binary size | MCP_INTEGRATION said "~5.2 MB"; README said "3.6 MB" | Single source of truth: actual `ls -l target/release/pascal` |
| Broken cross-refs | INTERFACES.md linked to nonexistent `ACKNOWLEDGMENTS.md` | `grep` every `.md` link target against `find . -name '*.md'` |
| Old dates | Many docs dated "January 31, 2026" | Drop specific dates; use "Last reviewed: <month>" |

---

## 14. Conventions summary

- **Rust edition**: 2024 (MSRV 1.85)
- **Errors**: `thiserror` (library) + `anyhow` (bin)
- **CLI**: `clap` derive
- **Serialization**: `serde` + `bincode` (PPU) + `toml` (manifest)
- **Tests**: inline `#[cfg(test)] mod tests` + flat `tests/run_*.rs` + `proptest` for lexer/parser
- **Docs**: README → SPEC → ARCHITECTURE → TODO → MEMORY → AGENTS, in that order
- **Memory**: MEMORY.md (this file) — consult before, harvest after