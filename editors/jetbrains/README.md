# JetBrains IDEs (IntelliJ, CLion, Rider)

There's no first-party JetBrains plugin. Use the generic **LSP Support** plugin (free, available in JetBrains Marketplace) to integrate `pascal lsp` as the language server.

## Configuration

1. Install the LSP Support plugin in your JetBrains IDE.
2. Build pascal-rs with the `lsp` feature:
   ```bash
   cargo build --features lsp --release
   ```
3. Register a new language server:
   - **Language server command:** `pascal lsp`
   - **File extension:** `.pas`
   - **Language id:** `pascal`
4. Point the IDE at the TextMate grammar at `syntaxes/pascal.tmGrammar.json` for syntax highlighting (e.g. via the *TextMate Bundles* plugin).

## What you get via LSP

- Completion (keywords, identifiers, builtins)
- Hover (symbol documentation)
- Diagnostics (parse / type errors on save / change)

See [../../docs/DEVELOPMENT.md](../../docs/DEVELOPMENT.md) for more on the LSP build, and [../../ARCHITECTURE.md](../../ARCHITECTURE.md) for the parser surface that drives completions.