# Contributing to pascal-rs

Thank you for contributing. This project follows standard Rust and Pascal compiler conventions.

## Development setup

```bash
git clone https://github.com/yingkitw/pascal-rs
cd pascal-rs
cargo build
cargo test

# Optional but recommended: enable the pre-commit lint guardrail
# (runs `cargo fmt --check` + `cargo clippy -D warnings` before every commit,
# mirroring the CI lint job; bypass with `git commit --no-verify`).
git config core.hooksPath .githooks
```

## Before submitting

1. `cargo fmt --all`
2. `cargo clippy --all-targets`
3. `cargo test`

## Pull request guidelines

- Keep changes focused and well-tested.
- Update `TODO.md` if you complete planned work.
- Update `MEMORY.md` (loop Step 4) if you discover a reusable pattern or pitfall.
- Add tests for new behavior in `src/` (`#[cfg(test)]`) or `tests/`.
- Reconcile test counts in `README.md`, `SPEC.md`, `TODO.md`, and `ARCHITECTURE.md` when adding/removing tests.

## Project layout

See `ARCHITECTURE.md` and `AGENTS.md` for module structure and the development loop.
