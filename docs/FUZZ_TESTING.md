# Fuzz Testing

pascal-rs has **property-based fuzzing** wired up via `proptest` (`tests/proptest_lexer.rs`, `tests/proptest_parser.rs`) but does **not** yet have `cargo-fuzz` targets configured. This document is the setup guide if you want to add them.

## Current: proptest

```bash
cargo test --test proptest_lexer
cargo test --test proptest_parser
# Failing cases are auto-persisted to a .proptest-regressions file next to the test
cat tests/proptest_parser.proptest-regressions
```

## Adding cargo-fuzz (optional)

```bash
cargo install cargo-fuzz
cargo fuzz init
# Add fuzz targets calling Parser::parse_program and Interpreter::run_program
cargo fuzz run parser
```

Recommended corpora: `examples/` and `examples/test_programs/`.

See [Rust Fuzz Book](https://rust-fuzz.github.io/book/) for AFL/libFuzzer integration.
