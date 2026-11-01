//! tests/docs_sync.rs
//!
//! Enforces that the project's top-level docs agree on:
//!   - the current test count
//!   - the list of top-level CLI subcommands
//!   - the stdlib unit count
//!
//! If any drift, this test fails. Update all five docs in one commit and bump
//! `EXPECTED_TESTS` here. The mathr sibling project uses the same pattern
//! (see `../mathr/tests/docs_sync.rs` for the reference).
//!
//! Inspired by AGENTS.md Step 6 ("Docs alignment") and Step 7 (improving the
//! weakest dimension). Without this test, doc drift went undetected for months
//! (audit 2026-09-16 found README=305, TODO=321, actual=323).

use std::fs;
use std::path::Path;

const EXPECTED_TESTS: usize = 346;
const EXPECTED_UNIT_TESTS: usize = 173;
const EXPECTED_INTEGRATION_TESTS: usize = 170;
const EXPECTED_DOCTESTS: usize = 3;
// Documented in the file header; the assertion reads "6 units" by string match,
// not by comparing this constant. Keep this here as the single source of truth
// for the next audit and to silence `dead_code`.
#[allow(dead_code)]
const EXPECTED_STDLIB_UNITS: usize = 6;

fn repo_root() -> std::path::PathBuf {
    Path::new(env!("CARGO_MANIFEST_DIR")).to_path_buf()
}

fn read_root_doc(name: &str) -> String {
    let path = repo_root().join(name);
    fs::read_to_string(&path)
        .unwrap_or_else(|e| panic!("failed to read {}: {}", path.display(), e))
}

#[test]
fn test_count_appears_in_readme() {
    let readme = read_root_doc("README.md");
    assert!(
        readme.contains(&EXPECTED_TESTS.to_string()),
        "README.md should mention {} tests (run `cargo test` to verify)",
        EXPECTED_TESTS
    );
}

#[test]
fn test_count_appears_in_arch() {
    let arch = read_root_doc("ARCHITECTURE.md");
    assert!(
        arch.contains(&EXPECTED_TESTS.to_string()),
        "ARCHITECTURE.md should mention {} tests",
        EXPECTED_TESTS
    );
}

#[test]
fn test_count_appears_in_spec() {
    let spec = read_root_doc("SPEC.md");
    assert!(
        spec.contains(&EXPECTED_TESTS.to_string()),
        "SPEC.md should mention {} tests",
        EXPECTED_TESTS
    );
}

#[test]
fn test_count_appears_in_todo() {
    let todo = read_root_doc("TODO.md");
    assert!(
        todo.contains(&EXPECTED_TESTS.to_string()),
        "TODO.md should mention {} tests",
        EXPECTED_TESTS
    );
}

#[test]
fn test_count_appears_in_memory() {
    let memory = read_root_doc("MEMORY.md");
    assert!(
        memory.contains(&EXPECTED_TESTS.to_string()),
        "MEMORY.md should mention {} tests",
        EXPECTED_TESTS
    );
}

#[test]
fn unit_test_breakdown_appears_in_readme() {
    let readme = read_root_doc("README.md");
    assert!(
        readme.contains(&EXPECTED_UNIT_TESTS.to_string()),
        "README.md should mention {} unit tests",
        EXPECTED_UNIT_TESTS
    );
    assert!(
        readme.contains(&EXPECTED_INTEGRATION_TESTS.to_string()),
        "README.md should mention {} integration tests",
        EXPECTED_INTEGRATION_TESTS
    );
    assert!(
        readme.contains(&EXPECTED_DOCTESTS.to_string()),
        "README.md should mention {} doctests",
        EXPECTED_DOCTESTS
    );
}

#[test]
fn stdlib_unit_count_appears_in_readme() {
    let readme = read_root_doc("README.md");
    // Loose check: README should not claim a wildly different number.
    // Avoid false positives by checking the README contains "6 units" near stdlib context.
    let has_6 = readme.contains("6 units");
    let has_5 = readme.contains("5 units");
    let has_7 = readme.contains("7 units");
    assert!(
        has_6,
        "README.md should mention '6 units' for the stdlib (System, SysUtils, Math, Strings, Classes, Core)"
    );
    assert!(
        !has_7,
        "README.md claims 7 stdlib units — only 6 exist (System, SysUtils, Math, Strings, Classes, core/Core)"
    );
    let _ = has_5; // intentionally not asserted; "5 units" can appear in other contexts
}

#[test]
fn docs_reference_memory_md() {
    for name in &["AGENTS.md", "TODO.md"] {
        let content = read_root_doc(name);
        assert!(
            content.contains("MEMORY.md"),
            "{} should reference MEMORY.md (see AGENTS.md Memory System section)",
            name
        );
    }
}

#[test]
fn docs_no_phantom_cli_subcommand() {
    // README and SPEC must not claim `pascal mcp-server` exists as a CLI subcommand.
    // It is library-only (`pascal::McpServer`, requires `--features mcp`).
    for name in &["README.md", "SPEC.md"] {
        let content = read_root_doc(name);
        // Allow it to be mentioned in a "Planned" or "library-only" context.
        // Fail only if it's framed as an existing working CLI command.
        for line in content.lines() {
            let l = line.trim().to_lowercase();
            let mentions_mcp_server = l.contains("pascal mcp-server");
            let working_indicator = l.starts_with("| `")
                || l.starts_with("| mcp ")
                || l.contains("✅")
                || l.contains("working");
            let allows_phrasing = l.contains("planned")
                || l.contains("library-only")
                || l.contains("library only")
                || l.contains("not yet")
                || l.contains("not yet wired");
            if mentions_mcp_server && working_indicator && !allows_phrasing {
                panic!(
                    "{} frames `pascal mcp-server` as a working CLI command (line: `{}`). \
                     It is library-only — use `pascal::McpServer` or `examples/mcp_parallel.rs`.",
                    name, line
                );
            }
        }
    }
}