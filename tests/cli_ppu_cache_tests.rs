//! CLI integration tests for the PPU cache wiring: `pascal compile` of unit
//! files emits `.ppu` artifacts (postcard, format v2) and `pascal info` reads
//! them back. Guards the flags that used to be silently ignored.

use assert_cmd::Command;
use std::fs;
use std::path::PathBuf;

fn scratch_dir(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("pascal_cli_ppu_{}_{}", name, std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).expect("scratch dir");
    dir
}

fn write_unit(dir: &std::path::Path, name: &str) -> PathBuf {
    let path = dir.join(name);
    fs::write(
        &path,
        "unit Calc;\ninterface\nconst Answer = 42;\nimplementation\nend.\n",
    )
    .expect("write unit fixture");
    path
}

#[test]
fn test_compile_unit_writes_ppu_and_info_reads_it() {
    let dir = scratch_dir("roundtrip");
    let unit_path = write_unit(&dir, "calc.pas");
    let out = dir.join("out");

    let compile = Command::cargo_bin("pascal")
        .expect("pascal binary")
        .args([
            "compile",
            unit_path.to_str().unwrap(),
            "--output",
            out.to_str().unwrap(),
        ])
        .output()
        .expect("compile runs");
    assert!(compile.status.success(), "compile unit: {:?}", compile);
    let stderr = String::from_utf8_lossy(&compile.stderr);
    let stdout = String::from_utf8_lossy(&compile.stdout);
    assert!(
        !stderr.contains("Parse error"),
        "unexpected parse error: {stderr}{stdout}"
    );

    let ppu_path = out.join("calc.ppu");
    assert!(ppu_path.exists(), ".ppu must be written to the output dir");

    let info = Command::cargo_bin("pascal")
        .expect("pascal binary")
        .args(["info", ppu_path.to_str().unwrap()])
        .output()
        .expect("info runs");
    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&info.stdout),
        String::from_utf8_lossy(&info.stderr)
    );
    assert!(info.status.success(), "info failed: {combined}");
    assert!(
        combined.contains("Calc"),
        "info must name the unit: {combined}"
    );
    assert!(combined.contains('2'), "info must show format version 2");

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_compile_unit_no_ppu_flag_suppresses_artifact() {
    let dir = scratch_dir("noppu");
    let unit_path = write_unit(&dir, "calc.pas");
    let out = dir.join("out");

    let compile = Command::cargo_bin("pascal")
        .expect("pascal binary")
        .args([
            "compile",
            unit_path.to_str().unwrap(),
            "--output",
            out.to_str().unwrap(),
            "--no-ppu",
        ])
        .output()
        .expect("compile runs");
    assert!(
        compile.status.success(),
        "--no-ppu compile must succeed: {:?}",
        compile
    );
    assert!(
        !out.join("calc.ppu").exists(),
        "--no-ppu must suppress the .ppu artifact"
    );

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_info_rejects_garbage_ppu_gracefully() {
    let dir = scratch_dir("garbage");
    let bad = dir.join("bad.ppu");
    fs::write(&bad, b"not a ppu file").expect("write garbage");

    let info = Command::cargo_bin("pascal")
        .expect("pascal binary")
        .args(["info", bad.to_str().unwrap()])
        .output()
        .expect("info runs");
    assert!(
        !info.status.success(),
        "info on garbage .ppu must fail, not panic"
    );
    let combined = format!(
        "{}{}",
        String::from_utf8_lossy(&info.stdout),
        String::from_utf8_lossy(&info.stderr)
    );
    assert!(
        !combined.contains("panicked"),
        "info must error gracefully: {combined}"
    );

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_compile_program_still_writes_no_ppu() {
    // FPC semantics: programs produce executables/assembly, units produce
    // .ppu. The program path must not grow spurious .ppu artifacts.
    let dir = scratch_dir("prog");
    let prog_path = dir.join("prog.pas");
    fs::write(&prog_path, "program P;\nbegin\nend.\n").expect("write program fixture");
    let out = dir.join("out");

    let compile = Command::cargo_bin("pascal")
        .expect("pascal binary")
        .args([
            "compile",
            prog_path.to_str().unwrap(),
            "--output",
            out.to_str().unwrap(),
        ])
        .output()
        .expect("compile runs");
    assert!(compile.status.success(), "compile program: {:?}", compile);
    assert!(
        !out.join("p.ppu").exists(),
        "program compilation must not write a .ppu"
    );

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_compile_unit_with_paren_star_banner() {
    // `(* ... *)` comment banners before the unit header previously broke
    // parsing (the lexer lacked the third Pascal comment form).
    let dir = scratch_dir("banner");
    let unit_path = dir.join("banner.pas");
    fs::write(
        &unit_path,
        "{ brace banner }\n(* paren-star banner *)\n// line banner\nunit Banner;\ninterface\nimplementation\nend.\n",
    )
    .expect("write banner unit fixture");
    let out = dir.join("out");

    let compile = Command::cargo_bin("pascal")
        .expect("pascal binary")
        .args([
            "compile",
            unit_path.to_str().unwrap(),
            "--output",
            out.to_str().unwrap(),
        ])
        .output()
        .expect("compile runs");
    assert!(
        compile.status.success(),
        "banner unit must compile: {:?}",
        String::from_utf8_lossy(&compile.stderr)
    );
    assert!(out.join("banner.ppu").exists());

    let _ = fs::remove_dir_all(&dir);
}
