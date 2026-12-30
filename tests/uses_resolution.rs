//! CLI integration tests for `uses` resolution: user units load from source,
//! fresh `.ppu` caches are consumed, stale caches fall back to source, and
//! mutual `uses` (cycle) terminates. Guards the previously-stubbed
//! `load_uses_clause` path and the loader's PPU-consuming API.

use assert_cmd::Command;
use std::fs;
use std::path::PathBuf;

fn scratch_dir(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("pascal_uses_{}_{}", name, std::process::id()));
    let _ = fs::remove_dir_all(&dir);
    fs::create_dir_all(&dir).expect("scratch dir");
    dir
}

/// Write `mathu.pas` (unit MathU: `add2(x) = x + 2`) into `dir`.
fn write_mathu(dir: &std::path::Path, body: &str) -> PathBuf {
    let path = dir.join("mathu.pas");
    let src = format!(
        "unit MathU;\ninterface\nfunction add2(x: integer): integer;\nimplementation\nfunction add2(x: integer): integer;\nbegin\n  add2 := x + {};\nend;\nend.\n",
        body
    );
    fs::write(&path, src).expect("write unit fixture");
    path
}

/// Write the main program that uses MathU and prints add2(5).
fn write_main(dir: &std::path::Path) -> PathBuf {
    let path = dir.join("main.pas");
    fs::write(
        &path,
        "program UseMain;\nuses mathu;\nbegin\n  writeln(add2(5));\nend.\n",
    )
    .expect("write program fixture");
    path
}

fn pascal_in(dir: &std::path::Path) -> Command {
    let mut cmd = Command::cargo_bin("pascal").expect("pascal binary");
    cmd.current_dir(dir);
    cmd
}

fn stdout_of(output: &std::process::Output) -> String {
    String::from_utf8_lossy(&output.stdout).to_string()
}

#[test]
fn test_uses_resolves_user_unit_from_source() {
    let dir = scratch_dir("source");
    write_mathu(&dir, "2");
    let main = write_main(&dir);

    let run = pascal_in(&dir)
        .args(["run", main.to_str().unwrap()])
        .output()
        .expect("run executes");
    let out = stdout_of(&run);
    assert!(
        run.status.success(),
        "run must succeed: {:?}\n{}",
        run,
        String::from_utf8_lossy(&run.stderr)
    );
    assert!(
        out.contains('7'),
        "add2(5) with x+2 must print 7, got: {out}"
    );

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_uses_stale_ppu_falls_back_to_source() {
    let dir = scratch_dir("stale");
    let unit = write_mathu(&dir, "2");
    write_main(&dir);

    // Emit a cached .ppu for the unit.
    let compile = pascal_in(&dir)
        .args([
            "compile",
            unit.to_str().unwrap(),
            "--output",
            dir.to_str().unwrap(),
        ])
        .output()
        .expect("compile executes");
    assert!(
        compile.status.success(),
        "unit compile must succeed: {:?}",
        String::from_utf8_lossy(&compile.stderr)
    );

    // Change the SOURCE after the cache exists: the stale .ppu must be
    // ignored and the new source honored (add2 = x + 3 → add2(5) = 8).
    write_mathu(&dir, "3");

    let run = pascal_in(&dir)
        .args(["run", dir.join("main.pas").to_str().unwrap()])
        .output()
        .expect("run executes");
    let out = stdout_of(&run);
    assert!(
        run.status.success(),
        "run must succeed: {:?}\n{}",
        run,
        String::from_utf8_lossy(&run.stderr)
    );
    assert!(
        out.contains('8'),
        "stale .ppu must fall back to updated source (add2(5)=8), got: {out}"
    );

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_uses_consumes_ppu_when_source_missing() {
    let dir = scratch_dir("cacheonly");
    let unit = write_mathu(&dir, "2");
    write_main(&dir);

    let compile = pascal_in(&dir)
        .args([
            "compile",
            unit.to_str().unwrap(),
            "--output",
            dir.to_str().unwrap(),
        ])
        .output()
        .expect("compile executes");
    assert!(compile.status.success(), "unit compile must succeed");

    // Cache-only run: source removed, fresh .ppu consumed.
    fs::remove_file(&unit).expect("remove source");

    let run = pascal_in(&dir)
        .args(["run", dir.join("main.pas").to_str().unwrap()])
        .output()
        .expect("run executes");
    let out = stdout_of(&run);
    assert!(
        run.status.success(),
        "cache-only run must succeed: {:?}\n{}",
        run,
        String::from_utf8_lossy(&run.stderr)
    );
    assert!(
        out.contains('7'),
        "fresh .ppu must be consumed without source (add2(5)=7), got: {out}"
    );

    let _ = fs::remove_dir_all(&dir);
}

#[test]
fn test_uses_mutual_units_terminate() {
    let dir = scratch_dir("cycle");
    // a uses b; b uses a — each unit must load exactly once and the run
    // must terminate (cycle guard), with a's function usable.
    fs::write(
        dir.join("unita.pas"),
        "unit UnitA;\ninterface\nuses UnitB;\nfunction triple(x: integer): integer;\nimplementation\nuses UnitB;\nfunction triple(x: integer): integer;\nbegin\n  triple := double(x) + x;\nend;\nend.\n",
    )
    .expect("write unita");
    fs::write(
        dir.join("unitb.pas"),
        "unit UnitB;\ninterface\nfunction double(x: integer): integer;\nimplementation\nuses UnitA;\nfunction double(x: integer): integer;\nbegin\n  double := x * 2;\nend;\nend.\n",
    )
    .expect("write unitb");
    let main = dir.join("main.pas");
    fs::write(
        &main,
        "program UseCycle;\nuses unita;\nbegin\n  writeln(triple(10));\nend.\n",
    )
    .expect("write main");

    let run = pascal_in(&dir)
        .args(["run", main.to_str().unwrap()])
        .output()
        .expect("run executes");
    let out = stdout_of(&run);
    assert!(
        run.status.success(),
        "mutual uses must terminate and succeed: {:?}\n{}",
        run,
        String::from_utf8_lossy(&run.stderr)
    );
    assert!(
        out.contains("30"),
        "triple(10) = double(10)+10 = 30, got: {out}"
    );

    let _ = fs::remove_dir_all(&dir);
}
