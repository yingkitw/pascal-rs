//! Subprocess runner for `pascal run` / `pascal compile` invoked from the IDE.
//!
//! Spawns the current `pascal` binary as a child process and streams its
//! stdout/stderr lines back through a channel so the UI stays responsive.

use std::io::{BufRead, BufReader};
use std::path::Path;
use std::process::{Child, Command, Stdio};
use std::sync::mpsc::{Receiver, channel};
use std::thread;

/// An event emitted by a running child process.
#[derive(Debug)]
pub enum RunEvent {
    /// A line of output. `stderr` selects the stream it came from.
    Line { text: String, stderr: bool },
}

/// A spawned child process plus the receiver for its output events.
pub struct Runner {
    pub child: Child,
    pub rx: Receiver<RunEvent>,
}

impl Runner {
    /// Terminate the child process if it is still running.
    pub fn kill(&mut self) {
        let _ = self.child.kill();
    }
}

/// Spawn `pascal <args>` (the current executable) and stream its output.
pub fn spawn_pascal(args: &[String]) -> std::io::Result<Runner> {
    let exe = std::env::current_exe()?;
    let mut cmd = Command::new(exe);
    cmd.args(args).stdout(Stdio::piped()).stderr(Stdio::piped());

    // Don't tie the child's lifetime to a project directory that may move.
    if let Ok(dir) = std::env::current_dir() {
        cmd.current_dir(dir);
    }

    let mut child = cmd.spawn()?;

    let stdout = child.stdout.take().expect("stdout piped");
    let stderr = child.stderr.take().expect("stderr piped");
    let (tx, rx) = channel::<RunEvent>();

    let tx_stderr = tx.clone();
    thread::spawn(move || {
        for line in BufReader::new(stdout).lines() {
            match line {
                Ok(text) => {
                    if tx
                        .send(RunEvent::Line {
                            text,
                            stderr: false,
                        })
                        .is_err()
                    {
                        return;
                    }
                }
                Err(_) => break,
            }
        }
    });

    thread::spawn(move || {
        for line in BufReader::new(stderr).lines() {
            match line {
                Ok(text) => {
                    if tx_stderr
                        .send(RunEvent::Line { text, stderr: true })
                        .is_err()
                    {
                        return;
                    }
                }
                Err(_) => break,
            }
        }
    });

    // The Child stays in the Runner so the UI can kill()/poll() it; the
    // UI loop calls poll() each frame and drains rx for output lines.
    Ok(Runner { child, rx })
}

impl Runner {
    /// Poll the child; returns `Some(code)` once it has exited.
    pub fn poll(&mut self) -> Option<i32> {
        match self.child.try_wait() {
            Ok(Some(status)) => Some(status.code().unwrap_or(-1)),
            _ => None,
        }
    }
}

/// Convenience: spawn `pascal run <file>`.
pub fn run_file(path: &Path) -> std::io::Result<Runner> {
    spawn_pascal(&["run".to_string(), path.display().to_string()])
}

/// Convenience: spawn `pascal compile <file>`.
pub fn compile_file(path: &Path) -> std::io::Result<Runner> {
    spawn_pascal(&["compile".to_string(), path.display().to_string()])
}
