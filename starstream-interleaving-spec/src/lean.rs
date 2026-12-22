//! Replay the existing Serde trace format with the executable built by
//! `lake build replay` in `spec/`.

use std::io::{self, Write};
use std::path::Path;
use std::process::{Command, Stdio};

use serde::{Deserialize, Serialize};

use crate::{Trace, TransactionStatement};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Deserialize)]
#[serde(rename_all = "snake_case")]
pub enum Verdict {
    Accepted,
    /// Zero-based index in the original trace.
    RejectedStep(usize),
    /// All steps ran, but the final state failed the completion check.
    Incomplete,
}

#[derive(Debug, thiserror::Error)]
pub enum ReplayError {
    #[error("could not run Lean replay (run `lake build replay` in spec/): {0}")]
    Io(#[from] io::Error),
    #[error("invalid replay request or response: {0}")]
    Json(#[from] serde_json::Error),
    #[error("Lean replay failed: {0}")]
    Failed(String),
}

#[derive(Serialize)]
struct Request<'a> {
    trace: &'a Trace,
    statement: Option<&'a TransactionStatement>,
}

/// With no statement, check execution only. A rejected trace is a verdict,
/// distinct from a failure to run or decode the specification.
pub fn replay(
    trace: &Trace,
    statement: Option<&TransactionStatement>,
) -> Result<Verdict, ReplayError> {
    let executable = Path::new(env!("CARGO_MANIFEST_DIR"))
        .join("spec/.lake/build/bin/replay")
        .with_extension(std::env::consts::EXE_EXTENSION);
    let request = serde_json::to_vec(&Request { trace, statement })?;
    let mut child = Command::new(executable)
        .stdin(Stdio::piped())
        .stdout(Stdio::piped())
        .stderr(Stdio::piped())
        .spawn()?;
    let sent = child.stdin.take().unwrap().write_all(&request);
    let output = child.wait_with_output()?;
    if !output.status.success() {
        return Err(ReplayError::Failed(format!(
            "{}: {}",
            output.status,
            String::from_utf8_lossy(&output.stderr)
        )));
    }
    sent?;
    Ok(serde_json::from_slice(&output.stdout)?)
}

#[derive(Debug, thiserror::Error)]
pub enum VerificationError {
    #[error(transparent)]
    Replay(#[from] ReplayError),
    #[error("specification rejected step {index}")]
    RejectedStep { index: usize },
    #[error("execution failed the completion check")]
    IncompleteExecution,
}

impl Verdict {
    pub fn check(self) -> Result<(), VerificationError> {
        match self {
            Self::Accepted => Ok(()),
            Self::RejectedStep(index) => Err(VerificationError::RejectedStep { index }),
            Self::Incomplete => Err(VerificationError::IncompleteExecution),
        }
    }
}

pub fn verify(trace: &Trace) -> Result<(), VerificationError> {
    replay(trace, None)?.check()
}

pub fn verify_transaction(
    trace: &Trace,
    statement: &TransactionStatement,
) -> Result<(), VerificationError> {
    replay(trace, Some(statement))?.check()
}
