//! The exit codes of the CLI, which let a script tell why a command failed without reading what it
//! printed.

use std::{
    fmt,
    process::{self, ExitCode},
};

use anyhow::{Error, Result};
use colored::Colorize;

/// What was asked for was done, and the answer is no: the program has errors, a test failed, a
/// file needs formatting, or the program that was run failed. Any other failure has this code too,
/// such as a file that can't be written.
pub const FAILED: u8 = 1;

/// The command can't be run as it was given, such as with a path that doesn't exist, no project, an
/// export that isn't there, or a program that isn't valid. Clap uses the same code for flags that
/// it doesn't accept.
pub const WRONG_CALL: u8 = 2;

/// A program reached `--max-cost`, so there's no answer.
pub const COST_EXCEEDED: u8 = 3;

/// An error with an exit code other than [`FAILED`]. It's shown like the error that it wraps.
#[derive(Debug)]
struct ExitError {
    code: u8,
    error: Error,
}

impl fmt::Display for ExitError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.error, f)
    }
}

impl std::error::Error for ExitError {}

/// Gives an error the code that the CLI exits with if it's returned from `main`.
pub fn with_code(code: u8, error: impl Into<Error>) -> Error {
    Error::new(ExitError {
        code,
        error: error.into(),
    })
}

/// Makes the CLI exit with [`WRONG_CALL`] for an error.
pub fn wrong_call(error: impl Into<Error>) -> Error {
    with_code(WRONG_CALL, error)
}

/// Prints a message about how the command was called, and exits with [`WRONG_CALL`].
pub fn exit_wrong_call(message: &str) -> ! {
    eprintln!("{}", message.red().bold());
    process::exit(WRONG_CALL.into());
}

/// Prints the error, if there is one, and gives the code to exit with.
pub fn report(result: Result<()>) -> ExitCode {
    let Err(error) = result else {
        return ExitCode::SUCCESS;
    };

    let (code, error) = match error.downcast::<ExitError>() {
        Ok(ExitError { code, error }) => (code, error),
        Err(error) => (FAILED, error),
    };

    eprintln!("Error: {error:?}");
    ExitCode::from(code)
}
