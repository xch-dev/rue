//! `rue --version` says which version it is.

use std::process::Command;

#[test]
fn prints_the_version() {
    for flag in ["--version", "-V"] {
        let output = Command::new(env!("CARGO_BIN_EXE_rue"))
            .arg(flag)
            .output()
            .unwrap();
        assert!(output.status.success());
        assert_eq!(
            String::from_utf8_lossy(&output.stdout),
            format!("rue {}\n", env!("CARGO_PKG_VERSION"))
        );
    }
}
