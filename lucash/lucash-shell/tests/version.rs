//! `lucash --version` names lucash and its own version.

#[cfg(test)]
mod version {
    use std::process::Command;

    #[test]
    fn version_prints_the_name_and_the_version_of_lucash() {
        let output = Command::new(env!("CARGO_BIN_EXE_lucash"))
            .arg("--version")
            .output()
            .unwrap();
        let stdout = String::from_utf8(output.stdout).unwrap();

        assert!(output.status.success(), "status: {:?}", output.status);
        assert!(
            stdout.starts_with(&format!("lucash {} (", env!("CARGO_PKG_VERSION"))),
            "stdout: {stdout}"
        );
        assert!(!stdout.contains("brush"), "stdout: {stdout}");
    }
}
