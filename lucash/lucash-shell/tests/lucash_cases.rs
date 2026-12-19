//! Runs the lucash YAML cases against the `lucash` binary.
//!
//! The cases use expectation mode: each case states its own expected output,
//! because bash cannot act as an oracle for lucash syntax.

use anyhow::{Result, bail};
use brush_test_harness::{RunnerConfig, TestMode, TestOptions, TestRunner};
use clap::Parser;
use std::path::PathBuf;

fn cases_directory(options: &TestOptions) -> PathBuf {
    options.test_cases_path.as_deref().map_or_else(
        || PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("tests/cases"),
        ToOwned::to_owned,
    )
}

async fn run_cases(mut options: TestOptions) -> Result<bool> {
    if options.brush_path.is_empty() {
        options.brush_path = assert_cmd::cargo::cargo_bin!("lucash")
            .to_string_lossy()
            .into_owned();
    }

    let cases = cases_directory(&options);
    let test_shell = options.create_test_shell_config()?;
    let config = RunnerConfig::new(PathBuf::from(&options.brush_path), cases)
        .with_mode(TestMode::Expectation)
        .with_platform_tags(options.platform_tags());
    let config = RunnerConfig {
        test_shell,
        ..config
    };

    TestRunner::new(config, options).run().await
}

fn main() -> Result<()> {
    let options = TestOptions::parse();
    let passed = tokio::runtime::Builder::new_multi_thread()
        .enable_all()
        .build()?
        .block_on(run_cases(options))?;

    if passed {
        return Ok(());
    }
    bail!("at least one lucash case failed")
}
