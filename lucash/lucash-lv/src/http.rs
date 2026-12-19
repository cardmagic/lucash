//! HTTP through the `curl` command. lucash has no HTTP client of its own.

use std::{path::Path, process::Command};

/// Gets a URL as text. Returns `None` if the server answers 404.
pub fn text(url: &str) -> Result<Option<String>, String> {
    let output = curl(url, &["--write-out", "\n%{http_code}"])?;
    let (body, code) = output.stdout.rsplit_once('\n').unwrap_or(("", ""));
    Ok(found(url, code, &output.errors)?.then(|| body.to_owned()))
}

/// Saves a URL into a file. Returns `false` if the server answers 404.
pub fn save(url: &str, file: &Path) -> Result<bool, String> {
    let file = file.to_string_lossy();
    let output = curl(url, &["--output", &file, "--write-out", "%{http_code}"])?;
    found(url, &output.stdout, &output.errors)
}

struct Output {
    stdout: String,
    errors: String,
}

/// Runs `curl -fsSL` with the extra arguments. Only `http` and `https`
/// are allowed, also after a redirect.
fn curl(url: &str, extra: &[&str]) -> Result<Output, String> {
    let output = Command::new("curl")
        .args(["-fsSL", "--proto", "=http,https", "--max-time", "300"])
        .args(extra)
        .arg(url)
        .output()
        .map_err(|error| format!("cannot run curl: {error}"))?;
    let stdout = String::from_utf8(output.stdout)
        .map_err(|_error| format!("{url} answered with text that is not UTF-8"))?;
    Ok(Output {
        stdout,
        errors: String::from_utf8_lossy(&output.stderr).trim().to_owned(),
    })
}

/// Returns `true` for a status of success, and `false` for 404.
fn found(url: &str, code: &str, errors: &str) -> Result<bool, String> {
    match code {
        "404" => Ok(false),
        code if code.starts_with('2') => Ok(true),
        "000" | "" => Err(format!("cannot reach {url}: {errors}")),
        code => Err(format!("{url} answered with HTTP status {code}")),
    }
}
