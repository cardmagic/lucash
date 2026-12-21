//! Run a bounded SMT-LIB query without linking a solver into lsc.

use std::{
    io::{Read as _, Write as _},
    process::{Command, Stdio},
    time::Duration,
};

#[derive(Default)]
pub struct Solver {
    pub unavailable: bool,
}

#[derive(Debug, PartialEq, Eq)]
pub enum Answer {
    Proven,
    Refuted,
    Unknown,
}

impl Solver {
    pub fn check(&mut self, query: &str) -> Answer {
        if self.unavailable {
            return Answer::Unknown;
        }
        let child = Command::new("z3")
            .args(["-in", "-smt2", "-T:3"])
            .stdin(Stdio::piped())
            .stdout(Stdio::piped())
            .stderr(Stdio::null())
            .spawn();
        let Ok(mut child) = child else {
            self.unavailable = true;
            return Answer::Unknown;
        };
        let input = format!("(set-option :timeout 2000)\n{query}\n(check-sat)\n");
        let answer = exchange(&mut child, input);
        if answer.is_none() {
            let _ = child.kill();
        }
        let success = child.wait().is_ok_and(|status| status.success());
        if !success {
            return Answer::Unknown;
        }
        classify(answer.as_deref().unwrap_or_default())
    }
}

fn exchange(child: &mut std::process::Child, input: String) -> Option<String> {
    let mut writer = child.stdin.take()?;
    let reader = child.stdout.take()?;
    let (sender, receiver) = std::sync::mpsc::channel();
    std::thread::Builder::new()
        .spawn(move || {
            let mut output = String::new();
            let Ok(()) = writer.write_all(input.as_bytes()) else {
                return;
            };
            drop(writer);
            if reader.take(1_048_576).read_to_string(&mut output).is_ok() {
                let _ = sender.send(output);
            }
        })
        .ok()?;
    let start = std::time::Instant::now();
    let limit = Duration::from_secs(4);
    while child.try_wait().ok()?.is_none() {
        if start.elapsed() >= limit {
            return None;
        }
        std::thread::sleep(Duration::from_millis(4));
    }
    receiver
        .recv_timeout(limit.saturating_sub(start.elapsed()))
        .ok()
}

fn classify(text: &str) -> Answer {
    match text.trim() {
        "unsat" => Answer::Proven,
        "sat" => Answer::Refuted,
        _ => Answer::Unknown,
    }
}

#[cfg(test)]
mod tests {
    use super::{Answer, classify};

    #[test]
    fn only_a_single_definitive_answer_counts() {
        assert_eq!(classify("unsat\n"), Answer::Proven);
        assert_eq!(classify("sat\n"), Answer::Refuted);
        for reply in ["unknown", "timeout", "", "sat\nunsat", "(error)\nsat"] {
            assert_eq!(classify(reply), Answer::Unknown);
        }
    }
}
