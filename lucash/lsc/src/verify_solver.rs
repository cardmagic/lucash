//! Run a bounded SMT-LIB query without linking a solver into lsc.

use std::{
    io::{BufRead as _, BufReader, Read as _, Write as _},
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
    Refuted(String),
    Unknown,
}

impl Solver {
    pub fn check(&mut self, query: &str, names: &crate::verify_encode::Names) -> Answer {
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
        let mut input = format!("(set-option :timeout 2000)\n{query}\n");
        let requests = crate::verify_model::requests(names, &mut input);
        input.push_str("(check-sat)\n");
        let answer = exchange(&mut child, input, requests);
        if answer.is_none() {
            let _ = child.kill();
        }
        let success = child.wait().is_ok_and(|status| status.success());
        if !success {
            return Answer::Unknown;
        }
        let Some((reply, output)) = answer else {
            return Answer::Unknown;
        };
        classify(reply.trim(), &output, names)
    }
}

fn exchange(
    child: &mut std::process::Child,
    input: String,
    requests: String,
) -> Option<(String, String)> {
    let mut writer = child.stdin.take()?;
    let reader = child.stdout.take()?;
    let (sender, receiver) = std::sync::mpsc::channel();
    std::thread::Builder::new()
        .spawn(move || {
            let mut reader = BufReader::new(reader.take(1_048_576));
            let mut reply = String::new();
            let mut output = String::new();
            if writer.write_all(input.as_bytes()).is_err() || reader.read_line(&mut reply).is_err()
            {
                return;
            }
            if reply.trim() == "sat" && writer.write_all(requests.as_bytes()).is_err() {
                return;
            }
            drop(writer);
            if reader.read_to_string(&mut output).is_ok() && reader.get_ref().limit() > 0 {
                let _ = sender.send((reply, output));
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

fn classify(text: &str, output: &str, names: &crate::verify_encode::Names) -> Answer {
    match text.trim() {
        "unsat" if output.trim().is_empty() => Answer::Proven,
        "sat" => {
            crate::verify_model::bindings(names, output).map_or(Answer::Unknown, Answer::Refuted)
        }
        _ => Answer::Unknown,
    }
}

#[cfg(test)]
mod tests {
    use super::Answer;

    #[test]
    fn only_a_single_definitive_answer_counts() {
        let classify = |reply| super::classify(reply, "", &crate::verify_encode::Names::new());
        assert_eq!(classify("unsat\n"), Answer::Proven);
        assert_eq!(classify("sat\n"), Answer::Refuted(String::new()));
        for reply in ["unknown", "timeout", "", "sat\nunsat", "(error)\nsat"] {
            assert_eq!(classify(reply), Answer::Unknown);
        }
    }
}
