//! `sleep` and `pkill`, which lucash adds on WASI, where no program can
//! start.
//!
//! WASI runs the shell on one thread, and a background job is a task on it.
//! The browser host cannot block on a clock, so `sleep` checks the clock and
//! gives the thread to the other tasks until the time is over.

use std::pin::Pin;
use std::task::{Context, Poll};
use std::time::{Duration, Instant};

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};

use crate::file_commands::report;

const UNITS: [(&str, f64); 4] = [("s", 1.0), ("m", 60.0), ("h", 3600.0), ("d", 86400.0)];

/// Reads a time: a number of seconds, with a fraction if necessary, and an
/// optional unit: `s`, `m`, `h`, or `d`.
pub fn parse_duration(text: &str) -> Result<Duration, String> {
    let (number, factor) = UNITS
        .iter()
        .find_map(|&(unit, factor)| text.strip_suffix(unit).map(|number| (number, factor)))
        .unwrap_or((text, 1.0));
    number
        .parse::<f64>()
        .ok()
        .filter(|value| value.is_finite() && *value >= 0.0)
        .and_then(|value| Duration::try_from_secs_f64(value * factor).ok())
        .ok_or_else(|| format!("\"{text}\" is not a time; use 0.5, 2s, or 1m"))
}

/// Returns the sum of the times of `sleep`, or the reason that it has none:
/// no time, a word that is not a time, or a total that is too long.
pub fn total_duration(words: &[String]) -> Result<Duration, String> {
    if words.is_empty() {
        return Err(String::from("a time is missing"));
    }
    words.iter().try_fold(Duration::ZERO, |total, word| {
        total
            .checked_add(parse_duration(word)?)
            .ok_or_else(|| String::from("the total time is too long"))
    })
}

/// A future that is ready at its second poll, so that the other tasks run
/// once between.
#[derive(Default)]
struct YieldNow {
    yielded: bool,
}

impl Future for YieldNow {
    type Output = ();

    fn poll(mut self: Pin<&mut Self>, context: &mut Context<'_>) -> Poll<()> {
        if self.yielded {
            return Poll::Ready(());
        }
        self.yielded = true;
        context.waker().wake_by_ref();
        Poll::Pending
    }
}

async fn pause(duration: Duration) {
    let start = Instant::now();
    while start.elapsed() < duration {
        YieldNow::default().await;
    }
}

/// The `sleep` builtin: waits for the sum of its times.
pub struct Sleep {
    duration: Result<Duration, String>,
}

impl ParseArgs for Sleep {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: waits for a time, such as 0.5, 2s, or 1m"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        Ok(Self {
            duration: total_duration(&words),
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for Sleep {
    type Error = brush_core::Error;

    async fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, Self::Error> {
        match self.duration {
            Ok(duration) => {
                pause(duration).await;
                Ok(ExecutionResult::new(0))
            }
            Err(message) => Ok(ExecutionResult::new(report(
                &context,
                &format!("sleep: {message}"),
            ))),
        }
    }
}

/// The `pkill` builtin. No other process runs on WASI, so no process
/// matches, and the status is 1.
pub struct ProcessKill;

impl ParseArgs for ProcessKill {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: no process matches on WASI"))
    }

    fn parse(_invocation: Invocation<'_>) -> Result<Self, UsageError> {
        Ok(Self)
    }
}

impl<SE: ShellExtensions> Builtin<SE> for ProcessKill {
    type Error = brush_core::Error;

    fn execute(
        self,
        _context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(Ok(ExecutionResult::new(1)))
    }
}
