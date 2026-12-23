//! Anonymous pipes backed by the operating system.

pub(crate) use std::io::{PipeReader, PipeWriter};

/// Makes an anonymous pipe, with a higher limit of open files if the process ran out.
pub(crate) fn pipe() -> std::io::Result<(PipeReader, PipeWriter)> {
    crate::sys::resource::with_more_open_files(std::io::pipe)
}
