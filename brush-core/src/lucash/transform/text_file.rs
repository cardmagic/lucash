//! A program in memory that the shell reads as it reads a script file.

use std::io::{Cursor, Read, Write};
use std::sync::Arc;

use crate::openfiles;

/// The text of a program, for reading only.
#[derive(Clone)]
pub(super) struct TextFile(Cursor<Arc<[u8]>>);

impl TextFile {
    /// Returns an open file that reads the text from its start.
    pub(super) fn open(text: String) -> openfiles::OpenFile {
        let bytes: Arc<[u8]> = Arc::from(text.into_bytes());
        openfiles::OpenFile::Stream(Box::new(Self(Cursor::new(bytes))))
    }
}

impl openfiles::Stream for TextFile {
    fn clone_box(&self) -> Box<dyn openfiles::Stream> {
        Box::new(self.clone())
    }

    #[cfg(unix)] // ast-grep-ignore: platform-cfg-outside-sys
    fn try_clone_to_owned(&self) -> Result<std::os::fd::OwnedFd, crate::error::Error> {
        Err(crate::error::ErrorKind::CannotConvertToNativeFd.into())
    }

    #[cfg(unix)] // ast-grep-ignore: platform-cfg-outside-sys
    fn try_borrow_as_fd(&self) -> Result<std::os::fd::BorrowedFd<'_>, crate::error::Error> {
        Err(crate::error::ErrorKind::CannotConvertToNativeFd.into())
    }
}

impl Read for TextFile {
    fn read(&mut self, buf: &mut [u8]) -> std::io::Result<usize> {
        self.0.read(buf)
    }
}

impl Write for TextFile {
    fn write(&mut self, _buf: &[u8]) -> std::io::Result<usize> {
        Err(std::io::Error::from(std::io::ErrorKind::Unsupported))
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}
