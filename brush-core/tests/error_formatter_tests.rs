//! Tests that an error the shell reported already is not shown again, also by the error
//! formatter of a host.

#![cfg(test)]
#![allow(clippy::panic_in_result_fn)]

use anyhow::Result;

#[derive(Clone, Default)]
struct LoudFormatter;

impl brush_core::extensions::ErrorFormatter for LoudFormatter {
    fn format_error(
        &self,
        error: &brush_core::Error,
        _shell: &brush_core::Shell<impl brush_core::extensions::ShellExtensions>,
    ) -> String {
        format!("loud: {error}\n")
    }
}

type LoudExtensions = brush_core::extensions::ShellExtensionsImpl<LoudFormatter>;

#[tokio::test]
async fn a_host_formatter_does_not_show_a_reported_error() -> Result<()> {
    let shell = brush_core::Shell::builder_with_extensions::<LoudExtensions>()
        .build()
        .await?;
    let error = brush_core::Error::from(brush_core::ErrorKind::Unimplemented("x"));

    let mut shown = Vec::new();
    shell.display_error(&mut shown, &error)?;
    assert_ne!(String::from_utf8(shown)?, "");

    let mut shown = Vec::new();
    shell.display_error(&mut shown, &error.into_reported())?;
    assert_eq!(String::from_utf8(shown)?, "");
    Ok(())
}
