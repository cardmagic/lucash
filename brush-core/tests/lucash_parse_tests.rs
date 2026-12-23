//! Tests that the lucash source transform runs on each way to parse a program.

#![cfg(test)]
#![allow(clippy::panic_in_result_fn)]

use anyhow::Result;

fn say_to_echo(source: &brush_core::SourceText<'_>) -> String {
    source.text.replace("say", "echo")
}

#[tokio::test]
async fn parse_from_a_reader_runs_the_source_transform() -> Result<()> {
    brush_core::set_source_transform(say_to_echo);
    let shell = brush_core::Shell::builder().build().await?;

    let from_reader = shell.parse(&b"say hi\n"[..])?;
    let from_string = shell.parse_string("say hi\n")?;

    assert_eq!(from_reader.to_string(), from_string.to_string());
    assert!(from_reader.to_string().contains("echo hi"));
    Ok(())
}

#[tokio::test]
async fn parse_from_a_reader_takes_text_that_is_not_utf8() -> Result<()> {
    brush_core::set_source_transform(say_to_echo);
    let shell = brush_core::Shell::builder().build().await?;

    let program = shell.parse(&b"say \xff\n"[..])?;

    assert!(program.to_string().starts_with("echo "));
    Ok(())
}
