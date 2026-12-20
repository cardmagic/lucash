use std::time::Duration;

use crate::file_commands::parse_remove_words;
use crate::file_operations::Removal;
use crate::time_commands::parse_duration;

fn words(text: &str) -> Vec<String> {
    text.split_whitespace().map(String::from).collect()
}

#[test]
fn rm_reads_joined_and_separate_flags() {
    for text in ["-rf a", "-fr a", "-r -f a", "-Rf a"] {
        let (options, paths) = parse_remove_words(&words(text)).unwrap();

        assert_eq!(
            options,
            Removal {
                force: true,
                recursive: true
            },
            "{text}"
        );
        assert_eq!(paths, vec!["a"], "{text}");
    }
}

#[test]
fn rm_takes_each_word_after_double_dash_as_a_path() {
    let (options, paths) = parse_remove_words(&words("-f -- -r b")).unwrap();

    assert!(options.force && !options.recursive);
    assert_eq!(paths, vec!["-r", "b"]);
}

#[test]
fn rm_reports_an_option_that_it_does_not_know() {
    assert_eq!(
        parse_remove_words(&words("-x a")).unwrap_err(),
        "the option -x is not known"
    );
}

#[test]
fn sleep_reads_seconds_with_a_fraction_and_a_unit() {
    assert_eq!(parse_duration("0.2"), Ok(Duration::from_millis(200)));
    assert_eq!(parse_duration("2"), Ok(Duration::from_secs(2)));
    assert_eq!(parse_duration("3s"), Ok(Duration::from_secs(3)));
    assert_eq!(parse_duration("1m"), Ok(Duration::from_secs(60)));
    assert_eq!(parse_duration("1.5h"), Ok(Duration::from_secs(5400)));
}

#[test]
fn sleep_reports_a_time_that_is_not_a_number() {
    assert_eq!(
        parse_duration("soon"),
        Err(String::from("\"soon\" is not a time; use 0.5, 2s, or 1m"))
    );
    assert!(parse_duration("-1").is_err());
}
