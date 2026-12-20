use std::path::{Path, PathBuf};
use std::time::Duration;

use crate::file_commands::{parse_folder_words, parse_paths, parse_remove_words};
use crate::file_operations::Removal;
use crate::temporary_command::{parse_temporary, temporary_template};
use crate::time_commands::{parse_duration, total_duration};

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
    assert_eq!(parse_duration("1.5h"), Ok(Duration::from_mins(90)));
}

#[test]
fn sleep_reports_a_time_that_is_not_a_number() {
    assert_eq!(
        parse_duration("soon"),
        Err(String::from("\"soon\" is not a time; use 0.5, 2s, or 1m"))
    );
    assert!(parse_duration("-1").is_err());
}

#[test]
fn sleep_adds_its_times_and_reports_a_total_that_is_too_long() {
    assert_eq!(total_duration(&words("1 2s")), Ok(Duration::from_secs(3)));
    assert_eq!(
        total_duration(&words("1e19 1e19")),
        Err(String::from("the total time is too long"))
    );
    assert_eq!(total_duration(&[]), Err(String::from("a time is missing")));
}

#[test]
fn mktemp_reports_p_without_a_folder() {
    assert_eq!(
        parse_temporary(&words("-p"), Path::new("/tmp")).err(),
        Some(String::from("-p needs a folder"))
    );
}

#[test]
fn mktemp_puts_its_template_in_the_folder_of_p_or_t_or_tmpdir() {
    let absolute = |path: &Path| Path::new("/home/ann").join(path);
    let tmpdir = Path::new("/scratch");
    let cases = [
        ("-p work", "/home/ann/work/tmp.XXXXXXXXXX"),
        ("-d -p /data run.XXX", "/data/run.XXX"),
        ("-t run.XXX", "/scratch/run.XXX"),
        ("run.XXX", "/home/ann/run.XXX"),
        ("", "/scratch/tmp.XXXXXXXXXX"),
    ];
    for (text, expected) in cases {
        let request = parse_temporary(&words(text), tmpdir).unwrap();
        assert_eq!(
            temporary_template(&request, tmpdir, absolute),
            PathBuf::from(expected),
            "{text}"
        );
    }
}

#[test]
fn mkdir_reads_p_before_double_dash_and_each_word_after_it_as_a_path() {
    let only_paths = parse_folder_words(&words("-- -p")).unwrap();
    assert!(!only_paths.parents);
    assert_eq!(only_paths.paths, ["-p"]);

    let with_parents = parse_folder_words(&words("-p a -- -p b")).unwrap();
    assert!(with_parents.parents);
    assert_eq!(with_parents.paths, ["a", "-p", "b"]);
}

#[test]
fn mktemp_keeps_the_quiet_flag() {
    let tmpdir = Path::new("/tmp");
    assert!(parse_temporary(&words("-q"), tmpdir).unwrap().quiet);
    assert!(!parse_temporary(&words("run.XXX"), tmpdir).unwrap().quiet);
}

#[test]
fn mktemp_reports_an_unknown_option_and_a_second_template() {
    let tmpdir = Path::new("/tmp");
    assert_eq!(
        parse_temporary(&words("-x run.XXX"), tmpdir).err(),
        Some(String::from("unknown option \"-x\""))
    );
    assert_eq!(
        parse_temporary(&words("a.XXX b.XXX"), tmpdir).err(),
        Some(String::from("too many templates"))
    );
}

#[test]
fn mktemp_reads_the_word_after_double_dash_as_the_template() {
    let absolute = |path: &Path| Path::new("/home/ann").join(path);
    let request = parse_temporary(&words("-- -run.XXX"), Path::new("/tmp")).unwrap();
    assert_eq!(
        temporary_template(&request, Path::new("/tmp"), absolute),
        PathBuf::from("/home/ann/-run.XXX")
    );
}

#[test]
fn mkdir_reports_an_unknown_option_before_double_dash() {
    assert_eq!(
        parse_folder_words(&words("-m 755 out")).err(),
        Some(String::from("unknown option \"-m\""))
    );
    assert_eq!(
        parse_folder_words(&words("- out")).unwrap().paths,
        ["-", "out"]
    );
}

#[test]
fn mktemp_reports_a_template_with_a_slash_after_p_or_t() {
    let tmpdir = Path::new("/tmp");
    let message = Some(String::from("a template after -p or -t cannot hold a /"));
    assert_eq!(
        parse_temporary(&words("-p /data sub/run.XXX"), tmpdir).err(),
        message
    );
    assert_eq!(
        parse_temporary(&words("-t /etc/run.XXX"), tmpdir).err(),
        message
    );
    assert!(parse_temporary(&words("sub/run.XXX"), tmpdir).is_ok());
}

#[test]
fn touch_and_rmdir_read_double_dash_and_report_an_option() {
    assert_eq!(
        parse_paths(&words("-- -name")),
        Ok(vec![String::from("-name")])
    );
    assert_eq!(parse_paths(&words("-- dir")), Ok(vec![String::from("dir")]));
    assert_eq!(
        parse_paths(&words("- a")),
        Ok(vec![String::from("-"), String::from("a")])
    );
    assert_eq!(
        parse_paths(&words("-c a")),
        Err(String::from("unknown option \"-c\""))
    );
}
