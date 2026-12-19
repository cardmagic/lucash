use crate::{
    specifier::{Specifier, is_package},
    version::Version,
};

fn parsed(text: &str) -> Specifier {
    Specifier::parse(text).unwrap()
}

#[test]
fn a_gh_specifier_names_a_repository_on_github() {
    let specifier = parsed("gh:acme/retry@^1");

    assert_eq!(specifier.host(), "github.com");
    assert_eq!(specifier.path(), "acme/retry");
    assert_eq!(specifier.source(), "github.com/acme/retry");
    assert_eq!(specifier.package(), "gh:acme/retry@^1");
    assert_eq!(specifier.range().text(), "^1");
    assert_eq!(specifier.file(), None);
    assert_eq!(specifier.name(), "retry");
}

#[test]
fn a_git_specifier_names_a_repository_on_any_host() {
    let specifier = parsed("git:repo.example.com/team/log.git@~2.1");

    assert_eq!(specifier.host(), "repo.example.com");
    assert_eq!(specifier.path(), "team/log.git");
    assert_eq!(specifier.name(), "log");
    assert!(specifier.range().matches(Version::parse("2.1.5").unwrap()));
}

#[test]
fn a_path_after_the_range_names_a_file_of_the_package() {
    let specifier = parsed("gh:acme/retry@^1/lib/backoff.lsh");

    assert_eq!(specifier.file(), Some("lib/backoff.lsh"));
    assert_eq!(specifier.package(), "gh:acme/retry@^1");
    assert_eq!(specifier.range().text(), "^1");
}

#[test]
fn a_range_can_have_spaces_and_commas() {
    let specifier = parsed("gh:acme/retry@>=1.2, <2");

    assert!(specifier.range().matches(Version::parse("1.9.0").unwrap()));
    assert!(!specifier.range().matches(Version::parse("2.0.0").unwrap()));
}

#[test]
fn a_specifier_without_a_range_takes_each_version() {
    let specifier = parsed("gh:acme/retry");

    assert_eq!(specifier.range().text(), "*");
    assert_eq!(specifier.package(), "gh:acme/retry");
}

#[test]
fn only_gh_and_git_specifiers_are_packages() {
    assert!(is_package("gh:acme/retry@^1"));
    assert!(is_package("git:repo.example.com/log@1"));
    assert!(!is_package("./lib/retry.lsh"));
    assert!(!is_package("retry"));
}

#[test]
fn a_specifier_with_a_bad_shape_is_an_error() {
    let shape = "a package specifier is gh:owner/repo@range or git:host/path@range";
    for text in [
        "gh:acme@^1",
        "gh:acme/retry/extra@^1",
        "git:repo.example.com@^1",
        "gh:acme/../retry@^1",
        "gh:acme/re try@^1",
        "gh:/retry@^1",
        "gh:acme/retry@^1/../../etc/passwd",
        "gh:acme/retry@^1/",
        "./lib.lsh",
    ] {
        assert_eq!(
            Specifier::parse(text).err(),
            Some(String::from(shape)),
            "{text}"
        );
    }
}

#[test]
fn a_specifier_with_a_bad_range_is_an_error() {
    assert_eq!(
        Specifier::parse("gh:acme/retry@^x").err(),
        Some(String::from("\"^x\" is not a version range"))
    );
}

#[test]
fn the_url_is_on_the_host_without_a_mirror() {
    assert_eq!(
        parsed("gh:acme/retry@^1").url(None),
        "https://github.com/acme/retry"
    );
    assert_eq!(
        parsed("git:repo.example.com/team/log@1").url(None),
        "https://repo.example.com/team/log"
    );
}

#[test]
fn a_git_mirror_puts_the_host_and_path_after_its_base() {
    let specifier = parsed("gh:acme/retry@^1");

    assert_eq!(
        specifier.url(Some("https://mirror.example.com/git/")),
        "https://mirror.example.com/git/github.com/acme/retry"
    );
    assert_eq!(
        specifier.url(Some("/srv/mirror")),
        "file:///srv/mirror/github.com/acme/retry"
    );
}
