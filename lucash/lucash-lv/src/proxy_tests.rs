use std::fs;

use crate::{
    resolve::{Package, Resolver},
    resolve_tests::World,
    settings::{Mode, Settings},
    specifier::Specifier,
    test_proxy::Proxy,
};

/// A proxy with the same versions of acme/retry as the git mirror of the
/// world.
fn proxy() -> Proxy {
    let proxy = Proxy::new();
    proxy.publish("acme/retry", "v1.0.0", &[("mod.lsh", "one\n")]);
    proxy.publish("acme/retry", "v1.2.0", &[("mod.lsh", "two\n")]);
    proxy.publish("acme/retry", "v2.0.0", &[("mod.lsh", "major\n")]);
    proxy
}

fn through(world: &World, proxy: Option<&Proxy>, private: &[&str]) -> Settings {
    Settings {
        proxy: proxy.map(|proxy| proxy.server.base().to_owned()),
        private: private
            .iter()
            .map(|pattern| (*pattern).to_owned())
            .collect(),
        ..world.settings(Mode::Online)
    }
}

fn package(settings: &Settings, specifier: &str) -> Result<Package, String> {
    Resolver {
        settings,
        lock: None,
    }
    .package(&Specifier::parse(specifier)?)
}

#[test]
fn a_gh_package_comes_from_the_proxy_with_the_hash_of_the_git_fetch() {
    let world = World::new();
    let proxy = proxy();
    let commit = proxy.publish(
        "acme/retry",
        "v1.3.0",
        &[("mod.lsh", "three\n"), ("lib/x.lsh", "x\n")],
    );

    let from_proxy = package(&through(&world, Some(&proxy), &[]), "gh:acme/retry@^1").unwrap();

    assert_eq!(
        fs::read_to_string(from_proxy.folder.join("mod.lsh")).unwrap(),
        "three\n"
    );
    assert_eq!(from_proxy.resolved.commit, commit);
    assert_eq!(from_proxy.resolved.tag, "v1.3.0");
    let other = World::new();
    other.mirror.publish(
        "github.com/acme/retry",
        "v1.3.0",
        &[("mod.lsh", "three\n"), ("lib/x.lsh", "x\n")],
    );
    let from_git = package(&through(&other, None, &[]), "gh:acme/retry@^1").unwrap();
    assert_eq!(from_proxy.resolved.hash, from_git.resolved.hash);
    assert_eq!(
        proxy.requests(),
        [
            "/gh/acme/retry/@v/list",
            "/gh/acme/retry/@v/v1.3.0.info",
            "/gh/acme/retry/@v/v1.3.0.tar"
        ]
    );
}

#[test]
fn the_proxy_path_of_a_package_is_in_lowercase() {
    let world = World::new();
    let proxy = proxy();

    let found = package(&through(&world, Some(&proxy), &[]), "gh:Acme/Retry@^1").unwrap();

    assert_eq!(
        fs::read_to_string(found.folder.join("mod.lsh")).unwrap(),
        "two\n"
    );
}

#[test]
fn a_repository_that_the_proxy_does_not_know_is_an_error() {
    let world = World::new();
    let proxy = proxy();

    assert_eq!(
        package(&through(&world, Some(&proxy), &[]), "gh:acme/none@^1").err(),
        Some(String::from(
            "the module proxy has no versions of github.com/acme/none"
        ))
    );
}

#[test]
fn a_version_without_its_archive_is_an_error() {
    let world = World::new();
    let proxy = proxy();
    proxy.add_version("acme/retry", "v1.4.0");

    let error = package(&through(&world, Some(&proxy), &[]), "gh:acme/retry@^1").unwrap_err();

    assert_eq!(
        error,
        "the module proxy has no version v1.4.0 of github.com/acme/retry"
    );
}

#[test]
fn without_a_proxy_a_private_source_or_a_git_specifier_uses_git() {
    let proxy = proxy();
    let cases: [(Option<&Proxy>, &[&str], &str); 3] = [
        (None, &[], "gh:acme/retry@^1"),
        (Some(&proxy), &["github.com/acme/*"], "gh:acme/retry@^1"),
        (Some(&proxy), &[], "git:github.com/acme/retry@^1"),
    ];

    for (origin, private, specifier) in cases {
        let world = World::new();
        let found = package(&through(&world, origin, private), specifier).unwrap();

        assert_eq!(
            fs::read_to_string(found.folder.join("mod.lsh")).unwrap(),
            "two\n"
        );
    }
    assert_eq!(proxy.requests(), Vec::<String>::new());
}

#[test]
fn a_bad_info_or_archive_from_the_proxy_is_an_error() {
    let world = World::new();
    let proxy = proxy();
    proxy.server.set(
        "/gh/acme/retry/@v/v2.0.0.info",
        200,
        "{\"Version\":\"v2.0.0\"}",
    );

    assert_eq!(
        package(&through(&world, Some(&proxy), &[]), "gh:acme/retry@^2").err(),
        Some(String::from(
            "the module proxy gave no commit for v2.0.0 of github.com/acme/retry"
        ))
    );

    let other = World::new();
    proxy.publish("acme/retry", "v3.0.0", &[("mod.lsh", "three\n")]);
    proxy
        .server
        .set("/gh/acme/retry/@v/v3.0.0.tar", 200, "not a tar archive");
    let error = package(&through(&other, Some(&proxy), &[]), "gh:acme/retry@^3").unwrap_err();
    assert!(
        error.starts_with("cannot unpack the archive of the module proxy: "),
        "{error}"
    );
}
