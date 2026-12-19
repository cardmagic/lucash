use crate::{
    cli::Dispatch,
    cli_tests::{Run, run_with},
    sumdb_tests::{Services, THREE},
};

const BAD_HASH: &str = "sha256:2222222222222222222222222222222222222222222222222222222222222222";

/// Runs `lv add gh:acme/retry@^1` with the proxy and the log of the
/// services as variables, and other values of some variables.
fn add(services: &Services, changes: &[(&str, &str)]) -> Run {
    add_specifier(services, changes, "gh:acme/retry@^1")
}

/// Runs `lv add SPECIFIER` with the proxy and the log of the services.
fn add_specifier(services: &Services, changes: &[(&str, &str)], specifier: &str) -> Run {
    let key = services.log.key();
    let mut variables = vec![
        ("LUCASH_PROXY", services.proxy.server.base()),
        ("LUCASH_SUMDB", services.log.server.base()),
        ("LUCASH_SUMDB_KEY", key.as_str()),
    ];
    variables.extend_from_slice(changes);
    run_with(
        &services.world,
        services.world.project.path(),
        &variables,
        &["lv", "add", specifier],
    )
}

#[test]
fn lv_add_fetches_through_the_proxy_and_checks_the_log() {
    let services = Services::new(&THREE);

    let result = add(&services, &[]);

    assert_eq!(result.errors, "");
    assert_eq!(
        result.output,
        "added retry = \"gh:acme/retry@^1\" (1.2.0)\n"
    );
    assert_eq!(services.proxy.requests().len(), 3);
    assert_eq!(services.log.requests(), ["/lookup/gh/acme/retry@v1.2.0"]);
}

#[test]
fn a_hash_that_the_log_does_not_have_stops_lv_add() {
    let services = Services::new(&THREE);
    services.log.rewrite(1, BAD_HASH);

    let result = add(&services, &[]);

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert!(
        result
            .errors
            .ends_with(&format!("but the checksum log has {BAD_HASH}\n")),
        "{}",
        result.errors
    );
    assert!(!services.world.project.path().join("lucash.toml").exists());
}

#[test]
fn a_key_that_does_not_sign_the_head_stops_lv_add() {
    let services = Services::new(&THREE);
    let other = crate::test_sum::Log::new(3).key();

    let result = add(&services, &[("LUCASH_SUMDB_KEY", other.as_str())]);

    assert_eq!(
        result.errors,
        "lv: the signature of the checksum log head is not valid\n"
    );
}

#[test]
fn lucash_proxy_direct_uses_git_and_still_checks_the_log() {
    let services = Services::new(&THREE);

    let result = add(&services, &[("LUCASH_PROXY", "direct")]);

    assert_eq!(result.dispatch, Dispatch::Exit(0), "{}", result.errors);
    assert_eq!(services.proxy.requests(), Vec::<String>::new());
    assert_eq!(services.log.requests().len(), 1);
}

#[test]
fn lucash_sumdb_off_and_lucash_private_skip_the_services() {
    let services = Services::new(&THREE);
    services.log.rewrite(1, BAD_HASH);

    let off = add(&services, &[("LUCASH_SUMDB", "off")]);
    assert_eq!(off.dispatch, Dispatch::Exit(0), "{}", off.errors);
    assert_eq!(services.log.requests(), Vec::<String>::new());

    let private = Services::new(&THREE);
    private.log.rewrite(1, BAD_HASH);
    let result = add(&private, &[("LUCASH_PRIVATE", "github.com/acme/*")]);
    assert_eq!(result.dispatch, Dispatch::Exit(0), "{}", result.errors);
    assert_eq!(private.proxy.requests(), Vec::<String>::new());
    assert_eq!(private.log.requests(), Vec::<String>::new());
}

#[test]
fn a_log_that_shrinks_stops_lv_add() {
    let services = Services::new(&THREE);
    add(&services, &[]);
    services.log.serve(1);

    let result = add_specifier(&services, &[], "gh:acme/retry@~1.0");

    assert_eq!(result.dispatch, Dispatch::Exit(1));
    assert_eq!(
        result.errors,
        "lv: the checksum log shrank from 3 to 1 records, so it changed its past\n"
    );
}
