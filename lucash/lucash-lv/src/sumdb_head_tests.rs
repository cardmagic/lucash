use crate::sumdb_tests::{RETRY, Services, THREE};

#[test]
fn a_larger_head_must_extend_the_stored_head() {
    let services = Services::new(&THREE[..1]);
    let settings = services.settings();
    services.resolve(&settings, "gh:acme/retry@~1.0").unwrap();
    assert_eq!(services.stored_size(), 1);
    services.publish("v1.2.0", "two\n");

    services.resolve(&settings, "gh:acme/retry@^1.2").unwrap();

    assert_eq!(services.stored_size(), 2);
    assert!(
        services
            .log
            .requests()
            .contains(&String::from("/proof/consistency?old=1&new=2"))
    );
}

#[test]
fn a_consistency_proof_that_is_not_valid_is_an_error() {
    let services = Services::new(&THREE[..1]);
    let settings = services.settings();
    services.resolve(&settings, "gh:acme/retry@~1.0").unwrap();
    services.publish("v1.2.0", "two\n");
    services.log.server.set(
        "/proof/consistency?old=1&new=2",
        200,
        format!("{{\"proof\":[\"{}\"]}}", "0".repeat(64)),
    );

    assert_eq!(
        services.resolve(&settings, "gh:acme/retry@^1.2").err(),
        Some(String::from(
            "the checksum log is not consistent with its earlier head of 1 records, so it changed its past"
        ))
    );
    assert_eq!(services.stored_size(), 1);
}

#[test]
fn a_log_that_shrinks_is_an_error() {
    let services = Services::new(&THREE);
    let settings = services.settings();
    services.resolve(&settings, "gh:acme/retry@^1").unwrap();
    services.log.serve(1);

    assert_eq!(
        services.resolve(&settings, "gh:acme/retry@~1.0").err(),
        Some(String::from(
            "the checksum log shrank from 3 to 1 records, so it changed its past"
        ))
    );
}

#[test]
fn a_log_with_another_root_for_the_same_size_is_an_error() {
    let services = Services::new(&THREE);
    let settings = services.settings();
    services.resolve(&settings, "gh:acme/retry@^1").unwrap();
    services.log.rewrite(
        2,
        "sha256:1111111111111111111111111111111111111111111111111111111111111111",
    );

    assert_eq!(
        services.resolve(&settings, "gh:acme/retry@~1.0").err(),
        Some(String::from(
            "the checksum log has two roots for 3 records, so it changed its past"
        ))
    );
    assert!(RETRY.starts_with("gh/"));
}
