use std::fs;

use crate::sumdb_tests::{Services, THREE};

const LOOKUP: &str = "/lookup/gh/acme/retry@v1.2.0";

/// Resolves `gh:acme/retry@^1` once, and returns its error.
fn error_of(services: &Services) -> String {
    services
        .resolve(&services.settings(), "gh:acme/retry@^1")
        .unwrap_err()
}

#[test]
fn a_lookup_that_is_not_json_or_lacks_its_fields_is_an_error() {
    let services = Services::new(&THREE);
    services.log.server.set(LOOKUP, 200, "not json");
    assert_eq!(
        error_of(&services),
        "the checksum log gave an answer that is not valid JSON"
    );

    let other = Services::new(&THREE);
    other.log.server.set(LOOKUP, 200, "{\"id\":1}");
    assert_eq!(
        error_of(&other),
        "the checksum log gave a lookup without id, hash, proof, and head"
    );
}

#[test]
fn an_inclusion_proof_that_is_not_valid_is_an_error() {
    let services = Services::new(&THREE);
    let text = format!(
        "{{\"id\":1,\"hash\":\"x\",\"proof\":[],\"head\":{}}}",
        services.log.head_json()
    );
    services.log.server.set(LOOKUP, 200, text);

    assert_eq!(
        error_of(&services),
        "the checksum log gave a proof for gh/acme/retry v1.2.0 that is not valid"
    );
}

#[test]
fn a_missing_consistency_proof_is_an_error() {
    let services = Services::new(&THREE[..1]);
    let settings = services.settings();
    services.resolve(&settings, "gh:acme/retry@~1.0").unwrap();
    services.publish("v1.2.0", "two\n");
    services
        .log
        .server
        .set("/proof/consistency?old=1&new=2", 404, "");

    assert_eq!(
        services.resolve(&settings, "gh:acme/retry@^1.2").err(),
        Some(String::from(
            "the checksum log has no consistency proof from 1 to 2 records"
        ))
    );
}

#[test]
fn a_stored_head_that_is_not_valid_is_an_error_with_its_path() {
    let services = Services::new(&THREE);
    let settings = services.settings();
    services.resolve(&settings, "gh:acme/retry@~1.0").unwrap();
    let sum = services.world.cache.path().join("sum");
    let folder = fs::read_dir(&sum).unwrap().next().unwrap().unwrap().path();
    fs::write(folder.join("latest"), "{}").unwrap();

    assert_eq!(
        services.resolve(&settings, "gh:acme/retry@^1.2").err(),
        Some(format!(
            "{} is not a valid head; remove it",
            folder.join("latest").display()
        ))
    );
}
