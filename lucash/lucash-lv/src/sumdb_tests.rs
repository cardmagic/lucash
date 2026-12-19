use std::fs;

use crate::{
    cache::Cache,
    json::Json,
    resolve::{Package, Resolver},
    resolve_tests::World,
    settings::{Mode, Settings},
    specifier::Specifier,
    test_proxy::Proxy,
    test_sum::{Log, hash_of},
};

pub const RETRY: &str = "gh/acme/retry";

/// A git mirror, a module proxy, and a checksum log with the same three
/// versions of acme/retry.
pub struct Services {
    pub world: World,
    pub proxy: Proxy,
    pub log: Log,
}

impl Services {
    pub fn new(versions: &[(&str, &str)]) -> Self {
        let services = Self {
            world: World::new(),
            proxy: Proxy::new(),
            log: Log::new(7),
        };
        for (version, contents) in versions {
            services.publish(version, contents);
        }
        services
    }

    /// Publishes a version with one file to the proxy and the log.
    pub fn publish(&self, version: &str, contents: &str) {
        self.proxy
            .publish("acme/retry", version, &[("mod.lsh", contents)]);
        self.log
            .add(RETRY, version, &hash_of(&[("mod.lsh", contents)]));
    }

    pub fn settings(&self) -> Settings {
        Settings {
            proxy: Some(self.proxy.server.base().to_owned()),
            sumdb: Some(self.log.server.base().to_owned()),
            sumdb_key: self.log.key(),
            ..self.world.settings(Mode::Online)
        }
    }

    /// Resolves a specifier with the lockfile of the project.
    pub fn resolve(&self, settings: &Settings, specifier: &str) -> Result<Package, String> {
        Resolver {
            settings,
            lock: Some(self.world.project.path()),
        }
        .package(&Specifier::parse(specifier)?)
    }

    /// The size of the head that the cache keeps.
    pub fn stored_size(&self) -> u64 {
        let sum = self.world.cache.path().join("sum");
        let folder = fs::read_dir(sum).unwrap().next().unwrap().unwrap().path();
        let text = fs::read_to_string(folder.join("latest")).unwrap();
        Json::parse(&text)
            .unwrap()
            .get("size")
            .and_then(Json::as_u64)
            .unwrap()
    }
}

pub const THREE: [(&str, &str); 3] = [
    ("v1.0.0", "one\n"),
    ("v1.2.0", "two\n"),
    ("v2.0.0", "major\n"),
];

const BAD_HASH: &str = "sha256:0000000000000000000000000000000000000000000000000000000000000000";

#[test]
fn a_fetch_checks_the_log_and_the_cache_keeps_its_head() {
    let services = Services::new(&THREE);
    let settings = services.settings();

    let package = services.resolve(&settings, "gh:acme/retry@^1").unwrap();

    assert_eq!(
        fs::read_to_string(package.folder.join("mod.lsh")).unwrap(),
        "two\n"
    );
    assert_eq!(services.log.requests(), ["/lookup/gh/acme/retry@v1.2.0"]);
    assert_eq!(services.stored_size(), 3);
    let offline = Settings {
        mode: Mode::Offline,
        ..settings
    };
    services.resolve(&offline, "gh:acme/retry@^1.2").unwrap();
    assert_eq!(services.log.requests().len(), 1);
}

#[test]
fn a_hash_that_differs_from_the_log_stops_the_fetch() {
    let services = Services::new(&THREE);
    services.log.rewrite(1, BAD_HASH);
    let settings = services.settings();

    let error = services.resolve(&settings, "gh:acme/retry@^1").unwrap_err();

    assert_eq!(
        error,
        format!(
            "gh/acme/retry v1.2.0 has hash {}, but the checksum log has {BAD_HASH}",
            hash_of(&[("mod.lsh", "two\n")])
        )
    );
    let cache = Cache::new(services.world.cache.path());
    assert_eq!(cache.versions("github.com/acme/retry"), []);
}

#[test]
fn a_head_with_a_bad_signature_stops_the_fetch() {
    let services = Services::new(&THREE);
    let settings = Settings {
        sumdb_key: Log::new(9).key(),
        ..services.settings()
    };

    assert_eq!(
        services.resolve(&settings, "gh:acme/retry@^1").err(),
        Some(String::from(
            "the signature of the checksum log head is not valid"
        ))
    );
}

#[test]
fn the_log_check_also_runs_for_a_git_fetch() {
    let services = Services::new(&THREE);
    services.log.rewrite(1, BAD_HASH);
    let settings = Settings {
        proxy: None,
        ..services.settings()
    };

    let error = services.resolve(&settings, "gh:acme/retry@^1").unwrap_err();

    assert!(
        error.ends_with(&format!("but the checksum log has {BAD_HASH}")),
        "{error}"
    );
    assert_eq!(services.proxy.requests(), Vec::<String>::new());
}

#[test]
fn lucash_sumdb_off_or_a_private_source_skips_the_log() {
    for change in [
        |settings: Settings| Settings {
            sumdb: None,
            ..settings
        },
        |settings: Settings| Settings {
            private: vec![String::from("github.com/acme/*")],
            ..settings
        },
    ] {
        let services = Services::new(&THREE);
        services.log.rewrite(1, BAD_HASH);

        let package = services.resolve(&change(services.settings()), "gh:acme/retry@^1");

        assert!(package.is_ok(), "{package:?}");
        assert_eq!(services.log.requests(), Vec::<String>::new());
    }
}

#[test]
fn a_version_that_the_log_does_not_know_is_an_error() {
    let services = Services::new(&THREE);
    services
        .proxy
        .publish("acme/retry", "v1.3.0", &[("mod.lsh", "three\n")]);

    assert_eq!(
        services
            .resolve(&services.settings(), "gh:acme/retry@^1")
            .err(),
        Some(String::from(
            "the checksum log has no record of gh/acme/retry v1.3.0"
        ))
    );
}
