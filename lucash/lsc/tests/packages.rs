//! Runs the `lsc` binary on scripts that import packages from a cache in a
//! temporary directory. lsc never uses the network, and never writes.

#[cfg(test)]
mod packages {
    use std::{fs, path::Path};

    use assert_cmd::Command;
    use lucash_lv::{cache::Cache, lockfile::Lockfile, resolved::Resolved, version::Version};

    const RETRY: &str = "github.com/acme/retry";

    fn lsc_in(directory: &Path, cache: &Path) -> Command {
        let mut command = Command::new(assert_cmd::cargo::cargo_bin!("lsc"));
        command
            .current_dir(directory)
            .env_remove("LUCASH_LEVEL")
            .env_remove("LUCASH_OFFLINE")
            .env_remove("LUCASH_GIT_MIRROR")
            .env("LUCASH_CACHE", cache);
        command
    }

    /// Puts a version of a source in the cache, and returns it.
    fn cached(cache: &Path, version: &str, files: &[(&str, &str)]) -> Resolved {
        let cache = Cache::new(cache);
        let staging = cache.staging().unwrap();
        for (name, contents) in files {
            let path = staging.path().join(name);
            fs::create_dir_all(path.parent().unwrap()).unwrap();
            fs::write(path, contents).unwrap();
        }
        let resolved = Resolved {
            version: Version::parse(version).unwrap(),
            tag: format!("v{version}"),
            commit: "0".repeat(40),
            extension: false,
            hash: cache.store(staging.path()).unwrap(),
        };
        cache.record(RETRY, &resolved).unwrap();
        resolved
    }

    const NUMBER: &str = "export function retry(times: number) {\n  echo \"$times\"\n}\n";
    const TEXT: &str = "export function retry(times: string) {\n  echo \"$times\"\n}\n";
    const CALL: &str = "import { retry } from \"gh:acme/retry@^1\"\nretry soon\n";

    #[test]
    fn lsc_checks_a_call_with_the_signature_in_a_cached_package() {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        cached(cache.path(), "1.2.0", &[("mod.lsh", NUMBER)]);
        fs::write(directory.path().join("call"), CALL).unwrap();

        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(1)
            .stdout(
                "call:2:7: error: argument 1 of `retry` must be a number, but \"soon\" is not a number\n",
            );
    }

    #[test]
    fn lsc_reports_a_name_that_a_cached_package_does_not_export() {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        cached(cache.path(), "1.2.0", &[("mod.lsh", NUMBER)]);
        let call = "import { retry, retries } from \"gh:acme/retry@^1\"\nretry 3\n";
        fs::write(directory.path().join("call"), call).unwrap();

        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(1)
            .stdout("call:1:17: error: \"gh:acme/retry@^1\" does not export `retries`\n");
    }

    #[test]
    fn lsc_reads_a_standard_module_from_the_binary_and_writes_no_file() {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        fs::write(
            directory.path().join("deploy"),
            "# typed: strong\nimport { run-cli } from \"std:cli\"\nfunction main(host: string): boolean {\n  echo \"$host\"\n}\nrun-cli main \"$@\"\n",
        )
        .unwrap();
        fs::write(
            directory.path().join("unknown"),
            "import { parse } from \"std:nope\"\n",
        )
        .unwrap();

        lsc_in(directory.path(), cache.path())
            .arg("deploy")
            .assert()
            .success();
        lsc_in(directory.path(), cache.path())
            .arg("unknown")
            .assert()
            .code(1)
            .stdout("unknown:1:1: error: cannot import \"std:nope\": lucash has no standard module named nope\n");
        assert_eq!(fs::read_dir(cache.path()).unwrap().count(), 0);
    }

    #[test]
    fn lsc_reports_a_package_that_is_not_in_the_cache_with_a_hint() {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("call"), CALL).unwrap();

        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(1)
            .stdout(
                "call:1:1: error: cannot import \"gh:acme/retry@^1\": the package is not in the cache; run `lv sync`\n",
            );
    }

    #[test]
    fn lsc_uses_the_locked_version_and_writes_no_lockfile() {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        let old = cached(cache.path(), "1.0.0", &[("mod.lsh", TEXT)]);
        cached(cache.path(), "1.2.0", &[("mod.lsh", NUMBER)]);
        fs::write(directory.path().join("lucash.toml"), "").unwrap();
        fs::write(directory.path().join("call"), CALL).unwrap();

        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(1);
        assert!(!directory.path().join("lucash.lock").exists());

        let mut lockfile = Lockfile::load(directory.path()).unwrap();
        lockfile.insert("gh:acme/retry@^1", old);
        lockfile.save().unwrap();
        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(0)
            .stdout("");
    }

    #[test]
    fn a_strong_import_of_a_package_needs_a_strict_module() {
        let directory = tempfile::tempdir().unwrap();
        let cache = tempfile::tempdir().unwrap();
        cached(cache.path(), "1.0.0", &[("mod.lsh", NUMBER)]);
        let strong = "# typed: strong\nimport { retry } from \"gh:acme/retry@^1\"\nretry 3\n";
        fs::write(directory.path().join("call"), strong).unwrap();

        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(1)
            .stdout(
                "call:2:1: error: module \"gh:acme/retry@^1\" is not strict or strong; add `# typed: strict` to it\n",
            );

        cached(
            cache.path(),
            "1.1.0",
            &[("mod.lsh", &format!("# typed: strict\n{NUMBER}"))],
        );
        lsc_in(directory.path(), cache.path())
            .arg("call")
            .assert()
            .code(0);
    }
}
