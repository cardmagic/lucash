set shell := ["bash", "-euo", "pipefail", "-c"]

unexport RUSTUP_TOOLCHAIN

lucash_packages := `find lucash -mindepth 2 -maxdepth 2 -name Cargo.toml -exec awk -F'"' '/^name = /{print "-p " $2; exit}' {} \; | sort | tr '\n' ' '`

bash_path := env("BASH_PATH", `brew --prefix bash 2>/dev/null | sed 's|$|/bin/bash|' || command -v bash`)

# List the recipes.
default:
    @just --list

# The fast gate. Work is not done until this passes.
check: fmt-check lint test guardrails std

# The full gate for lucash code: the fast gate, coverage, the compat run, and the compat measurement.
ci: check coverage compat compat-score

# Check the format of the lucash crates.
fmt-check:
    cargo fmt {{ lucash_packages }} --check

# Run clippy with the strict lucash lints on the lucash crates.
lint:
    cargo clippy {{ lucash_packages }} --all-targets

# Run the tests of the lucash crates.
test:
    cargo test {{ lucash_packages }}

# Run the guardrail scripts: file length, comments, lint tables, fork diff, compat ratchet, compat queue.
guardrails:
    scripts/lucash/check-file-length.sh
    scripts/lucash/check-comments.sh
    scripts/lucash/check-lint-tables.sh
    scripts/lucash/check-fork-diff.sh
    scripts/lucash/compat.sh check
    scripts/lucash/compat-queue.sh check
    scripts/lucash/test/compat-queue-test.sh
    scripts/lucash/test/compat-measure-test.sh

# Check the standard library in lucash/std at the strong level, then run its lest tests with no network.
std:
    cargo build -q -p lucash-shell -p lsc
    target/debug/lsc --level strong $(find lucash/std -name '*.lsh' -not -path '*/lucash_modules/*')
    if grep -rn --include='*.lsh' --exclude-dir=lucash_modules 'lsc-expect-error' lucash/std; then echo "std: the standard library has no escape hatch; remove each lsc-expect-error line" >&2; exit 1; fi
    cd lucash/std && PATH="{{ justfile_directory() }}/target/debug:$PATH" LUCASH_OFFLINE=1 lucash lucash_modules/github.com/lucash-org/lest@*/bin/lest.lsh test

# Measure line coverage of the lucash crates. The minimum is 90%.
coverage:
    rm -f target/brush-*.profraw target/llvm-cov-target/*.profraw
    cargo llvm-cov --no-report {{ lucash_packages }}
    if compgen -G 'target/brush-*.profraw' >/dev/null; then mv target/brush-*.profraw target/llvm-cov-target/; fi
    cargo llvm-cov report {{ lucash_packages }} --fail-under-lines 90 --summary-only

# Run the bash compatibility suite against real bash, with the known_failure markers of the case files.
compat:
    scripts/lucash/compat.sh check
    cargo test --test brush-compat-tests -- --bash-path "{{ bash_path }}"

# Measure bash compatibility from the real behavior of four shells, and run the compat gates.
compat-score:
    BASH_PATH="{{ bash_path }}" scripts/lucash/compat-measure.sh

# Run the cases of compat patches on this tree: all patches, or the named ones.
compat-patch *ids:
    BASH_PATH="{{ bash_path }}" scripts/lucash/compat-queue.sh test {{ ids }}

# Move the pin to upstream/main with the compat patch queue, then run the full gate.
upstream-sync:
    git fetch --no-tags upstream main
    BASH_PATH="{{ bash_path }}" scripts/lucash/compat-queue.sh sync upstream/main
    just ci

# Run mutation tests on the lucash crates. This is slow, and it is not a gate.
mutants:
    cargo mutants {{ lucash_packages }}

# Format the code and apply the clippy fixes that are safe.
fix:
    cargo fmt {{ lucash_packages }}
    cargo clippy {{ lucash_packages }} --all-targets --fix --allow-dirty

# Add the upstream remote, and install the git hooks and the cargo tools.
setup:
    git remote get-url upstream >/dev/null 2>&1 || git remote add upstream https://github.com/reubeno/brush.git
    git fetch --no-tags upstream main
    rustup component add llvm-tools
    if command -v brew >/dev/null; then brew install prek cargo-nextest cargo-llvm-cov cargo-deny cargo-mutants; else cargo install --locked prek cargo-nextest cargo-llvm-cov cargo-deny cargo-mutants; fi
    prek install
