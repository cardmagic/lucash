set shell := ["bash", "-euo", "pipefail", "-c"]

unexport RUSTUP_TOOLCHAIN

lucash_packages := `find lucash -mindepth 2 -maxdepth 2 -name Cargo.toml -exec awk -F'"' '/^name = /{print "-p " $2; exit}' {} \; | sort | tr '\n' ' '`

bash_path := env("BASH_PATH", `brew --prefix bash 2>/dev/null | sed 's|$|/bin/bash|' || command -v bash`)

# List the recipes.
default:
    @just --list

# The fast gate. Work is not done until this passes.
check: fmt-check lint test guardrails std

# The full gate for lucash code: the fast gate, coverage, and the compat run.
ci: check coverage compat

# Check the format of the lucash crates.
fmt-check:
    cargo fmt {{ lucash_packages }} --check

# Run clippy with the strict lucash lints on the lucash crates.
lint:
    cargo clippy {{ lucash_packages }} --all-targets

# Run the tests of the lucash crates.
test:
    cargo test {{ lucash_packages }}

# Run the guardrail scripts: file length, comments, lint tables, fork diff, compat ratchet.
guardrails:
    scripts/lucash/check-file-length.sh
    scripts/lucash/check-comments.sh
    scripts/lucash/check-lint-tables.sh
    scripts/lucash/check-fork-diff.sh
    scripts/lucash/compat.sh check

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

# Run the bash compatibility suite against real bash, then print the score.
compat:
    scripts/lucash/compat.sh check
    cargo test --test brush-compat-tests -- --bash-path "{{ bash_path }}"

# Print the bash compatibility score from the case files.
compat-score:
    scripts/lucash/compat.sh score

# Merge upstream brush, then run the full gate.
upstream-sync:
    git fetch --no-tags upstream main
    git merge --no-edit -m "chore: merge upstream brush $(git rev-parse --short upstream/main)" upstream/main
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
