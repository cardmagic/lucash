# Agent guide for lucash

Lucash is **a regular old Bash shell with modern gradual typing**. Start with a Bash script and add types one function at a time, the same way TypeScript adds types to JavaScript.

This file adds to the root `AGENTS.md`, which comes from brush. Where the two files disagree, this file wins.

## Product rules

- Lead with "Gradual typing for Bash". Show how to add types to an existing function before introducing contracts or agent-written scripts.
- Back each safety claim with the check that enforces it. The shell runs `lsc` before a strict or strong file runs. `lsc --verify` uses Z3 to check supported contracts. The runtime checks incoming values. Name the limits too, such as `# lsc-expect-error` and the clauses that Z3 cannot model. A contract limits values. It cannot make a command safe. Brush is the bash engine and an implementation detail. Do not describe lucash as "brush plus ...".
- Gradual typing comes first. The new data syntax (arrays, records, iteration) comes after it.
- Syntax mode: lucash syntax starts only after a lucash keyword (`var`, `const`, `type`, a typed `function`, `for (… of …)`), on a name that `var` or `const` declared, or on a call with a block (`name … do` or `name … {`) where `import` bound `name` or `name` is a typed function of the file with a `block` parameter last. All other text is bash. The `--posix-bash` flag turns the keywords off.
- Type model: `lsc`, the lucash type checker, finds type errors before a script runs. The runtime checks a declared type where outside data comes in. Code with no annotations runs as plain bash.
- The language spec is `docs/lucash/language.md`. The README shows the typing steps before the keyword table.

## How lucash works

1. `lucash-syntax` translates lucash forms into bash before brush parses the text. Each output line comes from the input line with the same number, so line numbers stay correct.
   - A first pass with the brush tokenizer finds each line that starts inside a word: in a quoted string over several lines, or in a heredoc body. Such a line gets no translation, so an awk program in single quotes keeps its `if (…) {` lines.
   - A typed signature becomes a bash function that binds its parameters with `__lucash_local`, a declaration builtin that, unlike `local`, also binds a parameter that has the name of a global constant. A call of `__lucash_signature_define` in front of the function gives the runtime its parameters, and the hook of definitions records them under the name that the function gets. Each parameter whose type does not take all text gets `__lucash_check_argument`, which converts the argument, writes it back, and attaches the type. An optional parameter (`name?: type`) gets the check only when the call gives the argument. A `block` parameter gets a check that its argument names a function, with no conversion. A `block` parameter can come after a rest parameter: the rest parameter then gets each argument before the last one.
   - A typed signature without its `{` starts a contract. A scan finds its `requires` and `ensures` lines and the `{` line before the line pass. A `requires` line calls `__lucash_require`. If the function has an `ensures` clause, the `{` line defines `__lucash_body_NAME` for the body, and the `}` of the body gets a call of that function and of `__lucash_ensure`. lsc and the module exports treat that function as part of NAME.
   - `const` and `var` become calls to `__lucash_declare`. `type Name = T` becomes a call to `__lucash_type_alias`.
   - A typed `local`, `declare`, `typeset`, or `readonly` becomes the bash command and a call to `__lucash_type`. A tokenizer pass also finds these commands after `{`, `;`, `then`, or `do` on a line.
   - `if (…) {`, `} else if (…) {`, `} else {`, and `while (…) {` call `__lucash_condition`, and their `}` becomes `fi` or `done`.
   - `for (const x of xs) {` and `xs.each { |x|` become bash `for` loops, and their `}` becomes `done`. A chain such as `xs.filter(…).each {` or `xs[i].each {` first stores the receiver in `__lucash_values`. A second pass finds each `}` with the brush tokenizer, so a `}` in quotes, a comment, or a heredoc does not count. `xs.each do |x|` changes only its first line, and its bash `done` stays.
   - A call with a block, such as `retry 3 do`, becomes two functions on its line: `__lucash_block_N` holds the body, and `__lucash_block_N_call` holds the call with the block name as the last argument. The call takes a block only if `import` bound its name, or if its name is a typed function of the program with a `block` parameter last. A last pass (`do_blocks.rs`) finds the `done` of a `do` block with the brush tokenizer, and the `}` or `done` runs the call function.
   - `.each` works only on a name that `const` or `var` declared. `translate_in_session` keeps the declared names, the imported names, the block number, and the return types of typed functions across the parts of stdin.
   - A `needs NAME "RANGE"` line becomes a call with no words. The gate puts one `__lucash_needs` call in front of line 1, so each `needs` check runs before the first line.
2. `lucash-runtime` holds the builtins that the translated bash calls. They parse and evaluate expressions, check and convert types, and store bash scalars, indexed arrays, or associative arrays.
   - A nested array or record goes into its bash element as JSON text. A variable keeps its type in its type tag: `name:type` for a declared type, which each later assignment must meet, and `name=type` for the inferred type of a `const` or `var` without a type, which only the reads use.
   - An expression that calls a function or runs `$(…)` stops at the call. The builtin runs the call, keeps its value, and evaluates again (`shell_run.rs`), so each call runs once, from left to right.
   - A type error prints `file:line: error: …` and stops a script with status 2. At an interactive prompt, it prints `error: …` with no file and line, and returns status 2.
   - An import of a `.d.lsh` file loads nothing.
   - The runtime keeps each block function global, also in a module, so that a module can call a block from another file.
3. `lsc` translates a script, parses the bash with brush-parser, and checks it. It checks each literal argument of a typed call or a declared command, the literal values of typed names, the types of `const` and `var` values with narrowing in `if` branches, and the types that it infers for bash words. It reports a call that has too few arguments to hold the block of its function, and a call that gives too few or too many arguments when each argument gives exactly one word. It reports each name that an import lists and the module does not export. It reports unknown methods, properties and object fields where it knows the type. It checks the names in each contract clause and condition, and it folds each `requires` clause at a call whose arguments are literal text. A `# typed: strict` or `# typed: strong` line adds the rules of that level.
4. `lucash-shell` is the `lucash` binary. It sets the brush glue and runs the brush entry point. Its gate checks a strict or strong file before the file runs. The gate gets the absolute path of a script file, so that it can find the modules of the file. It keeps each check that passed in `<cache>/gate/`, keyed by the sha256 of each checked file, the version, and the level. With `--posix-bash`, the gate returns the text as it is, so no lucash form translates.
5. `lucash-lv` holds the package manager: `gh:` and `git:` specifiers, semver ranges, retracted versions, the hashed cache, `lucash.lock`, `lucash.toml`, and the `lv` and `lvx` commands, with `lv search` and `lv lucash install`. The runtime import, lsc, and the gate call its `Resolver`. Its two origins are the module proxy for `gh:` packages and the `git` command. It checks each new `gh:` version against the checksum log, with Ed25519 from `ed25519-dalek` and its own SHA-256 and JSON reader, and it gets URLs with `curl`. `lucash-shell` calls its `dispatch` first: the names `lv` and `lvx` run a command or give the shell its words, and each other name runs the shell. Tests point `LUCASH_GIT_MIRROR` at local git repositories and run a local proxy, log, and release server on `std::net::TcpListener`, so no test uses the network.
6. `lucash/std` holds the standard library: lucash modules that a script imports with `std:NAME`, such as `std:cli`. `lucash-lv/src/std_library.rs` embeds each file with `include_str!`, so a new file of `lucash/std` needs a line in its `FILES` list (a unit test checks it). The runtime writes the modules once into `std/sha256-<hex>` of the cache. `lsc` reads them from the binary and never writes. Only the standard library calls `__lucash_signature` and `__lucash_check`.

The brush glue, all process-wide or opt-in, so the `brush` binary stays pure bash:

| Hook | File | Set by |
|---|---|---|
| `set_source_transform`: the text, the absolute path of a script file, and the interactive flag | `brush-core/src/lucash/source.rs` | `lucash-shell` |
| `set_product_name` (`~/.lucashrc`, `~/.lucash_history`, `~/.config/lucash/config.toml`) | `brush-core/src/lucash.rs` | `lucash-shell` |
| `set_product_version`: the text of `--version` | `brush-shell/src/lucash/version.rs` | `lucash-shell` |
| `Registration::hidden` | `brush-core/src/builtins.rs` | `lucash-runtime` |
| `set_value_check`: the check of each assignment to a variable with a type tag | `brush-core/src/lucash/types.rs` | `lucash-runtime` (`set_hooks`) |
| `set_json_text`: the text of `${name@J}` | `brush-core/src/lucash/json.rs` | `lucash-runtime` (`set_hooks`) |
| `exported_json`: an exported variable with a lucash array or record gives its JSON text to a child process | `brush-core/src/lucash/export.rs` | built in, only for a variable with a type tag |
| `report_in_frame`: a type error in a function prints with the line of the function | `brush-core/src/lucash/frames.rs` | built in, only for a lucash type error |
| `enable_json_transform`: the parser reads `${name@J}` | `brush-parser/src/lucash.rs` | `set_json_text`, and `lsc` |
| `lucash::enable`: the builtins, and `lucash_runtime::set_hooks` | `brush-shell/src/lucash.rs` | `lucash-shell` |
| `lucash::set_argument_filter`: removes `--strict`, `--strong`, `--offline`, and `--posix-bash` | `brush-shell/src/lucash.rs` | `lucash-shell` |

## Where code goes

- Put lucash logic in a crate under `lucash/`.
- Put a standard module in `lucash/std/`, and its lest tests in `lucash/std/test/`. Write each lest test first. Each module is `# typed: strong`, with no `# lsc-expect-error` line, 300 lines per file, and 40 lines per function. A helper file of a module goes in a folder with the name of the module, such as `lucash/std/cli/help.lsh`, so that `std:` cannot import it. `lucash/std` vendors lest with `lv vendor`, so the tests need no network. To update lest, run `lv lock` and `lv vendor` in `lucash/std`.
- A brush crate gets only thin glue: a module named `lucash.rs`, plus small call sites.
- A fix of bash behavior in a brush crate is not glue. Make it a compat patch in `lucash/compat/patches/`, with its own regression cases. `lucash/compat/README.md` tells how.
- `scripts/lucash/check-fork-diff.sh` limits the glue. Each brush file can get 50 added lines, all brush files together can get 1,500, and a new brush file can have 300 lines.
- To add a lucash crate:
  1. Put it in `lucash/<name>/`.
  2. Add it to the workspace members in the root `Cargo.toml`.
  3. Copy `lucash/lints.toml` to the end of its `Cargo.toml`, with no change.
  4. Add a `LICENSE` symlink to `../../LICENSE`.

## Stay current with upstream brush

Lucash merges upstream brush often. Its history contains each upstream commit. The brush files have three layers: upstream brush at the pin of `lucash/compat/queue.ini`, the compat patches, and the lucash glue. `lucash/compat/README.md` tells how the layers work.

- The remote `upstream` points to `https://github.com/reubeno/brush.git`. `just setup` adds it.
- `just upstream-sync` runs `scripts/lucash/compat-queue.sh sync upstream/main`, then `just ci`. The sync retires each compat patch whose cases pass on pristine upstream, replays the other patches, merges the glue, and commits a merge with upstream as the second parent.
- The `upstream-sync` workflow does the same each Monday. It opens a pull request when the sync is clean and the gates pass. Otherwise, it opens an issue.
- Merge a sync pull request with a merge commit. Do not merge upstream with a plain `git merge`: `compat-queue.sh check` fails when the pin is not the merge base of `HEAD` and `upstream/main`.
- Keep the brush crates, their names, and their file layout as upstream has them. A rename or a move in a brush crate makes each later merge conflict.
- When the sync stops on a conflict of a patch, adapt only that patch in `target/compat/sync/replay`, then run `scripts/lucash/compat-queue.sh sync --continue`.
- When the sync stops on a conflict of the glue:
  1. Take the upstream version of the file.
  2. Apply the lucash glue again.
  3. Do not change upstream logic.
  4. Run `scripts/lucash/compat-queue.sh sync --continue`.

## Release

A release is a GitHub release with a `vX.Y.Z` tag. Users install it from the Homebrew tap [cardmagic/homebrew-tap](https://github.com/cardmagic/homebrew-tap) with `brew install cardmagic/tap/lucash`. The tap formula installs the release binaries, so a user needs no Rust.

1. Set the same `version` in the `Cargo.toml` of the six lucash crates: `lucash-shell`, `lsc`, `lucash-syntax`, `lucash-runtime`, `lucash-lv`, and `lucash-wasm`. Build once, so that `Cargo.lock` changes too. Commit `chore: release lucash X.Y.Z`, and push it to `main`.
2. Wait until the `lucash` and `CI` workflows pass on that commit. Do not push to `main` while you wait: a newer push cancels the `CI` run in progress.
3. Publish the release on that commit: `gh release create vX.Y.Z --target <commit> -R lucash-org/lucash --notes-file <file>`. The `lucash release` workflow (`.github/workflows/lucash-release.yml`) then builds `lucash` and `lsc` for macOS and Linux, on arm64 and x86-64. For each target, it uploads `lucash-<target>.tar.gz` and `lucash-<target>.sha256` to the release.
   - The workflow also builds `lucash.wasm` and `lsc.wasm` for WASI (`wasm32-wasip2`), and uploads `lucash-wasm32-wasip2.tar.gz` and `lucash-wasm32-wasip2.sha256`. The playground at play.lucash.org uses this archive. The Homebrew formula does not.
   - If a build fails, fix the workflow on `main`, then build the tag again: `gh workflow run "lucash release" -R lucash-org/lucash --ref main -f tag=vX.Y.Z`. That run uses the workflow of `main` and the code of the tag, so the tag does not move.
   - The workflow attests the build provenance of each archive with `actions/attest`. The install script at https://lucash.org/install.sh (in `lucash-org/lucash-docs`) checks the attestation of each release after v0.4.0 with `gh attestation verify` when `gh` is logged in. It accepts an attestation from a run on the tag or, for a rebuild, on `main`.
   - When the secret `LUCASH_DOCS_DEPLOY_HOOK` is set, the `rebuild-site` job posts to that Workers Builds deploy hook after the uploads. lucash.org then builds again and shows the new release and its bash compatibility score. Without the secret, the job prints a warning, and the site changes only at its next deploy.
4. Update `Formula/lucash.rb` in the tap. Its local clone is `~/Sites/personal/homebrew-tap`.
   - Change the version in each of the four `url` lines.
   - Copy each `sha256` from the `.sha256` files: `gh release download vX.Y.Z -R lucash-org/lucash -p '*.sha256' -O -`.
   - Commit `fix: bump lucash to X.Y.Z`, and push. Homebrew reads a tap only from GitHub, so a local change has no effect.
5. Check the install: `brew update`, `brew reinstall cardmagic/tap/lucash`, `brew test cardmagic/tap/lucash`, and `brew audit --strict --online cardmagic/tap/lucash`.

- The README gives `brew install cardmagic/tap/lucash` with no version. Do not write a version number in the README or in other docs.
- `brew install --HEAD cardmagic/tap/lucash` builds `main` from source with Rust.

## Commands

| Command | When to use it |
|---|---|
| `just check` | Before you say that work is done. It must pass. |
| `just ci` | Before a pull request. |
| `just compat` | After a change to bash behavior. |
| `just compat-score` | To measure bash compatibility from real behavior, for pristine brush, patched brush, `lucash`, and `lucash --posix-bash`. It runs the compat gates. |
| `just compat-patch ID…` | To run the regression cases of compat patches on this tree. |
| `scripts/lucash/compat-queue.sh record ID` | To write the brush changes of the working tree as a compat patch. |
| `just std` | After a change to the standard library. `just check` runs it too. |
| `cargo test --test brush-compat-tests -- '<case name>'` | To run one compat case. |
| `cargo test -p lucash-shell --test lucash-cases` | To run the lucash YAML cases. |
| `scripts/lucash/wasm-smoke.sh` | After a change that can affect WASI, such as a new call to the platform. It needs `wasmtime`. On WASI, the standard library panics for `std::env::temp_dir()` and `std::process::id()`, so use `lucash_lv::temporary`. |

The `justfile` unexports `RUSTUP_TOOLCHAIN`, so cargo uses `rust-toolchain.toml`. Outside `just`, run `env -u RUSTUP_TOOLCHAIN cargo …` if your environment sets that variable.

## Limits for the lucash crates

| Limit | Value | Enforced by |
|---|---|---|
| Lines per function | 40 | `clippy::too_many_lines` |
| Cognitive complexity | 10 | `clippy::cognitive_complexity` |
| Block nesting | 4 | `clippy::excessive_nesting` |
| Arguments per function | 4 | `clippy::too_many_arguments` |
| Boolean parameters | 0 | `clippy::fn_params_excessive_bools`. Use an options struct or an enum. |
| Lines per file | 300 | `scripts/lucash/check-file-length.sh`. Split the module. |
| Comments | Doc comments only | `scripts/lucash/check-comments.sh`. Put the reason for a decision in the commit message. |
| Line coverage | 90% | `just coverage` |
| Panics | None outside tests | `unwrap_used`, `expect_used`, `panic`, `indexing_slicing`, `string_slice`. Return a `Result`. |
| Output | No print macros | `print_stdout`, `print_stderr`. Write to an injected `Write`. |
| Lint suppression | `#[expect(lint, reason = "...")]` only | `allow_attributes`, `allow_attributes_without_reason` |

The thresholds are in `lucash/clippy.toml`. The brush crates keep the root `clippy.toml` and the workspace lints. The lucash gates (`just check`, `just ci`, and the hooks) check only lucash code. The brush workflows check the brush crates on each pull request, and `cargo xtask ci quick` checks them locally.

## Rules

1. Never change a threshold, a lint level, `lucash/lints.toml`, `lucash/clippy.toml`, or a script in `scripts/lucash/` to make a check pass. Fix the code.
2. Never add a `known_failure` or `skip` marker to a compat case, and never remove a compat case. `scripts/lucash/compat.sh check` rejects both.
3. Write the failing test first. Add a YAML case for each change to shell behavior:
   - For bash behavior, add the case to the `cases.yaml` of its compat patch in `lucash/compat/patches/`. Bash must pass it, and pristine brush must fail it. A case for a bug that the patch itself had may pass on pristine brush, when the patch has other cases that pristine brush fails.
   - For lucash behavior, add a case in `lucash/lucash-shell/tests/cases/`.
4. Never read bash source code. Bash is a black-box test oracle only. Before the brush merge, the `reference/` folder of this repo held bash source. Do not open it in old commits.
5. Never use `--no-verify`.
6. Do not add `Assisted-by:` or any other AI attribution to a commit. This rule replaces section 7 of the root `AGENTS.md`. Use the Conventional Commits format.
7. Add a runtime dependency only after the user agrees.
8. Do not make again what Unix already has. A standard module, a builtin, or a language feature must add a capability that Unix commands and bash do not have.
   - Do not add a wrapper for a command that exists, such as a `temp-dir` function for `mktemp -d`.
   - If a command does part of the job, add only the missing part. For example, `at-exit` handlers that stack are missing, because a second `trap … EXIT` replaces the first.
   - In a proposal and in the spec, name the command that does the rest of the job.
   - The WASI builtins in `lucash-runtime/src/file_commands.rs` are the one exception: WASI cannot start a program, so the playground has no other `mkdir`, `rm`, or `sleep`.

## Known local issues

- "Regex with stacked quantifiers" fails only off macOS: the regex library of macOS rejects `?*`, as brush does, but glibc accepts it. Its marker names the other platforms.
- "compgen -f with quoted tilde" fails only on macOS, because Homebrew bash on macOS expands `~` with the HOME that it started with. Its marker is for macOS only (`known_failure_platforms: ["macos"]`).
- The `lucash.yml` workflow runs the compat suite on Linux.
