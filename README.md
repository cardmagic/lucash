# lucash

**Lucash: Provably Safe Bash for Agents**

Agents already write bash. Lucash makes sure it's safe and correct before it runs.

AI agents recommend TypeScript for real projects, because its compiler is an automated guardrail against hallucinations. Lucash puts that guardrail on bash, where an agent deletes files, deploys code, and handles secrets. `lsc`, the lucash type checker, finds a hallucinated value or a broken contract before the first line runs. `lsc --verify` proves contracts with Z3, and the runtime checks the data that comes in. You or your agent add types one step at a time, the same way TypeScript adds types to JavaScript.

> **Status: early.** Lucash implements the language spec in [docs/lucash/language.md](docs/lucash/language.md). The examples on this page run in the `lucash` binary today, and `lsc` checks them.

## Why agents need lucash

TypeScript guards the code that agents write. Lucash guards the bash that they run.

AI agents recommend TypeScript for real projects, because `tsc` stops a hallucinated type or argument before the code runs. Bash has no such guardrail, but bash is where an agent deletes files, deploys code, and handles secrets. An agent runs its script in the same step that writes it, so a hallucination there does its damage before a person reads the script. Lucash checks the script itself: before the first line, at each call, and with proofs.

### Hallucinations stop before the first line

This agent forgot the quotes on `$service`, wrote a duration where the code needs a number, made up a `--replicas` flag, and asked for 50 replicas. `lsc` finds each mistake, and no line runs:

```bash
#!/usr/bin/env lucash
# typed: strong
# rollout.lsh
function scale(service: string, replicas: number): boolean
  requires replicas >= 1 && replicas <= 20
{
  ./scale-service $service "$replicas"
}

const timeout: number = "30s"
scale web --replicas=3
scale api 50
```

```console
$ lucash rollout.lsh
rollout.lsh:7:19: error: `$service` can split into words; put it in double quotes
rollout.lsh:10:1: error: `timeout` must be a number, but the value is "30s"
rollout.lsh:11:11: error: argument 2 of `scale` must be a number, but "--replicas=3" is not a number
rollout.lsh:12:1: error: call of `scale` breaks `requires replicas >= 1 && replicas <= 20` (line 5)
lucash: rollout.lsh is strong and has 4 type errors. No line ran.
```

### What the guardrails catch today

| When | What |
|---|---|
| Before the first line, with `lsc` | A literal value of the wrong type for a typed parameter or variable, such as `"30s"` for a number. A call with literal arguments that breaks a contract. In a strong file: `eval`, `source`, a word that can split, and a command name from a variable. A `# lsc-expect-error` comment allows the errors on its next line, but the runtime still checks each contract. |
| Before the first line, with `lsc --verify` | A contract that some input can break, in the part of lucash that Z3 models. The counterexample gives that input. A clause outside that part, a timeout, or a missing Z3 gives a note, and the clause stays a runtime check. |
| During the run, at that line | A value from outside of the wrong type, or a value that breaks a contract. A method that does not exist, and an import that the module does not export. |
| Not caught yet | A misspelled variable name, which bash reads as empty. An extra argument. A flag that an external command does not have. A command that does not exist fails at its line, unless a `needs` line names it. |

### More guardrails

- **Agents already write bash.** An agent does not need to learn a new shell language. Lucash reads bash, and its types and contracts use the TypeScript forms that agents also know.
- **No line runs until the checks pass.** Mark a file `# typed: strong`, and lucash runs the `lsc` checks on the whole file first. `eval`, `source`, a word that can split, a command name from a variable, or a call that breaks a contract stops the file. Only a `# lsc-expect-error` comment allows an error, so look for it in the code of an agent.
- **Contracts on dangerous values.** Put `requires` clauses on a path, a replica count, or a cleanup age. The runtime checks each call, also with a value from outside, and stops the script before the command runs.
- **Proofs, not guesses.** For each clause that Z3 can model, `lsc --verify` proves that no input breaks it, or it gives an input that does. Other clauses get a note and stay runtime checks. The checks use rules and Z3, not a language model.

A destructive call stops the whole file. Here the agent asks for a cleanup of `/`, so lucash refuses the file, and the good call on line 11 does not run either:

```bash
#!/usr/bin/env lucash
# typed: strong
# cleanup.lsh
function cleanup(dir: string, days: number): boolean
  requires dir.startsWith("/srv/app/tmp/")
  requires days >= 7
{
  find "$dir" -type f -mtime "+$days" -delete
}

cleanup /srv/app/tmp/build 30
cleanup / 0
```

```console
$ lucash cleanup.lsh
cleanup.lsh:12:1: error: call of `cleanup` breaks `requires days >= 7` (line 6)
cleanup.lsh:12:1: error: call of `cleanup` breaks `requires dir.startsWith("/srv/app/tmp/")` (line 5)
lucash: cleanup.lsh is strong and has 2 type errors. No line ran.
```

An injected value cannot become code. A value such as `--force main` cannot reach `eval`, cannot become a command name, and cannot split into extra arguments:

```bash
#!/usr/bin/env lucash
# typed: strong
# push.lsh
const branch: string = "$BRANCH"
const tool: string = "$TOOL"
eval "git push origin $branch"
"$tool" push origin "$branch"
git push origin $branch
```

```console
$ lucash push.lsh
push.lsh:6:1: error: `eval` is not allowed in a strong file
push.lsh:7:1: error: the command name `"$tool"` comes from an expansion; use a fixed name
push.lsh:8:17: error: `$branch` can split into words; put it in double quotes
lucash: push.lsh is strong and has 3 type errors. No line ran.
```

Each error gives the file, the line, and the column. The agent reads the errors, fixes the script, and runs it again. When a value comes in during the run, such as a path in `$TARGET`, the runtime checks the contract at the call and stops the script before `find` runs.

### What "provably safe" means

- **Proven:** `lsc --verify` proves the contracts in the part of lucash that Z3 models: booleans, numbers, some string methods, local values, and `if` branches. For a clause that it cannot prove, it gives a counterexample or a note. See [Contracts](#contracts).
- **Checked:** each strong file before its first line runs. Each declared type and each contract at each call during the run. Each locked package against its hash in `lucash.lock`. Each new public `gh:` version against the checksum log, unless `LUCASH_SUMDB` is `off`.
- **Not proven:** what a command does. `rm -rf "$dir"` is valid lucash: a contract can limit `dir`, but not `rm`. Run an agent in a sandbox too, such as a container, or a WASI runtime, where lucash cannot start other programs.

## How new keywords extend bash

A few new keywords turn on lucash syntax. All other text is bash.

| Keyword | What it adds to bash | Example |
|---|---|---|
| `function name(…): type` | Named parameters with types, and a return type | `function check(host: string, port: number = 80): boolean { … }` |
| `const`, `var` | Declared values with types: strings, numbers, booleans, arrays, and records | `const hosts: string[] = ["web1", "web2"]` |
| `local name: type` | A type on a bash variable. Each later assignment checks it, also from `read` | `local count: number = 0` |
| `type` | Named types | `type Service = { host: string, port: number }` |
| `for (const … of …)` | A loop over a typed value | `for (const host of hosts) { … }` |
| `if (…)`, `while (…)` | Conditions with lucash expressions | `if (replicas > 2) { … } else { … }` |
| A declared name | Methods on a value that `const` or `var` declared | `web.each { \|h\| ./deploy.sh "$h" }`, or `do \|h\| … done` over several lines |
| `import`, `export` | Modules, each with its own names | `import { check } from "./hosts.lsh"` |
| A call with a block | The function gets the block and decides when it runs. The name is an import, or a typed function of the file whose last parameter is a `block` | `retry 3 do … done`, or `retry 3 { ./deploy.sh web1 }` on one line |
| `requires`, `ensures` | A contract: conditions on the arguments and on the outcome of a typed function | `requires replicas >= 1` |
| `needs` | A command that the script needs, in a range of versions. Lucash checks it before the first line runs | `needs jq ">=1.7"` |

Bash rejects each of these forms as a syntax error, or reads it as a call to an unknown command. Thus lucash can use these forms, and plain bash scripts still run.

`lucash --posix-bash` turns the keywords and the gate off, so the shell reads each program as bash. Put the flag before the script name or `-c`. After the script name, it is an argument of the script. With the flag, `const x = 1` runs a command named `const`.

## Add types one step at a time

**Step 1. Plain bash.** lucash runs it unchanged.

```bash
check() {
  curl -sf "http://$1:$2/health" > /dev/null
}

check web1 8080 || echo "web1 is down" >&2
```

**Step 2. Add types to the function.** The callers do not change. Each argument is still text, as in bash. The runtime checks that `port` is a number, and `boolean` is the exit status.

```bash
function check(host: string, port: number = 80): boolean {
  curl -sf "http://$host:$port/health" > /dev/null
}

check web1 8080 || echo "web1 is down" >&2
check web1 http
```

`lsc` finds the error before the script runs:

```console
$ lsc check-hosts
check-hosts:6:12: error: argument 2 of `check` must be a number, but "http" is not a number
```

**Step 3. Add typed data and loops.** `const`, `var`, and `for (… of …)` declare and walk typed values. Bash lines such as `if … then … fi` still work inside them.

```bash
#!/usr/bin/env lucash
const hosts: string[] = ["web1", "web2", "db1"]
var ports: Record<string, number> = { web1: 8080, web2: 8081, db1: 5432 }

function check(host: string, port: number = 80): boolean {
  curl -sf "http://$host:$port/health" > /dev/null
}

for (const host of hosts) {
  if ! check "$host" "${ports[$host]}"; then
    echo "$host is down" >&2
  fi
}

const web = hosts.filter(h => h.startsWith("web"))
web.each { |h| ./deploy.sh "$h" }
```

The last line is a method call only because `const` declared `web`. Without that declaration, `web.each` is an ordinary command name, as in bash.

A block over several lines can also use `do` and `done`, the words of a bash loop. Lucash changes only the first line, and bash finds the end of the block:

```bash
#!/usr/bin/env lucash
const hosts: string[] = ["web1", "web2"]
hosts.each do |h|
  awk -v host="$h" '{
    print host ": " $2
  }' "$h.log"
done
```

## Conditions

`if (expression)` and `while (expression)` take a lucash expression. The value must be a `boolean`. Lucash does not change other values into a `boolean`. A line without `) {` after the condition stays bash, so `if (cd /tmp && ls); then` keeps its bash meaning.

```lucash
#!/usr/bin/env lucash
var replicas: number = 2
if (replicas > 2) {
  echo "many"
} else if (replicas == 2) {
  echo "two"
} else {
  echo "few"
}

var left: number = 3
while (left > 0) {
  echo "web$left"
  left=$((left - 1))
}

if (replicas > 2) { echo "big" } else { echo "small" }
```

A whole `if` or `while` can be on one line. In that form, each body is bash text.

## Expressions and JSON

The value of a `const` or `var` is a lucash expression. The same expressions appear in `if` and `while` conditions, in method arguments, in arrow functions, and in `requires` and `ensures` clauses. Section 4 of the [spec](docs/lucash/language.md) lists each form.

```lucash
#!/usr/bin/env lucash
const ports: number[] = [80, 443]
const sum = ports.reduce((total, port) => total + port)
const fallback = null ?? 8080
const size = 3 > 2 ? "large" : "small"
place=world
const greeting = "${place}: ${2 * 21} ${1 > 2}"
echo "$sum $fallback $size"
echo "$greeting"
```

`+` joins two strings or adds two numbers. Lucash does not change a value of one kind into another kind, so `"3" + 1` is an error. `${expression}` in a lucash string gives the text of the value. An array or a record gives its JSON text.

`${name@J}` gives the JSON text of a variable, as compact JSON on one line. Bash rejects the `J` operator, so the form is free. A `const` or `var` keeps numbers, booleans, `null`, and nested values. A bash variable gives a JSON string, an array of strings, or an object of strings. An unset name gives `null`.

```lucash
#!/usr/bin/env lucash
const hosts: string[] = ["web1", "web2"]
const ports: Record<string, number> = { web1: 8080 }
echo "${hosts@J}"
echo "${ports@J}"
echo "${missing@J}"
```

`export` of a lucash array, record, or `null` gives a child process that JSON text. A nested array or record goes into its bash element as JSON text.

A typed `const` or `var` converts text with an expansion, because outside data comes in there. JSON text becomes an array or a record:

```lucash
text='["web1", "web2"]'
const hosts: string[] = "$text"
echo "${#hosts[@]} ${hosts[1]}"
```

## Types and narrowing

A type can be `string`, `number`, `boolean`, `null`, `block`, a literal such as `"build" | "deploy"`, an array `T[]`, `Record<K, V>`, an object type `{ host: string; port?: number }`, a union, `any`, or `unknown`. `type Name = T` names a type. `lsc` checks the value of each `const` or `var` with a type, the literal arguments of typed calls, and the types that it infers for bash words.

`lsc` narrows a name in an `if` branch. `typeof x == "kind"` keeps the members of that kind. `x != null` removes `null`. `} else {` uses the opposite condition. Narrowing exists only in `lsc`. The runtime still checks each value against the declared type. A branch on one line does not narrow.

```lucash
var port: number | null = null
if (port != null) {
  const next: number = port
} else {
  const missing: null = port
}
```

Without the `if`, `lsc` reports the assignment:

```console
$ lsc narrow-bad.lsh
narrow-bad.lsh:2:1: error: `next` must be a number, but the value is number | null
```

## Blocks on calls

A function can take a block as its last argument. The function decides when the block runs, and how often. A block on a call starts after a name that `import` bound, or after a typed function of the file whose last parameter is a `block`.

`retry.lsh`:

```lucash
export function retry(times: number, body: block): boolean {
  for ((attempt = 1; attempt <= times; attempt++)); do
    "$body" && return 0
  done
  return 1
}
```

```lucash
#!/usr/bin/env lucash
import { retry } from "./retry.lsh"

retry 3 do
  curl -sf "http://web1/health"
done

retry 2 { ./deploy.sh web1 }
```

The `block` type checks that the argument names a function. A call without a block stops with `` `retry` needs a block: add `do … done` ``. A `block` parameter can come after a rest parameter.

## Split a script into modules

`export` marks the public names of a file. `import` loads the file once and binds only the names that it lists. Each other name in the module stays private, so two modules can each have a function named `log`.

`hosts.lsh`:

```bash
export function check(host: string, port: number = 80): boolean {
  curl -sf "http://$host:$port/health" > /dev/null
}
```

`check-hosts`:

```bash
#!/usr/bin/env lucash
import { check } from "./hosts.lsh"

check web1 8080 || echo "web1 is down" >&2
check web2 8081 || echo "web2 is down" >&2
```

A path that starts with `./` or `../` is relative to the file that imports it. `import * as hosts from "./hosts.lsh"` binds each export with a prefix, for example `hosts.check web1`.

`lsc` checks each call to an imported function with the signature in the module. A declaration file, such as `hosts.d.lsh` for `hosts.lsh`, gives the types of the exports of a module, the same as a `.d.ts` file in TypeScript. Each line is a declaration without a body, for example `export function check(host: string, port: number): boolean`. The runtime does not read declaration files.

A `.d.lsh` file can also give the types of external commands. `lsc` then checks a call of that command the same way as a call of a typed function. The runtime does not check the arguments or the output of an external command.

`tools.d.lsh`:

```lucash
command nproc(): number
command sleep(seconds: number): boolean
command jq(...arguments: string[]): string
```

```lucash
import "./tools.d.lsh"

local cores: number = $(nproc)
sleep soon
```

```console
$ lsc deploy.lsh
deploy.lsh:4:7: error: argument 1 of `sleep` must be a number, but "soon" is not a number
```

A project can also list declaration files in `declarations` of the `[types]` table of `lucash.toml`.

## Use packages

A package is a git repository with version tags, such as `v0.1.2`. An import names a package with `gh:` for GitHub or `git:` for any git host, and a semver range.

[`lest`](https://github.com/lucash-org/lest) (`lucash-org/lest`) is the official standard unit testing package in Lucash, written in pure strongly typed Lucash. The newest tag is `v0.1.2`. An import takes the range `^0`:

```bash
#!/usr/bin/env lucash
# typed: strong
import { describe, it, expect } from "gh:lucash-org/lest@^0"

describe "math" do
  it "adds two numbers" do
    expect "$((2 + 3))" to-be 5
  done
done
```

The first run fetches the highest tag that matches into the cache, `~/.cache/lucash`, through the module proxy, and it checks the hash of the files against the checksum log. Later runs use the cache, so they need no network. In a project with a `lucash.toml`, `lucash.lock` records the version and the hash of each package. If a tag changes after the lock, the run stops. `lucash` runs one test file. `lvx gh:lucash-org/lest@^0` runs each `*.test.lsh` file.

A package can retract a version in a later version, with `retract` in the `[package]` table of `lucash.toml`. A new resolution skips a retracted version. A version in `lucash.lock` stays.

```toml
[package]
retract = ["1.4.0", "~1.3"]
```

`needs` states a command that the file needs. Lucash checks each `needs` line before the first line of the file runs, and it stops with an install hint if the command is missing or its version does not match. Lucash does not install commands.

```lucash
needs jq ">=1.7"
needs git
```

```console
$ lucash deploy.lsh
deploy.lsh:1: error: needs jq ">=1.7": jq --version gives 1.6.0; install a matching version with a package manager, such as brew, apt, or mise
```

`lv` and `lvx` are other names of the `lucash` binary. Homebrew installs them. After a cargo install, make them as [Get started](#get-started) shows. `lv help` prints each command. For example:

```sh
lv add gh:lucash-org/lest@^0     # add the package to lucash.toml and lock it
lv sync                         # put each locked package in the cache
lv search lest                  # find packages on the module proxy
lucash --offline math.test.lsh  # run without the network
lvx gh:lucash-org/lest@^0        # run a command of a package without an install
lv lucash install VERSION       # install that release as lucash-VERSION
```

`lv search` needs the network and the module proxy. `lv lucash install` does not change the `lucash` on `PATH`. Run the installed release by its link, for example `lucash-VERSION deploy.lsh`.

Section 10 of the [spec](docs/lucash/language.md) gives the details.

## The standard library

The standard library ships inside lucash. Its version is the version of lucash, and it needs no network. A script imports a module with `std:`. The first module, `std:cli`, turns a command line into a call of a typed function, so the signature is the command-line interface:

```bash
#!/usr/bin/env lucash
# typed: strong
import { run-cli } from "std:cli"

function main(host: string, replicas: number = 3, dry_run?: boolean): boolean {
  ./deploy.sh "$host" "$replicas"
}

run-cli main "$@"
```

```console
$ deploy web1 --replicas 5 --dry-run
$ deploy web1 --replicas three
deploy: --replicas must be a number, but "three" is not a number
usage: deploy HOST [--replicas NUMBER] [--dry-run]
$ deploy --help
usage: deploy HOST [--replicas NUMBER] [--dry-run]

options:
  --replicas NUMBER  default: 3
  --dry-run
  -h, --help
```

To give `--replicas` the short form `-r`, import `cli-short` too, and call `cli-short -r --replicas` before `run-cli`. Section 12 of the [spec](docs/lucash/language.md) gives the details.

## Contracts

A typed function can have a contract, as a function in [Rattle](https://github.com/anthropics/rattle) can. Put each clause on its own line between the signature and the `{` of the body:

- `requires condition`: each call must meet the condition. The condition can use the parameters.
- `ensures condition`: the function must meet the condition when it returns. `status` is the exit status. For the return type `boolean`, `result` is `true` if the status is 0. For another return type, `result` is the output of the function, the value that `$(name args)` gives.

```bash
#!/usr/bin/env lucash
function scale(service: string, replicas: number): boolean
  requires service != ""
  requires replicas >= 1 && replicas <= 20
  ensures result || status == 3
{
  ./scale-service "$service" "$replicas"
}

scale web 3
scale web 0
```

The runtime checks each clause at each call. A broken `requires` clause is the fault of the caller, so the error is at the call. A broken `ensures` clause is the fault of the function, so the error is at the clause. Each stops the script with status 2.

```console
$ lucash scale-web
scaled web to 3
scale-web:11: error: call of `scale` breaks `requires replicas >= 1 && replicas <= 20` (line 4)
```

`lsc` finds the same error before the script runs, because the arguments of the call are literal text. It also reports a clause that uses a name that is not a parameter.

```console
$ lsc scale-web
scale-web:11:1: error: call of `scale` breaks `requires replicas >= 1 && replicas <= 20` (line 4)
```

For a strong file, `lsc --verify script.lsh` can prove postconditions and call-site preconditions across symbolic inputs. Install Z3 and put `z3` on `PATH` to enable proofs. A counterexample shows the failing clause and input values. A skip note means a check remains open, including when Z3 is missing. The runtime still checks every call. See [contract verification and a Riemann sum example](docs/lucash/language.md#265-checking-contracts-with-lsc---verify) for the supported expressions and exact arithmetic model.

## Strict and strong files

A `# typed:` line sets the level of a file. Put it on line 1, or on line 2 after the shebang. Bash reads the line as a comment.

| Level | What `lsc` also reports |
|---|---|
| `# typed: strict` | Each function without a typed signature. Each new name without `var`, `const`, or a type on `local` or `declare`. `$1` or `$@` in a typed function. An environment variable without a type where the file reads it first. |
| `# typed: strong` | All the strict errors. Also `eval` and `source`, an unquoted expansion that can split into words, a command name from an expansion, an indirect name such as `${!name}`, and an import of a module that is not strict or strong. |

At both levels, lucash checks the whole file before it runs. If `lsc` finds an error, lucash prints the errors, runs no line of the file, and exits with status 2.

To set a lowest level for each file of a project, put `level = "strict"` in the `[types]` table of a `lucash.toml` file in the project folder. To set it for each file of one run, use `lucash --strict`, `lucash --strong`, `lsc --level strong`, or `LUCASH_LEVEL=strong`. A `# typed: off` line turns `lsc` off for one file, unless a lowest level is set.

A strict file:

```bash
#!/usr/bin/env lucash
# typed: strict
check() {
  curl -sf "http://$1:$2/health" > /dev/null
}

port=8080
check web1 "$port"
```

```console
$ lucash check-hosts
check-hosts:3:1: error: function `check` has no typed signature
check-hosts:7:1: error: `port` has no declared type; declare it with var or const
lucash: check-hosts is strict and has 2 type errors. No line ran.
```

A strong file that imports `hosts.lsh` from the section above:

```bash
#!/usr/bin/env lucash
# typed: strong
import { check } from "./hosts.lsh"

const hosts: string[] = ["web1", "web2"]
for (const host of hosts) {
  check $host || echo "$host is down" >&2
}
```

```console
$ lucash check-hosts
check-hosts:3:1: error: module "./hosts.lsh" is not strict or strong; add `# typed: strict` to it
check-hosts:7:9: error: `$host` can split into words; put it in double quotes
lucash: check-hosts is strong and has 2 type errors. No line ran.
```

To fix the file, add `# typed: strict` on line 1 of `hosts.lsh` or write `hosts.d.lsh`, and write `"$host"`. A `number` cannot split, so an expansion of a `number` needs no quotes.

To allow one error, put `# lsc-expect-error: <reason>` on the line before it. If that line has no error, the comment itself is an error, so an old comment cannot stay after a fix.

## How lucash is different

Other projects add types to shell scripts. As far as we know, lucash is the first project that combines these three properties:

1. **A real shell, not a compiler.** You run lucash as your shell and as your script interpreter. Typed projects such as Amber and Lash compile a new language to bash, and you then debug bash code that you did not write.
2. **Plain bash is valid lucash.** Lucash syntax starts only after a lucash keyword, so lucash reads most bash scripts as bash, the same way each JavaScript file is valid TypeScript. A bash command with the name of a keyword, such as a function named `const`, reads as lucash. `lucash --posix-bash` turns the keywords off. You add types to one function at a time. You do not rewrite the script in a new language. Bash compatibility is not complete yet: see [Bash compatibility](#bash-compatibility).
3. **Checks before and during the run.** `lsc` finds type errors before a script runs, the same as `tsc`. Most shell data comes from command output and user input, which no checker can see in advance. Thus the runtime also checks each declared type where outside data comes in.

| Project | What it is | The difference |
|---|---|---|
| [Amber](https://github.com/amber-lang/Amber) | A typed language that compiles to bash | A new language. Plain bash is not valid Amber. |
| [Lash](https://github.com/crainsaw/lash) | TypeScript-like syntax that compiles to bash | A new language. Plain bash is not valid Lash. |
| [Oils](https://oilshell.org/release/latest/doc/ysh-vs-shell.html) (OSH and YSH) | A bash-compatible shell plus a new language with typed data | The types live in a separate language mode, not in annotations on bash. |
| [RT](https://www.usenix.org/conference/osdi26/presentation/li-zekai) (OSDI '26) | A static type checker for streams in shell programs | A checker, not a shell. Its types describe the contents of streams. |
| [Type-ish](https://github.com/Mythra/typeish) | Runtime type checks for bash functions, written in bash | No static checks and no new syntax. |

## Bash compatibility

The goal is that 95% of the bash test cases pass. Not all cases pass yet. Each case without a `skip` marker runs in real bash and in lucash, and the harness compares stdout, stderr, and the exit status. A case with a `known_failure` or `skip` marker does not count as a pass.

[lucash.org](https://lucash.org/#compatibility) shows the score of the newest release and the areas with the most cases that do not pass yet. `just compat-score` prints the score of your checkout from the case files, and `just compat` runs the cases against real bash.

## Build and test

```bash
just setup                      # git hooks and cargo tools
just check                      # the fast gate: format, lint, tests, guardrails
just compat                     # the bash compatibility score
cargo run -p lucash-shell       # the shell; it reads ~/.bashrc, then ~/.lucashrc
cargo run -p lsc -- check-hosts # the type checker
```

To install `lucash`, `lsc`, `lv`, and `lvx` in `~/.cargo/bin`:

```bash
cargo install --locked --path lucash/lucash-shell
cargo install --locked --path lucash/lsc
ln -sf lucash ~/.cargo/bin/lv
ln -sf lucash ~/.cargo/bin/lvx
```

lucash reads `~/.bashrc` and then `~/.lucashrc`. It keeps its history in `~/.lucash_history` and reads `~/.config/lucash/config.toml`.

Agents and contributors: read [lucash/AGENTS.md](lucash/AGENTS.md) first. Issues and pull requests belong on [lucash-org/lucash](https://github.com/lucash-org/lucash).

## Get started

Install lucash with Homebrew, on macOS or Linux:

```sh
brew install cardmagic/tap/lucash
```

Homebrew installs four commands:

- `lucash`, the shell.
- `lsc`, the type checker.
- `lv`, the package manager.
- `lvx`, which runs a command of a package without an install.

`lv` and `lvx` are other names of the `lucash` binary.

Or, without Homebrew, run the install script on macOS or on Linux with glibc, on x86-64 or ARM64. It downloads the newest release for your system, checks the SHA-256 hash of the archive, and installs the four commands in `~/.local/bin`. On other systems, such as Alpine Linux, build from source:

```sh
curl --proto '=https' --tlsv1.2 -fsSL https://lucash.org/install.sh | sh
```

Or build them from source with cargo. lucash needs a recent stable Rust, so update Rust first:

```sh
rustup update stable
cargo install --locked --git https://github.com/lucash-org/lucash lucash-shell lsc
```

Or, from a clone of this repository:

```sh
cargo install --locked --path lucash/lucash-shell
cargo install --locked --path lucash/lsc
```

cargo puts `lucash` and `lsc` in `~/.cargo/bin`. It does not make `lv` and `lvx`, so make them with symlinks:

```sh
ln -sf lucash ~/.cargo/bin/lv
ln -sf lucash ~/.cargo/bin/lvx
```

Then run `lucash`. It reads `~/.bashrc` and then `~/.lucashrc`, so it picks up your bash setup as it is. Put the settings that are only for lucash in `~/.lucashrc`.

### Vim

`lucash/editors/vim` is a vim package. It colors bash and the lucash forms, and it sets the `lucash` filetype for these files:

- `*.lsh` files and `~/.lucashrc`.
- A file with a `lucash` shebang.
- A file with `# typed: <level>` on line 1, or on line 2 after a shebang.

To install it from a clone of this repository:

```sh
mkdir -p ~/.vim/pack/lucash/start
ln -s "$PWD/lucash/editors/vim" ~/.vim/pack/lucash/start/lucash
```

## Use the shell

lucash reads `~/.bashrc`, then `~/.lucashrc`. Aliases, functions, `PS1`, `PROMPT_COMMAND`, job control, and programmable completion work as they do in bash.

Some bash features are still missing, including `select`, `wait -n`, `disown`, and some traps.

## Build with the engine

A program, such as an agent runtime, can embed the bash engine of lucash, run shell text, and inspect the result. The embeddable API is `brush_core::Shell`. The `lucash` binary is the `lucash-shell` crate: it turns on lucash keywords, types, and packages, then starts that engine.

```rust
let mut shell = brush_core::Shell::builder().build().await?;

let result = shell
    .run_string(
        r#"greet() { echo "Hello, $1!"; }; greet world"#,
        &brush_core::SourceInfo::default(),
        &shell.default_exec_params(),
    )
    .await?;

assert!(result.is_success());
```

| Crate | What it provides |
|---|---|
| `lucash-shell` | The `lucash` binary. `lv` and `lvx` are other names of that binary. |
| `lsc` | The lucash type checker. |
| `lucash-syntax` | Translates lucash forms into bash before the parser reads the text. |
| `lucash-runtime` | Runtime type checks and the lucash builtins. |
| `lucash-lv` | Package imports, the cache, `lucash.lock`, and the `lv` commands. |
| `brush-core` | The shell runtime: expansion, execution, jobs, and the `Shell` API. |
| `brush-parser` | Tokenizer and parser for bash and lucash syntax. |
| `brush-builtins` | The standard builtins. |
| `brush-interactive` | Line editing, highlighting, suggestions, and completion. |
| `brush-shell` | The shell entry point that `lucash-shell` starts. |

## The bash engine

The bash engine of lucash comes from [brush](https://github.com/reubeno/brush), an independent bash-compatible shell written in Rust and released under the MIT license. Lucash is built on brush. Lucash is a separate project: it is not affiliated with the brush project or with GNU Bash, and this page does not speak for either.

Lucash merges upstream brush often.

## Community and contributing

Lucash is [lucash-org/lucash](https://github.com/lucash-org/lucash). File a bug or a feature request on [GitHub issues](https://github.com/lucash-org/lucash/issues). Open a pull request against `main`. Read [lucash/AGENTS.md](lucash/AGENTS.md) before you change the code, and follow the [code of conduct](CODE_OF_CONDUCT.md).

## License

Released as open source under the [MIT license](LICENSE).
