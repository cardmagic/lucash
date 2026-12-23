# Lucash: Gradual typing for Bash

Lucash adds types to Bash the same way TypeScript adds types to JavaScript. Start with a Bash script and add types one function at a time.

`lsc` checks your scripts before you run them. At runtime, the Lucash shell checks user input and command output against declared types. For stronger guarantees, `lsc --verify` uses Z3 to prove supported function contracts or find counterexamples.

[Try it in your browser](https://play.lucash.org/) · [Get started](https://lucash.org/docs/getting-started/) · [Documentation](https://lucash.org/docs/)

> **Status: early.** Lucash passes 2,766 of 3,671 Bash compatibility tests (75.3%). The goal is 95%. See the [latest release](https://github.com/lucash-org/lucash/releases/latest) and the [language spec](docs/lucash/language.md).

## Add types one step at a time

**Step 1. Plain Bash.** Lucash runs this function unchanged.

```bash
check() {
  curl -sf "http://$1:$2/health" > /dev/null
}

check web1 8080 || echo "web1 is down" >&2
```

**Step 2. Add types to the function.** The callers do not change. Each argument is still text, as in Bash. The runtime checks that `port` is a number, and `boolean` is the exit status.

```bash
function check(host: string, port: number = 80): boolean {
  curl -sf "http://$host:$port/health" > /dev/null
}

check web1 8080 || echo "web1 is down" >&2
check web1 http
```

Run `lsc` to catch the invalid port before the script runs.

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

## How new keywords extend Bash

A few new keywords turn on Lucash syntax. All other text is Bash.

| Keyword | What it adds to Bash | Example |
|---|---|---|
| `function name(…): type` | Named parameters with types, and a return type | `function check(host: string, port: number = 80): boolean { … }` |
| `const`, `var` | Declared values with types: strings, numbers, integers, booleans, arrays, and records | `const hosts: string[] = ["web1", "web2"]` |
| `local name: type` | A type on a bash variable. Each later assignment checks it, also from `read` | `local count: number = 0` |
| `type` | Named types | `type Service = { host: string, port: number }` |
| `for (const … of …)` | A loop over a typed value | `for (const host of hosts) { … }` |
| `if (…)`, `while (…)` | Conditions with lucash expressions | `if (replicas > 2) { … } else { … }` |
| A declared name | Methods on a value that `const` or `var` declared | `web.each { \|h\| ./deploy.sh "$h" }`, or `do \|h\| … done` over several lines |
| `import`, `export` | Modules, each with its own names | `import { check } from "./hosts.lsh"` |
| A call with a block | The function gets the block and decides when it runs. The name is an import, or a typed function of the file whose last parameter is a `block` | `retry 3 do … done`, or `retry 3 { ./deploy.sh web1 }` on one line |
| `requires`, `ensures` | A contract: conditions on the arguments and on the outcome of a typed function | `requires replicas >= 1` |
| `needs` | A command that the script needs, in a range of versions. Lucash checks it before the first line runs | `needs jq ">=1.7"` |

If a Bash script uses a keyword such as `const` as a command name, Lucash can interpret it as a declaration. See [Bash compatibility](#bash-compatibility).

`lucash --posix-bash` turns the keywords and the gate off, so the shell reads each program as bash. Put the flag before the script name or `-c`. After the script name, it is an argument of the script. With the flag, `const x = 1` runs a command named `const`.

## Three levels of checking

1. **Before execution.** `lsc` catches type errors and broken contracts it can evaluate from the script. Lucash checks strict and strong files before running the first line. Strong mode also rejects `eval` and unquoted expansions that can split into words.
2. **With proofs.** `lsc --verify` asks Z3 to prove supported contracts or show a counterexample. A skipped check leaves the contract unproven.
3. **At runtime.** Lucash checks types and contracts when a function receives values from user input or command output.

Suppose `scale` accepts 1 to 20 replicas and `scale_up` adds one to the current count. If `current >= 1 && current < 20`, can the next count exceed 20?

With `current: number`, Z3 finds a counterexample. A count of 19.5 becomes 20.5. Change the parameter to `current: integer` and keep the same bounds. Z3 can then prove that the call satisfies the contract. See the [full example](#contracts).

## Checking agent-written scripts

An agent wrote this rollout script. In strong mode, Lucash catches all four mistakes before the first line runs.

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

A valid script can still run `rm -rf "$dir"`. Run agents in a sandbox to limit what their commands can do. [Guardrails for agents](https://lucash.org/docs/agents/) explains what Lucash catches and what it misses.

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

`lsc` reports a method or a property that a value does not have, such as `host.toUpperCas()` or `ports.size`, with the error text of the runtime. It also reports a field that the object type of a value does not name, such as `config.prot` for `{ host: string; port: number }`. At runtime, a key that the record does not have gives `null` and no error. `lsc` checks declaration values, conditions and contract clauses when it can determine the receiver type, for example from a literal, a typed variable, a contract parameter or the result of a known member or operator.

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

A type can be `string`, `number`, `integer`, `boolean`, `null`, `block`, a literal such as `"build" | "deploy"`, an array `T[]`, `Record<K, V>`, an object type `{ host: string; port?: number }`, a union, `any`, or `unknown`. `type Name = T` names a type. `lsc` checks the value of each `const` or `var` with a type, the literal arguments of typed calls, the number of arguments of a typed call, and the types that it infers for bash words. Use `integer` for a whole number in the signed 128-bit range (decimal digits, optional sign, no fractional spelling). Each integer is a number. The runtime checks typed inputs, and `lsc --verify` models integer parameters as integral values.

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

`lsc` checks each call to an imported function with the signature in the module. It also reports each name that an import lists and the module does not export. A declaration file, such as `hosts.d.lsh` for `hosts.lsh`, gives the types of the exports of a module, the same as a `.d.ts` file in TypeScript. Each line is a declaration without a body, for example `export function check(host: string, port: number): boolean`. The runtime does not read declaration files.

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

[`lest`](https://github.com/lucash-org/lest) (`lucash-org/lest`) is the official standard unit testing package in Lucash, written in pure strongly typed Lucash. The newest tag is `v0.2.0`. An import takes the range `^0`:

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

[`lanoda`](https://github.com/lucash-org/lanoda) (`lucash-org/lanoda`) is a Lean 4 NDJSON checker written in Lucash. `gh:lucash-org/lanoda@^0` currently resolves to `0.1.0`. It can check a real Lean 4 proof export, `audit-quotientSound.ndjson`:

```lucash
#!/usr/bin/env lucash
# check-quot.lsh
import { lanoda } from "gh:lucash-org/lanoda@^0"

# audit-quotientSound.ndjson is the Lean 4 export of:
#   theorem quotientSound.{u} {α : Sort u}
#       {r : α → α → Prop} {a b : α} (h : r a b) :
#       Quot.mk r a = Quot.mk r b := Quot.sound h
curl -fsSLO https://lucash.org/audit-quotientSound.ndjson
lanoda audit-quotientSound.ndjson
```

```console
$ lv add gh:lucash-org/lanoda@^0
added lanoda = "gh:lucash-org/lanoda@^0" (0.1.0)
$ lv sync
synced 2 packages
$ lucash check-quot.lsh
Assumption: Quot.sound (type 101)
Checked 1 theorem(s), 1 axiom assumption(s)
$ lvx lanoda audit-quotientSound.ndjson
Assumption: Quot.sound (type 101)
Checked 1 theorem(s), 1 axiom assumption(s)
```

### WebAssembly extensions

A package can ship a compiled, sandboxed WebAssembly module and its Lucash
declarations. No external runtime, install script, or compiler runs when
the package is imported. For example, a package author can publish
`mod.wasm` with `mod.d.lsh`:

```lucash
export function add(a: number, b: number): number
```

The caller uses the ordinary import and command syntax (here
`example/fast-math` is an illustrative package name):

```lucash
import { add } from "gh:example/fast-math@^1"
const answer: number = $(add 2 3)
echo "$answer"
```

The first ABI supports signed 64-bit integers exactly. Modules have no
host imports or permissions, have bounded execution, and get fresh mutable
state on each call. See [the extension package format](docs/lucash/language.md#1072-webassembly-extension-packages)
for the manifest, author requirements and limitations.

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

Use `time` to time a whole command. Use `std:prof` to see which parts of a script take the most time. Try this from the root of this repository.

```bash
#!/usr/bin/env lucash
# typed: strong
import { profile, measure } from "std:prof"

const files: string[] = ["README.md", "CONTRIBUTING.md"]
profile do
  measure batch do
    for (const file of files) {
      measure count { grep -c '^#' "$file" }
    }
  done
done
```

The counts of lines that start with `#` go to stdout. The [profile report](docs/lucash/language.md#122-stdprof) goes to stderr. It combines both calls to `count` in one row. The total for `batch` includes both calls. Its self time excludes them.

For tools that construct and structurally rewrite expression trees, the
experimental `std:terms` module provides a bounded, typed arena in the current
shell. Use familiar named operations instead of packed row flags:

```bash
# typed: strong
import * as terms from "std:terms"
terms.open 10000
const x = terms.variable(0)
const atom = terms.opaque(42)
const result: terms.RewriteResult = terms.substitute(x, atom, 100)
const row = terms.read(result.term)
const value = row.left
echo "$value" # 42
terms.close
```

The [terms module](docs/lucash/language.md#123-stdterms-experimental) describes
its fuel, capacity, recursion limits and single-shell lifetime. These are
structural rewrites, not a proof checker.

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

```lucash
# typed: strong
# scale.lsh
function scale(replicas: number): boolean
  requires replicas >= 1 && replicas <= 20
{
  ./scale-service web "$replicas"
}

function scale_up(current: number): boolean
  requires current >= 1
{
  const next: number = current + 1
  scale "$next"
}
```

```console
$ lsc --verify scale.lsh
scale.lsh:13:3: error: cannot prove `requires replicas >= 1 && replicas <= 20` at call of `scale` (line 4) (exact reals); counterexample: current=20, next=21
```

Change the clause on `scale_up` to `requires current >= 1 && current < 20` and run `lsc --verify scale.lsh` again. Z3 finds a fractional input, 39/2, that gives 41/2 replicas. Keep that clause and change `current: number` to `current: integer`. Now the verifier reports `proven` for the call to `scale`. This proves the range of the argument. It says nothing about what `./scale-service` does.

## Audit existing Bash scripts

Run `lsc --audit script.sh helpers.sh` to check plain Bash without running it or adding types. The [audit rules](docs/lucash/language.md#246-auditing-bash-with-lsc---audit) flag possible scope leaks, unquoted arguments to commands such as `rm` and `curl`, and dynamic operations such as `eval`.

For example, save `clean() { target=$1; rm -- $target; }` in `clean.sh`.

```console
$ lsc --audit clean.sh
clean.sh:1:11: error: [missing-local] `target` can overwrite a caller’s variable or a global. Declare it with `local target`
clean.sh:1:28: error: [unsafe-split] `$target` can split into multiple arguments to `rm`. Put it in double quotes
```

With `clean() { local target=$1; rm -- "$target"; }`, the name stays local and a path with spaces stays one argument.

## Strict and strong files

A `# typed:` line sets the level of a file. Put it on line 1, or on line 2 after the shebang. Bash reads the line as a comment.

| Level | What `lsc` also reports |
|---|---|
| `# typed: strict` | Each function without a typed signature. Each new name without `var`, `const`, or a type on `local` or `declare`. `$1` or `$@` in a typed function. An environment variable without a type where the file reads it first. |
| `# typed: strong` | All the strict errors. Also `eval` and `source`, an unquoted expansion that can split into words, a command name from an expansion, an indirect name such as `${!name}`, and an import of a module that is not strict or strong. |

At both levels, lucash checks the whole file before it runs. If `lsc` finds an error, lucash prints the errors, runs no line of the file, and exits with status 2.

To set a lowest level for each file of a project, put `level = "strict"` in the `[types]` table of a `lucash.toml` file in the project folder. To set it for each file of one run, use `lucash --strict`, `lucash --strong`, `lsc --strict`, `lsc --strong`, `lsc --level strong`, or `LUCASH_LEVEL=strong`. A `# typed: off` line turns `lsc` off for one file, unless a lowest level is set. The highest requested level applies. Unknown `lsc` options encountered before help, version, or the terminator exit with status 2; help and version return immediately. Use `--` before filenames that start with a dash.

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
3. **Checks before and during the run.** `lsc` finds type errors before a script runs, the same as `tsc`. `lsc --verify` can prove contracts with Z3, or show a counterexample. Most shell data comes from command output and user input, which no checker can see in advance. Thus the runtime also checks each declared type where outside data comes in.

| Project | What it is | The difference |
|---|---|---|
| [Amber](https://github.com/amber-lang/Amber) | A typed language that compiles to bash | A new language. Plain bash is not valid Amber. |
| [Lash](https://github.com/crainsaw/lash) | TypeScript-like syntax that compiles to bash | A new language. Plain bash is not valid Lash. |
| [Oils](https://oilshell.org/release/latest/doc/ysh-vs-shell.html) (OSH and YSH) | A bash-compatible shell plus a new language with typed data | The types live in a separate language mode, not in annotations on bash. |
| [RT](https://www.usenix.org/conference/osdi26/presentation/li-zekai) (OSDI '26) | A static type checker for streams in shell programs | A checker, not a shell. Its types describe the contents of streams. |
| [Type-ish](https://github.com/Mythra/typeish) | Runtime type checks for bash functions, written in bash | No static checks and no new syntax. |

## Bash compatibility

The goal is that 95% of the bash test cases pass. Not all cases pass yet. `just compat-score` measures the score from real behavior: each case that is not skipped runs in real bash and in the shell, and the harness compares stdout, stderr, and the exit status. The measurement runs `lucash`, `lucash --posix-bash`, patched brush, and pristine upstream brush against the same pinned bash, on a frozen corpus of cases and on the current suite. A skipped case does not run, and it does not count as a pass. `just compat` runs the cases against real bash with their `known_failure` markers.

[lucash.org](https://lucash.org/#compatibility) shows the score of the newest release and the areas with the most cases that do not pass yet.

Lucash ships a fix of bash behavior as a small compat patch on top of upstream brush. When upstream gets the same behavior, the weekly upstream sync retires the patch. [lucash/compat/README.md](lucash/compat/README.md) tells how the patch queue works.

## Build and test

```bash
just setup                      # git hooks and cargo tools
just check                      # the fast gate: format, lint, tests, guardrails
just compat-score               # the bash compatibility score, from real behavior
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
