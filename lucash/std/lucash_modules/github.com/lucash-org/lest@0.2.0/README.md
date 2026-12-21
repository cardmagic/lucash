# lest

lest is a test framework for [lucash](https://github.com/lucash-org/lucash), in the style of vitest. lucash is a regular old bash shell with modern gradual typing. lest is a lucash package: you get it from GitHub with `import`, and lucash runs it.

Each file of lest is `# typed: strong`, and lest has no `# lsc-expect-error` line. Thus a strong test file can import lest, and `lsc` checks each call to lest.

> **Status: early.** lest needs lucash 0.5.1 or later. The API can change before version 1.

## A test file

```bash
# typed: strong
import { describe, it, expect, run } from "gh:lucash-org/lest@^0"
import { add } from "./math.lsh"

describe "add" do
  it "adds two numbers" do
    expect "$(add 2 3)" to-be 5
  done

  it "rejects text" do
    local input: string = "x"
    run -2 { add 2 "$input" }
    expect "$stderr" to-contain "must be a number"
  done

  it "adds negative numbers" { expect "$(add -1 -2)" to-be -3 }
done
```

```console
$ lvx gh:lucash-org/lest@^0
 ✓ math.test.lsh (3 tests) 41ms

 Test Files  1 passed (1)
      Tests  3 passed (3)
   Duration  52ms
```

- `describe` and `it` take a block: `do … done` over several lines, or `{ … }` on one line.
- Each test runs in its own subshell. A test cannot change the variables, the functions, or the folder of the next test.
- A failed `expect` stops the test. The report shows the file, the line, the expected value, the received value, and the lines around the `expect`.
- In a strong file, `lsc` checks literal arguments before the run. Thus `run -2 { add 2 x }` is a type error, and the file does not run. To test the runtime check, give the text in a variable.

## Run the tests

| Command | What it does |
|---|---|
| `lvx gh:lucash-org/lest@^0 [OPTIONS] [PATH...]` | Runs lest without an install. |
| `lv tool install gh:lucash-org/lest` | Installs the `lest` command. |
| `lest` | Runs each `*.test.lsh` file in the current folder and in its subfolders. |
| `lest test/math.test.lsh:12` | Runs the test or the `describe` on line 12. |
| `lucash test/math.test.lsh` | Runs one test file without the runner, with a short report. |

| Option | Meaning |
|---|---|
| `-t REGEX`, `--test-name-pattern REGEX` | Runs only the tests whose full name matches. The full name is `describe > it`. |
| `--reporter NAME` | `default`, `dot`, `tap` (TAP version 14), or `json` (the events, one on each line). |
| `--timeout DURATION` | The default time limit of each test, for example `300ms`, `2s`, or `2000`. The default is 5 seconds. |
| `--list` | Shows the tests and runs no test. |
| `--keep-tmp` | Keeps the temporary folders of the run. |

The exit status is 0 if each test passes, 1 if a test fails, and 2 for a usage error.

## The API

| Function | Meaning |
|---|---|
| `describe NAME BLOCK` | A group of tests. Its hooks and variables apply only in the group. |
| `describe-only NAME BLOCK` | If a file has an `-only` test or group, lest runs only those tests. |
| `describe-skip NAME BLOCK` | Skips each test in the group. |
| `it NAME [--timeout DURATION] BLOCK` | A test. |
| `it-only`, `it-skip` | A test that runs alone, or a test that lest skips. |
| `it-todo NAME` | A test that has no body yet. |
| `it-fails NAME BLOCK` | A test that must fail. If it passes, it fails. |
| `skip [REASON]` | Stops the test and marks it as skipped. |
| `before-all BLOCK`, `after-all BLOCK` | Runs once in the group: `before-all` at its line, and `after-all` after the last test. |
| `before-each BLOCK`, `after-each BLOCK` | Runs before and after each test of the group and of its subgroups. |
| `cleanup BLOCK` | In a test, runs after the `after-each` hooks. The last `cleanup` runs first. |
| `expect VALUE [not] MATCHER [EXPECTED]` | Checks a value. |
| `run [-N \| !] BLOCK` | Runs the block in a subshell, and sets `$status`, `$output`, `$stderr`, and `${lines[@]}`. `-N` fails the test for a status other than N, and `!` fails it for status 0. |

The order in a test is:

1. Each `before-each`, from the outer group to the inner group.
2. The body.
3. Each `after-each`, from the inner group to the outer group.
4. Each `cleanup`, the last one first.

Steps 3 and 4 also run after a failed `expect`.

A test fails if an `expect` fails, if its body returns a status other than 0, or if the test stops before its end, for example with `exit 0`.

### Matchers

| Matcher | Passes if |
|---|---|
| `to-be TEXT` | The value is the same text. |
| `to-equal VALUE` | The values are equal numbers, such as `1.0` and `1`, or the same text. |
| `to-contain TEXT` | The value contains the text. |
| `to-match REGEX` | The value matches the extended regular expression. |
| `to-start-with TEXT`, `to-end-with TEXT` | The value starts or ends with the text. |
| `to-be-empty` | The value is empty text. |
| `to-have-length N` | The value has N characters. |
| `to-be-greater-than N`, `to-be-less-than N` | The value is a number, and the comparison is true. |

`not` before a matcher reverses it: `expect "$log" not to-contain "error"`.

## Events

The runner starts one `lucash` process for each test file. The process writes its events to a file, one JSON object on each line. Each reporter reads these events, and `--reporter json` prints them.

| Event | Fields |
|---|---|
| `file:start` | `file`, `protocol` |
| `suite:start`, `suite:end` | `file`, `line`, `name`, `path` |
| `test:start`, `test:list` | `file`, `line`, `name`, `path` |
| `assert:fail` | `file`, `line`, `path`, `matcher`, `expected`, `actual`, `message` |
| `test:end` | `file`, `line`, `name`, `path`, `status`, `reason`, `duration`, `stdout`, `stderr` |
| `error` | `file`, `line`, `message` |
| `file:end` | `file`, `status`, `duration`, `stdout`, `stderr` |

`status` is `pass`, `fail`, `skip`, `todo`, or `xfail` (an `it-fails` test that failed). `duration` is in milliseconds. `path` is the full name of the test, such as `add > adds two numbers`.

## Limits

lest finds gaps in lucash and in its bash engine. A gap in a strong rule gets a fix in lucash, never an escape hatch in lest. These limits are open now:

- A test that calls `exit` skips its `after-each` hooks and its `cleanup` blocks. The bash engine does not run an EXIT trap when a subshell ends ([reubeno/brush#1540](https://github.com/reubeno/brush/pull/1540)).
- At the time limit, lest stops the child processes of the test, such as a `sleep` or a `curl`. A loop in shell code cannot stop that way. Thus 2 seconds later, lest stops the whole test file, and the next tests of the file do not run. A process that `before-all` starts also stops at a time limit.
- A one-line block cannot hold a call with its own one-line block, such as `it "x" { run -3 { return 3 } }`. Use `do … done` for the outer block.
- `to-match` with a regular expression that is not valid fails as a mismatch.

## Develop

```console
$ lucash test/golden/check.lsh     # the event streams of the fixtures
$ lucash bin/lest test             # the tests of lest, with lest
$ git ls-files -z '*.lsh' bin/lest | xargs -0 lsc --level strong
```

`test/golden/fixtures` holds test files that fail on purpose. Their names do not end with `.test.lsh`, so `lest` does not find them. `test/golden/check.lsh` does not import lest. It runs the fixtures with the runner and compares the output with the files in `test/golden/expected`. `lucash test/golden/check.lsh --update NAME` writes an expected file again. Read the diff before you keep it.

## License

MIT. See [LICENSE](LICENSE).
