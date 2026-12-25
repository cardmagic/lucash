# Lucash language spec (draft)

**Status:** Lucash implements each section of this spec. One goal is not met yet: goal 5 of section 1, 95% of the bash compatibility cases. `just compat` prints the current score. Section 11 records the decisions on the questions of the draft.

Lucash is Provably Safe Bash for Agents: a bash shell with gradual typing and contracts. This spec defines:

- how types attach to plain bash,
- the new keywords,
- the expression language,
- how lucash values cross into bash,
- the type rules,
- the compatibility cost.

## 1. Goals

1. Plain bash is valid lucash. A bash script runs with the same result, except for the forms in section 8.
2. Types are optional. A user adds them one function or one variable at a time.
3. `lsc`, the lucash type checker, finds type errors before a script runs, the same way `tsc` does for TypeScript. The runtime checks a declared type where outside data comes in.
4. One language in each file and at the prompt. `lucash --posix-bash` turns the lucash keywords and the gate off, so the shell reads each program as bash.
5. At least 95% of the bash compatibility cases pass.

## 2. Gradual typing on plain bash

### 2.1 Typed function signatures

```bash
function check(host: string, port: number = 80, verbose?: boolean): boolean {
  curl -sf "http://$host:$port/health" > /dev/null
}

check web1 8080
```

```bash
function cleanup(): boolean {
  rm -rf ./tmp
}

function run-tests(...arguments: string[]) {
  ./test.sh "${arguments[@]}"
}
```

- Each parameter becomes a local variable of the function. `$1`, `$2`, and `"$@"` still work.
- A parameter of a type other than `string` keeps its type when its argument has that type. An expression, such as a condition (section 3.3), then reads it as a value of the type, and the runtime checks each later assignment to it (section 2.2).
- A call stays a bash call. Each argument is text. The runtime converts each argument to the parameter type (section 5.3). It stops the script with an error if the conversion fails.
  - A parameter type can be each type of section 6, for example `"build" | "deploy"`, `(string | number)[]`, or `{ host: string; port: number }`.
  - A type that takes each text, such as `string`, `any`, `unknown`, or a union with `string`, gets no check.
  - The parameter holds the converted value. Thus `hosts: string[]` with the argument `'["web1", "db1"]'` binds an indexed array with two elements.
  - In a function with an `ensures` clause, the body function converts the parameters again, so the body sees the same values.
- `?` marks an optional parameter: `verbose?: boolean`. Without its argument, or with empty text as its argument, the parameter is empty text and gets no check. Each other argument gets the check. An optional parameter cannot also have a default value.
- `= value` gives a default value. The parameter gets the default value when the call omits the argument or gives empty text, the same as `${N:-value}` in bash. The default value is bash text, and it gets the check.
- Thus a caller can give empty text for an argument and keep the default value or the optional state, for example to give a later argument.
- The return type `boolean` is the exit status: 0 is `true`, and each other status is `false`.
- Another return type is the type of the standard output of the function, the value that `$(name args)` gives. The exit status keeps its bash meaning. `lsc` checks a typed declaration whose value is `$(name …)`, for example `local port: number = $(port_of https)`.
- A function without parameters needs a return type, for example `function cleanup(): boolean {`. Without the type, `function cleanup() {` is a bash function.
- A rest parameter `...name: string[]` binds each remaining argument to one element of an array. It is the last parameter, or the parameter before a last `block` parameter. Its type is `string[]`, because each argument is text.
- A function name can have a hyphen after its first character, as in bash: `function deploy-web(host: string) {`. A parameter name is a bash variable name.
- A function without types is a bash function, and its parameters have the type `any`.
- A parameter of the type `block` gets the name of a function, usually the function of a block on the call (section 3.2.1). The runtime checks that a function of that name exists for the callee. An empty argument stops the script with the error "`it` needs a block: add `do … done`". A name that an import of the calling file binds becomes the name of the function that it calls, so the callee can run a function that its caller imported.
- A `block` parameter can come after a rest parameter: `function it(name: string, ...options: string[], body: block)`. The block parameter gets the last argument, and the rest parameter gets each argument before it.
- `lsc` reports a call that gives too few or too many arguments, at each level except `off`. It counts the arguments of a typed function of the file, of an imported function, and of a declared command (section 9.6.1):
  - The minimum is the number of parameters up to the last parameter that has no default value, no `?`, and no `...`. A rest parameter does not count. Thus the minimum of `function it(name: string, ...options: string[], body: block)` is 2. Each argument binds by its position, so a parameter with a default value or `?` before that last parameter still needs a word. Empty text keeps its default value.
  - The maximum is the number of parameters. A function with a rest parameter has no maximum.
  - The block of a call with a block (section 3.2.1) is the last argument of the call, so it counts as one argument.
  - `lsc` counts only when it knows the number of words: each argument is a literal word, text in quotes, a tilde expansion, a process substitution, or an expansion in double quotes that gives one word, such as `"$name"`, `"${name}"`, or `"$(command)"`. A call with an argument that can give zero words or more than one word gets no count: `"$@"`, `"${list[@]}"`, an indirect expansion such as `"${!name}"`, a parameter expansion, a command substitution, or an arithmetic expansion outside quotes, a glob, or a brace expansion such as `{web,db}` or `web{1..3}`. Braces without a comma or a range, such as `{web}`, are text.
  - The error is at the name of the call: ``main.lsh:5:1: error: `scale` takes 2 arguments, but the call gives 3``. When the minimum and the maximum are different, the error says "at least" or "at most", for example `` `check` takes at most 3 arguments, but the call gives 4 ``.
  - A call with the wrong number of arguments gets only this error. Its arguments are not at the positions that the caller wanted, so `lsc` does not check their types.
  - The runtime does not count the arguments, the same as bash. A required parameter without an argument gets empty text, and the check of its type runs. An extra argument stays in `$@` and `$#`. Thus a function with new types keeps its callers, and a function in a `basic` file can still read `$3` or `"$@"`.

### 2.2 Typed variables

```bash
local count: number = 0
declare name: string
readonly limit: number = 10
```

- The forms are `local`, `declare`, `typeset`, and `readonly`, with one name, a type, and an optional `= value`.
- A form can start a line, or it can come where a command starts on the line: after `{`, `;`, `then`, `do`, or another separator, as in `count() { local n: number = 1; n=2; }`. A form in quotes or as an argument of a command stays bash.
- A form ends at the next `;`, `&&`, `||`, or `&`, or at the end of the line. A type can hold `|`, `<`, and `>`, so these characters do not end it.
- The value is bash text, as in `local count=0`. Bash expands it with the rules of an assignment, so `$(command)` and `"$name"` work, and the text does not split.
- A type after the name attaches to the variable for its life. A `var` with a type gets the same type. A `const` or `var` without a type keeps the type of its first value for reads only (section 5.1).
- The runtime checks the first value, and each later assignment to the variable. This includes an element assignment such as `ids[2]=3`, `read`, `mapfile`, `printf -v`, and `name=$(command)`. It converts the text with the rules of section 5.3.
- The first value takes its converted form. For example, `local hosts: string[] = "$(jq -c .hosts deploy.json)"` makes `hosts` an indexed array.
- A declaration with a value can run again, for example in a loop. Each time, the variable gets the converted value, the same as the first time. The value can read the old value of the variable, and `$?` in the value is the status of the command before the declaration.
- A value of the wrong type never lands:
  - In a script, the runtime prints `file:line: error: …` and stops the script with status 2.
  - At an interactive prompt, the command fails with status 2, and the variable keeps its old value. If the first value is wrong, the variable is not set.
- `lsc` checks a literal value, in the declaration and in each later assignment to the name. It checks a value with one expansion by its inferred type (section 2.3). Each other value gets only the runtime check.
- An untyped variable has the type `any`, the same as implicit `any` in TypeScript.

### 2.3 Types that the checker infers from plain bash

| Bash form | Inferred type |
|---|---|
| `declare -i x` | `number` |
| `declare -a xs`, `xs=(a b)` | `string[]` |
| `declare -A m` | `Record<string, string>` |
| `readonly x=1` | `"1"` (a constant) |
| `$(( … ))` | `number` |
| `$(command)`, `` `command` `` | `string` |
| `$?`, `$#`, `$$`, `$!` | `number` |
| `"$@"` | `string[]` |
| `[[ … ]]`, `test`, a command in a condition | `boolean` (the exit status) |
| A string or number literal | Its literal type, for example `"http"` or `8080` |
| `$(name …)` of a typed function | The return type of the function, except `boolean` |
| `${#name}` | `number` |
| `$name`, `"$name"`, `${name}` | The type of `name`. For an array, the type of an element. |
| `${name[key]}` | The type of an element of the array, or of a value of the record |
| A typed parameter, a typed variable, a `const` or `var` with a type | Its declared type, with each alias resolved |

- A name has a type only if each of its declarations in the file gives the same type. Thus a `local count` without a type in a function makes `count` unknown in the whole file.
- A word with text around an expansion, such as `"$host:$port"`, is a `string`.
- `lsc` reports a word whose inferred type cannot convert to the type of the parameter or of the typed variable:
  - A string converts at runtime, so a string is never an error.
  - A literal must convert with the rules of section 5.3.
  - A number converts to `number`, `string`, a number literal type, or text that is a number. Thus a number for a `boolean` parameter is an error.
  - Each member of a union must convert. Thus `"web1" | "db1"` for the literal type `"db1"` is an error.
  - An error names the word and its inferred type: ``argument 1 of `deploy` must be a boolean, but `$#` is a number``.

### 2.4 Strictness levels

A level tells `lsc` which rules to check. At `strict` and `strong`, lucash also checks a file before the file runs. If the check finds an error, lucash prints the errors, runs no line of the file, and exits with status 2.

| Level | `lsc` reports | Does lucash run a file with errors? |
|---|---|---|
| `off` | Nothing. The runtime checks still run. | Yes |
| `basic` (default) | Type errors in typed code. An untyped value has the type `any`. | Yes. A runtime check still stops bad data at a typed boundary. |
| `strict` | Also each declaration without a type (section 2.4.2). | No |
| `strong` | Also each value of an unknown type (section 2.4.3). | No |

Each level keeps all the rules of the levels below it.

#### 2.4.1 How to set the level

- **In the file:** the directive `# typed: <level>` on line 1, or on line 2 after the shebang. The form is the same as the file directive of Sorbet for Ruby. The directive is a bash comment, so bash, shellcheck, and editors ignore it. A file without a directive is `basic`.
- **In the project:** `level = "strict"` in the `[types]` table of `lucash.toml`. The project of a file is the nearest `lucash.toml` in the folder of the file or in a parent folder. A `lucash.toml` that is not valid TOML, or that has an unknown level, is an error for each file of the project.
- **On the command line:** `lucash --strict`, `lucash --strong`, `lsc --strict`, `lsc --strong`, `lsc --level <level>`, or the environment variable `LUCASH_LEVEL`. In `lucash`, `--strict` and `--strong` come before the script name or `-c`. After it, they are arguments of the script. In `lsc`, options may come before or after filenames; `--` makes every remaining word a filename. Unknown options encountered before help, version, or the terminator are invalid usage and exit with status 2; help and version return immediately.

The project, the command line, and the environment each set a floor. A file can set a higher level, but not a lower one. The highest of these levels applies. An unknown level name is an error with status 2.

The floors of `lucash` apply only to script files: the script, a file that `source` reads, and a module that `import` loads. They do not apply to the text of `eval` or of a command substitution. An interactive shell ignores the command line and the environment, so that `LUCASH_LEVEL=strong` cannot stop `~/.bashrc`. It uses the project level, the same as a directive, because the level belongs to the files of the project. The directive of a file applies in each shell.

`lucash --posix-bash` turns off the keywords and the gate for each program of the shell: the script, the prompt, `source`, `eval`, and command substitutions. Lucash then translates no text, so `const x = 1` runs a command named `const`. The flag comes before the script name or `-c`, the same as `--strict`. After the script name, it is an argument of the script.

#### 2.4.2 Strict rules

- A function needs a typed signature. The functions that lucash makes for a block on a call (section 3.2.1) need none.
- A new name needs `var`, `const`, or a type on `local`, `declare`, or `typeset`. An assignment to a name that `var` declared is allowed.
- A flag can give the type instead: `-i` (`number`), `-a` and `-A` (arrays, section 2.3), and `-r` (a constant). `readonly`, an indirect name (`-n`), and an environment variable (`export`, `-x`) need no type.
- A typed function uses its parameter names, not `$1` to `$9`, `${N}`, `$@`, or `$*`. `$0` and `$#` are allowed. The code that lucash generates for a signature or a contract is allowed.
- An environment variable gets a type where the file reads it first, for example `const token: string = "$API_TOKEN"` or `local region: string = $REGION`. Later reads need no type. Shell variables have types already: the variables that bash sets, such as `LINENO`, `BASH_SOURCE`, `FUNCNAME`, `RANDOM`, and `EPOCHREALTIME`, and the settings that bash reads, such as `HOME`, `PATH`, and `IFS`.
  - An environment variable is a name in uppercase letters, digits, and `_` that the file does not declare or set. A lowercase name that the file does not declare comes from a caller or from sourced code, and it has the type `any`.
  - `read`, `mapfile`, `readarray`, `printf -v`, and `getopts` set the names that they take, and a `for` loop sets its name.

Code that the file calls without types, such as a function from a sourced file, is allowed. Its values have the type `any`.

#### 2.4.3 Strong rules

- No `eval`, and no `source` or `.`, also after `builtin` or `command`. Use `import` (section 9). `command -v eval` only prints what `eval` is, so it is allowed.
- No unquoted expansion that can split into words. The rule applies to each argument of a command, to the word list of `for … in`, and to the target of a redirect such as `> $log`. A here-string does not split. A `number` cannot split, so these expansions need no quotes:
  - `$name` and `${name}`, if the file declares `name` only as a `number`, with `var`, `const`, or a typed parameter.
  - `$#`, `$?`, `$$`, `$!`, `${#name}`, and `$(( … ))`.
- An expansion in an assignment does not split, so `x=$y` and `local x=$y` need no quotes. In `echo x=$y`, the word `x=$y` is an argument, so it needs quotes.
- No unquoted expansion in a pattern: the right side of `==`, `=`, or `!=` in `[[ … ]]`, and a `case` pattern. Bash does not split these words, but it matches the expansion as a pattern. The right side of `=~` is a regular expression, so it is allowed.
- No command name from an expansion, such as `"$cmd" args` or `"$dir/tool"`. A command name with `~` is allowed. The expansion of a `block` parameter alone, such as `"$body"`, `$body`, or `${body}`, is allowed, because the runtime checked that it names a function.
- No indirect names: `${!name}`, `declare -n`, `local -n`, and `typeset -n`. `${!array[@]}`, the list of the keys of an array, is allowed.
- The rules apply at each depth: in functions, loops, tests, `case` commands, process substitutions such as `<( … )`, and command substitutions such as `$( … )`. An error in a command substitution is at the start of the word that holds it.
- An import comes from a `strict` or `strong` module, or from a module with a declaration file that has no errors (section 9.6). `lsc` and the gate find the module from the path of the file that imports it, before the first line runs.

External commands such as `curl`, `grep`, and `jq` are allowed at all levels. They take text, and they give text and an exit status.

#### 2.4.4 The escape hatch

A comment `# lsc-expect-error: <reason>` on its own line allows each type error on the next line, the same as `// @ts-expect-error` in TypeScript. The comment works at each level, and the reason is optional. If the next line has no type error, the comment itself is an error. Thus an old escape hatch cannot stay after a fix.

```bash
# typed: strong
# lsc-expect-error: the user names the tool
"$tool" run
```

#### 2.4.5 Cost

- lucash checks the file and each module that it imports before the first line runs. A cache, keyed by the sha256 of each file, keeps the result, so a second run of the same files costs only the hashes.
- The cache keeps only a check that passed. A file with errors gets a check on each run.
- The key of an entry is the lucash version, the level, the path of the file, and the sha256 of its text. The entry holds the sha256 of each other file that the check read: each module that the file imports, the declaration file of each module, and `lucash.lock` for a package import. A missing file counts as `missing`.
- An entry counts only if each of these files has the same sha256 now. Thus a change to the file, to a module, or to a declaration file checks the file again.
- The entries are in the folder `gate` of the cache folder (section 10.3.1). Without a cache folder, or with a cache folder that lucash cannot write, the gate checks each run.
- Without a lockfile, a new version of a package in the cache does not check the files that import it again.
- The strict rules are mostly syntax. The strong rules need the flow of types through the program.

#### 2.4.6 Auditing Bash with `lsc --audit`

Run `lsc --audit FILE...` on existing Bash scripts. It parses each file independently as Bash, without translating lucash syntax, running commands, or following `source` and `.`. It ignores `# typed:`, `# lsc-expect-error`, project levels, and `LUCASH_LEVEL`. Use a separate invocation for `--level`, `--strict`, `--strong`, or `--verify`.

| Rule | What to review |
|---|---|
| `missing-local` | The first assignment or loop write to a name in a function that could change a caller’s variable or a global. If the value belongs to the function, declare it with `local` before assigning it. |
| `unsafe-split` | An unquoted expansion that can split an argument to `rm`, `mv`, `cp`, `cd`, `chmod`, `curl`, or `ssh`. Quote a single path or use `"${args[@]}"` for a list of arguments. The split check ignores lists in `for` loops. |
| `dynamic-exec` | An `eval` call, an indirect expansion such as `${!name}`, or an unquoted command substitution in a command name. Check who controls the value. Array keys such as `${!items[@]}` are allowed. To keep routine dispatch quiet, audit allows variable command names like `"$cmd" arg` and quoted command substitutions. Use `--level strong` to check those forms. |

The scope check recognizes script-level assignments and declarations, plus earlier local declarations in the same function. A bare `IFS=:` inside a function can change the caller’s settings. Use `local IFS=:` to limit the change. Inside functions, `export`, `readonly`, and `declare -g` do not make later assignments local.

The scope check skips temporary command environments and writes in subshells, pipelines, and background jobs. For example, `NAME=value true` sets `NAME` only for that command. It neither establishes a script global nor changes the caller’s variable. The check covers standalone assignments such as `x=value` and `items[0]=value`, the iterator in `for item in $list`, and writes in arithmetic commands and `for` headers. It can identify `total` in `((total += $n))` without evaluating `$n`. If it cannot parse part of the arithmetic, it keeps the writes it can identify and prints a note that leaves the exit status unchanged.

The check does not track writes made by `read`, `mapfile`, `readarray`, `getopts`, or `printf -v`. It can also miss writes embedded in words and cannot account for every branch or name set by another file. Review each finding before changing the script.

Most findings point to the start of a word. Loop headers and arithmetic commands point to the start of `for` or `((`. Findings inside a command substitution point to the enclosing word. File and parse errors identify the file without a separate word location.

The exit status is 0 for a clean scan, 1 for findings or file errors (including parse errors), and 2 for invalid usage.

### 2.5 Command output and exit status

- Command output is `string`. A typed variable or parameter converts it at runtime (section 5.3).
- A command in a condition has the type `boolean`.
- A declaration file can give the types of the arguments and the output of an external command, the same idea as `.d.ts` files (section 9.6.1).

### 2.6 Contracts

A typed function can have a contract, as a function in Rattle can. A `requires` clause gives a condition that each call must meet. An `ensures` clause gives a condition that the function must meet when it returns. A contract is optional.

```bash
function deploy(host: string, replicas: number): boolean
  requires host != ""
  requires replicas >= 1 && replicas <= 20
  ensures result || status == 3
{
  ./restart-app "$host" "$replicas"
}

deploy web1 3
deploy web1 0
```

```console
$ lucash deploy.lsh
deploy.lsh:10: error: call of `deploy` breaks `requires replicas >= 1 && replicas <= 20` (line 3)
```

#### 2.6.1 Form

- Each clause is on its own line, after the signature and before the body. The `{` of the body is on its own line after the last clause. In a declaration file a clause comes after its function declaration (section 9.6).
- Blank lines and comment lines can be between the signature and the `{`. A comment cannot follow a clause on the same line.
- A clause is `requires expression` or `ensures expression`. The expression is a lucash expression (section 4). Its value must be a `boolean`. Lucash does not change other values into a `boolean`.
- A function can have zero or more clauses of each kind.
- A signature with its `{` on the next line and no clauses is also a typed function.

#### 2.6.2 Names in a clause

- A clause can use the parameters of the function.
- An `ensures` clause can also use these names:
  - `status`: the exit status of the function, a `number`.
  - `result`: for the return type `boolean`, `true` if the status is 0, and `false` if not. For another return type, the output of the body without its last newlines, as `$( … )` gives it, converted to the return type (section 5.3). A function without a return type has no `result`.
- An `ensures` clause sees each parameter with its value at the call, also if the body changes the parameter.
- A clause cannot use other names, for example a name that `var` or `const` declared.

#### 2.6.3 Checks

- The runtime checks the `requires` clauses before the body runs, in their order. If a clause is false, the call breaks the contract:
  - The error is at the line of the call, because the caller is at fault. The line of the clause is in parentheses. If the function is in a different file, the parentheses give the file and the line.
  - The script stops with status 2. At an interactive prompt, the call returns status 2.
- The runtime checks the `ensures` clauses after the body returns. If a clause is false, the function breaks the contract:
  - The error is at the line of the clause, because the function is at fault. The error gives the status of the body.
  - The script stops with status 2. At an interactive prompt, the call returns status 2.
- If each `ensures` clause is true, the call returns the status of the body.
- `lsc` reports these errors before a run, at each level except `off`:
  - A clause that is not a valid expression.
  - A call or a command substitution in a clause.
  - A name that the clause cannot use.
  - `result` in a function without a return type.
  - `status` or `result` in a `requires` clause.
  - A parameter named `status` or `result` in a function with an `ensures` clause.
  - A function implementation with no opening `{` after its signature and clauses. A `.d.lsh` declaration has no body and needs no brace.
  - A call whose arguments are all literal text, where a `requires` clause is false for these arguments. The error is at the call. `lsc` uses the operator rules of the runtime, and it also knows strings with parameters in them, such as `"$dir/bin"`, `length`, and the string methods `startsWith`, `endsWith`, `includes`, `trim`, `toUpperCase`, and `toLowerCase`. It skips a clause with another method, an index, `?.`, a call, or a command substitution.

#### 2.6.4 Limits

- If the body calls `exit` or `set -e` stops it, lucash checks `ensures` with the pending exit status, even for `exit 0`. The shell exits with that status if the clauses hold. A failed clause reports an error and exits with status 2. Nested calls check the innermost contract first, so the outer contract sees status 2 after an inner violation.
- At the prompt a failed clause normally returns 2 and keeps the shell running. A pending exit or `set -e` can end the session. An exit inside a command substitution stays in the subshell. For a captured result the clause sees the output written before the exit. If lucash cannot read that output as UTF-8, it reports a capture error and returns status 2.
- A `break` or `continue` inside a loop in the body works normally. A loop jump that would cross the function boundary is an invocation error. Lucash reports it at the first postcondition and stops the script with status 2.
- A successful `exec` with a command replaces the shell process before postconditions can run. With redirections alone, `exec` returns and the postconditions still run.
- If an `ensures` clause uses `result` and the return type is not `boolean`, lucash keeps the output of the body until the body returns, and then writes it. The output does not stream. The body still runs in the current shell, so its changes to variables stay.
- In a function with an `ensures` clause, the body runs in a second function named `__lucash_body_NAME`. In the body, `FUNCNAME[0]` is that name, and `BASH_SOURCE`, `BASH_LINENO`, and `caller` have one more frame.
- A declaration file (section 9.6) can declare the contracts of its functions: each clause line follows the function declaration. The runtime still checks the contract of an imported function.

#### 2.6.5 Checking contracts with `lsc --verify`

Run `lsc --verify script.lsh` with `z3` on `PATH`. Use `# typed: strong` or `lsc --verify --level strong script.lsh`. Verification is an optional step in gradual typing. The normal type checker and the shell run without Z3.

| Check | What it establishes |
|---|---|
| Ordinary `lsc` | Checks clause names and syntax and evaluates supported `requires` clauses for literal arguments, including imports. |
| `lsc --verify` on a strong file | For each supported path, assumes the function’s `requires` clauses and tests whether its `ensures` can be false. It also checks the callee’s `requires` at supported calls, including renamed and namespace imports. |
| Runtime | Checks every call, including proven clauses. It handles actual shell effects, runtime conversions and arithmetic, subject to the process replacement limit in section 2.6.4. |

A `proven` note means Z3 ruled out a violation under the assumptions. Contradictory assumptions make a proof vacuous. A counterexample gives values that violate the clause and exits with status 1. For a call, the diagnostic identifies both the call and the clause. A skip note leaves the exit status unchanged. Missing Z3, including on WASI, produces one availability note. A timeout or an inconclusive solver response leaves the clause unchecked.

The verifier follows local `const` and `var` declarations, simple assignments to local variables, `if`, `else if`, `else` and literal `return` statuses from 0 to 255. For a boolean function, `return 0` makes `result` true. A clause that needs a non-boolean `result` stays a runtime check because the verifier does not model captured output. Parameters can be numbers, integers, booleans, strings or literal unions of one kind. Expressions include `null`, equality, numeric comparisons, `&&`, `||`, `!`, `?:`, `+`, `-`, `*`, unary minus, and `%` with a nonzero exactly representable literal divisor; division of known integer literals is supported only when the quotient is exactly representable. Strings support `.length` in characters, `.startsWith()`, `.endsWith()`, `.includes()` and `.trim()` with Unicode whitespace. The verifier skips checks involving string literals with characters above U+2FFFF, outside the solver’s character range.

Numbers in a proof are exact mathematical reals; integer parameters additionally have an integrality constraint and the signed 128-bit bounds. A remainder uses truncation toward zero, with the sign of the dividend, rather than Euclidean modulo. A zero, nonliteral or subnormal divisor (which the runtime rejects as zero) is outside the proof model. Remainders with integer divisor `-1` and negations of integer terms are also skipped when the dividend or operand could be the minimum signed integer. Integer arguments at a modeled call must be established as integer expressions and satisfy the integer bounds. The verifier skips a check whenever a numeric literal cannot be represented exactly in binary64, even in a comparison between two integers. For example, it skips `0.1` and `9007199254740993` but accepts `0.25`.

At runtime, addition, subtraction, multiplication and numeric comparisons use signed 128-bit integers when both operands parse as integers in that range. Otherwise the runtime falls back to 64-bit floating point. Proofs give no guarantee about rounding or overflow in intermediate results.

The verifier skips function bodies with optional, defaulted or rest parameters. At a call it can still check `requires` for an optional parameter when the argument is supplied. It skips the call check when an argument is omitted or the signature uses defaults or rest parameters.

Other division, arrays, records, loops, pipelines, command substitutions and external effects are outside the proof model. The checker follows a pure path up to the first call, including a direct call in a local initializer or at the top level. A call can change shell state. Other branches continue independently. If a later call is reachable on a skipped path, a proof on another path alone cannot establish its precondition. The verifier reports a skip and still reports any counterexample it finds. Later calls on the affected path and the caller’s postconditions remain runtime checks. The checker bounds path expansion at 128 paths.

##### A two-interval Riemann sum

For nondecreasing sample heights and two intervals of width `h`, assume the area lies between the left and right sums. The shared middle term cancels, so the gap is `h * (y2 - y0)`. This proves a finite error bound given the bracket. It assumes the area bounds and does not establish integrability or convergence.

```bash
# typed: strong
function riemann_bracket_holds(h: number, y0: number, y1: number, y2: number, area: number): boolean
  requires h > 0 && y0 <= y1 && y1 <= y2
  requires h * (y0 + y1) <= area && area <= h * (y1 + y2)
  ensures result
{
  const left: number = h * y0 + h * y1
  const right: number = h * y1 + h * y2
  const gap: number = h * (y2 - y0)
  if (left <= area && area <= right && right - left == gap && area - left <= gap) {
    return 0
  }
  return 1
}
```

Save the example as `bracket.lsh` and run `lsc --verify bracket.lsh`. Change just the last comparison to `area - left <= h * (y1 - y0)` to get a counterexample at line 5. For example, with width 1, heights 0, 0 and 1, and area 1, the shorter bound is zero and the error is one.

#### 2.6.6 Checking decimal validators in plain Bash

Run `lsc --verify tool.sh` at the default level with Z3 on `PATH`. For a supported numeric validator, the checker asks whether prepending one zero to a rejected decimal string can make the function succeed. The checker reads the function without executing the script. No type annotations are needed.

```bash
valid_count() {
  case "$1" in
    0) return 1 ;;
    *[!0-9]*) return 2 ;;
    *) [ "$1" -eq "$1" ] ;;
  esac
}
```

Here the literal arm rejects `0`. The numeric self-comparison accepts `00`. The diagnostic shows both spellings and the command that accepts the second one. If the intent is to accept positive counts, replace the comparison with `[ "$1" -gt 0 ]` and remove the literal arm.

The check covers decimal strings of one to eight ASCII digits and their padded forms, so both fit in a signed 32-bit integer. It assumes ordinary Bash builtin behavior. The checker skips these validators if a local or imported function replaces `[`, `test` or `return`. The function must use a quoted positional parameter (`"$1"` through `"$9"`) in a final `case`, optionally preceded by an empty-input rejection. The earlier arms must return nonzero, reject non-digits and use supported literal or sign patterns. The final `*` arm must run one numeric `[` or `test` comparison of that parameter with itself or a decimal literal. A trailing `2>/dev/null` is allowed.

This is an inferred consistency check. A counterexample demonstrates a difference in behavior. Decide whether that difference is intentional for the input format. A proof covers only the stated property and input range. Unsupported functions receive no proof. The usual strong-level rules still apply to explicit contracts.

## 3. Keywords and entry points

Lucash syntax starts only at these points. All other text is bash.

| Entry point | Form |
|---|---|
| Variable | `var name: type = expression` |
| Constant | `const name: type = expression` |
| Type alias | `type Name = type` (only with `=` as the third word; `type ls` stays the bash builtin) |
| Typed function | `function name(parameters): type { … }` |
| Contract clause | `requires expression` or `ensures expression`, on a line between a typed signature and its `{`, or after a function declaration in a `.d.lsh` file (section 2.6, section 9.6) |
| Typed local | `local name: type = expression`, and the same for `declare` and `readonly` |
| Loop over a value | `for (const name of expression) { … }` |
| Block on a call | `name arguments do … done` or `name arguments { … }`, where `import` bound `name`, or `name` is a typed function of the file whose last parameter is a `block` (section 3.2.1) |
| Condition | `if (expression) { … } else if (expression) { … } else { … }`, `while (expression) { … }` (section 3.3) |
| Declared-name statement | A statement that starts with `name.` or `name[`, where `var` or `const` declared `name` |

### 3.1 The declared-name rule

- A statement that starts with `name.` or `name[` is a lucash expression only if `var` or `const` declared `name` in the same file or an enclosing function.
- The rule is lexical. The parser decides it before the script runs.
- Without a declaration, `web.each` is a bash command name.
- Lucash implements the declared-name statement for an `.each` block. The receiver of `.each` can be the name, a chain such as `hosts.filter(h => h.startsWith("web"))`, or an index such as `groups[0]`.
- The runtime gets the value of a chain or an index before the loop, and puts it in the variable `__lucash_values`. The loop walks the words of `"${__lucash_values[@]}"` (section 5.1): one word for each element of an array or each value of a record, and one word for a string, a number, or a boolean.
- If the value of the chain is not valid, the runtime prints `file:line: error: …`, and a script stops with status 2.
- Other declared-name statements, such as `hosts.map(h => h)` without a block, stay bash.

### 3.2 Blocks and arrow functions

- `x => expression` is an arrow function. Its body is an expression. An arrow function has zero, one, or more parameters: `x => …`, `(a, b) => …`, and `() => …`.
- `{ |x| … }` is a block. Its body is bash statements, so a block can run commands.
- A block over several lines ends at the `}` that matches its `{` by the bash rules for words. A `}` in quotes, in a comment, in a heredoc, or as an argument does not end it.
- `do |x| … done` is the same block with bash words. Only its first line changes, and the bash parser finds its `done`.

```bash
const web = hosts.filter(h => h.startsWith("web"))
web.each { |h| ./deploy.sh "$h" }
web.each do |h|
  ./deploy.sh "$h"
  ./check.sh "$h"
done
hosts.filter(h => h.startsWith("db")).each { |h| ./backup.sh "$h" }
```

#### 3.2.1 Blocks on calls

A function can take a block as its last argument. The function decides when the block runs, and how often.

```bash
import { retry } from "./retry.lsh"

retry 3 do
  curl -sf "http://web1/health"
done

retry 2 { ./deploy.sh web1 }
```

```bash
# retry.lsh
export function retry(times: number, body: block): boolean {
  for ((attempt = 1; attempt <= times; attempt++)); do
    "$body" && return 0
  done
  return 1
}
```

- A block on a call starts only after a name that `import` bound in the file (a named import, its `as` name, or `ns.name` after `import * as ns`), or after a typed function of the file whose last parameter is a `block`. A file without such a name does not change.
- The head is a simple command on one line: the name and its arguments, with no assignment before the name and no operator before the block.
- A `do` block ends at the `done` that matches it by the bash rules for words. A `done` in quotes, in a comment, or in a heredoc does not end it. A `{` block ends at its `}`. Each form can also be on one line: `retry 2 { ./deploy.sh web1 }` or `retry 2 do ./deploy.sh web1; done`.
- A block on one line can hold a call with its own block, at the start of a command: `retry 2 { retry 3 { curl -sf "http://web1/health" } }`. Lucash makes the functions of the inner call on the same line, so line numbers stay correct, and it puts them in one `{ …; }` group with the call. Thus `&&`, `||`, `!`, or a pipe around the inner call applies to the whole call. An inner `{` block ends at the first `}` word that no bash group, no function body, and no other inner block opened.
- Lucash makes two functions on the line of the head. The first holds the body of the block. The second holds the call, with the name of the first function as the last argument. The `}` or `done` of the block runs the second function. Thus the call is on the line of the head, and line numbers stay correct:
  - The callee gets the file and the line of the head from `${BASH_SOURCE[1]}` and `${BASH_LINENO[0]}`.
  - `$LINENO` in the body is the line in the file.
- A redirect or a pipe after the `done` or the `}` applies to the whole call.
- `lsc` counts the block as the last argument of the call (section 2.1). A call of a function whose last parameter is a `block` and that has no block, such as `retry 3`, gets the error `` the call of `retry` has no block; add `do … done` ``. A process substitution in the place of the block, such as `retry 3 <(echo x)`, gives a path and not a function, so it gets the same error. A call with a block and too few other arguments, such as `retry do … done`, gets the error `` `retry` takes 2 arguments, but the call gives 1 ``. An error in the head of a call with a block is at its column in the file, also for a call in a block on one line.
- A block on a call can be in the body of an `if (…)`, `while (…)`, `for (… of …)`, or `.each` block. A line in a quoted string over several lines or in a heredoc stays text, so a `do` or a `{` there opens no block.
- The function of a block is global, also in a module, so that the callee can call it from its own module. Names in the body resolve in the file of the block, so a block in a module can call the private functions of that module.
- A `block` argument can also be the name of a function. The name must call a function in the file of the caller. The runtime then gives the callee a name that calls that function from the module of the callee, also when the module has a function with the same name.
- `return` ends the block with its status. In an `.each do` block, which is a real loop, `return` leaves the function around the loop.

Limits:

- A block keeps no values from the time it was made. It reads each variable when it runs, by the bash rules of dynamic scope. Thus a block that reads `$name` sees a parameter `name` of the callee. A library uses parameter names that its users are not likely to use, such as names with a prefix.
- A loop variable changes after the call returns, so a callee runs a block during the call and does not keep it for later.
- `FUNCNAME`, `$?`, and the call stack have the extra frames of the two functions.

### 3.3 Conditions

```bash
var replicas: number = 3
if (replicas > 2) {
  echo "many"
} else if (replicas == 2) {
  echo "two"
} else {
  echo "few"
}

var left: number = 3
while (left > 0) {
  ./deploy.sh "web$left"
  left=$((left - 1))
}

if (replicas > 2) { echo "big" } else { echo "small" }
```

- The forms are `if (expression) {`, `} else if (expression) {`, `} else {`, and `while (expression) {`. Each form is on its own line, and a `}` on a later line closes it. The `}` matches its `{` by the bash rules for words, the same as a block (section 3.2).
- The text after the `{` of a form can start the body on the same line.
- A whole `if` or `while` can be on one line. A branch then ends at the first word `}` before the word `else`, or at the word `}` at the end of the line.
- The one-line form and the form on several lines do not mix. A line such as `} else { echo "few" }` after a block on several lines is not valid.
- In the one-line form, each body is bash text. A lucash `if` or `while` in it is not valid.
- The expression is a lucash expression (section 4). Its value must be a `boolean`. Lucash does not change other values into a `boolean`.
- A condition reads names the same way as the value of a `const` or `var`. A name with a declared type gives a value of that type. Another bash variable gives text.
- `break` and `continue` work in a `while` loop, as in bash.
- If the expression is not valid, or its value is not a `boolean`, the runtime prints `file:line: error: …`. A script stops with status 2.
- At an interactive prompt, the condition fails with status 2 after the error. Bash then treats the condition as false.
- `lsc` reports a condition that is not a valid expression, at the line and the column of the expression, at each level except `off`.
- A line without `) {` after the condition stays bash, so `if (cd /tmp && ls); then` keeps its bash meaning. `} else {` after a bash group such as `then {` also stays bash.

## 4. Expressions

Expressions occur:

- after `=` in `var` and `const`,
- inside the parentheses of `if`, `while`, and `for (… of …)`,
- in arguments of method calls,
- in arrow function bodies,
- in declared-name statements,
- in `requires` and `ensures` clauses.

| Kind | Forms |
|---|---|
| Literals | `42`, `3.5`, `"text $name ${expression}"`, `'raw text'`, `true`, `false`, `null` |
| Arrays and records | `[1, 2, 3]`, `{ host: "web1", port: 8080 }` |
| Access | `record.key`, `array[0]`, `record["key"]`, `value?.key` |
| Calls | `function(argument)`, `value.method(argument)`, `value.method { |x| … }` |
| Functions | `x => x * 2`, `(a, b) => a + b` |
| Operators | `+ - * / %`, `== != < <= > >=`, `&& || !`, `??`, `condition ? a : b`, `typeof` |
| Commands | `$(command)` gives `string` |

- A name reads the shell variable with that name. A variable with a declared type gives a value of that type, so `var count: number = 3` gives the number 3. The type comes from `var`, `const`, a typed `local`, or a typed parameter (section 2.1). A `const` or `var` without a type keeps the type of its first value for its reads. Another variable gives text.
- Double quotes interpolate `$name` and `${expression}`, as in bash. Single quotes are raw text: `'$HOME \n'` has no variables and no escapes, as in bash.
  - Quoted positional parameters such as `"$1"`, `"$2"` and `"${10}"` read the current script, sourced-script, or function arguments and convert at a typed boundary. A sourced script with no explicit arguments inherits the current arguments. Unbraced `$10` means `$1` followed by literal `0`. `$0` gives the script or shell name; an unset positional parameter gives empty text. A numeric expression in braces can be written with spaces (e.g. `"${ 2 }"`); exact digits without spaces identify a positional parameter.
  - `$name` and `${name}` keep the bash rules. A name that is not set gives empty text, and `\$` is a literal `$`. An array gives its first element, and a record gives empty text (section 5.1).
  - `${expression}` with another expression gives the text of its value: the text of a string, the decimal text of a number, `true` or `false`, and empty text for `null`. An array or a record gives its JSON text: `"${[1, 2]}"` is `[1,2]`.
  - The expression ends at its matching `}`, so strings and records in it work: `"${ {a: "}"}.a }"`.
  - `$(command)` in a string runs the command in a subshell and puts its output there, without the last newlines, as in bash. The command ends at its matching `)` by the bash rules, so quotes and a nested `$( … )` in it work: `"$(printf "%s" "$name")"`. A command substitution runs only in the value of a `const` or `var`. In other expressions, such as a contract clause, it is an error.
- `name(arguments)` calls a shell function, a builtin, or a command:
  - Each argument gives its words, as `"${x[@]}"` gives them (section 5.1): one word for a string, a number, or a boolean, one word for each element of an array or each value of a record, and no word for `null`. A nested value gives its JSON text.
  - The call runs in the current shell, as a command on its own line does, so its changes to variables stay. Its standard error goes to the standard error of the shell.
  - The return type `boolean` gives `true` for the exit status 0 and `false` for each other status. The output of the call goes to the standard output of the shell.
  - Another return type gives the standard output without its last newlines, converted to the type (section 5.3). Output that the type does not accept is an error.
  - A function without a return type, a builtin, and a command give their output without its last newlines, as a `string`. Their exit status does not change the value.
  - `name.function(arguments)` calls a function of an `import * as name` namespace (section 9.2).
  - A function name with `-` cannot be a call in an expression, because `-` is an operator there. Use `"$(deploy-web "$host")"`.
  - Like a command substitution, a call runs only in the value of a `const` or `var`. In other expressions, such as a contract clause, it is an error.
- Order of side effects: lucash evaluates an expression from left to right. Each call and each `$( … )` runs once, when the evaluation reaches it. `&&`, `||`, `??`, `? :`, and `?.` skip the parts that they do not evaluate, and the calls in those parts do not run. A call in an arrow function runs once for each element that the method gives to the function, in the order of the elements.
  - `lsc` reports a value of a `const` or `var` that is not an expression, so a value that the runtime cannot read stops the check, not the run.
- `+`, `-`, `*`, `/`, and `%` need two numbers. `+` also joins two strings. Lucash does not change a value of one kind into another kind, so `"3" + 1` is an error.
- `-` before a value gives the number with the other sign.
- `typeof value` gives the kind of the value as a string: `"string"`, `"number"`, `"boolean"`, `"null"`, or `"object"` for an array or a record. It binds before a comparison, as in TypeScript, so `typeof port == "number"` compares the kind (section 6).
- Numbers (section 11, item 6):
  - A whole number stays exact, up to 128 bits. A result that is too large is an error.
  - A number with a fraction is a 64-bit float. It prints as its shortest decimal text, as in TypeScript: `0.1 + 0.2` is `0.30000000000000004`.
  - `/` of two whole numbers gives a whole number only when the division is exact: `8 / 2` is `4`, and `7 / 2` is `3.5`.
  - `%` gives the remainder with the sign of the left side: `-7 % 3` is `-1`.
  - Division by zero is an error.
  - Bash arithmetic, `$(( … ))`, stays integer only. A lucash number with a fraction in it is a bash error. Use a lucash expression for fractions.
- `==` and `!=` never convert types. There is no `===`.
- In the value of a `const` or `var`, `lsc` reports an operator whose operands have kinds that it does not take, when lsc knows the kinds before a run: `1 + "a"`, `-"a"`, `count && true` for a `number` count, or `1 ? a : b`. The message is the same as at runtime. `lsc` also knows the types of arithmetic, `typeof`, a field of an object, `length`, and a conditional whose branches have one type.
- `<`, `<=`, `>`, and `>=` compare two numbers or two strings. Other pairs are an error.
- `&&`, `||`, and `!` need `boolean` values. Lucash does not change other values into a `boolean`. `&&` and `||` stop after the left side if it decides the value.
- A comparison cannot be the operand of a second comparison: `a < b < c` is an error. Use parentheses to group.
- `record.key` and `record["key"]` give the value of a key. A key that the record does not have gives `null`.
- `array[index]` gives an element. The index is a whole number, and the first element has the index 0. An index outside the array gives `null`. `text[index]` gives one character of a string in the same way.
- `length` is a property, as in TypeScript: `hosts.length` gives the number of elements, and `name.length` gives the number of characters, not bytes. `hosts.length()` is an error.
- `value?.key`, `value?.[index]`, and `value?.method()` give `null` if `value` is `null`. The rest of the chain then also gives `null`: `server?.host.length` is `null` if `server` is `null`. An access on `null` without `?.` is an error.
- An arrow function is an argument of a method. It cannot be the value of a `const` or `var`, because a bash variable cannot hold a function. The method gives each parameter a value by its position, so a function can leave out the last values: `filter` gives the element and its index, and both `h => …` and `(h, i) => …` are valid. A function with more parameters than the method gives is an error.
- `a ?? b` gives `a` unless `a` is `null`. Then it gives `b`. If `a` is not `null`, lucash does not evaluate `b`.
- `condition ? a : b` gives `a` if the condition is `true`, and `b` if it is `false`. The condition must be a `boolean`. Lucash evaluates only the value that the condition chooses.
- The operators use the precedence of TypeScript. This table starts with the operators that bind first:

  | Precedence | Operators | Grouping |
  |---|---|---|
  | 1 | `.key`, `?.key`, `[index]`, calls | From the left |
  | 2 | `!`, `-`, and `typeof` before a value | From the right |
  | 3 | `*`, `/`, `%` | From the left |
  | 4 | `+`, `-` | From the left |
  | 5 | `==`, `!=`, `<`, `<=`, `>`, `>=` | None: one comparison only |
  | 6 | `&&` | From the left |
  | 7 | `\|\|`, `??` | From the left |
  | 8 | `condition ? a : b` | From the right |
  | 9 | `x => …` | From the right |

- As in TypeScript, `??` cannot mix with `&&` or `||` without parentheses: `a ?? b || c` is an error, and `(a ?? b) || c` is valid.
- Built-in methods have the names and the meaning of the TypeScript methods (section 11, item 4). No method changes its value. Each method gives a new value, so `sort` gives a new array, as `toSorted` does in TypeScript. A method on `null` is an error: use `?.`.
- Arrays have the property `length` and these methods:

  | Method | Value |
  |---|---|
  | `map(f)` | An array of the values of `f(element, index)` |
  | `filter(f)` | The elements where `f(element, index)` is `true` |
  | `reduce(f, first)` | `f(value, element, index)` for each element, where `value` starts at `first` and then is the last result. Without `first`, `value` starts at the first element. An empty array without `first` is an error. |
  | `find(f)` | The first element where `f(element, index)` is `true`, or `null` |
  | `some(f)` | `true` if `f(element, index)` is `true` for one element or more |
  | `every(f)` | `true` if `f(element, index)` is `true` for each element. An empty array gives `true`. |
  | `includes(value)` | `true` if an element is equal to the value by the rules of `==`. Arrays and records compare by their elements. |
  | `join(separator)` | The text of each element, as `${…}` gives it, with the separator between them. The default separator is `,`. |
  | `slice(start, end)` | The elements from `start` up to `end`, without the element at `end`. A negative position counts from the end. Each position is optional. |
  | `sort(f)` | The elements in order. Without `f`, the elements must be all numbers or all strings: numbers go in numeric order, and strings go in the order of their Unicode code points. With `f`, `f(a, b)` gives a number, and a number below zero puts `a` first. The sort is stable. |
  | `each(f)` | The same array. `f(element, index)` runs for each element, for the effects of the calls in it. A block, `.each { \|x\| … }`, runs bash statements for each element instead (section 3.2). |

- Strings have the property `length` and these methods:

  | Method | Value |
  |---|---|
  | `split(separator)` | An array of the parts between the separators. Empty text as the separator gives each character. Without a separator, the array holds the whole string. |
  | `trim()` | The string without the white space at its start and end |
  | `startsWith(text)`, `endsWith(text)`, `includes(text)` | `true` if the string starts with, ends with, or holds the text |
  | `toUpperCase()`, `toLowerCase()` | The string in uppercase or lowercase letters |

- Records have these methods. Each array keeps the order of the record. A record from bash has its keys in sorted order.

  | Method | Value |
  |---|---|
  | `keys()` | An array of the keys |
  | `values()` | An array of the values |
  | `entries()` | An array of `[key, value]` arrays |

- `record.keys` without parentheses reads the key `keys` of the record. A method needs its parentheses.
- The function of `filter`, `find`, `some`, and `every` must give a `boolean`. Lucash does not change other values into a `boolean`.
- `lsc` reports a member that a value does not have, before a run, at each level except `off`. The error is at the name of the member.
  - A method that the kind of the value does not have. A number and a boolean have no methods. For `length()` on a string or an array, the error tells you to leave out the parentheses.
  - A property of a string or an array other than `length`, and each property of a number or a boolean.
  - A field that an object type does not name. An optional field, such as `port?: number`, is a field of the type.

  ```bash
  # typed: strong
  type Config = { host: string; port: number }
  const config: Config = { host: "web1", port: 8080 }
  const ports: number[] = [80, 443]
  const first: number = ports.first()
  if (config.prot > 1024) { echo high }
  ```

  ```console
  $ lsc main.lsh
  main.lsh:5:29: error: an array has no method `first`
  main.lsh:6:12: error: a record { host, port } has no field `prot`
  ```

  - The runtime and `lsc` read one table of the methods and the properties of each kind of value. Thus a method or a property error from `lsc` has the same text as the error of the runtime.
  - At runtime, a key that a record does not have gives `null` and no error, so without `lsc` the error comes later or never. An object type accepts a record with more keys (section 6), but `lsc` still reports a field that the type does not name, as TypeScript does. To read such a key, add the field to the type, as an optional field if a record can omit it.
  - `lsc` reads the value of each `const` and `var`, each `if`, `else if`, and `while` condition, and each `requires` and `ensures` clause. It reads each part of the expression: the arguments of calls, `${…}` in strings, the bodies of arrow functions, and chains such as `ports.filter(p => p > 80).length`. After `?.`, the value is not `null`.
  - `lsc` reports a member only where it knows the type of the value for certain:
    - A `const` with a type, or a `const` whose value has a type that `lsc` knows (section 6).
    - A `var` with a type.
    - In a contract clause, a parameter of the function, and `status` and `result` in an `ensures` clause.
    - A literal, such as `"web1".trim()`, and the result of a method or an operator whose type `lsc` knows.
    - In an `if` branch, a name has its narrowed type (section 6.2).
    - A `const` or a `var` in a function body is local to the function, also in the block of a call (section 3.2.1). Thus `lsc` uses its type only in the lines of that function.
  - `lsc` does not report a member in these cases:
    - `lsc` does not know the type of the value, for example the result of a call.
    - The type is `any`, `unknown`, `null`, or a union of more than one kind, such as `string | null`.
    - The member is a key of a `Record<K, V>`, or a field of a union of objects. A key of a `Record<K, V>` is data. `lsc` still checks the methods of these values, so `settings.first()` is an error for a `Record<string, string>`.
    - The value is a `var` without a type. Bash can give it a value of another kind (section 5.1).
    - The file declares the name more than once, for example as a `const` and as a parameter, or with `local` in a function. Bash can then read another variable with that name.
    - An arrow function binds the name.
  - A `const` without a type and with the value `"$(command)"` is a `string`, also when the command prints JSON. Thus `raw.host` is an error for `const raw = "$(cat config.json)"`. To read the fields of JSON text, give the `const` a type, such as `Record<string, any>` or an object type (section 5.3).

## 5. Values at the bash boundary

### 5.1 Expansion

| Value | `$x` | `"${x[@]}"` | `${x[key]}` | `${x@J}` |
|---|---|---|---|---|
| `string` | The text | One word | Not valid | JSON string |
| `number` | Decimal text | One word | Not valid | JSON number |
| `boolean` | `true` or `false` | One word | Not valid | JSON boolean |
| `null` | Empty text | No words | Not valid | `null` |
| Array | Element 0, as in bash | One word per element | The element | JSON array |
| Record | Empty text, as for a bash associative array | One word per value | The value | JSON object |

- An array or a record inside an array or a record goes into its bash element as JSON text: after `const m = [[1, 2], [3]]`, `${m[0]}` is `[1,2]`. A `null` element is empty text.
- `${x@J}` is new. Bash rejects the `J` operator as a bad substitution, so the form is free.
  - It gives the JSON text of the whole variable, as compact JSON on one line. The keys of a record come in sorted order.
  - A `const` or `var` gives its numbers, booleans, `null`, and nested values with the type that its variable keeps (see below). A bash variable gives a JSON string, an array of strings, or an object of strings.
  - A number that JSON does not allow, such as `007` or `+5`, becomes a JSON string. Thus the text is always valid JSON.
  - `${x[index]@J}` gives the JSON text of one element. The index is a literal number or key.
  - A variable that is not set gives `null`.
  - In single quotes, or after a backslash, the form stays text.
  - The `brush` binary does not know the `J` operator.
- A `const` or `var` keeps a type in its variable, so that a read in a later expression restores numbers, booleans, `null`, and nested values from the text of bash:
  - With a declared type, the variable keeps that type, and the runtime checks each later assignment (section 2.2).
  - Without a declared type, the variable keeps the type of its first value, as lucash infers it: for example `number`, `number[][]`, `(number | null)[]`, `Record<string, string>`, or `{ host: string; port: number }`. Lucash infers no type for an empty array or an empty record.
  - An inferred type does not limit later bash assignments, so `var count = 0` and then `count=many` is valid, as for an untyped variable. A read of text that does not have the type gives the text. This is different from TypeScript, where `let count = 0` keeps the type `number`. Lucash keeps the bash rule, because code without type annotations runs as plain bash.

### 5.2 Environment

`export` of a lucash array, record, or `null` gives a child process its JSON text, as `${name@J}` gives it. A lucash value is a variable with a type tag (section 5.1), from `const`, `var`, or a typed declaration. Bash exports no array, so a bash array without a tag keeps that rule. A string, a number, or a boolean exports its text, as in bash.

### 5.3 Conversion of text to a declared type

| Declared type | Accepted text | Value |
|---|---|---|
| `string` | Any text | The text |
| `integer` | A signed decimal integer in the signed 128-bit range, with no decimal point (even `2.0` is a fractional spelling). Leading and trailing space is ignored. | The number, without the space |
| `number` | A decimal integer or decimal fraction, with an optional sign. Space before or after it does not count, so `$(wc -l < file)` is a number on macOS, where `wc` puts spaces before the count. | The number, without the space |
| `boolean` | `true`, `false` | The boolean |
| `null` | Empty text, and the text `null` | `null` |
| Literal type | The exact text: `8080` takes `8080`, but not `08080` | The literal value |
| Array, record, object type | JSON text of the correct shape | The JSON value |
| Union | The text that the first member type accepts | The value of that member |
| `any`, `unknown` | Any text | The text |
| `block` | Text that is not empty. A parameter also needs a function with that name (section 2.1). | The text |

If no rule accepts the text, the runtime stops the script with an error (section 7).

- A JSON value keeps its JSON type. Thus `["1"]` is not a `number[]`, because `"1"` is a JSON string.
- The text `null` converts to `null`, because `jq` prints `null` for a field that does not exist. Thus `null` is an error for a type without `null`, such as `string[]`.
- A bash value that is not text converts part by part. Each element of an indexed array and each value of an associative array converts as text. An empty indexed array is `null`.
- A `const` or `var` with a type converts text with an expansion, such as `"$line"`, because outside data comes in there. A literal such as `"x"` keeps the type `string`, so `const port: number = "x"` is a type error.
- A typed parameter (section 2.1), the first value of a typed variable (section 2.2), and the value of a `const` or `var` with a type take the converted value:
  - JSON text for an array becomes an indexed array, and JSON text for a record or an object becomes an associative array. Thus `"${hosts[@]}"` gives one word for each element.
  - `null` becomes empty text.
  - A nested array or record stays JSON text, because a bash array holds only text.
  - Each other value keeps its text.
- A later assignment to a typed variable gets the check, but it keeps the bash rules. For example, `name=value` on an indexed array sets element 0.
- The error names the part that does not convert: `"web1" is not JSON text`, `the element "x" is not a number`, `an element is a number`, ``the field `port` is missing``, or `the key "web3" is not "web1" | "db1"`.

## 6. Types

| Form | Meaning |
|---|---|
| `string`, `number`, `boolean` | Text, a number, or `true` and `false` |
| `integer` | An exact signed 128-bit decimal integer |
| `null` | No value |
| `block` | The name of a function: the type of a parameter that takes a block on a call (section 3.2.1) |
| `"web1"`, `'web1'`, `8080`, `true` | A literal type: one exact value |
| `T[]` | An array whose elements all have the type `T` |
| `Record<K, V>` | A record whose keys have the type `K` and whose values have the type `V` |
| `{ host: string; port?: number }` | An object type: a record with these fields |
| `A \| B` | A union: a value of `A` or a value of `B` |
| `(A \| B)[]` | Parentheses group a type. |
| `Name` | A type alias: `type Name = …` |
| `any` | Each value, with no checks |
| `unknown` | Each value. A use of the value needs a check first. |

- An `integer` is assignable to `number`, but a general `number` is not assignable to `integer`. An integer literal or arithmetic on integers using `+`, `-`, `*` or `%` is an integer (overflow and division by zero remain runtime errors). Division of known integer literals has type `integer` when the quotient is exactly representable as an integer; other division has type `number`. At a shell boundary, text converts only if it is a valid integer. The runtime kind reported by `typeof` is still `"number"`.
- `[]` binds closer than `|`. Thus `string | number[]` is a string or an array of numbers.
- A union can start with `|`, as in TypeScript.
- In an object type, `;` or `,` separates the fields. A separator after the last field is allowed.
- `?` after a field name makes the field optional. A record can omit an optional field, but a field that it has must have the field type. `null` is not a value of `port?: number`.
- A field name that is not a bash variable name needs quotes: `{ "content-type": string }`.
- An object type accepts a record with more keys, because assignability is structural.
- The key of a record is always text. Thus the key type `K` is `string`, `number`, a literal type, or a union of them.
- `Record` is the only generic type.
- Each type has a canonical text: one space after each `:` and on each side of `|`, and `; ` between the fields. Errors show this text.
- Assignability is structural, as in TypeScript:
  - `any` goes to each type, and each type goes to `any` and `unknown`. `unknown` goes only to `any` and `unknown`, so a value of `unknown` needs a check (section 6.2) before a use.
  - A union goes to a type if each of its members goes to that type. A type goes to a union if it goes to one member.
  - A literal type goes to its primitive type: `"web1"` goes to `string`.
  - A value of `block` is text, so `block` goes to `string`, and a string literal goes to `block`. Only the check of an argument (section 2.1) finds out if a function has the name.
  - `T[]` goes to `U[]` if `T` goes to `U`. The keys and the values of a record compare the same way.
  - An object type goes to another object type if it has each field that the other needs, with a type that goes to the type of that field. An optional field cannot go to a field that is not optional. An object type goes to `Record<K, V>` if the type of each field goes to `V`.
- `lsc` checks the value of each `const` or `var` with a type: the type of the value must go to the declared type. ``var v: string | number = 3`` then ``const s: string = v`` is an error.
- The type of an expression:
  - A literal has its literal type. A string with `$name` in it is a `string`.
  - An array literal has the union of the types of its elements, and `[]` is `any[]`. A record literal is an object type. A literal in an array or a record becomes its primitive type.
  - A comparison, `&&`, `||`, and `!` give a `boolean`.
  - `filter`, `slice`, and `sort` keep the type of the array. `startsWith`, `endsWith`, `includes`, `some`, and `every` give a `boolean`. `join`, `trim`, `toUpperCase`, and `toLowerCase` give a `string`. `split` and `keys` give a `string[]`.
  - A method that the value does not have gives no type.
  - The name of a `const` or `var` has its declared type. Without a declared type, a `const` keeps the type of its value, and a `var` changes a literal type to its primitive type, because a later assignment can change the value.
  - `lsc` does not know the type of each other name or expression, so these values get no check before the run.

### 6.1 Type aliases

```bash
type Port = number
type Stage = "build" | "deploy"
type Server = { host: string; port: Port }

function deploy(stage: Stage, server: Server) {
  ./deploy.sh "$stage" "${server[host]}" "${server[port]}"
}
```

- `type Name = T` gives a name to a type. The line is lucash only with `=` as its third word. Thus `type ls` and `type -t cd` stay the bash builtin.
- The name is a bash variable name. It cannot be the name of a built-in type: `string`, `number`, `integer`, `boolean`, `null`, `any`, `unknown`, `block`, `true`, `false`, or `Record`.
- The alias line runs as a command, and the alias exists after its line runs. Thus an alias can use only the aliases before it, and an alias cannot refer to itself.
- A typed parameter, a typed variable, and a contract find an alias when their code runs. Thus a function can use an alias from a later line, if the call comes after that line.
- An alias has the scopes of an import (section 9.3):
  - An alias belongs to the file that declares it.
  - `source` shares the alias with the file that sources it, and so on up to a module, a function, or a script that runs.
  - An alias at the prompt or in a startup file is global. A file sees its own aliases first, then the global aliases.
  - A module keeps its aliases private. `export type Name = T` lets `import { Name }` bind the alias in the importing file, and `import * as net` binds it as `net.Name`.
- A name that is not an alias is an error: ``unknown type `Prot` ``.
- An error shows the type of an alias, not its name, for example ``argument 1 of `deploy` must be "build" | "deploy"``.
- `lsc` reads the aliases of the file and the exported aliases of each module that the file imports. It reports a name that is not an alias, and an alias line whose type does not resolve. A file that runs `source` or `.` can get aliases that `lsc` does not see, so in such a file an unknown name has the type `any`.

### 6.2 Narrowing

```bash
var port: number | null = null
if (port != null) {
  const next: number = port
} else {
  const missing: null = port
}
```

- `typeof x == "kind"` narrows `x` in the branch where the condition is true: the type keeps only its members of that kind. `typeof x != "kind"` removes these members.
  - The kinds are `"string"`, `"number"`, `"boolean"`, `"null"`, and `"object"` for an array or a record. A literal type has the kind of its primitive type.
  - For `any` or `unknown`, `typeof x == "number"` gives `number`, and `"object"` gives `any[] | Record<string, any>`.
- `x != null` removes `null` from the type of `x` in the branch where the condition is true. `x == null` keeps only `null`. `null != x` and `null == x` are the same.
- `} else {` narrows with the opposite condition.
- In a condition with `&&`, each part must narrow a name. Then each part narrows its name in the true branch, and the `else` branch does not narrow. A condition with `||` does not narrow.
- `lsc` uses the narrowed types for the value of each `const` and `var` in the branch.
- `lsc` finds the branches from the source lines. A line that ends with `{` opens a block, and a line that starts with `}` closes the innermost block. Thus a branch on one line, `if (…) { … }`, does not narrow.
- Narrowing exists only in `lsc`. The runtime checks each value against the declared type.

## 7. Errors

`lsc` is a separate binary, the same as `tsc`. It does not run the script. It prints one line per error and exits with status 1 when it finds an error:

```console
$ lsc check-hosts
check-hosts:6:12: error: argument 2 of `check` must be a number, but "http" is not a number
```

A runtime boundary error prints the same format to stderr and stops the script. The exit status is 2 (section 11).

At an interactive prompt, a command has no file and no line, so its runtime error starts with `error:`:

```console
$ wait_for abc
error: argument 1 of `wait_for` must be a number, but "abc" is not a number
```

## 8. Compatibility cost

Each row is a valid bash form whose meaning changes in lucash. These forms use part of the 5% budget.

| Bash form | Bash meaning | Lucash meaning | Risk |
|---|---|---|---|
| `var …`, `const …` as a command | Runs a command named `var` or `const` | A declaration | Low: few commands have these names |
| `type Name = …` | The `type` builtin with three arguments | A type alias | Low: only with `=` as the third word |
| `function f(a: string)` with `{` on the next line | A function whose body is a subshell | A typed function | Low |
| `function f(a: string)`, then `requires …` or `ensures …` lines | A function whose body is a subshell, then commands named `requires` or `ensures` | A typed function with a contract | Low: few commands have these names |
| `local name: type …` | An error: not a valid identifier | A typed local | None: bash rejects it at runtime |
| `name.method …` after `var name` or `const name` | A command named `name.method` | A method call | None for old scripts: they have no `var` or `const` |
| `needs name` or `needs name "range"` at the first column | Runs a command named `needs` | A check of a command before the first line of the file (section 10.2.2) | Low: few commands have this name |
| `name[…].each { \|x\| …` after `var name` or `const name` | A command named `name[…].each`, after a glob match | A loop over the element | None for old scripts: they have no `var` or `const` |
| `} else {` after a lucash `if (…) {` block | The end of a group, then `else` and a new group | The `else` branch of the lucash `if` | None: after a bash group, such as `then {`, it keeps the bash meaning |
| `name … do` and a later `done`, after `import` binds `name` | A command with the argument `do`, then a syntax error at `done` | A call with a block | None: bash rejects the `done` |
| `name … { … }` after `import` binds `name` | A command with the arguments `{` and `}` | A call with a block | Low: only on a name that `import` bound |

These forms are bash syntax errors, so they cost nothing: `for (… of …) {`, `if (…) {`, `} else if (…) {`, `while (…) {`, `function f(…) {` on one line, and `${x@J}`.

## 9. Modules and namespaces

Bash has one global scope. `source` adds each function and variable of a file to that scope, so two libraries that both define `log` collide, and the error shows up far from its cause. Lucash keeps `source` as bash has it, and it adds modules through new keywords.

### 9.1 Export

```bash
export function check(host: string): boolean {
  curl -sf "http://$host/health" > /dev/null
}

export const port: number = 80
```

- A module is a file that another file loads with `import`.
- `export function` and `export const`, `export var`, or `export type` mark the public names of a module. Each other top-level name is private to the module.
- `export type Name = T` exports a type alias (section 6.1). An import binds it as a type, so a type annotation of the importing file can use it.
- `export NAME=value` keeps its bash meaning.

### 9.2 Import

```bash
import { check } from "./hosts.lsh"
import * as hosts from "./hosts.lsh"
import "./settings.lsh"

check web1
hosts.check web2
const all = hosts.port
```

- `import { a, b } from "path"` binds only the listed exports in the importer. `as` renames one: `import { check as check_host } from "./hosts.lsh"`. A name can have a hyphen, as a function name can: `import { deploy-web } from "./web.lsh"`.
- `lsc` reports each name that an `import { … }` line lists and the module does not export. `lsc` reports the error before the file runs, at each level except `off`. The runtime gives the same error text.
  - At `basic`, the runtime stops at the import line, so the lines before it can run.
  - At `strict` and `strong`, the gate runs `lsc` first, so no line of the file runs.

  ```bash
  import { check, ping } from "./hosts.lsh"
  ```

  ```console
  $ lsc main.lsh
  main.lsh:1:17: error: "./hosts.lsh" does not export `ping`
  ```

  - A module-export line is `export function`, `export const`, `export var`, or `export type` (section 9.1). A bash line such as `export PATH=/bin` is not a module-export line.
  - A line is at the top level when its command runs once as the module loads. It is not in a function, a branch, a loop, a group, or a pipeline. It does not come after `&&` or `||`, and it does not run in the background.
  - The exports of a module are the names of its module-export lines at the top level.
  - A module with no module-export line at the top level exports each function that it defines, as in the runtime. A function in a branch, such as an `if`, or in the body of another function counts. `lsc` also adds the names of the module-export lines in function bodies that it counts (next item).
  - A module-export line in a function body runs only when the function runs. `lsc` adds its name to the exports, also when the module has module-export lines at the top level, if one of these conditions is true for a function that holds the line:
    - The module text has the name of the function as a whole word two or more times. The second time can be in a call, a `trap`, a string, or a comment.
    - A command name of the module gives the name of the function after bash removes the quotes, such as `"set""up"`.

    This rule can only add exports. Thus it can hide an error, but it does not cause a false error.
  - A module-export line runs the command `__lucash_export NAME`. With no name or with two or more names, this command gives a usage error and exports nothing. Thus `lsc` does not count it.
  - The body function of a function with an `ensures` clause (`__lucash_body_NAME`) is not an export. A function that lucash makes for a block on a call (section 3.2.1) is not an export. A name that a module imports is not an export of the module.
  - `lsc` reads the exports in the module: a relative file, a `std:` module, or a `gh:` or `git:` package in the cache. A declaration file can leave out exports, so `lsc` does not use it for this check.
  - An import of names from a declaration file has its own error (section 9.6.1). An import from a WebAssembly extension package gets the check of its declarations (section 10.7.2).
  - `lsc` does not check the names of an import in these cases:
    - `lsc` cannot find, read, or parse the module.
    - The module has `eval` in any place, also after `builtin` or `command`. Such code can define any function or export.
    - The module has a command name from an expansion in any place, other than a `block` parameter alone, such as `"$body"`. Such code can define any function or export.
    - The module has a module-export line in a place that is not the top level and not a function body, such as in a branch, a loop, or a group. The run decides if that line runs.
    - The module has a `__lucash_export` command in any place with an argument that is not fixed text, such as `"$name"`, `"$(…)"`, or a process substitution `<(…)`. The run decides the name or the count of names. Fixed text has no expansion, and after bash removes the quotes it has only ASCII letters, digits, `_`, and `-`.
- `import * as name from "path"` binds a namespace. `name.function args` calls a function of the module, and `name.value` reads a value in an expression.
  - `name.value` gives the value of an `export const` or `export var` of the module, as it was when its `export` line ran. A later change in the module does not change it. A name that the module does not export as a value is an error.
  - `name.function(arguments)` calls a function of the module in an expression (section 4).
  - `import { port as web_port }` binds a value under its new name in the same way, so `web_port` reads the value of `port`.
- `import "path"` loads a module for its aliases, variables, and environment, and binds no names. The path starts with `./` or `../` and ends with `.lsh`, or it is a `gh:` or `git:` package specifier (section 10.2), or a `std:` module (section 12).
- A path that starts with `./` or `../` is relative to the real path of the importing file. A symlink to the file does not change where its modules are.
- Lucash loads each module once per shell, even when several files import it.

### 9.3 Scope rules

- The top-level functions and variables of a module live in the namespace of the module, not in the global scope.
- Code in a module looks up a name in this order: its own names, its imports, then the global scope (builtins, the environment, and commands on `PATH`).
- A module function that calls `log` gets the `log` of its own module, even when the caller defines another `log`.
- `source` runs a file in the current scope, as in bash. Thus an import in a file that `source` reads also binds its names for the file that sources it, and so on up to a module, a function, or a script that runs.
- An import in a startup file of an interactive shell, such as `~/.lucashrc`, binds its names for the prompt. Each name becomes a global function, so `type`, `declare -f`, and completion know it.
- A file that never uses `import` sees no change.

### 9.4 Implementation

| Option | How | Cost |
|---|---|---|
| Rename names in the translator | Private names become `__lucash_<module>__<name>`, and the translator rewrites each reference. | No brush change. It fails for names that are built at runtime: `"$command"`, `eval`, `${!name}`, `declare -f name`. |
| Namespaces in the runtime (built) | Each function records its module. Function and variable lookup checks that module first. | It works with names that are built at runtime. It needs glue in the function lookup and the variable environment of brush-core. |

Lucash uses the runtime option. Bash code often builds names at runtime, and a namespace that breaks under `eval` would cause the same hard-to-debug side effects that modules must remove.

### 9.5 Compatibility cost

| Bash form | Bash meaning | Lucash meaning | Risk |
|---|---|---|---|
| `import … from "…"` | A command named `import` with `from` as an argument | A module import | Low: only lines with `from`. ImageMagick's `import screenshot.png` stays a command. |
| `import "./name.lsh"`, `import "gh:owner/repo@^1"`, `import "std:cli"` | A command named `import` with one argument | A module import with no names | Low: only a quoted `./` or `../` path that ends with `.lsh`, or a quoted `gh:`, `git:`, or `std:` specifier |
| `import "./tools.d.lsh"` | A command named `import` with one argument | Nothing at runtime. `lsc` reads the declarations of commands (section 9.6.1). | Low: the same form as the row above |
| `export function f(…) {` | A syntax error | An exported function | None |
| `export const name = value` | An error: `=` is not a valid identifier | An exported constant | None |

### 9.6 Declaration files

A declaration file gives the types of the exports of a module, the same as a `.d.ts` file in TypeScript. The declaration file of `hosts.lsh` is `hosts.d.lsh`, in the same folder.

```bash
# The exports of hosts.lsh
export type Port = number
export function check(host: string, port: Port): boolean
  requires port > 0 && port <= 65535
export const port: Port
```

- Each line is blank, a comment, `export function name(parameters): type` without a body, `export const name: type`, `export var name: type`, `export type Name = type`, or `command name(parameters): type` (section 9.6.1).
- A function declaration can have `requires` and `ensures` clause lines after it, the same as a function in the module (section 2.6). A clause line belongs to the function declaration before it. A declaration of a value, an alias, or a command has no clauses.
- A type in a declaration file can use the aliases that the file declares with `export type`. Each other alias name makes the line an error.
- `lsc hosts.d.lsh` checks these items:
  - Each line is a declaration or a clause of one.
  - `hosts.lsh` exports each declared name.
  - Each declared alias is an alias of the module, with the same type.
  - Each declared function has the same parameter types as in the module.
  - Each declared function has the same clauses, in the same order, as in the module. Parameter names can differ when each reference still points to the same parameter position.
  - Each clause has the names that it can use (section 2.6.2).
- `lsc` compares the types after it resolves the aliases of each file. Thus `port: Port` in the declaration file agrees with `port: number` in the module.
- A strong file can import a module that is not strict or strong, if the module has a declaration file without errors.
- `lsc` checks the arguments of each call to an imported function and their number (section 2.1) with the signature and contract in the module, also after `as` and `import * as`. A declaration file agrees with its module, so the signatures and contracts are the same.
- The runtime does not read declaration files.

#### 9.6.1 Declarations of commands

A declaration file can also give the types of external commands, such as `nproc`, `sleep`, or `jq`.

```bash
# tools.d.lsh: types for external commands
command nproc(): number
command sleep(seconds: number): boolean
command jq(...arguments: string[]): string
```

```bash
import "./tools.d.lsh"

local cores: number = $(nproc)
sleep soon
```

```console
$ lsc deploy.lsh
deploy.lsh:4:7: error: argument 1 of `sleep` must be a number, but "soon" is not a number
```

- `command name(parameters): type` declares an external command. It has no body. The parameters have the forms of a typed function (section 2.1). The return type is optional. It is the type of the standard output, and `boolean` is the exit status, the same as for a typed function.
- A command name has the form of a function name.
- A declaration file with only `command` lines, blank lines, and comments belongs to no module. `lsc tools.d.lsh` checks only its lines. A declaration file with `export` lines is the declaration file of its module.
- A file gets the commands of a declaration file in two ways:
  1. An import of the file: `import "./tools.d.lsh"`, or a file of a package, such as `import "gh:acme/types@^1/curl.d.lsh"`. The import binds no names. The runtime loads nothing for it, and it does not look for the file.
  2. `declarations = ["types/tools.d.lsh"]` in the `[types]` table of `lucash.toml`. Each entry is a path from the folder of `lucash.toml`, or a package specifier with a file. The commands apply to each file of the project.
- `lsc` checks a call of a declared command like a call of a typed function: a literal argument for a `number` parameter must be a number, and the call must give the number of arguments that the declaration takes (section 2.1). Thus `sleep 1 2` is an error for `command sleep(seconds: number): boolean`. It checks a typed declaration with the value `$(name …)` against the return type, for example `local cores: number = $(nproc)`.
- A typed function of the file or an imported function comes before a declared command with the same name, as a function comes before a command in bash.
- `lsc` reports these errors at each level except `off`:
  - At an import: a declaration file that does not exist, a declaration file with a line that is not a declaration, and an import of a declaration file with names.
  - For each file of a project: a declaration file of `declarations` that does not exist or has errors, and a `declarations` value that is not a list of text.
- The strong rule for imports (section 2.4.3) does not apply to a declaration file, because it is not a module.
- The declarations are types for `lsc` only. The runtime does not check the arguments or the output of an external command.

## 10. Packages and lv

Bash has no package manager of its own, for three reasons: scripts are single files, operating system package managers own the tools, and sourced libraries collide in one global scope. Lucash answers each reason:

- Single files stay first-class: a script names its dependencies in its imports, and `lucash` fetches them on the first run.
- `lv` manages lucash libraries only. Tools stay with Homebrew, apt, or mise.
- Each package is a module with its own namespace (section 9).

Lucash implements the three phases of section 10.6: `gh:` and `git:` specifiers, the module proxy and the checksum log, the cache, `lucash.lock`, `--offline`, the `lv` and `lvx` commands, `needs`, declarations of commands, `lv search`, retracted versions, and `lv lucash install`.

### 10.1 One binary, three names

| Command | Meaning |
|---|---|
| `lucash script.lsh`, or a `#!/usr/bin/env lucash` shebang | Resolve the imports of the script, then run it. |
| `lv run script.lsh` | Exactly the same as `lucash script.lsh`. |
| `lv add`, `lv remove`, `lv lock`, `lv sync`, `lv vendor` | Manage the packages of a project (section 10.7). |
| `lv tool install name` | Install a command that a package provides. |
| `lv search term` | Find packages on the module proxy. |
| `lv lucash install version` | Install a release of lucash, which then runs as `lucash-VERSION`. |
| `lvx name args` | Run a command from a package without an install. |

- `lv` and `lvx` are names of the `lucash` binary, for example symlinks `lv -> lucash` and `lvx -> lucash`. The binary reads the base name of the first word of its command line, the same way busybox does. Each other name runs the shell.
- `lucash add` cannot be a package command: in bash, `bash add` runs the script file named `add`, and lucash keeps that meaning.
- `lv --offline COMMAND` and `lvx --offline …` turn off the network for one command (section 10.3.4).
- An error of `lv` prints `lv: ` and the message, and exits with status 1. `lvx` prints `lvx: `. A command with the wrong count of words prints its usage and exits with status 2.

### 10.2 Import specifiers

```bash
import { retry } from "gh:acme/retry@^1"
import * as log from "git:repo.example.com/team/log@~2.1"
import { backoff } from "gh:acme/retry@^1/lib/backoff.lsh"
import "gh:acme/settings@^1"
import { parse } from "./lib/parse.lsh"
needs jq ">=1.7"
```

| Specifier | Source |
|---|---|
| `./path`, `../path` | A file, relative to the importing file |
| `gh:OWNER/REPO@RANGE` | The git repository `https://github.com/OWNER/REPO`, through the module proxy (section 10.4) |
| `git:HOST/PATH@RANGE` | The git repository `https://HOST/PATH` on any other host |
| `std:NAME` | A module of the standard library, inside the `lucash` and `lsc` binaries (section 12) |

- Publishing is a git tag, for example `v1.4.0`. There are no accounts and no publish API.
- Each part of the owner, the repository, the host, and the path has only letters, digits, `.`, `-`, and `_`. A host can also have `:` and a port. A part cannot be `.` or `..`.
- `@RANGE` is optional. Without it, the specifier takes each version.
- A path after the range names one file of the package, for example `@^1/lib/backoff.lsh`. Its parts follow the same rule. Without a path, the module is the file that `main` in the `[package]` table of the `lucash.toml` of the package names, else `mod.lsh`.
- `import "gh:…"` and `import "git:…"` without names load the module and bind no names, the same as `import "./name.lsh"`.
- An import names a package by its full specifier. A name from `[dependencies]` (section 10.7) is not a specifier.
- Lucash runs the `git` command for each fetch from a git host. Thus the settings of git apply, for example `url.<base>.insteadOf` for SSH, and credential helpers. Lucash sets `GIT_TERMINAL_PROMPT=0`, so a fetch never waits for a password.
- `needs command "range"` states a command that the file needs. Before the first line runs, lucash checks that the command is on `PATH` in a matching version, and it stops with an install hint if not (section 10.2.2). Lucash does not install commands.
- A package cannot run code when it is installed. It holds only lucash modules and type declarations.

#### 10.2.1 Versions and ranges

A tag `vX.Y.Z` or `X.Y.Z`, with three decimal numbers, gives a version. Lucash ignores each other tag, for example `v2.0.0-rc.1`. If two tags give the same version, the tag with `v` wins. Lucash takes the highest version that matches the range.

A range is one or more comparisons. Spaces or commas join them, and a version must match each comparison. There is no `||`. An operator and its version have no space between them. A version in a comparison can have one, two, or three numbers, and a `v` in front.

| Comparison | Matches | Example |
|---|---|---|
| `1.4.0`, `=1.4.0` | That version only | `1.4.0` |
| `1`, `1.4` | Each version that starts with it | `1.4` is `>=1.4.0 <1.5.0` |
| `^1.4` | No change to the first number that is not zero | `^1.4` is `>=1.4.0 <2.0.0`, `^0.2.3` is `>=0.2.3 <0.3.0` |
| `~2.1` | Changes to the patch number. `~2` allows changes to the minor number. | `~2.1` is `>=2.1.0 <2.2.0` |
| `>=1.7`, `>1.7`, `<2`, `<=1.9` | A comparison. `>1.7` is `>=1.8.0`, and `<=1.9` is `<1.10.0`. | `>=1.2, <1.5` |
| `*` | Each version | `*` |

#### 10.2.2 needs

```bash
needs jq ">=1.7"
needs git
```

- A `needs` line states a command that the file needs. The forms are `needs NAME` and `needs NAME "RANGE"`, with a range of section 10.2.1 in double quotes.
- A `needs` line starts at the first column, and nothing comes after the range. Each other line with the word `needs` stays bash, for example an indented line or a range without quotes.
- A NAME has letters, digits, `.`, `_`, `+`, and `-`. It does not start with `-`.
- Lucash checks each `needs` line of a file before the first line of the file runs. This applies to a script, a file that `source` reads, and a module that `import` loads. Thus a `needs` line at the end of a module also stops the module before its first line.
- The check of one line:
  1. Lucash finds the first executable file NAME in the folders of `PATH`, in order. A relative or empty entry starts at the current folder. A function, an alias, or a builtin does not count.
  2. Without a range, the check stops here. Lucash does not run the command.
  3. With a range, lucash runs `NAME --version` with no input. The version is the first number with two or three parts, such as `1.7` or `1.7.1`, in the standard output, else in the standard error. A missing third part is 0. The exit status of the command does not matter.
  4. The version must match the range.
- If a check fails, lucash prints `file:line: error: …` with the line of the `needs` line and an install hint. A script stops with status 2. At an interactive prompt, the `needs` line returns status 2, and a file that `source` or `import` reads stops with status 2.
- A command that gives no version fails a check with a range. Remove the range to check only that the command is on `PATH`.
- A range that is not valid fails the check. `lsc` reports it before the run, at each level except `off`. `lsc` does not look for the command, because the command is on the machine that runs the script.
- The runtime reads `PATH` from the shell. The checks of a script run before its first line, so they use the `PATH` of its environment. A file that the script sources later uses the `PATH` of the script at that time.
- The `needs` line itself does nothing when it runs, and it keeps `$?`.
- Lucash finds a `needs` line by its text, the same way as an `import` line. Thus a `needs` line in a heredoc also counts.

```console
$ lucash deploy.lsh
deploy.lsh:2: error: needs jq ">=1.7": jq --version gives 1.6.0; install a matching version with a package manager, such as brew, apt, or mise
```

### 10.3 Cache and lockfile

#### 10.3.1 The cache

The global cache keeps each fetched version once, in a folder named by its hash. A cached version never needs the network again.

- The cache folder is `$LUCASH_CACHE`, else `$XDG_CACHE_HOME/lucash`, else `~/.cache/lucash`.
- `packages/sha256-<hex>/` holds the files of one version. The folder gets this name only after its files are complete and their hash is correct, through a rename. Thus a folder never holds half of a version.
- `index/<host>/<path>/<version>.toml` records the `version`, `tag`, `commit`, and `hash` of each cached version, so lucash can find a cached version without the network.
- A fetch puts the files of the tag in `staging/`: a shallow clone from git, or the tar archive of the proxy without its top folder. Lucash then copies only the regular files. It does not copy the `.git` folder, symlinks, or other special files, so a package cannot point outside its folder.
- `sum/<host of the log>/latest` keeps the newest head of the checksum log that lucash verified (section 10.5).
- `gate/<sha256>` keeps one entry for each gate check that passed (section 2.4.5). The key also has the hash of the standard library, so a change to a standard module checks each file again.
- `std/sha256-<hex>/` holds the files of the standard library that the runtime wrote (section 12). The name is the hash of their text.

#### 10.3.2 The hash

The hash of a version is exact, because the checksum log (section 10.5) computes the same hash from the archive of the proxy:

1. Take each regular file of the package tree. Skip the `.git` folder, the folders, and the symlinks.
2. Write the path of each file relative to the package folder, with `/` between its parts.
3. Sort the paths by their UTF-8 bytes.
4. For each file, write the line `<sha256 of the file bytes, as lowercase hex><two spaces><path>\n`. This is the form of `sha256sum`.
5. The hash is `sha256:` and the lowercase hex sha256 of all the lines together.

For example, a tree with these five files, a `.git` folder, and a symlink has the hash `sha256:19bfc73b7f4c3d897bfd36cd06df4906da22d3a5d99c865d97e458d1e4987371`. The test `the_hash_of_the_shared_vector_tree_is_its_fixed_value` in `lucash/lucash-lv/src/tree_tests.rs` holds the exact bytes.

```console
$ find . -type f ! -path './.git/*' | sed 's|^\./||' | LC_ALL=C sort
README.md
lib/backoff.lsh
lib/café.lsh
lib/zeta.lsh
mod.lsh
```

#### 10.3.3 The lockfile

`lucash.lock` is TOML. It records each resolved package specifier with its version, tag, commit, and hash, sorted by the specifier:

```toml
# lucash.lock: lucash and lv write this file. Do not edit it.
version = 1

[[package]]
specifier = "gh:acme/retry@^1"
version = "1.4.0"
tag = "v1.4.0"
commit = "89abcdef0123456789abcdef0123456789abcdef"
hash = "sha256:0123456789abcdef0123456789abcdef0123456789abcdef0123456789abcdef"
```

- The key of a package is its specifier without the file after the range. Thus `gh:acme/retry@^1` and `gh:acme/retry@^1/lib/backoff.lsh` use one entry.
- The lockfile of a project is `lucash.lock` next to its `lucash.toml`. The project of a file is the nearest `lucash.toml` in the folder of the real path of the file or in a parent folder, as in section 2.4.1. An import at the prompt uses the project of the current folder.
- A file outside a project has no lockfile. Lucash does not write a lockfile next to a single script, because the script can be in a shared folder such as `~/bin`.
- A file in the cache has no project, so lucash never changes a hashed folder.
- A module that a package import loads takes the lockfile of the file that imported it first. This is also true for each module that it imports. Thus the lockfile of the project records the packages that a package imports.

#### 10.3.4 Resolution

Lucash resolves a package import in this order:

1. If the lockfile has the specifier, lucash uses the locked version:
   1. The vendored copy `lucash_modules/<host>/<path>@<version>` in the project folder, if it exists. Lucash does not check the hash of a vendored shell package, so a project can patch it. A WebAssembly extension is an exception: its binary and declaration package tree must match its locked hash, including vendored copies.
   2. Else the copy in the cache.
   3. Else lucash fetches the locked tag. If its hash differs from the lockfile, the import stops with both hashes.
2. If the lockfile does not have the specifier, lucash asks the network for the highest tag that matches the range and that is not retracted (section 10.3.6). It fetches the tag if the cache does not have it, and it adds the version to the lockfile.
3. Without a lockfile, lucash takes the highest version in the cache that matches the range and that is not retracted. Only if the cache has none does it ask the network. Thus a second run of a single script needs no network.

- `--offline` before the script name, or `LUCASH_OFFLINE` with a value other than empty text or `0`, turns off the network. Only the cache can then answer, and an import that it cannot answer stops with the hint to run `lv sync` while online. After the script name, `--offline` is an argument of the script.
- An error prints `file:line: error: cannot import "<specifier>": <reason>` and stops a script with status 2, the same as the other runtime errors. At an interactive prompt, the import returns status 2.
- Each `gh:` version that comes into the cache gets a lookup in the checksum log before it gets its folder (section 10.5).
- The runtime reads its settings (section 10.8) from shell variables, so a script can set them before its imports.

#### 10.3.5 lsc and the gate

- `lsc` resolves the same specifiers from the lockfile and the cache only. It never uses the network, and it never writes a file. It reads a `std:` module from its own binary. A package that is not in the cache is an error at the import, at each level except `off`. The error says to run `lv sync`.
- `lsc` checks each call to a function of a package with the signature in the package, the same as for a relative module. The strong rule for imports (section 2.4.3) applies to a package module too.
- The gate of `lucash` checks a strict or strong file before the file runs, so it resolves the packages of the file first. It uses the network as the runtime does, unless lucash is offline.

#### 10.3.6 Retracted versions

There are no accounts, so an author cannot delete or yank a version. The author retracts it in a later version instead, the same idea as `retract` in Go modules.

```toml
[package]
retract = ["1.4.0", "~1.3"]
```

- `retract` in the `[package]` table of `lucash.toml` lists ranges of section 10.2.1. A full version, such as `1.4.0`, names one version.
- The `retract` of the highest version that matches the range of the specifier counts. Thus an author puts a retraction in a later version that the ranges of the users match, for example a patch version. A version can retract itself.
- The resolution fetches that highest matching version anyway, so a retraction costs no extra fetch. A retraction in a version outside the range, such as a new major version, does not count.
- The resolution of a range skips each version that the list covers. If the list covers each matching version, the import stops with the error `each version of SOURCE that matches RANGE is retracted`.
- A version in `lucash.lock` stays, also when it is retracted. `lv lock`, `lv sync`, and `lv vendor` print `lv: warning: …` for each locked version that the highest matching version retracts. To take another version, run `lv remove NAME` and `lv add SPECIFIER`.
- Without the network, the highest matching version in the cache gives the list.
- A retraction removes nothing. The proxy, the checksum log, and the cache keep each version, so a lockfile with a retracted version still works.
- A `retract` entry that is not a range is an error in the `lucash.toml` of the package.

### 10.4 Module proxy

The proxy keeps each published version of a `gh:` package available, even after its author moves a tag or deletes the repository. It runs as a Cloudflare Worker at `https://proxy.lucash.org`. The owner and the repository are in lowercase.

| Request | Response |
|---|---|
| `GET /gh/owner/repo/@v/list` | One `vX.Y.Z` per line, sorted. 404 for a repository that the proxy does not know. |
| `GET /gh/owner/repo/@v/v1.4.0.info` | JSON: `Version`, `Commit`, and `Time`, the time of the first fetch |
| `GET /gh/owner/repo/@v/v1.4.0.tar` | A plain tar archive with one top folder, `repo-<commit>/` |
| `GET /search?q=term` | One line `gh:owner/repo vX.Y.Z` for each module that the proxy knows and whose path holds the term, with its newest version. The lines are sorted by the path, and there are at most 50. |

- On the first request for a version, the proxy fetches the tag from the git host, stores the archive, and never changes it after that.
- The proxy knows a module after its first fetch of a version of the module. A search term has 1 to 100 letters, digits, `.`, `_`, `-`, and `/`, and case does not matter. The search does not ask GitHub.
- `gh:` specifiers use the proxy by default. The `tar` command unpacks the archive without its top folder, and the files then take the same path into the cache as a git fetch. Thus the hash (section 10.3.2) is the same.
- `LUCASH_PROXY=<url>` names another proxy, and `LUCASH_PROXY=direct` fetches from the git host. `git:` specifiers always fetch with git.
- `LUCASH_PRIVATE` lists the private sources: globs over `host/path`, with commas between them, for example `github.com/acme/*`. A glob matches the start of a source, one part for each `/`. `*` matches any characters in one part, and case does not matter. A private source never uses the proxy or the checksum log.
- Lucash gets each URL with `curl -fsSL`, only over `http` and `https`. A 404 answer means that the proxy or the log does not have the item.
- The fetch code has one origin interface, `Origin` in `lucash/lucash-lv/src/origin.rs`: list the versions of a source, and fetch one tag into a folder. The proxy and git are the two origins.
- `LUCASH_GIT_MIRROR` is a different setting: it replaces each git host with the base of a git mirror (section 10.8). The tests use it with a local folder.

### 10.5 Checksum log

The checksum log makes sure that each user sees the same content for each version. It runs as a Cloudflare Worker at `https://sum.lucash.org`.

- The log is append-only. Each record holds a module, such as `gh/acme/retry`, a version, such as `v1.4.0`, and the hash of its files (section 10.3.2).
- The leaf data of a record is the UTF-8 text `{module} {version} {hash}\n`. The tree is the Merkle tree of RFC 9162: a leaf hash is SHA-256(0x00 || leaf data), a node is SHA-256(0x01 || left || right), and the empty tree is the SHA-256 of no bytes.
- The log signs its current state, its tree head, with an Ed25519 key. The signed message is the UTF-8 text `lucash-sum\n{size}\n{root as lowercase hex}\n`, and the signature is in base64. The public key of `sum.lucash.org` is in the `lucash` binary.

| Request | Response |
|---|---|
| `GET /lookup/gh/owner/repo@v1.4.0` | JSON: `id`, `module`, `version`, `hash`, `proof`, the inclusion proof of the record, and `head`, the signed head. 404 for a version that does not exist. |
| `GET /latest` | The signed head: `size`, `root`, and `signature` |
| `GET /proof/consistency?old=M&new=N` | JSON: `proof`, the consistency proof from size M to size N |

Each `gh:` version that comes into the cache, through the proxy or through git, gets a lookup before it gets its folder in the cache. Lucash then checks these items in this order. Each failure stops the fetch.

1. The signature of the head.
2. The inclusion proof of the record in the tree of the head.
3. The hash of the record against the hash of the fetched files. Thus a hash that differs from the log stops the fetch, also when the proxy is off.
4. The head against the last head that lucash verified. The cache keeps that head in `sum/<host of the log>/latest`. A larger head must come with a valid consistency proof from the stored head. A smaller head, or a second root for the same size, means that the log changed its past.

- `LUCASH_SUMDB=<url>` names another log, and `LUCASH_SUMDB_KEY=<base64>` gives its public key. `LUCASH_SUMDB=off` turns the check off. A private source (section 10.4) gets no lookup.
- Offline, lucash makes no lookup, because a cached version had its check when it came in.
- A version from the cache or the vendor folder gets no lookup. `lucash.lock` checks a locked version.
- The tests check the verifiers against the test vectors of the log Worker, in `lucash/lucash-lv/testdata/sum_vectors.json`.

### 10.6 Phases

1. Phase 1: namespaces in the runtime and local imports (section 9), then `gh:` and `git:` specifiers, the cache, `lucash.lock`, `lv`, `lvx`, the module proxy, and the checksum log. Lucash implements all of phase 1.
2. Phase 2: `needs` (section 10.2.2), and type declarations for commands that `lsc` reads (section 9.6.1). Lucash implements all of phase 2.
3. Phase 3: search over the index of the proxy (`lv search`, section 10.4), yanking as a retraction in a later version (section 10.3.6), and `lv lucash install` (section 10.7.1). Lucash implements all of phase 3.

### 10.7 lucash.toml and the commands of lv

A package and a project use the same `lucash.toml`:

```toml
[package]
main = "lib/retry.lsh"
retract = ["1.3.0"]

[bin]
retry = "bin/retry.lsh"

[dependencies]
log = "gh:acme/log@^2"
deploy = "git:repo.example.com/team/deploy@~1.4"

[types]
level = "strict"
declarations = ["types/tools.d.lsh"]
```

- `main` in `[package]` names the module of a package. The default is `mod.lsh`.
- `retract` in `[package]` lists the versions that the author retracts (section 10.3.6).
- `[bin]` names the commands of a package. Each key is a plain command name, and each value is the path of a lucash script in the package.
- `[dependencies]` maps a name to a package specifier. The name of a package is the last part of its path, without `.git`. A package lists the packages that it imports here, so that `lv lock` finds them.
- A path in `main` or `[bin]` must stay in the package.
- `level` in `[types]` sets the level of the project (section 2.4.1), and `declarations` lists declaration files of commands for `lsc` (section 9.6.1).

| Command | What it does |
|---|---|
| `lv add SPECIFIER` | Resolves the package, then adds `name = "SPECIFIER"` to `[dependencies]` and locks it. A specifier without a range gets `^` and the newest version, for example `gh:acme/retry@^1.4.0`. Without a `lucash.toml` in the current folder or a parent folder, `lv add` makes one in the current folder. It keeps each other line of the file. |
| `lv remove NAME` | Removes the dependency and its lockfile entry. The other entries stay, because an import can use them. |
| `lv lock` | Locks each dependency, and each dependency in the `lucash.toml` of a locked package. A locked version stays. It prints `specifier = version` for each package, and a warning for each locked version that is retracted (section 10.3.6). |
| `lv sync` | Locks, then puts each package of the lockfile in the cache, and checks each hash. After `lv sync`, an offline run works. |
| `lv vendor` | Syncs, then copies each locked package from the cache into `lucash_modules/<host>/<path>@<version>` in the project folder. Resolution takes the vendored copy first. |
| `lv tool install SPECIFIER\|NAME` | Resolves the newest version that matches, fetches the dependencies of the package into the cache, and writes one launcher per `[bin]` command into the folder for commands (section 10.8). A launcher is a `sh` script that runs the command file with the real path of the `lucash` binary. `lv` replaces its own launchers, but never another file. Windows cannot run a `sh` launcher, so use `lvx` there. |
| `lv search TERM` | Prints the search of the module proxy (section 10.4), one package per line. No match is an error. It needs the network and the proxy, so `--offline` and `LUCASH_PROXY=direct` are errors. |
| `lvx SPECIFIER\|NAME [ARGUMENT...]` | Runs a command without an install: the file after the range, else the `[bin]` command with the name of the package, else the only command. It uses the lockfile of the project of the current folder, and it runs `lucash FILE ARGUMENT...`. |

| `lv lucash install VERSION` | Installs a release of lucash (section 10.7.1). |

A NAME is the name of a dependency in the `lucash.toml` of the current folder or a parent folder.

#### 10.7.1 lv lucash install

`lv lucash install 0.4.0` installs the release `v0.4.0` of lucash next to the `lucash` that runs it.

1. VERSION is a full version, such as `0.4.0` or `v0.4.0`.
2. If the folder of the version has `lucash`, `lv` needs no download. Else `lv` gets `lucash-<target>.tar.gz` and `lucash-<target>.sha256` from `<base>/vVERSION/`, with `curl`. The base is `LUCASH_RELEASES` (section 10.8). A new version needs the network.
3. `lv` checks the sha256 of the archive against the first word of the `.sha256` file. A difference stops the install, and `lv` installs nothing.
4. `tar` unpacks the archive into the folder of the version: `$XDG_DATA_HOME/lucash/versions/VERSION`, else `~/.local/share/lucash/versions/VERSION`.
5. `lv` links `lucash-VERSION` and `lsc-VERSION` in the folder for commands (section 10.8) to the commands in the folder of the version. It replaces a link into the versions folder, but never another file.

- The target is the platform of the running binary: `aarch64-apple-darwin`, `x86_64-apple-darwin`, `aarch64-unknown-linux-gnu`, or `x86_64-unknown-linux-gnu`. Other platforms have no release build.
- `lv lucash install` does not change the `lucash` on `PATH`. Run another version by its link, for example `lucash-0.4.0 deploy.lsh`, or with the shebang `#!/usr/bin/env lucash-0.4.0`.

#### 10.7.2 WebAssembly extension packages

A versioned extension is a normal package with three required files:

```toml
# lucash.toml
[package]
main = "mod.wasm"

[extension]
abi = "lucash-v1"
backend = "wasm"
permissions = {}
```

```lucash
# mod.d.lsh
export function add(a: number, b: number): number
```

`mod.wasm` is a WebAssembly core binary authored and built before the
package is published. For example, this WebAssembly text describes the
binary that exports the function above:

```wat
(module
  (func (export "add") (param i64 i64) (result i64)
    local.get 0
    local.get 1
    i64.add))
```

The author compiles this to a binary using their chosen WebAssembly
toolchain and includes the binary in the version tag. The consumer does
not compile it, run an install script, or install a separate runtime.

```lucash
import { add } from "gh:example/fast-math@^1"
const answer: number = $(add 2 3)
echo "$answer"
```

`lucash-v1` has a deliberately small ABI: fixed-arity functions with zero
to 16 required `number` parameters and exactly one `number` return,
represented as signed WebAssembly `i64`. The parameter and return types
must match the binary exactly. Arguments are decimal integers in the
signed 64-bit range; fractional values (including decimal notation such
as `1.0`) and out-of-range integers are rejected, not rounded or
truncated. Trailing carriage returns on extension command words are
ignored to support CRLF script lines. The returned integer is printed as exact decimal text, as for
an ordinary typed function. Wasm integer operations retain their specified
Wasm semantics, including wrapping arithmetic. An import supports named,
aliased and namespace bindings, and lsc uses the declarations without
executing them. No other declaration form, executable declaration source,
undeclared function export, strings, arrays, records, callbacks or native
libraries are supported in this ABI.

The package marker `extension = "lucash-v1"` is recorded with the version
and hash in the lock/cache metadata. Both `mod.wasm` and `mod.d.lsh` are
covered by the package tree hash; the runtime and lsc consume the exact byte
snapshot verified by that hash, not a later pathname read. An extension is rechecked even when
resolved offline or from a vendored package. The pair must be regular
non-symlink files at the root. A root package import is required; raw local
Wasm imports, extension subpaths and direct execution via `lvx` or tool
install are not supported.

The embedded Wasmi interpreter denies every host import, including WASI:
no file, network, environment, process, or other host access. The
permissions field must be an empty TOML table; a list or any nonempty table
is an error, and no capability can be implicitly granted. Modules cannot
have a start function. Validation and calls are bounded separately: a 1 MiB binary and 64 KiB
declaration file, at most 128 declared functions, 16 parameters per
function and Wasmi's strict compilation limits (including 10,000
functions, 1,000 globals and bounded segments). Compilation is eager and
validated, not metered by the execution fuel counter. Each call gets a
fresh instance, 1,000,000 fuel units, 64 call
frames, a 256 KiB Wasm stack, at most one 4 MiB memory and one table with
1,024 entries. Traps and exhausted resource budgets fail the call instead
of returning a value. Immutable compiled code can be reused; mutable
guest globals, memory and tables do not persist between calls or subshells.
No native-dynamic loading is involved.

### 10.8 Settings

| Variable | Meaning | Default |
|---|---|---|
| `LUCASH_CACHE` | The cache folder | `$XDG_CACHE_HOME/lucash`, else `~/.cache/lucash` |
| `LUCASH_OFFLINE` | Any value other than empty text or `0` turns off the network. `--offline` does the same. | Online |
| `LUCASH_GIT_MIRROR` | The base of a git mirror. Lucash fetches `HOST/PATH` from `<base>/HOST/PATH` instead of `https://HOST/PATH`. A base without `://` is an absolute folder. Tests and private mirrors use it. | The host |
| `LUCASH_BIN` | The folder for the commands of `lv tool install` and the links of `lv lucash install` | `~/.local/bin` |
| `LUCASH_RELEASES` | The base URL of the release downloads of `lv lucash install`. Tests use a local server. | `https://github.com/lucash-org/lucash/releases/download` |
| `LUCASH_PROXY` | The module proxy for `gh:` packages. `direct` fetches with git. | `https://proxy.lucash.org` |
| `LUCASH_PRIVATE` | Globs of private sources over `host/path`, with commas between them. A private source never uses the proxy or the log. | None |
| `LUCASH_SUMDB` | The checksum log. `off` turns the check off. | `https://sum.lucash.org` |
| `LUCASH_SUMDB_KEY` | The public key of the log: the raw 32 bytes of an Ed25519 key, in base64 | The key of `sum.lucash.org` |

The runtime reads these settings from shell variables. `lsc`, the gate, `lv`, and `lvx` read the environment of the process.

## 11. Decisions

1. **Return values.** Decided: a typed function returns its standard output, and `boolean` is the exit status (section 2.1). A `return expression` statement would break the bash meaning of `return`.
2. **Modules.** Decided: `import` and `export` with namespaces in the runtime (section 9). A namespace in the runtime works with names that bash builds at runtime.
3. **Configuration.** Decided: a project has `lucash.toml`, with the tables `[types]`, `[package]`, `[bin]`, and `[dependencies]` (sections 2.4.1 and 10.7). A file sets its level with `# typed: <level>`.
4. **Method names.** Decided: TypeScript names only, such as `toUpperCase` and `startsWith`, with the meaning of TypeScript (section 4). One name for each method keeps the language small.
5. **Command declarations.** Decided: a declaration file gives the types of an external command with `command name(parameters): type` (section 9.6.1). `lsc` reads the declarations from an import of the `.d.lsh` file, or from `declarations` in the `[types]` table of `lucash.toml`. The runtime does not read ordinary declaration files. WebAssembly extensions are an exception: the runtime validates their declarations against the compiled module (section 10.7.2).
6. **Numbers.** Decided: a whole number stays exact, and a number with a fraction is a 64-bit float. `/` of two whole numbers gives a whole number only when the division is exact. `$(( … ))` keeps bash integer arithmetic, so a fraction there is a bash error (section 4).
7. **Exit status.** Decided: a runtime type error, a broken contract, and a failed import or `needs` check use status 2, the status of a usage error in bash (section 7).
8. **Proxy hosting.** Decided: the module proxy and the checksum log run as Cloudflare Workers at `proxy.lucash.org` and `sum.lucash.org` (sections 10.4 and 10.5), and their code lives in `cf-services`.
9. **Standard library.** Decided: the standard library is part of the lucash repository and ships inside the `lucash` and `lsc` binaries, so it always matches the runtime and the checker, and it needs no network (section 12). A script imports a module with `std:NAME`. Its first module, `std:cli`, takes the options of a command line from the typed signature of a function, so the types exist only once.

## 12. Standard library

The standard library is a set of lucash modules that ships inside lucash. A script imports a module by its name:

```bash
import { run-cli } from "std:cli"
```

- A name has lowercase letters, digits, and `-`. It takes no version range and no path. The version of a module is the version of lucash.
- An unknown name stops the script with status 2: `cannot import "std:nope": lucash has no standard module named nope`. `lsc` reports it at the import.
- The runtime runs a module from a file, so that `BASH_SOURCE`, the place of an error, and the imports between the modules work. It writes the modules once into the cache, into `std/sha256-<hex>` (section 10.3.1). Without a cache folder, a standard import stops the script with status 2, the same as a package import: `cannot find the package cache; set LUCASH_CACHE or HOME`.
- `lsc` reads a module from its binary and never writes it. Each module is `# typed: strong`, so a strong file can import it (section 2.4.3).
- The modules are in `lucash/std` of the repository. Their tests use lest, the test framework for lucash.

### 12.1 std:cli

`std:cli` turns a command line into a call of a typed function. The signature of the function is the command-line interface:

```bash
# typed: strong
import { run-cli } from "std:cli"

function main(host: string, replicas: number = 3, stage: "build" | "deploy" = "deploy", dry_run?: boolean): boolean {
  ./deploy.sh "$host" "$replicas" "$stage"
}

run-cli main "$@"
```

```console
$ deploy.lsh web1 --replicas 5 --dry-run
$ deploy.lsh web1 --replicas three
deploy.lsh: --replicas must be a number, but "three" is not a number
usage: deploy.lsh HOST [--replicas NUMBER] [--stage build|deploy] [--dry-run]
```

- `run-cli FUNCTION ARGUMENTS...` calls FUNCTION with one argument for each parameter:
  - A required parameter is a positional argument, in order. A rest parameter takes the positional arguments that remain.
  - A parameter with a default value, or with `?`, is the option `--name VALUE` or `--name=VALUE`. A `_` in the name becomes `-`. An option that the command line does not give passes empty text, so the parameter gets its default value (section 2.1). An empty value, such as `--name ""` or `--name=`, is a mistake: `PROGRAM: --name needs a value`.
  - A `boolean` option is a flag: `--dry-run` gives `true`, and `--no-dry-run` gives `false`.
  - `--` ends the options. A negative number, such as `-3` or `-2.5`, is a positional argument, so it needs no `--`. A lone `-` is also a positional argument. Another word that starts with `-`, such as `-x` or `--name`, is an option.
  - A function with a `block` parameter cannot run from a command line. `run-cli` prints `PROGRAM: NAME takes a block, so run-cli cannot call it` and stops with status 2.
  - FUNCTION is the function that the name calls in the file of the caller, also when `std:cli` has a function with the same name.
- Each value gets the check of its parameter type before the call. A missing argument, an unexpected argument, an unknown option, and a value of the wrong type print `PROGRAM: message` and the usage line, and stop with status 2.
- For a union of text literals, the message gives the members as a list: `--stage must be build or deploy, not "test"`. For another type, the message gives the reason of the type check.
- `-h` and `--help` print the usage and each option with its default value, and the status is 0. The function does not run.
- The status of `run-cli` is the status of the function.
- `run-commands NAME... -- ARGUMENTS...` chooses a typed function by the first argument, for example `tool deploy web1 --replicas 2`, and then works the same as `run-cli`. `--help` lists the commands.
- `cli-short LETTER OPTION`, such as `cli-short -r --replicas`, gives an option a short form. Call it before `run-cli` or `run-commands`:
  - `-r 5` is the same as `--replicas 5`. For a `boolean` option, `-d` gives `true`.
  - The short form takes its value as the next word. A joined form, such as `-r5`, `-r=5`, or `-dr`, is an unknown option.
  - The usage line shows the short form, such as `[-r NUMBER]`, and the help shows both forms: `-r, --replicas NUMBER`.
  - A short form is `-` and one letter. `-h` stays the short form of `--help`.
  - `cli-short` prints `PROGRAM: message` and returns 2 in these cases. A later `run-cli` then returns 2 and does not call the function.
    - The first word is not `-` and one letter.
    - The second word is not `--` and a name, such as `--replicas`. Thus `--`, `---`, and `--replicas=3` are mistakes.
    - The letter is `-h`.
    - The letter already has an option.
    - The option already has a short form.
  - If the function has no option for a short form, `run-cli` prints `PROGRAM: -r names no option --replicas` and stops with status 2. The function does not run. For `run-commands`, this check passes when at least one of its commands has the option. The chosen command still stops with `unknown option "-r"` when it does not have the option. A `run-cli` call in the body of the chosen command checks its own function.
- Not in this version: descriptions in the help, and completions.
- `run-cli` and `run-commands` also take a function that the calling file imported.
- `std:cli` reads the signature with the hidden builtin `__lucash_signature`, checks a value with `__lucash_check`, and finds an imported function with `__lucash_function`. Only the standard library uses these builtins. They are not a public API.

### 12.2 std:prof

Use `time` for the elapsed time of a command or pipeline. Use `hyperfine` to compare repeated command runs. `std:prof` measures named blocks in the current shell during one run. It uses only Lucash and shell builtins.

```bash
# typed: strong
import { profile, measure } from "std:prof"

profile do
  measure build do
    measure compile { sleep 0.02 }
    measure compile { sleep 0.01 }
    echo ready
  done
done
```

- `profile` runs its block once with a fresh set of measurements. When the block returns, `profile` writes a tab-separated table to stderr if it recorded any calls. A nested `profile` has its own table.
- `measure NAME` runs its block once and adds the duration to the row for `NAME`, even if the block fails. Outside a profile, or with an empty name or one containing a tab, carriage return or newline, it reports an error and returns 2 without running the block.
- Both functions leave the block's output on its original streams and return its exit status. A block runs in the current shell and takes no arguments. Save script arguments before entering it. A subshell has a separate copy of the measurements. If `exit` or `set -e` ends the shell before the block returns, there is no final report.

Rows are ordered by decreasing self time. Equal times keep the order in which the names first finished.

| Column | Meaning |
|---|---|
| `name` | The label passed to `measure` |
| `calls` | Number of completed calls with that name |
| `total_ms` | Sum of elapsed milliseconds across those calls, including children |
| `self_ms` | Sum after subtracting each call's directly measured children |

In this example, `compile` has two calls. If `build` takes 35 ms and the two calls take 30 ms together, `build` has 5 ms of self time. A recursive call with the same label contributes to both call totals. Adding total times across calls can count the same interval twice.

Only explicit `measure` blocks get rows. The clock is `EPOCHREALTIME`, so waits and time in external commands count. A backward clock adjustment cannot reduce a call's total below the sum of its children. Values show three decimal places in milliseconds. Clock resolution and the overhead of profiling can affect short measurements.

### 12.3 std:terms (experimental)

`std:terms` is a bounded structural expression arena for tools that build or
rewrite terms with de Bruijn variables. It uses the built-in packed term store,
not an external process. The public module hides the numeric representation
and the experimental raw `packed_terms_*` commands. It does not implement type
checking, evaluation, or a proof verdict.

```bash
# typed: strong
import * as terms from "std:terms"

terms.open 10000
const free: terms.TermId = terms.variable(1)
const bound = terms.variable(0)
const fn = terms.lambda(free, bound)
const result: terms.RewriteResult = terms.lift(fn, 2, 100, 50)
const row: terms.TermRow = terms.read(result.term)
const domain = terms.read(row.left)
const body = terms.read(row.right)
const report = "${row.kind} ${domain.left} ${body.left} ${result.remainingFuel}"
echo "$report" # lambda 3 0 97
terms.close
```

Compact storage is explicitly selected with `terms.open 10000 true`. Common rows use a compact representation and rows requiring any wider field use a lossless escape representation. Both layouts give the same IDs and rows, and use the same rewrite and fuel limits. The fixed layout remains the default.

Both layouts limit row storage to 2 GiB on a 64-bit target and 64 MiB on a 32-bit target, but they apply the limit at different times:

| Layout | Bytes per row | Largest `maxTerms`, 64-bit | When the memory limit applies |
|---|---|---:|---|
| Fixed | 28 | 76,695,844 | `open` rejects a larger `maxTerms`. |
| Compact | 16, or 44 when the third field is nonzero, tag is at least 256, or free depth is at least 65,536 | 100,000,000 | An addition fails when storage would exceed the limit. This can occur before `maxTerms` rows. |

Neither layout allocates `maxTerms` rows up front. The limit covers rows only. The memo tables are extra, and hold at most 65,536 nodes and 32,768 rewrites.

The module exports the following functions and types. A `TermId` is an exact
integer, not a portable handle or a type-checking certificate. The public
functions check declared argument types at their runtime boundary. Currently
`lsc` catches literal type mismatches in command-style calls, but not all
argument or return-type errors in expression calls. Such mismatches can be
rejected at runtime instead of before the script starts.

| Function | Effect |
|---|---|
| `open(maxTerms, compact=false)` | Open a fresh arena with a maximum row count, including generated terms. Optional compact storage keeps the same exact term IDs and rows. |
| `close()` | Release the arena and invalidate all its IDs. |
| `count()` | Return the number of rows currently retained. |
| `variable(index)` | Add a variable with de Bruijn index (0 is the innermost binder). |
| `opaque(value)` | Add an uninterpreted leaf carrying an unsigned integer payload. |
| `lambda(domain, body)` | Add a binder; the body is under one new binder, the domain is not. |
| `application(callee, argument)` | Add a two-child node without binding a variable. |
| `lift(term, amount, fuel, maxDepth=100, cutoff=0)` | Raise free indices at or above the cutoff by a nonnegative amount, preserving binders. |
| `substitute(term, replacement, fuel, maxDepth=100)` | Replace index 0, adjusting under binders and lowering higher free indices. |
| `read(term)` | Return a `TermRow` with `kind`, `left`, `right`, and `freeDepth`. |

`lift` and `substitute` return `RewriteResult`, a record whose `term` is a
new or reused ID and whose `remainingFuel` is the unused budget. The caller
chooses the fuel budget and can impose a stricter depth bound. The native
ceiling is 100, and a larger `maxDepth` is clamped to it without an error.
Both are separate from the maximum row count. The host also
applies integer and platform allocation limits; exhaustion or invalid inputs
fail with status 2. Errors from the native arena commands invalidate the
open arena rather than giving a partial result. A zero-amount lift validates
the ID and returns it unchanged without spending fuel.

A variable row's `left` is its index; an opaque row's `left` is its payload.
Their `right` is zero. For a lambda, `left` is the domain and `right` the body;
for an application they are the callee and argument. `freeDepth` is one plus
the largest free de Bruijn index, or zero if there are none. It is structural
metadata, not a judgment about a term's type or validity as a proof.

There is only one terms arena in a shell. Open it before using the other
functions, close it when finished, and do not mix the module with raw packed
term commands. Do not reuse numeric IDs after reopening. In particular,
Lucash expression calls (`const value = terms.variable(1)`) execute in the
current shell; command substitutions (`$(…)`), pipelines and subshells are
not a way to call back into the original arena. Use the module namespace
for commands such as `terms.open 10000` and `terms.close`.

#### 12.3.1 Raw commands

The raw commands are experimental, and can change without notice. Each `OUT` is the name of a variable. If a command fails, it closes the arena, sets no output variable, and stops a script with status 2.

| Command | Effect |
|---|---|
| `packed_terms_open MAX`, `packed_terms_open_compact MAX` | Open a fixed or a compact arena. Fail if an arena is open. |
| `packed_terms_reset MAX`, `packed_terms_reset_compact MAX` | Replace any open arena with an empty one. |
| `packed_terms_append OUT TAG KIND EDGES BINDERS F1 F2 F3 FLAGS` | Add one row. `KIND` is 0 for a variable, 1 for an opaque leaf, and 2 for a composite. |
| `packed_terms_append_app_batch KIND LEFT RIGHT DEPTH FLAGS NEXT TAG START RECORDS` | Add a batch of applications and fill shell arrays. See below. |
| `packed_terms_lift OUT FUEL_OUT ID CUTOFF AMOUNT FUEL [LIMIT]` | Lift, with at most 100 levels. |
| `packed_terms_substitute OUT FUEL_OUT ID 0 REPLACEMENT FUEL [LIMIT]` | Substitute, with at most 100 levels. |
| `packed_terms_lift_deep`, `packed_terms_substitute_deep` | The same arguments, with at most 512 levels. |
| `packed_terms_row ID TAG_OUT F1_OUT F2_OUT F3_OUT DEPTH_OUT FLAGS_OUT` | Read one row. |
| `packed_terms_count OUT` | Get the number of rows. |
| `packed_terms_generated OUT TAG KIND EDGES BINDERS F1 F2 F3 FLAGS CACHE` | Add one row that the caller made. If `CACHE` is 1, count it in the node memo table. If it is 0, do not. A variable or composite key already present in the node memo table is rejected and closes the arena when `CACHE` is 1. |
| `packed_terms_external_rewrite NEW` | Count a rewrite that the caller keeps. `NEW` is 1 for a new key and 0 for a known key. |
| `packed_terms_counts NODES_OUT REWRITES_OUT NODE_EPOCH_OUT REWRITE_EPOCH_OUT` | Get the memo entry counts, and the number of times that each table was cleared. |
| `packed_terms_refresh` | Clear each memo table that is at least half full. The rows stay. |
| `packed_terms_close` | Release the arena. |

`LIMIT` is optional. Without it, a command uses its own ceiling: 100, or 512 for a deep command. A smaller `LIMIT` is kept, and a larger one is clamped to the ceiling without an error. Only the deep commands go past 100 levels.

`packed_terms_append_app_batch` takes 1 to 256 records in at most 32,768 bytes. Each record is one line with exactly this form, and the last line also ends with a newline:

```text
{"app":{"arg":0,"fn":0},"ie":1}
```

`ie` is the ID of the new row. The IDs start at `START`, which must equal both the number of rows and the value of `NEXT`, and increase by one. `fn` and `arg` must be earlier IDs. The command sets one element per record in each of the five arrays, and then sets `NEXT` to the next free ID. It checks all records and variables before it changes anything:

- The five arrays must be declared indexed arrays. `declare -a NAME` with no value is enough. The elements for the new IDs must not exist.
- `NEXT` must be a scalar that has a value.
- No target can be readonly, a name reference, or a variable with a lucash type.
- `KIND` gets the text `app`, so it cannot have the integer, uppercase, or capitalize attribute. These attributes do not change a number, so the other targets can have them.

If the arena reaches its row or memory limit during a batch, the command sets no shell variable.

### 12.4 std:wasm

`std:wasm` runs a numeric WebAssembly program as machine code. Use it for a program that is too large or too slow for the shell, such as a check of a file of several gigabytes. A WebAssembly extension package (section 10.7.2) is better for a small function that comes from another person, because it has strict limits.

```bash
# typed: strong
import { wasm-run } from "std:wasm"

wasm-run ./count.wasm 8 1000 --file ./large.txt
```

- Each word is a signed 64-bit whole number, or a file after `--file`. The exit status is the status of the program.
- A module exports `memory`, `main` with no parameter, and `worker` with one `i64` parameter. Each function returns an `i64` status.
- A program can import only the functions below and shared memories, all from the module `lucash`. It has no other access to files, and no access to the network, the environment, or other programs.

| Function | Effect |
|---|---|
| `read(file, position, start, length)` | Reads bytes of a file into `memory`. Gives the count of the bytes, 0 at the end, or -1 if there is no file with this number. |
| `write(stream, start, length)` | Writes bytes of `memory` to stream 1 or 2. |
| `parameter(number)` | Gives a whole number of the command, or -1 after the last one. |
| `run(count)` | Runs `worker` in 1 to 256 threads. Gives the greatest status of the workers. |
| `claim()` | Gives the next whole number, from 0. Two workers never get the same number. |
| `finish(status)` | Stops the program or the worker. |

- Each worker has its own private memories. Only the shared memories are common.
- A worker that fails starts again while the workers still claim numbers. Its status stays in the result.
- A worker that ends with a negative status starts again with new private memories. This also needs a claim since its start. This status is not a failure.
- A trap, such as a bad address or a full stack, gives the status 2, and the reason goes to standard error. If a worker traps, no worker starts after that, and the status of the program is 2. A status that is too large for 32 bits also becomes 2.
- Each thread has a stack of 4 GiB of address space. Linux refuses it if the memory and the swap space together are smaller.
- There is no time limit and no fuel limit. Run only a program that you trust, as you do with a script.
- `wasm-run` operates on Linux, macOS and Windows, on 64-bit ARM and x86 processors. It is an error on other platforms and in a WASI build.
