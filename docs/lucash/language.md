# Lucash language spec (draft)

**Status:** draft for review. Lucash implements the part of this spec that the README examples use: typed function parameters with the `number` check, rest parameters, typed functions without parameters, contracts with `requires` and `ensures`, `const` and `var` with arrays and records, the operators `==`, `!=`, `<`, `<=`, `>`, `>=`, `&&`, `||`, and `!`, `$name` in double quotes, the types `string`, `number`, `boolean`, `T[]`, and `Record<K, V>`, `for (const … of name)`, `filter`, `startsWith`, `.each` blocks, modules with `import` and `export`, the `# typed: strict` and `# typed: strong` levels, and `lsc`. Section 11 lists the open questions.

Lucash is a regular old bash shell with modern progressive typing. This spec defines:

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
4. One language in each file and at the prompt. The `--posix-bash` flag turns the lucash keywords off.
5. At least 95% of the bash compatibility cases pass.

## 2. Progressive typing on plain bash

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
- A call stays a bash call. Each argument is text. The runtime converts each argument to the parameter type (section 5.3). It stops the script with an error if the conversion fails.
- `?` marks an optional parameter. `= value` gives a default value.
- The return type `boolean` is the exit status: 0 is `true`, and each other status is `false`.
- Another return type is the type of the standard output of the function, the value that `$(name args)` gives. The exit status keeps its bash meaning. `lsc` checks a typed declaration whose value is `$(name …)`, for example `local port: number = $(port_of https)`.
- A function without parameters needs a return type, for example `function cleanup(): boolean {`. Without the type, `function cleanup() {` is a bash function.
- A rest parameter `...name: string[]` binds each remaining argument to one element of an array. It is the last parameter. Its type is `string[]`, because each argument is text.
- A function name can have a hyphen after its first character, as in bash: `function deploy-web(host: string) {`. A parameter name is a bash variable name.
- A function without types is a bash function, and its parameters have the type `any`.

### 2.2 Typed variables

```bash
local count: number = 0
declare name: string
readonly limit: number = 10
```

- The forms are `local`, `declare`, `typeset`, and `readonly`, with one name, a type, and an optional `= value`.
- The value is bash text, as in `local count=0`. Bash expands it with the rules of an assignment, so `$(command)` and `"$name"` work, and the text does not split.
- A type after the name attaches to the variable for its life. A `var` with a type gets the same type.
- The runtime checks the first value, and each later assignment to the variable. This includes an element assignment such as `ids[2]=3`, `read`, `mapfile`, `printf -v`, and `name=$(command)`. It converts the text with the rules of section 5.3.
- A value of the wrong type never lands:
  - In a script, the runtime prints `file:line: error: …` and stops the script with status 2.
  - At an interactive prompt, the command fails with status 2, and the variable keeps its old value. If the first value is wrong, the variable is not set.
- `lsc` checks a literal value, in the declaration and in each later assignment to the name. A value with an expansion gets only the runtime check.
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
- **On the command line:** `lucash --strict`, `lucash --strong`, `lsc --level <level>`, or the environment variable `LUCASH_LEVEL`. `--strict` and `--strong` come before the script name or `-c`. After it, they are arguments of the script.

The project, the command line, and the environment each set a floor. A file can set a higher level, but not a lower one. The highest of these levels applies. An unknown level name is an error with status 2.

The floors of `lucash` apply only to script files: the script, a file that `source` reads, and a module that `import` loads. They do not apply to the text of `eval` or of a command substitution. An interactive shell ignores the command line and the environment, so that `LUCASH_LEVEL=strong` cannot stop `~/.bashrc`. It uses the project level, the same as a directive, because the level belongs to the files of the project. The directive of a file applies in each shell. `--posix-bash` turns off the keywords and the gate.

#### 2.4.2 Strict rules

- A function needs a typed signature.
- A new name needs `var`, `const`, or a type on `local`, `declare`, or `typeset`. An assignment to a name that `var` declared is allowed.
- A flag can give the type instead: `-i` (`number`), `-a` and `-A` (arrays, section 2.3), and `-r` (a constant). `readonly`, an indirect name (`-n`), and an environment variable (`export`, `-x`) need no type.
- A typed function uses its parameter names, not `$1` to `$9`, `${N}`, `$@`, or `$*`. `$0` and `$#` are allowed. The code that lucash generates for a signature or a contract is allowed.
- An environment variable gets a type where the file reads it first, for example `const token: string = "$API_TOKEN"` or `local region: string = $REGION`. Later reads need no type. Shell variables such as `HOME`, `PATH`, and `IFS` have types already.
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
- No command name from an expansion, such as `"$cmd" args` or `"$dir/tool"`. A command name with `~` is allowed.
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
- The strict rules are mostly syntax. The strong rules need the flow of types through the program.

### 2.5 Command output and exit status

- Command output is `string`. A typed variable or parameter converts it at runtime (section 5.3).
- A command in a condition has the type `boolean`.
- Section 11 asks about declaration files for external commands, the same idea as `.d.ts` files.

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

- Each clause is on its own line, after the signature and before the body. The `{` of the body is on its own line after the last clause.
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
  - A name that the clause cannot use.
  - `result` in a function without a return type.
  - `status` or `result` in a `requires` clause.
  - A parameter named `status` or `result` in a function with an `ensures` clause.
  - A signature without `{` that has no `{` line after its clauses.
  - A call whose arguments are all literal text, where a `requires` clause is false for these arguments. The error is at the call. `lsc` uses the operator rules of the runtime, and it also knows strings with parameters in them, such as `"$dir/bin"`, and `startsWith`. It skips a clause with another method or with a command substitution.

#### 2.6.4 Limits

- No `ensures` clause runs if the body calls `exit`, or if `set -e` stops the script in the body.
- If an `ensures` clause uses `result` and the return type is not `boolean`, lucash keeps the output of the body until the body returns, and then writes it. The output does not stream. The body still runs in the current shell, so its changes to variables stay.
- In a function with an `ensures` clause, the body runs in a second function named `__lucash_body_NAME`. In the body, `FUNCNAME[0]` is that name, and `BASH_SOURCE`, `BASH_LINENO`, and `caller` have one more frame.
- A declaration file (section 9.6) does not declare contracts. The runtime still checks the contract of an imported function.

## 3. Keywords and entry points

Lucash syntax starts only at these points. All other text is bash.

| Entry point | Form |
|---|---|
| Variable | `var name: type = expression` |
| Constant | `const name: type = expression` |
| Type alias | `type Name = type` (only with `=` as the third word; `type ls` stays the bash builtin) |
| Typed function | `function name(parameters): type { … }` |
| Contract clause | `requires expression` or `ensures expression`, on a line between a typed signature and its `{` (section 2.6) |
| Typed local | `local name: type = expression`, and the same for `declare` and `readonly` |
| Loop over a value | `for (const name of expression) { … }` |
| Condition | `if (expression) { … } else { … }`, `while (expression) { … }` |
| Declared-name statement | A statement that starts with `name.` or `name[`, where `var` or `const` declared `name` |

### 3.1 The declared-name rule

- A statement that starts with `name.` or `name[` is a lucash expression only if `var` or `const` declared `name` in the same file or an enclosing function.
- The rule is lexical. The parser decides it before the script runs.
- Without a declaration, `web.each` is a bash command name.

### 3.2 Blocks and arrow functions

- `x => expression` is an arrow function. Its body is an expression.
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
```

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
| Operators | `+ - * / %`, `== != < <= > >=`, `&& || !`, `??`, `condition ? a : b` |
| Commands | `$(command)` gives `string` |

- Double quotes interpolate `$name` and `${expression}`, as in bash. Single quotes are raw text.
  - A name that is not set gives empty text, and `\$` is a literal `$`, as in bash.
  - An array gives its first element, and a record gives empty text (section 5.1).
  - Lucash implements `${name}`. Other expressions in braces are not implemented yet.
  - `$(command)` in a string runs the command in a subshell and puts its output there, without the last newlines, as in bash. The command ends at its matching `)` by the bash rules, so quotes and a nested `$( … )` in it work: `"$(printf "%s" "$name")"`. A command substitution runs only in the value of a `const` or `var`. In other expressions, such as a contract clause, it is an error.
  - `lsc` reports a value of a `const` or `var` that is not an expression, so a value that the runtime cannot read stops the check, not the run.
- `==` and `!=` never convert types. There is no `===`.
- `<`, `<=`, `>`, and `>=` compare two numbers or two strings. Other pairs are an error.
- `&&`, `||`, and `!` need `boolean` values. Lucash does not change other values into a `boolean`. `&&` and `||` stop after the left side if it decides the value.
- A comparison cannot be the operand of a second comparison: `a < b < c` is an error. Use parentheses to group.
- Built-in methods:
  - Arrays: `length`, `map`, `filter`, `reduce`, `find`, `some`, `every`, `includes`, `join`, `slice`, `sort`, `each`.
  - Strings: `length`, `split`, `trim`, `startsWith`, `endsWith`, `includes`, `toUpperCase`, `toLowerCase`.
  - Records: `keys`, `values`, `entries`.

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

- A nested array or record in a word position becomes JSON text.
- `${x@J}` is new. Bash rejects the `J` operator as a bad substitution, so the form is free.

### 5.2 Environment

`export` of an array or a record exports JSON text.

### 5.3 Conversion of text to a declared type

| Declared type | Accepted text |
|---|---|
| `string` | Any text |
| `number` | A decimal integer or decimal fraction |
| `boolean` | `true`, `false` |
| Literal type | The exact text |
| Array, record | JSON text of the correct shape |
| Union | The first member type that accepts the text |

If no rule accepts the text, the runtime stops the script with an error (section 7).

## 6. Types

- Primitives: `string`, `number`, `boolean`, `null`.
- Literal types: `"web1"`, `8080`, `true`.
- Arrays: `T[]`. Records: `{ key: T; other?: U }` and `Record<K, V>`.
- Unions: `A | B`. Aliases: `type Name = …`.
- Special: `any` (no checks) and `unknown` (checks before use).
- Assignability is structural, as in TypeScript.
- Narrowing:
  - `typeof x == "number"` narrows `x` in the branch where it is true.
  - `x != null` narrows `x` in the branch where it is true.

## 7. Errors

`lsc` is a separate binary, the same as `tsc`. It does not run the script. It prints one line per error and exits with status 1 when it finds an error:

```console
$ lsc check-hosts
check-hosts:6:12: error: argument 2 of `check` must be a number, but "http" is not a number
```

A runtime boundary error prints the same format to stderr and stops the script. The exit status is an open question (section 11).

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

These forms are bash syntax errors, so they cost nothing: `for (… of …) {`, `if (…) {`, `while (…) {`, `function f(…) {` on one line, and `${x@J}`.

## 9. Modules and namespaces (proposal)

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
- `import * as name from "path"` binds a namespace. `name.function args` calls a function of the module, and `name.value` reads a value in an expression.
- `import "path"` loads a module for its aliases, variables, and environment, and binds no names. The path starts with `./` or `../` and ends with `.lsh`.
- A path that starts with `./` or `../` is relative to the real path of the importing file. A symlink to the file does not change where its modules are.
- Lucash loads each module once per shell, even when several files import it.

### 9.3 Scope rules

- The top-level functions and variables of a module live in the namespace of the module, not in the global scope.
- Code in a module looks up a name in this order: its own names, its imports, then the global scope (builtins, the environment, and commands on `PATH`).
- A module function that calls `log` gets the `log` of its own module, even when the caller defines another `log`.
- `source` runs a file in the current scope, as in bash. Thus an import in a file that `source` reads also binds its names for the file that sources it, and so on up to a module, a function, or a script that runs.
- An import in a startup file of an interactive shell, such as `~/.lucashrc`, binds its names for the prompt. Each name becomes a global function, so `type`, `declare -f`, and completion know it.
- A file that never uses `import` sees no change.

### 9.4 Implementation options

| Option | How | Cost |
|---|---|---|
| Rename names in the translator | Private names become `__lucash_<module>__<name>`, and the translator rewrites each reference. | No brush change. It fails for names that are built at runtime: `"$command"`, `eval`, `${!name}`, `declare -f name`. |
| Namespaces in the runtime (recommended) | Each function records its module. Function and variable lookup checks that module first. | It works with names that are built at runtime. It needs glue in the function lookup and the variable environment of brush-core. |

The recommendation is the runtime option. Bash code often builds names at runtime, and a namespace that breaks under `eval` would cause the same hard-to-debug side effects that modules must remove.

### 9.5 Compatibility cost

| Bash form | Bash meaning | Lucash meaning | Risk |
|---|---|---|---|
| `import … from "…"` | A command named `import` with `from` as an argument | A module import | Low: only lines with `from`. ImageMagick's `import screenshot.png` stays a command. |
| `import "./name.lsh"` | A command named `import` with one argument | A module import with no names | Low: only a quoted `./` or `../` path that ends with `.lsh` |
| `export function f(…) {` | A syntax error | An exported function | None |
| `export const name = value` | An error: `=` is not a valid identifier | An exported constant | None |

### 9.6 Declaration files

A declaration file gives the types of the exports of a module, the same as a `.d.ts` file in TypeScript. The declaration file of `hosts.lsh` is `hosts.d.lsh`, in the same folder.

```bash
# The exports of hosts.lsh
export function check(host: string, port: number): boolean
export const port: number
```

- Each line is blank, a comment, `export function name(parameters): type` without a body, `export const name: type`, or `export var name: type`.
- `lsc hosts.d.lsh` checks that each line is a declaration, that `hosts.lsh` exports each declared name, and that each declared function has the same parameter types as in the module.
- A strong file can import a module that is not strict or strong, if the module has a declaration file without errors.
- `lsc` checks the arguments of each call to an imported function with the signature in the module, also after `as` and `import * as`. A declaration file agrees with its module, so the signatures are the same.
- The runtime does not read declaration files.

## 10. Packages and lv (proposal)

Bash has no package manager of its own, for three reasons: scripts are single files, operating system package managers own the tools, and sourced libraries collide in one global scope. Lucash answers each reason:

- Single files stay first-class: a script names its dependencies in its imports, and `lucash` fetches them on the first run.
- `lv` manages lucash libraries only. Tools stay with Homebrew, apt, or mise.
- Each package is a module with its own namespace (section 9).

### 10.1 One binary, three names

| Command | Meaning |
|---|---|
| `lucash script.lsh`, or a `#!/usr/bin/env lucash` shebang | Resolve the imports of the script, then run it. |
| `lv run script.lsh` | Exactly the same as `lucash script.lsh`. |
| `lv add`, `lv remove`, `lv lock`, `lv sync`, `lv vendor` | Manage the packages of a project. |
| `lv tool install name` | Install a command that a package provides. |
| `lv lucash install version` | Install a lucash version. |
| `lvx name args` | Run a command from a package without an install. |

- `lv` and `lvx` are names of the `lucash` binary. The binary reads the name that started it, the same way busybox does.
- `lucash add` cannot be a package command: in bash, `bash add` runs the script file named `add`, and lucash keeps that meaning.

### 10.2 Import specifiers

```bash
import { retry } from "gh:acme/retry@^1"
import * as log from "git:repo.example.com/team/log@~2.1"
import { parse } from "./lib/parse.lsh"
needs jq ">=1.7"
```

| Specifier | Source |
|---|---|
| `./path`, `../path` | A file, relative to the importing file |
| `gh:owner/repo@range` | A git tag of `github.com/owner/repo` that matches the semver range, through the module proxy |
| `git:host/path@range` | A git tag on any other host |

- Publishing is a git tag, for example `v1.4.0`. There are no accounts and no publish API.
- `needs command range` states a command that the script needs. Before the run, lucash checks that the command exists in a matching version, and it stops with an install hint if not. Lucash does not install commands.
- A package cannot run code when it is installed. It holds only lucash modules and type declarations.

### 10.3 Cache and lockfile

- The global cache keeps each fetched version once, by content hash. A cached version never needs the network again.
- `lucash.lock` records each resolved version with its sha256 hash. When a lockfile exists, lucash uses the locked versions and stops if a hash differs.
- `lv vendor` copies the locked packages into the project.
- `--offline`, or `LUCASH_OFFLINE=1`, stops all network access.
- `lsc` resolves imports from the same cache and checks types across packages.

### 10.4 Module proxy (phase 1)

The proxy keeps each published version available, even after its author moves a tag or deletes the repository.

| Request | Response |
|---|---|
| `GET /gh/owner/repo/@v/list` | The known versions |
| `GET /gh/owner/repo/@v/v1.4.0.info` | The version, its commit, and the time of the first fetch |
| `GET /gh/owner/repo/@v/v1.4.0.tar` | The archive of that version |

- On the first request for a version, the proxy fetches the tag from the git host, stores the archive, and never changes it after that.
- `gh:` specifiers use the proxy by default. `LUCASH_PROXY=direct` fetches from the git host, and `LUCASH_PRIVATE=host/path/*` lists private sources that never go through the proxy.

### 10.5 Checksum log (phase 1)

The checksum log makes sure that each user sees the same content for each version.

- The log is append-only. Each record holds a module, a version, and the sha256 hash of its archive.
- The log signs its current state, its tree head, with an Ed25519 key. `lv` verifies the signature, checks that each new tree head extends the earlier one, and checks each hash that it fetches against the log.
- A hash that differs from the log stops the fetch, even when the proxy is off.
- `LUCASH_SUMDB=off` turns the check off, for private sources only.

### 10.6 Phases

1. Phase 1: namespaces in the runtime and local imports (section 9), then `gh:` and `git:` specifiers, the cache, `lucash.lock`, the module proxy, and the checksum log.
2. Phase 2: `needs`, and type declarations for commands that `lsc` reads.
3. Phase 3: search over the proxy's index, yanking, and `lv lucash install`.

## 11. Open questions

1. **Return values.** Decided: a typed function returns its standard output, and `boolean` is the exit status (section 2.1). A `return expression` statement would break the bash meaning of `return`.
2. **Modules.** Section 9 proposes `import` and `export` with namespaces in the runtime. Is that the right design?
3. **Configuration.** Is `lucash.toml` the right name? Section 2.4.1 sets the directive form `# typed: <level>`.
4. **Method names.** TypeScript names (`toUpperCase`), Ruby names (`upcase`), or both?
5. **Command declarations.** Section 9.6 adds declaration files for modules. Should declaration files also give types to external commands, such as `curl` or `jq`?
6. **Numbers.** Bash arithmetic is integer only. Do `number` values allow fractions everywhere, and what does `$(( ))` do with a fraction?
7. **Exit status.** Which exit status does a runtime type error use?
8. **Proxy hosting.** Which domain serves the module proxy and the checksum log, and does their code live in this repo or in `cf-services`?
