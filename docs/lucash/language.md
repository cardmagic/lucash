# Lucash language spec (draft)

**Status:** draft for review. Lucash implements the part of this spec that the README examples use: typed function parameters with the `number` check, rest parameters, typed functions without parameters, contracts with `requires` and `ensures`, `const` and `var` with arrays and records, the operators `==`, `!=`, `<`, `<=`, `>`, `>=`, `&&`, `||`, and `!`, `$name` in double quotes, the types `string`, `number`, `boolean`, `T[]`, and `Record<K, V>`, `for (const … of name)`, `filter`, `startsWith`, `.each` blocks, modules with `import` and `export`, the `# typed: strict` and `# typed: strong` levels, `lsc`, and the package client of section 10: `gh:` and `git:` imports, the module proxy and the checksum log, the cache, `lucash.lock`, `--offline`, `lv`, and `lvx`. Section 11 lists the open questions.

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
  - A parameter type can be each type of section 6, for example `"build" | "deploy"`, `(string | number)[]`, or `{ host: string; port: number }`.
  - A type that takes each text, such as `string`, `any`, `unknown`, or a union with `string`, gets no check.
  - The parameter holds the converted value. Thus `hosts: string[]` with the argument `'["web1", "db1"]'` binds an indexed array with two elements.
  - In a function with an `ensures` clause, the body function converts the parameters again, so the body sees the same values.
- `?` marks an optional parameter: `verbose?: boolean`. Without its argument, the parameter is empty text and gets no check. With its argument, the argument gets the check. An optional parameter cannot also have a default value.
- `= value` gives a default value. The default value is bash text, and it gets the check when a call omits the argument.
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
- The first value takes its converted form. For example, `local hosts: string[] = "$(jq -c .hosts deploy.json)"` makes `hosts` an indexed array.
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

| Declared type | Accepted text | Value |
|---|---|---|
| `string` | Any text | The text |
| `number` | A decimal integer or decimal fraction, with an optional sign | The number |
| `boolean` | `true`, `false` | The boolean |
| `null` | Empty text, and the text `null` | `null` |
| Literal type | The exact text: `8080` takes `8080`, but not `08080` | The literal value |
| Array, record, object type | JSON text of the correct shape | The JSON value |
| Union | The text that the first member type accepts | The value of that member |
| `any`, `unknown` | Any text | The text |

If no rule accepts the text, the runtime stops the script with an error (section 7).

- A JSON value keeps its JSON type. Thus `["1"]` is not a `number[]`, because `"1"` is a JSON string.
- The text `null` converts to `null`, because `jq` prints `null` for a field that does not exist.
- A bash value that is not text converts part by part. Each element of an indexed array and each value of an associative array converts as text. An empty indexed array is `null`.
- A typed parameter (section 2.1) and the first value of a typed variable (section 2.2) take the converted value:
  - JSON text for an array becomes an indexed array, and JSON text for a record or an object becomes an associative array. Thus `"${hosts[@]}"` gives one word for each element.
  - `null` becomes empty text.
  - A nested array or record stays JSON text, because a bash array holds only text.
  - Each other value keeps its text.
- A later assignment to a typed variable gets the check, but it keeps the bash rules. For example, `name=value` on an indexed array sets element 0.
- The error names the part that does not convert: `"web1" is not JSON text`, `the element "x" is not a number`, ``the field `port` is missing``, or `the key "web3" is not "web1" | "db1"`.

## 6. Types

| Form | Meaning |
|---|---|
| `string`, `number`, `boolean` | Text, a number, or `true` and `false` |
| `null` | No value |
| `"web1"`, `'web1'`, `8080`, `true` | A literal type: one exact value |
| `T[]` | An array whose elements all have the type `T` |
| `Record<K, V>` | A record whose keys have the type `K` and whose values have the type `V` |
| `{ host: string; port?: number }` | An object type: a record with these fields |
| `A \| B` | A union: a value of `A` or a value of `B` |
| `(A \| B)[]` | Parentheses group a type. |
| `Name` | A type alias: `type Name = …` |
| `any` | Each value, with no checks |
| `unknown` | Each value. A use of the value needs a check first. |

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
  - `T[]` goes to `U[]` if `T` goes to `U`. The keys and the values of a record compare the same way.
  - An object type goes to another object type if it has each field that the other needs, with a type that goes to the type of that field. An optional field cannot go to a field that is not optional. An object type goes to `Record<K, V>` if the type of each field goes to `V`.
- `lsc` checks the value of each `const` or `var` with a type: the type of the value must go to the declared type. ``var v: string | number = 3`` then ``const s: string = v`` is an error.
- The type of an expression:
  - A literal has its literal type. A string with `$name` in it is a `string`.
  - An array literal has the union of the types of its elements, and `[]` is `any[]`. A record literal is an object type. A literal in an array or a record becomes its primitive type.
  - A comparison, `&&`, `||`, and `!` give a `boolean`.
  - `filter`, `slice`, and `sort` keep the type of the array. `startsWith`, `endsWith`, `includes`, `some`, and `every` give a `boolean`. `join`, `trim`, `toUpperCase`, and `toLowerCase` give a `string`. `split` and `keys` give a `string[]`.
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
- The name is a bash variable name. It cannot be the name of a built-in type: `string`, `number`, `boolean`, `null`, `any`, `unknown`, `true`, `false`, or `Record`.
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

A runtime boundary error prints the same format to stderr and stops the script. The exit status is an open question (section 11).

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
- `import * as name from "path"` binds a namespace. `name.function args` calls a function of the module, and `name.value` reads a value in an expression.
- `import "path"` loads a module for its aliases, variables, and environment, and binds no names. The path starts with `./` or `../` and ends with `.lsh`, or it is a `gh:` or `git:` package specifier (section 10.2).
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
| `import "./name.lsh"`, `import "gh:owner/repo@^1"` | A command named `import` with one argument | A module import with no names | Low: only a quoted `./` or `../` path that ends with `.lsh`, or a quoted `gh:` or `git:` specifier |
| `export function f(…) {` | A syntax error | An exported function | None |
| `export const name = value` | An error: `=` is not a valid identifier | An exported constant | None |

### 9.6 Declaration files

A declaration file gives the types of the exports of a module, the same as a `.d.ts` file in TypeScript. The declaration file of `hosts.lsh` is `hosts.d.lsh`, in the same folder.

```bash
# The exports of hosts.lsh
export type Port = number
export function check(host: string, port: Port): boolean
export const port: Port
```

- Each line is blank, a comment, `export function name(parameters): type` without a body, `export const name: type`, `export var name: type`, or `export type Name = type`.
- A type in a declaration file can use the aliases that the file declares with `export type`. Each other alias name makes the line an error.
- `lsc hosts.d.lsh` checks these items:
  - Each line is a declaration.
  - `hosts.lsh` exports each declared name.
  - Each declared alias is an alias of the module, with the same type.
  - Each declared function has the same parameter types as in the module.
- `lsc` compares the types after it resolves the aliases of each file. Thus `port: Port` in the declaration file agrees with `port: number` in the module.
- A strong file can import a module that is not strict or strong, if the module has a declaration file without errors.
- `lsc` checks the arguments of each call to an imported function with the signature in the module, also after `as` and `import * as`. A declaration file agrees with its module, so the signatures are the same.
- The runtime does not read declaration files.

## 10. Packages and lv

Bash has no package manager of its own, for three reasons: scripts are single files, operating system package managers own the tools, and sourced libraries collide in one global scope. Lucash answers each reason:

- Single files stay first-class: a script names its dependencies in its imports, and `lucash` fetches them on the first run.
- `lv` manages lucash libraries only. Tools stay with Homebrew, apt, or mise.
- Each package is a module with its own namespace (section 9).

Lucash implements the client of phase 1 (section 10.6): `gh:` and `git:` specifiers, the module proxy and the checksum log, the cache, `lucash.lock`, `--offline`, and the `lv` and `lvx` commands.

### 10.1 One binary, three names

| Command | Meaning |
|---|---|
| `lucash script.lsh`, or a `#!/usr/bin/env lucash` shebang | Resolve the imports of the script, then run it. |
| `lv run script.lsh` | Exactly the same as `lucash script.lsh`. |
| `lv add`, `lv remove`, `lv lock`, `lv sync`, `lv vendor` | Manage the packages of a project (section 10.7). |
| `lv tool install name` | Install a command that a package provides. |
| `lv lucash install version` | Install a lucash version. Phase 3: today it is an error. |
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

- Publishing is a git tag, for example `v1.4.0`. There are no accounts and no publish API.
- Each part of the owner, the repository, the host, and the path has only letters, digits, `.`, `-`, and `_`. A host can also have `:` and a port. A part cannot be `.` or `..`.
- `@RANGE` is optional. Without it, the specifier takes each version.
- A path after the range names one file of the package, for example `@^1/lib/backoff.lsh`. Its parts follow the same rule. Without a path, the module is the file that `main` in the `[package]` table of the `lucash.toml` of the package names, else `mod.lsh`.
- `import "gh:…"` and `import "git:…"` without names load the module and bind no names, the same as `import "./name.lsh"`.
- An import names a package by its full specifier. A name from `[dependencies]` (section 10.7) is not a specifier.
- Lucash runs the `git` command for each fetch from a git host. Thus the settings of git apply, for example `url.<base>.insteadOf` for SSH, and credential helpers. Lucash sets `GIT_TERMINAL_PROMPT=0`, so a fetch never waits for a password.
- `needs command range` states a command that the script needs. Before the run, lucash checks that the command exists in a matching version, and it stops with an install hint if not. Lucash does not install commands. `needs` is phase 2, and lucash does not implement it yet.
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

### 10.3 Cache and lockfile

#### 10.3.1 The cache

The global cache keeps each fetched version once, in a folder named by its hash. A cached version never needs the network again.

- The cache folder is `$LUCASH_CACHE`, else `$XDG_CACHE_HOME/lucash`, else `~/.cache/lucash`.
- `packages/sha256-<hex>/` holds the files of one version. The folder gets this name only after its files are complete and their hash is correct, through a rename. Thus a folder never holds half of a version.
- `index/<host>/<path>/<version>.toml` records the `version`, `tag`, `commit`, and `hash` of each cached version, so lucash can find a cached version without the network.
- A fetch puts the files of the tag in `staging/`: a shallow clone from git, or the tar archive of the proxy without its top folder. Lucash then copies only the regular files. It does not copy the `.git` folder, symlinks, or other special files, so a package cannot point outside its folder.
- `sum/<host of the log>/latest` keeps the newest head of the checksum log that lucash verified (section 10.5).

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
   1. The vendored copy `lucash_modules/<host>/<path>@<version>` in the project folder, if it exists. Lucash does not check the hash of a vendored copy, so a project can patch it.
   2. Else the copy in the cache.
   3. Else lucash fetches the locked tag. If its hash differs from the lockfile, the import stops with both hashes.
2. If the lockfile does not have the specifier, lucash asks the network for the highest tag that matches the range. It fetches the tag if the cache does not have it, and it adds the version to the lockfile.
3. Without a lockfile, lucash takes the highest version in the cache that matches the range. Only if the cache has none does it ask the network. Thus a second run of a single script needs no network.

- `--offline` before the script name, or `LUCASH_OFFLINE` with a value other than empty text or `0`, turns off the network. Only the cache can then answer, and an import that it cannot answer stops with the hint to run `lv sync` while online. After the script name, `--offline` is an argument of the script.
- An error prints `file:line: error: cannot import "<specifier>": <reason>` and stops a script with status 2, the same as the other runtime errors. At an interactive prompt, the import returns status 2.
- Each `gh:` version that comes into the cache gets a lookup in the checksum log before it gets its folder (section 10.5).
- The runtime reads its settings (section 10.8) from shell variables, so a script can set them before its imports.

#### 10.3.5 lsc and the gate

- `lsc` resolves the same specifiers from the lockfile and the cache only. It never uses the network, and it never writes a file. A package that is not in the cache is an error at the import, at each level except `off`. The error says to run `lv sync`.
- `lsc` checks each call to a function of a package with the signature in the package, the same as for a relative module. The strong rule for imports (section 2.4.3) applies to a package module too.
- The gate of `lucash` checks a strict or strong file before the file runs, so it resolves the packages of the file first. It uses the network as the runtime does, unless lucash is offline.

### 10.4 Module proxy

The proxy keeps each published version of a `gh:` package available, even after its author moves a tag or deletes the repository. It runs as a Cloudflare Worker at `https://proxy.lucash.org`. The owner and the repository are in lowercase.

| Request | Response |
|---|---|
| `GET /gh/owner/repo/@v/list` | One `vX.Y.Z` per line, sorted. 404 for a repository that the proxy does not know. |
| `GET /gh/owner/repo/@v/v1.4.0.info` | JSON: `Version`, `Commit`, and `Time`, the time of the first fetch |
| `GET /gh/owner/repo/@v/v1.4.0.tar` | A plain tar archive with one top folder, `repo-<commit>/` |

- On the first request for a version, the proxy fetches the tag from the git host, stores the archive, and never changes it after that.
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
2. Phase 2: `needs`, and type declarations for commands that `lsc` reads.
3. Phase 3: search over the proxy's index, yanking, and `lv lucash install`.

### 10.7 lucash.toml and the commands of lv

A package and a project use the same `lucash.toml`:

```toml
[package]
main = "lib/retry.lsh"

[bin]
retry = "bin/retry.lsh"

[dependencies]
log = "gh:acme/log@^2"
deploy = "git:repo.example.com/team/deploy@~1.4"

[types]
level = "strict"
```

- `main` in `[package]` names the module of a package. The default is `mod.lsh`.
- `[bin]` names the commands of a package. Each key is a plain command name, and each value is the path of a lucash script in the package.
- `[dependencies]` maps a name to a package specifier. The name of a package is the last part of its path, without `.git`. A package lists the packages that it imports here, so that `lv lock` finds them.
- A path in `main` or `[bin]` must stay in the package.

| Command | What it does |
|---|---|
| `lv add SPECIFIER` | Resolves the package, then adds `name = "SPECIFIER"` to `[dependencies]` and locks it. A specifier without a range gets `^` and the newest version, for example `gh:acme/retry@^1.4.0`. Without a `lucash.toml` in the current folder or a parent folder, `lv add` makes one in the current folder. It keeps each other line of the file. |
| `lv remove NAME` | Removes the dependency and its lockfile entry. The other entries stay, because an import can use them. |
| `lv lock` | Locks each dependency, and each dependency in the `lucash.toml` of a locked package. A locked version stays. It prints `specifier = version` for each package. |
| `lv sync` | Locks, then puts each package of the lockfile in the cache, and checks each hash. After `lv sync`, an offline run works. |
| `lv vendor` | Syncs, then copies each locked package from the cache into `lucash_modules/<host>/<path>@<version>` in the project folder. Resolution takes the vendored copy first. |
| `lv tool install SPECIFIER\|NAME` | Resolves the newest version that matches, fetches the dependencies of the package into the cache, and writes one launcher per `[bin]` command into the folder for commands (section 10.8). A launcher is a `sh` script that runs the command file with the real path of the `lucash` binary. `lv` replaces its own launchers, but never another file. Windows cannot run a `sh` launcher, so use `lvx` there. |
| `lvx SPECIFIER\|NAME [ARGUMENT...]` | Runs a command without an install: the file after the range, else the `[bin]` command with the name of the package, else the only command. It uses the lockfile of the project of the current folder, and it runs `lucash FILE ARGUMENT...`. |

A NAME is the name of a dependency in the `lucash.toml` of the current folder or a parent folder.

### 10.8 Settings

| Variable | Meaning | Default |
|---|---|---|
| `LUCASH_CACHE` | The cache folder | `$XDG_CACHE_HOME/lucash`, else `~/.cache/lucash` |
| `LUCASH_OFFLINE` | Any value other than empty text or `0` turns off the network. `--offline` does the same. | Online |
| `LUCASH_GIT_MIRROR` | The base of a git mirror. Lucash fetches `HOST/PATH` from `<base>/HOST/PATH` instead of `https://HOST/PATH`. A base without `://` is an absolute folder. Tests and private mirrors use it. | The host |
| `LUCASH_BIN` | The folder for the commands of `lv tool install` | `~/.local/bin` |
| `LUCASH_PROXY` | The module proxy for `gh:` packages. `direct` fetches with git. | `https://proxy.lucash.org` |
| `LUCASH_PRIVATE` | Globs of private sources over `host/path`, with commas between them. A private source never uses the proxy or the log. | None |
| `LUCASH_SUMDB` | The checksum log. `off` turns the check off. | `https://sum.lucash.org` |
| `LUCASH_SUMDB_KEY` | The public key of the log: the raw 32 bytes of an Ed25519 key, in base64 | The key of `sum.lucash.org` |

The runtime reads these settings from shell variables. `lsc`, the gate, `lv`, and `lvx` read the environment of the process.

## 11. Open questions

1. **Return values.** Decided: a typed function returns its standard output, and `boolean` is the exit status (section 2.1). A `return expression` statement would break the bash meaning of `return`.
2. **Modules.** Section 9 proposes `import` and `export` with namespaces in the runtime. Is that the right design?
3. **Configuration.** Is `lucash.toml` the right name? Section 2.4.1 sets the directive form `# typed: <level>`.
4. **Method names.** TypeScript names (`toUpperCase`), Ruby names (`upcase`), or both?
5. **Command declarations.** Section 9.6 adds declaration files for modules. Should declaration files also give types to external commands, such as `curl` or `jq`?
6. **Numbers.** Bash arithmetic is integer only. Do `number` values allow fractions everywhere, and what does `$(( ))` do with a fraction?
7. **Exit status.** Which exit status does a runtime type error use?
8. **Proxy hosting.** Decided: the module proxy and the checksum log run as Cloudflare Workers at `proxy.lucash.org` and `sum.lucash.org` (sections 10.4 and 10.5), and their code lives in `cf-services`.
