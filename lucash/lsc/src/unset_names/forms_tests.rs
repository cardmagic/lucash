#![expect(
    clippy::literal_string_with_formatting_args,
    reason = "the tests hold bash, where `${name:?}` is an expansion"
)]

use std::{fs, path::Path};

use crate::{Level, Script, check, check_script};

/// Returns only the errors of the rule for names that are not set, in a
/// strong file.
fn unset(body: &str) -> Vec<String> {
    check("deploy.lsh", &format!("# typed: strong\n{body}"))
        .iter()
        .map(ToString::to_string)
        .filter(|message| message.contains("is not set in this file"))
        .collect()
}

fn none() -> Vec<String> {
    Vec::new()
}

#[test]
fn assignments_and_declaration_commands_set_names() {
    let source = "first=1\nsecond+=x\nfunction scan(): boolean {\n  local -a files\n  local one=1\n  echo \"$first $second ${files[@]} $one\"\n}\ndeclare plain\ntypeset typed=1\nreadonly fixed=1\nexport shared\necho \"$plain $typed $fixed $shared\"\n";

    assert_eq!(unset(source), none());
}

#[test]
fn lucash_declarations_and_parameters_set_names() {
    let source = "const label: string = \"x\"\nvar total: number = 1\nfunction greet(name: string, port: number = 80): boolean {\n  echo \"$name $port $label $total\"\n}\nconst hosts: string[] = [\"web1\"]\nfor (const host of hosts) {\n  echo \"$host\"\n}\nhosts.each { |item|\n  echo \"$item\"\n}\n";

    assert_eq!(unset(source), none());
}

#[test]
fn commands_that_read_input_set_names() {
    let source = "read -r line\nread -r -p \"Name: \" who\nmapfile -t lines\nreadarray rows\nmapfile\nfor host in web1 web2; do\n  echo \"$host\"\ndone\ngetopts \"ab\" option\nprintf -v stamp '%s' now\necho \"$line $who ${lines[0]} ${rows[0]} ${MAPFILE[0]} $option $stamp\"\n";

    assert_eq!(unset(source), none());
}

#[test]
fn an_assignment_in_an_expansion_or_arithmetic_sets_a_name() {
    let source = ": \"${region:=west}\" \"${zone=a}\"\n(( total = 1 ))\nlet \"count = 2\"\nfor (( index = 0; index < 2; index++ )); do\n  echo \"$index\"\ndone\necho \"$region $zone $total $count\"\n";

    assert_eq!(unset(source), none());
}

#[test]
fn a_read_that_handles_an_unset_name_declares_it() {
    let source = "echo \"${one:-x} ${two-x} ${three:?x} ${four?x} ${five:+x} ${six+x}\"\nif [[ -v seven ]]; then\n  echo \"$seven\"\nfi\nif [ -v eight ]; then\n  echo \"$eight\"\nfi\necho \"$one $two $three $four $five $six\"\n";

    assert_eq!(unset(source), none());
}

#[test]
fn special_parameters_and_an_indirect_read_of_a_set_reference_are_allowed() {
    let source = "echo \"$1 $# $@ $* $? $$ $! $- $0 ${10}\"\nread -r ref\necho \"${!ref}\"\nconst first: string = \"$1 ${2}\"\n";

    assert_eq!(unset(source), none());
}

#[test]
fn shell_and_login_variables_are_allowed() {
    let source = "echo \"$HOME $PATH $PWD $OLDPWD $IFS $RANDOM $SECONDS $LINENO $PPID $UID $EUID\"\necho \"$HOSTNAME $HOSTTYPE $OSTYPE $MACHTYPE $SHELL $SHLVL $USER $LOGNAME $TERM $LANG\"\necho \"$LC_ALL $LC_CTYPE $LC_MONETARY $LC_PAPER $TZ $TMPDIR $EDITOR $VISUAL $PAGER\"\necho \"$PS1 $PS2 $PS3 $PS4 $OPTARG $OPTIND $OPTERR $REPLY ${PIPESTATUS[0]}\"\necho \"${FUNCNAME[0]} ${BASH_SOURCE[0]} ${BASH_LINENO[0]} ${BASH_REMATCH[0]} $BASH_VERSION\"\necho \"$BASHPID $COLUMNS $LINES $HISTFILE $BRUSH_VERSION $_\"\n";

    assert_eq!(unset(source), none());
}

#[test]
fn a_name_set_in_another_function_is_set() {
    let source = "function load(): boolean {\n  zone=west\n}\nfunction show(): boolean {\n  echo \"$zone\"\n}\n";

    assert_eq!(unset(source), none());
}

#[test]
fn each_read_of_a_name_that_is_not_set_is_an_error() {
    let source = "cat <<< \"$one\"\n[[ $two == x ]]\ncase \"$three\" in\n  *) echo \"${#four} ${five[0]} ${six[@]} ${seven%x} ${!eight[@]}\" ;;\nesac\necho x > \"$nine\"\nfor item in \"$ten\"; do\n  echo \"$item\"\ndone\n";

    let names: Vec<String> = unset(source)
        .iter()
        .filter_map(|message| message.split('`').nth(1).map(str::to_owned))
        .collect();

    assert_eq!(
        names,
        [
            "$one", "$two", "$three", "$four", "$five", "$six", "$seven", "$eight", "$nine", "$ten"
        ]
    );
}

#[test]
fn a_name_in_a_command_of_a_template_is_a_read() {
    assert_eq!(
        unset("const up: string = \"$(ping -c 1 \"$target\")\"\n"),
        [
            "deploy.lsh:2:34: error: `$target` is not set in this file; read an input from the environment with `${target:?}` or `${target:-default}`"
        ]
    );
}

#[test]
fn a_read_inside_an_expansion_or_a_substitution_is_a_read() {
    let source = "read -r name\necho \"${name:-$one} ${name/$two/x} ${name:$three:2} ${name[$four]}\"\necho \"`echo \"$five\"`\"\ncat <<EOF\n$(echo \"$six\") ${seven}\nEOF\nlet \"total = eight + 1\"\n";

    let names: Vec<String> = unset(source)
        .iter()
        .filter_map(|message| message.split('`').nth(1).map(str::to_owned))
        .collect();

    assert_eq!(
        names,
        [
            "$one", "$two", "$three", "$four", "$five", "$six", "$seven", "eight"
        ]
    );
}

#[test]
fn a_bare_name_in_a_condition_shows_without_a_dollar() {
    assert_eq!(
        unset("if (ready) {\n  echo up\n}\n"),
        [
            "deploy.lsh:2:5: error: `ready` is not set in this file; read an input from the environment with `${ready:?}` or `${ready:-default}`"
        ]
    );
}

fn strong_in(directory: &Path, source: &str) -> Vec<String> {
    let path = directory.join("main.lsh");
    let text = format!("# typed: strong\n{source}");
    check_script(&Script {
        name: "main.lsh",
        path: &path,
        source: &text,
        floor: Level::Off,
        packages: crate::Mode::ReadOnly,
    })
    .iter()
    .map(ToString::to_string)
    .collect()
}

const MODULE: &str = "# typed: strong\nexport const port: number = 80\nregion=west\nexport function check(host: string): boolean {\n  echo \"$host\"\n}\n";

#[test]
fn an_import_sets_its_names_and_the_names_of_its_module() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("lib.lsh"), MODULE).unwrap();
    let source = "import { check as probe, port } from \"./lib.lsh\"\nimport * as lib from \"./lib.lsh\"\nimport \"./lib.lsh\"\necho \"$port $region\"\nprobe web1\nconst all: number = lib.port\necho \"$all\"\n";

    assert_eq!(strong_in(directory.path(), source), none());
}

#[test]
fn a_typo_of_a_name_of_a_module_is_an_error() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(directory.path().join("lib.lsh"), MODULE).unwrap();

    assert_eq!(
        strong_in(directory.path(), "import \"./lib.lsh\"\necho \"$regino\"\n"),
        ["main.lsh:3:7: error: `$regino` is not set in this file; did you mean `$region`?"]
    );
}

#[test]
fn a_module_that_a_module_imports_also_sets_names() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("lib.lsh"),
        "# typed: strong\nimport \"./state.lsh\"\nimport \"./lib.lsh\"\n",
    )
    .unwrap();
    fs::write(
        directory.path().join("state.lsh"),
        "# typed: strong\nvar output: string = \"\"\n",
    )
    .unwrap();

    assert_eq!(
        strong_in(
            directory.path(),
            "import \"./lib.lsh\"\nimport \"std:cli\"\necho \"$output\"\n"
        ),
        none()
    );
}

#[test]
fn a_module_with_source_hides_its_names_so_no_read_is_an_error() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("lib.lsh"),
        "# typed: strict\nsource ./settings.sh\n",
    )
    .unwrap();

    assert_eq!(
        strong_in(directory.path(), "import \"./lib.lsh\"\necho \"$region\"\n"),
        none()
    );
}

#[test]
fn a_missing_module_hides_its_names_so_no_read_is_an_error() {
    let directory = tempfile::tempdir().unwrap();

    assert_eq!(
        strong_in(directory.path(), "import \"./lib.lsh\"\necho \"$region\"\n")
            .into_iter()
            .filter(|message| message.contains("is not set"))
            .collect::<Vec<_>>(),
        none()
    );
}

#[test]
fn a_declaration_file_sets_no_names() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("tools.d.lsh"),
        "declare command deploy(host: string): boolean\n",
    )
    .unwrap();

    assert_eq!(
        strong_in(
            directory.path(),
            "import \"./tools.d.lsh\"\necho \"$deploy\"\n"
        )
        .into_iter()
        .filter(|message| message.contains("is not set"))
        .collect::<Vec<_>>(),
        [
            "main.lsh:3:7: error: `$deploy` is not set in this file; read an input from the environment with `${deploy:?}` or `${deploy:-default}`"
        ]
    );
}

#[test]
fn a_typed_read_of_an_environment_variable_in_a_module_declares_it() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("lib.lsh"),
        "# typed: strong\nconst token: string = \"$API_TOKEN\"\n",
    )
    .unwrap();

    assert_eq!(
        strong_in(
            directory.path(),
            "import \"./lib.lsh\"\necho \"$API_TOKEN\"\n"
        )
        .into_iter()
        .filter(|message| message.contains("is not set"))
        .collect::<Vec<_>>(),
        none()
    );
}

#[test]
fn lastpipe_in_a_module_counts_for_the_file_that_imports_it() {
    let directory = tempfile::tempdir().unwrap();
    fs::write(
        directory.path().join("lib.lsh"),
        "# typed: strong\nshopt -s lastpipe\n",
    )
    .unwrap();

    assert_eq!(
        strong_in(
            directory.path(),
            "import \"./lib.lsh\"\nprintf 'a\\n' | read -r first\necho \"$first\"\n"
        ),
        none()
    );
}
