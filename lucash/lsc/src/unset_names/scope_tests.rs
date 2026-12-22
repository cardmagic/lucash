#![expect(
    clippy::literal_string_with_formatting_args,
    reason = "the tests hold bash, where `${name:?}` is an expansion"
)]

use crate::check;

fn at(level: &str, body: &str) -> Vec<String> {
    check("deploy.lsh", &format!("# typed: {level}\n{body}"))
        .iter()
        .map(ToString::to_string)
        .filter(|message| message.contains("is not set in this file"))
        .collect()
}

fn names(level: &str, body: &str) -> Vec<String> {
    at(level, body)
        .iter()
        .filter_map(|message| message.split('`').nth(1).map(str::to_owned))
        .collect()
}

#[test]
fn a_read_in_an_unquoted_heredoc_is_an_error_at_strong() {
    assert_eq!(
        at("strong", "cat <<EOF\nhost: $hots\nEOF\n"),
        [
            "deploy.lsh:3:7: error: `$hots` is not set in this file; read an input from the environment with `${hots:?}` or `${hots:-default}`"
        ]
    );
}

#[test]
fn a_set_in_a_subshell_counts_only_in_that_subshell() {
    let source = "( inner=1; echo \"$inner\" )\nresult=\"$(deep=2; echo \"$deep\")\"\necho x | read -r piped\ncat <(late=3) > /dev/null\necho \"$inner $result $deep $piped $late\"\n";

    assert_eq!(
        names("strong", source),
        ["$inner", "$deep", "$piped", "$late"]
    );
}

#[test]
fn a_set_in_a_subshell_counts_in_its_inner_subshells() {
    let source = "( outer=1; ( echo \"$outer\" ) )\nprintf '%s\\n' a | while read -r line; do\n  echo \"$line\"\ndone\n";

    assert_eq!(names("strong", source), Vec::<String>::new());
}

#[test]
fn a_value_that_lsc_cannot_read_turns_the_rule_off() {
    let source = "const host: string = \"web1\"\nconst broken = )\necho \"$hots\"\n";

    assert_eq!(at("strict", source), Vec::<String>::new());
}

#[test]
fn only_the_last_target_of_read_a_or_printf_v_is_set() {
    let source = "read -a first -a second\nprintf -v third -v fourth '%s' x\necho \"${first[0]} ${second[0]} $third $fourth\"\n";

    assert_eq!(names("strong", source), ["$first", "$third"]);
}

#[test]
fn a_wrapped_read_sets_its_name() {
    let source = "builtin read -r name\ncommand read -r other\necho \"$name $other\"\n";

    assert_eq!(names("strong", source), Vec::<String>::new());
}

#[test]
fn a_target_that_the_run_chooses_turns_the_rule_off() {
    for command in [
        "read -r \"$target\"",
        "printf -v \"$target\" x",
        "declare \"$target=1\"",
    ] {
        let source = format!("read -r target\n{command}\necho \"$hots\"\n");
        assert_eq!(names("strong", &source), Vec::<String>::new(), "{command}");
    }
}

#[test]
fn with_lastpipe_the_last_command_of_a_pipeline_runs_in_the_shell() {
    let source = "shopt -s lastpipe\nprintf 'a\\n' | read -r first\nprintf '1\\n2\\n' | while read -r x; do total=$((total + x)); done\necho \"$first $total $x\"\n{ inner=1; echo x; } | cat\necho \"$inner\"\n";

    assert_eq!(names("strong", source), ["$inner"]);
}

#[test]
fn lastpipe_anywhere_or_a_dynamic_shopt_counts_for_the_file() {
    for setting in [
        "function setup(): boolean {\n  shopt -s lastpipe\n}\n",
        "shopt -u lastpipe\n",
        "read -r option\nshopt -s \"$option\"\n",
    ] {
        let source = format!("{setting}printf 'a\\n' | read -r first\necho \"$first\"\n");
        assert_eq!(names("strong", &source), Vec::<String>::new(), "{setting}");
    }
}
