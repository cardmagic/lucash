use crate::check;

/// Returns the names in the errors of the rule for names that are not set,
/// in a strong file.
fn unset_names(body: &str) -> Vec<String> {
    check("deploy.lsh", &format!("# typed: strong\n{body}"))
        .iter()
        .map(ToString::to_string)
        .filter(|message| message.contains("is not set in this file"))
        .filter_map(|message| message.split('`').nth(1).map(str::to_owned))
        .collect()
}

#[test]
fn a_query_of_a_declaration_command_declares_no_name() {
    let source = "declare -p first\ntypeset -f second\nexport -p third\nreadonly -p fourth\necho \"$first $second $third $fourth\"\n";

    assert_eq!(
        unset_names(source),
        ["$first", "$second", "$third", "$fourth"]
    );
}

#[test]
fn printf_sets_a_name_only_with_its_first_option() {
    assert_eq!(
        unset_names("printf '%s' -v typo\nprintf -v stamp '%s' now\necho \"$typo $stamp\"\n"),
        ["$typo"]
    );
}

#[test]
fn the_value_of_an_option_of_read_is_not_a_name() {
    let source = "read -p 'host: ' value\nread -rp 'zone? ' area\nread -d '' -r line\nread -ra parts\nread -t 5 -u 3 rest\necho \"$host $zone $value $area $line ${parts[0]} $rest\"\n";

    assert_eq!(unset_names(source), ["$host", "$zone"]);
}

#[test]
fn mapfile_without_a_name_sets_mapfile() {
    assert_eq!(unset_names("echo \"${MAPFILE[0]}\"\n"), ["$MAPFILE"]);
    let source = "mapfile -t -C report -c 1 < list.txt\necho \"${MAPFILE[0]} $report\"\nreadarray -d '' -t entries\necho \"${entries[0]}\"\n";
    assert_eq!(unset_names(source), ["$report"]);
}

#[test]
fn a_test_with_v_declares_its_name() {
    let source = "if test -v first; then\n  echo \"$first\"\nfi\nif [ -n x ] && [ -v second ]; then\n  echo \"$second\"\nfi\n";

    assert_eq!(unset_names(source), Vec::<String>::new());
}

#[test]
fn a_name_with_the_prefix_of_the_translator_is_a_read() {
    assert_eq!(unset_names("echo \"$__lucash_typo\"\n"), ["$__lucash_typo"]);
}

#[test]
fn a_word_that_lsc_cannot_read_turns_the_rule_off() {
    let source = "result=\"$(case a in a) zone=1; echo \"$zone\";; esac)\"\necho \"$result\"\n";

    assert_eq!(unset_names(source), Vec::<String>::new());
}

#[test]
fn a_login_variable_is_allowed_but_still_needs_a_type_at_strict() {
    assert_eq!(
        unset_names("echo \"$USER $LOGNAME $TZ $LC_PAPER\"\n"),
        Vec::<String>::new()
    );
    assert_eq!(
        check("deploy.lsh", "# typed: strict\necho \"$USER\"\n")
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        [
            "deploy.lsh:2:6: error: `USER` comes from the environment; give it a type where the file reads it first, as in `const user: string = \"$USER\"`"
        ]
    );
}

#[test]
fn read_with_an_array_sets_only_the_array() {
    assert_eq!(
        unset_names("read -a values typo\necho \"${values[0]} $typo\"\n"),
        ["$typo"]
    );
}

#[test]
fn a_nameless_mapfile_sets_mapfile_for_the_strict_environment_rule() {
    let source = "# typed: strict\nmapfile -t < list.txt\necho \"${MAPFILE[0]}\"\nreadarray -d '' < list.txt\n";

    assert_eq!(check("deploy.lsh", source), Vec::new());
}

#[test]
fn a_nameless_readarray_sets_mapfile_for_the_strict_environment_rule() {
    let source = "# typed: strict\nreadarray -t < list.txt\necho \"${MAPFILE[0]}\"\n";

    assert_eq!(check("deploy.lsh", source), Vec::new());
}

#[test]
fn an_option_value_with_an_equals_sign_is_not_the_array_name() {
    let source =
        "# typed: strict\nmapfile -d x=y lines < list.txt\necho \"${lines[0]} ${MAPFILE[0]}\"\n";

    assert_eq!(
        check("deploy.lsh", source)
            .iter()
            .map(ToString::to_string)
            .collect::<Vec<_>>(),
        [
            "deploy.lsh:3:6: error: `MAPFILE` comes from the environment; give it a type where the file reads it first, as in `const mapfile: string = \"$MAPFILE\"`"
        ]
    );
}
