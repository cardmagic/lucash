use crate::translate;

#[test]
fn an_if_line_inside_a_quoted_awk_program_stays_bash() {
    let source = "list_hosts() {\n  awk '{\n    if (substr($1, 1, 1) != \"#\") {\n      print $1\n    }\n    while (n < 2) {\n      n++\n    }\n  }' hosts.txt\n}\n";

    assert_eq!(translate(source), source);
}

#[test]
fn lucash_forms_inside_a_heredoc_stay_bash() {
    let source = "cat <<EOF\nconst port = 80\nif (port > 2) {\n}\nEOF\necho done\n";

    assert_eq!(translate(source), source);
}

#[test]
fn a_condition_after_a_quoted_program_still_translates() {
    let source = "awk '\n  if (a) {\n  }\n'\nconst n = 3\nif (n > 2) {\n  echo big\n}\n";
    let bash = translate(source);

    assert!(bash.starts_with("awk '\n  if (a) {\n  }\n'\n"), "{bash}");
    assert!(bash.contains("if __lucash_condition 'n > 2'"), "{bash}");
    assert!(bash.ends_with("fi\n"), "{bash}");
}

#[test]
fn a_large_file_with_long_quoted_text_translates() {
    let mut source = String::from("echo '\n");
    for _line in 0..20_000 {
        source.push_str("if (a) {\n}\n");
    }
    source.push_str("'\nconst n = 3\n");

    let bash = translate(&source);

    assert!(bash.starts_with("echo '\nif (a) {\n}\n"));
    assert!(
        bash.ends_with("__lucash_declare const n '' '3' \"${BASH_SOURCE[0]:-$0}\" \"$LINENO\"\n"),
        "{}",
        bash.lines().last().unwrap_or_default()
    );
}
