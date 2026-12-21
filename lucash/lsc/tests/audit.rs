//! Exercise the Bash audit through the command line.

#[cfg(test)]
mod audit {
    use std::fs;

    use assert_cmd::Command;

    fn lsc(directory: &tempfile::TempDir) -> Command {
        let mut command = Command::new(assert_cmd::cargo::cargo_bin!("lsc"));
        command
            .current_dir(directory.path())
            .env_remove("LUCASH_LEVEL");
        command
    }

    #[test]
    fn audit_reports_only_bash_hazards_in_source_order() {
        let directory = tempfile::tempdir().unwrap();
        let source = r#"source ./helpers.sh
clean() {
  target=$1
  rm -rf $target
  eval "$hook"
  echo "${!key}"
  $(choose) arg
}
"#;
        fs::write(directory.path().join("clean.sh"), source).unwrap();
        lsc(&directory)
            .arg("clean.sh")
            .assert()
            .success()
            .stdout("");
        let expected = "clean.sh:3:3: error: [missing-local] `target` can overwrite a caller’s variable or a global. Declare it with `local target`\n\
         clean.sh:4:10: error: [unsafe-split] `$target` can split into multiple arguments to `rm`. Put it in double quotes\n\
         clean.sh:5:3: error: [dynamic-exec] `eval` runs its arguments as shell code\n\
         clean.sh:6:8: error: [dynamic-exec] `${!key}` reads a variable by name\n\
         clean.sh:7:3: error: [dynamic-exec] unquoted command substitution chooses the command to run\n";
        lsc(&directory)
            .args(["--audit", "clean.sh"])
            .assert()
            .code(1)
            .stderr("")
            .stdout(expected);
    }

    const PLAIN_BASH: &str = r#"# typed: strong
source ./absent
. other
touch marker
var foo
global=yes
export exported
declare -a items
clean() {
  local x y=2
  typeset -i count
  declare -a paths=()
  builtin local wrapped=1
  x=1 y=3 count=4 wrapped=2 paths[0]=ok
  global=updated later=1 items+=(ok) exported=y
  IFS=:
  transient=1 command echo $list
  for part in $list; do echo $part; done
  rm -- "$file" "${paths[@]}" "$(choose)" $((n + 1)) ${#x} $?
  echo "${!paths[@]}" "${!prefix*}" '${!name}' '$(eval bad)'
  command -v eval
  command -V rm $name
  "$cmd" arg
  "$(choose)" arg
  ( scratch=1 )
  { scratch=2; } | cat
  scratch=3 &
  cat <(scratch=4)
}
later=0
"#;

    #[test]
    fn plain_bash_is_independent_of_typing_and_never_executed() {
        let directory = tempfile::tempdir().unwrap();
        fs::write(
            directory.path().join("lucash.toml"),
            "[types]\nlevel = \"strong\"\n",
        )
        .unwrap();
        fs::write(directory.path().join("safe.sh"), PLAIN_BASH).unwrap();
        lsc(&directory)
            .env("LUCASH_LEVEL", "strict")
            .args(["--audit", "safe.sh"])
            .assert()
            .success()
            .stdout("")
            .stderr("");
        assert!(!directory.path().join("marker").exists());
    }

    fn findings(source: &str) -> String {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("script"), source).unwrap();
        let result = lsc(&directory)
            .args(["--audit", "script"])
            .assert()
            .code(1)
            .stderr("");
        String::from_utf8(result.get_output().stdout.clone()).unwrap()
    }

    #[test]
    fn declarations_are_scoped_and_a_later_local_cannot_hide_an_earlier_write() {
        let output = findings(
            "other() { local value; }
outer() {
  local inner_name
  nested() { inner_name=1; local value; }
  ( local value )
  value=1 value=2
  local value
  declare -p list
  list[0]=item
}
",
        );
        assert_eq!(output.lines().count(), 3, "{output}");
        for expected in [
            "4:14: error: [missing-local] `inner_name`",
            "6:3: error: [missing-local] `value`",
            "9:3: error: [missing-local] `list`",
        ] {
            assert!(output.contains(expected), "{output}");
        }
    }

    #[test]
    fn checks_each_sensitive_command_and_only_its_arguments() {
        let output = findings(
            r#"command -p /bin/rm $path
mv "$from" $to
'cp' $from "$to"
builtin cd $dir
chmod 755 $file
curl --url=$url
ssh $(host)
echo $list
"#,
        );
        assert_eq!(output.lines().count(), 7, "{output}");
        for expansion in ["$path", "$to", "$from", "$dir", "$file", "$url", "$(host)"] {
            assert!(
                output.contains(&format!("[unsafe-split] `{expansion}`")),
                "{output}"
            );
        }
    }

    #[test]
    fn examines_nested_commands_and_skips_literal_text() {
        let output = findings(
            r#"result="$(echo "$(command eval "$hook")")"
cat <(rm $path)
builtin eval "$hook"
`choose` arg
[[ -n "${!name}" ]]
cat <<'END'
eval bad
rm $literal
END
"#,
        );
        assert_eq!(output.matches("[dynamic-exec]").count(), 4, "{output}");
        assert_eq!(output.matches("[unsafe-split]").count(), 1, "{output}");
        assert!(output.starts_with("script:1:1:"), "{output}");
    }

    #[test]
    fn checks_all_files_even_after_a_parse_or_read_error() {
        let directory = tempfile::tempdir().unwrap();
        fs::write(directory.path().join("broken"), "if true; then\n").unwrap();
        fs::write(directory.path().join("next"), "# typed: off\nrm $file\n").unwrap();
        let result = lsc(&directory)
            .args(["--audit", "broken", "absent", "next"])
            .assert()
            .code(1);
        let output = String::from_utf8_lossy(&result.get_output().stdout);
        assert!(output.starts_with("broken: error:"), "{output}");
        assert!(
            output.contains("next:2:4: error: [unsafe-split]"),
            "{output}"
        );
        assert!(
            String::from_utf8_lossy(&result.get_output().stderr)
                .starts_with("lsc: cannot read absent:")
        );
    }

    #[test]
    fn requires_files_and_rejects_type_checking_options() {
        let directory = tempfile::tempdir().unwrap();
        lsc(&directory).arg("--audit").assert().code(2);
        for arguments in [
            vec!["--audit", "--level", "off", "file"],
            vec!["--verify", "--audit", "file"],
        ] {
            lsc(&directory)
                .args(arguments)
                .assert()
                .code(2)
                .stderr("lsc: --audit cannot be combined with --level or --verify\n");
        }
    }
}
