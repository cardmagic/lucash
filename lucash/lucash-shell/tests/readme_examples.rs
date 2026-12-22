//! Keeps the README examples and their YAML cases the same.

#[cfg(test)]
mod readme_examples {
    use std::path::Path;

    fn bash_blocks(markdown: &str) -> Vec<String> {
        markdown
            .split("```bash\n")
            .skip(1)
            .filter_map(|rest| rest.split_once("```").map(|(block, _)| block.to_owned()))
            .collect()
    }

    fn indented(block: &str) -> String {
        block
            .lines()
            .map(|line| {
                if line.is_empty() {
                    String::from("\n")
                } else {
                    format!("          {line}\n")
                }
            })
            .collect()
    }

    #[test]
    fn each_typed_readme_example_is_a_yaml_case_word_for_word() {
        let root = Path::new(env!("CARGO_MANIFEST_DIR"));
        let readme = std::fs::read_to_string(root.join("../../README.md"))
            .unwrap()
            .replace("\r\n", "\n");
        let cases = std::fs::read_to_string(root.join("tests/cases/readme.yaml"))
            .unwrap()
            .replace("\r\n", "\n");

        let examples: Vec<String> = bash_blocks(&readme)
            .into_iter()
            .filter(|block| !block.starts_with("just ") && !block.starts_with("cargo "))
            .collect();

        assert_eq!(examples.len(), 13, "the README has thirteen bash examples");
        for example in examples {
            assert!(
                cases.contains(&indented(&example)),
                "tests/cases/readme.yaml has no case for this README example:\n{example}"
            );
        }
    }
}
