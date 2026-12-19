use crate::place::Place;

#[test]
fn a_line_of_a_file_starts_with_the_file_and_the_line() {
    let place = Place {
        file: "main.lsh",
        line: "12",
    };

    assert_eq!(place.start(None), "main.lsh:12: ");
}

#[test]
fn a_line_of_a_file_keeps_its_start_in_an_interactive_shell() {
    let place = Place {
        file: "./scale.lsh",
        line: "2",
    };

    assert_eq!(place.start(Some("-lucash")), "./scale.lsh:2: ");
}

#[test]
fn the_prompt_gives_no_start() {
    let place = Place {
        file: "-lucash",
        line: "3",
    };

    assert_eq!(place.start(Some("-lucash")), "");
}

#[test]
fn a_function_from_the_prompt_gives_no_start() {
    let place = Place {
        file: "main",
        line: "2",
    };

    assert_eq!(place.start(Some("-lucash")), "");
}

#[test]
fn a_script_named_main_keeps_its_start() {
    let place = Place {
        file: "main",
        line: "2",
    };

    assert_eq!(place.start(None), "main:2: ");
}
