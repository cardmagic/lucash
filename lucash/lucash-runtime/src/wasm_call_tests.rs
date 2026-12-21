use crate::wasm_call::numbers;

#[test]
fn integer_arguments_are_exact() {
    assert_eq!(
        numbers(&[
            "-9223372036854775808".to_owned(),
            "9007199254740993".to_owned()
        ]),
        Ok(vec![i64::MIN, 9_007_199_254_740_993])
    );
}

#[test]
fn trailing_carriage_return_matches_static_literal_parsing() {
    assert_eq!(numbers(&["3\r".to_owned()]), Ok(vec![3]));
    assert!(numbers(&["3\r4".to_owned()]).is_err());
}

#[test]
fn fractional_and_out_of_range_arguments_fail() {
    for input in ["1.5", "9223372036854775808", "not a number", "1e3", ""] {
        let error = numbers(&[input.to_owned()]).unwrap_err();
        assert!(error.contains("signed 64-bit integer"));
    }
}

#[test]
fn extension_calls_cannot_allocate_unbounded_arguments() {
    let words = vec![String::from("1"); 17];
    assert!(numbers(&words).is_err());
}
