use crate::{base64, json::Json};

#[test]
fn an_object_gives_its_fields_by_name() {
    let value = Json::parse(
        r#" {"id": 3, "module": "gh/acme/retry", "proof": ["ab", "cd"], "head": {"size": 12}} "#,
    )
    .unwrap();

    assert_eq!(value.get("id").and_then(Json::as_u64), Some(3));
    assert_eq!(
        value.get("module").and_then(Json::as_str),
        Some("gh/acme/retry")
    );
    let proof: Vec<&str> = value
        .get("proof")
        .and_then(Json::as_list)
        .unwrap()
        .iter()
        .filter_map(Json::as_str)
        .collect();
    assert_eq!(proof, ["ab", "cd"]);
    assert_eq!(
        value
            .get("head")
            .and_then(|head| head.get("size"))
            .and_then(Json::as_u64),
        Some(12)
    );
    assert_eq!(value.get("missing"), None);
}

#[test]
fn the_other_values_parse() {
    assert_eq!(Json::parse("true"), Ok(Json::Bool(true)));
    assert_eq!(Json::parse("false"), Ok(Json::Bool(false)));
    assert_eq!(Json::parse("null"), Ok(Json::Null));
    assert_eq!(Json::parse("[]"), Ok(Json::List(Vec::new())));
    assert_eq!(Json::parse("{}"), Ok(Json::Object(Vec::new())));
    assert_eq!(
        Json::parse("-1.5e3"),
        Ok(Json::Number(String::from("-1.5e3")))
    );
    assert_eq!(Json::parse("-1.5e3").unwrap().as_u64(), None);
    assert_eq!(Json::parse("\"x\"").unwrap().as_u64(), None);
}

#[test]
fn a_string_decodes_its_escapes() {
    assert_eq!(
        Json::parse(r#""a\"b\\c\/d\n\t\u00e9\ud83d\ude00""#),
        Ok(Json::Text(String::from("a\"b\\c/d\n\t\u{e9}\u{1f600}")))
    );
}

#[test]
fn text_that_is_not_json_is_an_error() {
    for text in [
        "",
        "{",
        "{\"a\" 1}",
        "[1,]",
        "\"open",
        "t",
        "{} x",
        "\"\\x\"",
        "\"\\ud83d\"",
        "\"a\u{1}b\"",
        "{1: 2}",
        &"[".repeat(100),
    ] {
        assert_eq!(
            Json::parse(text),
            Err(String::from("not valid JSON")),
            "{text}"
        );
    }
}

#[test]
fn base64_decodes_the_rfc_4648_vectors() {
    for (text, bytes) in [
        ("", &b""[..]),
        ("Zg==", b"f"),
        ("Zm8=", b"fo"),
        ("Zm9v", b"foo"),
        ("Zm9vYg==", b"foob"),
        ("Zm9vYmE=", b"fooba"),
        ("Zm9vYmFy", b"foobar"),
        ("+/+/", &[0xfb, 0xff, 0xbf]),
    ] {
        assert_eq!(base64::decode(text), Some(bytes.to_vec()), "{text}");
    }
}

#[test]
fn text_that_is_not_base64_is_none() {
    for text in ["Zm9v!", "Zg=", "Z", "Zg==Zg==", "=Zg="] {
        assert_eq!(base64::decode(text), None, "{text}");
    }
}
