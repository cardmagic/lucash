use std::fs;

use crate::{http, test_server::Server};

#[test]
fn text_gets_the_body_of_an_answer() {
    let server = Server::start();
    server.set("/latest", 200, "{\"size\":1}\nsecond line");

    assert_eq!(
        http::text(&format!("{}/latest", server.base())),
        Ok(Some(String::from("{\"size\":1}\nsecond line")))
    );
    assert_eq!(server.requests(), ["/latest"]);
}

#[test]
fn a_404_answer_is_none() {
    let server = Server::start();

    assert_eq!(http::text(&format!("{}/missing", server.base())), Ok(None));
}

#[test]
fn another_error_answer_is_an_error_with_its_status() {
    let server = Server::start();
    server.set("/broken", 500, "no");
    let url = format!("{}/broken", server.base());

    assert_eq!(
        http::text(&url),
        Err(format!("{url} answered with HTTP status 500"))
    );
}

#[test]
fn a_server_that_does_not_answer_is_an_error() {
    let url = String::from("http://127.0.0.1:9/latest");

    let error = http::text(&url).unwrap_err();

    assert!(
        error.starts_with(&format!("cannot reach {url}: ")),
        "{error}"
    );
}

#[test]
fn save_puts_the_body_in_a_file() {
    let server = Server::start();
    server.set("/archive.tar", 200, vec![0_u8, 1, 2, 255]);
    let folder = tempfile::tempdir().unwrap();
    let file = folder.path().join("archive.tar");

    assert_eq!(
        http::save(&format!("{}/archive.tar", server.base()), &file),
        Ok(true)
    );
    assert_eq!(fs::read(&file).unwrap(), [0, 1, 2, 255]);
    assert_eq!(
        http::save(&format!("{}/none.tar", server.base()), &file),
        Ok(false)
    );
}
