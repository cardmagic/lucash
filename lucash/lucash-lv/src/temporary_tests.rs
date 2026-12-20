use std::ffi::OsString;
use std::path::PathBuf;

use crate::temporary::{folder, process_token, random_token, wasi_folder};

#[test]
fn the_folder_is_the_temporary_folder_of_the_platform() {
    if cfg!(target_os = "wasi") {
        assert_eq!(folder(), wasi_folder(std::env::var_os("TMPDIR")));
        return;
    }
    assert_eq!(folder(), std::env::temp_dir());
}

#[test]
fn the_wasi_folder_comes_from_tmpdir() {
    assert_eq!(
        wasi_folder(Some(OsString::from("/scratch"))),
        PathBuf::from("/scratch")
    );
}

#[test]
fn the_wasi_folder_is_tmp_without_tmpdir() {
    assert_eq!(wasi_folder(None), PathBuf::from("/tmp"));
    assert_eq!(wasi_folder(Some(OsString::new())), PathBuf::from("/tmp"));
}

#[test]
fn the_process_token_is_the_process_id_or_a_random_token_on_wasi() {
    if cfg!(target_os = "wasi") {
        assert!(process_token().starts_with('r'), "{}", process_token());
        return;
    }
    assert_eq!(process_token(), std::process::id().to_string());
}

#[test]
fn the_process_token_is_the_same_at_each_call() {
    assert_eq!(process_token(), process_token());
}

#[test]
fn a_random_token_differs_from_the_next_one() {
    let first = random_token();
    let second = random_token();

    assert_ne!(first, second);
    assert!(first.starts_with('r'), "{first}");
}
