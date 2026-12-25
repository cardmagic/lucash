use std::{
    io::Write,
    path::PathBuf,
    sync::{Arc, Mutex},
};

use crate::program::{Program, run};

#[derive(Clone, Default)]
struct Sink(Arc<Mutex<Vec<u8>>>);

impl Write for Sink {
    fn write(&mut self, bytes: &[u8]) -> std::io::Result<usize> {
        self.0.lock().map_or(Ok(0), |mut sink| sink.write(bytes))
    }

    fn flush(&mut self) -> std::io::Result<()> {
        Ok(())
    }
}

const IMPORTS: &str = r#"
  (import "lucash" "read" (func $read (param i64 i64 i64 i64) (result i64)))
  (import "lucash" "write" (func $write (param i64 i64 i64)))
  (import "lucash" "parameter" (func $parameter (param i64) (result i64)))
  (import "lucash" "claim" (func $claim (result i64)))
  (import "lucash" "run" (func $run (param i64) (result i64)))
  (import "lucash" "finish" (func $finish (param i64)))
  (import "lucash" "shared" (memory $shared 1 1 shared))
  (memory $own (export "memory") 1 1)
"#;

const NO_WORKER: &str = r#"(func (export "worker") (param i64) (result i64) (i64.const 0))"#;

fn outcome(body: &str, parameters: &[i64], files: Vec<PathBuf>) -> (i32, String, String) {
    let (output, errors) = (Sink::default(), Sink::default());
    let status = run(
        format!("(module {IMPORTS} {body})").as_bytes(),
        Program {
            files,
            parameters: parameters.to_vec(),
            output: Box::new(output.clone()),
            errors: Box::new(errors.clone()),
        },
    )
    .unwrap();
    let text = |sink: &Sink| String::from_utf8(sink.0.lock().unwrap().clone()).unwrap();
    (status, text(&output), text(&errors))
}

fn main_only(body: &str, parameters: &[i64], files: Vec<PathBuf>) -> (i32, String, String) {
    outcome(
        &format!(r#"{NO_WORKER} (func (export "main") (result i64) {body})"#),
        parameters,
        files,
    )
}

#[test]
fn returns_the_status_and_reads_parameters() {
    let add = "(i64.add (call $parameter (i64.const 0)) (call $parameter (i64.const 1)))";
    assert_eq!(main_only(add, &[3, 4], vec![]).0, 7);
    let missing = "(i64.add (i64.const 6) (call $parameter (i64.const 9)))";
    assert_eq!(main_only(missing, &[], vec![]).0, 5);
}

#[test]
fn copies_a_file_from_a_position_to_each_stream() {
    let path = PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("Cargo.toml");
    let body = "
      (drop (call $read (i64.const 0) (i64.const 1) (i64.const 8) (i64.const 7)))
      (call $write (i64.const 1) (i64.const 8) (i64.const 7))
      (call $write (i64.const 2) (i64.const 8) (i64.const 3))
      (call $read (i64.const 1) (i64.const 0) (i64.const 0) (i64.const 1))
      (i64.add (i64.const 1))";
    assert_eq!(
        main_only(body, &[], vec![path]),
        (0, String::from("package"), String::from("pac"))
    );
}

#[test]
fn a_trap_or_a_bad_address_is_a_fault() {
    let trap = main_only("unreachable", &[], vec![]);
    assert_eq!(trap.0, 2);
    assert!(trap.2.contains("the Wasm program stopped"));
    let write = "(call $write (i64.const 1) (i64.const 65535) (i64.const 2)) (i64.const 0)";
    assert_eq!(main_only(write, &[], vec![]).0, 2);
    let missing = "(call $read (i64.const 0) (i64.const 0) (i64.const 0) (i64.const 1))";
    let absent = vec![PathBuf::from("/no/such/file")];
    assert_eq!(main_only(missing, &[], absent).0, 2);
}

#[test]
fn finish_stops_the_program_with_its_status() {
    let body = "(call $finish (i64.const 1)) (i64.const 0)";
    assert_eq!(
        main_only(body, &[], vec![]),
        (1, String::new(), String::new())
    );
}

fn with_workers(worker: &str) -> (i32, String, String) {
    outcome(
        &format!(
            r#"(func (export "main") (result i64)
                 (i64.add
                   (i64.mul (call $run (i64.const 4)) (i64.const 100))
                   (i64.atomic.load $shared (i32.const 0))))
               (func (export "worker") (param i64) (result i64) (local $job i64) {worker})"#
        ),
        &[],
        vec![],
    )
}

#[test]
fn workers_share_the_claims_and_the_shared_memory() {
    let worker = "
      (loop $next
        (local.set $job (call $claim))
        (if (i64.lt_s (local.get $job) (i64.const 10))
          (then
            (drop (i64.atomic.rmw.add $shared (i32.const 0) (local.get $job)))
            (br $next))))
      (i64.const 0)";
    assert_eq!(with_workers(worker).0, 45);
}

#[test]
fn a_failed_worker_is_replaced_and_its_status_stays() {
    let worker = "
      (loop $next
        (local.set $job (call $claim))
        (if (i64.eq (local.get $job) (i64.const 3)) (then (call $finish (i64.const 1))))
        (if (i64.lt_s (local.get $job) (i64.const 10))
          (then
            (drop (i64.atomic.rmw.add $shared (i32.const 0) (i64.const 1)))
            (br $next))))
      (i64.const 0)";
    assert_eq!(with_workers(worker).0, 109);
}

#[test]
fn a_renewed_worker_gets_new_private_memory() {
    let worker = "
      (if (i64.ge_s (call $claim) (i64.const 10)) (then (return (i64.const 0))))
      (if (i64.ne (i64.load $own (i32.const 0)) (i64.const 0)) (then unreachable))
      (i64.store $own (i32.const 0) (i64.const 1))
      (drop (i64.atomic.rmw.add $shared (i32.const 0) (i64.const 1)))
      (i64.const -1)";
    assert_eq!(with_workers(worker).0, 10);
}

#[test]
fn a_trap_in_a_worker_makes_the_program_fail() {
    let worker = "
      (if (i64.eqz (call $claim)) (then unreachable))
      (i64.const 0)";
    let (status, _output, errors) = with_workers(worker);
    assert_eq!(status, 2);
    assert!(errors.contains("the Wasm program stopped"));
}

#[test]
fn a_worker_that_always_traps_does_not_start_again() {
    let (status, _output, errors) = with_workers("(drop (call $claim)) unreachable");
    assert_eq!(status, 2);
    assert!((1..=4).contains(&errors.lines().count()));
}

#[test]
fn a_program_cannot_start_workers_after_a_trap() {
    let body = r#"
      (func (export "main") (result i64)
        (drop (call $run (i64.const 1)))
        (call $run (i64.const 1)))
      (func (export "worker") (param i64) (result i64) unreachable)"#;
    let (status, _output, errors) = outcome(body, &[], vec![]);
    assert_eq!((status, errors.lines().count()), (2, 1));
}

#[test]
fn a_small_status_of_a_worker_is_not_a_failure() {
    let worker = "
      (if (i64.eqz (call $claim)) (then (return (i64.const -2147483649))))
      (i64.const 0)";
    assert_eq!(with_workers(worker).0, 0);
}

#[test]
fn a_negative_file_number_gives_no_file() {
    let body = "
      (call $read (i64.const -1) (i64.const 0) (i64.const 0) (i64.const 1))
      (i64.add (i64.const 1))";
    assert_eq!(main_only(body, &[], vec![]).0, 0);
}

#[test]
fn a_worker_cannot_start_workers() {
    let worker = "
      (if (i64.eqz (call $claim)) (then (drop (call $run (i64.const 1)))))
      (i64.const 0)";
    assert_eq!(with_workers(worker).0, 2);
}

#[test]
fn refuses_text_that_is_not_a_program() {
    let program = || Program {
        files: vec![],
        parameters: vec![],
        output: Box::new(Sink::default()),
        errors: Box::new(Sink::default()),
    };
    assert!(run(b"\0asm", program()).is_err());
    let private = br#"(module (import "other" "memory" (memory 1)))"#;
    assert!(run(private, program()).unwrap_err().contains("not shared"));
}
