use crate::{MAX_MODULE_BYTES, MAX_PARAMETERS, ValidatedModule};

const I64: u8 = 0x7e;
const I32: u8 = 0x7f;

fn section(bytes: &mut Vec<u8>, id: u8, data: &[u8]) {
    bytes.extend([id, u8::try_from(data.len()).unwrap_or(0)]);
    bytes.extend(data);
}

fn module(params: &[u8], result: u8, body: &[u8], extra: &[u8]) -> Vec<u8> {
    let mut bytes = b"\0asm\x01\0\0\0".to_vec();
    let mut signature = vec![1, 0x60, u8::try_from(params.len()).unwrap_or(0)];
    signature.extend(params);
    signature.extend([1, result]);
    section(&mut bytes, 1, &signature);
    section(&mut bytes, 3, &[1, 0]);
    bytes.extend(extra);
    section(&mut bytes, 7, &[1, 1, b'f', 0, 0]);
    let mut code = vec![1, u8::try_from(body.len() + 2).unwrap_or(0), 0];
    code.extend(body);
    code.push(0x0b);
    section(&mut bytes, 10, &code);
    bytes
}

#[test]
fn calls_exact_signed_integers_and_rejects_undeclared_names() {
    let bytes = module(&[I64, I64], I64, &[0x20, 0, 0x20, 1, 0x7c], &[]);
    let outcome = ValidatedModule::new(&bytes, &[("f", 2)]).and_then(|prepared| {
        Ok((
            prepared.call("f", &[9_007_199_254_740_993, -1])?,
            prepared.call("missing", &[1, 2]).is_err(),
            prepared.call("f", &[1]).is_err(),
        ))
    });
    assert_eq!(outcome, Ok((9_007_199_254_740_992, true, true)));
}

#[test]
fn rejects_incorrect_signatures_and_declarations() {
    let bytes = module(&[I64], I64, &[0x20, 0], &[]);
    assert!(
        matches!(ValidatedModule::new(&bytes, &[]), Err(error) if error.contains("no declared functions"))
    );
    assert!(ValidatedModule::new(&bytes, &[("f", 0)]).is_err());
    assert!(ValidatedModule::new(&bytes, &[("missing", 1)]).is_err());
    assert!(ValidatedModule::new(&bytes, &[("f", MAX_PARAMETERS + 1)]).is_err());
    assert!(ValidatedModule::new(&bytes, &[("f", 1), ("f", 1)]).is_err());
    let wrong = module(&[I32], I32, &[0x20, 0], &[]);
    assert!(ValidatedModule::new(&wrong, &[("f", 1)]).is_err());
}

#[test]
fn rejects_malformed_oversized_and_imported_modules() {
    assert!(ValidatedModule::new(b"not wasm", &[("f", 1)]).is_err());
    assert!(ValidatedModule::new(&vec![0; MAX_MODULE_BYTES + 1], &[("f", 1)]).is_err());
    let mut imported = b"\0asm\x01\0\0\0".to_vec();
    section(&mut imported, 1, &[1, 0x60, 0, 0]);
    section(&mut imported, 2, &[1, 1, b'x', 1, b'y', 0, 0]);
    assert!(
        matches!(ValidatedModule::new(&imported, &[]), Err(error) if error.contains("must not import"))
    );
}

#[test]
fn rejects_start_functions_before_running_them() {
    let mut start = b"\0asm\x01\0\0\0".to_vec();
    section(&mut start, 1, &[1, 0x60, 0, 0]);
    section(&mut start, 3, &[1, 0]);
    section(&mut start, 8, &[0]);
    section(&mut start, 10, &[1, 2, 0, 0x0b]);
    assert!(
        matches!(ValidatedModule::new(&start, &[]), Err(error) if error.contains("disallows start functions"))
    );
}

#[test]
fn rejects_additional_callable_exports() {
    let mut bytes = b"\0asm\x01\0\0\0".to_vec();
    section(&mut bytes, 1, &[1, 0x60, 0, 1, I64]);
    section(&mut bytes, 3, &[1, 0]);
    section(&mut bytes, 7, &[2, 1, b'f', 0, 0, 1, b'g', 0, 0]);
    section(&mut bytes, 10, &[1, 4, 0, 0x42, 1, 0x0b]);
    assert!(
        matches!(ValidatedModule::new(&bytes, &[("f", 0)]), Err(error) if error.contains("undeclared Wasm function export"))
    );
    assert!(ValidatedModule::new(&bytes, &[("f", 0), ("g", 0)]).is_ok());
}

#[test]
fn repeated_calls_use_fresh_globals() {
    let global = [6, 6, 1, I64, 1, 0x42, 0, 0x0b];
    let body = [0x23, 0, 0x42, 1, 0x7c, 0x24, 0, 0x23, 0];
    let bytes = module(&[], I64, &body, &global);
    let outcome = ValidatedModule::new(&bytes, &[("f", 0)]).and_then(|prepared| {
        let copy = prepared.clone();
        Ok((
            prepared.call("f", &[])?,
            copy.call("f", &[])?,
            prepared.call("f", &[])?,
        ))
    });
    assert_eq!(outcome, Ok((1, 1, 1)));
}

#[test]
fn traps_and_exhausted_fuel_are_errors() {
    let trap = module(&[], I64, &[0x00], &[]);
    assert_eq!(
        ValidatedModule::new(&trap, &[("f", 0)]).map(
            |module| matches!(module.call("f", &[]), Err(error) if error.contains("unreachable"))
        ),
        Ok(true)
    );
    let spin = module(&[], I64, &[0x03, 0x40, 0x0c, 0, 0x0b, 0x42, 0], &[]);
    assert_eq!(
        ValidatedModule::new(&spin, &[("f", 0)]).map(|module| matches!(module.call("f", &[]), Err(error) if error.contains("all fuel consumed"))),
        Ok(true)
    );
    let recur = module(&[], I64, &[0x10, 0], &[]);
    assert_eq!(
        ValidatedModule::new(&recur, &[("f", 0)]).map(|module| matches!(module.call("f", &[]), Err(error) if error.contains("call stack exhausted"))),
        Ok(true)
    );
}

#[test]
fn limits_memory_and_tables_at_instantiation_and_growth() {
    let oversized_memory = [5, 3, 1, 0, 65];
    assert!(
        ValidatedModule::new(
            &module(&[], I64, &[0x42, 1], &oversized_memory),
            &[("f", 0)]
        )
        .is_err()
    );
    let table = [4, 5, 1, 0x70, 0, 0x81, 0x08];
    assert!(ValidatedModule::new(&module(&[], I64, &[0x42, 1], &table), &[("f", 0)]).is_err());
    let memory = [5, 3, 1, 0, 1];
    let grow = [0x41, 0xc0, 0x00, 0x40, 0, 0xac];
    let bytes = module(&[], I64, &grow, &memory);
    assert_eq!(
        ValidatedModule::new(&bytes, &[("f", 0)]).map(|module| module.call("f", &[]).is_err()),
        Ok(true)
    );
}

#[test]
fn compiled_modules_can_be_shared_without_mutable_store_state() {
    fn assert_send_sync<T: Send + Sync>() {}
    assert_send_sync::<ValidatedModule>();
}

#[test]
fn compilation_limits_reject_oversized_global_sections_even_without_execution() {
    let mut allowed = vec![6, 0x8a, 0x27, 0xe8, 7];
    let mut excessive = vec![6, 0x8f, 0x27, 0xe9, 7];
    for _ in 0..1000 {
        allowed.extend([I64, 0, 0x42, 0, 0x0b]);
        excessive.extend([I64, 0, 0x42, 0, 0x0b]);
    }
    excessive.extend([I64, 0, 0x42, 0, 0x0b]);
    let accepted = module(&[], I64, &[0x42, 1], &allowed);
    let rejected = module(&[], I64, &[0x42, 1], &excessive);
    assert!(ValidatedModule::new(&accepted, &[("f", 0)]).is_ok());
    let error = ValidatedModule::new(&rejected, &[("f", 0)]).unwrap_err();
    assert!(error.contains("global"), "{error}");
    assert!(error.contains("limit"), "{error}");
}
