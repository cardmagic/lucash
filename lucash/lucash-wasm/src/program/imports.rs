//! The functions and the shared memories that a program can import.

use std::{
    fs::File,
    io::{ErrorKind, Read as _, Seek as _, SeekFrom},
    ops::Range,
    sync::{Arc, atomic::Ordering},
};
use wasmtime::{Caller, Error, Extern, Instance, Linker, Store};

use super::{FAULT, Finished, Guest, HOST, Host, exit_status, start, thread};

/// The export that holds the bytes that `read` and `write` move.
const MEMORY: &str = "memory";
/// The greatest number of worker threads.
const MAX_WORKERS: i64 = 256;

pub(super) fn instantiate(host: &Host, store: &mut Store<Guest>) -> Result<Instance, Error> {
    let mut linker = Linker::new(host.module.engine());
    for (name, memory) in &host.memories {
        linker.define(&*store, HOST, name, memory.clone())?;
    }
    linker.func_wrap(
        HOST,
        "read",
        |mut caller: Caller<'_, Guest>, file, position, start, length| {
            read(
                &mut caller,
                &Request {
                    file,
                    position,
                    start,
                    length,
                },
            )
        },
    )?;
    linker.func_wrap(
        HOST,
        "write",
        |mut caller: Caller<'_, Guest>, stream, start, length| {
            write(&mut caller, stream, range(start, length)?)
        },
    )?;
    linker.func_wrap(HOST, "parameter", |caller: Caller<'_, Guest>, number| {
        parameter(caller.data(), number)
    })?;
    linker.func_wrap(HOST, "claim", |caller: Caller<'_, Guest>| {
        caller.data().host.claimed.fetch_add(1, Ordering::SeqCst)
    })?;
    linker.func_wrap(HOST, "run", |caller: Caller<'_, Guest>, count| {
        run_workers(caller.data(), count)
    })?;
    linker.func_wrap(HOST, "finish", |status: i64| -> Result<(), Error> {
        Err(Error::new(Finished(exit_status(status))))
    })?;
    linker.instantiate(store, &host.module)
}

/// Returns the parameter with this number, or -1 after the last one.
fn parameter(guest: &Guest, number: i64) -> i64 {
    usize::try_from(number)
        .ok()
        .and_then(|index| guest.host.parameters.get(index).copied())
        .unwrap_or(-1)
}

/// A part of a file, and the place in the memory that gets it.
struct Request {
    file: i64,
    position: i64,
    start: i64,
    length: i64,
}

/// Reads bytes of a file from this position. Returns their count, 0 at the
/// end, or -1 if the caller gave no file with this number.
fn read(caller: &mut Caller<'_, Guest>, request: &Request) -> Result<i64, Error> {
    let Ok(number) = usize::try_from(request.file) else {
        return Ok(-1);
    };
    let Some(path) = caller.data().host.files.get(number).cloned() else {
        return Ok(-1);
    };
    if !caller.data().files.contains_key(&number) {
        let opened = File::open(&path)
            .map_err(|error| Error::msg(format!("cannot read {}: {error}", path.display())))?;
        caller.data_mut().files.insert(number, opened);
    }
    let Some(Extern::Memory(memory)) = caller.get_export(MEMORY) else {
        return Err(Error::msg("the Wasm program exports no memory"));
    };
    let (bytes, guest) = memory.data_and_store_mut(caller);
    let target = bytes
        .get_mut(range(request.start, request.length)?)
        .ok_or_else(|| Error::msg("a read is out of the memory"))?;
    let opened = guest
        .files
        .get_mut(&number)
        .ok_or_else(|| Error::msg("a file is not open"))?;
    let count = opened
        .seek(SeekFrom::Start(u64::try_from(request.position)?))
        .and_then(|_position| read_some(opened, target))
        .map_err(|error| Error::msg(format!("cannot read {}: {error}", path.display())))?;
    Ok(i64::try_from(count)?)
}

/// Reads once, and again if a signal stops the read.
fn read_some(file: &mut File, target: &mut [u8]) -> std::io::Result<usize> {
    loop {
        match file.read(target) {
            Err(error) if error.kind() == ErrorKind::Interrupted => {}
            outcome => return outcome,
        }
    }
}

/// Writes bytes to stream 1 or 2, with no other text between them.
fn write(
    caller: &mut Caller<'_, Guest>,
    stream: i64,
    addresses: Range<usize>,
) -> Result<(), Error> {
    let Some(Extern::Memory(memory)) = caller.get_export(MEMORY) else {
        return Err(Error::msg("the Wasm program exports no memory"));
    };
    let (bytes, guest) = memory.data_and_store_mut(caller);
    let source = bytes
        .get(addresses)
        .ok_or_else(|| Error::msg("a write is out of the memory"))?;
    guest.host.write(stream, source)
}

fn range(start: i64, length: i64) -> Result<Range<usize>, Error> {
    let first = usize::try_from(start)?;
    let end = first
        .checked_add(usize::try_from(length)?)
        .ok_or_else(|| Error::msg("an address is too large"))?;
    Ok(first..end)
}

/// Runs `worker` in this number of threads and returns the greatest status.
/// A worker that fails starts again while the workers still claim numbers.
/// A worker that finishes with a negative status also starts again, with new
/// private memories, and its status does not count. After a trap no worker
/// starts.
fn run_workers(guest: &Guest, count: i64) -> Result<i64, Error> {
    if guest.is_worker {
        return Err(Error::msg("a worker cannot start workers"));
    }
    if !(1..=MAX_WORKERS).contains(&count) {
        return Err(Error::msg("a program can run 1 to 256 workers"));
    }
    let host = &guest.host;
    host.claimed.store(0, Ordering::SeqCst);
    let status = std::thread::scope(|scope| {
        let mut workers = Vec::new();
        for number in 0..count {
            workers.push(thread().spawn_scoped(scope, move || work(host, number))?);
        }
        workers.into_iter().try_fold(0, |greatest, worker| {
            worker
                .join()
                .map(|status| status.max(greatest))
                .map_err(|_panic| Error::msg("a worker thread stopped"))
        })
    })?;
    Ok(i64::from(status))
}

fn work(host: &Arc<Host>, number: i64) -> i32 {
    let mut greatest = 0;
    loop {
        if host.faulted.load(Ordering::SeqCst) {
            return FAULT;
        }
        let before = host.claimed.load(Ordering::SeqCst);
        let status = start(host, Some(number));
        greatest = greatest.max(status);
        let is_idle = host.claimed.load(Ordering::SeqCst) == before;
        if status == 0 || is_idle {
            return greatest;
        }
    }
}
