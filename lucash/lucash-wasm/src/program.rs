//! Runs a numeric WebAssembly program as machine code.
//!
//! A program is trusted code of the user, like a script. It still reaches
//! only what its caller names: the files, the two output streams, and the
//! whole-number parameters. It has no path, network, environment, or process
//! access. A trap never gives the status 0. The function `run` gives the program
//! the status of its workers.

mod imports;

use std::{
    collections::BTreeMap,
    fs::File,
    io::Write,
    path::PathBuf,
    sync::{
        Arc, Mutex, PoisonError,
        atomic::{AtomicBool, AtomicI64, Ordering},
    },
};
use wasmtime::{
    Config, Engine, Error, ExternType, Inlining, Module, OptLevel, SharedMemory, Store,
};

use imports::instantiate;

/// The module name of the host functions and the shared memories.
const HOST: &str = "lucash";
/// The stack of the main thread and of each worker. The system gives the
/// pages of a stack only when the program uses them, but Linux refuses a stack
/// that is larger than its memory and swap together.
const STACK_BYTES: usize = 4 * 1024 * 1024 * 1024;
/// The part of a stack that stays free for the host functions.
const HOST_STACK_BYTES: usize = 4 * 1024 * 1024;
/// The address space of a memory, and of the guard after it. With this guard
/// each 32-bit address with an offset is in the memory or gives a trap.
const MEMORY_BYTES: u64 = 4 * 1024 * 1024 * 1024;
/// The status of a program that traps, or of a worker that traps.
const FAULT: i32 = 2;

type Output = Box<dyn Write + Send>;

/// What a caller gives to a program.
pub struct Program {
    /// The files that the program can read, in the order of their numbers.
    pub files: Vec<PathBuf>,
    /// The whole numbers that the program can read.
    pub parameters: Vec<i64>,
    /// Stream 1 of the program.
    pub output: Output,
    /// Stream 2 of the program, which also gets the reason of a trap.
    pub errors: Output,
}

/// The status that a program gives to `finish`.
#[derive(Debug)]
struct Finished(i32);

impl std::fmt::Display for Finished {
    fn fmt(&self, formatter: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(formatter, "the program finished with status {}", self.0)
    }
}

impl std::error::Error for Finished {}

struct Host {
    module: Module,
    memories: BTreeMap<String, SharedMemory>,
    files: Vec<PathBuf>,
    parameters: Vec<i64>,
    output: Mutex<Output>,
    errors: Mutex<Output>,
    claimed: AtomicI64,
    faulted: AtomicBool,
}

struct Guest {
    host: Arc<Host>,
    files: BTreeMap<usize, File>,
    is_worker: bool,
}

/// Runs the `main` export of a program and returns its exit status. A
/// status is an error of the program. An `Err` is a program that cannot
/// start.
pub fn run(bytes: &[u8], program: Program) -> Result<i32, String> {
    let engine = engine()?;
    let module = Module::new(&engine, bytes)
        .map_err(|error| format!("cannot compile the Wasm program: {error}"))?;
    let memories = shared_memories(&engine, &module)?;
    let host = Arc::new(Host {
        module,
        memories,
        files: program.files,
        parameters: program.parameters,
        output: Mutex::new(program.output),
        errors: Mutex::new(program.errors),
        claimed: AtomicI64::new(0),
        faulted: AtomicBool::new(false),
    });
    let status = std::thread::scope(|scope| {
        thread()
            .spawn_scoped(scope, || start(&host, None))
            .map_err(|error| format!("cannot start the Wasm program: {error}"))?
            .join()
            .map_err(|_panic| String::from("the thread of the Wasm program stopped"))
    })?;
    Ok(if host.faulted.load(Ordering::SeqCst) {
        FAULT
    } else {
        status
    })
}

fn engine() -> Result<Engine, String> {
    let mut config = Config::new();
    config
        .wasm_threads(true)
        .shared_memory(true)
        .wasm_multi_memory(true)
        .wasm_bulk_memory(true)
        .cranelift_opt_level(OptLevel::Speed)
        .compiler_inlining(Inlining::Yes)
        .memory_may_move(false)
        .memory_reservation(MEMORY_BYTES)
        .memory_guard_size(MEMORY_BYTES)
        .async_stack_size(STACK_BYTES)
        .max_wasm_stack(STACK_BYTES - HOST_STACK_BYTES);
    Engine::new(&config).map_err(|error| format!("cannot start the Wasm compiler: {error}"))
}

fn thread() -> std::thread::Builder {
    std::thread::Builder::new()
        .name(String::from("lucash-wasm"))
        .stack_size(STACK_BYTES)
}

fn shared_memories(
    engine: &Engine,
    module: &Module,
) -> Result<BTreeMap<String, SharedMemory>, String> {
    let mut memories = BTreeMap::new();
    for import in module.imports() {
        let ExternType::Memory(kind) = import.ty() else {
            continue;
        };
        if import.module() != HOST || !kind.is_shared() {
            return Err(format!(
                "the Wasm program imports a memory that is not shared: {}",
                import.name()
            ));
        }
        let memory = SharedMemory::new(engine, kind)
            .map_err(|error| format!("cannot reserve a shared memory: {error}"))?;
        memories.insert(String::from(import.name()), memory);
    }
    Ok(memories)
}

/// Runs `main`, or `worker` with its number, in a new instance.
fn start(host: &Arc<Host>, worker: Option<i64>) -> i32 {
    match enter(host, worker) {
        Ok(status) => exit_status(status),
        Err(error) => match error.downcast_ref::<Finished>() {
            Some(Finished(status)) => *status,
            None => fault(host, &error),
        },
    }
}

/// A status that is too large is a fault. A negative status stays negative.
fn exit_status(status: i64) -> i32 {
    i32::try_from(status.max(-1)).unwrap_or(FAULT)
}

fn fault(host: &Host, error: &Error) -> i32 {
    host.faulted.store(true, Ordering::SeqCst);
    let reason = format!("the Wasm program stopped: {}\n", error.root_cause());
    drop(host.write(2, reason.as_bytes()));
    FAULT
}

fn enter(host: &Arc<Host>, worker: Option<i64>) -> Result<i64, Error> {
    let guest = Guest {
        host: Arc::clone(host),
        files: BTreeMap::new(),
        is_worker: worker.is_some(),
    };
    let mut store = Store::new(host.module.engine(), guest);
    let instance = instantiate(host, &mut store)?;
    match worker {
        None => instance
            .get_typed_func::<(), i64>(&mut store, "main")?
            .call(&mut store, ()),
        Some(number) => instance
            .get_typed_func::<i64, i64>(&mut store, "worker")?
            .call(&mut store, number),
    }
}

impl Host {
    /// Writes to stream 1 or 2, with no other text between the bytes.
    fn write(&self, stream: i64, bytes: &[u8]) -> Result<(), Error> {
        let target = match stream {
            1 => &self.output,
            2 => &self.errors,
            _ => return Err(Error::msg("a program can write to stream 1 or 2")),
        };
        let mut output = target.lock().unwrap_or_else(PoisonError::into_inner);
        output.write_all(bytes)?;
        output.flush()?;
        drop(output);
        Ok(())
    }
}
