//! Thin Ruby bindings over the shared bounded Rust term arena.
use std::cell::{Cell, RefCell};

use magnus::{DataTypeFunctions, Error, Ruby, TypedData, function, method, prelude::*};
use packed_arena::packed_terms::{PackedTerms, Shape, TermKey};

/// An arena and the count of its native bytes that Ruby's GC knows about.
///
/// The type does not use `free_immediately`: `free` calls Ruby, so Ruby must
/// run it as a deferred finalizer and not during a sweep.
#[derive(TypedData)]
#[magnus(class = "PackedArena::NativeArena", size)]
struct NativeArena {
    terms: RefCell<Option<PackedTerms>>,
    reported: Cell<usize>,
}

impl DataTypeFunctions for NativeArena {
    fn free(self: Box<Self>) {
        if let Ok(ruby) = Ruby::get() {
            self.report(&ruby, 0);
        }
    }

    fn size(&self) -> usize {
        size_of::<Self>() + self.reported.get()
    }
}

impl NativeArena {
    fn report(&self, ruby: &Ruby, bytes: usize) {
        let previous = self.reported.replace(bytes);
        if bytes != previous {
            ruby.gc_adjust_memory_usage(bytes.cast_signed() - previous.cast_signed());
        }
    }

    /// Runs `operation`, which must not call Ruby, on the open arena. The borrow
    /// ends before this function reports memory or builds an error.
    fn with_terms<T>(
        &self,
        ruby: &Ruby,
        operation: impl FnOnce(&mut PackedTerms) -> Result<T, String>,
    ) -> Result<T, Error> {
        let outcome = match self.terms.try_borrow_mut() {
            Ok(mut slot) => slot.as_mut().map(|terms| {
                let result = operation(terms);
                (result, terms.memory_usage().total())
            }),
            Err(_) => return Err(borrowed_error(ruby)),
        };
        let Some((result, bytes)) = outcome else {
            return Err(Error::new(ruby.exception_io_error(), "arena is closed"));
        };
        self.report(ruby, bytes);
        result.map_err(|message| argument_error(ruby, message))
    }
}

fn argument_error(ruby: &Ruby, message: impl Into<String>) -> Error {
    Error::new(ruby.exception_arg_error(), message.into())
}

fn borrowed_error(ruby: &Ruby) -> Error {
    argument_error(ruby, "arena already borrowed")
}

fn new(ruby: &Ruby, maximum: usize) -> Result<NativeArena, Error> {
    let terms = PackedTerms::new(maximum).map_err(|message| argument_error(ruby, message))?;
    Ok(NativeArena {
        terms: RefCell::new(Some(terms)),
        reported: Cell::new(0),
    })
}

fn count(ruby: &Ruby, arena: &NativeArena) -> Result<usize, Error> {
    arena.with_terms(ruby, |terms| Ok(terms.len()))
}

fn closed(ruby: &Ruby, arena: &NativeArena) -> Result<bool, Error> {
    arena
        .terms
        .try_borrow()
        .map(|slot| slot.is_none())
        .map_err(|_| borrowed_error(ruby))
}

fn close(ruby: &Ruby, arena: &NativeArena) -> Result<(), Error> {
    let released = match arena.terms.try_borrow_mut() {
        Ok(mut slot) => slot.take(),
        Err(_) => return Err(borrowed_error(ruby)),
    };
    drop(released);
    arena.report(ruby, 0);
    Ok(())
}

fn append(ruby: &Ruby, arena: &NativeArena, row: [u32; 4], layout: [u32; 4]) -> Result<u32, Error> {
    let [tag, first, second, third] = row;
    let [code, edges, binders, flags] = layout;
    let shape = match (code, edges, binders) {
        (0, 0, 0) => Shape::Variable,
        (1, 0, 0) => Shape::Opaque,
        (2, 1..=7, 0..=7) => Shape::Composite {
            edges: u8::try_from(edges).map_err(|_| argument_error(ruby, "invalid edge mask"))?,
            binders: u8::try_from(binders)
                .map_err(|_| argument_error(ruby, "invalid binder mask"))?,
        },
        _ => return Err(argument_error(ruby, "invalid structural shape")),
    };
    let key = TermKey {
        tag,
        fields: [first, second, third],
        shape,
    };
    arena.with_terms(ruby, |terms| terms.append(key, flags))
}

fn variable(ruby: &Ruby, arena: &NativeArena, index: u32) -> Result<u32, Error> {
    append(ruby, arena, [0, index, 0, 0], [0, 0, 0, 0])
}

fn opaque(ruby: &Ruby, arena: &NativeArena, value: u32, flags: u32) -> Result<u32, Error> {
    append(ruby, arena, [1, value, 0, 0], [1, 0, 0, flags])
}

fn lambda(ruby: &Ruby, arena: &NativeArena, domain: u32, body: u32) -> Result<u32, Error> {
    append(ruby, arena, [2, domain, body, 0], [2, 3, 2, 0])
}

fn application(ruby: &Ruby, arena: &NativeArena, callee: u32, argument: u32) -> Result<u32, Error> {
    append(ruby, arena, [3, callee, argument, 0], [2, 3, 0, 0])
}

fn row(ruby: &Ruby, arena: &NativeArena, id: u32) -> Result<Vec<u32>, Error> {
    let term = arena.with_terms(ruby, |terms| terms.row(id))?;
    let [shape, edges, binders] = match term.key.shape {
        Shape::Variable => [0, 0, 0],
        Shape::Opaque => [1, 0, 0],
        Shape::Composite { edges, binders } => [2, u32::from(edges), u32::from(binders)],
    };
    let [first, second, third] = term.key.fields;
    Ok(vec![
        term.key.tag,
        first,
        second,
        third,
        shape,
        edges,
        binders,
        term.free_depth,
        term.flags,
    ])
}

fn lift(
    ruby: &Ruby,
    arena: &NativeArena,
    params: [u32; 4],
    mut fuel: u64,
) -> Result<Vec<u64>, Error> {
    let [id, cutoff, amount, max_depth] = params;
    let result = arena.with_terms(ruby, |terms| {
        terms.lift_bounded(id, [cutoff, amount, max_depth], &mut fuel)
    })?;
    Ok(vec![u64::from(result), fuel])
}

fn substitute(
    ruby: &Ruby,
    arena: &NativeArena,
    params: [u32; 3],
    mut fuel: u64,
) -> Result<Vec<u64>, Error> {
    let [id, replacement, max_depth] = params;
    let result = arena.with_terms(ruby, |terms| {
        terms.substitute_bounded(id, [replacement, max_depth], &mut fuel)
    })?;
    Ok(vec![u64::from(result), fuel])
}

#[magnus::init]
fn init(ruby: &Ruby) -> Result<(), Error> {
    let module = ruby.define_module("PackedArena")?;
    let class = module.define_class("NativeArena", ruby.class_object())?;
    class.define_singleton_method("new", function!(new, 1))?;
    class.define_method("count", method!(count, 0))?;
    class.define_method("closed?", method!(closed, 0))?;
    class.define_method("close", method!(close, 0))?;
    class.define_method("append", method!(append, 2))?;
    class.define_method("variable", method!(variable, 1))?;
    class.define_method("opaque", method!(opaque, 2))?;
    class.define_method("lambda", method!(lambda, 2))?;
    class.define_method("application", method!(application, 2))?;
    class.define_method("row", method!(row, 1))?;
    class.define_method("lift", method!(lift, 2))?;
    class.define_method("substitute", method!(substitute, 2))?;
    Ok(())
}
