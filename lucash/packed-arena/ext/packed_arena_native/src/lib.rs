//! Thin Ruby bindings over the shared bounded Rust term arena.
use std::cell::{Ref, RefCell, RefMut};

use magnus::{Error, Ruby, function, method, prelude::*};
use packed_arena::packed_terms::{PackedTerms, Shape, TermKey};

#[magnus::wrap(class = "PackedArena::NativeArena", free_immediately)]
struct NativeArena(RefCell<Option<PackedTerms>>);

impl NativeArena {
    fn terms(&self, ruby: &Ruby) -> Result<Ref<'_, PackedTerms>, Error> {
        let inner = self
            .0
            .try_borrow()
            .map_err(|_| argument_error(ruby, "arena already borrowed"))?;
        Ref::filter_map(inner, Option::as_ref)
            .map_err(|_| Error::new(ruby.exception_io_error(), "arena is closed"))
    }

    fn terms_mut(&self, ruby: &Ruby) -> Result<RefMut<'_, PackedTerms>, Error> {
        let inner = self
            .0
            .try_borrow_mut()
            .map_err(|_| argument_error(ruby, "arena already borrowed"))?;
        RefMut::filter_map(inner, Option::as_mut)
            .map_err(|_| Error::new(ruby.exception_io_error(), "arena is closed"))
    }
}

fn argument_error(ruby: &Ruby, message: impl Into<String>) -> Error {
    Error::new(ruby.exception_arg_error(), message.into())
}

fn new(ruby: &Ruby, maximum: usize) -> Result<NativeArena, Error> {
    PackedTerms::new(maximum)
        .map(|terms| NativeArena(RefCell::new(Some(terms))))
        .map_err(|message| argument_error(ruby, message))
}

fn count(ruby: &Ruby, arena: &NativeArena) -> Result<usize, Error> {
    Ok(arena.terms(ruby)?.len())
}

fn closed(ruby: &Ruby, arena: &NativeArena) -> Result<bool, Error> {
    arena
        .0
        .try_borrow()
        .map(|inner| inner.is_none())
        .map_err(|_| argument_error(ruby, "arena already borrowed"))
}

fn close(ruby: &Ruby, arena: &NativeArena) -> Result<(), Error> {
    let inner = arena
        .0
        .try_borrow_mut()
        .map_err(|_| argument_error(ruby, "arena already borrowed"))?
        .take();
    drop(inner);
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
    arena
        .terms_mut(ruby)?
        .append(
            TermKey {
                tag,
                fields: [first, second, third],
                shape,
            },
            flags,
        )
        .map_err(|message| argument_error(ruby, message))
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
    let term = arena
        .terms(ruby)?
        .row(id)
        .map_err(|message| argument_error(ruby, message))?;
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
    let result = arena
        .terms_mut(ruby)?
        .lift_bounded(id, [cutoff, amount, max_depth], &mut fuel)
        .map_err(|message| argument_error(ruby, message))?;
    Ok(vec![u64::from(result), fuel])
}

fn substitute(
    ruby: &Ruby,
    arena: &NativeArena,
    params: [u32; 3],
    mut fuel: u64,
) -> Result<Vec<u64>, Error> {
    let [id, replacement, max_depth] = params;
    let result = arena
        .terms_mut(ruby)?
        .substitute_bounded(id, [replacement, max_depth], &mut fuel)
        .map_err(|message| argument_error(ruby, message))?;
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
