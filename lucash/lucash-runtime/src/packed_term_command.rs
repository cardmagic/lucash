//! Experimental current-shell interface for generic structural term rows.

mod app_batch;
mod values;
use values::{counts, row};

use crate::{
    packed_command::{fail_at_command, number, store_outputs, usize_of, variable},
    packed_terms::{CacheAdmission, ExternalKey, PackedTerms, Shape, TermKey},
};
use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{
        Builtin, ContentOptions, ContentType, Invocation, ParseArgs, Registration, UsageError,
    },
};

#[derive(Debug, Default)]
struct Terms(Option<PackedTerms>);
impl Clone for Terms {
    fn clone(&self) -> Self {
        Self::default()
    }
}

struct TermCommand<const OP: u8> {
    words: Vec<String>,
}

impl<const OP: u8> ParseArgs for TermCommand<OP> {
    fn content(
        name: &str,
        _kind: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: bounded generic structural expression arena"
        ))
    }
    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        Ok(Self {
            words: invocation.args().iter().map(ToString::to_string).collect(),
        })
    }
}

impl<SE: ShellExtensions, const OP: u8> Builtin<SE> for TermCommand<OP> {
    type Error = brush_core::Error;
    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.run(&mut context))
    }
}

fn opened(state: &mut Terms) -> Result<&mut PackedTerms, String> {
    state
        .0
        .as_mut()
        .ok_or_else(|| String::from("packed terms arena not open in this shell"))
}

fn shape(kind: u32, edges: u32, binders: u32) -> Result<Shape, String> {
    match (kind, edges, binders) {
        (0, 0, 0) => Ok(Shape::Variable),
        (1, 0, 0) => Ok(Shape::Opaque),
        (2, 1..=7, 0..=7) => Ok(Shape::Composite {
            edges: u8::try_from(edges).map_err(|_| "bad edge mask")?,
            binders: u8::try_from(binders).map_err(|_| "bad binder mask")?,
        }),
        _ => Err(String::from("bad packed term shape")),
    }
}

#[derive(Clone, Copy)]
enum AppendKind {
    Source,
    Generated,
}

fn append<'a>(
    arena: &mut PackedTerms,
    words: &'a [String],
    generated: AppendKind,
) -> Result<Vec<(&'a str, u64)>, String> {
    let [
        output,
        tag,
        kind,
        edges,
        binders,
        first,
        second,
        third,
        flags,
        tail @ ..,
    ] = words
    else {
        return Err(String::from("invalid packed term append arguments"));
    };
    let key = TermKey {
        tag: number(tag)?,
        fields: [number(first)?, number(second)?, number(third)?],
        shape: shape(number(kind)?, number(edges)?, number(binders)?)?,
    };
    let id = match (generated, tail) {
        (AppendKind::Source, []) => arena.append(key, number(flags)?)?,
        (AppendKind::Generated, [cache]) if number(cache)? <= 1 => arena.generated_row(
            key,
            number(flags)?,
            if number(cache)? == 1 {
                CacheAdmission::Cache
            } else {
                CacheAdmission::Skip
            },
        )?,
        _ => return Err(String::from("invalid packed term cache admission flag")),
    };
    Ok(vec![(variable(output)?, u64::from(id))])
}

fn rewrite<'a>(
    arena: &mut PackedTerms,
    words: &'a [String],
    op: u8,
) -> Result<Vec<(&'a str, u64)>, String> {
    let [output, balance, id, cutoff, value, fuel, depth @ ..] = words else {
        return Err(String::from("invalid packed term rewrite arguments"));
    };
    let output = variable(output)?;
    let balance = variable(balance)?;
    if output == balance {
        return Err(String::from("packed rewrite output names must differ"));
    }
    let mut remaining = u64::from(number(fuel)?);
    let limit = match depth {
        [] => 100,
        [limit] => number(limit)?,
        _ => return Err(String::from("invalid packed recursion ceiling")),
    };
    let result = match op {
        2 => arena.lift_bounded(
            number(id)?,
            [number(cutoff)?, number(value)?, limit],
            &mut remaining,
        )?,
        3 if number(cutoff)? == 0 => {
            arena.substitute_bounded(number(id)?, [number(value)?, limit], &mut remaining)?
        }
        15 => arena.lift_deep_bounded(
            number(id)?,
            [number(cutoff)?, number(value)?, limit],
            &mut remaining,
        )?,
        16 if number(cutoff)? == 0 => {
            arena.substitute_deep_bounded(number(id)?, [number(value)?, limit], &mut remaining)?
        }
        _ => return Err(String::from("invalid packed term rewrite mode")),
    };
    Ok(vec![(output, u64::from(result)), (balance, remaining)])
}

fn install_arena<'a>(
    state: &mut Terms,
    op: u8,
    maximum: &str,
) -> Result<Vec<(&'a str, u64)>, String> {
    if matches!(op, 0 | 12) && state.0.is_some() {
        return Err(String::from("packed terms arena already open"));
    }
    let maximum = usize_of(maximum)?;
    state.0 = Some(if matches!(op, 12 | 13) {
        PackedTerms::new_compact(maximum)?
    } else {
        PackedTerms::new(maximum)?
    });
    Ok(Vec::new())
}

impl<const OP: u8> TermCommand<OP> {
    fn control<'a>(&'a self, state: &mut Terms) -> Result<Vec<(&'a str, u64)>, String> {
        match (OP, self.words.as_slice()) {
            (0 | 11 | 12 | 13, [maximum]) => install_arena(state, OP, maximum),
            (1, words) => append(opened(state)?, words, AppendKind::Source),
            (8, words) => append(opened(state)?, words, AppendKind::Generated),
            (9, words) => counts(opened(state)?, words),
            (10, [new]) if number(new)? <= 1 => {
                opened(state)?.external_rewrite(if number(new)? == 1 {
                    ExternalKey::New
                } else {
                    ExternalKey::Existing
                });
                Ok(Vec::new())
            }
            (2 | 3 | 15 | 16, words) => rewrite(opened(state)?, words, OP),
            (4, words) => row(opened(state)?, words),
            (6, [output]) => Ok(vec![(
                variable(output)?,
                u64::try_from(opened(state)?.len())
                    .map_err(|_| "packed term count exceeds integer limit")?,
            )]),
            (7, []) => {
                opened(state)?.refresh();
                Ok(Vec::new())
            }
            (5, []) => {
                opened(state)?;
                state.0 = None;
                Ok(Vec::new())
            }
            _ => Err(String::from("invalid packed term command argument list")),
        }
    }
    fn run<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        if OP == 14 {
            return match app_batch::run(context, &self.words) {
                Ok(()) => Ok(ExecutionResult::success()),
                Err(message) => poison(context, &message),
            };
        }
        let values = match self.control(context.state_mut::<Terms>()) {
            Ok(values) => values,
            Err(message) => return poison(context, &message),
        };
        if let Err(error) = store_outputs(context, &values) {
            return poison(context, &error.to_string());
        }
        Ok(ExecutionResult::success())
    }
}

fn poison<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    message: &str,
) -> Result<ExecutionResult, brush_core::Error> {
    context.state_mut::<Terms>().0 = None;
    fail_at_command(context, message)
}

/// Registers the experimental local structural term commands.
pub const fn builtins<SE: ShellExtensions>() -> [(&'static str, Registration<SE>); 15] {
    [
        ("packed_terms_open", Registration::of::<TermCommand<0>>()),
        ("packed_terms_reset", Registration::of::<TermCommand<11>>()),
        (
            "packed_terms_open_compact",
            Registration::of::<TermCommand<12>>(),
        ),
        (
            "packed_terms_reset_compact",
            Registration::of::<TermCommand<13>>(),
        ),
        (
            "packed_terms_append_app_batch",
            Registration::of::<TermCommand<14>>(),
        ),
        ("packed_terms_append", Registration::of::<TermCommand<1>>()),
        ("packed_terms_lift", Registration::of::<TermCommand<2>>()),
        (
            "packed_terms_substitute",
            Registration::of::<TermCommand<3>>(),
        ),
        ("packed_terms_row", Registration::of::<TermCommand<4>>()),
        ("packed_terms_close", Registration::of::<TermCommand<5>>()),
        ("packed_terms_count", Registration::of::<TermCommand<6>>()),
        ("packed_terms_refresh", Registration::of::<TermCommand<7>>()),
        (
            "packed_terms_generated",
            Registration::of::<TermCommand<8>>(),
        ),
        ("packed_terms_counts", Registration::of::<TermCommand<9>>()),
        (
            "packed_terms_external_rewrite",
            Registration::of::<TermCommand<10>>(),
        ),
    ]
}

/// Explicit deep traversal commands; the ordinary entry points retain cap 100.
pub const fn deep_builtins<SE: ShellExtensions>() -> [(&'static str, Registration<SE>); 2] {
    [
        (
            "packed_terms_lift_deep",
            Registration::of::<TermCommand<15>>(),
        ),
        (
            "packed_terms_substitute_deep",
            Registration::of::<TermCommand<16>>(),
        ),
    ]
}
