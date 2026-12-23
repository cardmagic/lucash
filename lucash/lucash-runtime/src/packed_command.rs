//! Current-shell commands for a bounded immutable packed arena.

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions,
    builtins::{
        Builtin, ContentOptions, ContentType, Invocation, ParseArgs, Registration, UsageError,
    },
    env::EnvironmentScope,
    variables::{ShellValue, ShellValueLiteral, ShellValueUnsetType, ShellVariable},
};

use crate::{
    packed_arena::{MAX_WIDTH, PackedArena},
    place::{Place, fail},
};

#[derive(Debug, Default)]
struct CurrentArena(Option<PackedArena>);

impl Clone for CurrentArena {
    fn clone(&self) -> Self {
        Self::default()
    }
}

struct PackedCommand<const OP: u8> {
    words: Vec<String>,
}

impl<const OP: u8> ParseArgs for PackedCommand<OP> {
    fn content(
        name: &str,
        _kind: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: bounded immutable packed numeric records"))
    }
    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        Ok(Self {
            words: invocation.args().iter().map(ToString::to_string).collect(),
        })
    }
}

impl<SE: ShellExtensions, const OP: u8> Builtin<SE> for PackedCommand<OP> {
    type Error = brush_core::Error;
    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.run(&mut context))
    }
}

fn now(state: &mut CurrentArena) -> Result<&mut PackedArena, String> {
    state
        .0
        .as_mut()
        .ok_or_else(|| String::from("packed arena not open in this shell"))
}

/// Parse an exact unsigned packed integer.
pub fn number(text: &str) -> Result<u32, String> {
    if text.is_empty() || !text.bytes().all(|byte| byte.is_ascii_digit()) {
        return Err(String::from("expected an unsigned packed integer"));
    }
    text.parse::<u32>()
        .map_err(|_| String::from("packed integer out of range"))
}

/// Validate a plain output variable name, never an evaluated expression.
pub fn variable(text: &str) -> Result<&str, String> {
    let mut bytes = text.bytes();
    if !bytes
        .next()
        .is_some_and(|byte| byte == b'_' || byte.is_ascii_alphabetic())
        || !bytes.all(|byte| byte == b'_' || byte.is_ascii_alphanumeric())
    {
        return Err(String::from("expected a plain output variable name"));
    }
    Ok(text)
}

/// Parse a packed integer bounded by platform usize.
pub fn usize_of(text: &str) -> Result<usize, String> {
    usize::try_from(number(text)?)
        .map_err(|_| String::from("packed integer exceeds platform limit"))
}

fn numbers(words: &[String]) -> Result<Vec<u32>, String> {
    if words.len() > MAX_WIDTH {
        return Err(String::from("packed row field limit exceeded"));
    }
    words.iter().map(|word| number(word)).collect()
}

fn fold_arguments<'a>(
    arena: &mut PackedArena,
    words: &'a [String],
) -> Result<Vec<(&'a str, u32)>, String> {
    let [
        id_name,
        depth_name,
        flags_name,
        edges,
        binders,
        depth,
        flags,
        children @ ..,
    ] = words
    else {
        return Err(String::from("invalid packed fold arguments"));
    };
    let id_name = variable(id_name)?;
    let depth_name = variable(depth_name)?;
    let flags_name = variable(flags_name)?;
    if id_name == depth_name || id_name == flags_name || depth_name == flags_name {
        return Err(String::from("packed fold output names must differ"));
    }
    let refs = numbers(children)?;
    let (row_id, folded_depth, folded_flags) = arena.fold(
        [number(edges)?, number(binders)?],
        [number(depth)?, number(flags)?],
        &refs,
    )?;
    Ok(vec![
        (id_name, row_id),
        (depth_name, folded_depth),
        (flags_name, folded_flags),
    ])
}

impl<const OP: u8> PackedCommand<OP> {
    fn control<'a>(&'a self, state: &mut CurrentArena) -> Result<Vec<(&'a str, u32)>, String> {
        match (OP, self.words.as_slice()) {
            (0, [width, maximum]) => {
                if state.0.is_some() {
                    return Err(String::from("packed arena already open"));
                }
                state.0 = Some(PackedArena::new(usize_of(width)?, usize_of(maximum)?)?);
                Ok(Vec::new())
            }
            (1, [output, edges, row @ ..]) => {
                let output = variable(output)?;
                let fields = numbers(row)?;
                Ok(vec![(output, now(state)?.append(number(edges)?, &fields)?)])
            }
            (2, [output, row, field]) => Ok(vec![(
                variable(output)?,
                now(state)?.get(number(row)?, usize_of(field)?)?,
            )]),
            (3, []) => {
                now(state)?;
                state.0 = None;
                Ok(Vec::new())
            }
            (4, words) => fold_arguments(now(state)?, words),
            _ => Err(String::from("invalid packed command argument list")),
        }
    }

    fn run<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let values = match self.control(context.state_mut::<CurrentArena>()) {
            Ok(values) => values,
            Err(message) => return poison(context, &message),
        };
        if let Err(error) = store_outputs(context, &values) {
            return poison(context, &error.to_string());
        }
        Ok(ExecutionResult::success())
    }
}

/// Assign exact numeric outputs without invoking or evaluating shell text.
pub fn store_outputs<SE: ShellExtensions, V: ToString>(
    context: &mut ExecutionContext<'_, SE>,
    values: &[(&str, V)],
) -> Result<(), brush_core::Error> {
    let mut staged = Vec::with_capacity(values.len());
    let auto_export = context.shell.options().export_variables_on_modification;
    let env = context.shell.env_mut();
    for (name, value) in values {
        let mut variable = env.get(name).map_or_else(
            || ShellVariable::new(ShellValue::Unset(ShellValueUnsetType::Untyped)),
            |(_, variable)| variable.clone(),
        );
        variable.assign(ShellValueLiteral::Scalar(value.to_string()), false)?;
        if auto_export {
            variable.export();
        }
        staged.push((*name, variable));
    }
    for (name, variable) in staged {
        if let Some((_, target)) = env.get_mut(name) {
            *target = variable;
        } else {
            env.add(name, variable, EnvironmentScope::Global)?;
        }
    }
    Ok(())
}

fn poison<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    message: &str,
) -> Result<ExecutionResult, brush_core::Error> {
    context.state_mut::<CurrentArena>().0 = None;
    fail_at_command(context, message)
}

/// Report an error at the executing command's real source location.
pub fn fail_at_command<SE: ShellExtensions>(
    context: &ExecutionContext<'_, SE>,
    message: &str,
) -> Result<ExecutionResult, brush_core::Error> {
    let source = context.shell.call_stack().current_pos_as_source_info();
    let line = source.start.as_ref().map_or(1, |pos| pos.line).to_string();
    fail(
        context,
        &Place {
            file: &source.source,
            line: &line,
        },
        message,
    )
}

/// Registers packed arena commands in the current shell.
pub const fn builtins<SE: ShellExtensions>() -> [(&'static str, Registration<SE>); 5] {
    [
        ("packed_open", Registration::of::<PackedCommand<0>>()),
        ("packed_append", Registration::of::<PackedCommand<1>>()),
        ("packed_get", Registration::of::<PackedCommand<2>>()),
        ("packed_close", Registration::of::<PackedCommand<3>>()),
        ("packed_fold", Registration::of::<PackedCommand<4>>()),
    ]
}
