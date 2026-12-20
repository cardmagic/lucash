//! The `__lucash_signature_define` builtin. The translator puts a call of it
//! in front of each typed function, so the runtime gets the parameters where
//! the definition runs: in a file, in `eval`, or at the prompt. The hook of
//! definitions then records them under the name that the function gets.

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_syntax::ParameterRecord;

const USAGE: &str = "usage: __lucash_signature_define NAME [PARAMETER TYPE KIND DEFAULT]...";

/// The name and the parameters of the typed function that the shell defines
/// next.
#[derive(Clone, Default)]
pub struct Pending(Option<(String, Vec<ParameterRecord>)>);

/// Keeps the parameters of a typed function until the shell defines it.
pub struct SignatureDefine {
    name: String,
    parameters: Vec<ParameterRecord>,
}

impl ParseArgs for SignatureDefine {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: records the parameters of a typed lucash function"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let (name, fields) = words.split_first().ok_or_else(|| UsageError::new(USAGE))?;
        let (groups, rest) = fields.as_chunks::<4>();
        if !rest.is_empty() {
            return Err(UsageError::new(USAGE));
        }
        let parameters = groups.iter().map(parameter).collect();
        Ok(Self {
            name: name.clone(),
            parameters,
        })
    }
}

fn parameter([name, type_text, kind, default]: &[String; 4]) -> ParameterRecord {
    ParameterRecord {
        name: name.clone(),
        type_text: type_text.clone(),
        kind: kind.clone(),
        default: default.clone(),
    }
}

impl<SE: ShellExtensions> Builtin<SE> for SignatureDefine {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        crate::modules::install_hooks(context.shell);
        context
            .shell
            .set_builtin_state(Pending(Some((self.name, self.parameters))));
        std::future::ready(Ok(ExecutionResult::success()))
    }
}

/// Returns the parameters that the call in front of the definition of
/// `name` kept, and forgets them. Returns `None` for a function without
/// such a call.
pub fn take<SE: ShellExtensions>(
    shell: &mut Shell<SE>,
    name: &str,
) -> Option<Vec<ParameterRecord>> {
    let Pending(Some((pending, parameters))) = shell.builtin_state::<Pending>().cloned()? else {
        return None;
    };
    if pending != name {
        return None;
    }
    shell.set_builtin_state(Pending(None));
    Some(parameters)
}
