//! The `__lucash_signature` builtin: it prints the parameters of a typed
//! function as JSON, so that the standard library can read a signature. For
//! example, `std:cli` maps the options of a command line to the parameters
//! of a function.

use std::{collections::BTreeMap, io::Write as _};

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_syntax::session::{self, ParameterRecord};

use crate::{json, value::Value};

const USAGE: &str = "usage: __lucash_signature NAME";

/// The parameters of each typed function of a shell, by the name that the
/// function got at its definition. A function of a module has the prefix of
/// its module, so two functions with the same name in two files stay apart.
#[derive(Clone, Default)]
pub struct Signatures(BTreeMap<String, Vec<ParameterRecord>>);

/// Records the parameters of a function at its definition. The translator
/// keeps the parameters of the file that it translated last, which is the
/// file that defines the function now.
pub fn record<SE: ShellExtensions>(
    shell: &mut Shell<SE>,
    function: &str,
    parameters: Option<Vec<ParameterRecord>>,
) {
    let Some(parameters) = parameters else {
        return;
    };
    let mut signatures = shell
        .builtin_state::<Signatures>()
        .cloned()
        .unwrap_or_default();
    signatures.0.insert(function.to_owned(), parameters);
    shell.set_builtin_state(signatures);
}

/// Records each typed function that the shell defined before the hook of
/// definitions existed.
pub fn record_defined<SE: ShellExtensions>(shell: &mut Shell<SE>) {
    let functions: Vec<(String, String)> = shell
        .funcs()
        .iter()
        .map(|(name, registration)| (name.clone(), registration.source().source.clone()))
        .collect();
    for (name, file) in functions {
        let parameters = parameters_in(shell, &file, &name);
        record(shell, &name, parameters);
    }
}

/// Returns the parameters that the translator recorded for a typed function
/// `name` of `file`, the source of a definition. A file has the canonical
/// path that the gate gave to the translator, and a program without a file
/// has the empty key.
pub fn parameters_in<SE: ShellExtensions>(
    shell: &Shell<SE>,
    file: &str,
    name: &str,
) -> Option<Vec<ParameterRecord>> {
    let key = if file.is_empty() {
        String::new()
    } else {
        shell
            .working_dir()
            .join(file)
            .canonicalize()
            .map(|path| session::source_key(Some(&path)))
            .unwrap_or_default()
    };
    session::signature_in(&key, name)
}

/// Prints `{"file": …, "parameters": […]}` for the typed function that a
/// call of NAME runs. The file is the file that defines the function, for
/// the aliases of its types. A name without a typed signature gives status
/// 1.
pub struct SignatureLookup {
    name: String,
}

impl ParseArgs for SignatureLookup {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!(
            "{name}: prints the parameters of a typed lucash function"
        ))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [name] = <[String; 1]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self { name })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for SignatureLookup {
    type Error = brush_core::Error;

    fn execute(
        self,
        context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.lookup(&context))
    }
}

impl SignatureLookup {
    fn lookup<SE: ShellExtensions>(
        &self,
        context: &ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let function =
            crate::modules::resolve(context.shell, &self.name).unwrap_or_else(|| self.name.clone());
        let defined = function.rsplit("::").next().unwrap_or(&function);
        let recorded = context
            .shell
            .builtin_state::<Signatures>()
            .and_then(|signatures| signatures.0.get(&function))
            .cloned();
        let found = context
            .shell
            .funcs()
            .get(&function)
            .and_then(|registration| {
                let file = &registration.source().source;
                let parameters =
                    recorded.or_else(|| parameters_in(context.shell, file, defined))?;
                Some((registration, parameters))
            });
        let Some((registration, parameters)) = found else {
            writeln!(context.stderr(), "`{}` has no typed signature", self.name)?;
            return Ok(ExecutionResult::new(1));
        };
        let file = registration.source().source.clone();
        writeln!(
            context.stdout(),
            "{}",
            json::text(&signature_value(file, &parameters))
        )?;
        Ok(ExecutionResult::success())
    }
}

fn signature_value(file: String, parameters: &[ParameterRecord]) -> Value {
    let parameters = parameters.iter().map(parameter_value).collect();
    Value::Record(vec![
        (String::from("file"), Value::Text(file)),
        (String::from("parameters"), Value::Array(parameters)),
    ])
}

fn parameter_value(parameter: &ParameterRecord) -> Value {
    Value::Record(vec![
        (
            String::from("default"),
            Value::Text(parameter.default.clone()),
        ),
        (String::from("kind"), Value::Text(parameter.kind.to_owned())),
        (String::from("name"), Value::Text(parameter.name.clone())),
        (
            String::from("type"),
            Value::Text(parameter.type_text.clone()),
        ),
    ])
}
