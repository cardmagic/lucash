//! Evaluation in a shell: each command substitution and each call runs in
//! the shell when the evaluation reaches it.

use std::fs::File;

use brush_core::{
    ExecutionContext, ExecutionResult, ShellExtensions, SourceInfo, openfiles::OpenFile,
};
use lucash_syntax::expression::Expression;

use crate::{
    effects::{Effect, Recorder},
    evaluate::evaluate,
    shell_names::ShellNames,
    value::Value,
};

/// The end of an evaluation in a shell.
pub enum Evaluated {
    /// The value of the expression.
    Value(Value),
    /// The error of the evaluation.
    Failed(String),
    /// A call that stopped the shell, such as a function that ran `exit`.
    Stopped(ExecutionResult),
}

/// Evaluates an expression with the variables of the shell. Each effect
/// runs once, when the evaluation reaches it.
pub async fn evaluate_in_shell<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    expression: &Expression,
) -> Result<Evaluated, brush_core::Error> {
    let mut values = Vec::new();
    loop {
        let result = {
            let shell_names = ShellNames::new(context.shell);
            evaluate(expression, &Recorder::new(&values, &shell_names))
        };
        let effect = match result {
            Ok(value) => return Ok(Evaluated::Value(value)),
            Err(error) => match error.pending() {
                Some(effect) => effect.clone(),
                None => return Ok(Evaluated::Failed(error.to_string())),
            },
        };
        match run(context, effect).await? {
            Evaluated::Value(value) => values.push(value),
            ended @ (Evaluated::Failed(_) | Evaluated::Stopped(_)) => return Ok(ended),
        }
    }
}

async fn run<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    effect: Effect,
) -> Result<Evaluated, brush_core::Error> {
    match effect {
        Effect::Command(command) => {
            let output =
                brush_core::command_output(context.shell, &context.params, command).await?;
            Ok(Evaluated::Value(Value::Text(
                output.trim_end_matches('\n').to_owned(),
            )))
        }
        Effect::Call { name, words } => run_call(context, &name, &words).await,
    }
}

/// Runs a call in the current shell. The return type `boolean` gives the
/// exit status, and its output goes to the standard output. Another type
/// gives the output, converted to the type.
async fn run_call<SE: ShellExtensions>(
    context: &mut ExecutionContext<'_, SE>,
    name: &str,
    words: &[String],
) -> Result<Evaluated, brush_core::Error> {
    let return_type = return_type_of(context, name);
    let command = command_text(name, words);
    let source = SourceInfo::from(crate::modules::current_file(context.shell));
    if return_type == "boolean" {
        let params = context.params.clone();
        let result = context.shell.run_string(command, &source, &params).await?;
        let status = u8::from(result.exit_code);
        return Ok(stopped(result).unwrap_or(Evaluated::Value(Value::Boolean(status == 0))));
    }
    let path = crate::capture::output_path();
    let file = File::options()
        .create_new(true)
        .read(true)
        .write(true)
        .open(&path)?;
    let mut params = context.params.clone();
    params.set_fd(1, OpenFile::from(file));
    let result = context.shell.run_string(command, &source, &params).await;
    let output = std::fs::read_to_string(&path).unwrap_or_default();
    std::fs::remove_file(&path)?;
    Ok(stopped(result?).unwrap_or_else(|| {
        crate::call_value::converted(name, &return_type, output.trim_end_matches('\n'))
    }))
}

fn stopped(result: ExecutionResult) -> Option<Evaluated> {
    (!result.is_normal_flow()).then_some(Evaluated::Stopped(result))
}

/// Returns the return type of the function that a call runs, or empty text
/// for a function without one and for a command.
fn return_type_of<SE: ShellExtensions>(context: &ExecutionContext<'_, SE>, name: &str) -> String {
    let function = crate::modules::resolve(context.shell, name).unwrap_or_else(|| name.to_owned());
    if is_wasm_function(context.shell, &function) {
        return String::from("number");
    }
    let defined = function.rsplit("::").next().unwrap_or(&function);
    lucash_syntax::session::return_type(defined).unwrap_or_default()
}

fn is_wasm_function<SE: ShellExtensions>(shell: &brush_core::Shell<SE>, name: &str) -> bool {
    let Some(registration) = shell.funcs().get(name) else {
        return false;
    };
    shell
        .builtin_state::<crate::wasm_extensions::WasmModules>()
        .is_some_and(|modules| modules.get(&registration.source().source).is_some())
}

/// Returns the bash text of a call: the name and each word in single
/// quotes.
fn command_text(name: &str, words: &[String]) -> String {
    std::iter::once(name)
        .chain(words.iter().map(String::as_str))
        .map(|word| format!("'{}'", word.replace('\'', "'\\''")))
        .collect::<Vec<_>>()
        .join(" ")
}
