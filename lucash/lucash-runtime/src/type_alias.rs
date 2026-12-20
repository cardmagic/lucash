//! Type aliases: the `__lucash_type_alias` builtin, and the aliases that
//! each file sees.
//!
//! An alias belongs to the scopes of an import (section 9.3): the file that
//! declares it, and each file that sources that file. An alias at the
//! prompt or in a startup file is global. `export type` lets an import bind
//! the alias in another file.

use std::collections::HashMap;

use brush_core::{
    ExecutionContext, ExecutionResult, Shell, ShellExtensions,
    builtins::{Builtin, ContentOptions, ContentType, Invocation, ParseArgs, UsageError},
};
use lucash_syntax::types::{self, BUILT_IN_NAMES, Type};

use crate::{
    import_plan::Binding,
    modules::{Scope, current_file, import_scopes},
    place::{Place, fail},
};

const USAGE: &str = "usage: __lucash_type_alias NAME TYPE FILE LINE";

/// The aliases of each file, and the global aliases.
#[derive(Clone, Debug, Default)]
pub struct TypeAliases {
    files: HashMap<String, HashMap<String, Type>>,
    global: HashMap<String, Type>,
}

impl TypeAliases {
    /// Binds `name` to a resolved type in each scope.
    pub fn bind(&mut self, scopes: &[Scope], name: &str, aliased: &Type) {
        for scope in scopes {
            let table = match scope {
                Scope::File(file) => self.files.entry(file.clone()).or_default(),
                Scope::Global => &mut self.global,
            };
            table.insert(name.to_owned(), aliased.clone());
        }
    }

    /// Returns the type that `name` names in `file`: an alias of the file,
    /// else a global alias.
    pub fn lookup(&self, file: &str, name: &str) -> Option<&Type> {
        self.files
            .get(file)
            .and_then(|table| table.get(name))
            .or_else(|| self.global.get(name))
    }
}

/// Returns the type of the text in the current file, with each alias name
/// replaced by its type.
pub fn resolve<SE: ShellExtensions>(shell: &Shell<SE>, text: &str) -> Result<Type, String> {
    resolve_in(shell, text, current_file(shell))
}

/// Resolves the text of a type with the aliases of `file`, and the global
/// aliases.
pub fn resolve_in<SE: ShellExtensions>(
    shell: &Shell<SE>,
    text: &str,
    file: &str,
) -> Result<Type, String> {
    let parsed = types::parse(text).map_err(|error| error.to_string())?;
    let aliases = shell.builtin_state::<TypeAliases>();
    types::resolve(&parsed, &|name| {
        aliases.and_then(|table| table.lookup(file, name)).cloned()
    })
}

/// Returns the canonical text of the type of the text in the current file,
/// or the text itself if it does not resolve.
pub fn resolved_text<SE: ShellExtensions>(shell: &Shell<SE>, text: &str) -> String {
    resolve(shell, text).map_or_else(|_error| text.to_owned(), |resolved| resolved.to_string())
}

/// Returns the canonical text of a declared type in the current file, or
/// empty text for a declaration without a type.
pub fn declared_text<SE: ShellExtensions>(shell: &Shell<SE>, text: &str) -> Result<String, String> {
    if text.is_empty() {
        return Ok(String::new());
    }
    resolve(shell, text).map(|resolved| resolved.to_string())
}

/// Binds each alias of a module among the names of an import, in the
/// scopes of the import.
pub fn bind_imported<SE: ShellExtensions>(
    shell: &mut Shell<SE>,
    module: &str,
    bindings: &[Binding],
    scopes: &[Scope],
) {
    let Some(aliases) = shell.builtin_state::<TypeAliases>() else {
        return;
    };
    let mut aliases = aliases.clone();
    for binding in bindings {
        let exported = aliases
            .files
            .get(module)
            .and_then(|table| table.get(&binding.exported))
            .cloned();
        if let Some(aliased) = exported {
            aliases.bind(scopes, &binding.local, &aliased);
        }
    }
    shell.set_builtin_state(aliases);
}

/// Declares a type alias.
pub struct TypeAlias {
    name: String,
    type_text: String,
    file: String,
    line: String,
}

impl ParseArgs for TypeAlias {
    fn content(
        name: &str,
        _content_type: ContentType,
        _options: &ContentOptions,
    ) -> Result<String, brush_core::Error> {
        Ok(format!("{name}: declares a lucash type alias"))
    }

    fn parse(invocation: Invocation<'_>) -> Result<Self, UsageError> {
        let words: Vec<String> = invocation.args().iter().map(ToString::to_string).collect();
        let [name, type_text, file, line] =
            <[String; 4]>::try_from(words).map_err(|_words| UsageError::new(USAGE))?;
        Ok(Self {
            name,
            type_text,
            file,
            line,
        })
    }
}

impl<SE: ShellExtensions> Builtin<SE> for TypeAlias {
    type Error = brush_core::Error;

    fn execute(
        self,
        mut context: ExecutionContext<'_, SE>,
    ) -> impl Future<Output = Result<ExecutionResult, Self::Error>> + Send {
        std::future::ready(self.declare(&mut context))
    }
}

impl TypeAlias {
    fn declare<SE: ShellExtensions>(
        &self,
        context: &mut ExecutionContext<'_, SE>,
    ) -> Result<ExecutionResult, brush_core::Error> {
        let aliased = if BUILT_IN_NAMES.contains(&self.name.as_str()) {
            Err(format!(
                "`{}` is a built-in type, so it cannot be the name of an alias",
                self.name
            ))
        } else {
            resolve(context.shell, &self.type_text)
        };
        match aliased {
            Ok(aliased) => {
                let scopes = import_scopes(context.shell);
                context
                    .state_mut::<TypeAliases>()
                    .bind(&scopes, &self.name, &aliased);
                Ok(ExecutionResult::new(0))
            }
            Err(message) => {
                let place = Place {
                    file: &self.file,
                    line: &self.line,
                };
                fail(context, &place, &message)
            }
        }
    }
}
