use itertools::Itertools;
use std::{borrow::Cow, io::Write, sync::LazyLock};

use brush_core::{
    ErrorKind, ExecutionResult, builtins,
    env::{self, EnvironmentLookup, EnvironmentScope},
    parser::ast,
    variables::{
        self, ArrayLiteral, ShellValue, ShellValueLiteral, ShellValueUnsetType, ShellVariable,
        ShellVariableUpdateTransform,
    },
};

/// Display or update variables and their attributes.
#[derive(Default, winnow_args::Args)]
#[arg(
    usage = "declare [OPTIONS] [DECLARATIONS]...",
    plus_options,
    disable_help_short,
    disable_version_flag,
    disable_help_subcommand
)]
pub(crate) struct DeclareCommand {
    /// Constrain to function names or definitions.
    #[arg(short = 'f', plus = 'f')]
    function_names_or_defs_only: Vec<bool>,

    /// Constrain to function names only.
    #[arg(short = 'F', plus = 'F')]
    function_names_only: Vec<bool>,

    /// Create global variable, if applicable.
    #[arg(short = 'g', plus = 'g')]
    create_global: Vec<bool>,

    /// When creating a local variable that shadows another variable of the same name,
    /// then initialize it with the contents and attributes of the variable being shadowed.
    #[arg(short = 'I')]
    locals_inherit_from_prev_scope: bool,

    /// Display each item's attributes and values.
    #[arg(short = 'p', plus = 'p')]
    print: Vec<bool>,

    /// Make the variable an indexed array.
    #[arg(short = 'a', plus = 'a')]
    make_indexed_array: Vec<bool>,

    /// Make the variable an associative array.
    #[arg(short = 'A', plus = 'A')]
    make_associative_array: Vec<bool>,

    /// Enable capitalize-on-assignment for the variable.
    #[arg(short = 'c', plus = 'c')]
    capitalize_value_on_assignment: Vec<bool>,

    /// Mark the variable as integer-typed.
    #[arg(short = 'i', plus = 'i')]
    make_integer: Vec<bool>,

    /// Enable lowercase-on-assignment for the variable.
    #[arg(short = 'l', plus = 'l')]
    lowercase_value_on_assignment: Vec<bool>,

    /// Mark the variable as a name reference.
    #[arg(short = 'n', plus = 'n')]
    make_nameref: Vec<bool>,

    /// Mark the variable as read-only.
    #[arg(short = 'r', plus = 'r')]
    make_readonly: Vec<bool>,

    /// Enable tracing for the variable.
    #[arg(short = 't', plus = 't')]
    make_traced: Vec<bool>,

    /// Enable uppercase-on-assignment for the variable.
    #[arg(short = 'u', plus = 'u')]
    uppercase_value_on_assignment: Vec<bool>,

    /// Mark the variable for export.
    #[arg(short = 'x', plus = 'x')]
    make_exported: Vec<bool>,

    //
    // Declarations
    //
    // N.B. These are skipped by winnow-args, but filled in by `impl_parse_args!`.
    #[arg(skip)]
    declarations: Vec<brush_core::CommandArg>,
}

brush_winnow_args_adapter::impl_parse_args!(DeclareCommand, declarations = declarations);

/// The change an attribute's `-X` (`true`) and `+X` (`false`) options make:
/// `+X` wins wherever it is given.
fn change(options: &[bool]) -> Option<bool> {
    if options.contains(&false) {
        Some(false)
    } else if options.contains(&true) {
        Some(true)
    } else {
        None
    }
}

/// Checks if a name reference can refer to the given name: the name of a variable, or of
/// an array element such as `arr[1]`.
fn valid_nameref_target(target: &str) -> bool {
    let array = target
        .strip_suffix(']')
        .and_then(|element| element.split_once('['))
        .map_or(target, |(array, _)| array);
    env::valid_variable_name(array)
}

/// Whether `-X` is given. `+X` of a mode option is its default.
fn given(options: &[bool]) -> bool {
    options.contains(&true)
}

#[derive(Clone, Copy)]
enum DeclareVerb {
    Declare,
    Local,
    Readonly,
}

impl<SE: brush_core::ShellExtensions> builtins::Builtin<SE> for DeclareCommand {
    type Error = brush_core::Error;

    async fn execute(
        self,
        mut context: brush_core::ExecutionContext<'_, SE>,
    ) -> Result<brush_core::ExecutionResult, Self::Error> {
        let verb = match context.command_name.as_str() {
            "local" => DeclareVerb::Local,
            "readonly" => DeclareVerb::Readonly,
            _ => DeclareVerb::Declare,
        };

        if matches!(verb, DeclareVerb::Local) && !context.shell.in_function() {
            let command = &context.command_name;
            writeln!(
                context.stderr(),
                "{command}: can only be used in a function"
            )?;
            return Ok(ExecutionResult::general_error());
        }

        let mut result = ExecutionResult::success();
        if !self.declarations.is_empty() {
            for declaration in &self.declarations {
                if self.print() && !matches!(verb, DeclareVerb::Readonly) {
                    if !self.try_display_declaration(&context, declaration, verb)? {
                        result = ExecutionResult::general_error();
                    }
                } else {
                    let outcome = self
                        .process_declaration(&mut context, declaration, verb)
                        .await;
                    if !report_operand_error(&context, declaration, verb, outcome)? {
                        result = ExecutionResult::general_error();
                    }
                }
            }
        } else {
            // Display matching declarations from the variable environment.
            if !self.function_names_only() && !self.function_names_or_defs_only() {
                self.display_matching_env_declarations(&context, verb)?;
            }

            // Do the same for functions.
            if !matches!(verb, DeclareVerb::Local | DeclareVerb::Readonly)
                && (!self.print()
                    || self.function_names_only()
                    || self.function_names_or_defs_only())
            {
                self.display_matching_functions(&context)?;
            }
        }

        Ok(result)
    }
}

impl DeclareCommand {
    /// `-p` or `+p`: display.
    const fn print(&self) -> bool {
        !self.print.is_empty()
    }

    fn function_names_or_defs_only(&self) -> bool {
        given(&self.function_names_or_defs_only)
    }

    fn function_names_only(&self) -> bool {
        given(&self.function_names_only)
    }

    fn try_display_declaration(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        declaration: &brush_core::CommandArg,
        verb: DeclareVerb,
    ) -> Result<bool, brush_core::Error> {
        let name = match declaration {
            brush_core::CommandArg::String(s) => s,
            brush_core::CommandArg::Assignment(_) => {
                let command = &context.command_name;
                writeln!(context.stderr(), "{command}: {declaration}: not found")?;
                return Ok(false);
            }
        };

        let lookup = if matches!(verb, DeclareVerb::Local) {
            EnvironmentLookup::OnlyInCurrent(EnvironmentScope::Local)
        } else {
            EnvironmentLookup::Anywhere
        };

        if self.function_names_only() || self.function_names_or_defs_only() {
            if let Some(func_registration) = context.shell.funcs().get(name) {
                if self.print() {
                    self.display_function(context, name, func_registration)?;
                } else if self.function_names_only() && context.shell.options().enable_debugger {
                    // With extdebug, the name comes with where the function is defined.
                    let source = func_registration.source();
                    let first_line = source.start.as_ref().map_or(1, |start| start.line);
                    let line = func_registration
                        .definition()
                        .fname
                        .loc
                        .as_ref()
                        .map_or(first_line, |span| first_line - 1 + span.start.line);
                    writeln!(context.stdout(), "{name} {line} {}", source.source)?;
                } else if self.function_names_only() {
                    writeln!(context.stdout(), "{name}")?;
                } else {
                    writeln!(context.stdout(), "{}", func_registration.definition())?;
                }
                Ok(true)
            } else {
                // Bash reports a missing function only with `-p`.
                if self.print() {
                    let command = &context.command_name;
                    writeln!(context.stderr(), "{command}: {name}: not found")?;
                }
                Ok(false)
            }
        } else if let Some(variable) = context
            .shell
            .env()
            .get_unresolved_using_policy(name, lookup)
        {
            let mut cs = variable.attribute_flags(context.shell);
            if cs.is_empty() {
                cs.push('-');
            }

            let resolved_value = variable.resolve_value(context.shell);
            let separator_str = if matches!(resolved_value, ShellValue::Unset(_)) {
                ""
            } else {
                "="
            };

            writeln!(
                context.stdout(),
                "declare -{cs} {name}{separator_str}{}",
                resolved_value.format(variables::FormatStyle::DeclarePrint, context.shell)?
            )?;

            Ok(true)
        } else {
            let command = &context.command_name;
            writeln!(context.stderr(), "{command}: {name}: not found")?;
            Ok(false)
        }
    }

    /// `declare -f` with attribute flags applies them to the named function rather than
    /// displaying it (e.g. `declare -ft name`, `declare -fx name`).
    fn apply_function_attributes(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        declaration: &brush_core::CommandArg,
    ) -> bool {
        let func = match declaration {
            brush_core::CommandArg::String(name) => context.shell.func_mut(name),
            brush_core::CommandArg::Assignment(_) => None,
        };

        // As with display, bash reports failure without printing an error message here.
        let Some(func) = func else {
            return false;
        };

        match change(&self.make_exported) {
            Some(true) => func.export(),
            Some(false) => func.unexport(),
            None => (),
        }
        if let Some(traced) = change(&self.make_traced) {
            func.set_traced(traced);
        }

        true
    }

    #[expect(clippy::too_many_lines)]
    async fn process_declaration(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        declaration: &brush_core::CommandArg,
        verb: DeclareVerb,
    ) -> Result<bool, brush_core::Error> {
        let create_var_local = !given(&self.create_global)
            && (matches!(verb, DeclareVerb::Local)
                || (matches!(verb, DeclareVerb::Declare) && context.shell.in_function()));

        // `+f` or `+F` with `-f` or `-F` acts as an attribute option.
        if (self.function_names_or_defs_only() || self.function_names_only())
            && (change(&self.make_traced).is_some()
                || change(&self.make_exported).is_some()
                || self.function_names_or_defs_only.contains(&false)
                || self.function_names_only.contains(&false))
        {
            return Ok(self.apply_function_attributes(context, declaration));
        }

        if self.function_names_or_defs_only() || self.function_names_only() {
            return self.try_display_declaration(context, declaration, verb);
        }

        // Figure out where we should look.
        let lookup = if create_var_local {
            EnvironmentLookup::OnlyInCurrent(EnvironmentScope::Local)
        } else {
            EnvironmentLookup::Anywhere
        };

        // A declaration through a name reference to an array element declares the element.
        let element = self.element_declaration(context, declaration, lookup, verb)?;
        let declaration = element.as_ref().unwrap_or(declaration);

        // A word that has the form of an assignment (e.g. `'x=1'`) is one; its value
        // is used as it is, with no second expansion.
        let parser_options = context.shell.parser_options();
        let declaration = match declaration {
            brush_core::CommandArg::String(word) => {
                brush_parser::word::parse_scalar_assignment(word, &parser_options)
                    .map_or(Cow::Borrowed(declaration), |assignment| {
                        Cow::Owned(brush_core::CommandArg::Assignment(assignment))
                    })
            }
            brush_core::CommandArg::Assignment(_) => Cow::Borrowed(declaration),
        };

        // Extract the variable name and the initial value being assigned (if any).
        let (name, assigned_index, mut initial_value, name_is_array, append) =
            Self::declaration_to_name_and_value(&declaration)?;
        if initial_value.is_some() {
            context.shell.note_variable_assignment(&name);
        }

        // Special-case: `local -`
        if name == "-" && matches!(verb, DeclareVerb::Local) {
            // TODO(local): `local -` allows shadowing the current `set` options (i.e., $-), with
            // subsequent updates getting discarded when the current local scope is popped.
            tracing::warn!("not yet implemented: local -");
            return Ok(true);
        }

        // `-g` names the global, but an element operand still finds a local of the same name.
        let global_lookup =
            if !create_var_local && given(&self.create_global) && assigned_index.is_none() {
                EnvironmentLookup::OnlyInGlobal
            } else {
                lookup
            };

        // Make sure it's a valid name, and find the variable it names.
        let Some(name) =
            self.declared_name(context, name, initial_value.as_ref(), global_lookup)?
        else {
            return Ok(false);
        };

        // Like bash, a local variable can't shadow a readonly global one.
        if create_var_local
            && context
                .shell
                .env()
                .get_unresolved_using_policy(&name, EnvironmentLookup::OnlyInGlobal)
                .is_some_and(ShellVariable::is_readonly)
        {
            let command = &context.command_name;
            writeln!(context.stderr(), "{command}: {name}: readonly variable")?;
            return Ok(false);
        }
        if let (DeclareVerb::Readonly, Some(value)) = (verb, &initial_value) {
            crate::export::trace_assignment(context, &name, value, append).await;
        }

        let lookup = global_lookup;
        let attribute_lookup = if self.locals_inherit_from_prev_scope && create_var_local {
            EnvironmentLookup::Anywhere
        } else {
            lookup
        };

        let mut assigned_index = match assigned_index {
            Some(index) => Some(
                self.subscript(context, &name, &index, attribute_lookup)
                    .await?,
            ),
            None => None,
        };

        // A value in parentheses for an array is a compound value: its elements are
        // expanded now. With -a or -A, it is the value of the whole array, also for an element.
        let arrays = given(&self.make_indexed_array) || given(&self.make_associative_array);
        if let Some(ShellValueLiteral::Scalar(text)) = &initial_value
            && (assigned_index.is_none() || arrays)
            && text.starts_with('(')
            && text.ends_with(')')
            && self.takes_compound_value(context, &name, attribute_lookup, verb)
        {
            let Some(literal) = context
                .shell
                .expand_compound_assignment_value(&context.params, text)
                .await?
            else {
                writeln!(
                    context.stderr(),
                    "{}: {name}: syntax error in compound assignment `{text}'",
                    context.command_name
                )?;
                return Ok(false);
            };
            initial_value = Some(ShellValueLiteral::Array(literal));
            assigned_index = None;
        }

        // The keys of a compound value for an indexed array are arithmetic. A readonly array
        // refuses the value without an evaluation.
        if let Some(ShellValueLiteral::Array(literal)) = &mut initial_value
            && !self.associative_target(context, &name, attribute_lookup)
            && !(self.existing(context.shell.env(), &name, attribute_lookup))
                .is_some_and(ShellVariable::is_readonly)
        {
            context
                .shell
                .evaluate_indexed_keys(&context.params, literal)
                .await?;
        }

        // A variable with the integer attribute takes the arithmetic value of each value. A
        // readonly one refuses the value without an evaluation.
        let existing = self.existing(context.shell.env(), &name, attribute_lookup);
        let integer = change(&self.make_integer)
            .unwrap_or_else(|| existing.is_some_and(ShellVariable::is_treated_as_integer));
        if let Some(value) = &mut initial_value
            && integer
            && !existing.is_some_and(ShellVariable::is_readonly)
        {
            if create_var_local {
                self.bind_local(context, &name)?;
            }
            if self.associative_target(context, &name, attribute_lookup) {
                value.pair_associative_words();
            }
            context.shell.evaluate_integer_values(value)?;
        }

        // `local -I x[=v]` / `declare -I` (bash 5.0+): the new local inherits
        // value and attributes from the nearest same-name variable in an
        // enclosing scope instead of starting unset; `+=` appends to the
        // inherited value. With no same-name variable anywhere, fall through
        // to ordinary creation.
        if self.locals_inherit_from_prev_scope && create_var_local {
            if let Some(mut var) = inherited(context.shell.env(), &name) {
                self.apply_attributes_before_update(&mut var)?;

                if let Some(initial_value) = initial_value {
                    assign(&mut var, assigned_index.as_deref(), initial_value, append)?;
                }

                if context.shell.options().export_variables_on_modification
                    && !var.value().is_array()
                {
                    var.export();
                }

                self.apply_attributes_after_update(&mut var, verb)?;

                context
                    .shell
                    .env_mut()
                    .add(name, var, EnvironmentScope::Local)?;
                return Ok(true);
            }
        }

        if self.refuses_array_removal(context, &name, lookup)? {
            return Ok(false);
        }

        // Look up the variable.
        let export_assigned = context.shell.options().export_variables_on_modification;
        if let Some(var) = context
            .shell
            .env_mut()
            .get_mut_unresolved_using_policy(name.as_str(), lookup)
        {
            // A bare `readonly -a name` doesn't retype an existing variable.
            if !matches!(verb, DeclareVerb::Readonly) || initial_value.is_some() {
                if change(&self.make_associative_array) == Some(true) {
                    var.convert_to_associative_array()?;
                }
                if change(&self.make_indexed_array) == Some(true) {
                    var.convert_to_indexed_array()?;
                }
            }

            self.apply_attributes_before_update(var)?;

            if let Some(initial_value) = initial_value {
                assign(var, assigned_index.as_deref(), initial_value, append)?;
                if export_assigned && !var.value().is_array() {
                    var.export();
                }
            }

            self.apply_attributes_after_update(var, verb)?;
        } else {
            let unset_type = if change(&self.make_indexed_array) == Some(true) {
                ShellValueUnsetType::IndexedArray
            } else if change(&self.make_associative_array) == Some(true) {
                ShellValueUnsetType::AssociativeArray
            } else if name_is_array {
                ShellValueUnsetType::IndexedArray
            } else {
                ShellValueUnsetType::Untyped
            };

            let mut var = ShellVariable::new(ShellValue::Unset(unset_type));

            self.apply_attributes_before_update(&mut var)?;

            if let Some(initial_value) = initial_value {
                assign(&mut var, assigned_index.as_deref(), initial_value, append)?;
            }

            if context.shell.options().export_variables_on_modification && !var.value().is_array() {
                var.export();
            }

            self.apply_attributes_after_update(&mut var, verb)?;

            let scope = if create_var_local {
                EnvironmentScope::Local
            } else {
                EnvironmentScope::Global
            };

            context.shell.env_mut().add(name, var, scope)?;
        }

        Ok(true)
    }

    /// Binds `name` in the local scope before its value is evaluated, as bash does: empty, or
    /// with the value and attributes of the variable it inherits with `-I`.
    fn bind_local(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
    ) -> Result<(), brush_core::Error> {
        let env = context.shell.env();
        if env
            .get_using_policy(
                name,
                EnvironmentLookup::OnlyInCurrent(EnvironmentScope::Local),
            )
            .is_some()
        {
            return Ok(());
        }
        let inherited = inherited(env, name).filter(|_| self.locals_inherit_from_prev_scope);
        let var = inherited
            .unwrap_or_else(|| ShellVariable::new(ShellValue::Unset(ShellValueUnsetType::Untyped)));
        context
            .shell
            .env_mut()
            .add(name, var, EnvironmentScope::Local)
    }

    /// Checks the name of a declaration, and returns the name of the variable that the
    /// declaration acts on: the variable that a name reference refers to, unless the
    /// declaration changes the name reference attribute itself. Returns `None` after it
    /// reports an error.
    fn declared_name(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: String,
        initial_value: Option<&ShellValueLiteral>,
        lookup: EnvironmentLookup,
    ) -> Result<Option<String>, brush_core::Error> {
        if !env::valid_variable_name(name.as_str()) {
            if context.shell.options().posix_mode
                && context.command_name == "readonly"
                && !context.params.suppress_errexit
            {
                return Err(ErrorKind::NotValidIdentifier(name).into());
            }
            writeln!(
                context.stderr(),
                "{}: `{name}': not a valid identifier",
                context.command_name
            )?;
            return Ok(None);
        }

        // An integer is never a variable name, so a new integer name reference with a value
        // fails, without a message.
        if self.makes_nameref()
            && change(&self.make_integer) == Some(true)
            && initial_value.is_some()
        {
            return Ok(None);
        }

        // A new name reference needs the name of a variable or of an array element.
        if self.makes_nameref()
            && let Some(ShellValueLiteral::Scalar(target)) = initial_value
            && !valid_nameref_target(target)
        {
            let problem = if target.is_empty() {
                "not a valid identifier"
            } else {
                "invalid variable name for name reference"
            };
            writeln!(
                context.stderr(),
                "{}: `{target}': {problem}",
                context.command_name
            )?;
            return Ok(None);
        }

        // Outside a function, a name reference can't refer to itself.
        let in_function = matches!(lookup, EnvironmentLookup::OnlyInCurrent(_));
        if self.makes_nameref()
            && !in_function
            && matches!(initial_value, Some(ShellValueLiteral::Scalar(target)) if *target == name)
        {
            writeln!(
                context.stderr(),
                "{}: {name}: nameref variable self references not allowed",
                context.command_name
            )?;
            return Ok(None);
        }

        if change(&self.make_nameref).is_some() {
            return Ok(Some(name));
        }

        let resolved = context.shell.env().resolve_nameref(&name, lookup)?;
        let name = resolved.unwrap_or(name);
        if !env::valid_variable_name(name.as_str()) {
            writeln!(
                context.stderr(),
                "{}: `{name}': not a valid identifier",
                context.command_name
            )?;
            return Ok(None);
        }
        Ok(Some(name))
    }

    /// Returns the declaration of an array element, such as `arr[1]`, for a declaration
    /// through a name reference to that element. The `readonly` builtin does not act on
    /// an element.
    fn element_declaration(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        declaration: &brush_core::CommandArg,
        lookup: EnvironmentLookup,
        verb: DeclareVerb,
    ) -> Result<Option<brush_core::CommandArg>, brush_core::Error> {
        let name = match declaration {
            brush_core::CommandArg::String(name) => name,
            brush_core::CommandArg::Assignment(ast::Assignment {
                name: ast::AssignmentName::VariableName(name),
                value: ast::AssignmentValue::Scalar(_),
                ..
            }) => name,
            brush_core::CommandArg::Assignment(_) => return Ok(None),
        };
        if change(&self.make_nameref).is_some() || matches!(verb, DeclareVerb::Readonly) {
            return Ok(None);
        }
        let Some(target) = context.shell.env().resolve_nameref(name, lookup)? else {
            return Ok(None);
        };
        let Some((array, index)) = target
            .strip_suffix(']')
            .and_then(|element| element.split_once('['))
        else {
            return Ok(None);
        };

        Ok(Some(match declaration {
            brush_core::CommandArg::String(_) => brush_core::CommandArg::String(target.clone()),
            brush_core::CommandArg::Assignment(assignment) => {
                brush_core::CommandArg::Assignment(ast::Assignment {
                    name: ast::AssignmentName::ArrayElementName(array.to_owned(), index.to_owned()),
                    ..assignment.clone()
                })
            }
        }))
    }

    /// Checks if the declaration makes a name reference. An array can't be one, so `-a`
    /// and `-A` win over `-n`.
    fn makes_nameref(&self) -> bool {
        change(&self.make_nameref) == Some(true)
            && change(&self.make_indexed_array) != Some(true)
            && change(&self.make_associative_array) != Some(true)
    }

    /// Expands the subscript of an element operand, a second time for an operand that the
    /// parser saw as an assignment, and evaluates it unless the variable is or becomes an
    /// associative array.
    async fn subscript(
        &self,
        context: &mut brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
        index: &str,
        lookup: EnvironmentLookup,
    ) -> Result<String, brush_core::Error> {
        let expanded = context
            .shell
            .basic_expand_string(&context.params, index)
            .await?;
        if self.associative_target(context, name, lookup) {
            return Ok(expanded);
        }
        let expression = brush_parser::arithmetic::parse(&expanded)?;
        Ok(context.shell.eval_arithmetic(&expression)?.to_string())
    }

    /// Returns the variable that a declaration of `name` finds with `lookup`: the name
    /// reference itself when the declaration changes the name reference attribute, and else
    /// the variable that a name reference refers to.
    fn existing<'a>(
        &self,
        environment: &'a env::ShellEnvironment,
        name: &str,
        lookup: EnvironmentLookup,
    ) -> Option<&'a ShellVariable> {
        if change(&self.make_nameref).is_some() || self.locals_inherit_from_prev_scope {
            environment.get_unresolved_using_policy(name, lookup)
        } else {
            environment.get_using_policy(name, lookup)
        }
    }

    /// Whether the variable that a declaration of `name` assigns is or becomes an
    /// associative array.
    fn associative_target(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
        lookup: EnvironmentLookup,
    ) -> bool {
        change(&self.make_associative_array) == Some(true)
            || self
                .existing(context.shell.env(), name, lookup)
                .is_some_and(|var| var.value().is_associative_array())
    }

    /// Whether a declaration of `name` takes a value in parentheses as a compound value:
    /// with `-a` or `-A`, or, except for `readonly`, when the variable is an array.
    fn takes_compound_value(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
        lookup: EnvironmentLookup,
        verb: DeclareVerb,
    ) -> bool {
        if change(&self.make_indexed_array) == Some(true)
            || change(&self.make_associative_array) == Some(true)
        {
            return true;
        }
        !matches!(verb, DeclareVerb::Readonly)
            && self
                .existing(context.shell.env(), name, lookup)
                .is_some_and(|var| var.value().is_array())
    }

    /// `+a` and `+A` can't take away the array type that they name: reports that, and
    /// returns whether the operand is refused.
    fn refuses_array_removal(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
        lookup: EnvironmentLookup,
    ) -> Result<bool, brush_core::Error> {
        let Some(var) = self.existing(context.shell.env(), name, lookup) else {
            return Ok(false);
        };
        let indexed = matches!(
            var.value(),
            ShellValue::IndexedArray(_) | ShellValue::Unset(ShellValueUnsetType::IndexedArray)
        );
        let associative = matches!(
            var.value(),
            ShellValue::AssociativeArray(_)
                | ShellValue::Unset(ShellValueUnsetType::AssociativeArray)
        );
        let removed = (indexed && change(&self.make_indexed_array) == Some(false))
            || (associative && change(&self.make_associative_array) == Some(false));
        if !removed {
            return Ok(false);
        }
        if var.is_readonly() {
            return Err(ErrorKind::ReadonlyVariable.into());
        }
        writeln!(
            context.stderr(),
            "{}: {name}: cannot destroy array variables in this way",
            context.command_name
        )?;
        Ok(true)
    }

    #[expect(clippy::type_complexity)]
    fn declaration_to_name_and_value(
        declaration: &brush_core::CommandArg,
    ) -> Result<
        (
            String,
            Option<String>,
            Option<ShellValueLiteral>,
            bool,
            bool,
        ),
        brush_core::Error,
    > {
        let name;
        let assigned_index;
        let initial_value;
        let name_is_array;
        let append;

        match declaration {
            brush_core::CommandArg::String(s) => {
                // We need to handle the case of someone invoking `declare array[index]`.
                // In such case, we ignore the index and treat it as a declaration of
                // the array.
                #[allow(
                    clippy::unwrap_in_result,
                    clippy::unwrap_used,
                    reason = "regex is valid and should not fail"
                )]
                static ARRAY_AND_INDEX_RE: LazyLock<fancy_regex::Regex> =
                    LazyLock::new(|| fancy_regex::Regex::new(r"^(.*?)\[(.*?)\]$").unwrap());

                if let Some(captures) = ARRAY_AND_INDEX_RE.captures(s)? {
                    name = captures
                        .get(1)
                        .ok_or_else(|| {
                            brush_core::ErrorKind::InternalError("declaration parse error".into())
                        })?
                        .as_str()
                        .to_owned();

                    assigned_index = captures.get(2).map(|m| m.as_str().to_owned());
                    name_is_array = true;
                } else {
                    name = s.clone();
                    assigned_index = None;
                    name_is_array = false;
                }
                initial_value = None;
                append = false;
            }
            brush_core::CommandArg::Assignment(assignment) => {
                match &assignment.name {
                    ast::AssignmentName::VariableName(var_name) => {
                        name = var_name.to_owned();
                        assigned_index = None;
                    }
                    ast::AssignmentName::ArrayElementName(var_name, index) => {
                        if matches!(assignment.value, ast::AssignmentValue::Array(_)) {
                            return Err(ErrorKind::AssigningListToArrayMember.into());
                        }

                        name = var_name.to_owned();
                        assigned_index = Some(index.to_owned());
                    }
                }

                append = assignment.append;

                match &assignment.value {
                    ast::AssignmentValue::Scalar(s) => {
                        initial_value = Some(ShellValueLiteral::Scalar(s.value.clone()));
                        name_is_array = assigned_index.is_some();
                    }
                    ast::AssignmentValue::Array(a) => {
                        initial_value = Some(ShellValueLiteral::Array(ArrayLiteral::new(
                            a.iter()
                                .map(|(i, v)| {
                                    (i.as_ref().map(|w| w.value.clone()), v.value.clone())
                                })
                                .collect(),
                        )));
                        name_is_array = true;
                    }
                }
            }
        }

        Ok((name, assigned_index, initial_value, name_is_array, append))
    }

    fn display_matching_env_declarations(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        verb: DeclareVerb,
    ) -> Result<(), brush_core::Error> {
        //
        // Dump all declarations. Use attribute flags to filter which variables are dumped.
        //

        // We start by excluding all variables that are not enumerable, and for readonly, all
        // that are not readonly. Like bash, a variable with any of the other attributes
        // matches, but -a and -A must each match.
        let readonly = matches!(verb, DeclareVerb::Readonly);
        #[expect(clippy::type_complexity)]
        let mut filters: Vec<Box<dyn Fn((&String, &ShellVariable)) -> bool>> = vec![];

        // Add filters depending on attribute flags. Only `-X` filters; `+X` doesn't.
        let given = |options: &[bool]| options.contains(&true);
        if given(&self.make_integer) {
            filters.push(Box::new(|(_, v)| v.is_treated_as_integer()));
        }
        if given(&self.capitalize_value_on_assignment) {
            filters.push(Box::new(|(_, v)| {
                matches!(
                    v.get_update_transform(),
                    ShellVariableUpdateTransform::Capitalize
                )
            }));
        }
        if given(&self.lowercase_value_on_assignment) {
            filters.push(Box::new(|(_, v)| {
                matches!(
                    v.get_update_transform(),
                    ShellVariableUpdateTransform::Lowercase
                )
            }));
        }
        if given(&self.make_nameref) {
            filters.push(Box::new(|(_, v)| v.is_treated_as_nameref()));
        }
        if given(&self.make_readonly) {
            filters.push(Box::new(|(_, v)| v.is_readonly()));
        }
        if given(&self.make_traced) {
            filters.push(Box::new(|(_, v)| v.is_trace_enabled()));
        }
        if given(&self.uppercase_value_on_assignment) {
            filters.push(Box::new(|(_, v)| {
                matches!(
                    v.get_update_transform(),
                    ShellVariableUpdateTransform::Uppercase
                )
            }));
        }
        if given(&self.make_exported) {
            filters.push(Box::new(|(_, v)| v.is_exported()));
        }

        let iter_policy = if matches!(verb, DeclareVerb::Local) {
            EnvironmentLookup::OnlyInCurrent(EnvironmentScope::Local)
        } else {
            EnvironmentLookup::Anywhere
        };

        // Iterate through an ordered list of all matching declarations tracked in the
        // environment.
        for (name, variable) in context
            .shell
            .env()
            .iter_using_policy(iter_policy)
            .filter(|(_, v)| v.is_enumerable() && (!readonly || v.is_readonly()))
            .filter(|(_, v)| !given(&self.make_indexed_array) || v.value().is_indexed_array())
            .filter(|(_, v)| {
                !given(&self.make_associative_array) || v.value().is_associative_array()
            })
            .filter(|pair| filters.is_empty() || filters.iter().any(|f| f(*pair)))
            .sorted_by_key(|v| v.0)
        {
            if self.print() {
                let mut cs = variable.attribute_flags(context.shell);
                if cs.is_empty() {
                    cs.push('-');
                }

                let separator_str = if matches!(variable.value(), ShellValue::Unset(_)) {
                    ""
                } else {
                    "="
                };

                writeln!(
                    context.stdout(),
                    "declare -{cs} {name}{separator_str}{}",
                    variable
                        .value()
                        .format(variables::FormatStyle::DeclarePrint, context.shell)?
                )?;
            } else {
                writeln!(
                    context.stdout(),
                    "{name}={}",
                    variable
                        .value()
                        .format(variables::FormatStyle::Basic, context.shell)?
                )?;
            }
        }

        Ok(())
    }

    fn display_matching_functions(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    ) -> Result<(), brush_core::Error> {
        for (name, registration) in context.shell.funcs().iter().sorted_by_key(|v| v.0) {
            if self.lists_function(registration) {
                self.display_function(context, name, registration)?;
            }
        }

        Ok(())
    }

    /// Displays a function: `declare -F` shows its name with its attributes, and `declare -f`
    /// shows its definition, then its attributes if it has any.
    fn display_function(
        &self,
        context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
        name: &str,
        registration: &brush_core::functions::Registration,
    ) -> Result<(), brush_core::Error> {
        let flags = registration.attribute_flags();
        if self.function_names_only() {
            writeln!(context.stdout(), "declare -{flags} {name}")?;
            return Ok(());
        }
        writeln!(context.stdout(), "{}", registration.definition())?;
        if self.function_names_or_defs_only() && flags != "f" {
            writeln!(context.stdout(), "declare -{flags} {name}")?;
        }
        Ok(())
    }

    /// With `-f` or `-F`, an attribute option lists only the functions with any of the
    /// attributes that are given. A function has only `-t` and `-x`.
    fn lists_function(&self, registration: &brush_core::functions::Registration) -> bool {
        let filters = [
            &self.make_indexed_array,
            &self.make_associative_array,
            &self.capitalize_value_on_assignment,
            &self.make_integer,
            &self.lowercase_value_on_assignment,
            &self.make_nameref,
            &self.make_readonly,
            &self.make_traced,
            &self.uppercase_value_on_assignment,
            &self.make_exported,
        ];
        if !(self.function_names_only() || self.function_names_or_defs_only())
            || !filters.iter().any(|options| given(options))
        {
            return true;
        }
        (given(&self.make_traced) && registration.is_traced())
            || (given(&self.make_exported) && registration.is_exported())
    }

    #[expect(clippy::unnecessary_wraps)]
    fn apply_attributes_before_update(
        &self,
        var: &mut ShellVariable,
    ) -> Result<(), brush_core::Error> {
        if let Some(value) = change(&self.make_integer) {
            if value {
                var.treat_as_integer();
            } else {
                var.unset_treat_as_integer();
            }
        }
        if let Some(value) = change(&self.capitalize_value_on_assignment) {
            if value {
                var.set_update_transform(ShellVariableUpdateTransform::Capitalize);
            } else if matches!(
                var.get_update_transform(),
                ShellVariableUpdateTransform::Capitalize
            ) {
                var.set_update_transform(ShellVariableUpdateTransform::None);
            }
        }
        if let Some(value) = change(&self.lowercase_value_on_assignment) {
            if value {
                var.set_update_transform(ShellVariableUpdateTransform::Lowercase);
            } else if matches!(
                var.get_update_transform(),
                ShellVariableUpdateTransform::Lowercase
            ) {
                var.set_update_transform(ShellVariableUpdateTransform::None);
            }
        }
        if change(&self.make_nameref).is_some() {
            if self.makes_nameref() {
                var.treat_as_nameref();
            } else {
                var.unset_treat_as_nameref();
            }
        }
        if let Some(value) = change(&self.make_traced) {
            if value {
                var.enable_trace();
            } else {
                var.disable_trace();
            }
        }
        if let Some(value) = change(&self.uppercase_value_on_assignment) {
            if value {
                var.set_update_transform(ShellVariableUpdateTransform::Uppercase);
            } else if matches!(
                var.get_update_transform(),
                ShellVariableUpdateTransform::Uppercase
            ) {
                var.set_update_transform(ShellVariableUpdateTransform::None);
            }
        }
        if let Some(value) = change(&self.make_exported) {
            if value {
                var.export();
            } else {
                var.unexport();
            }
        }

        Ok(())
    }

    fn apply_attributes_after_update(
        &self,
        var: &mut ShellVariable,
        verb: DeclareVerb,
    ) -> Result<(), brush_core::Error> {
        if matches!(verb, DeclareVerb::Readonly) {
            var.set_readonly();
        } else if let Some(value) = change(&self.make_readonly) {
            if value {
                var.set_readonly();
            } else {
                var.unset_readonly()?;
            }
        }

        Ok(())
    }
}

/// Assigns `value` to `var`, or to its element `index` when the operand names one.
fn assign(
    var: &mut ShellVariable,
    index: Option<&str>,
    value: ShellValueLiteral,
    append: bool,
) -> Result<(), brush_core::Error> {
    match (index, value) {
        (Some(index), ShellValueLiteral::Scalar(value)) => {
            var.assign_at_index(index.to_owned(), value, append)
        }
        (_, value) => var.assign(value, append),
    }
}

/// Reports the failure of an operand as bash does, naming the builtin and the variable, and
/// returns whether the operand succeeded. Other errors stay errors, and so does each error of
/// `readonly` in POSIX mode, where a special builtin's error is fatal.
fn report_operand_error(
    context: &brush_core::ExecutionContext<'_, impl brush_core::ShellExtensions>,
    declaration: &brush_core::CommandArg,
    verb: DeclareVerb,
    outcome: Result<bool, brush_core::Error>,
) -> Result<bool, brush_core::Error> {
    let error = match outcome {
        Ok(succeeded) => return Ok(succeeded),
        Err(error) => error,
    };
    let message = match error.kind() {
        ErrorKind::ReadonlyVariable => "readonly variable",
        ErrorKind::ConvertingAssociativeArrayToIndexedArray => {
            "cannot convert associative to indexed array"
        }
        ErrorKind::ConvertingIndexedArrayToAssociativeArray => {
            "cannot convert indexed to associative array"
        }
        _ => return Err(error),
    };
    let name = match declaration {
        brush_core::CommandArg::Assignment(assignment) => match &assignment.name {
            ast::AssignmentName::VariableName(name)
            | ast::AssignmentName::ArrayElementName(name, _) => name.as_str(),
        },
        brush_core::CommandArg::String(word) => word.split(['=', '[', '+']).next().unwrap_or(word),
    };
    if !matches!(verb, DeclareVerb::Readonly) {
        let command = &context.command_name;
        writeln!(context.stderr(), "{command}: {name}: {message}")?;
    } else if context.shell.options().posix_mode {
        return Err(error);
    } else {
        writeln!(context.stderr(), "{name}: {message}")?;
    }
    Ok(false)
}

/// Returns the variable that `local -I` inherits for `name`: the nearest one itself, and not a
/// variable that it refers to, without the name reference attribute, as in bash.
fn inherited(environment: &env::ShellEnvironment, name: &str) -> Option<ShellVariable> {
    let mut var = environment
        .get_unresolved_using_policy(name, EnvironmentLookup::Anywhere)?
        .clone();
    var.unset_treat_as_nameref();
    Some(var)
}
