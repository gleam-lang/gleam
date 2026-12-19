// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

//! Finds where a mismatched return type actually comes from when it was
//! decided by the value a callback returns. For example:
//!
//! ```gleam
//! pub fn main() -> Int {
//!   use <- wibble()
//!   "not an Int"
//! }
//! ```
//!
//! The mismatch is reported on the `use`, and this lets us also point at the
//! `"not an Int"` returned by its callback.

use std::{collections::HashMap, sync::Arc};

use itertools::Itertools;

use super::{
    Type, TypeVar, collapse_links,
    environment::{Environment, unify},
    prelude::{fn_, tuple},
};
use crate::ast::{FunctionLiteralKind, Statement, TypedExpr, TypedStatement};
use src_span::SrcSpan;

/// The callbacks deciding each call's return type, keyed by call location.
#[derive(Debug, Default)]
pub(crate) struct CallbackReturnSources {
    sources: HashMap<SrcSpan, Vec<CallbackReturnSource>>,
}

#[derive(Debug)]
struct CallbackReturnSource {
    argument_index: usize,
    // The call's return type and the callback's return type, with the type
    // variables decided by the callback replaced by placeholders shared
    // between the two.
    return_type: Arc<Type>,
    callback_return_type: Arc<Type>,
}

impl CallbackReturnSources {
    /// Records which callbacks decide the type returned by a call. Must be
    /// called before the call's arguments are typed, while the type variables
    /// of the function's type are still unbound.
    pub(crate) fn record(
        &mut self,
        environment: &mut Environment<'_>,
        location: SrcSpan,
        arguments: &[Arc<Type>],
        return_type: &Arc<Type>,
    ) {
        let sources = callbacks_deciding_return_type(arguments, return_type)
            .into_iter()
            .map(|callback| {
                let placeholders: HashMap<_, _> = callback
                    .variables
                    .into_iter()
                    .map(|variable| (variable, environment.new_unbound_var()))
                    .collect();
                let mut replace = |id| placeholders.get(&id).cloned();
                CallbackReturnSource {
                    argument_index: callback.argument_index,
                    return_type: replace_unbound_variables(return_type, &mut replace),
                    callback_return_type: replace_unbound_variables(
                        &callback.return_type,
                        &mut replace,
                    ),
                }
            })
            .collect_vec();

        if sources.is_empty() {
            // This call might have already been recorded by a speculative pass
            // (see `infer_fn_with_call_context`), so we make sure to remove it.
            let _ = self.sources.remove(&location);
        } else {
            let _ = self.sources.insert(location, sources);
        }
    }

    /// The location of the innermost value returned by an unannotated callback
    /// which decides the type of this statement, if there is one. The callback
    /// must decide every part of the type that doesn't match `expected`.
    pub(crate) fn value_location(
        &self,
        environment: &mut Environment<'_>,
        statement: &TypedStatement,
        expected: &Arc<Type>,
    ) -> Option<SrcSpan> {
        let call = match statement {
            Statement::Expression(expression) => expression,
            Statement::Use(use_) => use_.call.as_ref(),
            Statement::Assignment(_) | Statement::Assert(_) => return None,
        };

        let TypedExpr::Call {
            location,
            arguments,
            ..
        } = call
        else {
            return None;
        };

        self.sources.get(location)?.iter().find_map(|source| {
            let TypedExpr::Fn {
                kind: FunctionLiteralKind::Anonymous { .. } | FunctionLiteralKind::Use { .. },
                return_annotation: None,
                body,
                ..
            } = &arguments.get(source.argument_index)?.value
            else {
                return None;
            };

            // We check on copies with fresh type variables, so that unifying
            // doesn't bind any variable still in use by the program.
            let mut fresh_variables = HashMap::new();
            let mut replace = |id| {
                Some(
                    fresh_variables
                        .entry(id)
                        .or_insert_with(|| environment.new_unbound_var())
                        .clone(),
                )
            };
            let return_type = replace_unbound_variables(&source.return_type, &mut replace);
            let callback_return_type =
                replace_unbound_variables(&source.callback_return_type, &mut replace);
            let expected = replace_unbound_variables(expected, &mut replace);

            // If the return type still doesn't match with the parts decided by
            // the callback left open, the callback is not the cause.
            unify(return_type, expected).ok()?;

            Some(
                self.value_location(environment, body.last(), &callback_return_type)
                    .unwrap_or_else(|| body.last().type_defining_location()),
            )
        })
    }
}

struct DecidingCallback {
    argument_index: usize,
    return_type: Arc<Type>,
    variables: Vec<u64>,
}

/// The callback arguments whose return value decides (part of) the type
/// returned by a call. For example `f` in `fn wibble(f: fn() -> a) -> a`.
///
fn callbacks_deciding_return_type(
    arguments: &[Arc<Type>],
    return_type: &Arc<Type>,
) -> Vec<DecidingCallback> {
    let unbound_variables = |type_: &Type| {
        let mut variables = vec![];
        collect_unbound_variables(type_, &mut variables);
        variables
    };

    // This runs for every call, so we bail out early in the common cases: a
    // return type that isn't generic, or no function arguments.
    let return_variables = unbound_variables(return_type);
    if return_variables.is_empty() {
        return vec![];
    }

    let callback_returns = arguments
        .iter()
        .map(|argument| match collapse_links(argument.clone()).as_ref() {
            Type::Fn { return_, .. } => Some(return_.clone()),
            Type::Named { .. } | Type::Var { .. } | Type::Tuple { .. } => None,
        })
        .collect_vec();
    if callback_returns.iter().all(Option::is_none) {
        return vec![];
    }

    // For each argument, the variables in its whole type and, if it is a
    // function, its return type and the variables in it.
    let arguments = arguments
        .iter()
        .zip(callback_returns)
        .map(|(argument, callback_return)| {
            let callback_return = callback_return.map(|callback_return| {
                let variables = unbound_variables(&callback_return);
                (callback_return, variables)
            });
            (unbound_variables(argument), callback_return)
        })
        .collect_vec();

    let mut callbacks: Vec<DecidingCallback> = vec![];
    for variable in return_variables {
        let mut containing = arguments
            .iter()
            .enumerate()
            .filter(|(_, (argument, _))| argument.contains(&variable));

        let Some((index, (_, Some((callback_return, callback_variables))))) = containing.next()
        else {
            continue;
        };
        if containing.next().is_some() || !callback_variables.contains(&variable) {
            continue;
        }

        match callbacks
            .iter_mut()
            .find(|callback| callback.argument_index == index)
        {
            Some(callback) => callback.variables.push(variable),
            None => callbacks.push(DecidingCallback {
                argument_index: index,
                return_type: callback_return.clone(),
                variables: vec![variable],
            }),
        }
    }
    callbacks
}

/// Rebuilds a type, replacing each unbound type variable for which `replace`
/// returns a type. Other unbound variables are kept as they are, so they still
/// get bound by later inference.
///
fn replace_unbound_variables(
    type_: &Arc<Type>,
    replace: &mut impl FnMut(u64) -> Option<Arc<Type>>,
) -> Arc<Type> {
    match type_.as_ref() {
        Type::Named {
            publicity,
            package,
            module,
            name,
            arguments,
            inferred_variant,
        } => Arc::new(Type::Named {
            publicity: *publicity,
            package: package.clone(),
            module: module.clone(),
            name: name.clone(),
            arguments: arguments
                .iter()
                .map(|argument| replace_unbound_variables(argument, replace))
                .collect(),
            inferred_variant: *inferred_variant,
        }),
        Type::Fn { arguments, return_ } => fn_(
            arguments
                .iter()
                .map(|argument| replace_unbound_variables(argument, replace))
                .collect(),
            replace_unbound_variables(return_, replace),
        ),
        Type::Tuple { elements } => tuple(
            elements
                .iter()
                .map(|element| replace_unbound_variables(element, replace))
                .collect(),
        ),
        Type::Var { type_: variable } => {
            let variable = variable.borrow().clone();
            match variable {
                TypeVar::Unbound { id } => replace(id).unwrap_or_else(|| type_.clone()),
                TypeVar::Link { type_ } => replace_unbound_variables(&type_, replace),
                TypeVar::Generic { .. } => type_.clone(),
            }
        }
    }
}

fn collect_unbound_variables(type_: &Type, variables: &mut Vec<u64>) {
    match type_ {
        Type::Named { arguments, .. } => {
            for argument in arguments {
                collect_unbound_variables(argument, variables);
            }
        }
        Type::Fn { arguments, return_ } => {
            for argument in arguments {
                collect_unbound_variables(argument, variables);
            }
            collect_unbound_variables(return_, variables);
        }
        Type::Tuple { elements } => {
            for element in elements {
                collect_unbound_variables(element, variables);
            }
        }
        Type::Var { type_ } => match &*type_.borrow() {
            TypeVar::Unbound { id } => {
                if !variables.contains(id) {
                    variables.push(*id);
                }
            }
            TypeVar::Link { type_ } => collect_unbound_variables(type_, variables),
            TypeVar::Generic { .. } => (),
        },
    }
}
