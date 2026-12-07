// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

use erlang_generation::BitArraySegmentSpecifier;

use crate::{analyse::Inferred, parse::LiteralFloatValue};

use super::*;
use src_span::SrcSpan;

/// This is used to generate the code for a pattern.
/// Most Gleam patterns can be translated to Erlang in a pretty straightforward
/// way but there's notable exceptions that require some extra bookeping, this
/// helps with that.
pub(super) struct PatternGenerator<'a, 'generator, 'module> {
    pub generator: &'generator mut FunctionGenerator<'a, 'module>,

    /// Not all Gleam patterns can be cleanly (or efficiently!) translated to
    /// Erlang ones. In particular, we allow aliasing almost all patterns like:
    ///
    /// ```gleam
    /// "a" as letter <> _ -> todo
    /// //  ^^^^^^^^^ This...
    /// <<1 as number, _:bits>> -> todo
    /// //  ^^^^^^^^^ ...or this!
    /// ```
    ///
    /// In those cases we generate a pattern matching on the literal value and
    /// keep track of the fact we'll have to define such variable in the
    /// following case branch.
    ///
    /// This map maps the name of those Gleam variables that have been
    /// introduced with an alias to their constant value and position.
    /// You can check the docs of `AliasedValue` for some more examples and a
    /// more in depth explanation.
    pub variables_to_add_later: HashMap<EcoString, AliasedLiteral>,
}

/// This is used to hold data about string prefix pattern with an alias like:
/// `"a" as letter <> _`.
///
/// This pattern cannot be easily translated to Erlang since it doesn't allow to
/// write something like this in a bitstring: `<<"a" = Letter, _:bits>>`.
/// So what the generator will do is it will generate the following simpler
/// pattern:
///
/// ```erl
/// <<"a", _:bits>>
/// % ^^^ Notice how this isn't bound to a `Letter` variable
/// ```
///
/// And it will return this data structure so we can then generate the needed
/// variable assignment later in the case body. So, overall, this:
///
/// ```gleam
/// "a" as letter <> _ -> ...
/// ```
///
/// Will become:
///
/// ```erl
/// <<"a", _:bits>> ->
///   Letter = "a",
///   ...
/// ```
///
/// > Note: We could have also generated slightly different code, where we use
/// > a guard `<<Letter, _:bits>> when Letter =:= "a"`. That would mean we don't
/// > have to add that additional variable binding; the problem is that the
/// > Erlang compiler doesn't seem to be able to optimise that as well as the
/// > one with the literal value in the pattern!
///
#[derive(Debug)]
pub enum AliasedLiteral {
    String {
        /// The location of the name given to the alias:
        ///
        /// ```gleam
        /// "a" as letter <> _
        /// //     ^^^^^^ This span here
        ///
        /// <<"a" as letter>>
        /// //       ^^^^^^ or, if we're dealing with bit arrays this span here
        /// ```
        ///
        location: SrcSpan,

        /// This is the content of the literal string.
        ///
        /// ```gleam
        ///   "książka" as word <> _
        /// // ^^^^^^^  This right here
        /// ```
        ///
        value: EcoString,
    },
    Int {
        /// The location of the name given to the alias:
        ///
        /// ```gleam
        /// <<1 as digit>>
        /// //     ^^^^^ This span here
        /// ```
        location: SrcSpan,

        /// The value of the literal int being aliased.
        value: BigInt,
    },
    Float {
        /// The location of the name given to the alias:
        ///
        /// ```gleam
        /// <<1.1 as number>>
        /// //       ^^^^^^ This span here
        /// ```
        location: SrcSpan,

        /// The value of the literal float being aliased.
        value: LiteralFloatValue,
    },
}

impl<'a, 'generator, 'module> PatternGenerator<'a, 'generator, 'module> {
    pub(super) fn new(generator: &'generator mut FunctionGenerator<'a, 'module>) -> Self {
        Self {
            generator,
            variables_to_add_later: HashMap::new(),
        }
    }

    pub(super) fn pattern<Output>(
        &mut self,
        builder: &mut impl ErlangBuilder<Output>,
        pattern: &'a TypedPattern,
    ) {
        match pattern {
            Pattern::Discard { location, .. } => builder.discard_pattern(*location),
            Pattern::Float {
                float_value,
                location,
                ..
            } => builder.float_pattern(*location, float_value.value()),
            Pattern::Int {
                int_value,
                location,
                ..
            } => builder.int_pattern(*location, int_value.clone()),
            Pattern::String {
                value, location, ..
            } => builder.string_pattern(*location, value),
            Pattern::Variable { name, location, .. } => {
                builder.variable_pattern(
                    *location,
                    &self.generator.new_erlang_variable(name, *location),
                );
            }

            Pattern::Assign {
                name,
                pattern,
                location,
            } => {
                builder.match_pattern(*location);
                self.pattern(builder, pattern);
                builder.variable_pattern(
                    *location,
                    &self.generator.new_erlang_variable(name, *location),
                );
            }

            Pattern::Tuple { elements, location } => {
                let tuple = builder.start_tuple_pattern(*location);
                for element in elements {
                    self.pattern(builder, element);
                }
                builder.end_tuple_pattern(tuple);
            }

            Pattern::List {
                elements,
                tail,
                location,
                ..
            } => {
                for element in elements {
                    builder.cons_list_pattern(*location);
                    self.pattern(builder, element);
                }
                if let Some(tail) = tail {
                    self.pattern(builder, &tail.pattern);
                } else {
                    builder.empty_list_pattern(SrcSpan {
                        start: location.end,
                        end: location.end,
                    });
                }
            }

            Pattern::Constructor {
                arguments,
                constructor,
                location,
                name_location,
                ..
            } => {
                let Inferred::Known(PatternConstructor { name, .. }) = constructor else {
                    panic!("uninferred constructor made it to codegen ")
                };

                if arguments.is_empty() {
                    builder.atom_pattern(*name_location, &to_snake_case(name));
                } else {
                    let tuple = builder.start_tuple_pattern(*location);
                    builder.atom_pattern(*name_location, &to_snake_case(name));
                    for argument in arguments {
                        self.pattern(builder, &argument.value);
                    }
                    builder.end_tuple_pattern(tuple);
                }
            }

            Pattern::StringPrefix {
                left_side_string,
                left_side_assignment,
                right_side_assignment,
                right_location,
                location,
                left_location,
            } => {
                // If the constant string prefix is being aliased we need to add
                // that value to the variables that are going to be generated
                // later:
                if let Some(StringPrefixLeftSideAssignment {
                    name: prefix_name,
                    name_start_position: prefix_name_start_position,
                    location: prefix_location,
                }) = left_side_assignment
                {
                    let prefix_name_location =
                        SrcSpan::new(*prefix_name_start_position, prefix_location.end);
                    let _ = self.variables_to_add_later.insert(
                        prefix_name.clone(),
                        AliasedLiteral::String {
                            location: prefix_name_location,
                            value: left_side_string.clone(),
                        },
                    );
                }

                let bit_array = builder.start_bit_array_pattern(*location);

                // We first generate a segment matching on the literal prefix.
                builder.bit_array_segment(*left_location);
                builder.string_pattern(*left_location, left_side_string);
                builder.bit_array_segment_default_size();
                builder.bit_array_segment_specifiers([BitArraySegmentSpecifier::Utf8]);

                // We then add a segment matching on the rest of the string.
                builder.bit_array_segment(*right_location);
                match right_side_assignment {
                    AssignName::Variable(name) => builder.variable_pattern(
                        *right_location,
                        &self.generator.new_erlang_variable(name, *right_location),
                    ),
                    AssignName::Discard(_) => builder.discard_pattern(*right_location),
                }
                builder.bit_array_segment_default_size();
                builder.bit_array_segment_specifiers([BitArraySegmentSpecifier::Binary]);

                builder.end_bit_array_pattern(bit_array);
            }

            Pattern::BitArray {
                segments, location, ..
            } => {
                let bit_array = builder.start_bit_array_pattern(*location);
                for segment in segments {
                    // When a bits segment has both size and unit as literal
                    // ints, multiply them so the unit specifier can be
                    // dropped. The BEAM rejects unit with bitstring.
                    let (bits_unit_value, size_value) = collect_bit_array_options(&segment.options);
                    let int_value = size_value.and_then(|v| match v {
                        Pattern::BitArraySize(BitArraySize::Int { int_value, .. }) => {
                            Some(int_value)
                        }
                        Pattern::Int { .. }
                        | Pattern::Float { .. }
                        | Pattern::String { .. }
                        | Pattern::Variable { .. }
                        | Pattern::BitArraySize(_)
                        | Pattern::Assign { .. }
                        | Pattern::Discard { .. }
                        | Pattern::List { .. }
                        | Pattern::Constructor { .. }
                        | Pattern::Tuple { .. }
                        | Pattern::BitArray { .. }
                        | Pattern::StringPrefix { .. }
                        | Pattern::Invalid { .. } => None,
                    });
                    let bits_unit_value = match (bits_unit_value, int_value) {
                        (Some(unit), Some(_)) => Some(unit),
                        _ => None,
                    };

                    builder.bit_array_segment(segment.location);
                    self.bit_array_pattern_segment_value(builder, segment);
                    if let (Some(int_value), Some(unit)) = (int_value, bits_unit_value) {
                        builder.int_expression(segment.location, int_value * unit);
                    } else {
                        self.bit_array_pattern_segment_size(builder, segment);
                    }
                    self.generator.bit_array_segment_specifiers(
                        builder,
                        segment,
                        bits_unit_value.is_some(),
                    );
                }
                builder.end_bit_array_pattern(bit_array);
            }

            Pattern::BitArraySize(size) => self.bit_array_size(builder, size),

            Pattern::Invalid { .. } => {
                panic!("invalid patterns should not reach code generation")
            }
        }
    }

    fn bit_array_size<Output>(
        &mut self,
        builder: &mut impl ErlangBuilder<Output>,
        size: &'a TypedBitArraySize,
    ) {
        match size {
            BitArraySize::Int {
                int_value,
                location,
                ..
            } => builder.int_expression(*location, int_value.clone()),
            BitArraySize::Block { inner, .. } => self.bit_array_size(builder, inner),

            BitArraySize::Variable {
                constructor, name, ..
            } => match self.variables_to_add_later.get(name) {
                Some(AliasedLiteral::Int { value, location }) => {
                    builder.int_expression(*location, value.clone())
                }
                Some(_) => panic!("segment size that is not int made it through type checking"),
                None => {
                    let constructor = constructor.as_ref().expect("variable with no constructor");
                    match &constructor.variant {
                        ValueConstructorVariant::ModuleConstant { literal, .. } => {
                            self.generator.inlined_constant(builder, literal);
                        }
                        ValueConstructorVariant::LocalVariable { location, .. } => {
                            builder.variable(*location, &self.generator.local_var_name(location));
                        }
                        ValueConstructorVariant::ModuleFn { .. }
                        | ValueConstructorVariant::Record { .. } => panic!("invalid segment"),
                    }
                }
            },

            // Records are tuples with the tag first, so a record's first field
            // is the tuple's second element.
            BitArraySize::FieldAccess {
                location,
                index,
                container,
                ..
            } => {
                let index = index.expect("record field access with no index");
                let call =
                    builder.start_remote_call(*location, ErlangModuleName::erlang(), "element");
                builder.int_expression(*location, (index + 2).into());
                self.bit_array_size(builder, container);
                builder.end_call(call);
            }

            BitArraySize::ModuleSelect { constructor, .. } => match &constructor.variant {
                ValueConstructorVariant::ModuleConstant { literal, .. } => {
                    self.generator.inlined_constant(builder, literal);
                }
                ValueConstructorVariant::LocalVariable { .. }
                | ValueConstructorVariant::ModuleFn { .. }
                | ValueConstructorVariant::Record { .. } => panic!("invalid segment"),
            },

            BitArraySize::BinaryOperator {
                operator,
                left,
                right,
                location,
            } => {
                let operator = match operator {
                    IntOperator::Add => "+",
                    IntOperator::Subtract => "-",
                    IntOperator::Multiply => "*",
                    IntOperator::Divide => {
                        return self.bit_array_size_divide(location, builder, left, right, "div");
                    }
                    IntOperator::Remainder => {
                        return self.bit_array_size_divide(location, builder, left, right, "rem");
                    }
                };
                builder.binary_operator(*location, operator);
                self.bit_array_size(builder, left);
                self.bit_array_size(builder, right);
            }
        }
    }

    fn bit_array_pattern_segment_value<Output>(
        &mut self,
        builder: &mut impl ErlangBuilder<Output>,
        segment: &'a TypedPatternBitArraySegment,
    ) {
        let Pattern::Assign {
            name,
            location,
            pattern,
        } = segment.value.as_ref()
        else {
            // If the pattern is not an assign, it needs no extra care, we can
            // just produce the code for such pattern!
            self.pattern(builder, &segment.value);
            return;
        };

        // But if we're dealing with an assign pattern inside a bit array
        // segment we have to give it the same treatment we reserve for string
        // prefixes (after all those are aliased bit array patterns too, since
        // strings are just bitstrings!).
        //
        // After reading the docs for those you might already be familiar with
        // the problem. But it's still worth going over that too one more time.
        // In Gleam we can write `<<1 as a, _:bits>>` but in Erlang we can't
        // produce the following pattern: `<<1 = A, _:bits>>`.
        // So what we will do is match on the literal value and keep track of
        // the constant value we'll have to add into scope later.
        let aliased_value = match pattern.as_ref() {
            Pattern::Int { int_value, .. } => AliasedLiteral::Int {
                location: *location,
                value: int_value.clone(),
            },

            Pattern::Float { float_value, .. } => AliasedLiteral::Float {
                location: *location,
                value: *float_value,
            },
            Pattern::String { value, .. } => AliasedLiteral::String {
                location: *location,
                value: value.clone(),
            },

            // Aliasing a discard is the same as just producing a variable
            // pattern, that makes things even simpler, we can just produce the
            // code for a variable pattern with the wanted name and call it a day
            Pattern::Discard { .. } => {
                builder.variable_pattern(
                    *location,
                    &self.generator.new_erlang_variable(name, *location),
                );
                return;
            }

            Pattern::Variable { .. }
            | Pattern::BitArraySize(_)
            | Pattern::Assign { .. }
            | Pattern::List { .. }
            | Pattern::Constructor { .. }
            | Pattern::Tuple { .. }
            | Pattern::BitArray { .. }
            | Pattern::StringPrefix { .. }
            | Pattern::Invalid { .. } => {
                panic!("invalid pattern inside aliased bit array pattern segment")
            }
        };

        let _ = self
            .variables_to_add_later
            .insert(name.clone(), aliased_value);
        self.pattern(builder, pattern);
    }

    fn bit_array_pattern_segment_size<Output>(
        &mut self,
        builder: &mut impl ErlangBuilder<Output>,
        segment: &'a TypedPatternBitArraySegment,
    ) {
        let Some(size) = segment.size() else {
            builder.bit_array_segment_default_size();
            return;
        };
        let TypedPattern::BitArraySize(size) = size else {
            panic!("invalid size in pattern size segment")
        };
        self.bit_array_size(builder, size);
    }

    fn bit_array_size_divide<Output>(
        &mut self,
        location: &'a SrcSpan,
        builder: &mut impl ErlangBuilder<Output>,
        left: &'a TypedBitArraySize,
        right: &'a TypedBitArraySize,
        operator: &'static str,
    ) {
        if right.non_zero_compile_time_number() {
            builder.binary_operator(*location, operator);
            self.bit_array_size(builder, left);
            self.bit_array_size(builder, right);
        } else {
            let case = builder.start_case(*location);
            self.bit_array_size(builder, right);
            let case = builder.end_case_subject(case);

            let clause = builder.start_case_clause(*location);
            builder.int_pattern(*location, BigInt::ZERO);
            let clause = builder.end_clause_pattern(clause);
            let clause = builder.end_clause_guards(clause);
            builder.int_expression(*location, BigInt::ZERO);
            builder.end_clause_body(clause);

            let clause = builder.start_case_clause(*location);
            let denominator = self.generator.new_generated_variable();
            builder.variable_pattern(right.location(), &denominator);
            let clause = builder.end_clause_pattern(clause);
            let clause = builder.end_clause_guards(clause);
            builder.binary_operator(*location, operator);
            self.bit_array_size(builder, left);
            builder.variable(right.location(), &denominator);
            builder.end_clause_body(clause);
            builder.end_case(case);
        }
    }
}
