// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

use crate::parse::error::{
    InvalidUnicodeEscapeError, LexicalError, LexicalErrorType, ParseError, ParseErrorType,
};
use crate::parse::lexer::make_tokenizer;
use crate::parse::token::Token;
use crate::warning::WarningEmitter;
use camino::Utf8PathBuf;
use src_span::SrcSpan;

use ecow::EcoString;
use itertools::Itertools;
use pretty_assertions::assert_eq;

macro_rules! assert_error {
    ($src:expr, $error:expr $(,)?) => {
        let result = crate::parse::parse_statement_sequence($src).expect_err("should not parse");
        assert_eq!(($src, $error), ($src, result),);
    };
    ($src:expr) => {
        let error = $crate::parse::tests::expect_error($src);
        let output = format!("----- SOURCE CODE\n{}\n\n----- ERROR\n{}", $src, error);
        insta::assert_snapshot!(insta::internals::AutoName, output, $src);
    };
}

macro_rules! assert_module_error {
    ($src:expr) => {
        let error = $crate::parse::tests::expect_module_error($src);
        let output = format!("----- SOURCE CODE\n{}\n\n----- ERROR\n{}", $src, error);
        insta::assert_snapshot!(insta::internals::AutoName, output, $src);
    };
}

macro_rules! assert_parse_module {
    ($src:expr) => {
        let result = crate::parse::parse_module(
            camino::Utf8PathBuf::from("test/path"),
            $src,
            &crate::warning::WarningEmitter::null(),
        )
        .expect("should parse");
        insta::assert_snapshot!(insta::internals::AutoName, &format!("{:#?}", result), $src);
    };
}

macro_rules! assert_parse {
    ($src:expr) => {
        let result = crate::parse::parse_statement_sequence($src).expect("should parse");
        insta::assert_snapshot!(insta::internals::AutoName, &format!("{:#?}", result), $src);
    };
}

pub fn expect_module_error(src: &str) -> String {
    let result =
        crate::parse::parse_module(Utf8PathBuf::from("test/path"), src, &WarningEmitter::null())
            .expect_err("should not parse");
    let error = crate::error::Error::Parse {
        src: src.into(),
        path: Utf8PathBuf::from("/src/parse/error.gleam"),
        error: Box::new(result),
    };
    error.pretty_string()
}

pub fn expect_error(src: &str) -> String {
    let result = crate::parse::parse_statement_sequence(src).expect_err("should not parse");
    let error = crate::error::Error::Parse {
        src: src.into(),
        path: Utf8PathBuf::from("/src/parse/error.gleam"),
        error: Box::new(result),
    };
    error.pretty_string()
}

#[test]
fn int_tests() {
    // bad binary digit
    assert_error!(
        "0b012",
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::DigitOutOfRadix,
                    location: SrcSpan { start: 4, end: 4 },
                }
            }),
            location: SrcSpan { start: 4, end: 4 },
        }
    );
    // bad octal digit
    assert_error!(
        "0o12345678",
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::DigitOutOfRadix,
                    location: SrcSpan { start: 9, end: 9 },
                }
            }),
            location: SrcSpan { start: 9, end: 9 },
        }
    );
    // no int value
    assert_error!(
        "0x",
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::RadixIntNoValue,
                    location: SrcSpan { start: 1, end: 1 },
                }
            }),
            location: SrcSpan { start: 1, end: 1 },
        }
    );
    // trailing underscore
    assert_error!(
        "1_000_",
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::NumTrailingUnderscore,
                    location: SrcSpan { start: 5, end: 5 },
                }
            }),
            location: SrcSpan { start: 5, end: 5 },
        }
    );
}

#[test]
fn string_bad_character_escape() {
    assert_error!(
        r#""\g""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::BadStringEscape,
                    location: SrcSpan { start: 1, end: 2 },
                }
            }),
            location: SrcSpan { start: 1, end: 2 },
        }
    );
}

#[test]
fn string_bad_character_escape_leading_backslash() {
    assert_error!(
        r#""\\\g""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::BadStringEscape,
                    location: SrcSpan { start: 3, end: 4 },
                }
            }),
            location: SrcSpan { start: 3, end: 4 },
        }
    );
}

#[test]
fn string_freestanding_unicode_escape_sequence() {
    assert_error!(
        r#""\u""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::MissingOpeningBrace,
                    ),
                    location: SrcSpan { start: 2, end: 3 },
                }
            }),
            location: SrcSpan { start: 2, end: 3 },
        }
    );
}

#[test]
fn string_unicode_escape_sequence_no_braces() {
    assert_error!(
        r#""\u65""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::MissingOpeningBrace,
                    ),
                    location: SrcSpan { start: 2, end: 3 },
                }
            }),
            location: SrcSpan { start: 2, end: 3 },
        }
    );
}

#[test]
fn string_unicode_escape_sequence_invalid_hex() {
    assert_error!(
        r#""\u{z}""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::ExpectedHexDigitOrCloseBrace,
                    ),
                    location: SrcSpan { start: 4, end: 5 },
                }
            }),
            location: SrcSpan { start: 4, end: 5 },
        }
    );
}

#[test]
fn string_unclosed_unicode_escape_sequence() {
    assert_error!(
        r#""\u{039a""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::ExpectedHexDigitOrCloseBrace,
                    ),
                    location: SrcSpan { start: 8, end: 9 },
                }
            }),
            location: SrcSpan { start: 8, end: 9 },
        }
    );
}

#[test]
fn string_empty_unicode_escape_sequence() {
    assert_error!(
        r#""\u{}""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::InvalidNumberOfHexDigits,
                    ),
                    location: SrcSpan { start: 1, end: 5 },
                }
            }),
            location: SrcSpan { start: 1, end: 5 },
        }
    );
}

#[test]
fn string_overlong_unicode_escape_sequence() {
    assert_error!(
        r#""\u{0011f601}""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::InvalidNumberOfHexDigits,
                    ),
                    location: SrcSpan { start: 1, end: 13 },
                }
            }),
            location: SrcSpan { start: 1, end: 13 },
        }
    );
}

#[test]
fn string_invalid_unicode_escape_sequence() {
    assert_error!(
        r#""\u{110000}""#,
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidUnicodeEscape(
                        InvalidUnicodeEscapeError::InvalidCodepoint,
                    ),
                    location: SrcSpan { start: 1, end: 11 },
                }
            }),
            location: SrcSpan { start: 1, end: 11 },
        }
    );
}

#[test]
fn bit_array() {
    // non int value in bit array unit option
    assert_error!(
        "let x = <<1:unit(0)>> x",
        ParseError {
            error: Box::new(ParseErrorType::InvalidBitArrayUnit),
            location: SrcSpan { start: 17, end: 18 }
        }
    );
}

#[test]
fn bit_array1() {
    assert_error!(
        "let x = <<1:unit(257)>> x",
        ParseError {
            error: Box::new(ParseErrorType::InvalidBitArrayUnit),
            location: SrcSpan { start: 17, end: 20 }
        }
    );
}

#[test]
fn bit_array2() {
    // patterns cannot be nested
    assert_error!(
        "case <<>> { <<<<1>>:bits>> -> 1 }",
        ParseError {
            error: Box::new(ParseErrorType::NestedBitArrayPattern),
            location: SrcSpan { start: 14, end: 19 }
        }
    );
}

// https://github.com/gleam-lang/gleam/issues/3125
#[test]
fn triple_equals() {
    assert_error!(
        "let wobble:Int = 32
        wobble === 42",
        ParseError {
            error: Box::new(ParseErrorType::LexError {
                error: LexicalError {
                    error: LexicalErrorType::InvalidTripleEqual,
                    location: SrcSpan { start: 35, end: 38 },
                }
            }),
            location: SrcSpan { start: 35, end: 38 },
        }
    );
}

#[test]
fn triple_equals_with_whitespace() {
    assert_error!(
        "let wobble:Int = 32
        wobble ==     = 42",
        ParseError {
            error: Box::new(ParseErrorType::OpNakedRight),
            location: SrcSpan { start: 35, end: 37 },
        }
    );
}

#[test]
fn invalid_assignment_shorthand_plus_equals() {
    assert_error!(
        "let wobble: Int = 32
wobble += 1"
    );
}

#[test]
fn invalid_assignment_shorthand_plus_plus() {
    assert_error!(
        "let wobble: Int = 32
wobble++"
    );
}

#[test]
fn invalid_assignment_shorthand_minus_equals() {
    assert_error!(
        "let wobble: Int = 32
wobble -= 1"
    );
}

#[test]
fn invalid_assignment_shorthand_times_equals() {
    assert_error!(
        "let wobble: Int = 32
wobble *= 1"
    );
}

#[test]
fn invalid_assignment_shorthand_divide_equals() {
    assert_error!(
        "let wobble: Int = 32
wobble /= 1"
    );
}

#[test]
fn invalid_assignment_shorthand_modulo_equals() {
    assert_error!(
        "let wobble: Int = 32
wobble %= 1"
    );
}

#[test]
fn merge_conflict_full() {
    assert_error!(
        "<<<<<<< HEAD
  io.println(\"Hello Wibble!\")
=======
  io.println(\"Hello Wobble!\")
>>>>>>> main"
    );
}

#[test]
fn merge_conflict_equals() {
    assert_error!(
        "let wobble: Int = 32
======="
    );
}

#[test]
fn six_equals_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
======"
    );
}

#[test]
fn merge_conflict_lt() {
    assert_error!(
        "let wobble: Int = 32
<<<<<<<"
    );
}

#[test]
fn merge_conflict_lt_with_head() {
    assert_error!(
        "let wobble: Int = 32
<<<<<<< HEAD"
    );
}

#[test]
fn four_lt_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
<<<<"
    );
}

#[test]
fn five_lt_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
<<<<<"
    );
}

#[test]
fn six_lt_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
<<<<<<"
    );
}

#[test]
fn merge_conflict_gt() {
    assert_error!(
        "let wobble: Int = 32
>>>>>>>"
    );
}

#[test]
fn merge_conflict_gt_with_branch_name() {
    assert_error!(
        "let wobble: Int = 32
>>>>>>> main"
    );
}

#[test]
fn four_gt_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
>>>>"
    );
}

#[test]
fn five_gt_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
>>>>>"
    );
}

#[test]
fn six_gt_not_merge_conflict() {
    assert_error!(
        "let wobble: Int = 32
>>>>>>"
    );
}

// The error for this invalid syntax been moved to type checker, so that the
// langauge server can provide a fix for it.
#[test]
fn pointless_list_prepend_should_parse() {
    assert_parse!("let xs = [] [..xs]");
}

// https://github.com/gleam-lang/gleam/issues/1613
#[test]
fn anonymous_function_labeled_arguments() {
    assert_error!(
        "let anon_subtract = fn (minuend a: Int, subtrahend b: Int) -> Int {
  a - b
}",
        ParseError {
            location: SrcSpan { start: 24, end: 31 },
            error: Box::new(ParseErrorType::UnexpectedLabel)
        }
    );
}

#[test]
fn no_let_binding() {
    assert_error!(
        "wibble = 32",
        ParseError {
            location: SrcSpan { start: 7, end: 8 },
            error: Box::new(ParseErrorType::NoLetBinding)
        }
    );
}

#[test]
fn no_let_binding1() {
    assert_error!(
        "wibble:Int = 32",
        ParseError {
            location: SrcSpan { start: 6, end: 7 },
            error: Box::new(ParseErrorType::NoLetBinding)
        }
    );
}

#[test]
fn no_let_binding2() {
    assert_error!(
        "let wobble:Int = 32
        wobble = 42",
        ParseError {
            location: SrcSpan { start: 35, end: 36 },
            error: Box::new(ParseErrorType::NoLetBinding)
        }
    );
}

#[test]
fn no_let_binding3() {
    assert_error!(
        "[x] = [2]",
        ParseError {
            location: SrcSpan { start: 4, end: 5 },
            error: Box::new(ParseErrorType::NoLetBinding)
        }
    );
}

#[test]
fn with_let_binding3() {
    // The same with `let assert` must parse:
    assert_parse!("let assert [x] = [2]");
}

#[test]
fn with_let_binding3_and_annotation() {
    assert_parse!("let assert [x]: List(Int) = [2]");
}

#[test]
fn no_eq_after_binding() {
    assert_error!(
        "let wibble",
        ParseError {
            location: SrcSpan { start: 4, end: 10 },
            error: Box::new(ParseErrorType::ExpectedEqual)
        }
    );
}

#[test]
fn no_eq_after_binding1() {
    assert_error!(
        "let wibble
        wibble = 4",
        ParseError {
            location: SrcSpan { start: 4, end: 10 },
            error: Box::new(ParseErrorType::ExpectedEqual)
        }
    );
}

#[test]
fn echo_followed_by_expression_ends_where_expression_ends() {
    assert_parse!("echo wibble");
}

#[test]
fn echo_with_simple_expression_1() {
    assert_parse!("echo wibble as message");
}

#[test]
fn echo_with_simple_expression_2() {
    assert_parse!("echo wibble as \"message\"");
}

#[test]
fn echo_with_complex_expression() {
    assert_parse!("echo wibble as { this <> complex }");
}

#[test]
fn echo_with_no_expressions_after_it() {
    assert_parse!("echo");
}

#[test]
fn echo_with_no_expressions_after_it_but_a_message() {
    assert_parse!("echo as message");
}

#[test]
fn echo_with_block() {
    assert_parse!("echo { 1 + 1 }");
}

#[test]
fn echo_has_lower_precedence_than_binop() {
    assert_parse!("echo 1 + 1");
}

#[test]
fn echo_in_a_pipeline() {
    assert_parse!("[] |> echo |> wibble");
}

#[test]
fn echo_has_lower_precedence_than_pipeline() {
    assert_parse!("echo wibble |> wobble |> woo");
}

#[test]
fn echo_cannot_have_an_expression_in_a_pipeline() {
    // So this is actually two pipelines!
    assert_parse!("[] |> echo fun |> wibble");
}

#[test]
fn panic_with_echo() {
    assert_parse!("panic as echo \"string\"");
}

#[test]
fn panic_with_echo_and_message() {
    assert_parse!("panic as echo wibble as message");
}

#[test]
fn echo_with_panic() {
    assert_parse!("echo panic as \"a\"");
}

#[test]
fn echo_with_panic_and_message() {
    assert_parse!("echo panic as \"a\"");
}

#[test]
fn echo_with_panic_and_messages() {
    assert_parse!("echo panic as \"a\" as \"b\"");
}

#[test]
fn echo_with_assert_and_message_1() {
    assert_parse!("assert 1 == echo 2 as this_belongs_to_echo");
}

#[test]
fn echo_with_assert_and_message_2() {
    assert_parse!("assert echo True as this_belongs_to_echo");
}

#[test]
fn echo_with_assert_and_messages_1() {
    assert_parse!("assert 1 == echo 2 as this_belongs_to_echo as this_belongs_to_assert");
}

#[test]
fn echo_with_assert_and_messages_2() {
    assert_parse!("assert echo True as this_belongs_to_echo as this_belongs_to_assert");
}

#[test]
fn echo_with_assert_and_messages_3() {
    assert_parse!("assert echo 1 == 2 as this_belongs_to_echo as this_belongs_to_assert");
}

#[test]
fn echo_with_let_assert_and_message() {
    assert_parse!("let assert 1 = echo 2 as this_belongs_to_echo");
}

#[test]
fn echo_with_let_assert_and_messages() {
    assert_parse!("let assert 1 = echo 1 as this_belongs_to_echo as this_belongs_to_assert");
}

#[test]
fn repeated_echos() {
    assert_parse!("echo echo echo 1");
}

#[test]
fn echo_at_start_of_pipeline_wraps_the_whole_thing() {
    assert_parse!("echo 1 |> wibble |> wobble");
}

#[test]
fn no_let_binding_snapshot_1() {
    assert_error!("wibble = 4");
}

#[test]
fn no_let_binding_snapshot_2() {
    assert_error!("wibble:Int = 4");
}

#[test]
fn no_let_binding_snapshot_3() {
    assert_error!(
        "let wobble:Int = 32
        wobble = 42"
    );
}

#[test]
fn no_eq_after_binding_snapshot_1() {
    assert_error!("let wibble");
}
#[test]
fn no_eq_after_binding_snapshot_2() {
    assert_error!(
        "let wibble
        wibble = 4"
    );
}

#[test]
fn discard_left_hand_side_of_concat_pattern() {
    assert_error!(
        r#"
        case "" {
          _ <> rest -> rest
        }
        "#
    );
}

#[test]
fn assign_left_hand_side_of_concat_pattern() {
    assert_error!(
        r#"
        case "" {
          first <> rest -> rest
        }
        "#
    );
}

#[test]
fn discard_infix_and_match_suffix_of_concat_pattern() {
    assert_error!(
        r#"case "" {
    "prefix" <> _ <> "suffix" -> Nil
}"#
    );
}

#[test]
fn assign_infix_and_match_suffix_of_concat_pattern() {
    assert_error!(
        r#"case "" {
    "prefix" <> infix <> "suffix" -> infix
}"#
    );
}

#[test]
fn incomplete_suffix_match_in_concat_pattern() {
    assert_error!(
        r#"case "" {
    "prefix" <> wibble <> -> wibble
}"#
    );
}

// https://github.com/gleam-lang/gleam/issues/1890
#[test]
fn valueless_list_spread_expression() {
    assert_error!(r#"let x = [1, 2, 3, ..]"#);
}

// https://github.com/gleam-lang/gleam/issues/2035
#[test]
fn semicolons() {
    assert_error!(r#"{ 2 + 3; - -5; }"#);
}

#[test]
fn bare_expression() {
    assert_parse!(r#"1"#);
}

// https://github.com/gleam-lang/gleam/issues/1991
#[test]
fn block_of_one() {
    assert_parse!(r#"{ 1 }"#);
}

// https://github.com/gleam-lang/gleam/issues/1991
#[test]
fn block_of_two() {
    assert_parse!(r#"{ 1 2 }"#);
}

// https://github.com/gleam-lang/gleam/issues/1991
#[test]
fn nested_block() {
    assert_parse!(r#"{ 1 { 1.0 2.0 } 3 }"#);
}

// https://github.com/gleam-lang/gleam/issues/1831
#[test]
fn argument_scope() {
    assert_error!(
        "
1 + let a = 5
a
"
    );
}

#[test]
fn multiple_external_for_same_project_erlang() {
    assert_module_error!(
        r#"
@external(erlang, "one", "two")
@external(erlang, "three", "four")
pub fn one(x: Int) -> Int {
  todo
}
"#
    );
}

#[test]
fn multiple_external_for_same_project_javascript() {
    assert_module_error!(
        r#"
@external(javascript, "one", "two")
@external(javascript, "three", "four")
pub fn one(x: Int) -> Int {
  todo
}
"#
    );
}

#[test]
fn unknown_external_target() {
    assert_module_error!(
        r#"
@external(erl, "one", "two")
pub fn one(x: Int) -> Int {
  todo
}"#
    );
}

#[test]
fn external_with_no_arguments() {
    assert_module_error!(
        r#"
@external
pub fn one(x: Int) -> Int {
  todo
}"#
    );
}

#[test]
fn unknown_target() {
    assert_module_error!(
        r#"
@target(abc)
pub fn one() {}"#
    );
}

#[test]
fn missing_target() {
    assert_module_error!(
        r#"
@target()
pub fn one() {}"#
    );
}

#[test]
fn missing_target_and_bracket() {
    assert_module_error!(
        r#"
@target(
pub fn one() {}"#
    );
}

#[test]
fn unknown_attribute() {
    assert_module_error!(
        r#"@go_faster()
pub fn main() { 1 }"#
    );
}

#[test]
fn incomplete_function() {
    assert_error!("fn()");
}

#[test]
fn multiple_deprecation_attributes() {
    assert_module_error!(
        r#"
@deprecated("1")
@deprecated("2")
pub fn main() -> Nil {
  Nil
}
"#
    );
}

#[test]
fn deprecation_with_no_message() {
    assert_module_error!(
        r#"
@deprecated
pub fn main() -> Nil {
  Nil
}
"#
    );
}

#[test]
fn deprecation_with_no_message_on_constructor() {
    assert_module_error!(
        r#"
pub type HashAlgorithm {
  @deprecated
  Md5
  Sha224
  Sha512
}
"#
    );
}

#[test]
fn deprecation_without_message() {
    assert_module_error!(
        r#"
@deprecated()
pub fn main() -> Nil {
  Nil
}
"#
    );
}

#[test]
fn multiple_internal_attributes() {
    assert_module_error!(
        r#"
@internal
@internal
pub fn main() -> Nil {
  Nil
}
"#
    );
}

#[test]
fn attributes_with_no_definition() {
    assert_module_error!(
        r#"
@deprecated("1")
@target(erlang)
"#
    );
}

#[test]
fn external_attribute_with_custom_type() {
    assert_parse_module!(
        r#"
@external(erlang, "gleam_stdlib", "dict")
@external(javascript, "./gleam_stdlib.d.ts", "Dict")
pub type Dict(key, value)
"#
    );
}

#[test]
fn external_attribute_with_non_fn_definition() {
    assert_module_error!(
        r#"
@external(erlang, "module", "fun")
pub type Fun = Fun
"#
    );
}

#[test]
fn attributes_with_improper_definition() {
    assert_module_error!(
        r#"
@deprecated("1")
@external(erlang, "module", "fun")
"#
    );
}

#[test]
fn const_with_function_call() {
    assert_module_error!(
        r#"
pub fn wibble() { 123 }
const wib: Int = wibble()
"#
    );
}

#[test]
fn const_with_function_call_with_args() {
    assert_module_error!(
        r#"
pub fn wibble() { 123 }
const wib: Int = wibble(1, "wobble")
"#
    );
}

#[test]
fn import_type() {
    assert_parse_module!(r#"import wibble.{type Wobble, Wobble, type Wabble}"#);
}

#[test]
fn reserved_auto() {
    assert_module_error!(r#"const auto = 1"#);
}

#[test]
fn reserved_delegate() {
    assert_module_error!(r#"const delegate = 1"#);
}

#[test]
fn reserved_derive() {
    assert_module_error!(r#"const derive = 1"#);
}

#[test]
fn reserved_else() {
    assert_module_error!(r#"const else = 1"#);
}

#[test]
fn reserved_implement() {
    assert_module_error!(r#"const implement = 1"#);
}

#[test]
fn reserved_macro() {
    assert_module_error!(r#"const macro = 1"#);
}

#[test]
fn reserved_test() {
    assert_module_error!(r#"const test = 1"#);
}

#[test]
fn reserved_echo() {
    assert_module_error!(r#"const echo = 1"#);
}

#[test]
fn capture_with_name() {
    assert_module_error!(
        r#"
pub fn main() {
  add(_name, 1)
}

fn add(x, y) {
  x + y
}
"#
    );
}

#[test]
fn list_spread_with_no_tail_in_the_middle_of_a_list() {
    assert_module_error!(
        r#"
pub fn main() -> Nil {
  let xs = [1, 2, 3]
  [1, 2, .., 3 + 3, 4]
}
"#
    );
}

#[test]
fn list_spread_followed_by_extra_items() {
    assert_module_error!(
        r#"
pub fn main() -> Nil {
  let xs = [1, 2, 3]
  [1, 2, ..xs, 3 + 3, 4]
}
"#
    );
}

#[test]
fn list_spread_followed_by_extra_item_and_another_spread() {
    assert_module_error!(
        r#"
pub fn main() -> Nil {
  let xs = [1, 2, 3]
  let ys = [5, 6, 7]
  [..xs, 4, ..ys]
}
"#
    );
}

#[test]
fn list_spread_followed_by_other_spread() {
    assert_module_error!(
        r#"
pub fn main() -> Nil {
  let xs = [1, 2, 3]
  let ys = [5, 6, 7]
  [1, ..xs, ..ys]
}
"#
    );
}

#[test]
fn list_spread_as_first_item_followed_by_other_items() {
    assert_module_error!(
        r#"
pub fn main() -> Nil {
  let xs = [1, 2, 3]
  [..xs, 3 + 3, 4]
}
"#
    );
}

// Tests for nested tuples and structs in tuples
// https://github.com/gleam-lang/gleam/issues/1980

#[test]
fn nested_tuples() {
    assert_parse!(
        r#"
let tup = #(#(5, 6))
{tup.0}.1
"#
    );
}

#[test]
fn nested_tuples_no_block() {
    assert_parse!(
        r#"
let tup = #(#(5, 6))
tup.0.1
"#
    );
}

#[test]
fn deeply_nested_tuples() {
    assert_parse!(
        r#"
let tup = #(#(#(#(4))))
{{{tup.0}.0}.0}.0
"#
    );
}

#[test]
fn deeply_nested_tuples_no_block() {
    assert_parse!(
        r#"
let tup = #(#(#(#(4))))
tup.0.0.0.0
"#
    );
}

#[test]
fn inner_single_quote_parses() {
    assert_parse!(
        r#"
let a = "inner 'quotes'"
"#
    );
}

#[test]
fn string_single_char_suggestion() {
    assert_module_error!(
        "
    pub fn main() {
        let a = 'example'
      }
    "
    );
}

#[test]
fn private_internal_const() {
    assert_module_error!(
        "
@internal
const wibble = 1
"
    );
}

#[test]
fn private_internal_type_alias() {
    assert_module_error!(
        "
@internal
type Alias = Int
"
    );
}

#[test]
fn private_internal_function() {
    assert_module_error!(
        "
@internal
fn wibble() { todo }
"
    );
}

#[test]
fn private_internal_type() {
    assert_module_error!(
        "
@internal
type Wibble {
  Wibble
}
"
    );
}

#[test]
fn wrong_record_access_pattern() {
    assert_module_error!(
        "
pub fn main() {
  case wibble {
    wibble.thing -> 1
  }
}
"
    );
}

#[test]
fn tuple_invalid_expr() {
    assert_module_error!(
        "
fn main() {
    #(1, 2, const)
}
"
    );
}

#[test]
fn bit_array_invalid_segment() {
    assert_module_error!(
        "
fn main() {
    <<72, 101, 108, 108, 111, 44, 32, 74, 111, 101, const>>
}
"
    );
}

#[test]
fn case_invalid_expression() {
    assert_module_error!(
        "
fn main() {
    case 1, type {
        _, _ -> 0
    }
}
"
    );
}

#[test]
fn case_invalid_case_pattern() {
    assert_module_error!(
        "
fn main() {
    case 1 {
        -> -> 0
    }
}
"
    );
}

#[test]
fn case_clause_no_subject() {
    assert_module_error!(
        "
fn main() {
    case 1 {
      -> 1
      _ -> 2
    }
}
"
    );
}

#[test]
fn case_alternative_clause_no_subject() {
    assert_module_error!(
        "
fn main() {
    case 1 {
      1 | -> 1
      _ -> 1
    }
}
"
    );
}

#[test]
fn use_invalid_assignments() {
    assert_module_error!(
        "
fn main() {
    use fn <- result.try(get_username())
}
"
    );
}

#[test]
fn assignment_pattern_invalid_tuple() {
    assert_module_error!(
        "
fn main() {
    let #(a, case, c) = #(1, 2, 3)
}
"
    );
}

#[test]
fn assignment_pattern_invalid_bit_segment() {
    assert_module_error!(
        "
fn main() {
    let <<b1, pub>> = <<24, 3>>
}
"
    );
}

#[test]
fn case_list_pattern_after_spread() {
    assert_module_error!(
        "
fn main() {
    case somelist {
        [..rest, last] -> 1
        _ -> 2
    }
}
"
    );
}

#[test]
fn type_invalid_constructor() {
    assert_module_error!(
        "
type A {
    A(String)
    type
}
"
    );
}

// Tests whether diagnostic presents an example of how to formulate a proper
// record constructor based off a common user error pattern.
// https://github.com/gleam-lang/gleam/issues/3324

#[test]
fn type_invalid_record_constructor() {
    assert_module_error!(
        "
pub type User {
    name: String,
}
"
    );
}

#[test]
fn type_invalid_record_constructor_without_field_type() {
    assert_module_error!(
        "
pub opaque type User {
    name
}
"
    );
}

#[test]
fn type_invalid_record_constructor_invalid_field_type() {
    assert_module_error!(
        r#"
type User {
    name: "Test User",
}
"#
    );
}

#[test]
fn type_invalid_type_name() {
    assert_module_error!(
        "
type A(a, type) {
    A
}
"
    );
}

#[test]
fn type_invalid_constructor_arg() {
    assert_module_error!(
        "
type A {
    A(type: String)
}
"
    );
}

#[test]
fn type_invalid_record() {
    assert_module_error!(
        "
type A {
    One
    Two
    3
}
"
    );
}

#[test]
fn function_type_invalid_param_type() {
    assert_module_error!(
        "
fn f(g: fn(Int, 1) -> Int) -> Int {
  g(0, 1)
}
"
    );
}

#[test]
fn function_invalid_signature() {
    assert_module_error!(
        r#"
fn f(a, "b") -> String {
    a <> b
}
"#
    );
}

#[test]
fn const_invalid_tuple() {
    assert_module_error!(
        "
const a = #(1, 2, <-)
"
    );
}

#[test]
fn const_invalid_list() {
    assert_module_error!(
        "
const a = [1, 2, <-]
"
    );
}

#[test]
fn const_invalid_bit_array_segment() {
    assert_module_error!(
        "
const a = <<1, 2, <->>
"
    );
}

#[test]
fn const_invalid_record_constructor() {
    assert_module_error!(
        "
type A {
    A(String, Int)
}
const a = A(\"a\", let)
"
    );
}

// record access should parse even if there is no label written
#[test]
fn record_access_no_label() {
    assert_parse_module!(
        "
type Wibble {
    Wibble(wibble: String)
}

fn wobble() {
  Wibble(\"a\").
}
"
    );
}

#[test]
fn newline_tokens() {
    assert_eq!(
        make_tokenizer("1\n\n2\n").collect_vec(),
        [
            Ok((
                0,
                Token::Int {
                    value: "1".into(),
                    int_value: 1.into()
                },
                1
            )),
            Ok((1, Token::NewLine, 2)),
            Ok((2, Token::NewLine, 3)),
            Ok((
                3,
                Token::Int {
                    value: "2".into(),
                    int_value: 2.into()
                },
                4
            )),
            Ok((4, Token::NewLine, 5))
        ]
    );
}

#[test]
fn crlf_source_exact_tokens() {
    let src = "pub fn add(_x) {\r\n  Wibble\r\n}\r\n";
    assert_eq!(
        make_tokenizer(src).collect_vec(),
        [
            Ok((0, Token::Pub, 3)),
            Ok((4, Token::Fn, 6)),
            Ok((7, Token::Name { name: "add".into() }, 10)),
            Ok((10, Token::LeftParen, 11)),
            Ok((11, Token::DiscardName { name: "_x".into() }, 13)),
            Ok((13, Token::RightParen, 14)),
            Ok((15, Token::LeftBrace, 16)),
            Ok((16, Token::NewLine, 18)),
            Ok((
                20,
                Token::UpName {
                    name: "Wibble".into()
                },
                26
            )),
            Ok((26, Token::NewLine, 28)),
            Ok((28, Token::RightBrace, 29)),
            Ok((29, Token::NewLine, 31)),
        ]
    );
}

#[test]
fn lone_carriage_return_exact_tokens() {
    assert_eq!(
        make_tokenizer("a\rb").collect_vec(),
        [
            Ok((0, Token::Name { name: "a".into() }, 1)),
            Ok((1, Token::NewLine, 2)),
            Ok((2, Token::Name { name: "b".into() }, 3)),
        ]
    );
    assert_eq!(
        make_tokenizer("a\r").collect_vec(),
        [
            Ok((0, Token::Name { name: "a".into() }, 1)),
            Ok((1, Token::NewLine, 2)),
        ]
    );
}

#[test]
fn unrecognized_non_ascii_char_error() {
    let src = "let é = 1";
    assert_eq!(
        make_tokenizer(src).take(2).collect_vec(),
        [
            Ok((0, Token::Let, 3)),
            Err(LexicalError {
                error: LexicalErrorType::UnrecognizedToken { token: 'é' },
                location: SrcSpan { start: 4, end: 4 },
            }),
        ]
    );
}

#[test]
fn doc_comment_with_multibyte_char_at_eof() {
    let src = "/// café";
    assert_eq!(
        make_tokenizer(src).collect_vec(),
        [Ok((
            3,
            Token::CommentDoc {
                content: " café".into()
            },
            9
        ))]
    );
}

#[test]
fn string_containing_crlf_collapses_to_newline() {
    let src = "\"a\r\nb\"";
    assert_eq!(
        make_tokenizer(src).collect_vec(),
        [Ok((
            0,
            Token::String {
                value: "a\nb".into()
            },
            6
        ))]
    );
}

#[test]
fn string_containing_lone_carriage_return_collapses_to_newline() {
    let src = "\"a\rb\"";
    assert_eq!(
        make_tokenizer(src).collect_vec(),
        [Ok((
            0,
            Token::String {
                value: "a\nb".into()
            },
            5
        ))]
    );
}

#[test]
fn string_starting_with_crlf_collapses_to_newline() {
    let src = "\"\r\nfoo\"";
    assert_eq!(
        make_tokenizer(src).collect_vec(),
        [Ok((
            0,
            Token::String {
                value: "\nfoo".into()
            },
            7
        ))]
    );
}

#[test]
fn non_ascii_source_exact_tokens() {
    let src = "let x = \"héllo\"";
    assert_eq!(
        make_tokenizer(src).collect_vec(),
        [
            Ok((0, Token::Let, 3)),
            Ok((4, Token::Name { name: "x".into() }, 5)),
            Ok((6, Token::Equal, 7)),
            Ok((
                8,
                Token::String {
                    value: "héllo".into()
                },
                16
            )),
        ]
    );
}

// https://github.com/gleam-lang/gleam/issues/1756
#[test]
fn arithmetic_in_guards() {
    assert_parse!(
        "
case 2, 3 {
    x, y if x + y == 1 -> True
}"
    );
}

#[test]
fn const_string_concat() {
    assert_parse_module!(
        "
const cute = \"cute\"
const cute_bee = cute <> \"bee\"
"
    );
}

#[test]
fn const_string_concat_naked_right() {
    assert_module_error!(
        "
const no_cute_bee = \"cute\" <>
"
    );
}

#[test]
fn function_call_in_case_clause_guard() {
    assert_error!(
        r#"
let my_string = "hello"
case my_string {
    _ if length(my_string) > 2 -> io.debug("doesn't work')
}"#
    );
}

#[test]
fn dot_access_function_call_in_case_clause_guard() {
    assert_error!(
        r#"
let my_string = "hello"
case my_string {
    _ if string.length(my_string) > 2 -> io.debug("doesn't work')
}"#
    );
}

#[test]
fn invalid_left_paren_in_case_clause_guard() {
    assert_error!(
        r#"
let my_string = "hello"
case my_string {
    _ if string.length( > 2 -> io.debug("doesn't work')
}"#
    );
}

#[test]
fn string_concatenation_in_case_clause_guard() {
    assert_parse!(
        r#"
let my_string = "hello "
case my_string {
    _ if my_string <> "world" == "hello world" -> io.debug("ok")
}"#
    );
}

#[test]
fn constant_record_with_empty_arguments_is_record() {
    assert_parse_module!("pub const wibble = Wibble()");
}

#[test]
fn calling_module_constant_as_constructor() {
    assert_module_error!(
        "
pub type Wibble { Wibble(Int) }
pub const wibble = Wibble
pub const a = wibble(1)
"
    );
}

#[test]
fn invalid_label_shorthand() {
    assert_module_error!(
        "
pub fn main() {
  wibble(:)
}
"
    );
}

#[test]
fn invalid_label_shorthand_2() {
    assert_module_error!(
        "
pub fn main() {
  wibble(:,)
}
"
    );
}

#[test]
fn invalid_label_shorthand_3() {
    assert_module_error!(
        "
pub fn main() {
  wibble(:arg)
}
"
    );
}

#[test]
fn invalid_label_shorthand_4() {
    assert_module_error!(
        "
pub fn main() {
  wibble(arg::)
}
"
    );
}

#[test]
fn invalid_label_shorthand_5() {
    assert_module_error!(
        "
pub fn main() {
  wibble(arg::arg)
}
"
    );
}

#[test]
fn invalid_pattern_label_shorthand() {
    assert_module_error!(
        "
pub fn main() {
  let Wibble(:) = todo
}
"
    );
}

#[test]
fn invalid_pattern_label_shorthand_2() {
    assert_module_error!(
        "
pub fn main() {
  let Wibble(:arg) = todo
}
"
    );
}

#[test]
fn invalid_pattern_label_shorthand_3() {
    assert_module_error!(
        "
pub fn main() {
  let Wibble(arg::) = todo
}
"
    );
}

#[test]
fn invalid_pattern_label_shorthand_4() {
    assert_module_error!(
        "
pub fn main() {
  let Wibble(arg: arg:) = todo
}
"
    );
}

#[test]
fn invalid_pattern_label_shorthand_5() {
    assert_module_error!(
        "
pub fn main() {
  let Wibble(arg1: arg2:) = todo
}
"
    );
}

fn first_parsed_docstring(src: &str) -> EcoString {
    let parsed =
        crate::parse::parse_module(Utf8PathBuf::from("test/path"), src, &WarningEmitter::null())
            .expect("should parse");

    parsed
        .module
        .definitions
        .first()
        .expect("parsed a definition")
        .definition
        .get_doc()
        .expect("definition without doc")
}

#[test]
fn doc_comment_before_comment_is_not_attached_to_following_function() {
    assert_eq!(
        first_parsed_docstring(
            r#"
    /// Not included!
    // pub fn call()

    /// Doc!
    pub fn wibble() {}
"#
        ),
        " Doc!\n"
    )
}

#[test]
fn doc_comment_before_comment_is_not_attached_to_following_type() {
    assert_eq!(
        first_parsed_docstring(
            r#"
    /// Not included!
    // pub fn call()

    /// Doc!
    pub type Wibble
"#
        ),
        " Doc!\n"
    )
}

#[test]
fn doc_comment_before_comment_is_not_attached_to_following_type_alias() {
    assert_eq!(
        first_parsed_docstring(
            r#"
    /// Not included!
    // pub fn call()

    /// Doc!
    pub type Wibble = Int
"#
        ),
        " Doc!\n"
    )
}

#[test]
fn doc_comment_before_comment_is_not_attached_to_following_constant() {
    assert_eq!(
        first_parsed_docstring(
            r#"
    /// Not included!
    // pub fn call()

    /// Doc!
    pub const wibble = 1
"#
        ),
        " Doc!\n"
    );
}

#[test]
fn non_module_level_function_with_a_name() {
    assert_module_error!(
        r#"
pub fn main() {
  fn my() { 1 }
}
"#
    );
}

#[test]
fn error_message_on_variable_starting_with_underscore() {
    // https://github.com/gleam-lang/gleam/issues/3504
    assert_module_error!(
        "
  pub fn main() {
    let val = _func_starting_with_underscore(1)
  }"
    );
}

#[test]
fn non_module_level_function_with_not_a_name() {
    assert_module_error!(
        r#"
pub fn main() {
  fn @() { 1 }  // wrong token and not a name
}
"#
    );
}

#[test]
fn error_message_on_variable_starting_with_underscore2() {
    // https://github.com/gleam-lang/gleam/issues/3504
    assert_module_error!(
        "
  pub fn main() {
    case 1 {
      1 -> _with_underscore(1)
    }
  }"
    );
}

#[test]
fn function_inside_a_type() {
    assert_module_error!(
        r#"
type Wibble {
  fn wobble() {}
}
"#
    );
}

#[test]
fn pub_function_inside_a_type() {
    assert_module_error!(
        r#"
type Wibble {
  pub fn wobble() {}
}
"#
    );
}

#[test]
fn if_like_expression() {
    assert_module_error!(
        r#"
pub fn main() {
  let a = if wibble {
    wobble
  }
}
"#
    );
}

// https://github.com/gleam-lang/gleam/issues/3796
#[test]
fn missing_type_constructor_arguments_in_type_definition() {
    assert_module_error!(
        "
pub type A() {
  A(Int)
}
"
    );
}

#[test]
fn tuple_without_hash() {
    assert_module_error!(
        r#"
pub fn main() {
    let triple = (1, 2.2, "three")
    io.debug(triple)
    let (a, *, *) = triple
    io.debug(a)
    io.debug(triple.1)
}
"#
    );
}

#[test]
fn deprecation_attribute_on_type_variant() {
    assert_parse_module!(
        r#"
type Wibble {
    @deprecated("1")
    Wibble1
    Wibble2
}
"#
    );
}

#[test]

fn float_empty_exponent() {
    assert_error!("1.32e");
}

#[test]
fn multiple_deprecation_attribute_on_type_variant() {
    assert_module_error!(
        r#"
type Wibble {
    @deprecated("1")
    @deprecated("2")
    Wibble1
    Wibble2
}
"#
    );
}

#[test]
fn deprecation_attribute_on_import() {
    assert_module_error!(
        r#"
@deprecated("reason")
import gleam/io
"#
    );
}

#[test]
fn internal_attribute_on_import() {
    assert_module_error!(
        r#"
@internal
import gleam/io
"#
    );
}

#[test]
fn external_attribute_on_import() {
    assert_module_error!(
        r#"
@external(erlang, "one", "two")
import gleam/io
"#
    );
}

#[test]
fn target_and_deprecation_attributes_on_import() {
    assert_module_error!(
        r#"
@target(erlang)
@deprecated("reason")
import gleam/io
"#
    );
}

#[test]
fn target_attribute_on_type_variant() {
    assert_module_error!(
        r#"
type Wibble {
    @target(erlang)
    Wibble2
}
"#
    );
}

#[test]
fn internal_attribute_on_type_variant() {
    assert_module_error!(
        r#"
type Wibble {
    @internal
    Wibble1
}
"#
    );
}

#[test]
fn external_attribute_on_type_variant() {
    assert_module_error!(
        r#"
type Wibble {
    @external(erlang, "one", "two")
    Wibble1
}
"#
    );
}

#[test]
fn multiple_unsupported_attributes_on_type_variant() {
    assert_module_error!(
        r#"
type Wibble {
    @external(erlang, "one", "two")
    @target(erlang)
    @internal
    Wibble1
}
"#
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/3870
fn nested_tuple_access_after_function() {
    assert_parse!("tuple().0.1");
}

#[test]
fn case_expression_without_body() {
    assert_parse!("case a");
}

#[test]
fn assert_statement() {
    assert_parse!("assert 10 != 11");
}

#[test]
fn assert_statement_with_message() {
    assert_parse!(r#"assert False as "Uh oh""#);
}

#[test]
fn assert_statement_without_expression() {
    assert_error!("assert");
}

#[test]
fn assert_statement_followed_by_statement() {
    assert_error!("assert let a = 10");
}

#[test]
fn special_error_for_pythonic_import() {
    assert_module_error!("import gleam.io");
}

#[test]
fn special_error_for_pythonic_neste_import() {
    assert_module_error!("import one.two.three");
}

#[test]
fn doesnt_issue_special_error_for_pythonic_import_if_slash() {
    assert_module_error!("import one/two.three");
}

#[test]
fn operator_in_pattern_size() {
    assert_parse!("let assert <<size, payload:size(size - 1)>> = <<>>");
}

#[test]
fn correct_precedence_in_pattern_size() {
    assert_parse!("let assert <<size, payload:size(size + 2 * 8)>> = <<>>");
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn field_access_in_pattern_size() {
    assert_parse!("let assert <<payload:size(wibble.wobble)>> = <<>>");
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn field_access_with_operator_in_pattern_size() {
    assert_parse!("let assert <<size, payload:size(wibble.wobble * size)>> = <<>>");
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn field_access_in_pattern_size_without_label() {
    assert_error!("let assert <<payload:size(wibble.)>> = <<>>");
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn nested_field_access_in_pattern_size() {
    assert_parse!("let assert <<payload:size(wibble.wobble.wubble)>> = <<>>");
}

#[test]
fn private_opaque_type_is_parsed() {
    assert_parse_module!("opaque type Wibble { Wobble }");
}

#[test]
fn case_guard_with_nested_blocks() {
    assert_parse!(
        "case 1 {
  _ if { 1 || { 1 || 1 } } || 1  -> 1
}"
    );
}

#[test]
fn case_guard_with_empty_block() {
    assert_error!(
        "case 1 {
  _ if a || {}  -> 1
}"
    );
}

#[test]
fn constant_inside_function() {
    assert_module_error!(
        "
pub fn main() {
  const x = 10
  x
}
"
    );
}

#[test]
fn function_definition_angle_generics_error() {
    assert_module_error!("fn id<T>(x: T) { x }");
}

#[test]
fn type_angle_generics_usage_without_module_error() {
    assert_error!("let list: List<Int, String> = []");
}

#[test]
fn type_angle_generics_usage_with_module_error() {
    assert_error!("let set: set.Set<Int> = set.new()");
}

#[test]
fn type_angle_generics_definition_error() {
    assert_module_error!(
        r#"
type Either<a, b> {
    This(a)
    That(b)
}
"#
    );
}

#[test]
fn type_angle_generics_definition_with_upname_error() {
    assert_module_error!(
        r#"
type Either<A, B> {
    This(A)
    That(B)
}
"#
    );
}

#[test]
fn type_angle_generics_definition_error_fallback() {
    // Example of a more incorrect syntax, where Gleam doesn't make a suggestion.
    // In this case, an example type argument is used instead.
    assert_module_error!(
        r#"
type Either<type A, type B> {
    This(A)
    That(B)
}
"#
    );
}

#[test]
fn wrong_type_of_comments_with_hash() {
    assert_module_error!(
        r#"
pub fn main() {
  # a python-style comment
}
"#
    );
}

#[test]
fn wrong_function_return_type_declaration_using_colon_instead_of_right_arrow() {
    assert_module_error!(
        r#"
pub fn main(): Nil {}
        "#
    );
}

#[test]
fn const_record_update_basic() {
    assert_parse_module!(
        r#"
type Person {
  Person(name: String, age: Int)
}

const alice = Person("Alice", 30)
const bob = Person(..alice, name: "Bob")
"#
    );
}

#[test]
fn const_record_update_all_fields() {
    assert_parse_module!(
        r#"
type Person {
  Person(name: String, age: Int, city: String)
}

const base = Person("Alice", 30, "London")
const updated = Person(..base, name: "Bob", age: 25, city: "Paris")
"#
    );
}

#[test]
fn const_record_update_only() {
    assert_parse_module!(
        r#"
type Person {
  Person(name: String, age: Int)
}

const alice = Person("Alice", 30)
const bob = Person(..alice)
"#
    );
}

#[test]
fn const_record_update_with_module() {
    assert_parse_module!(
        r#"
const local_const = other.Record(..other.base, field: value)
"#
    );
}

// https://github.com/gleam-lang/gleam/issues/5391
#[test]
fn byte_order_mark() {
    assert_parse!("\u{feff}todo");
}

// https://github.com/gleam-lang/gleam/issues/5391
#[test]
fn byte_order_mark_module() {
    assert_parse_module!(
        "\u{feff}
const local_const = other.Record(..other.base, field: value)
"
    );
}

#[test]
fn prepend_to_const_list_without_comma() {
    // While this is valid (but deprecated) syntax for expressions, prepending to
    // constant lists wasn't added until after the deprecation, so it was never
    // valid in the first place.
    assert_module_error!(
        "
const wibble = [2, 3]
const wobble = [1 ..wibble]
"
    );
}

#[test]
fn prepend_to_const_list_with_multiple_spreads() {
    assert_module_error!(
        "
const wibble = [2, 3]
const wobble = [0, 1]
const wubble = [..wobble, ..wibble]
"
    );
}

#[test]
fn prepend_to_const_list_with_no_tail() {
    assert_module_error!(
        "
const wibble = [1, 2, ..]
"
    );
}

#[test]
fn parse_negative_binary_number() {
    assert_parse_module!("pub fn main() { -0b101 }");
}

#[test]
fn parse_negative_octal_number() {
    assert_parse_module!("pub fn main() { -0o157 }");
}

#[test]
fn parse_negative_hexadecimal_number() {
    assert_parse_module!("pub fn main() { -0x6f }");
}

#[test]
fn append_to_const_list() {
    assert_module_error!(
        "
const wibble = [2, 3]
const wobble = [..wibble, 4, 5]
"
    );
}

#[test]
fn parse_error_for_greater_sign_after_invalid_qualified_type() {
    assert_module_error!("pub fn main() -> wibble.<a> { todo }");
}

#[test]
fn parse_error_for_type_list_after_invalid_qualified_type_1() {
    assert_module_error!("pub fn main() -> wibble.() { todo }");
}

#[test]
fn parse_error_for_type_list_after_invalid_qualified_type_2() {
    assert_module_error!("pub fn main() -> wibble.(a, b) { todo }");
}

#[test]
fn unicode_left_double_quotation_mark() {
    assert_module_error!("pub fn main() { \u{201C}hello\u{201D} }");
}

#[test]
fn unicode_right_double_quotation_mark() {
    assert_module_error!("pub fn main() { \u{201D}hello }");
}

#[test]
fn unicode_left_single_quotation_mark() {
    assert_module_error!("pub fn main() { \u{2018}hello\u{2019} }");
}

#[test]
fn unicode_right_single_quotation_mark() {
    assert_module_error!("pub fn main() { \u{2019}hello }");
}

#[test]
fn unicode_en_dash() {
    assert_module_error!("pub fn main() { 1\u{2013}2 }");
}

#[test]
fn unicode_em_dash() {
    assert_module_error!("pub fn main() { 1\u{2014}2 }");
}

#[test]
fn unicode_asterisk_operator() {
    assert_module_error!("pub fn main() { 1\u{2217}2 }");
}

#[test]
fn unicode_division_slash() {
    assert_module_error!("pub fn main() { 1\u{2215}2 }");
}

#[test]
fn unicode_non_breaking_space() {
    assert_module_error!("pub fn main() { let\u{00A0}x = 1\n  x }");
}

#[test]
fn unicode_zero_width_space() {
    assert_module_error!("pub fn main() { let\u{200B}x = 1\n  x }");
}

#[test]
fn unicode_cyrillic_a() {
    assert_module_error!("pub fn main() { \u{0430} }");
}

#[test]
fn unicode_cyrillic_e() {
    assert_module_error!("pub fn main() { \u{0435} }");
}

#[test]
fn unicode_cyrillic_o() {
    assert_module_error!("pub fn main() { \u{043E} }");
}

#[test]
fn unicode_cyrillic_p() {
    assert_module_error!("pub fn main() { \u{0440} }");
}

#[test]
fn unicode_modifier_letter_capital_i() {
    assert_module_error!("pub fn main() { \u{1D35} }");
}

#[test]
fn unicode_low_single_comma_quotation_mark() {
    assert_module_error!("pub fn main() { #(1\u{201A} 2) }");
}

#[test]
fn unicode_fullwidth_comma() {
    assert_module_error!("pub fn main() { #(1\u{FF0C} 2) }");
}

#[test]
fn unicode_ideographic_comma() {
    assert_module_error!("pub fn main() { #(1\u{3001} 2) }");
}

#[test]
fn unicode_fullwidth_exclamation_mark() {
    assert_module_error!("pub fn main() { \u{FF01}= True }");
}

#[test]
fn unicode_fullwidth_left_square_bracket() {
    assert_module_error!("pub fn main() { \u{FF3B}1, 2] }");
}

#[test]
fn unicode_fullwidth_right_square_bracket() {
    assert_module_error!("pub fn main() { [1, 2\u{FF3D} }");
}

#[test]
fn unicode_fullwidth_left_parenthesis() {
    assert_module_error!("pub fn main\u{FF08}) { Nil }");
}

#[test]
fn unicode_fullwidth_right_parenthesis() {
    assert_module_error!("pub fn main(\u{FF09} { Nil }");
}

#[test]
fn unicode_fullwidth_full_stop() {
    assert_module_error!("pub fn main() { io\u{FF0E}println(\"hi\") }");
}

#[test]
fn unicode_ideographic_full_stop() {
    assert_module_error!("pub fn main() { io\u{3002}println(\"hi\") }");
}

#[test]
fn unicode_fullwidth_less_than_sign() {
    assert_module_error!("pub fn main() { 1 \u{FF1C} 2 }");
}

#[test]
fn unicode_fullwidth_greater_than_sign() {
    assert_module_error!("pub fn main() { 1 \u{FF1E} 2 }");
}

#[test]
fn unicode_fullwidth_vertical_line() {
    assert_module_error!("pub fn main() { True \u{FF5C}\u{FF5C} False }");
}

#[test]
fn unicode_fullwidth_at_sign() {
    assert_module_error!("\u{FF20}deprecated(\"old\")\npub fn main() { Nil }");
}

#[test]
fn unicode_fullwidth_caret() {
    assert_module_error!("pub fn main() { 0b1 \u{FF3E} 0b1 }");
}

#[test]
fn unicode_fullwidth_colon() {
    assert_module_error!("pub fn wibble(x\u{FF1A} Int) { x }");
}

#[test]
fn missing_todo_constant_message() {
    assert_module_error!("pub const wibble = todo as");
}

#[test]
fn missing_todo_constant_message_2() {
    assert_module_error!(
        "pub const wibble = todo as
pub fn wibble() {}"
    );
}

// https://github.com/gleam-lang/gleam/issues/5711
#[test]
fn parsing_bit_array_constant_with_non_integer_size() {
    assert_module_error!("pub const wibble = <<1:size(something)>>");
}

#[test]
fn parsing_bit_array_constant_with_non_integer_unit() {
    assert_module_error!("pub const wibble = <<1:unit(something)>>");
}

#[test]
fn parsing_bit_array_expression_with_invalid_size() {
    assert_module_error!(
        "pub fn wibble() {
  let assert <<1:size(Upname)>> = todo
}"
    );
}

#[test]
fn parsing_bit_array_expression_with_invalid_unit() {
    assert_module_error!(
        "pub fn wibble() {
  <<1:unit(Upname)>>
}"
    );
}

#[test]
fn parsing_bit_array_pattern_with_invalid_unit() {
    assert_module_error!(
        "pub fn wibble() {
  let assert <<1:unit(Upname)>> = todo
}"
    );
}

#[test]
fn parsing_bit_array_constant_with_invalid_segment_type() {
    assert_module_error!("pub const wibble = <<1:Upname>>");
}

#[test]
fn parsing_invalid_external_module_name() {
    assert_module_error!(
        "
@external(erlang, Upname, [])
fn wibble() -> Nil
"
    );
}

#[test]
fn parsing_invalid_external_function_name() {
    assert_module_error!(
        r#"
@external(erlang, "module", Upname)
fn wibble() -> Nil
"#
    );
}

#[test]
fn parsing_invalid_deprecation_message() {
    assert_module_error!(
        r#"
@deprecated(Upname)
fn wibble() -> Nil
"#
    );
}

#[test]
fn error_message_when_using_discard_pattern_for_function_name() {
    assert_module_error!("fn _wibble() -> Nil");
}

#[test]
fn error_message_when_using_discard_pattern_for_constant_name() {
    assert_module_error!("const _wibble = 1");
}

#[test]
fn error_message_when_using_discard_pattern_for_module_name() {
    assert_module_error!("import _wibble");
}

#[test]
fn error_message_when_using_discard_pattern_for_as_pattern() {
    assert_module_error!(
        "pub fn main() {
  case todo {
    wibble as _wobble -> todo
  }
}"
    );
}

#[test]
fn missing_constructor_name_with_multiple_fields() {
    assert_module_error!(
        r#"
pub type Wibble(a) {
  field: Int,
  other: a
}
"#
    );
}

#[test]
fn lowercase_constructor_name_in_custom_type() {
    assert_module_error!(
        r#"
pub type Wibble {
  wibble(Int, String)
}
"#
    );
}

#[test]
fn record_trailing_update_const() {
    assert_module_error!(
        "
pub type Wibble {
    Wibble(field1: Int, field2: Int)
}

const wibble = Wibble(1, 2)
const wobble = Wibble(field1: 0, ..wibble)
        "
    );
}

#[test]
fn record_trailing_update_no_close_paran_const() {
    assert_module_error!(
        "
pub type Wibble {
    Wibble(field1: Int, field2: Int)
}

const wibble = Wibble(1, 2)
const wobble = Wibble(field1: 0, ..wibble

pub fn main() {
  todo
}
        "
    );
}

#[test]
fn record_trailing_dot_dot_const() {
    assert_module_error!(
        "
pub type Wibble {
    Wibble(field1: Int, field2: Int)
}

const wibble = Wibble(1, 2)
const wobble = Wibble(field1: 0, ..)
        "
    );
}

#[test]
fn record_trailing_update_variable() {
    assert_module_error!(
        "
pub type Wibble {
    Wibble(field1: Int, field2: Int)
}

pub fn main() {
  let wibble = Wibble(1, 2)
  let wobble = Wibble(field1: 0, ..wibble)
}
        "
    );
}

#[test]
fn record_trailing_dot_dot_variable() {
    assert_module_error!(
        "
pub type Wibble {
    Wibble(field1: Int, field2: Int)
}

pub fn main() {
  let wibble = Wibble(1, 2)
  let wobble = Wibble(field1: 0, ..)
}
        "
    );
}

#[test]
fn record_trailing_update_no_close_paran_variable() {
    assert_module_error!(
        "
pub type Wibble {
    Wibble(field1: Int, field2: Int)
}

pub fn main() {
  let wibble = Wibble(1, 2)
  let wobble = Wibble(field1: 0, ..wibble
}
        "
    );
}

// https://github.com/gleam-lang/gleam/issues/6192
#[test]
fn pipeline_in_constant_does_not_panic() {
    assert_module_error!("pub const wibble = 1 |> wobble");
}

#[test]
fn module_constant_called_as_record_constructor() {
    assert_module_error!(
        "
pub type Wibble {
  Wibble(Int)
}

pub const wibble = Wibble
pub const invalid = wibble(1)
"
    );
}

#[test]
fn error_message_for_missing_comma_after_record_field() {
    assert_module_error!(
        "
pub type Wibble {
  Wibble(Int String)
}
"
    );
}

#[test]
fn error_message_for_missing_comma_after_record_field_on_multiple_lines() {
    assert_module_error!(
        "
pub type Wibble {
  Wibble(
    wibble: Int
    wobble: String
  )
}
"
    );
}

#[test]
fn do_not_suggest_comma_for_totally_invalid_record_definition() {
    assert_module_error!(
        "
pub type Wibble {
  Wibble(
    wibble: Int
  }
}
"
    );
}

#[test]
fn suggest_missing_comma_for_invalid_tuple_element() {
    assert_error!("#(1, 2 3)");
}

#[test]
fn do_not_suggest_missing_comma_for_totally_invalid_tuple_element() {
    assert_error!("#(1, 2 pub");
}

#[test]
fn suggest_missing_comma_for_invalid_tuple_pattern_element() {
    assert_module_error!(
        "pub fn go(x) {
  case x {
    #(1, wibble wobble) -> wibble + wobble
    _ -> 11
  }
}"
    );
}

#[test]
fn suggest_missing_comma_for_invalid_function_param() {
    assert_module_error!("pub fn go(wibble: Int wobble: String) {}");
}

#[test]
fn suggest_missing_comma_for_invalid_generic_in_type_definition() {
    assert_module_error!("type Wibble(first second)");
}

#[test]
fn suggest_missing_comma_for_invalid_function_type() {
    assert_module_error!("fn wibble() -> fn(a b) -> Int {}");
}

#[test]
fn suggest_missing_comma_for_invalid_tuple_type() {
    assert_module_error!("fn wibble() -> #(Int second)");
}

#[test]
fn suggest_missing_comma_for_custom_type() {
    assert_module_error!("fn wibble() -> Wibble(Int second)");
}

#[test]
fn suggest_missing_comma_for_bit_array_expression() {
    assert_error!("<<1:32 11:32>>");
}

#[test]
fn suggest_missing_comma_for_bit_array_constant() {
    assert_module_error!("const wibble = <<1:32 11:32>>");
}

#[test]
fn suggest_missing_comma_for_bit_array_pattern() {
    assert_module_error!(
        "pub fn go(x) {
  case x {
    <<1:32 11:32>> -> todo
    _ -> todo
  }
}"
    );
}

#[test]
fn suggest_missing_comma_for_invalid_use_assignment() {
    assert_module_error!(
        "pub fn go(x) {
  use first second <- wibble
  todo
}"
    );
}
