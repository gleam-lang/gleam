// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

use crate::assert_erl;

#[test]
fn bit_array() {
    assert_erl!(
        r#"pub fn main() {
  let a = 1
  let simple = <<1, a>>
  let complex = <<4:int-big, 5.0:little-float, 6:native-int>>
  let assert <<7:2, 8:size(3), b:bytes-size(4)>> = <<1>>
  let assert <<c:8-unit(1), d:bytes-size(2)-unit(2)>> = <<1>>

  simple
}
"#
    );
}

#[test]
fn bit_array_float() {
    assert_erl!(
        r#"pub fn main() {
  let b = 16
  let floats = <<1.0:16-float, 5.0:float-32, 6.0:float-64-little, 1.0:float-size(b)>>
  let assert <<1.0:16-float, 5.0:float-32, 6.0:float-64-little, 1.0:float-size(b)>> = floats
}"#
    );
}

#[test]
fn bit_array1() {
    assert_erl!(
        r#"pub fn x() { 2 }
pub fn main() {
  let a = -1
  let b = <<a:unit(2)-size(a * 2), a:size(3 + x())-unit(1)>>

  b
}
"#
    );
}

#[test]
fn bit_array2() {
    assert_erl!(
        r#"pub fn main() {
  let a = 1
  let assert <<b, 1>> = <<1, a>>
  b
}
"#
    );
}

#[test]
fn bit_array3() {
    assert_erl!(
        r#"pub fn main() {
  let a = <<"test":utf8>>
  let assert <<b:utf8_codepoint, "st":utf8>> = a
  b
}
"#
    );
}

#[test]
fn bit_array4() {
    assert_erl!(
        r#"fn x() { 1 }
pub fn main() {
  let a = <<x():int>>
  a
}
"#
    );
}

#[test]
fn bit_array5() {
    assert_erl!(
        r#"const bit_size = 8
pub fn main() {
  let a = <<10:size(bit_size)>>
  a
}
"#
    );
}

#[test]
fn bit_array_discard() {
    // https://github.com/gleam-lang/gleam/issues/704

    assert_erl!(
        r#"
pub fn bit_array_discard(x) -> Bool {
 case x {
  <<_:utf8, rest:bytes>> -> True
   _ -> False
 }
}
                    "#
    );
}

#[test]
fn bit_array_discard1() {
    assert_erl!(
        r#"
pub fn bit_array_discard(x) -> Bool {
 case x {
  <<_discardme:utf8, rest:bytes>> -> True
   _ -> False
 }
}
"#
    );
}

#[test]
fn bit_array_declare_and_use_var() {
    assert_erl!(
        r#"pub fn go(x) {
  let assert <<name_size:8, name:bytes-size(name_size)>> = x
  name
}"#
    );
}

// https://github.com/gleam-lang/gleam/issues/3050
#[test]
fn unicode_bit_array_1() {
    assert_erl!(
        r#"
    pub fn main() {
        let emoji = "\u{1F600}"
        let arr = <<emoji:utf8>>
}"#
    );
}

#[test]
fn unicode_bit_array_2() {
    assert_erl!(
        r#"
    pub fn main() {
        let arr = <<"\u{1F600}":utf8>>
}"#
    );
}

#[test]
fn bit_array_literal_string_constant_is_treated_as_utf8() {
    assert_erl!(
        r#"
const a = <<"hello", " ", "world">>
pub fn main() { a }
"#
    );
}

#[test]
fn bit_array_literal_string_is_treated_as_utf8() {
    assert_erl!(
        r#"
pub fn main() {
  <<"hello", " ", "world">>
}"#
    );
}

#[test]
fn bit_array_literal_string_pattern_is_treated_as_utf8() {
    assert_erl!(
        r#"
pub fn main() {
  case <<>> {
    <<"a", "b", _:bits>> -> 1
    _ -> 2
  }
}"#
    );
}

#[test]
fn discard_utf8_pattern() {
    assert_erl!(
        r#"
pub fn main() {
    let assert <<_:utf8, rest:bits>> = <<>>
}"#
    );
}

// https://github.com/gleam-lang/gleam/issues/3944
#[test]
fn pipe_size_segment() {
    assert_erl!(
        "
pub fn main() {
  <<0xAE:size(5 |> identity)>>
}

fn identity(x) {
  x
}
"
    );
}

#[test]
fn utf16_codepoint_little_endian() {
    assert_erl!(
        "
pub fn go(codepoint) {
  <<codepoint:utf16_codepoint-little>>
}
"
    );
}

#[test]
fn utf32_codepoint_little_endian() {
    assert_erl!(
        "
pub fn go(codepoint) {
  <<codepoint:utf32_codepoint-little>>
}
"
    );
}

#[test]
fn pattern_match_utf16_codepoint_little_endian() {
    assert_erl!(
        "
pub fn go(x) {
  let assert <<codepoint:utf16_codepoint-little>> = x
  codepoint
}
"
    );
}

#[test]
fn pattern_match_utf32_codepoint_little_endian() {
    assert_erl!(
        "
pub fn go(x) {
  let assert <<codepoint:utf32_codepoint-little>> = x
  codepoint
}
"
    );
}

#[test]
fn operator_in_pattern_size() {
    assert_erl!(
        "
pub fn main() {
  let assert <<len, payload:size(len * 8 - 8)>> = <<>>
}
"
    );
}

#[test]
fn operator_in_pattern_size2() {
    assert_erl!(
        "
pub fn main() {
  let assert <<len, payload:size(len / 8 - 1)>> = <<>>
}
"
    );
}

#[test]
fn operator_in_pattern_size3() {
    assert_erl!(
        "
pub fn main() {
  let additional = 10
  let assert <<len, payload:size(len + additional * 8)>> = <<>>
}
"
    );
}

#[test]
fn subtraction_in_pattern_size_is_left_associative() {
    assert_erl!(
        "
pub fn main() {
  let a = 10
  let b = 3
  let c = 2
  let assert <<_:bytes-size(a - b - c)>> = <<>>
}
"
    );
}

#[test]
fn multiplication_in_pattern_size_is_left_associative() {
    assert_erl!(
        "
pub fn main() {
  let a = 2
  let b = 3
  let c = 4
  let assert <<_:bytes-size(a * b * c)>> = <<>>
}
"
    );
}

#[test]
fn block_in_pattern_size() {
    assert_erl!(
        "
pub fn main() {
  let assert <<len, payload:size({ len - 1 } * 8)>> = <<>>
}
"
    );
}

#[test]
fn non_byte_aligned_size_calculation() {
    assert_erl!(
        "
pub fn main() {
  case <<>> {
    <<a:1, b:3, c:size(b - 2)>> -> c + b
    _ -> 1
  }
}
"
    );
}

#[test]
fn unicode_character_encoding_in_bit_array_pattern_segment() {
    assert_erl!(
        r#"
pub fn main() -> Nil {
  let wibble = <<"\u{00A9}wibble":utf8>>
  let _bits = case wibble {
    <<"\u{00A9}":utf8, rest: bits>> -> rest
    _ -> wibble
  }
  Nil
}
"#
    );
}

#[test]
fn size_8_literal_test() {
    assert_erl!(
        "pub fn size_8_literal_test() {
  <<257:size(8)>>
}"
    );
}

#[test]
fn size_8_variable_test() {
    assert_erl!(
        "pub fn size_8_variable_test() {
  let i = 257
  <<i:size(8)>>
}"
    );
}

#[test]
fn size_16_literal_test() {
    assert_erl!(
        "pub fn size_16_literal_test() {
  <<257:size(16)>>
}"
    );
}

#[test]
fn size_16_variable_test() {
    assert_erl!(
        "pub fn size_16_variable_test() {
  let i = 257
  <<i:size(16)>>
}"
    );
}

#[test]
fn size_unit_test() {
    assert_erl!(
        "pub fn size_16_variable_test() {
  let i = 257
  <<i:size(4)-unit(16)>>
}"
    );
}

#[test]
fn negative_size_test() {
    assert_erl!(
        "pub fn size_16_variable_test() {
  let i = 257
  <<i:size(-1)>>
}"
    );
}

#[test]
fn literal_utf8_string() {
    assert_erl!(
        r#"
pub fn go() {
  <<"wibble":utf8>>
}
"#
    )
}

#[test]
fn variable_utf8_string() {
    assert_erl!(
        r#"
pub fn go(wibble: String) {
  <<wibble:utf8>>
}
"#
    )
}

#[test]
fn literal_utf16_little_string() {
    assert_erl!(
        r#"
pub fn go() {
  <<"wibble":utf16-little>>
}
"#
    )
}

#[test]
fn variable_utf16_little_string() {
    assert_erl!(
        r#"
pub fn go(wibble: String) {
  <<wibble:utf16-little>>
}
"#
    )
}

#[test]
fn literal_utf16_big_string() {
    assert_erl!(
        r#"
pub fn go() {
  <<"wibble":utf16-big>>
}
"#
    )
}

#[test]
fn variable_utf16_big_string() {
    assert_erl!(
        r#"
pub fn go(wibble: String) {
  <<wibble:utf16-big>>
}
"#
    )
}

#[test]
fn literal_utf32_little_string() {
    assert_erl!(
        r#"
pub fn go() {
  <<"wibble":utf32-little>>
}
"#
    )
}

#[test]
fn variable_utf32_little_string() {
    assert_erl!(
        r#"
pub fn go(wibble: String) {
  <<wibble:utf32-little>>
}
"#
    )
}

#[test]
fn literal_utf32_big_string() {
    assert_erl!(
        r#"
pub fn go() {
  <<"wibble":utf32-big>>
}
"#
    )
}

#[test]
fn variable_utf32_big_string() {
    assert_erl!(
        r#"
pub fn go(wibble: String) {
  <<wibble:utf32-big>>
}
"#
    )
}

// https://github.com/gleam-lang/gleam/issues/5208
#[test]
fn unit_with_bits_option() {
    assert_erl!(
        "
pub fn go(x) {
  <<x:bits-size(8)-unit(8)>>
}
"
    );
}

// https://github.com/gleam-lang/gleam/issues/5984
#[test]
fn unit_with_bits_option_constant() {
    assert_erl!(
        "
pub const bits = <<1, 2, 3>>
pub const more_bits = <<bits:bits-size(3)-unit(8)>>

pub fn main() {
  more_bits
}
"
    );
}

// https://github.com/gleam-lang/gleam/issues/5984
#[test]
fn unit_with_bits_option_variable_size() {
    assert_erl!(
        "
pub fn main(x, size) {
  <<x:bits-size(size)-unit(8)>>
}
"
    );
}

// https://github.com/gleam-lang/gleam/issues/5984
#[test]
fn unit_with_bits_option_variable_size_pattern() {
    assert_erl!(
        "
pub fn main(x, size) {
  let assert <<a:size(size)-unit(8)-bits, _:bits>> = x
  a
}
"
    );
}

// https://github.com/gleam-lang/gleam/issues/5984
#[test]
fn unit_option_ignores_bytes() {
    assert_erl!(
        "
pub fn main() {
  let assert <<x:unit(2)-bytes-size(3)>> = <<1:6>>
  x
}
"
    );
}

#[test]
fn unit_option_ignores_bytes_regardless_of_order() {
    assert_erl!(
        "
pub fn main() {
  let assert <<x:bytes-unit(2)-size(3)>> = <<1:6>>
  x
}
"
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/6020
fn bit_array_segment_inside_block_with_size() {
    assert_erl!(
        "
pub fn main() {
  let a = 1
  let b = 2
  <<{ a + b }, { a + b }:size(16)>>
}
"
    )
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn bit_array_size_module_constant() {
    assert_erl!(
        ("thepackage", "wibble", "pub const size = 2"),
        "
import wibble

pub fn main(data) {
  let assert <<x:size(wibble.size * 8), rest:bits>> = data
  #(x, rest)
}
"
    );
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn bit_array_size_record_field() {
    assert_erl!(
        "
pub type Header {
  Header(kind: Int, length: Int)
}

pub fn main(header: Header, data) {
  let assert <<x:bytes-size(header.length), rest:bits>> = data
  #(x, rest)
}
"
    );
}

// https://github.com/gleam-lang/gleam/issues/5607
#[test]
fn bit_array_size_module_constant_record_field() {
    assert_erl!(
        (
            "thepackage",
            "wibble",
            "pub type Config { Config(size: Int) }
pub const config = Config(size: 2)"
        ),
        "
import wibble

pub fn main(data) {
  let assert <<x:size(wibble.config.size), rest:bits>> = data
  #(x, rest)
}
"
    );
}
