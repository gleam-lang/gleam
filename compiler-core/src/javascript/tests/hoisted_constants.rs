// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

use crate::assert_js;

#[test]
fn list_bound_to_variable() {
    assert_js!(
        r#"
pub fn main() {
    let x = [1, 2, 3]
    x
}
"#,
    );
}

#[test]
fn scalars_are_not_hoisted() {
    assert_js!(
        r#"
   pub fn main() {
     let x = 1
     let y = 2.0
     let z = "three"
     #(x, y, z)
   }
   "#,
    );
}

#[test]
fn empty_list_and_bool_are_not_hoisted() {
    assert_js!(
        r#"
   pub fn main() {
     let x = []
     let y = True
     #(x, y)
   }
   "#,
    );
}

#[test]
fn shadowed_names_get_unique_hoisted_names() {
    assert_js!(
        r#"
   pub fn main() {
     let x = [1]
     let x = [2]
     x
   }
   "#,
    );
}

#[test]
fn hoisted_names_do_not_collide_across_functions() {
    assert_js!(
        r#"
   pub fn one() {
     let x = [1]
     x
   }

   pub fn two() {
     let x = [2]
     x
   }
   "#,
    );
}

#[test]
fn tuple_and_record_are_hoisted() {
    assert_js!(
        r#"
   pub type Wibble {
     Wibble(Int, Int)
   }

   pub fn main() {
     let x = #(1, 2)
     let y = Wibble(3, 4)
     #(x, y)
   }
   "#,
    );
}

#[test]
fn literals_not_bound_by_let_are_not_hoisted() {
    assert_js!(
        r#"
   pub fn main() {
     [1, 2, 3]
   }
   "#,
    );
}

#[test]
fn same_name_in_two_anonymous_functions() {
    assert_js!(
        r#"
    pub fn main() {
      let a = fn() {
        let x = [1, 2]
        x
      }
      let b = fn() {
        let x = [3, 4]
        x
      }
      #(a,b)
    }
    "#,
    );
}

#[test]
fn same_name_in_two_case_branches() {
    assert_js!(
        r#"
pub fn go(x) {
    case x {
        1 -> {
            let y = #(1)
            y
        }
        _ -> {
            let y = #(2)
            y
        }
    }
}
"#,
    );
}

#[test]
fn list_with_variable_tail_is_not_hoisted() {
    assert_js!(
        r#"
pub fn go(rest) {
  let xs = [1, ..rest]
  xs
}
"#,
    );
}

#[test]
fn list_with_constant_tail_is_hoisted() {
    assert_js!(
        r#"
pub fn go() {
  let xs = [1, ..[2, 3]]
  xs
}
"#,
    );
}

#[test]
fn bit_array_with_variable_size_is_not_hoisted() {
    assert_js!(
        r#"
pub fn go(n) {
  let bits = <<1:size(n)>>
  bits
}
"#,
    );
}

#[test]
fn bit_array_with_constant_size_is_hoisted() {
    assert_js!(
        r#"
pub fn go() {
  let bits = <<1:size(16)>>
  bits
}
"#,
    );
}
