// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2023 The Gleam contributors

use itertools::Itertools;
use lsp_types::{
    CodeActionContext, CodeActionParams, DocumentChange, PartialResultParams, Position, Uri as Url,
    WorkDoneProgressParams,
};

use super::*;
use crate::path;

fn code_actions(
    tester: &TestProject<'_>,
    origin: Origin,
    module: &str,
    range_selector: RangeSelector,
) -> Vec<lsp_types::CodeAction> {
    let position = Position {
        line: 0,
        character: 0,
    };

    tester.in_module_at(origin, module, position, |engine, params, code| {
        let range = range_selector.find_range(&code);
        let params = CodeActionParams {
            text_document: params.text_document,
            range,
            context: CodeActionContext::default(),
            work_done_progress_params: WorkDoneProgressParams::default(),
            partial_result_params: PartialResultParams::default(),
        };
        engine
            .code_actions(params)
            .result
            .unwrap()
            .unwrap_or_default()
    })
}

fn actions_with_title(
    titles: Vec<&str>,
    tester: &TestProject<'_>,
    origin: Origin,
    module: &str,
    range_selector: RangeSelector,
) -> Vec<lsp_types::CodeAction> {
    code_actions(tester, origin, module, range_selector)
        .into_iter()
        .filter(|action| titles.contains(&action.title.as_str()))
        .collect_vec()
}

fn apply_code_action(
    title: &str,
    tester: &TestProject<'_>,
    origin: Origin,
    module: &str,
    range_selector: RangeSelector,
) -> (String, String) {
    let titles = vec![title];
    let actions = actions_with_title(titles, &tester, origin, module, range_selector);
    let changes = actions
        .last()
        .expect("No action with the given title")
        .edit
        .as_ref()
        .and_then(|edit| edit.changes.as_ref())
        .cloned()
        .unwrap_or_default();
    let code_change = apply_code_edit(tester, changes);
    let file_operations = format_code_action_file_operations(&actions);
    (code_change, file_operations)
}

fn apply_code_edit(
    tester: &TestProject<'_>,
    changes: HashMap<Url, Vec<lsp_types::TextEdit>>,
) -> String {
    let mut changed_files: HashMap<Url, String> = HashMap::new();
    for (uri, change) in changes {
        let code = match changed_files.get(&uri) {
            Some(code) => code,
            None => tester
                .src_from_module_url(&uri)
                .unwrap_or_else(|| panic!("no src for url {uri:?}")),
        };
        let code = super::apply_code_edit(code, change);
        let _ = changed_files.insert(uri, code);
    }

    show_code_edits(tester, changed_files)
}

fn show_code_edits(tester: &TestProject<'_>, changed_files: HashMap<Url, String>) -> String {
    let format_code = |url: &Url, code: &String| {
        format!(
            "// --- Edits applied to module '{}'\n{}",
            tester.module_name_from_url(url).expect("a module"),
            code
        )
    };

    // If the file that changed is the main one we just show its code.
    if changed_files.len() == 1 {
        let mut changed = changed_files.iter().peekable();
        let (url, code) = changed.peek().unwrap();
        if tester.module_name_from_url(url) == Some("app".into()) {
            code.to_string()
        } else {
            format_code(url, code)
        }
    } else {
        // If more than a single file changed we want to add the name of the
        // file before each!
        changed_files
            .iter()
            .sorted_by_key(|(url, _)| *url)
            .map(|(url, code)| format_code(url, code))
            .join("\n")
    }
}

fn format_code_action_file_operations(actions: &[lsp_types::CodeAction]) -> String {
    // Display path the same on linux or windows so tests don't fail between targets
    let normalized_path = |uri: &Url| {
        format!(
            "/{}",
            path(uri)
                .components()
                .filter(|component| match component {
                    camino::Utf8Component::Prefix(_) | camino::Utf8Component::RootDir => false,
                    camino::Utf8Component::CurDir
                    | camino::Utf8Component::ParentDir
                    | camino::Utf8Component::Normal(_) => true,
                })
                .join("/")
        )
    };

    actions
        .iter()
        .filter_map(|action| {
            action
                .edit
                .as_ref()
                .and_then(|edit| edit.document_changes.as_ref())
        })
        .flatten()
        .filter_map(|op| match op {
            DocumentChange::CreateFile(create) => {
                Some(format!("- Create {}", normalized_path(&create.uri)))
            }
            DocumentChange::RenameFile(rename) => Some(format!(
                "- Rename {} to {}",
                normalized_path(&rename.old_uri),
                normalized_path(&rename.new_uri)
            )),
            DocumentChange::DeleteFile(delete) => {
                Some(format!("- Delete {}", normalized_path(&delete.uri)))
            }
            DocumentChange::TextDocumentEdit(_) => None,
        })
        .join("\n")
}

const REMOVE_UNUSED_IMPORTS: &str = "Remove unused imports";
const REMOVE_REDUNDANT_TUPLES: &str = "Remove redundant tuples";
const CONVERT_TO_CASE: &str = "Convert to case";
const USE_LABEL_SHORTHAND_SYNTAX: &str = "Use label shorthand syntax";
const FILL_LABELS: &str = "Fill labels";
const ASSIGN_UNUSED_RESULT: &str = "Assign unused Result value to `_`";
const ADD_MISSING_PATTERNS: &str = "Add missing patterns";
const ADD_ANNOTATION: &str = "Add type annotation";
const ADD_ANNOTATIONS: &str = "Add type annotations";
const ANNOTATE_TOP_LEVEL_DEFINITIONS: &str = "Annotate all top level definitions";
const CONVERT_FROM_USE: &str = "Convert from `use`";
const CONVERT_TO_USE: &str = "Convert to `use`";
const EXTRACT_VARIABLE: &str = "Extract variable";
const EXTRACT_CONSTANT: &str = "Extract constant";
const EXPAND_FUNCTION_CAPTURE: &str = "Expand function capture";
const GENERATE_DYNAMIC_DECODER: &str = "Generate dynamic decoder";
const GENERATE_TO_JSON_FUNCTION: &str = "Generate to-JSON function";
const PATTERN_MATCH_ON_ARGUMENT: &str = "Pattern match on argument";
const PATTERN_MATCH_ON_VARIABLE: &str = "Pattern match on variable";
const PATTERN_MATCH_ON_VALUE: &str = "Pattern match on value";
const GENERATE_FUNCTION: &str = "Generate function";
const GENERATE_TYPE: &str = "Generate type";
const CONVERT_TO_FUNCTION_CALL: &str = "Convert to function call";
const INLINE_VARIABLE: &str = "Inline variable";
const CONVERT_TO_PIPE: &str = "Convert to pipe";
const INTERPOLATE_STRING: &str = "Interpolate string";
const FILL_UNUSED_FIELDS: &str = "Fill unused fields";
const REMOVE_ALL_ECHOS_FROM_THIS_MODULE: &str = "Remove all `echo`s from this module";
const WRAP_IN_BLOCK: &str = "Wrap in block";
const REMOVE_BLOCK: &str = "Remove block";
const REMOVE_OPAQUE_FROM_PRIVATE_TYPE: &str = "Remove opaque from private type";
const COLLAPSE_NESTED_CASE: &str = "Collapse nested case";
const REMOVE_UNREACHABLE_CLAUSES: &str = "Remove unreachable clauses";
const ADD_OMITTED_LABELS: &str = "Add omitted labels";
const EXTRACT_FUNCTION: &str = "Extract function";
const MERGE_CASE_BRANCHES: &str = "Merge case branches";
const ADD_MISSING_TYPE_PARAMETER: &str = "Add missing type parameter";
const REPLACE_UNDERSCORE_WITH_TYPE: &str = "Replace `_` with type";
const WRAP_IN_ANONYMOUS_FUNCTION: &str = "Wrap in anonymous function";
const UNWRAP_ANONYMOUS_FUNCTION: &str = "Remove anonymous function wrapper";
const REMOVE_REDUNDANT_RECORD_UPDATE: &str = "Remove redundant record update";
const DISCARD_UNUSED_VARIABLE: &str = "Discard unused variable";
const ADD_EXTRA_PARENTHESES: &str = "Add extra parentheses";
const CONVERT_TO_DOCUMENTATION_COMMENT: &str = "Convert to documentation comment";
const CONVERT_TO_REGULAR_COMMENT: &str = "Convert to regular comment";
const REMOVE_REDUNDANT_LIST_PREPEND: &str = "Remove redundant list prepend";

fn generate_variant_message(type_name: &str) -> String {
    format!("Generate `{type_name}` variant")
}
const EXTRACT_RECORD: &str = "Extract record";
const APPLY_TO_EACH_CLAUSE_INDIVIDUALLY: &str = "Apply to each clause individually";

macro_rules! assert_code_action {
    ($title:expr, $code:literal, $range_selector:expr $(,)?) => {
        let project = TestProject::for_source($code);
        assert_code_action!($title, project, $range_selector);
    };

    ($title:expr, $project:expr, $range_selector:expr $(,)?) => {
        assert_code_action!(
            $title,
            $project,
            Origin::Src,
            LSP_TEST_ROOT_PACKAGE_NAME,
            $range_selector
        );
    };

    ($title:expr, $code:literal, $origin:expr, $module:expr, $range_selector:expr $(,)?) => {
        let project = TestProject::for_source($code);
        assert_code_action!($title, project, $origin, $module, $range_selector);
    };

    ($title:expr, $project:expr, $origin:expr, $module:expr, $range_selector:expr $(,)?) => {
        let project = &$project;
        let src = project
            .src_from_origin_and_module_name($origin, $module)
            .unwrap();
        let range = $range_selector.find_range(src);
        let (updated_src, file_operations) =
            apply_code_action($title, project, $origin, $module, $range_selector);

        let mut output = format!(
            "----- BEFORE ACTION\n{}\n\n----- AFTER ACTION\n{}",
            hover::show_hover(src, range, range.end),
            updated_src
        );

        if !file_operations.is_empty() {
            output.push_str("\n----- FILE OPERATIONS -----\n");
            output.push_str(&file_operations);
        }

        insta::assert_snapshot!(insta::internals::AutoName, output, src);
    };
}

macro_rules! assert_no_code_actions {
    ($title:ident $(| $titles:ident)*, $code:literal, $range_selector:expr $(,)?) => {
        let project = TestProject::for_source($code);
        assert_no_code_actions!($title $(| $titles)*, project, $range_selector);
    };

    ($title:ident $(| $titles:ident)*, $project:expr, $range_selector:expr $(,)?) => {
        let all_titles = vec![$title $(, $titles)*];
        let expected: Vec<lsp_types::CodeAction> = vec![];
        let result = actions_with_title(
            all_titles,
            &$project,
            Origin::Src,
            LSP_TEST_ROOT_PACKAGE_NAME,
            $range_selector
        );
        assert_eq!(expected, result);
    };

    ($title:literal $(| $titles:literal)*, $code:literal, $range_selector:expr $(,)?) => {
        let project = TestProject::for_source($code);
        assert_no_code_actions!($title $(| $titles)*, project, $range_selector);
    };

    ($title:literal $(| $titles:literal)*, $project:expr, $range_selector:expr $(,)?) => {
        let all_titles = vec![$title $(, $titles)*];
        let expected: Vec<lsp_types::CodeAction> = vec![];
        let result = actions_with_title(
            all_titles,
            &$project,
            Origin::Src,
            LSP_TEST_ROOT_PACKAGE_NAME,
            $range_selector
        );
        assert_eq!(expected, result);
    };

    ($title:expr, $code:literal, $range_selector:expr $(,)?) => {
        let project = TestProject::for_source($code);
        assert_no_code_actions!($title, project, $range_selector);
    };

    ($title:expr, $project:expr, $range_selector:expr $(,)?) => {
        let expected: Vec<lsp_types::CodeAction> = vec![];
        let result = actions_with_title(
            vec![$title],
            &$project,
            Origin::Src,
            LSP_TEST_ROOT_PACKAGE_NAME,
            $range_selector
        );
        assert_eq!(expected, result);
    };
}

#[test]
fn fix_truncated_segment_1() {
    let name = "Replace with `1`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  <<1, 257, 259:size(1)>>
}"#,
        find_position_of("257").to_selection()
    );
}

#[test]
fn fix_truncated_segment_2() {
    let name = "Replace with `0`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  <<1, 1024:size(10)>>
}"#,
        find_position_of("size").to_selection()
    );
}

#[test]
fn generate_variant_with_fields_in_same_module() {
    assert_code_action!(
        &generate_variant_message("Wibble"),
        r#"
pub type Wibble {
  Wibble
}

pub fn main() -> Wibble {
  Wobble(1)
}"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_variant_with_no_fields_in_same_module() {
    assert_code_action!(
        &generate_variant_message("Wibble"),
        r#"
pub type Wibble {
  Wibble
}

pub fn main() -> Wibble {
  Wobble
}"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_variant_with_labels_in_same_module() {
    assert_code_action!(
        &generate_variant_message("Wibble"),
        r#"
pub type Wibble {
  Wibble
}

pub fn main() -> Wibble {
  Wobble("hello", label: 1)
}"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_variant_from_pattern_with_fields() {
    assert_code_action!(
        &generate_variant_message("Wibble"),
        r#"
pub type Wibble {
  Wibble
}

pub fn new() { Wibble }

pub fn main() -> Wibble {
  let assert Wobble(1) = new()
}

"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_variant_from_pattern_with_labelled_fields() {
    assert_code_action!(
        &generate_variant_message("Wibble"),
        r#"
pub type Wibble {
  Wibble
}

pub fn new() { Wibble }

pub fn main() -> Wibble {
  let assert Wobble("hello", label: 1) = new()
}

"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_variant_from_pattern_with_no_fields() {
    assert_code_action!(
        &generate_variant_message("Wibble"),
        r#"
pub type Wibble {
  Wibble
}

pub fn new() { Wibble }

pub fn main() -> Wibble {
  let assert Wobble = new()
}

"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_unqualified_variant_in_other_module() {
    let src = r#"
import other

pub fn main() -> other.Wibble {
  let assert Wobble = new()
}

pub fn new() -> other.Wibble { todo }
"#;

    assert_code_action!(
        &generate_variant_message("other.Wibble"),
        TestProject::for_source(src).add_module("other", "pub type Wibble"),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_unqualified_variant_in_other_module_adds_an_unqualified_import_if_other_variants_are_unqualified()
 {
    let src = r#"
import other.{ Wibble }

pub fn main() -> other.Wibble {
  let assert Wobble = new()
}

pub fn new() -> other.Wibble { todo }
"#;

    assert_code_action!(
        &generate_variant_message("other.Wibble"),
        TestProject::for_source(src).add_module(
            "other",
            "pub type Wibble {
  Wibble
}"
        ),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_unqualified_variant_in_other_module_adds_qualification_if_other_variants_are_not_imported()
 {
    let src = r#"
import other

pub fn main() -> other.Wibble {
  let assert Wobble = new()
}

pub fn new() -> other.Wibble { todo }
"#;

    assert_code_action!(
        &generate_variant_message("other.Wibble"),
        TestProject::for_source(src).add_module(
            "other",
            "pub type Wibble {
  Wibble
}"
        ),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_qualified_variant_in_other_module() {
    let src = r#"
import other

pub fn main() -> other.Wibble {
  let assert other.Wobble = new()
}

pub fn new() -> other.Wibble { todo }
"#;
    assert_code_action!(
        &generate_variant_message("other.Wibble"),
        TestProject::for_source(src).add_module("other", "pub type Wibble"),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn do_not_generate_variant_if_one_with_the_same_name_exists() {
    assert_no_code_actions!(
        &generate_variant_message("Wibble"),
        r#"
pub fn main() -> Wibble {
  let assert Wobble = new()
}

pub type Wibble {
  Wobble(n: Int)
}

pub fn new() -> Wibble { todo }
"#,
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn do_not_generate_variant_if_one_with_the_same_name_exists_in_other_module() {
    let src = r#"
import other.{type Wibble}

pub fn main() -> Wibble {
  let assert Wobble = new()
}

pub fn new() -> Wibble { todo }
"#;
    assert_no_code_actions!(
        &generate_variant_message("Wibble"),
        TestProject::for_source(src).add_module("other", "pub type Wibble { Wobble(String) }"),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn do_not_generate_qualified_variant_if_one_with_the_same_name_exists_in_other_module() {
    let src = r#"
import other.{type Wibble}

pub fn main() -> Wibble {
  let assert other.Wobble = new()
}

pub fn new() -> Wibble { todo }
"#;
    assert_no_code_actions!(
        &generate_variant_message("Wibble"),
        TestProject::for_source(src).add_module("other", "pub type Wibble { Wobble(String) }"),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn fill_unused_fields_with_ignored_labelled_fields() {
    assert_code_action!(
        FILL_UNUSED_FIELDS,
        r#"
pub type Wibble { Wibble(Int, label1: String, label2: Int) }

pub fn main() {
  let Wibble(_, ..) = todo
}"#,
        find_position_of("..").to_selection()
    );
}

#[test]
fn fill_unused_fields_with_ignored_positional_fields() {
    assert_code_action!(
        FILL_UNUSED_FIELDS,
        r#"
pub type Wibble { Wibble(Int, label1: String, label2: Int) }

pub fn main() {
  let Wibble(label1:, label2:, ..) = todo
}"#,
        find_position_of("..").to_selection()
    );
}

#[test]
fn fill_unused_fields_with_all_positional_fields() {
    assert_code_action!(
        FILL_UNUSED_FIELDS,
        r#"
pub type Wibble { Wibble(Int, String) }

pub fn main() {
  let Wibble(..) = todo
}"#,
        find_position_of("..").to_selection()
    );
}

#[test]
fn fill_unused_fields_with_ignored_mixed_fields() {
    assert_code_action!(
        FILL_UNUSED_FIELDS,
        r#"
pub type Wibble { Wibble(Int, String, label1: String, label2: Int) }

pub fn main() {
  let Wibble(_, label2:, ..) = todo
}"#,
        find_position_of("..").to_selection()
    );
}

#[test]
fn fill_unused_fields_with_all_ignored_fields() {
    assert_code_action!(
        FILL_UNUSED_FIELDS,
        r#"
pub type Wibble { Wibble(Int, label1: String, label2: Int) }

pub fn main() {
  let Wibble(..) = todo
}"#,
        find_position_of("..").to_selection()
    );
}

#[test]
fn fill_unused_fields_with_ignored_fields_never_calls_a_positional_arg_as_a_labelled_one() {
    assert_code_action!(
        FILL_UNUSED_FIELDS,
        r#"
pub type Wibble { Wibble(Int, int: Int) }

pub fn main() {
  let Wibble(..) = todo
}"#,
        find_position_of("..").to_selection()
    );
}

#[test]
fn remove_echo() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo 1 + 2
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_with_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 + 2 as "message"
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_with_message_and_comment() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 + 2
    // Hello!
    as "message"
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_with_message_and_comment_2() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 + 2 as
    // Hello!
    "message"
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_with_message_and_comment_3() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 + 2 as
    // Hello!
    "message"

  Nil
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_selecting_expression() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo 1 + 2
}",
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn remove_echo_selecting_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 + 2 as "message"
}"#,
        find_position_of("message").to_selection()
    );
}

#[test]
fn remove_echo_as_function_arg() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  wibble([], echo 1 + 2)
}",
        find_position_of("1").to_selection()
    );
}

#[test]
fn remove_echo_in_pipeline_step() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  [1, 2, 3]
  |> echo
  |> wibble
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_in_pipeline_step_with_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  [1, 2, 3]
  |> echo as message
  |> wibble
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_in_single_line_pipeline_step() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  [1, 2, 3] |> echo |> wibble
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_in_single_line_pipeline_step_with_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  [1, 2, 3] |> echo as "message" |> wibble
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_last_in_long_pipeline_step() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  [1, 2, 3]
  |> wibble
  |> echo
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_last_in_long_pipeline_step_with_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  [1, 2, 3]
  |> wibble
  |> echo as "message"
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_last_in_short_pipeline_step() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  [1, 2, 3]
  |> echo
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_last_in_short_pipeline_step_with_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  [1, 2, 3]
  |> echo as "message"
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_before_pipeline() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo [1, 2, 3] |> wibble
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_before_pipeline_selecting_step() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo [1, 2, 3] |> wibble
}",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn remove_echo_removes_all_echos() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo wibble(echo 1, 2)
}",
        find_position_of("echo").nth_occurrence(2).to_selection()
    );
}

#[test]
fn remove_echo_removes_all_echos_1() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo 1 |> echo |> echo |> wibble |> echo
  echo wibble(echo 1, echo 2)
  echo 1
}",
        find_position_of("echo").nth_occurrence(2).to_selection()
    );
}

#[test]
fn remove_echo_removes_entire_echo_statement_used_with_literals() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo 1
  Nil
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_entire_echo_statement_used_with_literals_and_message() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 as "message"
  Nil
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_entire_echo_statement_used_with_a_var() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  let a = 1
  echo a
  Nil
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_multiple_entire_echo_statement_used_with_literals() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1
  echo "wibble"
  Nil
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_multiple_entire_echo_statement_used_with_literals_but_stops_at_comments() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1

  // Oh no I hope I'm not deleted by the code action!!
  Nil
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_entire_echo_statement_used_with_literals_in_a_fn() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  fn() {
    echo 1
    Nil
  }
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_multiple_entire_echo_statement_used_with_literals_in_a_fn() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  fn() {
    echo 1
    echo "wibble"
    Nil
  }
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_does_not_remove_entire_echo_statement_if_its_the_return() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        "pub fn main() {
  echo 1
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_with_message_removes_does_not_remove_entire_echo_statement_if_its_the_return() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  echo 1 as "message"
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn remove_echo_removes_does_not_remove_entire_echo_statement_if_its_the_return_of_a_fn() {
    assert_code_action!(
        REMOVE_ALL_ECHOS_FROM_THIS_MODULE,
        r#"pub fn main() {
  fn() {
    echo 1
  }
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn split_string() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn no_split_string_right_at_the_start() {
    assert_no_code_actions!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn no_split_string_right_at_the_end() {
    assert_no_code_actions!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("\"").nth_occurrence(2).to_selection()
    );
}

#[test]
fn no_split_string_before_the_start() {
    assert_no_code_actions!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("\"").to_selection()
    );
}

#[test]
fn no_split_string_after_the_end() {
    assert_no_code_actions!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"//we need this comment so we can put the cursor _after_ the closing quote
}"#,
        find_position_of("\"/").under_last_char().to_selection()
    );
}

#[test]
fn interpolate_string_inside_string() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("wobble").select_until(find_position_of("wobble ").under_last_char()),
    );
}

#[test]
fn splitting_string_as_first_pipeline_step_inserts_brackets() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble  wobble" |> io.println
}"#,
        find_position_of(" wobble").to_selection(),
    );
}

#[test]
fn interpolating_string_as_first_pipeline_step_inserts_brackets() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo" |> io.println
}"#,
        find_position_of("wobble ").select_until(find_position_of("wobble ").under_last_char()),
    );
}

#[test]
fn test_remove_unused_simple() {
    let src = "
// test
import // comment
list as lispy
import result
import option

pub fn main() {
  result.is_ok
}
";

    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src)
            .add_hex_module("list", "")
            .add_hex_module("result", "")
            .add_hex_module("option", ""),
        find_position_of("// test").select_until(find_position_of("option")),
    );
}

#[test]
fn test_remove_unused_start_of_file() {
    let src = "import option
import result

pub fn main() {
  result.is_ok
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src)
            .add_hex_module("option", "")
            .add_hex_module("result", ""),
        find_position_of("import").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_unused_alias() {
    let src = "
// test
import result.{is_ok} as res
import option

pub fn main() {
  is_ok
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src)
            .add_hex_module("result", "pub fn is_ok() {}")
            .add_hex_module("option", ""),
        find_position_of("// test").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_unused_value() {
    let src = "
// test
import result.{is_ok}
import option

pub fn main() {
  result.is_ok
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src)
            .add_hex_module("result", "pub fn is_ok() {}")
            .add_hex_module("option", ""),
        find_position_of("// test").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_aliased_unused_value() {
    let src = "
// test
import result.{is_ok as ok}
import option

pub fn main() {
  result.is_ok
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src)
            .add_hex_module("result", "pub fn is_ok() {}")
            .add_hex_module("option", ""),
        find_position_of("// test").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_multiple_unused_values() {
    let src = "
// test
import result.{type Unused, used, unused, unused_again, type Used, used_again}

pub fn main(x: Used) {
  #(used, used_again)
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src).add_hex_module(
            "result",
            "
pub const used = 1
pub const unused = 2
pub const unused_again = 3
pub const used_again = 4
pub type Unused
pub type Used
"
        ),
        find_position_of("// test").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_multiple_unused_values_2() {
    let src = "
// test
import result.{type Unused, used, unused, type Used, unused_again}

pub fn main(x: Used) {
  used
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src).add_hex_module(
            "result",
            "
pub const used = 1
pub const unused = 2
pub const unused_again = 3
pub type Unused
pub type Used
"
        ),
        find_position_of("// test").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_entire_unused_import() {
    let src = "
// test
import result.{unused, unused_again}

pub fn main() {
  todo
}
";
    assert_code_action!(
        REMOVE_UNUSED_IMPORTS,
        TestProject::for_source(src).add_hex_module(
            "result",
            "
pub const used = 1
pub const unused = 2
pub const unused_again = 3
pub type Unused
pub type Used
"
        ),
        find_position_of("// test").select_until(find_position_of("pub")),
    );
}

#[test]
fn test_remove_redundant_tuple_in_case_subject_simple() {
    assert_code_action!(
        REMOVE_REDUNDANT_TUPLES,
        "pub fn main() {
  case #(1) { #(a) -> 0 }
  case #(1, 2) { #(a, b) -> 0 }
}",
        find_position_of("case").select_until(find_position_of("#(1, 2)").under_last_char())
    );
}

#[test]
fn test_remove_redundant_tuple_with_catch_all_pattern() {
    assert_code_action!(
        REMOVE_REDUNDANT_TUPLES,
        "pub fn main() {
  case #(1, 2) {
    #(1, 2) -> 0
    _ -> 1
  }
}",
        find_position_of("case").select_until(find_position_of("#(1, 2)").under_last_char())
    );
}

#[test]
fn test_remove_multiple_redundant_tuple_with_catch_all_pattern() {
    assert_code_action!(
        REMOVE_REDUNDANT_TUPLES,
        "pub fn main() {
  case #(1, 2), #(3, 4) {
    #(2, 2), #(2, 2) -> 0
    #(1, 2), _ -> 0
    _, #(1, 2) -> 0
    _, _ -> 1
  }
}",
        find_position_of("case").select_until(find_position_of("#(3, 4)"))
    );
}

#[test]
fn test_remove_redundant_tuple_in_case_subject_nested() {
    assert_code_action!(
        REMOVE_REDUNDANT_TUPLES,
        "pub fn main() {
  case #(case #(0) { #(a) -> 0 }) { #(b) -> 0 }
}",
        find_position_of("case").select_until(find_position_of("#(b)"))
    );
}

#[test]
fn test_remove_redundant_tuple_in_case_retain_extras() {
    assert_code_action!(
        REMOVE_REDUNDANT_TUPLES,
        "
pub fn main() {
  case
    #(
      // first comment
      1,
      // second comment
      2,
      3 // third comment before comma

      ,

      // fourth comment after comma

    )
  {
    #(
      // first comment
      a,
      // second comment
      b,
      c // third comment before comma

      ,

      // fourth comment after comma

    ) -> 0
  }
}
",
        find_position_of("#").select_until(find_position_of("// first"))
    );
}

#[test]
fn test_remove_redundant_tuple_in_case_subject_ignore_empty_tuple() {
    assert_no_code_actions!(
        REMOVE_REDUNDANT_TUPLES,
        "
pub fn main() {
  case #() { #() -> 0 }
}
",
        find_position_of("case").select_until(find_position_of("0"))
    );
}

#[test]
fn test_remove_redundant_tuple_in_case_subject_only_safe_remove() {
    assert_code_action!(
        REMOVE_REDUNDANT_TUPLES,
        "
pub fn main() {
  case #(0), #(1) {
    #(1), #(b) -> 0
    a, #(0) -> 1 // The first of this clause is not a tuple
    #(a), #(b) -> 2
  }
}
",
        find_position_of("#(0)").select_until(find_position_of("#(1)"))
    );
}

#[test]
fn rename_invalid_const() {
    assert_code_action!(
        "Rename to my_invalid_constant",
        "const myInvalid_Constant = 42",
        find_position_of("_Constant").to_selection(),
    );
}

#[test]
fn rename_invalid_parameter() {
    assert_code_action!(
        "Rename to num_a",
        "fn add(numA: Int, num_b: Int) { numA + num_b }",
        find_position_of("numA").to_selection()
    );
}

#[test]
fn rename_invalid_parameter_name2() {
    assert_code_action!(
        "Rename to param_name",
        "fn pass(label paramName: Bool) { paramName }",
        find_position_of("paramName").to_selection()
    );
}

#[test]
fn rename_invalid_parameter_name3() {
    assert_code_action!(
        "Rename to num_a",
        "pub fn main() {
    let add = fn(numA: Int, num_b: Int) { numA + num_b }
}",
        find_position_of("let add").select_until(find_position_of("num_b"))
    );
}

#[test]
fn rename_invalid_parameter_discard() {
    assert_code_action!(
        "Rename to _ignore_me",
        "fn ignore(_ignoreMe: Bool) { 98 }",
        find_position_of("ignore").select_until(find_position_of("98"))
    );
}

#[test]
fn rename_invalid_parameter_discard_name2() {
    assert_code_action!(
        "Rename to _ignore_me",
        "fn ignore(labelled_discard _ignoreMe: Bool) { 98 }",
        find_position_of("ignore").select_until(find_position_of("98"))
    );
}

#[test]
fn rename_invalid_parameter_discard_name3() {
    assert_code_action!(
        "Rename to _ignore_me",
        "pub fn main() {
    let ignore = fn(_ignoreMe: Bool) { 98 }
}",
        find_position_of("ignore").select_until(find_position_of("98"))
    );
}

#[test]
fn rename_invalid_parameter_label() {
    assert_code_action!(
        "Rename to this_is_a_label",
        "fn func(thisIsALabel param: Int) { param }",
        find_position_of("thisIs").select_until(find_position_of("Int"))
    );
}

#[test]
fn rename_invalid_parameter_label2() {
    assert_code_action!(
        "Rename to this_is_a_label",
        "fn ignore(thisIsALabel _ignore: Int) { 25 }",
        find_position_of("thisIs").under_char('i').to_selection()
    );
}

#[test]
fn rename_invalid_constructor() {
    assert_code_action!(
        "Rename to TheConstructor",
        "type MyType { The_Constructor(Int) }",
        find_position_of("The_").under_char('h').to_selection(),
    );
}

#[test]
fn rename_invalid_constructor_arg() {
    assert_code_action!(
        "Rename to inner_int",
        "type IntWrapper { IntWrapper(innerInt: Int) }",
        find_position_of("IntWrapper")
            .nth_occurrence(2)
            .select_until(find_position_of(": Int"))
    );
}

#[test]
fn rename_invalid_custom_type() {
    assert_code_action!(
        "Rename to BoxedValue",
        "type Boxed_value { Box(Int) }",
        find_position_of("Box").select_until(find_position_of("_value"))
    );
}

#[test]
fn rename_invalid_type_alias() {
    assert_code_action!(
        "Rename to FancyBool",
        "type Fancy_Bool = Bool",
        find_position_of("Fancy")
            .under_char('a')
            .select_until(find_position_of("="))
    );
}

#[test]
fn rename_invalid_function() {
    assert_code_action!(
        "Rename to do_stuff",
        "fn doStuff() {}",
        find_position_of("fn").select_until(find_position_of("{}"))
    );
}

#[test]
fn rename_invalid_variable() {
    assert_code_action!(
        "Rename to the_answer",
        "pub fn main() {
    let theAnswer = 42
}",
        find_position_of("theAnswer").select_until(find_position_of("Answer"))
    );
}

#[test]
fn rename_invalid_variable_discard() {
    assert_code_action!(
        "Rename to _boring_number",
        "pub fn main() {
    let _boringNumber = 72
}",
        find_position_of("let").select_until(find_position_of("72"))
    );
}

#[test]
fn rename_invalid_use() {
    assert_code_action!(
        "Rename to use_var",
        "fn use_test(f) { f(Nil) }
pub fn main() {use useVar <- use_test()}",
        find_position_of("use")
            .nth_occurrence(2)
            .select_until(find_position_of("use_test()"))
    );
}

#[test]
fn rename_invalid_use_discard() {
    assert_code_action!(
        "Rename to _discard_var",
        "fn use_test(f) { f(Nil) }
pub fn main() {use _discardVar <- use_test()}",
        find_position_of("_discardVar")
            .under_last_char()
            .to_selection()
    );
}

#[test]
fn rename_invalid_pattern_assignment() {
    assert_code_action!(
        "Rename to the_answer",
        "pub fn main() {
    let assert 42 as theAnswer = 42
}",
        find_position_of("let").select_until(find_position_of("= 42"))
    );
}

#[test]
fn rename_invalid_list_pattern() {
    assert_code_action!(
        "Rename to the_element",
        "pub fn main() {
    let assert [theElement] = [9.4]
}",
        find_position_of("assert").select_until(find_position_of("9.4"))
    );
}

#[test]
fn rename_invalid_list_pattern_discard() {
    assert_code_action!(
        "Rename to _elem_one",
        "pub fn main() {
    let assert [_elemOne] = [False]
}",
        find_position_of("[_elemOne]")
            .under_char('O')
            .to_selection()
    );
}

#[test]
fn rename_invalid_constructor_pattern() {
    assert_code_action!(
        "Rename to inner_value",
        "pub type Box { Box(Int) }
pub fn main() {
    let Box(innerValue) = Box(203)
}",
        find_position_of("innerValue").to_selection()
    );
}

#[test]
fn rename_invalid_constructor_pattern_discard() {
    assert_code_action!(
        "Rename to _ignored_inner",
        "pub type Box { Box(Int) }
pub fn main() {
    let Box(_ignoredInner) = Box(203)
}",
        find_position_of("_").select_until(find_position_of("203"))
    );
}

#[test]
fn rename_invalid_tuple_pattern() {
    assert_code_action!(
        "Rename to second_value",
        "pub fn main() {
    let #(a, secondValue) = #(1, 2)
}",
        find_position_of("secondValue")
            .select_until(find_position_of("secondValue").under_char('n'))
    );
}

#[test]
fn rename_invalid_tuple_pattern_discard() {
    assert_code_action!(
        "Rename to _second_value",
        "pub fn main() {
    let #(a, _secondValue) = #(1, 2)
}",
        find_position_of("_secondValue")
            .under_char('_')
            .select_until(find_position_of("#(1, 2)"))
    );
}

#[test]
fn rename_invalid_bit_array_pattern() {
    assert_code_action!(
        "Rename to bit_value",
        "pub fn main() {
    let assert <<bitValue>> = <<73>>
}",
        find_position_of("<<").select_until(find_position_of(">>"))
    );
}

#[test]
fn rename_invalid_bit_array_pattern_discard() {
    assert_code_action!(
        "Rename to _i_dont_care",
        "pub fn main() {
    let assert <<_iDontCare>> = <<97>>
}",
        find_position_of("<<").select_until(find_position_of("Care"))
    );
}

#[test]
fn rename_invalid_string_prefix_pattern() {
    assert_code_action!(
        "Rename to cool_suffix",
        r#"pub fn main() {
    let assert "prefix" <> coolSuffix = "prefix-suffix"
}"#,
        find_position_of("<>").select_until(find_position_of("-suffix"))
    );
}

#[test]
fn rename_invalid_string_prefix_pattern_discard() {
    assert_code_action!(
        "Rename to _boring_suffix",
        r#"pub fn main() {
    let assert "prefix" <> _boringSuffix = "prefix-suffix"
}"#,
        find_position_of("<>").select_until(find_position_of("Suffix"))
    );
}

#[test]
fn rename_invalid_string_prefix_pattern_alias() {
    assert_code_action!(
        "Rename to the_prefix",
        r#"pub fn main() {
    let assert "prefix" as thePrefix <> _suffix = "prefix-suffix"
}"#,
        find_position_of("prefix").select_until(find_position_of("-suffix"))
    );
}

#[test]
fn rename_invalid_case_variable() {
    assert_code_action!(
        "Rename to twenty_one",
        "pub fn main() {
    case 21 { twentyOne -> {Nil} }
}",
        find_position_of("case").select_until(find_position_of("Nil"))
    );
}

#[test]
fn rename_invalid_case_variable_discard() {
    assert_code_action!(
        "Rename to _twenty_one",
        "pub fn main() {
    case 21 { _twentyOne -> {Nil} }
}",
        find_position_of("21").select_until(find_position_of("->"))
    );
}

#[test]
fn rename_invalid_type_parameter_name() {
    assert_code_action!(
        "Rename to inner_type",
        "type Wrapper(innerType) {}",
        find_position_of("innerType").select_until(find_position_of(")"))
    );
}

#[test]
fn rename_invalid_type_alias_parameter_name() {
    assert_code_action!(
        "Rename to phantom_type",
        "type Phantom(phantomType) = Int",
        find_position_of("phantomType").select_until(find_position_of(")"))
    );
}

#[test]
fn rename_invalid_function_type_parameter_name() {
    assert_code_action!(
        "Rename to some_type",
        "fn identity(value: someType) { value }",
        find_position_of("someType").select_until(find_position_of(")"))
    );
}

#[test]
fn test_convert_assert_result_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let assert Ok(value) = Ok(1)
}",
        find_position_of("assert").select_until(find_position_of("assert").under_char('r')),
    );
}

#[test]
fn test_convert_let_assert_to_case_indented() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  {
    let assert Ok(value) = Ok(1)
  }
}",
        find_position_of("Ok").to_selection()
    );
}

#[test]
fn test_convert_let_assert_to_case_multi_variables() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let assert [var1, var2, _var3, var4] = [1, 2, 3, 4]
}",
        find_position_of("var1").select_until(find_position_of("_var").under_last_char())
    );
}

#[test]
fn test_convert_let_assert_to_case_discard() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let assert [_elem] = [6]
}",
        find_position_of("assert").select_until(find_position_of("[6]").under_last_char()),
    );
}

#[test]
fn test_convert_let_assert_to_case_no_variables() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let assert [] = []
}",
        find_position_of("[]").to_selection(),
    );
}

#[test]
fn test_convert_let_assert_alias_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let assert 10 as ten = 10
}",
        find_position_of("as").select_until(find_position_of("ten")),
    );
}

#[test]
fn test_convert_let_assert_tuple_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
   let assert #(first, 10, third) = #(5, 10, 15)
}
",
        find_position_of("let").to_selection(),
    );
}

#[test]
fn test_convert_let_assert_bit_array_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let assert <<bits1, bits2>> = <<73, 98>>
}",
        find_position_of("bits").select_until(find_position_of("2")),
    );
}

#[test]
fn test_convert_let_assert_string_prefix_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main() {
  let assert "_" <> thing = "_Hello"
}"#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn test_convert_let_assert_string_prefix_pattern_alias_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main() {
    let assert "123" as one_two_three <> rest = "123456"
}"#,
        find_position_of("123").select_until(find_position_of("123456")),
    );
}

#[test]
fn test_convert_inner_let_assert_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main() {
    let assert [wibble] = {
        let assert Ok(wobble) = {
            Ok(1)
        }
        [wobble]
    }
}"#,
        find_position_of("wobble").under_char('l').to_selection()
    );
}

#[test]
fn test_convert_outer_let_assert_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main() {
    let assert [wibble] = {
        let assert Ok(wobble) = {
            Ok(1)
        }
        [wobble]
    }
}"#,
        find_position_of("wibble")
            .under_char('i')
            .select_until(find_position_of("= {")),
    );
}

#[test]
fn test_convert_let_assert_with_message_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"
pub fn expect(value, message) {
  let assert Ok(inner) = value as message
  inner
}
"#,
        find_position_of("assert").select_until(find_position_of("=")),
    );
}

#[test]
fn test_convert_assert_custom_type_with_label_shorthands_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "
pub type Wibble { Wibble(arg: Int, arg2: Float) }
pub fn main() {
  let assert Wibble(arg2:, ..) = Wibble(arg: 1, arg2: 1.0)
}
",
        find_position_of("arg2:,").select_until(find_position_of("1.0")),
    );
}

#[test]
fn test_convert_assert_does_not_appear_if_the_entire_module_is_selected() {
    assert_no_code_actions!(
        CONVERT_TO_CASE,
        "
pub type Wibble { Wibble(arg: Int, arg2: Float) }
pub fn main() {
  let assert Wibble(arg2:, ..) = Wibble(arg: 1, arg2: 1.0)
  let assert Wibble(arg2:, ..) = Wibble(arg: 1, arg2: 1.0)
}
// end
",
        find_position_of("pub").select_until(find_position_of("// end")),
    );
}

#[test]
fn label_shorthand_action_works_on_labelled_call_args() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn main() {
    let arg1 = 1
    let arg2 = 2
    wibble(arg2: arg2, arg1: arg1)
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
"#,
        find_position_of("wibble")
            .under_char('i')
            .select_until(find_position_of("arg1: arg1")),
    );
}

#[test]
fn label_shorthand_action_works_on_labelled_constructor_call_args() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn main() {
    let arg1 = 1
    let arg2 = 2
    Wibble(arg2: arg2, arg1: arg1)
}

pub type Wibble { Wibble(arg1: Int, arg2: Int) }
"#,
        find_position_of("Wibble").select_until(find_position_of("arg1: arg1").under_char(':')),
    );
}

#[test]
fn label_shorthand_action_only_applies_to_selected_args() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn main() {
    let arg1 = 1
    let arg2 = 2
    Wibble(arg2: arg2, arg1: arg1)
}

pub type Wibble { Wibble(arg1: Int, arg2: Int) }
"#,
        find_position_of("Wibble").select_until(find_position_of("arg2: arg2").under_char(':')),
    );
}

#[test]
fn label_shorthand_action_works_on_labelled_update_call_args() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn main() {
    let arg1 = 1
    Wibble(..todo, arg1: arg1)
}

pub type Wibble { Wibble(arg1: Int, arg2: Int) }
"#,
        find_position_of("..todo").select_until(find_position_of("arg1: arg1").under_last_char()),
    );
}

#[test]
fn label_shorthand_action_works_on_labelled_pattern_call_args() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn main() {
    let Wibble(arg1: arg1, arg2: arg2) = todo
    arg1 + arg2
}

pub type Wibble { Wibble(arg1: Int, arg2: Int) }
"#,
        find_position_of("let").select_until(find_position_of("todo").under_last_char()),
    );
}

#[test]
fn label_shorthand_action_doesnt_come_up_for_arguments_with_different_label() {
    assert_no_code_actions!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn main() {
  let Wibble(arg1: arg_1, arg2: arg_2) = todo
  arg_1 + arg_2
}

pub type Wibble { Wibble(arg1: Int, arg2: Int) }
"#,
        find_position_of("arg_1").select_until(find_position_of("arg_2").under_last_char())
    );
}

#[test]
fn fill_in_labelled_args_with_some_arguments_already_supplied() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  wibble(1,)
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble(").under_char('b').to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_with_some_constant_arguments_already_supplied() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const wibble = Wibble(1,)
pub type Wibble { Wibble(arg1: Int, arg2: Int) }
 "#,
        find_position_of("Wibble(").under_char('b').to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_with_some_arguments_already_supplied_2() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  wibble(arg2: 1)
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble(").to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_with_some_constant_arguments_already_supplied_2() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const wibble = Wibble(arg2: 1)
pub type Wibble { Wibble(arg1: Int, arg2: Int) }
 "#,
        find_position_of("Wibble(").to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_with_some_arguments_already_supplied_3() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  wibble(1, arg3: 2)
}

pub fn wibble(arg1 arg1, arg2 arg2, arg3 arg3) { Nil }
 "#,
        find_position_of("wibble(").to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_with_some_constant_arguments_already_supplied_3() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const wibble = Wibble(1, arg3: 2)
pub type Wibble { Wibble(arg1: Int, arg2: Int, arg3: Int) }
 "#,
        find_position_of("Wibble(").to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_works_with_regular_function() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  wibble()
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble(").to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_works_with_record_constructor() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  Wibble()
}

pub type Wibble { Wibble(arg1: Int, arg2: String) }
 "#,
        find_position_of("Wibble").select_until(find_position_of("Wibble()").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_constant_record_constructor() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const wibble = Wibble()
pub type Wibble { Wibble(arg1: Int, arg2: String) }
 "#,
        find_position_of("Wibble").select_until(find_position_of("Wibble()").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_pattern_and_no_parentheses() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  let assert Ok(Wibble) = Wibble(1, "2")
}

pub type Wibble { Wibble(arg1: Int, arg2: String) }
 "#,
        find_position_of("Wibble").select_until(find_position_of("Wibble").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_pattern_and_parentheses() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  let assert Ok(Wibble()) = Wibble(1, "2")
}

pub type Wibble { Wibble(arg1: Int, arg2: String) }
 "#,
        find_position_of("Wibble").select_until(find_position_of("Wibble").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_pattern_and_parentheses_with_spaces() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  let assert Ok(Wibble   ()) = Wibble(1, "2")
}

pub type Wibble { Wibble(arg1: Int, arg2: String) }
 "#,
        find_position_of("Wibble").select_until(find_position_of("Wibble").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_pipes() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  1 |> wibble()
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble()")
            .under_last_char()
            .to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_works_with_pipes_2() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  1 |> wibble()
}

pub fn wibble(not_labelled, arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble()")
            .under_last_char()
            .to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_works_with_use() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  use <- wibble()
  todo
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble(").select_until(find_position_of("wibble()").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_use_2() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  use <- wibble(arg1: 1)
  todo
}

pub fn wibble(arg1 arg1, arg2 arg2, arg3 arg3) { Nil }
 "#,
        find_position_of("wibble(").select_until(find_position_of("1").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_works_with_use_3() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  use <- wibble(arg2: 2)
  todo
}

pub fn wibble(arg1 arg1, arg2 arg2, arg3 arg3) { Nil }
 "#,
        find_position_of("wibble(").select_until(find_position_of("2").under_last_char()),
    );
}

#[test]
fn fill_in_labelled_args_selects_innermost_function() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub fn main() {
  wibble(
    wibble()
  )
}

pub fn wibble(arg1 arg1, arg2 arg2) { Nil }
 "#,
        find_position_of("wibble()")
            .under_last_char()
            .to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_in_const_selects_innermost_function() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const a_constant = Wibble(Wibble())
pub type Wibble { Wibble(arg1: Int, arg2: Int) }
 "#,
        find_position_of("Wibble()")
            .under_last_char()
            .to_selection(),
    );
}

#[test]
fn fill_labels_uses_variable_in_scope_with_matching_type() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    let name = "Priya"
    Player(team: "BLU")
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_in_const_uses_constants_in_scope_with_matching_type() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const power = 10
pub const a_constant = Wibble()
pub type Wibble { Wibble(power: Int, another_arg: Int) }
 "#,
        find_position_of("Wibble()")
            .under_last_char()
            .to_selection(),
    );
}

#[test]
fn fill_labels_falls_back_to_todo_when_type_does_not_match() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    let name = 1
    Player(team: "BLU")
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_in_labelled_args_in_const_uses_todo_if_constant_in_scope_does_not_match() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub const power = "not an int"
pub const a_constant = Wibble()
pub type Wibble { Wibble(power: Int, another_arg: Int) }
 "#,
        find_position_of("Wibble()")
            .under_last_char()
            .to_selection(),
    );
}

#[test]
fn fill_labels_uses_function_argument_in_scope() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn create_player(name: String) {
    Player(team: "BLU")
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_ignores_variable_defined_after_call() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    Player(team: "BLU")
    let name = "Priya"
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_multiple_fields_some_matching() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, age: Int, team: String)
}

pub fn main() {
    let name = "Priya"
    let age = "not an int"
    Player()
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_all_fields_have_matching_variables() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, age: Int, team: String)
}

pub fn main() {
    let name = "Priya"
    let age = 25
    let team = "BLU"
    Player()
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_inside_anonymous_function() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    let name = "Outer"
    let callback = fn() {
        let name = "Inner"
        Player(team: "BLU")
    }
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_variable_from_outer_scope_not_shadowed() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    let name = "Outer"
    let callback = fn() {
        Player(team: "BLU")
    }
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_inside_assignment_with_same_name_as_field() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    let name = Player(team: "BLU")
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_ignores_underscore_prefixed_variables() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    let _name = "Priya"
    Player(team: "BLU")
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_variable_out_of_scope_in_block() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main() {
    {
        let name = "Priya"
    }
    Player(team: "BLU")
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_variable_in_scope_from_case_pattern() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Player {
    Player(name: String, team: String)
}

pub fn main(result: Result(String, Nil)) {
    case result {
        Ok(name) -> Player(team: "BLU")
        Error(_) -> Player(team: "RED", name: "Unknown")
    }
}
"#,
        find_position_of("Player").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn fill_labels_generic_type_matching() {
    assert_code_action!(
        FILL_LABELS,
        r#"
pub type Container(a) {
    Container(value: a, label: String)
}

pub fn main() {
    let value = 42
    let label = "test"
    Container()
}
"#,
        find_position_of("Container")
            .nth_occurrence(3)
            .to_selection(),
    );
}

#[test]
fn use_label_shorthand_works_for_nested_calls() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub fn wibble(arg arg: Int) -> Int { arg }

pub fn main() {
  let arg = 1
  wibble(wibble(arg: arg))
}
 "#,
        find_position_of("main").select_until(find_position_of("}").nth_occurrence(2)),
    );
}

#[test]
fn use_label_shorthand_works_for_nested_record_updates() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub type Wibble { Wibble(arg: Int, arg2: Wobble) }
pub type Wobble { Wobble(arg: Int, arg2: String) }

pub fn main() {
  let arg = 1
  let arg2 = "a"
  Wibble(..todo, arg2: Wobble(arg: arg, arg2: arg2))
}
 "#,
        find_position_of("todo").select_until(find_position_of("arg2: arg2")),
    );
}

#[test]
fn use_label_shorthand_works_for_nested_patterns() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub type Wibble { Wibble(arg: Int, arg2: Wobble) }
pub type Wobble { Wobble(arg: Int, arg2: String) }

pub fn main() {
  let Wibble(arg2: Wobble(arg: arg, arg2: arg2), ..) = todo
}
 "#,
        find_position_of("main").select_until(find_position_of("todo")),
    );
}

#[test]
fn use_label_shorthand_works_for_alternative_patterns() {
    assert_code_action!(
        USE_LABEL_SHORTHAND_SYNTAX,
        r#"
pub type Wibble { Wibble(arg: Int, arg2: String) }

pub fn main() {
  case Wibble(1, "wibble") {
    Wibble(arg2: arg2, ..) | Wibble(arg: 1, arg2: arg2) -> todo
  }
}
 "#,
        find_position_of("main").select_until(find_position_of("todo")),
    );
}

#[test]
fn test_assign_unused_result() {
    assert_code_action!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    let x = 1
    Ok(x)
    Nil
}
"#,
        find_position_of("Ok").select_until(find_position_of("(x)")),
    );
}

#[test]
fn test_assign_unused_result_in_block() {
    assert_code_action!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    {
        let x = 1
        Ok(x)
        Nil
    }
    Nil
}
"#,
        find_position_of("Ok").select_until(find_position_of("(x)")),
    );
}

#[test]
fn test_assign_unused_result_on_block_start() {
    assert_code_action!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    {
        let x = 1
        Ok(x)
        Ok(x)
    }
    Nil
}
"#,
        find_position_of("{").nth_occurrence(2).to_selection()
    );
}

#[test]
fn test_assign_unused_result_on_block_end() {
    assert_code_action!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    {
        let x = 1
        Ok(x)
        Ok(x)
    }
    Nil
}
"#,
        find_position_of("}").to_selection()
    );
}

#[test]
fn test_assign_unused_result_inside_block() {
    assert_no_code_actions!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    {
        let x = 1
        Nil
        Ok(x)
    }
}
"#,
        find_position_of("Ok").select_until(find_position_of("(x)"))
    );
}

#[test]
fn test_assign_unused_result_only_first_action() {
    assert_code_action!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    let x = 1
    Ok(x)
    Ok(x)
    Nil
}
"#,
        find_position_of("Ok").select_until(find_position_of("(x)"))
    );
}

#[test]
fn test_assign_unused_result_not_on_return_value() {
    assert_no_code_actions!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    let x = 1
    Ok(x)
}
"#,
        find_position_of("Ok").select_until(find_position_of("(x)"))
    );
}

#[test]
fn test_assign_unused_result_not_on_return_value_in_block() {
    assert_no_code_actions!(
        ASSIGN_UNUSED_RESULT,
        r#"
pub fn main() {
    let _ = {
        let x = 1
        Ok(x)
    }
    Nil
}"#,
        find_position_of("Ok").select_until(find_position_of("(x)"))
    );
}

#[test]
fn test_import_module_from_function() {
    let src = "
pub fn main() {
  result.is_ok()
}
";

    assert_code_action!(
        "Import `result`",
        TestProject::for_source(src).add_hex_module("result", "pub fn is_ok() {}"),
        find_position_of("result").select_until(find_position_of("."))
    );
}

#[test]
fn test_import_path_module_from_function() {
    let src = r#"
pub fn main() {
  io.println("Hello, world!")
}
"#;

    assert_code_action!(
        "Import `gleam/io`",
        TestProject::for_source(src)
            .add_hex_module("gleam/io", "pub fn println(message: String) {}"),
        find_position_of("io").select_until(find_position_of("."))
    );
}

#[test]
fn test_import_module_from_type() {
    let src = "type Wobble = wibble.Wubble";

    assert_code_action!(
        "Import `mod/wibble`",
        TestProject::for_source(src).add_hex_module("mod/wibble", "pub type Wubble { Wubble }"),
        find_position_of("wibble").select_until(find_position_of("."))
    );
}

#[test]
fn test_import_module_from_constructor() {
    let src = "
pub fn main() {
  let value = values.Value(10)
}
";

    assert_code_action!(
        "Import `values`",
        TestProject::for_source(src).add_hex_module("values", "pub type Value { Value(Int) }"),
        find_position_of("values").select_until(find_position_of("."))
    );
}

#[test]
fn test_rename_module_for_imported() {
    let src = r#"
import gleam/io

pub fn main() {
  i.println("Hello, world!")
}
"#;

    assert_code_action!(
        "Did you mean `io`",
        TestProject::for_source(src)
            .add_hex_module("gleam/io", "pub fn println(message: String) {}"),
        find_position_of("i.").select_until(find_position_of("println"))
    );
}

#[test]
fn test_import_similar_module() {
    let src = "
pub fn main() {
  reult.is_ok()
}
";

    assert_code_action!(
        "Import `result`",
        TestProject::for_source(src).add_hex_module("result", "pub fn is_ok() {}"),
        find_position_of("reult").select_until(find_position_of("."))
    );
}

#[test]
fn test_no_action_to_import_module_without_value() {
    // The language server should not suggest a code action
    // to import a module if it doesn't have a value with
    // the same name as we are trying to access
    let src = "
pub fn main() {
  io.hello_world()
}
";

    let title = "Import `io`";

    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module("io", "pub fn println() {}"),
        find_position_of("io").select_until(find_position_of("."))
    );
}

#[test]
fn test_no_action_to_import_module_without_type() {
    let src = "type Name = int.String";

    let title = "Import `int`";

    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module("int", ""),
        find_position_of("int").select_until(find_position_of("."))
    );
}

#[test]
fn test_no_action_to_import_module_with_private_value() {
    // The language server should not suggest a code action
    // to import a module if the value we are trying to
    // access is private.
    let src = "
pub fn main() {
  mod.internal()
}
";

    let title = "Import `mod`";

    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module("mod", "fn internal() {}"),
        find_position_of("mod").select_until(find_position_of("."))
    );
}

#[test]
fn test_no_action_to_import_module_with_private_type() {
    let src = "type T = module.T";

    let title = "Import `module`";

    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module("module", "type T { T }"),
        find_position_of("module").select_until(find_position_of("."))
    );
}

#[test]
fn test_no_action_to_import_module_with_constructor_named_same_as_type() {
    let src = "type NotAType = shapes.Rectangle";

    let title = "Import `shapes`";

    assert_no_code_actions!(
        title,
        TestProject::for_source(src)
            .add_hex_module("shapes", "pub type Shape { Rectangle, Circle }"),
        find_position_of("shapes").select_until(find_position_of("."))
    );
}

#[test]
fn add_missing_patterns_bool() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
pub fn main(bool: Bool) {
  case bool {}
}
",
        find_position_of("case").select_until(find_position_of("bool {"))
    );
}

#[test]
fn add_missing_patterns_does_not_remove_comment() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
pub fn main(bool: Bool) {
  case bool {
    // Here is some comment that should not be deleted
  }
}
",
        find_position_of("case").select_until(find_position_of("bool {"))
    );
}

#[test]
fn add_missing_patterns_does_not_remove_comment_2() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
pub fn main(bool: Bool) {
  case bool {
    // Here is some comment that should not be deleted

    // Here is some other separate comment!
    // And loads of white space that has to be deleted.





  }
}
",
        find_position_of("case").select_until(find_position_of("bool {"))
    );
}

#[test]
fn add_missing_patterns_custom_type() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
type Wibble {
  Wibble
  Wobble
  Wubble
}

pub fn main(wibble: Wibble) {
  case wibble {
    Wobble -> Nil
  }
}
",
        find_position_of("case").select_until(find_position_of("wibble {"))
    );
}

#[test]
fn add_missing_patterns_tuple() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
pub fn main(two_at_once: #(Bool, Result(Int, Nil))) {
  case two_at_once {
    #(False, Error(_)) -> Nil
  }
}
",
        find_position_of("case").select_until(find_position_of("two_at_once {"))
    );
}

#[test]
fn add_missing_patterns_list() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
pub fn main() {
  let list = [1, 2, 3]
  case list {
    [a, b, c, 4 as d] -> d
  }
}
",
        find_position_of("case").select_until(find_position_of("list {"))
    );
}

#[test]
fn add_missing_patterns_infinite() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        r#"
pub fn main() {
  let value = 3
  case value {
    1 -> "one"
    2 -> "two"
    3 -> "three"
  }
}
"#,
        find_position_of("case").select_until(find_position_of("value {"))
    );
}

#[test]
fn add_missing_patterns_multi() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        r#"
pub fn main(a: Bool) {
  let b = 1
  case a, b {

  }
}
"#,
        find_position_of("case").select_until(find_position_of("b {"))
    );
}

#[test]
fn add_missing_patterns_inline() {
    // Ensure we correctly detect the indentation, if the case expression
    // does not start at the beginning of the line
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        r#"
pub fn main(a: Bool) {
  let value = case a {}
}
"#,
        find_position_of("case").select_until(find_position_of("a {"))
    );
}

#[test]
fn import_module_from_pattern() {
    let src = "
pub fn main(res) {
  case res {
    result.Ok(_) -> Nil
    result.Error(_) -> Nil
  }
}
";

    assert_code_action!(
        "Import `result`",
        TestProject::for_source(src)
            .add_hex_module("result", "pub type Result(v, e) { Ok(v) Error(e) }"),
        find_position_of("result").select_until(find_position_of("."))
    );
}

#[test]
fn annotate_function() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn add_one(thing) {
  thing + 1
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_function_with_annotated_return_type() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn add_one(thing) -> Int {
  thing + 1
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_function_with_partially_annotated_parameters() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn add(a: Float, b) -> Float {
  a +. b
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn no_code_action_for_fully_annotated_function() {
    assert_no_code_actions!(
        ADD_ANNOTATION | ADD_ANNOTATIONS,
        r#"
pub fn do_a_thing(a: Int, b: Float) -> String {
  todo
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_anonymous_function() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn add_curry(a) {
  fn(b) { a + b }
}
"#,
        find_position_of("fn(").select_until(find_position_of("b)"))
    );
}

#[test]
fn annotate_anonymous_function_with_annotated_return_type() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn add_curry(a) {
  fn(b) -> Int { a + b }
}
"#,
        find_position_of("fn(").select_until(find_position_of("b)"))
    );
}

#[test]
fn annotate_anonymous_function_with_partially_annotated_parameters() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn main() {
  fn(a, b: Int, c) { a + b + c }
}
"#,
        find_position_of("fn(").select_until(find_position_of("c)"))
    );
}

#[test]
fn no_code_action_for_fully_annotated_anonymous_function() {
    assert_no_code_actions!(
        ADD_ANNOTATION | ADD_ANNOTATIONS,
        r#"
pub fn main() {
  fn(a: Int, b: Int) -> Int { a - b }
}
"#,
        find_position_of("fn(").select_until(find_position_of("Int)"))
    );
}

#[test]
fn annotate_use() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn wibble(wobble: fn(Int, Int) -> Int) {
  wobble(1, 2)
}

pub fn main() {
  use a, b <- wibble
  a + b
}
"#,
        find_position_of("use").select_until(find_position_of("<-"))
    );
}

#[test]
fn annotate_use_with_partially_annotated_parameters() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn wibble(wobble: fn(Int, Int) -> Int) {
  wobble(1, 2)
}

pub fn main() {
  use a: Int, b <- wibble
  a + b
}
"#,
        find_position_of("use").select_until(find_position_of("<-"))
    );
}

#[test]
fn no_code_action_for_fully_annotated_use() {
    assert_no_code_actions!(
        ADD_ANNOTATION | ADD_ANNOTATIONS,
        r#"
pub fn wibble(wobble: fn(Int, Int) -> Int) {
  wobble(1, 2)
}

pub fn main() {
  use a: Int, b: Int <- wibble
  a + b
}
"#,
        find_position_of("use").select_until(find_position_of("<-"))
    );
}

#[test]
fn annotate_constant() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub const my_constant = 20
"#,
        find_position_of("const").select_until(find_position_of("="))
    );
}

#[test]
fn no_code_action_for_annotated_constant() {
    assert_no_code_actions!(
        ADD_ANNOTATION | ADD_ANNOTATIONS,
        r#"
pub const PI: Float = 3.14159
"#,
        find_position_of("const").select_until(find_position_of("="))
    );
}

#[test]
fn annotate_local_variable() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn main() {
  let my_value = 10
}
"#,
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn annotate_local_variable_with_pattern() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
type Wibble {
  Wibble(a: Int, b: Int, c: Int)
}

pub fn main() {
  let Wibble(a, b, c) = Wibble(1, 2, 3)
}
"#,
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn annotate_local_variable_with_pattern2() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn main(values) {
  let #(left, right) = values
}
"#,
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn annotate_local_variable_let_assert() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn fallible() -> Result(Int, Nil) {
  todo
}

pub fn main() {
  let assert Ok(value) = fallible()
}
"#,
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn annotate_nested_local_variable() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub fn main() {
  let a = {
    let b = 10
    b + 1
  }
}
"#,
        find_position_of("let b").select_until(find_position_of("b ="))
    );
}

#[test]
fn no_code_action_for_annotated_local_variable() {
    assert_no_code_actions!(
        ADD_ANNOTATION | ADD_ANNOTATIONS,
        r#"
pub fn main() {
  let typed: Int = 1.2
}
"#,
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn adding_annotations_correctly_prints_type_variables() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn map_result(input, function) {
  case input {
    Ok(value) -> Ok(function(value))
    Error(error) -> Error(error)
  }
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn add_multiple_annotations() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub const my_constant = 20

pub fn add_my_constant(value) {
  let result = value + my_constant
  result
}
"#,
        find_position_of("pub const").select_until(find_position_of("}"))
    );
}

#[test]
fn different_annotations_create_compatible_type_variables() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn do_generic_things(a, b) {
  let a_value = a
  let b_value = b
  let other_value = a_value
}
"#,
        find_position_of("let a_value").select_until(find_position_of("}"))
    );
}

#[test]
fn adding_annotations_prints_type_variable_names() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        r#"
pub fn do_generic_things(a: type_a, b: type_b) {
  let a_value = a
  let b_value = b
  let other_value = a_value
}
"#,
        find_position_of("let a_value").select_until(find_position_of("}"))
    );
}

#[test]
fn adding_annotations_prints_contextual_types() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub type IntAlias = Int

pub fn main() {
  let value = 20
}
"#,
        find_position_of("let").select_until(find_position_of("value"))
    );
}

#[test]
fn adding_annotations_prints_contextual_types2() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
pub type Result

pub fn main() {
  let value = Ok(12)
}
"#,
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn adding_annotations_prints_contextual_types3() {
    let src = r#"
import wibble

pub fn main() {
  let value = wibble.Wibble
}
"#;

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src).add_hex_module("wibble", "pub type Wibble { Wibble }"),
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn add_annotation_triggers_on_function_curly_brace() {
    assert_code_action!(
        ADD_ANNOTATION,
        "pub fn main() { 1 }",
        find_position_of("{").to_selection(),
    );
}

#[test]
fn add_annotation_triggers_on_empty_space_before_function_curly_brace() {
    assert_code_action!(
        ADD_ANNOTATION,
        "pub fn main() { 1 }",
        find_position_of(" ").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn adding_annotations_prints_contextual_types4() {
    let src = r#"
import wibble as wobble

pub fn main() {
  let value = wobble.Wibble
}
"#;

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src).add_hex_module("wibble", "pub type Wibble { Wibble }"),
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
fn adding_annotations_prints_contextual_types5() {
    let src = r#"
import wibble.{type Wibble as Wobble}

pub fn main() {
  let value = wibble.Wibble
}
"#;

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src).add_hex_module("wibble", "pub type Wibble { Wibble }"),
        find_position_of("let").select_until(find_position_of("="))
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/3789
fn no_code_actions_to_add_annotations_for_pipe() {
    assert_no_code_actions!(
        ADD_ANNOTATION | ADD_ANNOTATIONS,
        r#"
fn do_something(a: Int) { a }

pub fn main() {
  10 |> do_something
}
"#,
        find_position_of("10").select_until(find_position_of("|>"))
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/3789#issuecomment-2455805734
fn add_correct_type_annotation_for_non_variable_use() {
    assert_code_action!(
        ADD_ANNOTATION,
        r#"
fn usable(f) {
  f(#(1, 2))
}

pub fn main() {
  use #(a, b) <- usable
  a + b
}
"#,
        find_position_of("use").select_until(find_position_of("b)"))
    );
}

#[test]
fn test_qualified_to_unqualified_import_basic_with_argument() {
    let src = r#"
import option

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_basic_record_without_argument() {
    let src = r#"
import wobble

pub fn main() {
  wobble.Wibble
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src).add_hex_module("wobble", "pub type Wobble { Wibble }"),
        find_position_of(".W").select_until(find_position_of("ibble"))
    );
}

#[test]
fn test_qualified_to_unqualified_import_custom_type_record_declaration() {
    let src = r#"
import wobble

pub type Wibble {
  Wibble(wibble: wobble.Wobble)
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wobble",
        TestProject::for_source(src).add_hex_module("wobble", "pub type Wobble { Wibble }"),
        find_position_of(".").select_until(find_position_of("Wobble"))
    );
}

#[test]
fn test_qualified_to_unqualified_import_basic_type_without_argument() {
    let src = r#"
import wobble

pub fn identity(x: wobble.Wobble) -> wobble.Wobble {
    x
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wobble",
        TestProject::for_source(src).add_hex_module("wobble", "pub type Wobble { Wibble }"),
        find_position_of(".").select_until(find_position_of("Wobble"))
    );
}

#[test]
fn test_qualified_to_unqualified_record_value_constructor_module_name() {
    let src = r#"
import option

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("option").nth_occurrence(2).to_selection()
    );
}

#[test]
fn test_qualified_to_unqualified_import_basic_multiple() {
    let src = r#"
import option

pub fn main() {
  option.Some(1)
  option.Some(1)
  todo
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_when_unqualified_exists() {
    let src = r#"
import option.{Some}

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_with_comma() {
    let src = r#"
import option.{None, }

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_with_comma_pos_not_end() {
    let src = r#"
import option.{None,   } as opt

pub fn main() {
  opt.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify opt.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_different_constructors() {
    let src = r#"
import option

pub fn main() {
  option.Some(1)
  option.None
}"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_no_action_when_already_unqualified() {
    let src = r#"
import option.{Some, None}

pub fn main() {
  Some(1)
  Some(1)
  todo
}
"#;
    let title = "Unqualify option.Some";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some(").select_until(find_position_of("1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_with_alias() {
    let src = r#"
import option as opt

pub fn main() {
  opt.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify opt.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_with_alias_multiple() {
    let src = r#"
import option as opt

pub fn main() {
  opt.Some(1)
  opt.Some(1)
}

pub fn identity(x: opt.Option(Int)) -> opt.Option(Int) {
    opt.Some(1)
    x
}
"#;
    assert_code_action!(
        "Unqualify opt.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_multiple_imports() {
    let src = r#"
import option
import wobble

pub fn main() {
  option.Some(2)
  wobble.Wibble(1)
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("wobble", "pub type Wobble { Wibble(Int)} "),
        find_position_of(".Wibble").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_case_with_argument() {
    let src = r#"
import option

pub fn main(x) {
  case option.Some(1) {
    option.Some(value) -> value
    option.None -> 0
  }
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some(").select_until(find_position_of("(1)"))
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_case_without_argument() {
    let src = r#"
import wobble

pub fn main() {
  case wobble.Wibble {
    wobble.Wibble -> 1
    wobble.Wubble(1) -> 2
  }
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src)
            .add_hex_module("wobble", "pub type Wobble { Wibble Wubble(Int) }"),
        find_position_of(".W").select_until(find_position_of("ibble"))
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_pattern() {
    let src = r#"
import option

pub fn main() -> Int {
  case option.Some(1) {
    option.Some(value) -> value
    option.None -> 0
  }
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some(va").select_until(find_position_of("lue)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_pattern_without_argument() {
    let src = r#"
import wobble

pub fn main() {
  case wobble.Wibble {
    wobble.Wibble -> 1
    wobble.Wubble(1) -> 2
  }
  let wob = wobble.Wibble
  todo
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src)
            .add_hex_module("wobble", "pub type Wobble { Wibble Wubble(Int) }"),
        find_position_of("wobble.W").select_until(find_position_of("ibble"))
    );
}

#[test]
fn test_qualified_to_unqualified_import_type() {
    let src = r#"
import option

pub fn main(x) -> option.Option(Int) {
    option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Option").select_until(find_position_of("(Int)")),
    );
}

#[test]
fn test_qualified_to_unqualified_only_triggers_within_qualified_value() {
    let src = r#"
import option

pub fn main(x) -> option.Option(Int) {
    option.Some(1)
}
// end
"#;
    assert_no_code_actions!(
        "Unqualify option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("import").select_until(find_position_of("// end")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_nested_type_outer() {
    let src = r#"
import option
import wobble
pub fn main(x) -> option.Option(wobble.Wibble) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("wobble", "pub type Wibble { Wobble(Int) }"),
        find_position_of(".O").select_until(find_position_of("ption(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_nested_constructor_outer() {
    let src = r#"
import option
import wobble
pub fn main(x) -> option.Option(wobble.Wibble) {
    option.Some(wobble.Wobble(1))
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("wobble", "pub type Wibble { Wobble(Int) }"),
        find_position_of(".S").select_until(find_position_of("ome(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_nested_constructor_inner() {
    let src = r#"
import option
import wobble

pub fn main(x) -> option.Option(wobble.Wibble) {
    option.Some(wobble.Wobble(1))
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wobble",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("wobble", "pub type Wibble { Wobble(Int) }"),
        find_position_of(".Wobble").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_nested_type_inner() {
    let src = r#"
import option
import wobble

pub fn main(x) -> option.Option(wobble.Wibble) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("wobble", "pub type Wibble { Wobble(Int) }"),
        find_position_of("wobble.").select_until(find_position_of("Wibble")),
    );
}

#[test]
fn test_qualified_to_unqualified_aliased_type() {
    let src = r#"
import wobble

pub fn main(x) -> wobble.Wibble(a) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src).add_hex_module("wobble", "pub type Wibble(a) = List(a)"),
        find_position_of("wobble.").select_until(find_position_of("Wibble")),
    );
}

#[test]
fn test_qualified_to_unqualified_aliased_type_with_multiple_imports() {
    let src = r#"
import other/wobble as other
import wibble/wobble

pub fn main(x) -> wobble.Wibble(a) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify wobble.Wibble",
        TestProject::for_source(src)
            .add_hex_module("wibble/wobble", "pub type Wibble(a) = List(a)")
            .add_hex_module("other/wobble", "pub type Wibble(a) = List(a)"),
        find_position_of("wobble.").select_until(find_position_of("Wibble")),
    );
}

#[test]
fn test_qualified_aliased_to_unqualified_aliased_type() {
    let src = r#"
import wobble as wob

pub fn main(x) -> wob.Wibble(a) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify wob.Wibble",
        TestProject::for_source(src).add_hex_module("wobble", "pub type Wibble(a) = List(a)"),
        find_position_of("wob.").select_until(find_position_of("Wibble")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_below_constructor() {
    let src = r#"

pub fn main() {
  option.Some(1)
}

import option
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_between_constructors() {
    let src = r#"

pub fn main() {
  option.Some(1)
}

import option

pub fn identity(x: option.Option(Int)) -> option.Option(Int) {
    option.Some(1)
    x
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_multiple_line() {
    let src = r#"
import option.{
    type Option,
    None,
}

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_multiple_line_bad_format_with_trailing_comma() {
    let src = r#"
import option.{type Option,
    None,

}

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_multiple_line_bad_format_multiple_whitespace() {
    let src = r#"
import option.{    }

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}
#[test]
fn test_qualified_to_unqualified_import_multiple_line_bad_format_without_trailing_comma() {
    let src = r#"
import option.{type Option,
    None

}

pub fn main() {
  option.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}
#[test]
fn test_qualified_to_unqualified_import_multiple_line_aliased() {
    let src = r#"
import option.{
    type Option,
    None} as opt

pub fn main() {
  opt.Some(1)
}
"#;
    assert_code_action!(
        "Unqualify opt.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of(".Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_list_and_tuple() {
    let src = r#"
import option

pub fn main() {
    let list = [option.Some(1), option.None]
    let tuple = #(option.Some(2), option.None)
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("option.Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_multiple_generic_type() {
    let src = r#"
import result

pub fn main() -> result.Result(Int, String) {
    result.Ok(1)
}
"#;
    assert_code_action!(
        "Unqualify result.Result",
        TestProject::for_source(src)
            .add_hex_module("result", "pub type Result(a, e) { Ok(a) Error(e) }"),
        find_position_of(".Result").select_until(find_position_of("(Int")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_constructor_as_argument() {
    let src = r#"
import option

pub fn main() {
    option.map(option.Some(1), fn(x) { x + 1 })
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src).add_hex_module(
            "option",
            "
            pub type Option(v) { Some(v) None }
            pub fn map(a, f) { todo }
            "
        ),
        find_position_of("option.Some").select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_constructor_different_module_same_type_inner() {
    let src = r#"
import option
import opt

pub fn main() -> option.Option(opt.Option(Int)) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify opt.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.Option").select_until(find_position_of("(Int)")),
    );
}
#[test]
fn test_qualified_to_unqualified_import_constructor_different_module_same_type_outer() {
    let src = r#"
import option
import opt

pub fn main() -> option.Option(opt.Option(Int)) {
    todo
}
"#;
    assert_code_action!(
        "Unqualify option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("option.").select_until(find_position_of("Option(")),
    );
}
#[test]
fn test_qualified_to_unqualified_import_constructor_different_module_same_name_inner() {
    let src = r#"
import option
import opt

pub fn main() {
    option.Some(opt.Some(1))
    todo
}
"#;
    assert_code_action!(
        "Unqualify opt.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.Some").select_until(find_position_of("(1)")),
    );
}
#[test]
fn test_qualified_to_unqualified_import_constructor_different_module_same_name_outer() {
    let src = r#"
import option
import opt

pub fn main() {
    option.Some(opt.Some(1))
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("option.").select_until(find_position_of("Some(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_constructor_complex_pattern() {
    let src = r#"
import option

pub fn main() {
    case [option.Some(1), option.None] {
        [option.None, ..] -> todo
        [option.Some(_), ..] -> todo
        _ -> todo
    }
    case option.Some(1), option.Some(2) {
        option.None, option.Some(_) -> todo
        option.Some(_), option.Some(val) -> todo
        _ -> todo
    }
}
"#;
    assert_code_action!(
        "Unqualify option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("option.").select_until(find_position_of("Some(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_constructor_constructor_name_exists() {
    let src = r#"
import option.{Some}
import opt

pub fn main() -> option.Option(opt.Option(Int)) {
    Some(opt.Some(1))
}
"#;
    let title = "Unqualify opt.Some";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.").select_until(find_position_of(".Some(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_constructor_constructor_name_exists_below() {
    let src = r#"
import opt

pub fn main() -> option.Option(opt.Option(Int)) {
    Some(opt.Some(1))
}
import option.{Some}
"#;
    let title = "Unqualify opt.Some";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.").select_until(find_position_of(".Some(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_type_constructor_constructor_name_exists() {
    let src = r#"
import option.{type Option}
import opt

pub fn main() -> Option(opt.Option(Int)) {
    option.Some(opt.Some(1))
}
"#;
    let title = "Unqualify opt.Option";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.").select_until(find_position_of(".Option(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_type_constructor_constructor_name_exists_below() {
    let src = r#"
import opt

pub fn main() -> Option(opt.Option(Int)) {
    option.Some(opt.Some(1))
}
import option.{type Option}
"#;
    let title = "Unqualify opt.Option";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }")
            .add_hex_module("opt", "pub type Option(v) { Some(v) None }"),
        find_position_of("opt.").select_until(find_position_of(".Option(")),
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_constant_var() {
    let src = r#"
import option

const none = option.None
"#;
    let title = "Unqualify option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_constant_record() {
    let src = r#"
import option

const some = option.Some(1)
"#;
    let title = "Unqualify option.Some";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some").to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_in_nested_constant() {
    let src = r#"
import option

type Result(a) {
  Result(expected: a, actual: option.Option(a))
}

const zero = Result(0, option.None)
"#;
    let title = "Unqualify option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_constant_multiple_occurrences() {
    let src = r#"
import option

const a = option.None
const b = option.Some(option.None)
"#;
    let title = "Unqualify option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").nth_occurrence(1).to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_not_offered_for_function_in_constant() {
    let src = r#"
import list

const mapper = list.map
"#;

    let title = "Unqualify list.map";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module("list", "pub fn map(list, f) { todo }"),
        find_position_of("list.map").to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_not_offered_for_module_constant_in_constant() {
    let src = r#"
import mymath

const x = mymath.pi
"#;

    let title = "Unqualify mymath.pi";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module("mymath", "pub const pi = 3.14159"),
        find_position_of("pi").to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_from_constant_also_updates_functions() {
    let src = r#"
import option

const default = option.None

pub fn get_or_default(value: a) {
  case value {
    option.Some(x) -> x
    option.None -> value
  }
}
"#;
    let title = "Unqualify option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").nth_occurrence(1).to_selection(),
    );
}

#[test]
fn test_qualified_to_unqualified_import_from_function_also_updates_constants() {
    let src = r#"
import option

const default = option.None

pub fn get_or_default(value: a) {
  case value {
    option.Some(x) -> x
    option.None -> value
  }
}
"#;
    let title = "Unqualify option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_function() {
    let src = r#"
import list.{map}

pub fn main() {
    let identity = map([1, 2, 3], fn(x) { x })
    let double = map([1, 2, 3], fn(x) { x * 2 })
}
"#;
    assert_code_action!(
        "Qualify map as list.map",
        TestProject::for_source(src).add_hex_module("list", "pub fn map(list, f) { todo }"),
        find_position_of("map").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_only_triggers_when_within_an_expression() {
    let src = r#"
import list.{map}

pub fn main() {
    let identity = map([1, 2, 3], fn(x) { x })
    let double = map([1, 2, 3], fn(x) { x * 2 })
}
// end
"#;
    assert_no_code_actions!(
        "Qualify map as list.map",
        TestProject::for_source(src).add_hex_module("list", "pub fn map(list, f) { todo }"),
        find_position_of("import").select_until(find_position_of("// end")),
    );
}

#[test]
fn test_unqualified_to_qualified_import_constant() {
    let src = r#"
import mymath.{pi}

pub fn circle_area(radius: Float) -> Float {
    pi *. radius *. radius
}

pub fn circle_circumference(radius: Float) -> Float {
    2. *. pi *. radius
}
"#;
    assert_code_action!(
        "Qualify pi as mymath.pi",
        TestProject::for_source(src).add_hex_module("mymath", "pub const pi = 3.14159"),
        find_position_of("pi").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_record_constructor() {
    let src = r#"
import user.{type User, User}

pub fn create_user(name: String) -> User {
    User(name: name, id: 1)
}
"#;
    assert_code_action!(
        "Qualify User as user.User",
        TestProject::for_source(src)
            .add_hex_module("user", "pub type User { User(name: String, id: Int) }"),
        find_position_of("User")
            .nth_occurrence(4)
            .under_char('s')
            .to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_after_constructor() {
    let src = r#"
pub fn create_user(name: String) -> User {
    User(name: name, id: 1)
}

import user.{type User, User}
"#;
    assert_code_action!(
        "Qualify User as user.User",
        TestProject::for_source(src)
            .add_hex_module("user", "pub type User { User(name: String, id: Int) }"),
        find_position_of("User").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_between_constructors() {
    let src = r#"
pub fn create_user(name: String) -> User {
    User(name: name, id: 1)
}

import user.{type User, User}

pub fn user_list(users: List(User)) -> List(String) {
    [User(name: "John", id: 1),
    User(name: "Jane", id: 2)]
}

"#;
    assert_code_action!(
        "Qualify User as user.User",
        TestProject::for_source(src)
            .add_hex_module("user", "pub type User { User(name: String, id: Int) }"),
        find_position_of("User").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_multiple_occurrences() {
    let src = r#"
import list.{map, filter}

pub fn process_list(items: List(Int)) -> List(Int) {
    items
    |> map(fn(x) { x + 1 })
    |> map(fn(x) { x * 2 })
}
"#;
    assert_code_action!(
        "Qualify map as list.map",
        TestProject::for_source(src).add_hex_module(
            "list",
            "pub fn map(list: List(a), with fun: fn(a) -> b) -> List(b) { todo }"
        ),
        find_position_of("map").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_in_pattern_matching() {
    let src = r#"
import result.{type Result, Ok, Error}

pub fn process_result(res: Result(Int, String)) -> Int {
    case res {
        Ok(value) -> value
        Error(_) -> 0
    }
}
"#;
    assert_code_action!(
        "Qualify Ok as result.Ok",
        TestProject::for_source(src)
            .add_hex_module("result", "pub type Result(a, e) { Ok(a) Error(e) }"),
        find_position_of("Ok").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_type_annotation() {
    let src = r#"
import option.{type Option, Some}

pub fn maybe_increment(x: Option(Int)) -> Option(Int) {
    case x {
        Some(value) -> Some(value + 1)
        _ -> x
    }
}
"#;
    assert_code_action!(
        "Qualify Option as option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("Opt")
            .nth_occurrence(2)
            .select_until(find_position_of("ion").nth_occurrence(3)),
    );
}

#[test]
fn test_unqualified_to_qualified_import_nested_function_call() {
    let src = r#"
import list.{map, flatten}
import operation.{double}

pub fn process_names(names: List(List(Int))) -> List(Int) {
    names
    |> flatten
    |> map(double)
}
"#;
    assert_code_action!(
        "Qualify double as operation.double",
        TestProject::for_source(src)
            .add_hex_module(
                "list",
                "pub fn map(list: List(a), with fun: fn(a) -> b) -> List(b) { todo }
pub fn flatten(lists: List(List(a))) -> List(a) { todo }"
            )
            .add_hex_module("operation", "pub fn double(s: Int) -> Int { todo }"),
        find_position_of("dou")
            .nth_occurrence(2)
            .select_until(find_position_of("ble").nth_occurrence(2)),
    );
}

#[test]
fn test_unqualified_to_qualified_import_with_alias() {
    let src = r#"
import list.{map as transform}

pub fn double_list(items: List(Int)) -> List(Int) {
    transform(items, fn(x) { x * 2 })
}
"#;
    assert_code_action!(
        "Qualify transform as list.map",
        TestProject::for_source(src).add_hex_module(
            "list",
            "pub fn map(list: List(a), with fun: fn(a) -> b) -> List(b) { todo }"
        ),
        find_position_of("transform")
            .nth_occurrence(2)
            .to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_with_alias_and_module_alias() {
    let src = r#"
import list.{map as transform} as lst

pub fn double_list(items: List(Int)) -> List(Int) {
    transform(items, fn(x) { x * 2 })
}
"#;
    assert_code_action!(
        "Qualify transform as lst.map",
        TestProject::for_source(src).add_hex_module(
            "list",
            "pub fn map(list: List(a), with fun: fn(a) -> b) -> List(b) { todo }"
        ),
        find_position_of("transform")
            .nth_occurrence(2)
            .to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_import_discarded() {
    let src = r#"
import list.{map as transform} as _

pub fn double_list(items: List(Int)) -> List(Int) {
    transform(items, fn(x) { x * 2 })
}
"#;
    let title = "Qualify transform as list.map";
    assert_no_code_actions!(
        title,
        TestProject::for_source(src).add_hex_module(
            "list",
            "pub fn map(list: List(a), with fun: fn(a) -> b) -> List(b) { todo }"
        ),
        find_position_of("transform")
            .nth_occurrence(2)
            .to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_bad_formatted_type_constructor() {
    let src = r#"
import option.{type    Option, Some}

pub fn maybe_increment(x: Option(Int)) -> Option(Int) {
    case x {
        Some(value) -> Some(value + 1)
        _ -> x
    }
}
"#;
    assert_code_action!(
        "Qualify Option as option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("Opt")
            .nth_occurrence(2)
            .select_until(find_position_of("ion").nth_occurrence(3)),
    );
}

#[test]
fn test_unqualified_to_qualified_import_bad_formatted_type_constructor_with_alias() {
    let src = r#"
import option.{type    Option    as Maybe, Some}

pub fn maybe_increment(x: Maybe(Int)) -> Maybe(Int) {
    case x {
        Some(value) -> Some(value + 1)
        _ -> x
    }
}
"#;
    assert_code_action!(
        "Qualify Maybe as option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("May")
            .nth_occurrence(2)
            .select_until(find_position_of("be").nth_occurrence(3)),
    );
}

#[test]
fn test_unqualified_to_qualified_import_bad_formatted_comma() {
    let src = r#"
import option.{type    Option    , Some}

pub fn maybe_increment(x: Option(Int)) -> Option(Int) {
    case x {
        Some(value) -> Some(value + 1)
        _ -> x
    }
}
"#;
    assert_code_action!(
        "Qualify Option as option.Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("Opt")
            .nth_occurrence(2)
            .select_until(find_position_of("ion").nth_occurrence(3)),
    );
}

#[test]
fn test_unqualified_to_qualified_import_in_list_and_tuple() {
    let src = r#"
import option.{Some}

pub fn main() {
    let list = [Some(1), option.None]
    let tuple = #(Some(2), option.None)
}
"#;
    assert_code_action!(
        "Qualify Some as option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some(1)").select_until(find_position_of("Some(1)").under_char('e')),
    );
}
#[test]
fn test_unqualified_to_qualified_import_constructor_complex_pattern() {
    let src = r#"
import option.{None, Some}

pub fn main() {
    case [Some(1), None] {
        [None, ..] -> todo
        [Some(_), ..] -> todo
        _ -> todo
    }
    case Some(1), Some(2) {
        None, Some(_) -> todo
        Some(_), Some(val) -> todo
        _ -> todo
    }
}
"#;
    assert_code_action!(
        "Qualify Some as option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some(1)").select_until(find_position_of("Some(1)").under_char('e')),
    );
}

#[test]
fn test_unqualified_to_qualified_import_multiple_line_aliased() {
    let src = r#"
import option.{
    type Option,
    None,
    Some
} as opt

pub fn main() {
  Some(1)
}
"#;
    assert_code_action!(
        "Qualify Some as opt.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some")
            .nth_occurrence(2)
            .select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_unqualified_to_qualified_import_multiple_line_bad_format_without_trailing_comma() {
    let src = r#"
import option.{type Option,
    Some

}

pub fn main() {
  Some(1)
}
"#;
    assert_code_action!(
        "Qualify Some as option.Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some")
            .nth_occurrence(2)
            .select_until(find_position_of("(1)")),
    );
}

#[test]
fn test_unqualified_to_qualified_import_variable_shadowing() {
    let src = r#"

import wibble.{wobble}

pub fn example() {
  echo wobble

  let wobble = 1

  echo wobble

  let _ = fn(wobble) {
    echo wobble
  }

  todo
}
"#;

    assert_code_action!(
        "Qualify wobble as wibble.wobble",
        TestProject::for_source(src).add_hex_module("wibble", "pub fn wobble() { todo }"),
        find_position_of("wob")
            .nth_occurrence(2)
            .select_until(find_position_of("ble").nth_occurrence(3))
    );
}

#[test]
fn test_unqualified_to_qualified_import_in_constant_var() {
    let src = r#"
import option.{None}

const none = None
"#;
    let title = "Qualify None as option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_import_in_constant_record() {
    let src = r#"
import option.{Some}

const some = Some(1)
"#;
    let title = "Qualify Some as option.Some";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("Some").nth_occurrence(2).to_selection()
    );
}

#[test]
fn test_unqualified_to_qualified_import_in_nested_constant() {
    let src = r#"
import option.{type Option, None}

type Result(a) {
  Result(expected: a, actual: Option(a))
}

const zero = Result(0, None)
"#;
    let title = "Qualify None as option.None";
    assert_code_action!(
        title,
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(v) { Some(v) None }"),
        find_position_of("None").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn test_unqualified_to_qualified_value_import_hovering_import() {
    let src = "import option.{type Option, Some}

pub fn go() -> Option(Int) {
  Some(1)
}";
    assert_code_action!(
        "Remove unqualified import of Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("Some").to_selection()
    );
}

#[test]
fn test_unqualified_to_qualified_type_import_hovering_import() {
    let src = "import option.{type Option, None}

pub fn go() -> Option(a) {
  None
}";
    assert_code_action!(
        "Remove unqualified import of Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("type Option").to_selection()
    );
}

#[test]
fn test_unqualified_to_qualified_unused_value_import_hovering_import() {
    let src = "import option.{Some}";
    assert_code_action!(
        "Remove unqualified import of Some",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("Some").to_selection()
    );
}

#[test]
fn test_unqualified_to_qualified_unused_type_import_hovering_import() {
    let src = "import option.{type Option}";
    assert_code_action!(
        "Remove unqualified import of Option",
        TestProject::for_source(src)
            .add_hex_module("option", "pub type Option(a) { Some(a) None }"),
        find_position_of("type Option").to_selection()
    );
}

/* TODO: implement qualified unused location
#[test]
fn test_remove_unused_qualified_action() {
    let code = "
// test
import map.{Map, delete}
";
    let expected = "
// test

";
    assert_eq!(remove_unused_action(code), expected.to_string())
}

#[test]
fn test_remove_unused_qualified_partial_action() {
    let code = "
// test
import result.{is_ok, is_err}

pub fn main() {
  is_ok
}
";
    let expected = "
// test
import result.{is_ok}

pub fn main() {
  is_ok
}
";
    assert_eq!(remove_unused_action(code), expected.to_string())
}

#[test]
fn test_remove_unused_qualified_partial2_action() {
    let code = "
// test
import result.{all, is_ok, is_err}

pub fn main() {
  is_ok
}
";
    let expected = "
// test
import result.{ is_ok}

pub fn main() {
  is_ok
}
";
    assert_eq!(remove_unused_action(code), expected.to_string())
}

#[test]
fn test_remove_unused_qualified_partial3_action() {
    let code = "
// test
import result.{all, is_ok, is_err} as res

pub fn main() {
  is_ok
}
";
    let expected = "
// test
import result.{ is_ok} as res

pub fn main() {
  is_ok
}
";
    assert_eq!(remove_unused_action(code), expected.to_string())
}
*/

#[test]
fn convert_from_use_expression_with_no_parens() {
    let src = r#"
pub fn main() {
  use <- wibble
  todo
  todo
}

fn wibble(f) {
    f()
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_expression_with_empty_parens() {
    let src = r#"
pub fn main() {
  use <- wibble()
  todo
  todo
}

fn wibble(f) {
    f()
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").to_selection(),
    );
}

#[test]
fn convert_from_use_expression_with_parens_and_other_args() {
    let src = r#"
pub fn main() {
  use <- wibble(1, 2)
  todo
  todo
}

fn wibble(n, m, f) {
    f()
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("wibble").select_until(find_position_of("1")),
    );
}

#[test]
fn convert_from_use_expression_with_single_pattern() {
    let src = r#"
pub fn main() {
  use a <- wibble(1, 2)
  todo
  todo
}

fn wibble(n, m, f) {
    f(1)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("a <-").to_selection(),
    );
}

#[test]
fn convert_from_use_expression_with_multiple_patterns() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(1, 2)
  todo
  todo
}

fn wibble(n, m, f) {
    f(1, 2)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("wibble").to_selection(),
    );
}

#[test]
fn desugar_nested_use_expressions_picks_inner_under_cursor() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(1, 2)
  use a, b <- wibble(a, b)
  todo
}

fn wibble(n, m, f) {
    f(1, 2)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").nth_occurrence(2).to_selection(),
    );
}

#[test]
fn convert_from_use_only_triggers_on_the_use_line() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(1, 2)
  todo
}

fn wibble(n, m, f) {
    f(1, 2)
}
"#;
    assert_no_code_actions!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("todo").to_selection(),
    );
}

#[test]
fn desugar_nested_use_expressions_picks_inner_under_cursor_2() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(1, 2)
  use a, b <- wibble(a, b)
  todo
}

fn wibble(n, m, f) {
    f(1, 2)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_expression_with_type_annotations() {
    let src = r#"
pub fn main() {
  use a: Int, b: Int <- wibble(1, 2)
  todo
}

fn wibble(n, m, f) {
    f(1, 2)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_expression_doesnt_work_with_complex_patterns() {
    let src = r#"
pub fn main() {
  use #(a, b), 1 <- wibble(1, 2)
  todo
}

fn wibble(n, m, f) {
    f(todo, todo)
}
"#;
    assert_no_code_actions!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_with_labels() {
    let src = r#"
pub fn main() {
  use a <- wibble(one: 1, two: 2)
  todo
}

fn wibble(one _, two _, three f) {
    f(1)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").to_selection(),
    );
}

#[test]
fn convert_from_use_with_labels_2() {
    let src = r#"
pub fn main() {
  use a <- wibble(1, two: 2)
  todo
}

fn wibble(one _, two _, three f) {
    f(1)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").to_selection(),
    );
}

#[test]
fn convert_from_use_with_labels_3() {
    let src = r#"
pub fn main() {
  use a <- wibble(1, three: 3)
  todo
}

fn wibble(one _, two f, three _) {
    f(1)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").to_selection(),
    );
}

#[test]
fn convert_from_use_with_labels_4() {
    let src = r#"
pub fn main() {
  use a <- wibble(two: 2, three: 3)
  todo
}

fn wibble(one f, two _, three _) {
    f(1)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("use").to_selection(),
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/4149
fn convert_from_use_with_trailing_comma() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(1, 2,)
  todo
}

fn wibble(n, m, f) {
    f(todo, todo)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_with_trailing_comma_2() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(
    1,
    2,
  )
  todo
}

fn wibble(n, m, f) {
    f(todo, todo)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_with_trailing_comma_and_label() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(
    1,
    wibble: 2,
  )
  todo
}

fn wibble(n, wibble m, wobble f) {
    f(todo, todo)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn convert_from_use_multiline_with_no_trailing_comma() {
    let src = r#"
pub fn main() {
  use a, b <- wibble(
    1,
    2
  )
  todo
}

fn wibble(n, m, f) {
    f(todo, todo)
}
"#;
    assert_code_action!(
        CONVERT_FROM_USE,
        TestProject::for_source(src),
        find_position_of("<-").select_until(find_position_of("wibble")),
    );
}

#[test]
fn turn_call_into_use_with_single_line_body() {
    let src = r#"
pub fn main() {
  wibble(fn(a, b) { todo })
}

fn wibble(f) {
  f(todo, todo)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("wibble").to_selection(),
    );
}

#[test]
fn turn_call_into_use_with_fn_with_no_args() {
    let src = r#"
pub fn main() {
  wibble(fn() { todo })
}

fn wibble(f) {
  f()
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("wibble").to_selection(),
    );
}

#[test]
fn turn_call_with_multiple_arguments_into_use() {
    let src = r#"
pub fn main() {
  wibble(1, 2, fn(a) { todo })
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("todo").to_selection(),
    );
}

#[test]
fn turn_call_with_multiline_fn_into_use() {
    let src = r#"
pub fn main() {
  wibble(1, 2, fn(a) {
    todo
    case todo {
      _ -> todo
    }
  })
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("1, 2").select_until(find_position_of("fn(a)")),
    );
}

#[test]
fn turn_call_with_fn_with_type_annotations_into_use() {
    let src = r#"
pub fn main() {
  wibble(1, 2, fn(a: Int) {
    todo
  })
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("wibble").select_until(find_position_of("a: ")),
    );
}

#[test]
fn turn_call_into_use_only_works_on_last_call_in_a_block() {
    let src = r#"
pub fn main() {
  wibble(10, 20, fn(a) { todo })
  wibble(1, 2, fn(a) { todo })
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_no_code_actions!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("10").to_selection(),
    );
}

#[test]
fn turn_call_into_use_only_works_on_last_call_in_a_block_2() {
    let src = r#"
pub fn main() {
  {
    wibble(10, 20, fn(a) { todo })
    wibble(1, 2, fn(a) { todo })
  }
  Nil
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_no_code_actions!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("10").to_selection(),
    );
}

#[test]
fn turn_call_into_use_with_last_function_in_a_block() {
    let src = r#"
pub fn main() {
  {
    wibble(10, 20, fn(a) { todo })
    wibble(1, 11, fn(a) { todo })
  }
  Nil
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("wibble(1,").select_until(find_position_of("11")),
    );
}

#[test]
fn turn_call_into_use_starts_from_innermost_function() {
    let src = r#"
pub fn main() {
  wibble(10, 20, fn(a) {
    wibble(30, 40, fn(b) {
      a + b
    })
  })
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("30").select_until(find_position_of("40")),
    );
}

#[test]
fn turn_call_into_use_with_another_use_in_the_way() {
    let src = r#"
pub fn main() {
  wibble(10, 20, fn(a) {
    use b <- wibble(30, 40)
    a + b
  })
}

fn wibble(m, n, f) {
  f(1)
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src),
        find_position_of("use").to_selection(),
    );
}

#[test]
fn turn_call_into_use_with_module_function() {
    let src = r#"
import other
pub fn main() {
  other.wibble(10, 20, fn(a) {
    todo
    a + b
  })
}
"#;
    assert_code_action!(
        CONVERT_TO_USE,
        TestProject::for_source(src).add_module("other", "pub fn wibble(n, m, f) { todo }"),
        find_position_of("wibble").to_selection(),
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/4498
fn turn_call_into_use_with_out_of_order_arguments() {
    assert_code_action!(
        CONVERT_TO_USE,
        r#"
pub fn main() {
  fold(0, over: [], with: fn (a, b) { todo })
}

fn fold(over list: List(a), from acc: acc, with fun: fn(acc, a) -> acc) -> acc {
  todo
}
"#,
        find_position_of("fold").to_selection(),
    );
}

#[test]
fn inexhaustive_let_result_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main(result) {
  let Ok(value) = result
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_to_case_indented() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main(result) {
  {
    let Ok(value) = result
  }
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_to_case_multi_variables() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let [var1, var2, _var3, var4] = [1, 2, 3, 4]
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_to_case_discard() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let [_elem] = [6]
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_to_case_no_variables() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let [] = []
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_alias_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let 10 as ten = 10
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn cursor_must_be_within_let_assignment_to_trigger_action() {
    assert_no_code_actions!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let 10 as ten = 10
}",
        find_position_of("pub").select_until(find_position_of("}")),
    );
}

#[test]
fn inexhaustive_let_tuple_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let #(first, 10, third) = #(5, 10, 15)
}
",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_bit_array_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        "pub fn main() {
  let <<bits1, bits2>> = <<73, 98>>
}",
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_string_prefix_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main() {
  let "_" <> thing = "_Hello"
}"#,
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inexhaustive_let_string_prefix_pattern_alias_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main() {
  let "123" as one_two_three <> rest = "123456"
}"#,
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn inner_inexhaustive_let_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main(result) {
  let [wibble] = {
    let Ok(wobble) = {
      result
    }
    [wobble]
  }
}"#,
        find_position_of("let Ok").select_until(find_position_of(") =")),
    );
}

#[test]
fn outer_inexhaustive_let_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main(result) {
  let [wibble] = {
    let Ok(wobble) = {
      result
    }
    [wobble]
  }
}"#,
        find_position_of("let [").select_until(find_position_of("] =")),
    );
}

#[test]
fn second_sibling_inexhaustive_let_to_case() {
    assert_code_action!(
        CONVERT_TO_CASE,
        r#"pub fn main(a, b) {
  let Ok(x) = a
  let Ok(y) = b
  #(x, y)
}"#,
        find_position_of("let Ok(y)").select_until(find_position_of("= b")),
    );
}

#[test]
fn no_code_action_for_exhaustive_let_to_case() {
    assert_no_code_actions!(
        CONVERT_TO_CASE,
        r#"pub fn first(pair) {
  let #(first, second) = pair
  first
}"#,
        find_position_of("let").select_until(find_position_of("=")),
    );
}

#[test]
fn extract_variable() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  list.map([1, 2, 3], int.add(1, _))
}"#,
        find_position_of("[1").select_until(find_position_of("2"))
    );
}

#[test]
fn extract_can_extract_number_used_as_call_argument() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  wibble(label: 1)
}"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn extract_can_extract_bool_used_as_call_argument() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  wibble(label: True)
}"#,
        find_position_of("True").to_selection()
    );
}

#[test]
fn extract_variable_ignores_names_in_other_branches() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main(x: Result(_, _)) {
  case x {
    Ok(_) -> {
      let int = 1
      int + 2
    }
    Error(_) -> wibble(11)
  }

}"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_ignores_names_in_other_branches_2() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn main(x: Result(_, _)) {
  case x {
    Ok(_) -> {
      let int = 1
      int + 2
    }
    Error(_) -> {
        wibble(11)
    }
  }
}
"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_ignores_names_in_other_blocks() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn main() {
  {
    let int = 1
    int + 2
  }
  wibble(11)
}
"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_ignores_names_in_anonymous_functions() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn main() {
  let fun = fn() {
    let int = 1
    int + 2
  }

  wibble(11)
}
"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_does_not_shadow_names_in_anonymous_function() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn main() {
  let fun = fn() {
    let int = 1
    wibble(11)
  }
  fun()
}
"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_does_not_shadow_name_in_same_branch() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn main(x: Result(_, _)) {
  case x {
    Ok(_) -> {
        let int = 1
        wibble(11)
    }
    Error(_) -> {
        panic
    }
  }
}
"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_does_not_shadow_name_in_same_block() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn main() {
  let result = {
    let int = 1
    wibble(11)
  }
  result
}"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_a_variable() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    let z = 1
    let a = [1, 2, z]
}"#,
        find_position_of("z").nth_occurrence(2).to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_top_level_statement() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  let wibble = 1
}"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_top_level_statement_inside_block() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  let x = {
    let y = "y"
    let w = "w" <> y
    w
  }
}"#,
        find_position_of("y").nth_occurrence(2).to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_top_level_statement_inside_use() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  use x <- try(Ok(1))
  let y = 2
  Ok(y + x)
}
pub fn try(result: Result(a, e), fun: fn(a) -> Result(b, e)) -> Result(b, e) { todo }
",
        find_position_of("2").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_use() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  use x <- try(Ok(1))
  Ok(x)
}
pub fn try(result: Result(a, e), fun: fn(a) -> Result(b, e)) -> Result(b, e) { todo }
",
        find_position_of("use").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_panic() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  let x = 1
  panic
}"#,
        find_position_of("panic").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_echo() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  let x = 1
  echo x
}"#,
        find_position_of("echo").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_record_constructor_in_record_update() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"
pub fn main() {
  Wibble(..todo, a: 1)
}

pub type Wibble { Wibble(a: Int, b: Int) }
"#,
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_assignment() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  let x = 1
}"#,
        find_position_of("x").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_record_variable_in_record_update() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"
type Wibble { Wibble(one: Int, two: Int) }

pub fn main() {
  let wibble = todo
  Wibble(..wibble, one: 1)
}"#,
        find_position_of("wibble").nth_occurrence(2).to_selection()
    );
}

#[test]
fn extract_variable_from_arg_in_pipelined_call() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  let adder = add
  let x = [4, 5, 6] |> map2([1, 2, 3], adder)
  x
}
pub fn map2(list1: List(a), list2: List(b), fun: fn(a, b) -> c) -> List(c) { todo }
pub fn add(a: Int, b: Int) -> Int { todo }
",
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_from_arg_in_pipelined_call_to_capture() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  let adder = add
  let x = adder |> reduce([1, 2, 3], _)
  x
}
pub fn reduce(list: List(a), fun: fn(a, a) -> a) -> Result(a, Nil) { todo }
pub fn add(a: Int, b: Int) -> Int { todo }
",
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_from_arg_in_pipelined_call_of_function_to_capture() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  fn(total, item) { total + item }
  |> fold(with: _, from: 0, over: [1, 2, 3])
}
pub fn fold(over l: List(a), from i: t, with f: fn(t, a) -> t) -> acc { todo }
",
        find_position_of("fold").to_selection()
    );
}

#[test]
fn extract_variable_from_arg_in_nested_function_called_in_pipeline() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  let result =
    [1, 2, 3]
    |> map(add(_, 1))
    |> map(subtract(_, 9))

  result
}
pub fn map(list: List(a), fun: fn(a) -> b) -> List(b) { todo }
pub fn add(a: Int, b: Int) -> Int { todo }
pub fn subtract(a: Int, b: Int) -> Int { todo }
",
        find_position_of("9").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_an_entire_pipeline_step() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  [1, 2, 3]
  |> map(todo)
  |> map(todo)
}

fn map(list, fun) { todo }
",
        find_position_of("map").to_selection()
    );
}

#[test]
fn extract_variable_does_not_extract_the_last_pipeline_step() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    [1, 2, 3]
    |> map(todo)
    |> map(todo)
}

fn map(list, fun) { todo }
"#,
        find_position_of("map").to_selection()
    );
}

#[test]
fn extract_variable_2() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  map([1, 2, 3], add(1, _))
}
pub fn add(n, m) { todo }
pub fn map(l, f) { todo }
",
        find_position_of("add").to_selection()
    );
}

#[test]
fn extract_variable_from_capture_arguments() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  int.add(1, _)
}"#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn extract_variable_from_capture_arguments_2() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  int.add(11, _)
}"#,
        find_position_of("11").to_selection()
    );
}

#[test]
fn extract_variable_3() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  list.map([1, 2, 3], todo, todo)
}"#,
        find_position_of("todo")
            .nth_occurrence(2)
            .select_until(find_position_of("todo)").under_last_char())
    );
}

#[test]
fn extract_variable_inside_multiline_function_call() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  list.map(
    [1, 2, 3],
    int.add(1, _),
  )
}"#,
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_in_case_branch() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    case wibble {
      _ -> [1, 2, 3]
    }
}"#,
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_in_multiline_case_subject_branch() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    case
        list.map(
          [1, 2, 3],
          int.add(1, _)
        )
    {
      _ -> todo
    }
}"#,
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_in_case_branch_using_var() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  case todo {
    Ok(value) -> 2 * value + 1
    Error(_) -> panic
  }
}"#,
        find_position_of("2").select_until(find_position_of("value").nth_occurrence(2))
    );
}

#[test]
fn extract_variable_in_case_branch_from_second_arg() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  case todo {
    Ok(_) -> #(Ok(1), Error("s"))
    Error(_) -> panic
  }
}"#,
        find_position_of("E").to_selection()
    );
}

#[test]
fn extract_variable_in_use() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    use <- wibble([1, 2, 3])
    todo
}"#,
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_inside_use_body() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    use <- wibble(todo)
    list.map([1, 2, 3], int.add(1, _))
    todo
}"#,
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_in_multiline_use() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    use <- wibble(
        [1, 2, 3]
    )
    todo
}"#,
        find_position_of("[1").to_selection()
    );
}

#[test]
fn extract_variable_after_nested_anonymous_function() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    let f = fn() {
        let x = 1 + 2
        let ff = fn() {
            let y = x + 3
            let z = y + x
            z
        }
        let z = x * 4
        z
    }
    let y = 5 + 6
    f()
}"#,
        find_position_of("6").to_selection()
    );
}

#[test]
fn extract_variable_in_nested_anonymous_function() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    let f = fn() {
        let x = 1 + 2
        let ff = fn() {
            let y = x + 3
            let z = y + x
            z
        }
        let z = x * 4
        z
    }
    let y = 5 + 6
    f()
}"#,
        find_position_of("4").to_selection()
    );
}

#[test]
fn extract_variable_in_double_nested_anonymous_function() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    let f = fn() {
        let x = 1 + 2
        let ff = fn() {
            let y = x + 3
            let z = y + x
            z
        }
        let z = x * 4
        z
    }
    let y = 5 + 6
    f()
}"#,
        find_position_of("3").to_selection()
    );
}

#[test]
fn extract_variable_in_block() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
  {
    todo
    wibble([1, 2, 3])
    todo
  }
}"#,
        find_position_of("2").select_until(find_position_of("3"))
    );
}

#[test]
fn extract_variable_and_dont_shadow_existing_variable_in_operator() {
    let src = "import gleam/int
import random_import as int_2

const int_3 = 3

fn int_4() { 4 }

fn isolated_scope() {
    let int_6 = 6
    int_6 + 1
}

pub fn main() {
  let int_5 = 5
  let result = int_5 + 6
  result
}
";

    assert_code_action!(
        EXTRACT_VARIABLE,
        TestProject::for_source(src)
            .add_hex_module("gleam/int", "")
            .add_hex_module("random_import", ""),
        find_position_of("6").nth_occurrence(4).to_selection(),
    );
}

#[test]
fn extract_variable_and_dont_shadow_existing_variable_in_argument() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"fn wibble(a, b) {
  a + b
}

fn main() {
  let int = 1
  wibble(int, 2)
}"#,
        find_position_of("2").to_selection()
    );
}

#[test]
fn extract_constant_from_call_argument_with_bit_array() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  io.debug(<<3:size(8)>>)
}"#,
        find_position_of("<").select_until(find_position_of("<").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_call_argument_with_float() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/float

pub fn main() {
  float.ceiling(1.9998)
}"#,
        find_position_of("1").select_until(find_position_of("8"))
    );
}

#[test]
fn extract_constant_from_call_argument_with_int() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/list

pub fn main() {
  list.sample([4, 5, 6], 2)
}"#,
        find_position_of("2").to_selection()
    );
}

#[test]
fn extract_constant_from_call_argument_with_list() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  io.debug(["constant", "another constant"])
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_call_argument_with_nested_inside() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/list

pub fn main() {
  list.unzip([#(1, 2), #(3, 4)])
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(3))
    );
}

#[test]
fn extract_constant_from_call_argument_with_nested_outside() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/list

pub fn main() {
  list.unzip([#(1, 2), #(3, 4)])
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_call_argument_with_string() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  io.print("constant")
}"#,
        find_position_of("\"").select_until(find_position_of("\""))
    );
}

#[test]
fn extract_constant_from_call_argument_with_tuple() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  io.debug(#(1, 2, 3))
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(3))
    );
}

#[test]
fn extract_constant_from_declaration_of_float() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = 3.1415
}"#,
        find_position_of("3").select_until(find_position_of("5"))
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_float() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let c = 3.1415
  io.debug(c)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn extract_constant_from_declaration_of_bit_array() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let b = <<"arr":utf32>>
}"#,
        find_position_of("u")
            .nth_occurrence(2)
            .select_until(find_position_of(">").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_bit_array() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

const n = 24

pub fn main() {
  let bits = <<8080:size(n)>>
  bits
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("s").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_declaration_of_bin_op() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let twelve = "1" <> "2"
}"#,
        find_position_of("<").to_selection()
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_bin_op() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let twelve = "1" <> "2"
  io.print(twelve)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("e").nth_occurrence(4))
    );
}

#[test]
fn extract_constant_from_declaration_of_int() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = 125
}"#,
        find_position_of("1").select_until(find_position_of("5"))
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_int() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let c = 125
  io.debug(c)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn extract_constant_from_declaration_of_list() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = [3.1415, 0.33333333]
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_list() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let c = [3.1415, 0.33333333]
  io.debug(c)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn extract_constant_from_declaration_of_nested_inside() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = #([1, 2, 3], [3, 2, 1])
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_declaration_of_nested_outside() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = #([1, 2, 3], [3, 2, 1])
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_nested() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let c = #([1, 2, 3], [3, 2, 1])
  io.debug(c)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn extract_constant_from_declaration_of_string() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = "constant"
}"#,
        find_position_of("\"").select_until(find_position_of("\""))
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_string() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let c = "constant"
  io.debug(c)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn extract_constant_from_declaration_of_tuple() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let #(one, two, three) = #("one", "two", "three")
}"#,
        find_position_of("#")
            .nth_occurrence(2)
            .select_until(find_position_of("(").nth_occurrence(3))
    );
}

#[test]
fn extract_constant_from_whole_declaration_of_tuple() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let c = #("one", "two", "three")
  io.debug(c)
}"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn extract_constant_from_literal_within_list() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = ["constant", todo]
}"#,
        find_position_of("\"").select_until(find_position_of("\""))
    );
}

#[test]
fn extract_constant_from_list_containing_constant() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"const something = "something"

pub fn main() {
  let c = ["constant", something]
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_literal_within_tuple() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = #(0.333334, todo)
}"#,
        find_position_of("0").select_until(find_position_of("4"))
    );
}

#[test]
fn extract_constant_from_tuple_containing_constant() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"const something = "something"

pub fn main() {
  let c = #(0.333334, something)
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_nested_inside_in_expr() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  [#("a", 0), #("b", 1), #("a", 2)]
  |> key_filter("a")
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_nested_outside_in_expr() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  [#("a", 0), #("b", 1), #("a", 2)]
  |> key_filter("a")
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_return_of_float() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  0.25
}"#,
        find_position_of("0").select_until(find_position_of("5"))
    );
}

#[test]
fn extract_constant_from_return_of_int() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  100
}"#,
        find_position_of("1").select_until(find_position_of("0").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_return_of_list() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  [1, 2, 3, 4]
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn extract_constant_from_return_of_nested_outside() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  [#(0.25, 0.75), #(0.5, 1.5)]
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_return_of_string() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  "constant"
}"#,
        find_position_of("\"").select_until(find_position_of("\""))
    );
}

#[test]
fn extract_constant_from_return_of_tuple() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  #(0.25, 0.75)
}"#,
        find_position_of("#").select_until(find_position_of("(").nth_occurrence(2))
    );
}

#[test]
fn extract_constant_from_taken_name_by_function() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"fn floats() {
    [1.0, 2.0]
}

pub fn main() {
  [0.25, 0.75]
}"#,
        find_position_of("[").nth_occurrence(2).to_selection()
    );
}

#[test]
fn extract_constant_from_taken_name_by_constant() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"const ints = [1, 2]

pub fn main() {
  [5, 50]
}"#,
        find_position_of("[").nth_occurrence(2).to_selection()
    );
}

#[test]
fn extract_constant_in_correct_position_1() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"
fn first() {
    1
}

fn second() {
    2
}

fn third() {
    3
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn extract_constant_in_correct_position_2() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"
fn first() {
    1
}

fn second() {
    2
}

fn third() {
    3
}
"#,
        find_position_of("2").to_selection()
    );
}

#[test]
fn extract_constant_in_correct_position_3() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"
fn first() {
    1
}

fn second() {
    2
}

fn third() {
    3
}
"#,
        find_position_of("3").to_selection()
    );
}

#[test]
fn extract_constant_declaration_with_proper_indentation() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"
pub fn main() {
  let fahrenheit = {
    let degrees = 64
    degrees
  }
  fahrenheit
}
"#,
        find_position_of("l")
            .nth_occurrence(2)
            .select_until(find_position_of("s"))
    );
}

#[test]
fn extract_constant_from_nil() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let x = Nil
  x
}
"#,
        find_position_of("l").select_until(find_position_of("x"))
    );
}

#[test]
fn extract_constant_from_non_record_variant_1() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub type Auth {
  Verified
  Unverified
}

pub fn main() {
  let a = Unverified
  let a = verify(something, a)

  a
}
"#,
        find_position_of("U")
            .nth_occurrence(2)
            .select_until(find_position_of("d").nth_occurrence(3))
    );
}

#[test]
fn extract_constant_from_non_record_variant_2() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub type Auth {
  Verified
  Unverified
}

pub fn main() {
  let a = verify(something, Unverified)

  a
}
"#,
        find_position_of("U")
            .nth_occurrence(2)
            .select_until(find_position_of("d").nth_occurrence(3))
    );
}

#[test]
fn extract_constant_from_record_variant_1() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub type Auth {
  Verified(String)
  Unverified
}

pub fn main() {
  let u = Verified("User")
  let v = verify(something, u)

  v
}"#,
        find_position_of("l").select_until(find_position_of("u").nth_occurrence(4))
    );
}

#[test]
fn extract_constant_from_record_variant_2() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub type Auth {
  Verified(Int)
  Unverified
}

const auth = True

const id = 1234

pub fn main() {
  let v = verify(auth, Verified(id))

  v
}"#,
        find_position_of("V")
            .nth_occurrence(2)
            .select_until(find_position_of("(").nth_occurrence(4))
    );
}

#[test]
fn extract_constant_from_inside_block() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let fahrenheit = {
    let degrees = 64 + 32
    degrees
  }
}"#,
        find_position_of("32").to_selection()
    );
}

#[test]
fn extract_constant_from_inside_case() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main(result) {
  case result {
    Ok(value) -> value + 1
    Error(_) -> panic
  }
}"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn extract_constant_from_inside_use_1() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  use x <- result.try(todo)
  Ok(123)
}"#,
        find_position_of("Ok").to_selection()
    );
}

#[test]
fn extract_constant_from_inside_use_2() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"const number = 123

pub fn main() {
  use x <- result.try(todo)
  Ok(number)
}"#,
        find_position_of("Ok").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_pattern() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let #(one, two) = #(1, 2)
  one
}"#,
        find_position_of("l").select_until(find_position_of("(").nth_occurrence(2))
    );
}

#[test]
fn do_not_extract_constant_from_fn_call_1() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  io.print("constant")
}"#,
        find_position_of("p")
            .nth_occurrence(3)
            .select_until(find_position_of("t").nth_occurrence(2))
    );
}

#[test]
fn do_not_extract_constant_from_fn_call_2() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"import gleam/list

pub fn main() {
  let first = list.first([1, 2, 3])
  first
}"#,
        find_position_of("l")
            .nth_occurrence(3)
            .select_until(find_position_of("t").nth_occurrence(4))
    );
}

#[test]
fn do_not_extract_constant_from_bin_op() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let res = 64 < 32
  res
}"#,
        find_position_of("<").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_bit_array_1() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = "constant"
  let res = <<c:utf16>>
  res
}"#,
        find_position_of("<").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_bit_array_2() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let n = 1234
  io.debug(<<8080:size(n)>>)
}"#,
        find_position_of("<").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_bit_array_3() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"import gleam/io

pub fn main() {
  let l = 1234
  let r = 1234
  let result = <<l:size(r)>>
  result
}"#,
        find_position_of("l")
            .nth_occurrence(5)
            .select_until(find_position_of("t").nth_occurrence(5))
    );
}

#[test]
fn do_not_extract_constant_from_list_1() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = ["constant", todo]
  c
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_list_2() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  [10, todo]
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_list_3() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = [0.25, todo]
  c
}"#,
        find_position_of("l").select_until(find_position_of("c"))
    );
}

#[test]
fn do_not_extract_constant_from_tuple_1() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = #("constant", todo)
  c
}"#,
        find_position_of("#").select_until(find_position_of("("))
    );
}

#[test]
fn do_not_extract_constant_from_tuple_2() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  #(10, todo)
}"#,
        find_position_of("#").select_until(find_position_of("("))
    );
}

#[test]
fn do_not_extract_constant_from_tuple_3() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = #(0.25, todo)
  c
}"#,
        find_position_of("l").select_until(find_position_of("c"))
    );
}

#[test]
fn do_not_extract_constant_from_nested_1() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  let c = list.unzip([#(1, 2), #(3, todo)])
  c
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_nested_2() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"pub fn main() {
  [[1.25, 1], [0.25, todo]]
}"#,
        find_position_of("[").to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_nested_3() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"import gleam/list

pub fn main() {
  let c = [#(1, 2), #(3, todo)]
  c
}"#,
        find_position_of("l")
            .nth_occurrence(3)
            .select_until(find_position_of("c"))
    );
}

#[test]
fn do_not_extract_constant_from_record_1() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"type Pair {
  Pair(Int, Int)
}

pub fn main() {
  let c = list.unzip([Pair(1, 2), Pair(3, todo)])
  c
}"#,
        find_position_of("P").nth_occurrence(4).to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_record_2() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"type Couple {
  Couple(l: Float, r: Float)
}

pub fn main() {
  #(Couple(1.25, 1.0), Couple(0.25, todo))
}"#,
        find_position_of("C").nth_occurrence(4).to_selection()
    );
}

#[test]
fn do_not_extract_constant_from_record_update() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"type Couple {
  Couple(l: Int, r: Int)
}

pub fn main() {
  let c = Couple(1, 2)
  let cc = Couple(..c, 2)
  cc
}"#,
        find_position_of("C")
            .nth_occurrence(4)
            .select_until(find_position_of("e").nth_occurrence(7))
    );
}

#[test]
fn do_not_extract_constant_from_record_capture() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"type Couple {
  Couple(l: Int, r: Int)
}

pub fn main() {
  let c = Couple(1, _)
  c
}"#,
        find_position_of("C")
            .nth_occurrence(3)
            .select_until(find_position_of("e").nth_occurrence(5))
    );
}

#[test]
fn do_not_extract_top_level_expression_statement() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    1
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn do_not_extract_top_level_expression_in_let_statement() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        r#"pub fn main() {
    let a = 1
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn allow_extracting_multiple_selects() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn go(wibble: Wibble) {
    [
        wibble.wobble.wubble.woo,
        todo as "something else",
    ]
}

pub type Wibble { Wibble(wobble: Wobble) }
pub type Wobble { Wobble(wubble: Wubble) }
pub type Wubble { Wubble(woo: Int) }
"#,
        find_position_of("wibble")
            .nth_occurrence(2)
            .select_until(find_position_of("woo"))
    );
}

#[test]
fn allow_extracting_part_of_multiple_selects() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        r#"
pub fn go(wibble: Wibble) {
    [
        wibble.wobble.wubble.woo,
        todo as "something else",
    ]
}

pub type Wibble { Wibble(wobble: Wobble) }
pub type Wobble { Wobble(wubble: Wubble) }
pub type Wubble { Wubble(woo: Int) }
"#,
        find_position_of("wubble").to_selection()
    );
}

#[test]
fn do_not_extract_top_level_module_call() {
    let src = r#"
import list
pub fn main() {
  list.map([1, 2, 3], todo)
}"#;

    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        TestProject::for_source(src).add_module("list", "pub fn map(l, f) { todo }"),
        find_position_of("map").to_selection()
    );
}

#[test]
fn expand_function_capture() {
    assert_code_action!(
        EXPAND_FUNCTION_CAPTURE,
        r#"pub fn main() {
  wibble(_, 1)
}"#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn expand_function_capture_2() {
    assert_code_action!(
        EXPAND_FUNCTION_CAPTURE,
        r#"pub fn main() {
  wibble(1, _)
}"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn expand_function_capture_does_not_shadow_variables() {
    assert_code_action!(
        EXPAND_FUNCTION_CAPTURE,
        r#"pub fn main() {
  let value = 1
  let value_2 = 2
  wibble(value, _, value_2)
}"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn expand_function_capture_picks_a_name_based_on_the_type_of_the_hole() {
    assert_code_action!(
        EXPAND_FUNCTION_CAPTURE,
        r#"pub fn main() {
  [1, 2, 3]
  |> map(add(_, 1))
}

pub fn map(l: List(a), f: fn(a) -> b) -> List(b) { todo }
pub fn add(n, m) { n + m }
"#,
        find_position_of("add").to_selection()
    );
}

#[test]
fn expand_function_capture_in_pipeline() {
    assert_code_action!(
        EXPAND_FUNCTION_CAPTURE,
        "pub fn main() {
  1 |> wibble(2, _) |> wobble
}

fn wibble(a, b) {
  todo
}

fn wobble(i) {
  todo
}

",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder() {
    let src = "
pub type Person {
  Person(name: String, age: Int, height: Float, is_cool: Bool, brain: BitArray)
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic",
            "pub type Dynamic"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_not_offered_without_stdlib() {
    assert_no_code_actions!(
        GENERATE_DYNAMIC_DECODER,
        "
pub type Person {
  Person(name: String, age: Int, height: Float, is_cool: Bool, brain: BitArray)
}
",
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_only_works_if_withing_a_type() {
    let src = "
pub type Person {
  Person(name: String, age: Int, height: Float, is_cool: Bool, brain: BitArray)
}

pub fn main() {
  // unrelated
  todo
}
";
    assert_no_code_actions!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic",
            "pub type Dynamic"
        ),
        find_position_of("pub type").select_until(find_position_of("todo"))
    );
}

#[test]
fn generate_dynamic_decoder_complex_types() {
    let src = "
import gleam/option
import gleam/dynamic
import gleam/dict

pub type Something

pub type Wibble(value) {
  Wibble(
    maybe: option.Option(Something),
    map: dict.Dict(String, List(value)),
    unknown: List(dynamic.Dynamic),
  )
}
";

    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_package_module("gleam_stdlib", "gleam/option", "pub type Option(a)")
            .add_package_module("gleam_stdlib", "gleam/dynamic", "pub type Dynamic")
            .add_package_module("gleam_stdlib", "gleam/dict", "pub type Dict(k, v)"),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_already_imported_module() {
    let src = "
import gleam/dynamic/decode as dyn_dec

pub type Wibble {
  Wibble(a: Int, b: Float, c: String)
}
";

    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_tuple() {
    let src = "
pub type Wibble {
  Wibble(tuple: #(Int, Float, #(String, Bool)))
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_recursive_type() {
    let src = "
import gleam/option

pub type LinkedList {
  LinkedList(value: Int, next: option.Option(LinkedList))
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/option",
            "pub type Option(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_for_multi_variant_type() {
    let src = "
pub type Wibble {
  Wibble(wibble: Int, next: Wibble)
  Wobble(wobble: Float, text: String, values: List(Bool))
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_for_multi_variant_type_multi_word_name() {
    let src = "
pub type Wibble {
  OneTwo(wibble: Int, next: Wibble)
  ThreeFour(wobble: Float, text: String, values: List(Bool))
  FiveSixSeven(one_two: Int)
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_for_variant_with_no_fields() {
    let src = "
pub type Wibble {
  Wibble
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_for_variants_with_no_fields() {
    let src = "
pub type Wibble {
  Wibble
  Wobble
  Woo
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_dynamic_decoder_for_variants_with_mixed_fields() {
    let src = "
pub type Wibble {
  Wibble
  Wobble(field: String, field2: Int)
}
";
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn no_code_action_to_generate_dynamic_decoder_for_type_without_labels() {
    let src = "
pub type Wibble {
  Wibble(Int, Int, String)
}
";
    assert_no_code_actions!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_empty_tuple() {
    assert_no_code_actions!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub fn main(tuple: #()) {
  todo
}
",
        find_position_of("tuple").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_single_item_tuple() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub fn main(tuple: #(Int)) {
  todo
}
",
        find_position_of(":").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_multi_item_tuple() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub fn main(tuple: #(Int, String, Bool)) {
  todo
}
",
        find_position_of("tuple").select_until(find_position_of("Int"))
    );
}

#[test]
fn pattern_match_on_argument_uses_case_with_multiple_constructors() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub type CannotBeDestructured {
  One(one: String)
  Two(two: Int)
}

pub fn main(arg: CannotBeDestructured) {
  todo
}
",
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_with_multiple_constructors_is_nicely_formatted_in_function_with_empty_body()
 {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub type CannotBeDestructured {
  One(one: String)
  Two(two: Int)
}

pub fn main(arg: CannotBeDestructured) {}
",
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_uses_label_shorthand_syntax_for_labelled_arguments() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub type Wibble {
  Wobble(Int, String, i_want_to_see_this: String, and_this: Bool)
}

pub fn main(arg: Wibble) {
  todo
}
",
        find_position_of("arg").select_until(find_position_of("Wibble").nth_occurrence(2))
    );
}

#[test]
fn pattern_match_on_argument_with_private_type_from_same_module() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
type Wibble {
  Wobble(Int, String)
}

pub fn main(arg: Wibble) {
  todo
}
",
        find_position_of("arg").select_until(find_position_of("Wibble").nth_occurrence(2))
    );
}

#[test]
fn pattern_match_on_value_with_private_type_from_same_module() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
type Wibble {
  Wobble(Int, String)
}

pub fn main() {
  let wibble = Wobble(1, \"Hello\")
  todo
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn pattern_match_on_call_statement() {
    assert_code_action!(
        PATTERN_MATCH_ON_VALUE,
        "
pub fn main() {
  wibble()
}

pub fn wibble() -> Result(Int, String) { todo }
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn pattern_match_on_record_select_statement() {
    assert_code_action!(
        PATTERN_MATCH_ON_VALUE,
        "
pub fn main() {
  let wibble = Wibble(Ok(1))
  wibble.wobble
}

pub type Wibble { Wibble(wobble: Result(Int, Nil)) }
",
        find_position_of("wibble").nth_occurrence(2).to_selection()
    );
}

#[test]
fn pattern_match_on_tuple_index_statement() {
    assert_code_action!(
        PATTERN_MATCH_ON_VALUE,
        "
pub fn main() {
  let wibble = #(Ok(1), 2)
  wibble.0
}
",
        find_position_of("wibble").nth_occurrence(2).to_selection()
    );
}

#[test]
fn pattern_match_on_module_select_statement() {
    assert_code_action!(
        PATTERN_MATCH_ON_VALUE,
        TestProject::for_source(
            "
import wibble

pub fn main() {
  wibble.wobble
}
    "
        )
        .add_module("wibble", "pub const wobble = Ok(1)"),
        find_position_of("wibble").nth_occurrence(2).to_selection()
    );
}

#[test]
fn pattern_match_on_call_statement_returning_nil() {
    assert_no_code_actions!(
        PATTERN_MATCH_ON_VALUE,
        "
pub fn main() {
  wibble()
}

pub fn wibble() -> Nil { todo }
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn pattern_match_on_call_statement_in_the_middle_of_a_function_body() {
    assert_code_action!(
        PATTERN_MATCH_ON_VALUE,
        "
pub fn main() {
  wibble()
  Nil
}

pub fn wibble() -> Result(Int, String) { todo }
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn pattern_match_on_value_picks_innermost_value_and_not_outer_call() {
    assert_no_code_actions!(
        PATTERN_MATCH_ON_VALUE,
        "
pub fn main() {
  wibble({
    let match_on_me = wibble(todo)
  })
}

pub fn wibble(a) -> Result(Int, String) { todo }
",
        find_position_of("match_on_me").to_selection()
    );
}

#[test]
fn pattern_match_on_value_picks_innermost_value_and_not_outer_call_2() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  wibble({
    let match_on_me = wibble(todo)
  })
}

pub fn wibble(a) -> Result(Int, String) { todo }
",
        find_position_of("match_on_me").to_selection()
    );
}

#[test]
fn pattern_match_on_clause_variable() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  case maybe_wibble() {
    Ok(something) -> 1
    Error(_) -> 2
  }
}

type Wibble {
  Wobble
  Woo
}

fn maybe_wibble() { Ok(Wobble) }

",
        find_position_of("something").to_selection()
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/5648
fn pattern_match_on_variable_defined_inside_anonymous_function() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  let outcome = apply(#(Ok(1), Nil), fn(pair) {
    let #(result, nil) = pair
  })
}

fn apply(a, f) { f(a) }
",
        find_position_of("result").to_selection()
    );
}

#[test]
fn pattern_match_on_clause_variable_with_label() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  case wibble() {
    Wobble(wibble: something) -> 1
    _ -> 2
  }
}

type Wibble {
  Wobble(wibble: Wibble)
  Woo
}

fn new() { Wobble }

",
        find_position_of("something").to_selection()
    );
}

#[test]
fn pattern_match_on_clause_variable_with_label_shorthand() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  case new() {
    Wobble(wibble:) -> 1
    _ -> 2
  }
}

type Wibble {
  Wobble(wibble: Wibble)
  Woo
}

fn new() { Wobble }

",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn pattern_match_on_clause_variable_nested_pattern() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  case maybe_wibble() {
    Ok(Wobble(something)) -> 1
    Error(_) -> 2
  }
}

type Wibble {
  Wobble(Wibble)
  Woo
}

fn maybe_wibble() { Ok(Woo) }

",
        find_position_of("something").to_selection()
    );
}

#[test]
fn pattern_match_on_clause_variable_with_block_body() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  case maybe_wibble() {
    Ok(something) -> {
      1
      2
    }
    Error(_) -> 2
  }
}

type Wibble {
  Wobble
  Woo
}

fn maybe_wibble() { Ok(Wobble) }

",
        find_position_of("something").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_will_use_qualified_name() {
    let src = "
import wibble

pub fn main(arg: wibble.Wibble) {
  todo
}
";

    let dep = "
pub type Wibble {
  ThisShouldBeQualified(label: Int)
}
";

    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src).add_module("wibble", dep),
        find_position_of("wibble").nth_occurrence(2).to_selection()
    );
}

#[test]
fn pattern_match_on_argument_will_use_unqualified_name() {
    let src = "
import wibble.{ThisShouldBeUnqualified}

pub fn main(arg: wibble.Wibble) {
  todo
}
";

    let dep = "
pub type Wibble {
  ThisShouldBeUnqualified(label: Int)
}
";

    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src).add_module("wibble", dep),
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_will_use_aliased_constructor_name() {
    let src = "
import wibble.{Wobble as IWantToSeeThisName}

pub fn main(arg: wibble.Wibble) {
  todo
}
";

    let dep = "
pub type Wibble {
  Wobble(label: Int)
}
";

    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src).add_module("wibble", dep),
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_will_use_aliased_module_name() {
    let src = "
import wibble as i_want_to_see_this_name

pub fn main(arg: i_want_to_see_this_name.Wibble) {
  todo
}
";

    let dep = "
pub type Wibble {
  Wobble(label: Int)
}
";

    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src).add_dep_module("wibble", dep),
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_not_available_for_internal_type() {
    let src = "
import wibble

pub fn main(arg: wobble.Wibble) {
  todo
}
";

    let dep = "
@internal
pub type Wibble {
  Wobble(label: Int)
}
";

    assert_no_code_actions!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src).add_module("wibble", dep),
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_available_for_internal_type_defined_in_current_module() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
@internal
pub type Wibble {
  Wobble(label: Int)
}

pub fn main(arg: Wibble) {
  todo
}
",
        find_position_of("arg").select_until(find_position_of("Wibble").nth_occurrence(2))
    );
}

#[test]
fn pattern_match_on_argument_preserves_indentation_of_statement_following_inserted_let() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "pub fn main(arg: #(Int, String)) {
  todo
//^^^^ This should still have two spaces of indentation!
}",
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_nicely_formats_code_when_used_on_function_with_empty_body() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "pub fn main(arg: #(Int, String)) {}",
        find_position_of("arg").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_single_unlabelled_field_is_not_numbered() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub type Wibble {
  Wibble(Int)
}

pub fn main(arg: Wibble) {}
",
        find_position_of(":").to_selection()
    );
}

#[test]
fn pattern_match_on_let_assignment() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  let var = #(1, 2)
}
",
        find_position_of("var").to_selection()
    );
}

#[test]
fn pattern_match_on_let_assignment_with_multiple_constructors() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub type Wibble {
  Wobble
  Woo
}

pub fn main() {
  let var = Woo
  todo
}
",
        find_position_of("var").to_selection()
    );
}

#[test]
fn pattern_match_on_use_assignment() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  use var <- f
}

fn f(g) { g(#(1, 2)) }
",
        find_position_of("var").to_selection()
    );
}

#[test]
fn pattern_match_on_use_assignment_with_multiple_constructors() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub type Wibble {
  Wobble
  Woo
}

pub fn main() {
  use var <- f
}

fn f(g) { g(Wobble) }
",
        find_position_of("var").to_selection()
    );
}

#[test]
fn pattern_match_on_pattern_use_assignment() {
    assert_no_code_actions!(
        PATTERN_MATCH_ON_VARIABLE,
        "
pub fn main() {
  use #(a, b) <- f
}

fn f(g) { g(#(1, 2)) }
",
        find_position_of("#").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_works_on_fn_arguments() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub fn main() {
  [#(1, 2)]
  |> map(fn(tuple) {})
}

fn map(list: List(a), fun: fn(a) -> b) { todo }
",
        find_position_of("tuple").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_works_on_nested_fn_arguments() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub fn main() {
  map([[#(1, 2)]], fn(list) {
    map(list, fn(tuple) {
      todo
    })
  })
}

fn map(list: List(a), fun: fn(a) -> b) { todo }
",
        find_position_of("tuple").to_selection()
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/5042
fn pattern_match_on_variable_crashes() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        r#"
pub type Wibble {
    Wibble(Wobble)
}

pub type Wobble {
    Wobble
    Wubble
}

pub fn main() {
    let Wibble(wobble) = todo

    case todo {
      _ -> todo
    }
}
"#,
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn generate_function_works_with_invalid_call() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() -> Bool {
  wibble(1, True, 2.3)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type() {
    assert_code_action!(
        GENERATE_TYPE,
        "
pub fn main() {
  let x: Wobble = todo
}
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type_with_parameters() {
    assert_code_action!(
        GENERATE_TYPE,
        "
type Wibble {
  Wibble(Wobble(Int, String))
}
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type_in_alias() {
    assert_code_action!(
        GENERATE_TYPE,
        "
type Wibble = Wobble
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type_in_custom_type() {
    assert_code_action!(
        GENERATE_TYPE,
        "
type Wibble {
  Wibble(Wobble)
}
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type_in_constant() {
    assert_code_action!(
        GENERATE_TYPE,
        "
const wibble: Wobble = todo
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type_in_argument_annotation() {
    assert_code_action!(
        GENERATE_TYPE,
        "
pub fn wibble(argument: Wibble(some, generics)) { todo }
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn generate_type_works_for_unknown_type_in_private_function() {
    assert_code_action!(
        GENERATE_TYPE,
        "
fn wibble(argument: Wobble) { todo }
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_generates_non_colliding_parameter_names() {
    assert_code_action!(
        GENERATE_TYPE,
        "
pub fn wibble(argument: Wibble(b, Int)) { todo }
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn generate_type_generates_names_for_more_than_26_parameters() {
    assert_code_action!(
        GENERATE_TYPE,
        "
pub fn wibble(argument: Wibble(Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int, Int)) { todo }
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn generate_type_not_offered_when_cursor_is_elsewhere() {
    assert_no_code_actions!(
        GENERATE_TYPE,
        "
pub fn main() {
  let x: Wobble = todo
}
",
        find_position_of("main").to_selection()
    );
}

#[test]
fn generate_type_puts_type_before_a_doc_comment_of_the_preceding_function() {
    assert_code_action!(
        GENERATE_TYPE,
        "
/// Some doc comment for the function
pub fn main() {
  let x: Wobble = todo
}
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_type_puts_type_before_a_doc_comment_of_the_preceding_function_even_with_whitespace() {
    assert_code_action!(
        GENERATE_TYPE,
        "
/// Some doc comment for the function

pub fn main() {
  let x: Wobble = todo
}
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generate_function_works_with_constants() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "const wibble: fn(Int) -> String = wobble",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn generate_function_works_with_constants_2() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
type Wibble(a) {
    Wibble(fun: fn(Int) -> a)
}

const wibble: Wibble(Int) = Wibble(missing)
",
        find_position_of("missing").to_selection()
    );
}

#[test]
fn generate_function_works_with_pipeline_steps() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  [1, 2, 3]
  |> sum
  |> int_to_string
}

fn int_to_string(n: Int) -> String {
  todo
}
",
        find_position_of("sum").to_selection()
    );
}

#[test]
fn generate_function_works_with_pipeline_steps_1() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  [1, 2, 3]
  |> map(int_to_string)
  |> join
}

fn map(list: List(a), fun: fn(a) -> b) -> List(b) {
  todo
}

fn join(n: List(String)) -> String {
  todo
}
",
        find_position_of("int_to_string").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4177#event-15968345230
#[test]
fn generate_function_picks_argument_name_based_on_type() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  wibble(\"Hello\", 1)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_function_picks_argument_name_based_on_record_access() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub type User {
    User(id: Int, name: String)
}

pub fn go(user: User) {
  authenticate(user.id, user.name)
}
",
        find_position_of("authenticate").to_selection()
    );
}

#[test]
fn generate_function_wont_generate_two_arguments_with_the_same_name_if_they_have_the_same_type() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  wibble(2, 1)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_function_takes_labels_into_account() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  wibble(2, n: 1)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_function_does_not_trigger_if_labels_are_in_the_wrong_order() {
    assert_no_code_actions!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  wibble(n: 2, 1)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_function_does_not_trigger_if_there_are_repeated_labels() {
    assert_no_code_actions!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  wibble(n: 2, n: 1)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_function_generates_argument_names_from_labels() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  add(1, addend: 10)
}
",
        find_position_of("add").to_selection()
    );
}

#[test]
fn generate_function_generates_argument_names_from_variables() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  let wibble = 10
  let wobble = 20

  wubble(wibble, wobble, 14)
}
",
        find_position_of("wubble").to_selection()
    );
}

#[test]
fn generate_function_labels_and_arguments_can_share_the_same_name() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  let wibble = 10
  wubble(wibble, wibble: 14)
}
",
        find_position_of("wubble").to_selection()
    );
}

#[test]
fn generate_function_arguments_with_same_name_get_renamed() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  let wibble = 10
  wubble(wibble, wibble)
}
",
        find_position_of("wubble").to_selection()
    );
}

#[test]
fn generate_function_arguments_with_labels_and_variables_uses_different_names() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
pub fn main() {
  let list = [2, 4, 5]
  let value = 1
  find(each: value, in: list)
}
",
        find_position_of("find").to_selection()
    );
}

#[test]
fn pattern_match_on_argument_generates_unique_names_even_with_labels() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "
pub type Wibble {
  Wibble(String, string: String)
}

pub fn main(wibble: Wibble) {
  todo
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn extract_variable_with_list_with_plural_name_does_not_add_another_s() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  wibble([Names, Names])
}

pub type Names {
  Names
}
",
        find_position_of("[").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_argument_in_first_position() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3]
  |> map(todo)
}

fn map(list: List(a), fun: fn(a) -> b) -> List(b) { todo }
",
        find_position_of("map").to_selection()
    );
}

#[test]
fn generate_json_encoder() {
    let src = "
pub type Person {
  Person(name: String, age: Int, height: Float, is_cool: Bool)
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_json_only_triggers_within_a_type() {
    let src = "
pub type Person {
  Person(name: String, age: Int, height: Float, is_cool: Bool)
}

pub fn main() {
  // unrelated
  todo
}
";

    assert_no_code_actions!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type").select_until(find_position_of("todo"))
    );
}

#[test]
fn convert_to_function_call_works_with_argument_in_first_position_2() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3] |> wibble
}

fn wibble(a) { todo }
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_json_encoder_complex_types() {
    let src = "
import gleam/option
import gleam/dict

pub type Something

pub type Wibble(value) {
  Wibble(
    maybe: option.Option(Int),
    something: Something,
    map: dict.Dict(String, List(Float)),
    unknown: List(value),
  )
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src)
            .add_module("gleam/option", "pub type Option(a)")
            .add_module("gleam/dict", "pub type Dict(k, v)")
            .add_package_module("gleam_json", "gleam/json", "pub type Json"),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_argument_in_first_position_3() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3] |> wibble()
}

fn wibble(a) { todo }
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_json_encoder_already_imported_module() {
    let src = "
import gleam/json as json_encoding

pub type Wibble {
  Wibble(a: Int, b: Float, c: String)
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_argument_in_first_position_4() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3] |> wibble.wobble
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_json_encoder_tuple() {
    let src = "
pub type Wibble {
  Wibble(tuple: #(Int, Float, #(String, Bool)))
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn generate_json_encoder_for_variant_with_no_fields() {
    let src = "
pub type Wibble {
  Wibble
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn generate_json_encoder_for_type_with_multiple_variants_with_no_fields() {
    let src = "
pub type Wibble {
  Wibble
  Wobble
  Woo
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn generate_json_encoder_for_variants_with_mixed_fields() {
    let src = "
pub type Wibble {
  Wibble
  Wobble(field: String, field1: Int)
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type W").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_function_producing_another_function() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  1 |> wibble(2)
}

fn wibble(c) -> fn(a) -> Nil {
  fn(_) { Nil }
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generate_json_encoder_recursive_type() {
    let src = "
import gleam/option.{Some}

pub type LinkedList {
  LinkedList(value: Int, next: option.Option(LinkedList))
}
";
    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src)
            .add_module("gleam/option", "pub type Option(a) { Some(a) None }")
            .add_package_module("gleam_json", "gleam/json", "pub type Json"),
        find_position_of("type").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_hole_in_first_position() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3]
  |> map(_, todo)
}

fn map(list: List(a), fun: fn(a) -> b) -> List(b) { todo }
",
        find_position_of("[").to_selection()
    );
}

#[test]
fn generate_json_encoder_list_of_tuples() {
    let src = "
pub type Wibble {
  Wibble(values: List(#(Int, String)))
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_json_encoder_for_multi_variant_type() {
    let src = "
pub type Wibble {
  Wibble(wibble: Int, next: Wibble)
  Wobble(wobble: Float, text: String, values: List(Bool))
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn generate_json_encoder_for_multi_variant_type_multi_word_name() {
    let src = "
pub type Wibble {
  OneTwoThree(wibble: Int, next: Wibble)
  FourFive(wobble: Float, text: String, values: List(Bool))
  SixSevenEight(one_two: Float)
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_hole_not_in_first_position() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  fn(a) { todo }
  |> map([1, 2, 3], _)
}

fn map(list: List(a), fun: fn(a) -> b) -> List(b) { todo }
",
        find_position_of("fn(a)").select_until(find_position_of("map"))
    );
}

#[test]
fn convert_to_function_call_always_inlines_the_first_step() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3]
  |> map(todo)
  |> filter(todo)
}

fn map(list: List(a), fun: fn(a) -> b) -> List(b) { todo }
fn filter(list: List(a), fun: fn(a) -> Bool) -> List(b) { todo }
",
        find_position_of("[1, 2, 3]").select_until(find_position_of("map"))
    );
}

#[test]
fn convert_to_function_call_works_with_labelled_argument() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3] |> wibble(wobble: _, woo:)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_labelled_argument_2() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  [1, 2, 3] |> wibble(wobble:, woo: _)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_when_piping_an_invalid_module_select() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  wibble.wobble |> woo(_)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_when_piping_a_module_select() {
    let src = "
import wibble

pub fn main() {
  wibble.wobble |> woo(_)
}

fn woo(n) { todo }
";

    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        TestProject::for_source(src).add_module("wibble", "pub const wobble = 1"),
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_function_call_works_with_echo() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "
pub fn main() {
  wibble.wobble |> echo
}
",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn no_code_action_to_generate_json_encoder_for_type_without_labels() {
    let src = "
pub type Wibble {
  Wibble(Int, Int, String)
}
    ";

    assert_no_code_actions!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src).add_package_module(
            "gleam_json",
            "gleam/json",
            "pub type Json"
        ),
        find_position_of("type").to_selection()
    );
}

#[test]
fn no_code_action_to_generate_json_encoder_without_gleam_json_dependency() {
    assert_no_code_actions!(
        GENERATE_TO_JSON_FUNCTION,
        "
pub type Wibble {
  Wibble(w: Int)
}
",
        find_position_of("type").to_selection()
    );
}

#[test]
fn inline_variable() {
    let src = r#"
import gleam/io

pub fn main() {
  let message = "Hello!"
  io.println(message)
}
"#;
    assert_code_action!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module("gleam/io", "pub fn println(value) {}"),
        find_position_of("message)").to_selection()
    );
}

#[test]
fn inline_variable_from_definition() {
    let src = r#"
import gleam/io

pub fn main() {
  let message = "Hello!"
  io.println(message)
}
"#;
    assert_code_action!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module("gleam/io", "pub fn println(value) {}"),
        find_position_of("message =").to_selection()
    );
}

#[test]
fn inline_variable_in_nested_scope() {
    let src = r#"
import gleam/io

pub fn main() {
  let _ = {
    let message = "Hello!"
    io.println(message)
  }
}
"#;
    assert_code_action!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module("gleam/io", "pub fn println(value) {}"),
        find_position_of("message =").to_selection()
    );
}

#[test]
fn inline_variable_in_case_scope() {
    let src = r#"
import gleam/io

pub fn main(x) {
  case x {
    True -> {
      let message = "Hello!"
      io.println(message)
    }
    False -> Nil
  }
}
"#;
    assert_code_action!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module("gleam/io", "pub fn println(value) {}"),
        find_position_of("message =").to_selection()
    );
}

#[test]
fn inline_variable_when_over_let_keyword() {
    assert_code_action!(
        INLINE_VARIABLE,
        r#"
pub fn main() {
  let x = 123
  x + 1
}
"#,
        find_position_of("let").to_selection()
    );
}

#[test]
fn no_code_action_to_inline_variable_used_multiple_times() {
    let src = r#"
import gleam/io

pub fn main() {
  let message = "Hello!"
  io.println(message)
  io.debug(message)
}
"#;
    assert_no_code_actions!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module(
            "gleam/io",
            "pub fn println(value) {} pub fn debug(value) {}"
        ),
        find_position_of("message =").to_selection()
    );
}

#[test]
fn no_code_action_to_inline_variable_defined_in_complex_pattern() {
    let src = r#"
import gleam/io

pub fn main() {
  let #(message, second, _) = todo
  io.println(message)
}
"#;
    assert_no_code_actions!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module("gleam/io", "pub fn println(value) {}"),
        find_position_of("message)").to_selection()
    );
}

#[test]
fn no_code_action_to_inline_variable_defined_in_case_clause() {
    let src = r#"
import gleam/io

pub fn main(result) {
  case result {
    Ok(value) -> value
    Error(message) -> {
      io.println(message)
      panic
    }
  }
}
"#;
    assert_no_code_actions!(
        INLINE_VARIABLE,
        TestProject::for_source(src).add_module("gleam/io", "pub fn println(value) {}"),
        find_position_of("message").nth_occurrence(2).to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_on_first_argument() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble, woo)
}
",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_on_second_argument() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble, woo)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_on_function_name_extracts_first_argument() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble, woo)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_works_in_anonymous_function_inside_a_pipeline() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble |> wobble(fn() { woo(1) })
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_works_in_final_step_of_a_pipeline() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble |> wobble(woo(1))
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_with_labelled_arguments_inserts_hole() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble: 1, woo: 2)
}
",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_with_labelled_arguments_inserts_hole_2() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble: 1, woo: 2)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_with_shorthand_labelled_argument_inserts_hole() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble:, woo:)
}
",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_call_with_shorthand_labelled_argument_inserts_hole_2() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble:, woo:)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_on_first_step_of_pipeline() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble, woo) |> wobble
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_not_allowed_on_other_pipeline_steps() {
    assert_no_code_actions!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble) |> wobble(woo)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_function_returning_other_function() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble)(woo)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_does_not_work_on_function_on_the_right_hand_side_of_use() {
    assert_no_code_actions!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  use <- wibble(wobble)
  todo
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_does_not_work_on_function_on_the_right_hand_side_of_use_2() {
    assert_no_code_actions!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  use <- wibble(wobble)
  todo
}
",
        find_position_of("todo").to_selection()
    );
}

#[test]
fn convert_to_pipe_does_not_work_on_function_with_capture() {
    assert_no_code_actions!(
        CONVERT_TO_PIPE,
        "import gleam/int

pub fn main() {
  let sum = int.add(1, _)
  sum
}
",
        find_position_of("1").to_selection()
    );
}

#[test]
fn convert_to_pipe_does_not_work_on_record_with_capture() {
    assert_no_code_actions!(
        CONVERT_TO_PIPE,
        "pub fn main() {
  Ok(_)
}
",
        find_position_of("O").to_selection()
    );
}

#[test]
fn convert_to_pipe_works_inside_body_of_use() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  use <- wibble(wobble)
  woo(123)
}
",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn convert_to_pipe_pipes_the_outermost_argument() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble(woo))
}
",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_pipe_when_first_arg_is_a_pipe_itself() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble |> woo, waa)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_string_concat_adds_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble <> woo, waa)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_bool_operator_adds_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(wobble != woo, waa)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_sum_adds_no_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(1 + 1, waa)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_of_a_record_access_does_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(waa).wobble
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_deep_inside_record_access_does_not_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(woo(waa)).field
}
",
        find_position_of("waa").to_selection()
    );
}

#[test]
fn convert_to_pipe_of_a_tuple_access_does_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(waa).1
}

fn wibble(_) -> #(_, _) {}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_deep_inside_tuple_access_does_not_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(woo(waa)).1
}

fn wibble(_) -> #(_, _) {}
",
        find_position_of("waa").to_selection()
    );
}

#[test]
fn convert_to_pipe_on_the_left_of_binop_does_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(waa) * 1
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_deep_on_the_left_of_binop_does_not_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(woo(waa)) * 1
}
",
        find_position_of("waa").to_selection()
    );
}

#[test]
fn convert_to_pipe_deep_on_the_right_of_binop_does_not_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  1 * wibble(woo(waa))
}
",
        find_position_of("waa").to_selection()
    );
}

#[test]
fn convert_to_pipe_on_the_right_of_binop_does_add_outer_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  \"hello, \" <> wibble(waa)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_comparison_adds_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
pub fn main() {
  wibble(1.0 >=. 0.0, waa)
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_complex_binop_adds_braces() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
fn bug() {
    bool.guard(1 == 2 || 2 == 3, Nil, fn() { Nil })
}
",
        find_position_of("||").to_selection()
    );
}

#[test]
fn convert_to_pipe_with_nested_calls_picks_the_innermost_one() {
    assert_code_action!(
        CONVERT_TO_PIPE,
        "
fn bug() {
    wibble(Wobble(
      field: woo(other_call(last))
    ))
}
",
        find_position_of("woo").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4342
#[test]
fn inline_variable_in_record_update() {
    assert_code_action!(
        INLINE_VARIABLE,
        "
type Couple {
  Couple(l: Int, r: Int)
}

pub fn main() {
  let c1 = Couple(l: 1, r: 1)
  let c2 = Couple(..c1, r: 1)
}
",
        find_position_of("c1,").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4430
#[test]
fn inline_variable_with_record_field() {
    assert_code_action!(
        INLINE_VARIABLE,
        "
type Couple {
  Couple(l: Int, r: Int)
}

pub fn main() {
  let c1 = Couple(l: 1, r: 1)
  let c2 = c1.l
  echo c2
}
",
        find_position_of("c2").nth_occurrence(2).to_selection()
    );
}

#[test]
fn wrap_case_clause_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        "
pub fn f(option) {
  case option {
    Some(content) -> content
    None -> panic
  }
}",
        find_position_of("content").nth_occurrence(2).to_selection()
    );
}

#[test]
fn wrap_nested_case_clause_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        "
pub fn f(result) {
  case result {
    Ok(reresult) -> {
      case reresult {
        Ok(w) -> w
        Error(_) -> panic
      }
    }
    Error(_) -> panic
  }
}",
        find_position_of("w").nth_occurrence(2).to_selection()
    );
}

#[test]
fn wrap_case_clause_with_guard_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        "
pub fn f(option) {
  case option {
    Some(integer) if integer > 0 -> integer
    Some(integer) -> 0
    None -> panic
  }
}",
        find_position_of("integer").nth_occurrence(3).to_selection()
    );
}

#[test]
fn wrap_case_clause_with_multiple_patterns_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        "pub type PokemonType {
  Air
  Water
  Fire
}

  pub fn f(pokemon_type: PokemonType) {
    case pokemon_type {
      Water | Air -> soak()
      Fire -> burn()
    }
  }",
        find_position_of("soak").to_selection()
    );
}

#[test]
fn wrap_case_clause_inside_assignment_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        r#"pub type PokemonType {
  Air
  Water
  Fire
}

  pub fn f(pokemon_type: PokemonType) {
    let damage = case pokemon_type {
      Water -> soak()
      Fire -> burn()
    }

    "Pokemon did " <> damage
  }"#,
        find_position_of("burn").to_selection()
    );
}

#[test]
fn wrap_case_assignment_of_record_access_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        r#"
pub type Record {
  R(left: Int, right: Int)
}

pub fn main() {
  let r = R(1, 2)
  let l = r.left
  l
}
"#,
        find_position_of("left").nth_occurrence(2).to_selection()
    );
}

#[test]
fn do_not_wrap_case_clause_in_block_1() {
    assert_no_code_actions!(
        WRAP_IN_BLOCK,
        "
pub fn f(option) {
  case option {
    Some(content) -> {
      content
    }
    None -> panic
  }
}",
        find_position_of("content").nth_occurrence(2).to_selection()
    );
}

#[test]
fn do_not_wrap_case_clause_in_block_2() {
    assert_no_code_actions!(
        WRAP_IN_BLOCK,
        "
pub fn f(result) {
  case result {
    Ok(reresult) -> {
      case reresult {
        Ok(w) -> {
          w
        }
        Error(_) -> panic
      }
    }
    Error(_) -> panic
  }
}",
        find_position_of("w").nth_occurrence(2).to_selection()
    );
}

#[test]
fn do_not_wrap_case_clause_in_block_3() {
    assert_no_code_actions!(
        WRAP_IN_BLOCK,
        "
pub fn f(option) {
  case option {
    Some(content) -> content
    None -> panic
  }
}",
        find_position_of("Some(content)").to_selection()
    );
}

#[test]
fn wrap_assignment_value_in_block() {
    assert_code_action!(
        WRAP_IN_BLOCK,
        r#"pub fn main() {
  let var = "value"
}"#,
        find_position_of("value").select_until(find_position_of("e").nth_occurrence(2))
    );
}

#[test]
fn do_not_wrap_assignment_value_in_block() {
    assert_no_code_actions!(
        WRAP_IN_BLOCK,
        r#"pub fn main() {
  let var = "value"
}"#,
        find_position_of("var").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4427
#[test]
fn extract_constant_function() {
    assert_no_code_actions!(
        EXTRACT_CONSTANT,
        r#"
fn print(x) {
  Nil
}

pub fn main() {
  print("Hello")
}
"#,
        find_position_of("print").nth_occurrence(2).to_selection()
    );
}

#[test]
fn fix_float_operator_on_ints() {
    let name = "Use `>=`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  1 >=. 2
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn fix_float_operator_on_ints_2() {
    let name = "Use `-`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  1 -. 2
}
"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn fix_float_operator_on_ints_3() {
    let name = "Use `*`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  1 *. wobble()
}

fn wobble() { 3 }
"#,
        find_position_of("*.").to_selection()
    );
}

#[test]
fn fix_int_operator_on_floats() {
    let name = "Use `>=.`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  1.0 >= 2.3
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn fix_int_operator_on_floats_2() {
    let name = "Use `-.`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  1.12 - 2.0
}
"#,
        find_position_of("1").select_until(find_position_of("2.0"))
    );
}

#[test]
fn fix_int_operator_on_floats_3() {
    let name = "Use `*.`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  1.3 * wobble()
}

fn wobble() { 3.2 }
"#,
        find_position_of("*").to_selection()
    );
}

#[test]
fn fix_plus_operator_on_strings() {
    let name = "Use `<>`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  "hello, " + name()
}

fn name() { "Jak" }
"#,
        find_position_of("hello").select_until(find_position_of("name()"))
    );
}

#[test]
fn fix_float_operator_on_ints_in_guards() {
    let name = "Use `>=`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  case todo {
    _ if 1 >=. 2 -> todo
  }
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn fix_float_operator_on_ints_in_guards_2() {
    let name = "Use `-`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  case todo {
    _ if 1 -. 2 -> todo
  }
}
"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn fix_float_operator_on_ints_in_guards_3() {
    let name = "Use `*`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  let wobble = 3
  case todo {
    _ if 1 *. wobble -> todo
  }
}
"#,
        find_position_of("*.").to_selection()
    );
}

#[test]
fn fix_int_operator_on_floats_in_guards() {
    let name = "Use `>=.`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  case todo {
    _ if 1.0 >= 2.3 -> todo
  }
}
"#,
        find_position_of("1").to_selection()
    );
}

#[test]
fn fix_int_operator_on_floats_in_guards_2() {
    let name = "Use `-.`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  case todo {
    _ if 1.12 - 2.0 -> todo
  }
}
"#,
        find_position_of("1").select_until(find_position_of("2.0"))
    );
}

#[test]
fn fix_int_operator_on_floats_in_guards_3() {
    let name = "Use `*.`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  let wobble = 3.2
  case todo {
    _ if 1.3 * wobble -> todo
  }
}
"#,
        find_position_of("*").to_selection()
    );
}

#[test]
fn fix_plus_operator_on_strings_in_guards() {
    let name = "Use `<>`";
    assert_code_action!(
        name,
        r#"
pub fn main() {
  let name = "jak"
  case todo {
    _ if "hello, " + name -> todo
  }
}
"#,
        find_position_of("hello").select_until(find_position_of("name ->"))
    );
}

// https://github.com/gleam-lang/gleam/issues/4454
#[test]
fn unqualify_already_imported_type() {
    let src = "
import wibble.{type Wibble}

pub fn main() -> wibble.Wibble {
  todo
}
";

    assert_code_action!(
        "Unqualify wibble.Wibble",
        TestProject::for_source(src).add_hex_module("wibble", "pub type Wibble"),
        find_position_of("wibble.Wibble").to_selection(),
    );
}

#[test]
fn fill_labels_pattern_constructor() {
    assert_code_action!(
        FILL_LABELS,
        "
pub type Wibble {
  Wibble(a: Int, b: Float, c: String)
  Wobble(d: Bool, e: BitArray, f: List(Result(String, Nil)))
}

pub fn main(w: Wibble) {
  case w {
    Wibble(..) -> todo
    Wobble() -> todo
  }
}
",
        find_position_of("Wobble()").to_selection(),
    );
}

#[test]
fn fill_labels_pattern_constructor_let_assignment() {
    assert_code_action!(
        FILL_LABELS,
        "
pub type Wibble {
  Wibble(a: Int, b: Float, c: String)
}

pub fn main() {
  let Wibble() = todo
}
",
        find_position_of("Wibble()").to_selection(),
    );
}

#[test]
fn fill_labels_pattern_constructor_with_some_labels() {
    assert_code_action!(
        FILL_LABELS,
        "
pub type Wibble {
  Wibble(a: Int, b: Float, c: String)
  Wobble(d: Bool, e: BitArray, f: List(Result(String, Nil)))
}

pub fn main(w: Wibble) {
  case w {
    Wobble(e: <<>>) -> todo
    _ -> todo
  }
}
",
        find_position_of("Wobble(e").to_selection(),
    );
}

#[test]
fn fill_labels_nested_pattern_constructor() {
    assert_code_action!(
        FILL_LABELS,
        "
pub type Wibble {
  Wibble(a: Int, b: Float, c: String)
  Wobble(d: Bool, e: BitArray, f: List(Result(String, Nil)))
}

pub fn main() {
  case todo {
    #([Wobble()], 2, 3) -> todo
    _ -> todo
  }
}
",
        find_position_of("Wobble()").to_selection(),
    );
}

#[test]
// https://github.com/gleam-lang/gleam/issues/4499
fn fill_labels_with_function_with_unlabelled_arguments() {
    assert_no_code_actions!(
        FILL_LABELS,
        "
pub fn main() {
    fold(0, over: [], with: fn(acc, item) { acc + item })
}

pub fn fold(over list, from initial, with fun) { todo }",
        find_position_of("fold").to_selection(),
    );
}

#[test]
fn add_missing_patterns_with_labels() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        "
pub type Wibble {
  Wibble(integer: Int, float: Float)
  Wobble(string: String, bool: Bool)
}

pub fn main(w: Wibble) {
  case w {}
}
",
        find_position_of("case w").select_until(find_position_of("{}")),
    );
}

// https://github.com/gleam-lang/gleam/issues/3628#issuecomment-2543342212
#[test]
fn add_missing_patterns_multibyte_grapheme() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        r#"
// ä
fn wibble() {
  case True {}
}
"#,
        find_position_of("case").select_until(find_position_of("True {"))
    );
}

#[test]
fn add_missing_patterns_needs_to_be_within_the_inexhaustive_case_expression() {
    assert_no_code_actions!(
        ADD_MISSING_PATTERNS,
        r#"
fn wibble() {
  case True {}
}
"#,
        find_position_of("fn").select_until(find_position_of("}"))
    );
}

#[test]
fn add_missing_patterns_fires_for_second_inexhaustive_case_when_first_does_not_contain_cursor() {
    assert_code_action!(
        ADD_MISSING_PATTERNS,
        r#"
pub fn wibble(a: Bool, b: Bool) {
  case a {}
  case b {}
}
"#,
        find_position_of("case")
            .nth_occurrence(2)
            .select_until(find_position_of("b {"))
    );
}

// https://github.com/gleam-lang/gleam/issues/4626
#[test]
fn add_missing_patterns_opaque_type() {
    let src = "
import mod

pub fn main(w: mod.Wibble) {
  case w {}
}
";

    assert_code_action!(
        ADD_MISSING_PATTERNS,
        TestProject::for_source(src).add_hex_module(
            "mod",
            "pub opaque type Wibble { Wibble(Int) Wobble(String) }"
        ),
        find_position_of("{}").to_selection(),
    );
}

#[test]
fn pattern_match_on_variable_does_not_add_patterns_for_internal_type() {
    let src = "
import wibble

pub type Type {
  Type(wibble: wibble.Wibble, list: List(Int))
}

pub fn main(thing: Type) {
  case thing {
    Type(wibble:, ..) -> todo
  }
}
";

    assert_no_code_actions!(
        PATTERN_MATCH_ON_VARIABLE,
        TestProject::for_source(src).add_module(
            "wibble",
            "@internal pub type Wibble { Wibble(Int) Wobble(String) }"
        ),
        find_position_of("wibble").nth_occurrence(3).to_selection(),
    );
}

#[test]
fn pattern_match_on_argument_does_not_add_patterns_for_internal_type() {
    let src = "
import wibble

pub fn main(thing: wibble.Wibble) {}
";

    assert_no_code_actions!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src).add_module(
            "wibble",
            "@internal pub type Wibble { Wibble(Int) Wobble(String) }"
        ),
        find_position_of("thing").to_selection(),
    );
}

#[test]
fn pattern_match_on_argument_adds_patterns_for_internal_type_inside_module_where_it_is_defined() {
    let src = "
@internal
pub type Wibble {
  Wibble(Int)
  Wobble(String)
}

pub fn main(thing: Wibble) {}
";

    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        TestProject::for_source(src),
        find_position_of("thing").to_selection(),
    );
}

#[test]
fn add_missing_patterns_adds_a_discard_for_opaque_type() {
    let src = "
import wibble

pub fn main(w: wibble.Wibble) {
  case w {}
}
";

    assert_code_action!(
        ADD_MISSING_PATTERNS,
        TestProject::for_source(src).add_module(
            "wibble",
            "@internal pub type Wibble { Wibble(Int) Wobble(String) }"
        ),
        find_position_of("{}").to_selection(),
    );
}

#[test]
fn add_missing_patterns_adds_a_discard_for_opaque_type_1() {
    let src = "
import wibble

pub type Type {
  Type(wibble: wibble.Wibble, list: List(Int))
}

pub fn main(thing: Type) {
  case thing {}
}
";

    assert_code_action!(
        ADD_MISSING_PATTERNS,
        TestProject::for_source(src).add_module(
            "wibble",
            "@internal pub type Wibble { Wibble(Int) Wobble(String) }"
        ),
        find_position_of("{}").to_selection(),
    );
}

#[test]
fn add_missing_patterns_adds_a_discard_for_opaque_type_2() {
    let src = "
import wibble

pub type Type {
  Type(wibble.Wibble)
}

pub fn main(thing: Type) {
  case thing {}
}
";

    assert_code_action!(
        ADD_MISSING_PATTERNS,
        TestProject::for_source(src).add_module(
            "wibble",
            "@internal pub type Wibble { Wibble(Int) Wobble(String) }"
        ),
        find_position_of("{}").to_selection(),
    );
}

#[test]
fn add_missing_patterns_adds_patterns_for_internal_type_inside_same_module_where_it_is_defined() {
    let src = "
@internal
pub type Wibble {
  Wibble(Int)
  Wobble(String)
}

pub fn main(thing: Wibble) {
  case thing {}
}
";

    assert_code_action!(
        ADD_MISSING_PATTERNS,
        TestProject::for_source(src),
        find_position_of("thing").nth_occurrence(2).to_selection(),
    );
}

// https://github.com/gleam-lang/gleam/issues/4653
#[test]
fn generate_function_capture() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
fn map(list: List(a), f: fn(a) -> b) -> List(b) {
  todo
}

pub fn main() {
  map([1, 2, 3], add(_, 1))
}
",
        find_position_of("add").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4660#issuecomment-2932371619
#[test]
fn inline_variable_label_shorthand() {
    assert_code_action!(
        INLINE_VARIABLE,
        "
pub type Example {
  Example(sum: Int, nil: Nil)
}

pub fn main() {
  let sum = 1 + 1

  Example(Nil, sum:)
}
",
        find_position_of("sum = ").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4660
#[test]
fn no_inline_variable_action_for_parameter() {
    assert_no_code_actions!(
        INLINE_VARIABLE,
        "
pub fn main() {
  let x = fn(something) {
    something
  }

  x
}
",
        find_position_of("something")
            .nth_occurrence(2)
            .to_selection()
    );
}

#[test]
fn no_inline_variable_action_when_spanning_multiple_items() {
    assert_no_code_actions!(
        INLINE_VARIABLE,
        "
pub fn main(x: Int, y: Int) {
  let a = 1
  let b = 2
  main(a, b)
}
",
        find_position_of("main")
            .nth_occurrence(2)
            .select_until(find_position_of(")").nth_occurrence(2))
    );
}

#[test]
fn no_inline_variable_action_for_use_pattern() {
    assert_no_code_actions!(
        INLINE_VARIABLE,
        "
pub fn main() {
  let x = {
    use something <- todo
    something
  }

  x
}
",
        find_position_of("something").to_selection()
    );
}

#[test]
fn no_inline_variable_action_for_case_pattern() {
    assert_no_code_actions!(
        INLINE_VARIABLE,
        "
pub fn main() {
  let x = case todo {
    something -> something
  }

  x
}
",
        find_position_of("something")
            .nth_occurrence(2)
            .to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4675
#[test]
fn extract_variable_use() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        "
pub fn main() {
  #({
    use <- todo
    todo
  })
}
  ",
        find_position_of("use").to_selection()
    );
}

#[test]
fn extract_variable_in_anonymous_fn_in_argument() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "fn map(value, fn_over_value) { todo }

pub fn main() {
  1
  |> Ok
  |> map(fn(value) { value + 2 })
}",
        find_position_of("2").to_selection()
    );
}

#[test]
fn extract_variable_starting_pipeline_steps() {
    assert_code_action!(
        EXTRACT_VARIABLE,
        "fn map(value, fn_over_value) { todo }

pub fn main() {
  1
  |> Ok
  |> map(fn(value) { value + 2 })
}",
        find_position_of("1").select_until(find_position_of("Ok"))
    );
}

#[test]
fn do_not_extract_top_level_variable_in_anonymous_fn_in_argument() {
    assert_no_code_actions!(
        EXTRACT_VARIABLE,
        "fn map(value, fn_over_value) { todo }

pub fn main() {
  1
  |> Ok
  |> map(fn(value) { value + 1 })
}",
        find_position_of("value").nth_occurrence(4).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4739
#[test]
fn do_not_import_internal_modules() {
    const IMPORT_MODULE: &str = "Import `package/internal`";
    let code = "
pub fn main() {
  internal.some_internal_function()
}
";

    assert_no_code_actions!(
        IMPORT_MODULE,
        TestProject::for_source(code).add_package_module(
            "package",
            "package/internal",
            "pub fn some_internal_function() { todo }"
        ),
        find_position_of("internal").to_selection()
    );
}

#[test]
fn import_internal_module_from_same_package() {
    let code = "
pub fn main() {
  internal.some_internal_function()
}
";

    assert_code_action!(
        "Import `app/internal`",
        TestProject::for_source(code).add_package_module(
            "app",
            "app/internal",
            "pub fn some_internal_function() { todo }"
        ),
        find_position_of("internal").to_selection()
    );
}

#[test]
fn remove_block_1() {
    assert_code_action!(
        REMOVE_BLOCK,
        "pub fn main() {
    { 1 }
}
",
        find_position_of("1").to_selection()
    );
}

#[test]
fn remove_block_2() {
    assert_code_action!(
        REMOVE_BLOCK,
        "pub fn main() {
    { main() <> 2 }
}
",
        find_position_of("}").to_selection()
    );
}

#[test]
fn remove_block_3() {
    assert_code_action!(
        REMOVE_BLOCK,
        "pub fn main() {
    case 1 {
      _ -> { main() <> 2 }
    }
}
",
        find_position_of("{").nth_occurrence(3).to_selection()
    );
}

#[test]
fn remove_block_triggers_on_the_innermost_selected_block() {
    assert_code_action!(
        REMOVE_BLOCK,
        "pub fn main(x) {
    {
      main({
        1
      })
    }
}
",
        find_position_of("1").to_selection()
    );
}

#[test]
fn remove_block_does_not_unwrap_a_let_assignment() {
    assert_no_code_actions!(
        REMOVE_BLOCK,
        "pub fn main(x) {
    {
      let a = 1
    }
}
",
        find_position_of("let").to_selection()
    );
}

#[test]
fn remove_block_unwraps_a_single_expression_in_a_binop() {
    assert_code_action!(
        REMOVE_BLOCK,
        "pub fn main(x) {
    { main(1) } * 3
}
",
        find_position_of("main").nth_occurrence(2).to_selection()
    );
}

#[test]
fn remove_block_does_not_unwrap_a_binop() {
    assert_no_code_actions!(
        REMOVE_BLOCK,
        "pub fn main(x) {
    { 1 * 2 } + 3
}
",
        find_position_of("1").to_selection()
    );
}

#[test]
fn remove_block_does_not_unwrap_a_block_with_multiple_statements() {
    assert_no_code_actions!(
        REMOVE_BLOCK,
        "pub fn main(x) {
    {
      main(1)
      main(2)
    }
}
",
        find_position_of("1").to_selection()
    );
}

#[test]
fn remove_opaque_from_private_type() {
    assert_code_action!(
        REMOVE_OPAQUE_FROM_PRIVATE_TYPE,
        "opaque type Wibble {
  Wobble
}
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn allow_further_pattern_matching_on_let_tuple_destructuring() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(x) {
  let #(one, other) = #(Ok(1), Error(Nil))
}
",
        find_position_of("one").to_selection()
    );
}

#[test]
fn allow_further_pattern_matching_on_let_record_destructuring() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(x) {
  let Wibble(field:) = Wibble(Ok(Nil))
}

pub type Wibble { Wibble(field: Result(Nil, String)) }
",
        find_position_of("field").to_selection()
    );
}

#[test]
fn allow_further_pattern_matching_on_asserted_result() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(x) {
  let assert Ok(one) = Ok(Error(Nil))
}
",
        find_position_of("one").to_selection()
    );
}

#[test]
fn allow_further_pattern_matching_on_asserted_list() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(x) {
  let assert [first, ..] = [Ok(Nil), ..todo]
  todo
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn pattern_match_on_list_variable() {
    assert_code_action!(
        PATTERN_MATCH_ON_ARGUMENT,
        "pub fn main(a_list: List(a)) {
  todo
}",
        find_position_of("a_list").to_selection()
    );
}

#[test]
fn pattern_match_on_list_tail() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(a_list: List(a)) {
  case a_list {
    [] -> todo
    [first, ..rest] -> todo
  }
}",
        find_position_of("rest").to_selection()
    );
}

#[test]
fn pattern_match_on_list_tail_with_strange_whitespace() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(a_list: List(a)) {
  case a_list {
    [] -> todo
    [first, ..        rest] -> todo
  }
}",
        find_position_of("        ").to_selection()
    );
}

#[test]
fn pattern_match_on_list_tail_used_in_a_branch() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(a_list: List(a)) {
  case a_list {
    [] -> todo
    [first, ..rest] -> rest
  }
}",
        find_position_of("rest").to_selection()
    );
}

#[test]
fn pattern_match_on_list_tail_with_shadowed_name() {
    assert_code_action!(
        PATTERN_MATCH_ON_VARIABLE,
        "pub fn main(a_list: List(a)) {
  case a_list {
    [] -> todo
    [rest, ..else_] -> todo
  }
}",
        find_position_of("else_").to_selection()
    );
}

#[test]
fn pattern_match_on_discard_pattern_in_branch() {
    assert_code_action!(
        PATTERN_MATCH_ON_VALUE,
        "pub fn main(x: Result(List(a), Nil)) {
  case x {
    Error(Nil) -> todo
    Ok(_) -> todo
  }
}",
        find_position_of("_").to_selection()
    );
}

#[test]
fn cannot_pattern_match_on_discard_on_the_left_of_an_assignment() {
    assert_no_code_actions!(
        PATTERN_MATCH_ON_VALUE,
        "pub fn main(x: Result(List(a), Nil)) {
  let _ = x
}",
        find_position_of("_").to_selection()
    );
}

#[test]
fn cannot_pattern_match_on_discard_on_the_left_of_a_use() {
    assert_no_code_actions!(
        PATTERN_MATCH_ON_VALUE,
        "pub fn main() {
  use _ <- wibble()
}

fn wibble(fun: fn(Result(Int, Nil)) -> Nil) {
  todo
}
",
        find_position_of("_").to_selection()
    );
}

#[test]
fn collapse_nested_case() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    Ok(var) -> case var {
      1 -> 2
      2 -> 4
      _ -> -1
    }
    _ -> todo
  }
}",
        find_position_of("var").to_selection()
    );
}

#[test]
fn collapse_nested_case_works_with_blocks() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    Ok(var) -> {
      case var {
        1 -> 2
        2 -> 4
        _ -> -1
      }
    }
    _ -> todo
  }
}",
        find_position_of("var").to_selection()
    );
}

#[test]
fn collapse_nested_case_works_with_patterns_defining_multiple_variables() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    Wibble(var, var2) ->
      case var {
        1 -> 2
        2 -> 4
        _ -> -1
      }

    Wobble -> todo
  }
}

pub type Wibble {
  Wibble(Int, String)
  Wobble
}
",
        find_position_of("var").to_selection()
    );
}

#[test]
fn collapse_nested_case_does_not_remove_labels() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    Wibble(field2:, field: wibble) ->
      case wibble {
        1 -> 2
        2 -> 4
        _ -> -1
      }

    Wobble -> todo
  }
}

pub type Wibble {
  Wibble(field: Int, field2: String)
  Wobble
}
",
        find_position_of("field").to_selection()
    );
}

#[test]
fn collapse_nested_case_does_not_remove_labels_with_shorthand_syntax() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    Wibble(field2:, field:) ->
      case field {
        1 -> 2
        2 -> 4
        _ -> -1
      }

    Wobble -> todo
  }
}

pub type Wibble {
  Wibble(field: Int, field2: String)
  Wobble
}
",
        find_position_of("field").to_selection()
    );
}

#[test]
fn collapse_nested_case_works_with_alternative_patterns() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    [first, ..rest] ->
      case first {
        1 | 2 -> True
        3 | 4 | 5 -> False
        _ -> False
      }

    [] -> True
  }
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn collapse_nested_case_aliases_variable_if_it_is_used() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    [first, ..rest] ->
      case first {
        1 | 2 -> first
        3 | 4 | 5 -> 5
        _ -> 0
      }

    [] -> -1
  }
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn collapse_nested_case_does_not_ignore_outer_guards() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    [first, ..rest] if True ->
      case first {
        1 -> 1.1
        _ -> 0.0 *. 10.0
      }

    [] -> 1.1
  }
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn collapse_nested_case_does_not_ignore_inner_guards() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    [first, ..rest] ->
      case first {
        1 -> 1.1
        _ if True -> 0.0 *. 10.0
        _ -> 0.0
      }

    [] -> 1.1
  }
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn collapse_nested_case_combines_inner_and_outer_guards() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    [first, ..rest] if False ->
      case first {
        1 if False -> 1.1
        _ if True -> 0.0 *. 10.0
        _ -> 0.0
      }

    [] -> 1.1
  }
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn collapse_nested_case_combines_inner_and_outer_guards_and_adds_parentheses_when_needed() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        "pub fn main(x) {
  case x {
    [first, ..rest] if False || True ->
      case first {
        1 if False && True -> 1.1
        _ if True || False -> 0.0 *. 10.0
        _ -> 0.0
      }

    [] -> 1.1
  }
}
",
        find_position_of("first").to_selection()
    );
}

#[test]
fn collapse_nested_case_combines_list_with_unformatted_tail() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        r#"pub fn main(elems: List(String)) {
  case elems {
    [first, .. rest_of_list] ->
      case rest_of_list {
        [] -> 0
        ["first"] -> 1
        [_, "second"] -> 2
        [_, "second", "third", _] -> 4
        _ -> -1
      }
    _ -> -1
  }
}"#,
        find_position_of("rest").to_selection()
    );
}

#[test]
fn collapse_nested_case_combines_list_with_tail() {
    assert_code_action!(
        COLLAPSE_NESTED_CASE,
        r#"pub fn main(elems: List(List(Int))) {
  case elems {
    [] -> 0
    [_, ..tail] ->
      case tail {
        [] -> -1
        [[1]] -> 1
        [_, [3, 4]] -> 3
        [_, _, [5, 6, 7], _] -> 5
        tail_list -> {
            echo tail_list
            -1
        }
      }
    _ -> -1
  }
}"#,
        find_position_of("tail").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/3786
#[test]
fn type_variables_from_other_functions_do_not_change_annotations() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        "
fn wibble(a: a, b: b, c: c) -> d { todo }

fn pair(a, b) {
  #(a, b)
}
",
        find_position_of("pair").to_selection()
    );
}

#[test]
fn type_variables_from_other_functions_do_not_change_annotations_constant() {
    assert_code_action!(
        ADD_ANNOTATION,
        "
fn wibble(a: a, b: b, c: c) -> d { todo }

const empty = []
",
        find_position_of("empty").to_selection()
    );
}

#[test]
fn type_variables_are_not_duplicated_when_adding_annotations() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        "
fn wibble(a: a, b: b, c: c) -> d { todo }

fn many_args(a, b, c, d: d, e: a, f, g) {
  todo
}
",
        find_position_of("many_args").to_selection()
    );
}

#[test]
fn type_variables_in_let_bindings_are_considered_when_adding_annotations() {
    assert_code_action!(
        ADD_ANNOTATIONS,
        "
fn wibble(a, b, c) {
  let x: a = todo
  fn(a: b, b: c) -> d {
    todo
  }
}
",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn generated_function_annotations_are_not_affected_by_other_functions() {
    assert_code_action!(
        GENERATE_FUNCTION,
        "
fn wibble(a: a, b: b, c: c) -> d { todo }

pub fn main() {
  let x = todo
  let y = todo
  let #(a, b) = something(x, y)
  b
}
",
        find_position_of("something").to_selection()
    );
}

#[test]
fn generate_function_in_other_module() {
    let src = "
import wibble

pub fn main() {
  wibble.wibble()
  wibble.wobble()
}
";

    assert_code_action!(
        GENERATE_FUNCTION,
        TestProject::for_source(src).add_module("wibble", "pub fn wibble() {}"),
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn generate_function_is_not_offered_for_variants() {
    assert_no_code_actions!(
        GENERATE_FUNCTION,
        "
pub type Wibble

pub fn main() -> Wibble {
  Wobble(1)
}
",
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn generating_function_in_other_module_uses_local_names() {
    let src = r#"
import wibble

pub fn main() -> List(Nil) {
  wibble.wibble(1, #(True, "Hello"))
}
"#;

    assert_code_action!(
        GENERATE_FUNCTION,
        TestProject::for_source(src).add_module(
            "wibble",
            "import gleam.{type Int as Number, type Bool as Boolean, type String as Text, type Nil as Nothing}"
        ),
        find_position_of("wibble(").to_selection()
    );
}

#[test]
fn generating_function_in_other_module_uses_labels() {
    let src = r#"
import wibble

pub fn main() {
  wibble.wibble("Unlabelled", int: 1, bool: True)
}
"#;

    assert_code_action!(
        GENERATE_FUNCTION,
        TestProject::for_source(src).add_module("wibble", ""),
        find_position_of("wibble(").to_selection()
    );
}

#[test]
fn no_code_action_to_generate_existing_function_in_other_module() {
    let src = r#"
import wibble

pub fn main() {
  wibble.wibble(1, 2, 3)
}
"#;

    assert_no_code_actions!(
        GENERATE_FUNCTION,
        TestProject::for_source(src).add_module("wibble", "pub fn wibble(a, b, c) { a + b + c }"),
        find_position_of("wibble(").to_selection()
    );
}

#[test]
fn do_not_generate_function_in_other_package() {
    let src = r#"
import maths

pub fn main() {
  maths.add(1, 2)
  maths.subtract(1, 2)
}
"#;

    assert_no_code_actions!(
        GENERATE_FUNCTION,
        TestProject::for_source(src).add_dep_module("maths", "pub fn add(a, b) { a + b }"),
        find_position_of("subtract").to_selection()
    );
}

#[test]
fn remove_unreachable_clauses() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    Ok(n) -> 1
    Ok(_) -> 2
    Error(_) -> todo
    Ok(1) -> 3
  }
}
",
        find_position_of("Ok(1)").to_selection()
    );
}

#[test]
fn remove_unreachable_clauses_removes_alternative_patterns() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    Ok(n) -> 1
    Ok(1) -> 3
    Error(_) | Ok(_) -> todo
  }
}
",
        find_position_of("Ok(1)").to_selection()
    );
}

#[test]
fn remove_unreachable_clauses_removes_multiple_alternative_patterns_at_the_start_of_branch() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    Ok(n) -> 1
    Ok(1) -> 3
    Ok(_) | Ok(_) | Ok(_) | Error(_) -> todo
  }
}
",
        find_position_of("Ok(1)").to_selection()
    );
}

#[test]
fn remove_unreachable_clauses_removes_multiple_alternative_patterns_at_the_end_of_branch() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    Ok(n) -> 1
    Ok(1) -> 3
    Error(_) | Ok(_) | Ok(_) | Ok(_) -> todo
  }
}
",
        find_position_of("Ok(1)").to_selection()
    );
}

#[test]
fn remove_unreachable_clauses_removes_multiple_alternative_patterns_in_the_middle_of_branch() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    1 -> todo
    2 -> todo
    3 | 3 | 3 | 3 | 4 -> todo
  }
}
",
        find_position_of("3").nth_occurrence(2).to_selection()
    );
}

#[test]
fn remove_unreachable_clauses_with_mix_of_reachable_and_unreachables() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    1 -> todo
    2 -> todo
    3 | 3 | 3 | 4 | 3 | 5 -> todo
  }
}
",
        find_position_of("3").nth_occurrence(2).to_selection()
    );
}

#[test]
fn remove_unreachable_clauses_can_be_triggered_from_alternative_pattern() {
    assert_code_action!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    Ok(n) -> 1
    Error(_) | Ok(_) -> 3
    Ok(1) -> todo
  }
}
",
        find_position_of("Ok(_)").to_selection()
    );
}

#[test]
fn remove_unreachable_branches_does_not_pop_up_if_all_branches_are_reachable() {
    assert_no_code_actions!(
        REMOVE_UNREACHABLE_CLAUSES,
        "pub fn main(x) {
  case x {
    Ok(n) -> 1
    Error(_) -> todo
  }

  case x {
    Ok(n) -> todo
    Ok(_) -> todo
    _ -> todo
  }
}
",
        find_position_of("Ok(n)").to_selection()
    );
}

#[test]
fn add_type_annotations_public_alias_to_internal_type_aliased_module() {
    let src = "
import package as pkg

pub fn main() {
  pkg.make_wibble()
}
";

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src)
            .add_package_module(
                "package",
                "package",
                "
import package/internal

pub type Wibble = internal.Wibble

pub fn make_wibble() {
  internal.Wibble
}
"
            )
            .add_package_module("package", "package/internal", "pub type Wibble { Wibble }"),
        find_position_of("main").to_selection(),
    );
}

// https://github.com/gleam-lang/gleam/issues/3898
#[test]
fn add_type_annotations_public_alias_to_internal_type() {
    let src = "
import package

pub fn main() {
  package.make_wibble()
}
";

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src)
            .add_package_module(
                "package",
                "package",
                "
import package/internal

pub type Wibble = internal.Wibble

pub fn make_wibble() {
  internal.Wibble
}
"
            )
            .add_package_module("package", "package/internal", "pub type Wibble { Wibble }"),
        find_position_of("main").to_selection(),
    );
}

#[test]
fn add_type_annotations_public_alias_to_internal_generic_type() {
    let src = "
import package

pub fn main() {
  package.make_wibble(10)
}
";

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src)
            .add_package_module(
                "package",
                "package",
                "
import package/internal

pub type Wibble(a, b) = internal.Wibble(a, b)

pub fn make_wibble(x) {
  internal.Wibble(x)
}
"
            )
            .add_package_module(
                "package",
                "package/internal",
                "pub type Wibble(a, b) { Wibble(a) }"
            ),
        find_position_of("main").to_selection(),
    );
}

#[test]
fn add_type_annotations_uses_internal_name_for_same_package() {
    let src = "
import thepackage/internal

pub fn main() {
  internal.Constructor
}
";

    assert_code_action!(
        ADD_ANNOTATION,
        TestProject::for_source(src)
            .add_module(
                "thepackage/internal",
                "
pub type Internal { Constructor }
"
            )
            .add_module(
                "thepackage/external",
                "
import thepackage/internal

pub type External = internal.Internal
"
            ),
        find_position_of("main").to_selection(),
    );
}

#[test]
fn add_omitted_labels_in_function_call() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  labelled(1, 2)
}

pub fn labelled(a a, b b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_in_function_call_with_some_labels() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  labelled(1, 2)
}

pub fn labelled(a, b b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_in_function_call_uses_shorthand_syntax() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  let a = 1
  labelled(a, 2)
}

pub fn labelled(a a, b b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_works_with_innermost_function_call() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  let a = 1
  labelled(a, labelled(1, 2))
}

pub fn labelled(a a, b b) { todo }
    ",
        find_position_of("labelled")
            .nth_occurrence(2)
            .to_selection(),
    );
}

#[test]
fn add_omitted_labels_works_with_constructors_calls() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  Labelled(1, 2)
}

pub type Labelled {
  Labelled(Int, b: Int)
}
    ",
        find_position_of("Labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_works_with_constructors_calls_with_some_labels_1() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  labelled(3, 1, b: 2)
}

pub fn labelled(a a, b b, c c) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_works_with_constructors_calls_with_some_labels() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  let a = 1
  labelled(a, b: 2)
}

pub fn labelled(a a, b b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_works_on_call_with_wrongly_placed_labels() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  labelled(3, b: 2, 1)
}

pub fn labelled(a a, b b, c c) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_does_not_work_on_call_with_wrong_labels_2() {
    assert_no_code_actions!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  labelled(3, 1, d: 2)
}

pub fn labelled(a a, b b, c c) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_does_not_pop_up_if_called_function_has_no_labels() {
    assert_no_code_actions!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  let a = 1
  labelled(a, 2)
}

pub fn labelled(a, b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_does_not_label_piped_argument() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  1 |> labelled(2)
}

pub fn labelled(a a, b b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_does_not_label_use() {
    assert_code_action!(
        ADD_OMITTED_LABELS,
        "
pub fn main() {
  use <- labelled(1)
  todo
}

pub fn labelled(a a, b b) { todo }
    ",
        find_position_of("labelled").to_selection(),
    );
}

#[test]
fn add_omitted_labels_not_offered_record_with_all_labels() {
    assert_no_code_actions!(
        ADD_OMITTED_LABELS,
        r#"type User { User(name: String, id: Int) }

fn go() { User(name: "", id: 0) }"#,
        find_position_of("User").nth_occurrence(3).to_selection()
    );
}

#[test]
fn add_omitted_labels_not_offered_function_with_all_available_labels() {
    assert_no_code_actions!(
        ADD_OMITTED_LABELS,
        r#"fn go() { partially_labelled(1, b: 2) }

fn partially_labelled(a, b b) { todo }"#,
        find_position_of("partially_labelled").to_selection()
    );
}

#[test]
fn add_omitted_labels_not_offered_piped_function_with_all_available_labels() {
    assert_no_code_actions!(
        ADD_OMITTED_LABELS,
        r#"fn go() { 1 |> partially_labelled(b: 2) }

fn partially_labelled(a, b b) { todo }"#,
        find_position_of("partially_labelled").to_selection()
    );
}

#[test]
fn add_omitted_labels_not_offered_piped_function() {
    assert_no_code_actions!(
        ADD_OMITTED_LABELS,
        r#"fn go() { 1 |> labelled(b: 2) }

fn labelled(a a, b b) { todo }"#,
        find_position_of("labelled").to_selection()
    );
}

#[test]
fn extract_function() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let result = {
    let a = 10 + a
    let b = 10 + b
    a * b
  }
  result + 3
}
",
        find_position_of("{")
            .nth_occurrence(2)
            .select_until(find_position_of("}"))
    );
}

#[test]
fn extract_function_with_selected_expression_in_statement() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let result = call(a, [])
  result + 3
}
",
        find_position_of("call").select_until(find_position_of("[]"))
    );
}

#[test]
fn extract_function_with_selected_pipeline_expression_in_statement() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let result =
    wibble
    |> wobble
    |> woo

  result + 3
}
",
        find_position_of("wibble").select_until(find_position_of("woo"))
    );
}

#[test]
fn extract_function_with_assignment_expression_and_multiple_assignments() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let result =
    wibble
    |> wobble
    |> woo

  let a = result + 2

  a + 3
}
",
        find_position_of("wibble").select_until(find_position_of("2"))
    );
}

#[test]
fn extract_function_inside_anonymous_function_returning_value() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn wibble() {
  let wobble = fn() {
    let random_number = 4
    random_number * 42
  }
}
"#,
        find_position_of("random_number")
            .nth_occurrence(2)
            .select_until(find_position_of("42")),
    );
}

#[test]
fn extract_function_after_anonymous_function() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn wibble() {
  let wobble = fn() {
    let random_number = 4
    random_number * 42
  }
  wobble() / 22
}
"#,
        find_position_of("wobble()").select_until(find_position_of("22").under_last_char()),
    );
}

#[test]
fn extract_function_first_statement_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
    use wobble <- result.map(todo)
    echo wobble as "1"
    echo wobble as "2"
    echo wobble as "3"
    echo wobble as "4"
}
"#,
        find_position_of("echo").select_until(find_position_of("1\""))
    );
}

#[test]
fn extract_function_second_statement_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
    use wobble <- result.map(todo)
    echo wobble as "1"
    echo wobble as "2"
    echo wobble as "3"
    echo wobble as "4"
}
"#,
        find_position_of("echo")
            .nth_occurrence(2)
            .select_until(find_position_of("2\""))
    );
}

#[test]
fn extract_function_last_statement_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
    use wobble <- result.map(todo)
    echo wobble as "1"
    echo wobble as "2"
    echo wobble as "3"
    echo wobble as "4"
}
"#,
        find_position_of("echo")
            .nth_occurrence(4)
            .select_until(find_position_of("4\""))
    );
}

#[test]
fn extract_function_first_few_statements_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
  use wobble <- result.map(todo)
  echo wobble as "1"
  echo wobble as "2"
  echo wobble as "3"
  echo wobble as "4"
}
"#,
        find_position_of("echo").select_until(find_position_of("2\""))
    );
}

#[test]
fn extract_function_middle_few_statements_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
  use wobble <- result.map(todo)
  echo wobble as "1"
  echo wobble as "2"
  echo wobble as "3"
  echo wobble as "4"
}
"#,
        find_position_of("echo")
            .nth_occurrence(2)
            .select_until(find_position_of("3\""))
    );
}

#[test]
fn extract_function_last_few_statements_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
  use wobble <- result.map(todo)
  echo wobble as "1"
  echo wobble as "2"
  echo wobble as "3"
  echo wobble as "4"
}
"#,
        find_position_of("echo")
            .nth_occurrence(3)
            .select_until(find_position_of("4\""))
    );
}

#[test]
fn extract_function_all_statements_inside_of_use() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn wibble() {
  use wobble <- result.map(todo)
  echo wobble as "1"
  echo wobble as "2"
  echo wobble as "3"
  echo wobble as "4"
}
"#,
        find_position_of("echo").select_until(find_position_of("4\""))
    );
}

#[test]
fn extract_function_from_statements() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let a = 10 + a
  let b = 10 + b
  let result = a * b
  result + 3
}
",
        find_position_of("let").select_until(find_position_of("* b"))
    );
}

#[test]
fn extract_function_which_use_variables_defined_in_the_extracted_span() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let new_a = 10 + a
  let new_b = 10 + b
  let result = new_a * new_b
  result + 3
}
",
        find_position_of("let").select_until(find_position_of("* new_b"))
    );
}

#[test]
fn extract_function_which_use_variables_shadowed_in_an_inner_scope() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let first_part = {
    let a = a + 10
    let b = b + 10
    a * b
  }
  let result = first_part + a * b
  result + 3
}
",
        find_position_of("let").select_until(find_position_of("+ a * b"))
    );
}

#[test]
fn extract_function_which_uses_multiple_extracted_variables() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let wibble = a + b
  let wobble = a * b
  wobble / wibble
}
",
        find_position_of("let").select_until(find_position_of("* b"))
    );
}

#[test]
fn extract_function_which_uses_no_extracted_variables() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let x = a + b
  echo x
  a
}
",
        find_position_of("let").select_until(find_position_of("echo x"))
    );
}

#[test]
fn extract_function_which_uses_variable_in_guard() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn do_things(a, b) {
  let result = case Nil {
    _ if a > b -> 17
    _ if a < b -> 12
    _ -> panic
  }

  result % 4
}
",
        find_position_of("case").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_function_which_uses_variable_in_bit_array_pattern() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn main() {
  let bits = todo
  let size = todo

  let segment = case bits {
    <<x:size(size), _:bits>> -> Ok(x)
    _ -> Error(Nil)
  }

  case segment {
    Ok(value) -> echo value
    Error(_) -> panic
  }
}
",
        find_position_of("case").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_function_which_uses_constant() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
const pi = 3.14

pub fn main() {
  let radius = 4.5

  let circumference = radius *. pi *. 2.0

  echo circumference
}
",
        find_position_of("radius *.").select_until(find_position_of("2.0"))
    );
}

#[test]
fn extract_function_which_uses_constant_in_guard() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
const pi = 3.14

pub fn main() {
  let value = 3.15

  let string = case value {
    0.0 -> "Zero"
    1.0 -> "One"
    _ if value == pi -> "PI"
    _ -> "Something else"
  }

  echo string
}
"#,
        find_position_of("case").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_function_selecting_space_in_between_let_and_value_does_not_extract_assignment() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let basically_pi =
    echo 3.15
}
"#,
        find_position_of("    echo 3.15").select_until(find_position_of("5"))
    );
}

#[test]
fn extract_function_selecting_space_in_between_let_and_value_does_not_extract_assignment_2() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let basically_pi = echo 3.15
}
"#,
        find_position_of(" echo 3.15").select_until(find_position_of("5"))
    );
}

#[test]
fn no_extract_function_selecting_multiple_case_branches() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
const pi = 3.14

pub fn main() {
  let value = 3.15

  let string = case value {
    0.0 -> "Zero"
    1.0 -> "One"
    _ -> "Something else"
  }

  echo string
}
"#,
        find_position_of("0.0").select_until(find_position_of("else"))
    );
}

#[test]
fn no_extract_function_selecting_case_branch_pattern() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
const pi = 3.14

pub fn main() {
  let value = 3.15

  let string = case value {
    0.0 -> "Zero"
    1.0 -> "One"
    _ -> "Something else"
  }

  echo string
}
"#,
        find_position_of("0.0").select_until(find_position_of("Zero").under_last_char())
    );
}

#[test]
fn no_extract_function_selecting_case_branch_guard() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
const pi = 3.14

pub fn main() {
  let value = 3.15

  let string = case value {
    0.0 if True -> "Zero"
    1.0 -> "One"
    _ -> "Something else"
  }

  echo string
}
"#,
        find_position_of("True")
            .under_char('u')
            .select_until(find_position_of("Zero").under_last_char())
    );
}

#[test]
fn extract_use_inside_function() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn wibble(f) { todo }

pub fn main() {
  use a <- wibble()
  Ok(Nil)
}
"#,
        find_position_of("use").select_until(find_position_of("<-"))
    );
}

#[test]
fn extract_use_inside_block() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn wibble(f) -> Int { todo }

pub fn main() {
  let wobble = {
    use a <- wibble()
    Ok(Nil)
  }

  wobble
}
"#,
        find_position_of("use").select_until(find_position_of("Nil)"))
    );
}

#[test]
fn extract_use_with_some_statements_before() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn wibble(f) { todo }

pub fn main() {
  let a = wibble(todo)
  use a <- wibble()
  Ok(Nil)
}
"#,
        find_position_of("let").select_until(find_position_of("use"))
    );
}

#[test]
fn extract_use_including_some_statements_after() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn wibble(f) { todo }

pub fn main() {
  let wobble = {
    use a <- wibble()
    Ok(Nil)
  }
  wibble(panic)

  wobble
}
"#,
        find_position_of("let").select_until(find_position_of("panic)"))
    );
}

#[test]
fn extract_entire_pipeline() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
}

fn wibble(_) { 1 }
fn wobble(_) { 1.0 }
"#,
        find_position_of("True").select_until(find_position_of("wobble"))
    );
}

#[test]
fn extract_starting_steps_of_pipeline() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
}

fn wibble(_) { 1 }
fn wobble(_) { 1.0 }
"#,
        find_position_of("True").select_until(find_position_of("wibble"))
    );
}

#[test]
fn extract_starting_steps_of_pipeline_with_argument() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let something = 1

  True
  |> wibble(something)
  |> wobble
}

fn wibble(_, _) { 1 }
fn wobble(_) { 1.0 }
"#,
        find_position_of("True").select_until(find_position_of("wibble"))
    );
}

#[test]
fn extract_final_steps_of_pipeline() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
}

fn wibble(_) { 1 }
fn wobble(_) { 1.0 }
"#,
        find_position_of("wibble").select_until(find_position_of("wobble"))
    );
}

#[test]
fn extract_argument_inside_pipeline_step() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  1
  |> wibble(fn(value, _message) { value + 1 })
  |> wobble
}

fn wibble(value, f) { f(value, Nil) }
fn wobble(_) { 1.0 }
"#,
        find_position_of("fn(value").select_until(find_position_of("})").under_char(')'))
    );
}

#[test]
fn extract_final_steps_of_pipeline_with_arguments() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let something = 1

  True
  |> wibble
  |> wobble(something)
}

fn wibble(_) { 1 }
fn wobble(_, _) { 1.0 }
"#,
        find_position_of("wibble").select_until(find_position_of("wobble"))
    );
}

#[test]
fn extract_middle_steps_of_pipeline() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
  |> woo
}

fn wibble(_) { 1 }
fn wobble(_) { 1.0 }
fn woo(_) { [] }
"#,
        find_position_of("wibble").select_until(find_position_of("wobble"))
    );
}

#[test]
fn extract_middle_steps_of_pipeline_with_arguments() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let something = 1

  True
  |> wibble(1)
  |> wobble(something)
  |> woo
}

fn wibble(_, _) { 1 }
fn wobble(_, _) { 1.0 }
fn woo(_) { [] }
"#,
        find_position_of("wibble").select_until(find_position_of("wobble"))
    );
}

#[test]
fn cannot_extract_a_single_starting_step_as_function() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
  |> woo
}

fn wibble(_, _) { 1 }
fn wobble(_, _) { 1.0 }
fn woo(_) { [] }
"#,
        find_position_of("True").to_selection()
    );
}

#[test]
fn cannot_extract_a_single_middle_step_as_function() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
  |> woo
}

fn wibble(_, _) { 1 }
fn wobble(_, _) { 1.0 }
fn woo(_) { [] }
"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn cannot_extract_a_single_final_step_as_function() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  True
  |> wibble
  |> wobble
  |> woo
}

fn wibble(_, _) { 1 }
fn wobble(_, _) { 1.0 }
fn woo(_) { [] }
"#,
        find_position_of("woo").to_selection()
    );
}

#[test]
fn no_code_action_to_extract_function_when_expression_is_not_fully_selected() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
fn print(text: String) { todo }

pub fn main() {
  let arguments = todo

  case arguments {
    ["help"] -> print("USAGE TEXT HERE")
    _ -> panic as "Invalid args"
  }
}
"#,
        find_position_of("print")
            .under_char('i')
            .select_until(find_position_of("TEXT"))
    );
}

#[test]
fn extract_function_when_name_already_in_scope() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn function() { todo }

pub fn do_things(a, b) {
  let result = {
    let a = 10 + a
    let b = 10 + b
    a * b
  }
  result + 3
}
"#,
        find_position_of("= {").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn extract_function_when_multiple_names_already_in_scope() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
fn function() { todo }
fn function_2() { todo }
fn function_3() { todo }
fn function_4() { todo }

pub fn do_things(a, b) {
  let result = {
    let a = 10 + a
    let b = 10 + b
    a * b
  }
  result + 3
}
"#,
        find_position_of("= {").select_until(find_position_of("}").nth_occurrence(5))
    );
}

#[test]
fn extract_function_partially_selected() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let a = 10
  let b = 20
  let c = a + b

  echo c
}
"#,
        find_position_of("a =").select_until(find_position_of("c ="))
    );
}

#[test]
fn selected_statements_do_not_select_outer_block() {
    // We want to make sure only the statements within the block are extracted,
    // and not the block itself.
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let c = {
    let a = 10
    let b = 20
    a + b
  }

  echo c
}
"#,
        find_position_of("let a").select_until(find_position_of("+ b"))
    );
}

#[test]
fn no_code_action_to_extract_when_multiple_functions_are_selected() {
    assert_no_code_actions!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let a = 10
  a + 1
}

pub fn other() {
  let b = 20
  b * 2
}
"#,
        find_position_of("let a").select_until(find_position_of("let b"))
    );
}

#[test]
fn extract_statements_in_tail_position() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  let a = 1
  let b = 2
  let c = 3
  let d = 4
  a * b + c * d
}
"#,
        find_position_of("let c").select_until(find_position_of("* d"))
    );
}

#[test]
fn extract_use_in_tail_position() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  use <- wibble
  123
}

fn wibble(f: fn() -> Int) -> Int { f() }
"#,
        find_position_of("use").select_until(find_position_of("wibble"))
    );
}

#[test]
fn extract_use_in_tail_position_2() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  use <- wibble
  use <- wobble
  123
}

fn wibble(f: fn() -> Float) -> Float { f() }
fn wobble(f: fn() -> Int) -> Float { 1.1 }
"#,
        find_position_of("use")
            .nth_occurrence(2)
            .select_until(find_position_of("wobble"))
    );
}

#[test]
fn extract_block_tail_position_3() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  case 1 {
    _ -> {
      use <- wibble
      123
    }
    _ -> todo
  }
}

fn wibble(f: fn() -> Float) -> Float { f() }
"#,
        find_position_of("{")
            .nth_occurrence(3)
            .select_until(find_position_of("}"))
    );
}

#[test]
fn extract_block_tail_position_4() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        r#"
pub fn main() {
  case 1 {
    _ -> {
      use <- wibble
      use <- wibble
      123
    }
    _ -> todo
  }
}

fn wibble(f: fn() -> Float) -> Float { f() }
"#,
        find_position_of("{")
            .nth_occurrence(3)
            .select_until(find_position_of("}"))
    );
}

// https://github.com/gleam-lang/gleam/issues/5036
#[test]
fn generate_function_in_other_module_correctly_appends() {
    let src = "import module_breaker/another

pub fn main() -> Nil {
  another.function()
}
";

    assert_code_action!(
        GENERATE_FUNCTION,
        TestProject::for_source(src).add_module(
            "module_breaker/another",
            "pub fn useless() {
  Nil
}
"
        ),
        find_position_of("function").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/4904
#[test]
fn no_code_action_to_generate_function_on_unsupported_target() {
    assert_no_code_actions!(
        GENERATE_FUNCTION,
        r#"
pub fn main() {
  wibble()
}

@external(javascript, "./ffi.mjs", "wibble")
fn wibble() -> Nil
"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn merge_case_branch() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> todo
    2 -> todo
    _ -> todo
  }
  }"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn merge_case_branch_with_todo_keeps_the_non_todo_body() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> todo
    2 -> n * 2
    3 -> todo
    _ -> todo
  }
  }"#,
        find_position_of("1").select_until(find_position_of("3"))
    );
}

#[test]
fn merge_case_branch_with_todo_keeps_the_non_todo_body_1() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> todo
    2 -> todo
    3 -> n * 2
    _ -> todo
  }
  }"#,
        find_position_of("1").select_until(find_position_of("3"))
    );
}

#[test]
fn merge_case_branch_with_todo_keeps_the_non_todo_body_2() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> n * 2
    2 -> todo
    3 -> todo
    _ -> todo
  }
  }"#,
        find_position_of("1").select_until(find_position_of("3"))
    );
}

#[test]
fn merge_case_branch_with_complex_bodies_1() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> Ok("one or two")
    2 -> Ok("one or two")
    _ -> Error("neither one or two")
  }
  }"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn merge_case_branch_with_complex_bodies_2() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> n
    2 -> n
    _ -> panic as "neither one nor two"
  }
  }"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn merge_case_branch_with_complex_bodies_3() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> go(n - 1)
    2 -> go(n - 1)
    _ -> 10
  }
}"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn merge_case_branch_with_complex_bodies_4() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 -> {
      let a = go(n - 1)
      a * 10
    }
    2 -> {
      let a = go(n - 1)
      a * 10
    }
    _ -> 10
  }
}"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn merge_case_branch_can_merge_clauses_with_different_variables_discarding_them() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: List(Int)) {
  case n {
    [a, b] -> todo
    [c] -> todo
    _ -> 10
  }
}"#,
        find_position_of("a, b").select_until(find_position_of("c]"))
    );
}

#[test]
fn merge_case_branch_can_merge_clauses_with_different_variables_discarding_them_2() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(wibble) {
  case wibble {
    Wibble(int, b) -> todo
    Wobble(a:, b:) -> todo
    b -> todo
  }
}

type Wibble {
  Wibble(Int, Wibble)
  Wobble(a: Int, b: Wibble)
  Woo
}
"#,
        find_position_of("Wibble").select_until(find_position_of("b -> todo"))
    );
}

#[test]
fn merge_case_branch_can_merge_clauses_with_different_variables_discarding_them_3() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(wibbles) {
  case wibbles {
    [Wibble(int, b), c, ..rest] -> todo
    [Wobble(a:, b:)] -> todo
    rest -> todo
  }
}

type Wibble {
  Wibble(Int, Wibble)
  Wobble(a: Int, b: Wibble)
  Woo
}
"#,
        find_position_of("Wibble").select_until(find_position_of("rest -> todo"))
    );
}

#[test]
fn merge_case_branch_can_merge_clauses_with_different_variables_discarding_them_4() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n) {
  case n {
    1 as some_alias_that_is_removed -> todo
    2 -> todo
    _ -> todo
  }
}
"#,
        find_position_of("1 as").select_until(find_position_of("_ -> todo"))
    );
}

#[test]
fn merge_case_branch_will_not_merge_branches_with_guards() {
    assert_no_code_actions!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(n: Int) {
  case n {
    1 if True -> todo
    2 -> todo
    _ -> todo
  }
  }"#,
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn merge_case_branch_can_merge_branches_defining_the_same_variables() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(result) {
  case result {
    [Ok(value), ..] -> todo
    [_, Error(value)] -> todo
    _ -> todo
  }
}"#,
        find_position_of("Ok").select_until(find_position_of("todo").nth_occurrence(2))
    );
}

#[test]
fn merge_case_branch_can_merge_multiple_branches() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(result) {
  case result {
    [_] -> 1
    [Ok(value), ..] -> todo
    [_, Error(value)] -> todo
    [_, _, Error(value)] -> todo
    [_, _] -> 1
    _ -> 2
  }
}"#,
        find_position_of("todo").select_until(find_position_of("todo").nth_occurrence(3))
    );
}

#[test]
fn merge_case_branch_does_not_pop_up_with_a_single_selected_branch() {
    assert_no_code_actions!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(result) {
  case result {
    [] -> todo
    _ -> 2
  }
}"#,
        find_position_of("[]").to_selection()
    );
}

#[test]
fn merge_case_branch_works_with_existing_alternative_patterns() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(result) {
  case result {
    [] | [_, _, ..]-> todo
    [_] -> todo
    _ -> 2
  }
}"#,
        find_position_of("[]").select_until(find_position_of("[_]"))
    );
}

#[test]
fn merge_case_branch_ignores_variables_with_different_type_when_merging_branches() {
    assert_code_action!(
        MERGE_CASE_BRANCHES,
        r#"pub fn go(result: Result(Int, String)) {
  case result {
    Ok(one) -> todo
    Error(one) -> todo
  }
}"#,
        find_position_of("Ok").select_until(find_position_of("Error"))
    );
}

#[test]
fn annotate_all_top_level_definitions_dont_affect_local_vars() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub const answer = 42

pub fn add_two(thing) {
  thing + 2
}

pub fn add_one(thing) {
  let result = thing + 1
  result
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_all_top_level_definitions_constant() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub const answer = 42

pub fn add_two(thing) {
  thing + 2
}

pub fn add_one(thing) {
  thing + 1
}
"#,
        find_position_of("const").select_until(find_position_of("="))
    );
}

#[test]
fn annotate_all_top_level_definitions_function() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub fn add_two(thing) {
  thing + 2
}

pub fn add_one(thing) {
  thing + 1
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_all_top_level_definitions_already_annotated() {
    assert_no_code_actions!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub const answer: Int = 42

pub fn add_two(thing: Int) -> Int {
  thing + 2
}

pub fn add_one(thing: Int) -> Int {
  thing + 1
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_all_top_level_definitions_inside_body() {
    assert_no_code_actions!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub fn add_one(thing) {
  thing + 1
}
"#,
        find_position_of("thing + 1").to_selection()
    );
}

#[test]
fn annotate_all_top_level_definitions_partially_annotated() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub const answer: Int = 42
pub const another_answer = 43

pub fn add_two(thing) -> Int {
  thing + 2
}

pub fn add_one(thing: Int) {
  thing + 1
}
"#,
        find_position_of("fn").select_until(find_position_of("("))
    );
}

#[test]
fn annotate_all_top_level_definitions_with_partially_annotated_generic_function() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
pub fn wibble(a: a, b, c: c, d) {
  todo
}
"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn annotate_all_top_level_definitions_with_two_generic_functions() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
fn wibble(one) { todo }

fn wobble(other) { todo }
"#,
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn annotate_all_top_level_definitions_with_constant_and_generic_functions() {
    assert_code_action!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
const answer = 42

fn wibble(one) { todo }

fn wobble(other) { todo }
"#,
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn annotate_all_top_level_definitions_not_suggested_if_annotations_present() {
    assert_no_code_actions!(
        ANNOTATE_TOP_LEVEL_DEFINITIONS,
        r#"
fn wibble(one: Int) -> Int { one }

fn wobble(one) { wibble(one) }
"#,
        find_position_of("wibble").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/5273
#[test]
fn extract_constant_doesnt_place_constant_below_documentation() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"
/// Wibble does some wobbling
pub fn wibble() {
    let x = "wobble"
    x
}
"#,
        find_position_of("x").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/5273
#[test]
fn extract_constant_doesnt_place_constant_below_large_documentation() {
    assert_code_action!(
        EXTRACT_CONSTANT,
        r#"
/// Wibble does some wobbling
/// Note that it doesn't perform wibbling
pub fn wibble() {
    let x = "wobble"
    x
}
"#,
        find_position_of("x").to_selection()
    );
}

#[test]
fn add_missing_type_parameter_for_single_constructor() {
    assert_code_action!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble {
  Wibble(field: t)
}
"#,
        find_position_of("t").nth_occurrence(2).to_selection()
    );
}

#[test]
fn add_missing_type_parameter_can_only_trigger_if_within_type() {
    assert_no_code_actions!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble {
  Wibble(field: t)
}

pub fn main() {
    // unrelated
    todo
}
"#,
        find_position_of("type").select_until(find_position_of("todo"))
    );
}

#[test]
fn add_missing_type_parameter_to_exising_parameter() {
    assert_code_action!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble(t) {
  Wibble(field: t)
  Wobble(field: u)
}
"#,
        find_position_of("u").to_selection()
    );
}

#[test]
fn add_missing_type_parameter_preserves_comments() {
    assert_code_action!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble(
  // Comment 1
  b,
  // Comment 2
) {
  Wibble(a, b, c)
}
"#,
        find_position_of("c").to_selection()
    );
}

#[test]
fn add_missing_type_parameter_sorted_alphabetically() {
    assert_code_action!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble(b) {
  Wibble(c, b, a)
}
"#,
        find_position_of("a").to_selection()
    );
}

#[test]
fn add_missing_type_parameter_not_suggested_when_nothing_missing() {
    assert_no_code_actions!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble(t) {
  Wibble(field: t)
}
"#,
        find_position_of("t").nth_occurrence(2).to_selection()
    );
}

#[test]
fn add_missing_type_parameter_not_suggested_when_no_parameters() {
    assert_no_code_actions!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble {
  Wibble
}
"#,
        find_position_of("Wibble").nth_occurrence(2).to_selection()
    );
}

#[test]
fn add_missing_type_parameter_does_not_add_types_that_do_not_exist() {
    assert_no_code_actions!(
        ADD_MISSING_TYPE_PARAMETER,
        r#"
type Wibble {
  Wibble(Wobble)
}
"#,
        find_position_of("Wibble").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/5288
#[test]
fn extract_anonymous_function_without_variable_capture_1() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn main() {
  let int_pow = fn(base, exp) {
    case exp {
      exp if exp < 0 -> 0
      0 -> base
      exp -> int_pow(base * exp, exp - 1)
    }
  }
}
        ",
        find_position_of("fn(").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn extract_anonymous_function_without_variable_capture_2() {
    let src = r#"
import gleam/io
import gleam/list

pub fn main() {
  list.each(list.range(0, 10), fn(_) { io.println("wibble wobble") })
}
        "#;

    assert_code_action!(
        EXTRACT_FUNCTION,
        TestProject::for_source(src)
            .add_hex_module(
                "gleam/io",
                "
                    pub fn println(string: String) -> Nil { todo }
                "
            )
            .add_hex_module(
                "gleam/list",
                "
                    pub fn each(list: List(a), f: fn(a) -> b) -> Nil { todo }
                    pub fn range(from start: Int, to stop: Int) -> List(Int) { todo }
                "
            ),
        find_position_of("fn(").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_unary_anonymous_function_with_variable_capture_1() {
    let src = "
import gleam/list

pub fn main() {
  let needle = 42
  let haystack = [25, 81, 74, 42, 33]
  list.filter(haystack, fn(x) { x == needle })
}
        ";

    assert_code_action!(
        EXTRACT_FUNCTION,
        TestProject::for_source(src).add_hex_module(
            "gleam/list",
            "
                pub fn filter(
                  list: List(a),
                  keeping predicate: fn(a) -> Bool,
                ) -> List(a) { todo }
            "
        ),
        find_position_of("fn(").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_unary_anonymous_function_with_variable_capture_2() {
    let src = "
import gleam/list

pub fn main() {
  let needle = 42
  let haystack = [25, 81, 74, 42, 33]
  list.filter(haystack, fn(_) { needle == 42 })
}
        ";

    assert_code_action!(
        EXTRACT_FUNCTION,
        TestProject::for_source(src).add_hex_module(
            "gleam/list",
            "
                pub fn filter(
                  list: List(a),
                  keeping predicate: fn(a) -> Bool,
                ) -> List(a) { todo }
            "
        ),
        find_position_of("fn(").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_anonymous_function_with_variable_capture_1() {
    assert_code_action!(
        EXTRACT_FUNCTION,
        "
pub fn main() {
  let outer_scope = 3
  let wibble = fn(a, b) {
    a + b + outer_scope
  }
}
        ",
        find_position_of("fn(").select_until(find_position_of("}"))
    );
}

#[test]
fn extract_anonymous_function_with_variable_capture_2() {
    let src = "
import gleam/list

pub fn main() {
  let shorter = [1, 2, 3]
  let longer = [4, 5, 6, 7, 8]
  let offset = 5
  list.map2(shorter, longer, fn(_left, right) { right + offset })
}
        ";

    assert_code_action!(
        EXTRACT_FUNCTION,
        TestProject::for_source(src).add_hex_module(
            "gleam/list",
            "
                pub fn map2(
                  list1: List(a),
                  list2: List(b),
                  with fun: fn(a, b) -> c,
                ) -> List(c) { todo }
            "
        ),
        find_position_of("fn(").select_until(find_position_of("}"))
    );
}

// https://github.com/gleam-lang/gleam/issues/5263
#[test]
fn interpolate_string_allows_extracting_record_access_syntax() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble.some_field woo"
}"#,
        find_position_of("wobble").select_until(find_position_of("some_field ").under_last_char()),
    );
}

// https://github.com/gleam-lang/gleam/issues/5299
#[test]
fn generate_dynamic_decoder_produces_zero_values_for_prelude_and_stdlib_types() {
    let src = r#"
import gleam/option
import gleam/dict

pub type Wobble {
  Wobble(
    bit_array: BitArray,
    int: Int,
    float: Float,
    bool: Bool,
    list: List(Int),
    string: String,
    nil: Nil,
    option: option.Option(String),
    dict: dict.Dict(Int, Bool),
  )
  Dummy(
    a: Int,
    b: Int,
    c: Int,
    d: Int,
    e: Int,
    f: Int,
    g: Int,
    h: Int,
    i: Int,
    j: Int,
  )
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_package_module(
                "gleam_stdlib",
                "gleam/option",
                "pub type Option(a) { Some(a) None }"
            )
            .add_package_module("gleam_stdlib", "gleam/dict", "pub type Dict(key, value)"),
        find_position_of("pub type Wobble {").select_until(find_position_of("}"))
    );
}

#[test]
fn interpolate_string_does_not_add_empty_string_right_at_the_start() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("wibble ").select_until(find_position_of("wibble ").under_last_char()),
    );
}

#[test]
fn generate_dynamic_decoder_produces_zero_values_for_user_defined_type_in_the_same_package_1() {
    let src = r#"
import wibble.{type Wibble}

pub type Wobble {
  Wobble(value: Wibble)
  Dummy(a: Int, b: Int)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_module("wibble", "pub type Wibble { Wibble }")
            .add_package_module(
                "gleam_stdlib",
                "gleam/dynamic/decode",
                "pub type Decoder(a)"
            ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn interpolate_string_does_not_add_empty_string_right_at_the_end() {
    assert_code_action!(
        INTERPOLATE_STRING,
        r#"pub fn main() {
  "wibble wobble woo"
}"#,
        find_position_of("woo\"").select_until(find_position_of("woo\"").under_last_char()),
    );
}

#[test]
fn generate_dynamic_decoder_produces_zero_values_for_user_defined_type_in_the_same_package_2() {
    let src = r#"
import internal/wibble.{type Wibble}

pub type Wobble {
  Wobble(value: Wibble)
  Dummy(a: Int, b: Int)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_module(
                "internal/wibble",
                r#"
import internal/nested_wibble.{type NestedWibble}
pub type Wibble { Wibble(value: NestedWibble) }
"#
            )
            .add_module(
                "internal/nested_wibble",
                r#"
pub type NestedWibble { NestedWibble }
"#
            )
            .add_package_module(
                "gleam_stdlib",
                "gleam/dynamic/decode",
                "pub type Decoder(a)"
            ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn generate_dynamic_decoder_produces_zero_values_for_user_defined_type_in_the_same_package_3() {
    let src = r#"
import wibble.{type Wibble}

pub type Wobble {
  Wobble(value: Wibble)
  Dummy(a: Int, b: Int)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_module(
                "wibble",
                r#"
import gleam/dict.{type Dict}
pub type Wibble { Wibble(map: Dict(Int, Bool)) }
"#
            )
            .add_hex_module(
                "gleam/dict",
                r#"
pub type Dict(key, value)
pub fn new() -> Dict(k, v) { todo }
"#
            )
            .add_package_module(
                "gleam_stdlib",
                "gleam/dynamic/decode",
                "pub type Decoder(a)"
            ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn generate_dynamic_decoder_does_not_produce_zero_values_for_types_from_other_packages() {
    let src = r#"
import wibble.{type Wibble}

pub type Wobble {
  Wobble(value: Wibble)
  Dummy(a: Int, b: Wibble)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_hex_module("wibble", "pub type Wibble { Wibble }")
            .add_package_module(
                "gleam_stdlib",
                "gleam/dynamic/decode",
                "pub type Decoder(a)"
            ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn generate_dynamic_decoder_skips_over_recursive_constructors_when_generating_zero_values() {
    let src = r#"
pub type Wobble {
  Wobble(inside: Wobble)
  Dummy(a: Int, b: Int)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}"))
    );
}

#[test]
fn generate_dynamic_decoder_skips_over_mutually_recursive_constructors_when_generating_zero_values()
{
    let src = r#"
pub type Wobble {
  Wobble(inside: Wibble)
  DummyWobble(a: Int, b: Int)
}

pub type Wibble {
  Wibble(inside: Wobble)
  DummyWibble(a: Int, b: Int)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}"))
    );
}

#[test]
fn generate_dynamic_decoder_uses_smallest_possible_constructor_for_zero_value() {
    let src = r#"
import wibble.{type Wibble}

pub type Wobble {
  Wobble(impossible: Wobble)
  WibbleWobble(nope: Wibble)
  Dummy(a: Int, b: #(Float, Float))
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src)
            .add_hex_module("wibble", "pub type Wibble { Wibble }")
            .add_package_module(
                "gleam_stdlib",
                "gleam/dynamic/decode",
                "pub type Decoder(a)"
            ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn generate_dynamic_decoder_generates_todo_for_zero_value_when_all_constructors_fail() {
    let src = r#"
pub type Wobble {
  Wobble(nope: Wobble)
  Wibble(not: Int, again: Wobble)
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("pub type Wobble {").select_until(find_position_of("}"))
    );
}

#[test]
fn generate_dynamic_decoder_uses_decode_success_for_nil() {
    let src = r#"
pub type Nothing {
  No(val: Nil)
  Nope(val: #(Nil, Nil))
  Nothing(val: List(Nil))
}
    "#;
    assert_code_action!(
        GENERATE_DYNAMIC_DECODER,
        TestProject::for_source(src).add_package_module(
            "gleam_stdlib",
            "gleam/dynamic/decode",
            "pub type Decoder(a)"
        ),
        find_position_of("pub type Nothing {").select_until(find_position_of("}"))
    );
}

#[test]
fn generate_to_json_function_uses_json_null_for_nil() {
    let src = "
import gleam/json
import gleam/dict.{type Dict}


pub type Nothing {
  Nope(val: Nil)
  Nothing(val1: List(Nil), val2: Dict(Int, Nil))
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src)
            .add_package_module("gleam_json", "gleam/json", "pub type Json")
            .add_hex_module("gleam/dict", "pub type Dict(key, value)"),
        find_position_of("pub type Nothing {")
            .select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn generate_to_json_function_ignores_nil_and_nil_tuple_fields_with_underscore() {
    let src = "
import gleam/json
import gleam/dict.{type Dict}


pub type Nothing {
  No(val: #(Nil), another: #(Nil, #(Nil, Int)))
  Nope(val: List(#(Nil)))
}
";

    assert_code_action!(
        GENERATE_TO_JSON_FUNCTION,
        TestProject::for_source(src)
            .add_package_module("gleam_json", "gleam/json", "pub type Json")
            .add_hex_module("gleam/dict", "pub type Dict(key, value)"),
        find_position_of("pub type Nothing {")
            .select_until(find_position_of("}").nth_occurrence(2))
    );
}

#[test]
fn replace_underscore_with_function_return_type() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() -> _ {
    12
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn wrap_uncalled_function_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  op
}

fn op(i) {
  todo
}
",
        find_position_of("op").to_selection()
    );
}

#[test]
fn wrap_function_in_anonymous_function_does_not_trigger_if_selection_is_not_within_the_function() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  let a = 1
  some_function
  let b = 2
  Nil
}

fn some_function(i) {
  todo
}
",
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn wrap_function_in_anonymous_function_does_not_trigger_on_record_update() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  Wibble(..todo, a: 1)
}

pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn wrap_function_in_anonymous_function_does_not_trigger_on_invalid_record_update() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  Wibble(..todo, a: 1)
}
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn wrap_function_in_anonymous_function_does_not_trigger_on_record_call() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  Wibble(1, 2)
}

pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn wrap_function_in_anonymous_function_does_not_trigger_on_invalid_record_call() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  Wibble(1)
}
",
        find_position_of("Wibble").to_selection()
    );
}

#[test]
fn replace_nested_underscore_with_generic_type() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() -> Result(a, _) {
    Ok(todo)
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn wrap_uncalled_constructor_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  Record
}

type Record {
  Record(i: Int)
}
",
        find_position_of("Record").to_selection()
    );
}

#[test]
fn replace_nested_underscore_with_function_return_type() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() -> Result(Result(_, Nil), Int) {
    Ok(Ok("hello"))
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn wrap_call_arg_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "import gleam/list

pub fn main() {
  list.map([1, 2, 3], op)
}

fn op(i: Int) -> Int {
  todo
}
",
        find_position_of("op").to_selection()
    );
}

#[test]
fn replace_nested_underscore_in_let_annotation() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() {
    let a: Result(Result(_, Nil), Nil) = Ok(Ok("hello"))
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn wrap_function_in_anonymous_function_without_shadowing() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  int
}

fn int(i: Int) {
  todo
}
",
        find_position_of("int").to_selection()
    );
}

#[test]
fn replace_underscore_in_let_annotation() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() {
    let a: _ = Ok(Ok("hello"))
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn replace_nested_underscore_with_tuple_type() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() {
    let a: #(Int, _, Int) = #(1, "hello", 2)
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn replace_underscore_in_function_argument() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble(a: _) -> Int {
    a + 2
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn replace_underscore_in_fn_expr_argument() {
    assert_code_action!(
        REPLACE_UNDERSCORE_WITH_TYPE,
        r#"
pub fn wibble() {
    fn(a: _) { a + 2 }
}
    "#,
        find_position_of("_").to_selection()
    );
}

#[test]
fn wrap_assignment_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  let op = op_factory(1, 2, 3)
}

fn op_factory(a: Int, b: Int, c: Int) -> fn(Int) -> Int {
  todo
}
",
        find_position_of("op_factory").to_selection()
    );
}

#[test]
fn wrap_imported_function_in_anonymous_function() {
    let source = "import gleam/list
import gleam/int

pub fn main() {
  list.map([1, 2, 3], int.is_even)
}
";

    let int_source = "pub fn is_even(int) { int % 2 == 0 }";

    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        TestProject::for_source(source).add_module("gleam/int", int_source),
        find_position_of("int.is_even").to_selection()
    );
}

#[test]
fn dont_wrap_anonymous_function_in_anonymous_function() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  let f = fn(in) { ception(in) }
}

",
        find_position_of("fn(in)").to_selection()
    );
}

#[test]
fn wrap_pipeline_step_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  1 |> wibble |> wobble
}

fn wibble(i) {
  todo
}

fn wobble(i) {
  todo
}

",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn wrap_final_pipeline_step_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  1 |> wibble |> wobble
}

fn wibble(i) {
  todo
}

fn wobble(i) {
  todo
}

",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn wrap_record_field_in_anonymous_function() {
    assert_code_action!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  let r = Record(wibble)
}

type Record {
  Record(wibbler: fn(Int) -> Int)
}

fn wibble(v) {
  todo
}

",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn dont_wrap_functions_that_are_already_being_called() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  wibble(1)
}

fn wibble(i) {
  todo
}

",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn unwrap_trivial_anonymous_function() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "import gleam/list

pub fn main() {
  list.map([1, 2, 3], fn(int) { op(int) })
}

fn op(i: Int) -> Int {
  todo
}
",
        find_position_of("fn(int)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_can_only_trigger_if_cursor_is_within_the_function() {
    assert_no_code_actions!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "import gleam/list

pub fn main() {
  list.map([1, 2, 3], fn(int) { op(int) })
}

fn op(i: Int) -> Int {
  todo
}
",
        find_position_of("fn(int)").select_until(find_position_of("todo"))
    );
}

#[test]
fn unwrap_trivial_anonymous_function_with_bad_spacing() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "import gleam/list

pub fn main() {
  list.map([1, 2, 3], fn (int)  {

    op(int)

        })
}

fn op(i: Int) -> Int {
  todo
}
",
        find_position_of("fn (int)").to_selection()
    );
}

#[test]
fn unwrap_nested_anonymous_function() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(do) { fn(re){ mi(re) }(do) }
}

fn mi(v) {
  todo
}
",
        find_position_of("fn(re)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_labelled_args() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a, b) { op(first: a, second: b) }
}

fn op(first a, second b) {
  todo
}
",
        find_position_of("fn(a, b)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_labelled_and_unlabelled_args() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a, b, c) { op(a, second: b, third: c) }
}

fn op(a, second b, third c) {
  todo
}
",
        find_position_of("fn(a, b, c)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_labelled_args_out_of_order() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a, b) { op(second: b, first: a) }
}

fn op(first a, second b) {
  todo
}
",
        find_position_of("fn(a, b)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_comment_after() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a) {
    op(a)
    // look out!
  }
}

fn op(a) {
  todo
}
",
        find_position_of("fn(a)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_comment_on_line() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a) {
    op(a) // look out!
  }
}

fn op(a) {
  todo
}
",
        find_position_of("fn(a)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_comment_on_head_line() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a) { // look out!
    op(a)
  }
}

fn op(a) {
  todo
}
",
        find_position_of("fn(a)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_with_comments_before() {
    assert_code_action!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "pub fn main() {
  fn(a) {
    // look out,
    // there's a comment!

    // another comment!
    //here's one without a leading space
      // here's one indented wrong
  // here's one indented even wronger
    op(a)
  }
}

fn op(a) {
  todo
}
",
        find_position_of("fn(a)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_unavailable_when_args_discarded() {
    assert_no_code_actions!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "import gleam/list

pub fn main() {
  list.index_map([1, 2, 3], fn(_, int) { op(int) })
}

fn op(i: Int) -> Int {
  todo
}
",
        find_position_of("fn(_, int)").to_selection()
    );
}

#[test]
fn unwrap_anonymous_function_unavailable_with_different_args() {
    assert_no_code_actions!(
        UNWRAP_ANONYMOUS_FUNCTION,
        "import gleam/list

const another_int = 7

pub fn main() {
  list.map([1, 2, 3], fn(int) { op(another_int) })
}

fn op(i: Int) -> Int {
  todo
}
",
        find_position_of("fn(int)").to_selection()
    );
}

#[test]
fn dont_wrap_use_in_anonymous_function() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "fn apply(x, k) {
  k(x)
}

pub fn main() {
  use a <- apply(5)
  a * 1
}
",
        find_position_of("a * 1").to_selection()
    );
}

#[test]
fn dont_wrap_uses_in_anonymous_function() {
    assert_no_code_actions!(
        WRAP_IN_ANONYMOUS_FUNCTION,
        "pub fn main() {
  use a <- apply(1)
  use b <- apply(2)
  use c <- apply(3)
  a * b * c
}

fn apply(x, k) {
  k(x)
}",
        find_position_of("a * b * c").to_selection()
    );
}

#[test]
fn create_unknown_module_under_src() {
    assert_code_action!(
        "Create src/wibble/wobble.gleam",
        "
import wibble/wobble

pub fn main() {
  Nil
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn create_unknown_module_under_dev() {
    let project = TestProject::for_source(
        "
pub fn main() {
  Nil
}",
    )
    .add_dev_module(
        "wibble",
        "
import wobble/woo",
    );

    assert_code_action!(
        "Create dev/wobble/woo.gleam",
        project,
        Origin::Dev,
        "wibble",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn create_unknown_module_under_test() {
    let project = TestProject::for_source(
        "
pub fn main() {
  Nil
}",
    )
    .add_test_module(
        "wibble",
        "
import wobble/woo",
    );

    assert_code_action!(
        "Create test/wobble/woo.gleam",
        project,
        Origin::Test,
        "wibble",
        find_position_of("woo").to_selection()
    );
}

#[test]
fn create_unknown_module_doesnt_trigger_when_module_exists() {
    let code = "
import wibble/wobble

pub fn main() {
  Nil
}
";

    assert_no_code_actions!(
        "Create src/wibble/wobble.gleam",
        TestProject::for_source(code)
            .add_module("wibble/wobble", "pub type Wibble { Wobble(String) }"),
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn create_unknown_module_doesnt_trigger_when_module_is_importable() {
    let code = "
pub fn main() {
  wibble.something()
}
";

    assert_no_code_actions!(
        "Create src/wobble/wibble.gleam",
        TestProject::for_source(code)
            .add_module("wobble/wibble", "pub type Wibble { Wobble(String) }"),
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn create_unknown_module_doesnt_trigger_when_import_not_selected() {
    let code = "
import wibble/wobble

pub fn main() {
  Nil
}
";

    assert_no_code_actions!(
        "Create src/wibble/wobble.gleam",
        TestProject::for_source(code),
        find_position_of("main").to_selection()
    );
}

#[test]
fn remove_redundant_record_update_triggered_on_the_record_spread() {
    assert_code_action!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub fn go(record: Wibble) {
  Wibble(..record, a: 1, b: 2)
}

pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("..").to_selection()
    );
}

#[test]
fn remove_redundant_record_update_triggered_on_the_record() {
    assert_code_action!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub fn go(record: Wibble) {
  Wibble(..record, a: 1, b: 2)
}

pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("record").nth_occurrence(2).to_selection()
    );
}

#[test]
fn remove_redundant_record_update_triggered_anywhere_on_the_expression() {
    assert_code_action!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub fn go(record: Wibble) {
  Wibble(..record, a: 1, b: 2)
}

pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("1").select_until(find_position_of("2"))
    );
}

#[test]
fn remove_redundant_record_update_does_not_trigger_if_update_is_not_redundant() {
    assert_no_code_actions!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub fn go(record: Wibble) {
  Wibble(..record, a: 1)
}

pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("..record").to_selection()
    );
}

#[test]
fn remove_redundant_constant_record_update_triggered_on_the_record_spread() {
    assert_code_action!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub const updated = Wibble(..base, a: 1, b: 3)
pub const base = Wibble(a: 1, b: 2)
pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("..").to_selection()
    );
}

#[test]
fn remove_redundant_constant_record_update_triggered_on_the_record() {
    assert_code_action!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub const updated = Wibble(..base, a: 1, b: 3)
pub const base = Wibble(a: 1, b: 2)
pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("1").select_until(find_position_of("3"))
    );
}

#[test]
fn remove_redundant_constant_record_update_does_not_trigger_if_update_i_not_redundant() {
    assert_no_code_actions!(
        REMOVE_REDUNDANT_RECORD_UPDATE,
        "
pub const updated = Wibble(..base, a: 1)
pub const base = Wibble(a: 1, b: 2)
pub type Wibble { Wibble(a: Int, b: Int) }
",
        find_position_of("base").to_selection()
    );
}

#[test]
fn discard_unused_variable_triggered_at_variable() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub fn go() -> Nil {
  let wibble = 0
  Nil
}",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn discard_unused_variable_triggered_at_variable_with_multiple_ones() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub fn go() -> Nil {
  let wibble = 0
  let wobble = 0
  Nil
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn discard_unused_variable_triggered_at_variable_with_discarded_one() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub fn go() -> Nil {
  let wibble = 0
  let _wobble = 0
  Nil
}",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn no_discard_unused_variable_triggered_at_discarded_variable() {
    assert_no_code_actions!(
        DISCARD_UNUSED_VARIABLE,
        "pub fn go() -> Nil {
  let _wibble = 0
  Nil
}",
        find_position_of("_wibble").to_selection()
    );
}

#[test]
fn discard_unused_variable_triggered_at_pattern_assignment_shorthand() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub type Wibble {
  Wibble(a: Int)
}

fn wobble(wibble: Wibble) -> Int {
  case wibble {
    Wibble(a:) -> 0
  }
}",
        find_position_of("a:").nth_occurrence(2).to_selection()
    );
}

#[test]
fn no_discard_unused_variable_triggered_at_discarded_pattern_assignment_shorthand() {
    assert_no_code_actions!(
        DISCARD_UNUSED_VARIABLE,
        "pub type Wibble {
  Wibble(a: Int)
}

fn wobble(wibble: Wibble) -> Int {
  case wibble {
    Wibble(a: _) -> 0
  }
}",
        find_position_of("a:").nth_occurrence(2).to_selection()
    );
}

#[test]
fn discard_unused_variable_triggered_at_pattern_assignment() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub type Wibble {
  Wibble(a: Int)
}

fn wobble(wibble: Wibble) -> Int {
  case wibble {
    Wibble(a) -> 0
  }
}",
        find_position_of("a").nth_occurrence(3).to_selection()
    );
}

#[test]
fn no_discard_unused_variable_triggered_at_discarded_pattern_assignment() {
    assert_no_code_actions!(
        DISCARD_UNUSED_VARIABLE,
        "pub type Wibble {
  Wibble(a: Int)
}

fn wobble(wibble: Wibble) -> Int {
  case wibble {
    Wibble(_a) -> 0
  }
}",
        find_position_of("_a").to_selection()
    );
}

#[test]
fn discard_unused_variable_triggered_at_list_pattern_assignment() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "fn wibble(wobble: List(Int)) -> Nil {
  case wobble {
    [_, ..] as tail -> Nil
    [] -> Nil
  }
}",
        find_position_of("tail").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_single_step_pipeline() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn wibble(wobble: List(Int)) -> Nil {
  wobble |> echo
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_single_step_pipeline_on_value() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn wibble(wobble: List(Int)) -> Nil {
  wobble |> echo
}",
        find_position_of("wobble |>").under_char('b').to_selection()
    );
}

#[test]
fn convert_to_function_call_on_value() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3]
  |> echo
  |> wibble
  |> wobble
}",
        find_position_of("[1, 2, 3]").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_first_step() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3]
  |> echo
  |> wibble
  |> wobble
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_second_step() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3]
  |> echo
  |> wibble
  |> wobble
}",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_last_step() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3]
  |> echo
  |> wibble
  |> wobble
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_value_single_line() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3] |> echo |> wibble |> wobble
}",
        find_position_of("[1, 2, 3]").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_first_step_single_line() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3] |> echo |> wibble |> wobble
}",
        find_position_of("echo").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_second_step_single_line() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3] |> echo |> wibble |> wobble
}",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_to_function_call_on_last_step_single_line() {
    assert_code_action!(
        CONVERT_TO_FUNCTION_CALL,
        "fn go() {
  [1, 2, 3] |> echo |> wibble |> wobble
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn fix_deprecated_pipe_syntax() {
    assert_code_action!(
        ADD_EXTRA_PARENTHESES,
        "
pub fn main() {
  1 |> wibble(2)
}

pub fn wibble(a) {
  fn(b) {
    #(a, b)
  }
}
",
        find_position_of("wibble").under_char('i').to_selection()
    );
}

#[test]
fn convert_to_doc_comment_on_function() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wobble
fn wibble() {
    todo
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_doc_comment_on_type() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wobble
type Wibble {
    Wibble
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_doc_comment_on_constant() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wobble
const wibble: Int = 42",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_doc_comment_on_type_alias() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wobble
type Wibble = Int",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_doc_comment_on_variant_constructor_definition() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "type Wibble {
    // wobble
    Wibble(Int)
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_doc_comment_on_record_label_definition() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "type Wibble {
    Wibble(
        // wobble
        wibble: Int,
    )
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn no_convert_to_doc_comment_triggered_on_doc_comment() {
    assert_no_code_actions!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "/// wobble
fn wibble() {
    todo
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn no_convert_to_doc_comment_inside_function() {
    assert_no_code_actions!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "fn wibble() {
    // wobble
    todo
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn no_convert_to_doc_comment_before_import() {
    assert_no_code_actions!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wobble
import wibble",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_module_doc_comment() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wobble

import wibble
",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_regular_comment() {
    assert_code_action!(
        CONVERT_TO_REGULAR_COMMENT,
        "/// wobble
fn wibble() {
    todo
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_module_doc_comment_to_regular_comment() {
    assert_code_action!(
        CONVERT_TO_REGULAR_COMMENT,
        "//// wobble

import wibble
",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_multiline_comment_with_doc_comment() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wibble
// wobble
// wibble
fn wibble() {
    todo
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_doc_comment_no_affect_other_comment() {
    assert_code_action!(
        CONVERT_TO_DOCUMENTATION_COMMENT,
        "// wibble

// wobble
fn wibble() {
    todo
}",
        find_position_of("wobble").to_selection()
    );
}

#[test]
fn convert_to_regular_comment_no_affect_other_comment() {
    assert_code_action!(
        CONVERT_TO_REGULAR_COMMENT,
        "/// wibble

/// wobble",
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn convert_int_decimal_to_binary() {
    assert_code_action!(
        "Convert to `0b1101111`",
        "pub fn main() { 111 }",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_int_decimal_to_octal() {
    assert_code_action!(
        "Convert to `0o157`",
        "pub fn main() { 111 }",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_int_decimal_to_hexadecimal() {
    assert_code_action!(
        "Convert to `0x6f`",
        "pub fn main() { 111 }",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_int_binary_to_octal() {
    assert_code_action!(
        "Convert to `0o157`",
        "pub fn main() { 0b1101111 }",
        find_position_of("0b1101111").to_selection()
    );
}

#[test]
fn convert_int_binary_to_decimal() {
    assert_code_action!(
        "Convert to `111`",
        "pub fn main() { 0b1101111 }",
        find_position_of("0b1101111").to_selection()
    );
}

#[test]
fn convert_int_binary_to_hexadecimal() {
    assert_code_action!(
        "Convert to `0x6f`",
        "pub fn main() { 0b1101111 }",
        find_position_of("0b1101111").to_selection()
    );
}

#[test]
fn convert_int_octal_to_binary() {
    assert_code_action!(
        "Convert to `0b1101111`",
        "pub fn main() { 0o157 }",
        find_position_of("0o157").to_selection()
    );
}

#[test]
fn convert_int_octal_to_decimal() {
    assert_code_action!(
        "Convert to `111`",
        "pub fn main() { 0o157 }",
        find_position_of("0o157").to_selection()
    );
}

#[test]
fn convert_int_octal_to_hexadecimal() {
    assert_code_action!(
        "Convert to `0x6f`",
        "pub fn main() { 0o157 }",
        find_position_of("0o157").to_selection()
    );
}

#[test]
fn convert_int_hexadecimal_to_binary() {
    assert_code_action!(
        "Convert to `0b1101111`",
        "pub fn main() { 0x6f }",
        find_position_of("0x6f").to_selection()
    );
}

#[test]
fn convert_int_hexadecimal_to_octal() {
    assert_code_action!(
        "Convert to `0o157`",
        "pub fn main() { 0x6f }",
        find_position_of("0x6f").to_selection()
    );
}

#[test]
fn convert_int_hexadecimal_to_decimal() {
    assert_code_action!(
        "Convert to `111`",
        "pub fn main() { 0x6f }",
        find_position_of("0x6f").to_selection()
    );
}
#[test]
fn convert_negative_int_decimal_to_binary() {
    assert_code_action!(
        "Convert to `-0b1101111`",
        "pub fn main() { -111 }",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_negative_int_decimal_to_octal() {
    assert_code_action!(
        "Convert to `-0o157`",
        "pub fn main() { -111 }",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_negative_int_decimal_to_hexadecimal() {
    assert_code_action!(
        "Convert to `-0x6f`",
        "pub fn main() { -111 }",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_negative_int_binary_to_octal() {
    assert_code_action!(
        "Convert to `-0o157`",
        "pub fn main() { -0b1101111 }",
        find_position_of("0b1101111").to_selection()
    );
}

#[test]
fn convert_negative_int_binary_to_decimal() {
    assert_code_action!(
        "Convert to `-111`",
        "pub fn main() { -0b1101111 }",
        find_position_of("0b1101111").to_selection()
    );
}

#[test]
fn convert_negative_int_binary_to_hexadecimal() {
    assert_code_action!(
        "Convert to `-0x6f`",
        "pub fn main() { -0b1101111 }",
        find_position_of("0b1101111").to_selection()
    );
}

#[test]
fn convert_negative_int_octal_to_binary() {
    assert_code_action!(
        "Convert to `-0b1101111`",
        "pub fn main() { -0o157 }",
        find_position_of("0o157").to_selection()
    );
}

#[test]
fn convert_negative_int_octal_to_decimal() {
    assert_code_action!(
        "Convert to `-111`",
        "pub fn main() { -0o157 }",
        find_position_of("0o157").to_selection()
    );
}

#[test]
fn convert_negative_int_octal_to_hexadecimal() {
    assert_code_action!(
        "Convert to `-0x6f`",
        "pub fn main() { -0o157 }",
        find_position_of("0o157").to_selection()
    );
}

#[test]
fn convert_negative_int_hexadecimal_to_binary() {
    assert_code_action!(
        "Convert to `-0b1101111`",
        "pub fn main() { -0x6f }",
        find_position_of("0x6f").to_selection()
    );
}

#[test]
fn convert_negative_int_hexadecimal_to_octal() {
    assert_code_action!(
        "Convert to `-0o157`",
        "pub fn main() { -0x6f }",
        find_position_of("0x6f").to_selection()
    );
}

#[test]
fn convert_negative_int_hexadecimal_to_decimal() {
    assert_code_action!(
        "Convert to `-111`",
        "pub fn main() { -0x6f }",
        find_position_of("0x6f").to_selection()
    );
}

#[test]
fn convert_to_int_has_nicely_separated_digits() {
    assert_code_action!(
        "Convert to `1_234_567`",
        "pub fn main() { 0b100101101011010000111 }",
        find_position_of("0b100101101011010000111").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6120
#[test]
fn discard_unused_variable_triggered_at_string_prefix_pattern() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    "Hello" as hello <> name -> name
    _ -> "unknown"
  }
}"#,
        find_position_of("hello").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_list() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    [0, x, y] | [1, x, y] | [2, x, y] -> x
    _ -> 0
  }
}"#,
        find_position_of("y").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_list_2() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    [0, x, y] | [1, x, y] | [2, x, y] -> x
    _ -> 0
  }
}"#,
        find_position_of("y").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_list_3() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    [0, x, y] | [1, x, y] | [2, x, y] -> x
    _ -> 0
  }
}"#,
        find_position_of("y").nth_occurrence(3).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_string_prefix() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    "Hello, " as hello <> name | "Hey, " as hello <> name -> hello
    _ -> "unknown"
  }
}"#,
        find_position_of("name").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_string_prefix_2() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    "Hello, " as hello <> name | "Hey, " as hello <> name -> hello
    _ -> "unknown"
  }
}"#,
        find_position_of("name").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_string_prefix_left_side() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    "Hello, " as hello <> name | "Hey, " as hello <> name -> name
    _ -> "unknown"
  }
}"#,
        find_position_of("hello").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_string_prefix_left_side_2() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    "Hello, " as hello <> name | "Hey, " as hello <> name -> name
    _ -> "unknown"
  }
}"#,
        find_position_of("hello").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_multiple_mixed() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble, wubble) {
  case wibble, wubble {
    0, [y] | y, [] | _, [1, 2, y] -> todo
    _ -> todo
  }
}"#,
        find_position_of("y").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_multiple_mixed_2() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble, wubble) {
  case wibble, wubble {
    0, [y] | y, [] | _, [1, 2, y] -> todo
    _ -> todo
  }
}"#,
        find_position_of("y").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_multiple_mixed_3() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble, wubble) {
  case wibble, wubble {
    0, [y] | y, [] | _, [1, 2, y] -> todo
    _ -> todo
  }
}"#,
        find_position_of("y").nth_occurrence(3).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_list_assignments() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    [0, ..y] | [0, 1, ..] as y | y -> todo
    _ -> todo
  }
}"#,
        find_position_of("y").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_list_assignments_2() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    [0, ..y] | [0, 1, ..] as y | y -> todo
    _ -> todo
  }
}"#,
        find_position_of("y").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_alternative_pattern_list_assignments_3() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        r#"fn wobble(wibble) {
  case wibble {
    [0, ..y] | [0, 1, ..] as y | y -> todo
    _ -> todo
  }
}"#,
        find_position_of("y").nth_occurrence(3).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_list_pattern_assignment_with_alternative_patterns() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "fn wibble(wobble: List(Int)) -> Nil {
  case wobble {
    [1, 2, ..] as tail | [2, 1, ..] as tail -> Nil
    _ -> Nil
  }
}",
        find_position_of("tail").to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_list_pattern_assignment_with_alternative_patterns_2() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "fn wibble(wobble: List(Int)) -> Nil {
  case wobble {
    [1, 2, ..] as tail | [2, 1, ..] as tail -> Nil
    _ -> Nil
  }
}",
        find_position_of("tail").nth_occurrence(2).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_pattern_assignment_with_alternative_patterns() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub type Wibble {
  Wibble(a: Int)
  Wobble(a: Int)
}

fn wobble(wibble: Wibble) -> Int {
  case wibble {
    Wibble(a) | Wobble(a) -> 0
  }
}",
        find_position_of("a").nth_occurrence(4).to_selection()
    );
}

// https://github.com/gleam-lang/gleam/issues/6121
#[test]
fn discard_unused_variable_triggered_at_pattern_assignment_shorthand_with_alternative_patterns() {
    assert_code_action!(
        DISCARD_UNUSED_VARIABLE,
        "pub type Wibble {
  Wibble(a: Int)
  Wobble(a: Int)
}

fn wobble(wibble: Wibble) -> Int {
  case wibble {
    Wibble(a:) | Wobble(a:) -> 0
  }
}",
        find_position_of("a:").nth_occurrence(3).to_selection()
    );
}

#[test]
fn convert_int_between_bases_in_constants() {
    assert_code_action!(
        "Convert to `0b1101111`",
        "const wibble = 111",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_int_between_bases_in_patterns() {
    assert_code_action!(
        "Convert to `0b1101111`",
        "pub fn go(x) {
  let assert <<111>> = x
}",
        find_position_of("111").to_selection()
    );
}

#[test]
fn convert_int_between_bases_in_size_options() {
    assert_code_action!(
        "Convert to `0b1101111`",
        "pub fn go(x) {
  let assert <<2:size(111)>> = x
}",
        find_position_of("111").to_selection()
    );
}

#[test]
fn generate_qualified_variant_in_other_module_with_exisiting_variant() {
    let source = "import woo

pub fn wibble() -> woo.Wibble {
  woo.Wobble(0)
}";
    assert_code_action!(
        &generate_variant_message("woo.Wibble"),
        TestProject::for_source(source).add_module(
            "woo",
            "pub type Wibble {
  Wibble
}"
        ),
        find_position_of("Wobble").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_variable() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "pub fn main() {
  let wibble = [1]
  let wobble = [..wibble]
}",
        find_position_of("..wibble").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_variable_literal() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "pub fn main() {
  let wibble = [..[1]]
}",
        find_position_of("..[1]").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_const() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wibble = [1]
const wobble = [..wibble]",
        find_position_of("..wibble").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_const_literal() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wobble = [..[1]]",
        find_position_of("..[1]").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_const_literal_whitespace() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wobble = [  ..    [   1   ]   ]",
        find_position_of("1").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_empty() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wibble = [..[]]",
        find_position_of("..").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_many_nested() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wibble = [1, 2]
const wobble = [..[..wibble]]",
        find_position_of("..wibble").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_intermittent_nested_outer() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wibble = [..[..[1, 2, ..[]]]]",
        find_position_of("[..[").to_selection()
    );
}

#[test]
fn remove_redundant_list_prepend_intermittent_nested_inner() {
    assert_code_action!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "const wibble = [..[..[1, 2, ..[]]]]",
        find_position_of("..[]").to_selection()
    );
}

// This is already covered by the formatter
#[test]
fn no_remove_redundant_list_prepend_pattern_case() {
    assert_no_code_actions!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "pub fn main {
  case [1, 2] {
    [one] -> todo
    [..many] -> todo
  }
}",
        find_position_of("[..many]").to_selection()
    );
}

#[test]
fn no_remove_list_prepend_has_items() {
    assert_no_code_actions!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "pub fn main {
  let wibble = [1, 2]
  let wobble = [1, 2, ..wibble]
}",
        find_position_of("..wibble").to_selection()
    );
}

#[test]
fn no_remove_list_prepend_no_prepend() {
    assert_no_code_actions!(
        REMOVE_REDUNDANT_LIST_PREPEND,
        "pub fn main {
  let wibble = [1, 2]
}",
        find_position_of("[1, 2]").to_selection()
    );
}

#[test]
fn undiscard_variable_on_discarded_argument() {
    assert_code_action!(
        "Change `_x` to `x`",
        "
pub fn main(_x) {
  x
}",
        find_position_of("_x").to_selection()
    );
}

#[test]
fn undiscard_variable_on_used_value() {
    assert_code_action!(
        "Change `_x` to `x`",
        "
pub fn main(_x) {
  x
}",
        find_position_of("x").nth_occurrence(2).to_selection()
    );
}

#[test]
fn undiscard_variable_with_multiple_patterns() {
    assert_code_action!(
        "Change `_x` to `x`",
        "
pub fn main(_x, y) {
  case y {
    [_x] | [_, _x, ..] | _x -> x
    _ -> todo
  }
}",
        find_position_of("-> x").under_last_char().to_selection()
    );
}

#[test]
fn extract_record() {
    assert_code_action!(
        EXTRACT_RECORD,
        "
pub type NewsPost {
  NewsPost(
    title: String,
    subtitle: String,
    author_name: String,
    author_url: String,
  )
}
",
        find_position_of("author_name")
            .select_until(find_position_of("author_url: String,").under_char(','))
    );
}

#[test]
fn extract_record_with_function_referencing_field() {
    assert_code_action!(
        EXTRACT_RECORD,
        r#"
pub type NewsPost {
  NewsPost(
    title: String,
    subtitle: String,
    author_name: String,
    author_url: String,
  )
}

pub fn display_post(post: NewsPost) -> String {
  post.title <> " - " <> post.author_name
}
"#,
        find_position_of("author_name")
            .select_until(find_position_of("author_url: String,").under_char(','))
    );
}

#[test]
fn extract_record_with_multi_word_fields() {
    assert_code_action!(
        EXTRACT_RECORD,
        r#"
pub type NewsPost {
  NewsPost(
    title: String,
    subtitle: String,
    author_first_name: String,
    author_last_name: String,
    author_url: String,
  )
}

pub fn display_post(post: NewsPost) -> String {
  post.title <> " - " <> post.author_last_name <> ", " <> post.author_first_name
}
"#,
        find_position_of("author_first_name")
            .select_until(find_position_of("author_url: String,").under_char(','))
    );
}

#[test]
fn extract_record_with_multi_word_shared_prefix() {
    assert_code_action!(
        EXTRACT_RECORD,
        r#"
pub type City {
  City(
    name: String,
    population: Int,
    train_station_name: String,
    train_station_code: String,
  )
}

pub fn info(city: City) -> String {
  city.name
  <> " has train station "
  <> city.train_station_name
  <> " - "
  <> city.train_station_code
}
"#,
        find_position_of("train_station_name")
            .select_until(find_position_of("train_station_code: String,").under_char(','))
    );
}

#[test]
fn extract_record_with_no_shared_prefix() {
    assert_code_action!(
        EXTRACT_RECORD,
        r#"
pub type City {
  City(
    name: String,
    population: Int,
    train_station: String,
    station_code: String,
  )
}

pub fn info(city: City) -> String {
  city.name
  <> " has train station "
  <> city.train_station
  <> " - "
  <> city.station_code
}
"#,
        find_position_of("train_station")
            .select_until(find_position_of("station_code: String,").under_char(','))
    );
}

#[test]
fn extract_record_with_whole_field_shared_prefix() {
    assert_code_action!(
        EXTRACT_RECORD,
        r#"
pub type City {
  City(
    name: String,
    population: Int,
    population_density: Float,
  )
}

pub fn info(city: City) -> #(Int, Float) {
  #(city.population, city.population_density)
}
"#,
        find_position_of("population")
            .select_until(find_position_of("population_density: Float,").under_char(','))
    );
}

#[test]
fn extract_record_with_non_word_shared_prefix() {
    // Ensure it doesn't pick up `cop` as a shared prefix, since it's not a
    // full word
    assert_code_action!(
        EXTRACT_RECORD,
        r#"
pub type Book {
  Book(
    name: String,
    author: String,
    copies_sold: Int,
    copyright_year: Int,
  )
}
"#,
        find_position_of("copies_sold")
            .select_until(find_position_of("copyright_year: Int,").under_char(','))
    );
}

#[test]
fn apply_to_each_clause_function_call() {
    assert_code_action!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  print(case res {
    Ok(_) -> "Ok"
    Error(_) -> "Error"
  })
}

fn print(_str) {
  todo
}"#,
        find_position_of("print").to_selection()
    );
}

#[test]
fn apply_to_each_clause_function_call_lots_of_whitespace() {
    assert_code_action!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  print    (
  case res
  {
    Ok(_) ->
      "Ok"
    Error(_) ->
      "Error"
  }   )
}

fn print(_str) {
  todo
}"#,
        find_position_of("print").to_selection()
    );
}

#[test]
fn apply_to_each_clause_type_constructor_call() {
    assert_code_action!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        "fn go(res: Result(_, _)) {
  Ok(case res {
    Ok(_) -> 1
    Error(_) -> -1
  })
}",
        find_position_of("Ok").to_selection()
    );
}

#[test]
fn no_apply_to_each_clause_hovering_case_contents() {
    assert_no_code_actions!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  print(case res {
    Ok(_) -> "Ok"
    Error(_) -> "Error"
  })
}

fn print(_str) {
  todo
}"#,
        find_position_of("Ok").to_selection()
    );
}

#[test]
fn no_apply_to_each_clause_without_case_expr() {
    assert_no_code_actions!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  print("Hello, Joe!")
}

fn print(_str) {
  todo
}"#,
        find_position_of("print").to_selection()
    );
}

#[test]
fn apply_to_each_clause_function_call_with_other_arguments() {
    assert_code_action!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  wibble(case res {
    Ok(a) -> [a]
    Error(_) -> []
  }, acc: 0)
}

fn wibble(list, acc acc) {
  todo
}"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn no_apply_to_each_clause_multiple_case_exprs() {
    assert_no_code_actions!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  wibble(
    case res {
      Ok(_) -> "Ok"
      Error(_) -> "Error"
    },
    case Nil {
      _ -> todo
    }
  )
}

fn wibble(a, b) {
  todo
}"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn no_apply_to_each_clause_complex_expr_with_case() {
    assert_no_code_actions!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  wibble(
    "res is " <>
    case res {
      Ok(_) -> "Ok"
      Error(_) -> "Error"
    },
  )
}

fn wibble(a) {
  todo
}"#,
        find_position_of("wibble").to_selection()
    );
}

#[test]
fn apply_to_each_clause_nested_calls() {
    assert_code_action!(
        APPLY_TO_EACH_CLAUSE_INDIVIDUALLY,
        r#"fn go(res: Result(_, _)) {
  wibble(wibble(
    case res {
      Ok(_) -> "Ok"
      Error(_) -> "Error"
    },
  ))
}

fn wibble(a) {
  todo
}"#,
        find_position_of("wibble").nth_occurrence(2).to_selection()
    );
}
