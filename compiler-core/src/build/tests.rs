// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2022 The Gleam contributors

use crate::{Error, manifest::ManifestPackage};

use super::project_compiler::{BuildTool, usable_build_tools};

#[test]
fn usable_build_tool_unknown() {
    assert_eq!(
        usable_build_tools(&ManifestPackage::default().with_build_tools(&["unknown"])),
        Err(Error::UnsupportedBuildTool {
            package: "".into(),
            build_tools: vec!["unknown".into()],
        })
    )
}

#[test]
fn usable_build_tool_none() {
    assert_eq!(
        usable_build_tools(&ManifestPackage::default()),
        Err(Error::UnsupportedBuildTool {
            package: "".into(),
            build_tools: vec![],
        })
    )
}

#[test]
fn usable_build_tool_unknown_error_message() {
    insta::assert_snapshot!(
        insta::internals::AutoName,
        usable_build_tools(&ManifestPackage::default().with_build_tools(&["unknown"]))
            .unwrap_err()
            .pretty_string()
    );
}

#[test]
fn usable_build_tool_none_error_message() {
    insta::assert_snapshot!(
        insta::internals::AutoName,
        usable_build_tools(&ManifestPackage::default())
            .unwrap_err()
            .pretty_string()
    );
}

#[test]
fn usable_build_tool_only_mix() {
    assert_eq!(
        usable_build_tools(&ManifestPackage::default().with_build_tools(&["mix"])).unwrap(),
        vec![BuildTool::Mix]
    )
}

#[test]
fn usable_build_tool_only_rebar3() {
    assert_eq!(
        usable_build_tools(&ManifestPackage::default().with_build_tools(&["rebar3"])).unwrap(),
        vec![BuildTool::Rebar3]
    )
}

#[test]
fn usable_build_tool_only_gleam() {
    assert_eq!(
        usable_build_tools(&ManifestPackage::default().with_build_tools(&["gleam"])).unwrap(),
        vec![BuildTool::Gleam]
    )
}

#[test]
fn usable_build_tool_mix_then_rebar3() {
    assert_eq!(
        usable_build_tools(&ManifestPackage::default().with_build_tools(&["mix", "rebar3"]))
            .unwrap(),
        vec![BuildTool::Mix, BuildTool::Rebar3]
    )
}
