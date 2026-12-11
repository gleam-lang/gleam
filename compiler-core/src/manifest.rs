// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

use std::collections::{HashMap, HashSet};
use std::fmt;

use crate::Result;
use crate::io::{make_relative, ordered_map};
use crate::requirement::Requirement;
use camino::{Utf8Path, Utf8PathBuf};
use ecow::EcoString;
use hexpm::version::Version;
use itertools::Itertools;

#[derive(Debug, Clone, serde::Serialize, serde::Deserialize, PartialEq, Eq)]
pub struct Manifest {
    #[serde(
        serialize_with = "ordered_map",
        deserialize_with = "super::config::map_with_package_name_keys::deserialize"
    )]
    pub requirements: HashMap<EcoString, Requirement>,
    #[serde(serialize_with = "sorted_vec")]
    pub packages: Vec<ManifestPackage>,
}

impl Manifest {
    // Rather than using the toml library to do serialization we implement it
    // manually so that we can control the formatting.
    // We want to keep entries on a single line each so that they are more
    // resistant to merge conflicts and are easier to fix when it does happen.
    pub fn to_toml(&self, root_path: &Utf8Path) -> String {
        let mut buffer = String::new();
        let Self {
            requirements,
            packages,
        } = self;

        buffer.push_str(
            "# Do not manually edit this file, it is managed by Gleam.
#
# This file locks the dependency versions used, to make your build
# deterministic and to prevent unexpected versions from being included
# in your application.
#
# You should check this file into your source control repository.

",
        );

        // Packages
        buffer.push_str("packages = [\n");
        for ManifestPackage {
            name,
            source,
            version,
            otp_app,
            build_tools,
            requirements,
        } in packages.iter().sorted_by(|a, b| a.name.cmp(&b.name))
        {
            buffer.push_str("  { name = ");
            push_toml_string(&mut buffer, name);
            buffer.push_str(", version = ");
            push_toml_string(&mut buffer, &version.to_string());
            buffer.push_str(", build_tools = [");
            for (i, tool) in build_tools.iter().enumerate() {
                if i != 0 {
                    buffer.push_str(", ");
                }
                push_toml_string(&mut buffer, tool);
            }

            buffer.push_str("], requirements = [");
            for (i, package) in requirements.iter().sorted_by(|a, b| a.cmp(b)).enumerate() {
                if i != 0 {
                    buffer.push_str(", ");
                }
                push_toml_string(&mut buffer, package);
            }
            buffer.push(']');

            if let Some(app) = otp_app {
                buffer.push_str(", otp_app = ");
                push_toml_string(&mut buffer, app);
            }

            match source {
                ManifestPackageSource::Hex { outer_checksum } => {
                    buffer.push_str(r#", source = "hex", outer_checksum = ""#);
                    buffer.push_str(&outer_checksum.base_16_encoded_string());
                    buffer.push('"');
                }
                ManifestPackageSource::Git { repo, commit, path } => {
                    buffer.push_str(r#", source = "git", repo = "#);
                    push_toml_string(&mut buffer, repo);
                    buffer.push_str(", commit = ");
                    push_toml_string(&mut buffer, commit);
                    if let Some(path) = path {
                        buffer.push_str(", path = ");
                        push_toml_string(&mut buffer, &path.as_str().replace('\\', "/"));
                    }
                }
                ManifestPackageSource::Local { path } => {
                    buffer.push_str(r#", source = "local", path = "#);
                    push_toml_string(
                        &mut buffer,
                        &make_relative(root_path, path).as_str().replace('\\', "/"),
                    );
                }
            }

            buffer.push_str(" },\n");
        }
        buffer.push_str("]\n\n");

        // Requirements
        buffer.push_str("[requirements]\n");
        for (name, requirement) in requirements.iter().sorted_by(|a, b| a.0.cmp(b.0)) {
            buffer.push_str(name);
            buffer.push_str(" = ");
            buffer.push_str(&requirement.to_toml(root_path));
            buffer.push('\n');
        }

        buffer
    }
}

fn push_toml_string(buffer: &mut String, value: &str) {
    buffer.push_str(&toml::Value::String(value.into()).to_string());
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord)]
pub struct Base16Checksum(pub Vec<u8>);

impl Base16Checksum {
    pub fn base_16_encoded_string(&self) -> String {
        base16::encode_upper(&self.0)
    }
}

impl serde::Serialize for Base16Checksum {
    fn serialize<S>(&self, serializer: S) -> Result<S::Ok, S::Error>
    where
        S: serde::Serializer,
    {
        serializer.serialize_str(&base16::encode_upper(&self.0))
    }
}

impl<'de> serde::Deserialize<'de> for Base16Checksum {
    fn deserialize<D>(deserializer: D) -> Result<Self, D::Error>
    where
        D: serde::Deserializer<'de>,
    {
        deserializer.deserialize_str(Base16ChecksumVisitor)
    }
}

struct Base16ChecksumVisitor;

impl<'de> serde::de::Visitor<'de> for Base16ChecksumVisitor {
    type Value = Base16Checksum;

    fn expecting(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str("a base 16 checksum")
    }

    fn visit_str<E>(self, value: &str) -> Result<Self::Value, E>
    where
        E: serde::de::Error,
    {
        base16::decode(value)
            .map(Base16Checksum)
            .map_err(serde::de::Error::custom)
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, serde::Serialize, serde::Deserialize)]
pub struct ManifestPackage {
    #[serde(deserialize_with = "super::config::package_name::deserialize")]
    pub name: EcoString,
    pub version: Version,
    pub build_tools: Vec<EcoString>,
    #[serde(
        default,
        deserialize_with = "super::config::package_name::optional_deserialize"
    )]
    pub otp_app: Option<EcoString>,
    #[serde(serialize_with = "sorted_vec")]
    pub requirements: Vec<EcoString>,
    #[serde(flatten)]
    pub source: ManifestPackageSource,
}

impl ManifestPackage {
    pub fn with_build_tools(mut self, build_tools: &'static [&'static str]) -> Self {
        self.build_tools = build_tools.iter().map(|s| (*s).into()).collect();
        self
    }

    pub fn application_name(&self) -> &EcoString {
        match self.otp_app {
            Some(ref app) => app,
            None => &self.name,
        }
    }

    #[inline]
    pub fn is_hex(&self) -> bool {
        matches!(self.source, ManifestPackageSource::Hex { .. })
    }

    #[inline]
    pub fn is_local(&self) -> bool {
        matches!(self.source, ManifestPackageSource::Local { .. })
    }

    #[inline]
    pub fn is_git(&self) -> bool {
        matches!(self.source, ManifestPackageSource::Git { .. })
    }
}

#[cfg(test)]
impl Default for ManifestPackage {
    fn default() -> Self {
        Self {
            name: EcoString::new(),
            build_tools: vec![],
            otp_app: None,
            requirements: vec![],
            version: Version::new(1, 0, 0),
            source: ManifestPackageSource::Hex {
                outer_checksum: Base16Checksum(vec![]),
            },
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, serde::Serialize, serde::Deserialize)]
#[serde(tag = "source")]
pub enum ManifestPackageSource {
    #[serde(rename = "hex")]
    Hex { outer_checksum: Base16Checksum },
    #[serde(rename = "git")]
    Git {
        repo: EcoString,
        commit: EcoString,
        #[serde(
            default,
            skip_serializing_if = "Option::is_none",
            deserialize_with = "super::config::package_scoped_path::optional_deserialize"
        )]
        path: Option<Utf8PathBuf>,
    },
    #[serde(rename = "local")]
    Local { path: Utf8PathBuf }, // should be the canonical path
}

impl ManifestPackageSource {
    pub fn kind(&self) -> ManifestPackageSourceKind {
        match self {
            ManifestPackageSource::Hex { .. } => ManifestPackageSourceKind::Hex,
            ManifestPackageSource::Git { .. } => ManifestPackageSourceKind::Git,
            ManifestPackageSource::Local { .. } => ManifestPackageSourceKind::Local,
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy)]
pub enum ManifestPackageSourceKind {
    Hex,
    Git,
    Local,
}

fn sorted_vec<S, T>(value: &[T], serializer: S) -> Result<S::Ok, S::Error>
where
    S: serde::Serializer,
    T: serde::Serialize + Ord,
{
    use serde::Serialize;
    let mut value: Vec<&T> = value.iter().collect();
    value.sort();
    value.serialize(serializer)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[cfg(windows)]
    const HOME: &'static str = "C:\\home\\louis\\packages\\some_folder";

    #[cfg(not(windows))]
    const HOME: &str = "/home/louis/packages/some_folder";

    #[cfg(windows)]
    const PACKAGE: &'static str = "C:\\home\\louis\\packages\\path\\to\\package";

    #[cfg(not(windows))]
    const PACKAGE: &str = "/home/louis/packages/path/to/package";

    #[cfg(windows)]
    const PACKAGE_WITH_UNC: &'static str = "\\\\?\\C:\\home\\louis\\packages\\path\\to\\package";

    #[test]
    fn manifest_toml_format() {
        let manifest = Manifest {
            requirements: [
                ("zzz".into(), Requirement::hex("> 0.0.0").unwrap()),
                ("aaa".into(), Requirement::hex("> 0.0.0").unwrap()),
                (
                    "awsome_local2".into(),
                    Requirement::git("https://github.com/gleam-lang/gleam.git", "bd9fe02f"),
                ),
                (
                    "awsome_local3".into(),
                    Requirement::git_with_path(
                        "https://github.com/gleam-lang/gleam.git",
                        "bd9fe02f",
                        "packages/sub",
                    ),
                ),
                (
                    "awsome_local1".into(),
                    Requirement::path("../path/to/package"),
                ),
                ("gleam_stdlib".into(), Requirement::hex("~> 0.17").unwrap()),
                ("gleeunit".into(), Requirement::hex("~> 0.1").unwrap()),
            ]
            .into(),
            packages: vec![
                ManifestPackage {
                    name: "gleam_stdlib".into(),
                    version: Version::new(0, 17, 1),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![1, 22]),
                    },
                },
                ManifestPackage {
                    name: "aaa".into(),
                    version: Version::new(0, 4, 0),
                    build_tools: ["rebar3".into(), "make".into()].into(),
                    otp_app: Some("aaa_app".into()),
                    requirements: vec!["zzz".into(), "gleam_stdlib".into()],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![3, 22]),
                    },
                },
                ManifestPackage {
                    name: "zzz".into(),
                    version: Version::new(0, 4, 0),
                    build_tools: ["mix".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![3, 22]),
                    },
                },
                ManifestPackage {
                    name: "awsome_local2".into(),
                    version: Version::new(1, 2, 3),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Git {
                        repo: "https://github.com/gleam-lang/gleam.git".into(),
                        commit: "bd9fe02f72250e6a136967917bcb1bdccaffa3c8".into(),
                        path: None,
                    },
                },
                ManifestPackage {
                    name: "awsome_local3".into(),
                    version: Version::new(1, 2, 3),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Git {
                        repo: "https://github.com/gleam-lang/gleam.git".into(),
                        commit: "bd9fe02f72250e6a136967917bcb1bdccaffa3c8".into(),
                        path: Some("packages/sub".into()),
                    },
                },
                ManifestPackage {
                    name: "awsome_local1".into(),
                    version: Version::new(1, 2, 3),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Local {
                        path: PACKAGE.into(),
                    },
                },
                ManifestPackage {
                    name: "gleeunit".into(),
                    version: Version::new(0, 4, 0),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec!["gleam_stdlib".into()],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![3, 46]),
                    },
                },
            ],
        };

        let buffer = manifest.to_toml(HOME.into());
        assert_eq!(
            buffer,
            r#"# Do not manually edit this file, it is managed by Gleam.
#
# This file locks the dependency versions used, to make your build
# deterministic and to prevent unexpected versions from being included
# in your application.
#
# You should check this file into your source control repository.

packages = [
  { name = "aaa", version = "0.4.0", build_tools = ["rebar3", "make"], requirements = ["gleam_stdlib", "zzz"], otp_app = "aaa_app", source = "hex", outer_checksum = "0316" },
  { name = "awsome_local1", version = "1.2.3", build_tools = ["gleam"], requirements = [], source = "local", path = "../path/to/package" },
  { name = "awsome_local2", version = "1.2.3", build_tools = ["gleam"], requirements = [], source = "git", repo = "https://github.com/gleam-lang/gleam.git", commit = "bd9fe02f72250e6a136967917bcb1bdccaffa3c8" },
  { name = "awsome_local3", version = "1.2.3", build_tools = ["gleam"], requirements = [], source = "git", repo = "https://github.com/gleam-lang/gleam.git", commit = "bd9fe02f72250e6a136967917bcb1bdccaffa3c8", path = "packages/sub" },
  { name = "gleam_stdlib", version = "0.17.1", build_tools = ["gleam"], requirements = [], source = "hex", outer_checksum = "0116" },
  { name = "gleeunit", version = "0.4.0", build_tools = ["gleam"], requirements = ["gleam_stdlib"], source = "hex", outer_checksum = "032E" },
  { name = "zzz", version = "0.4.0", build_tools = ["mix"], requirements = [], source = "hex", outer_checksum = "0316" },
]

[requirements]
aaa = { version = "> 0.0.0" }
awsome_local1 = { path = "../path/to/package" }
awsome_local2 = { git = "https://github.com/gleam-lang/gleam.git", ref = "bd9fe02f" }
awsome_local3 = { git = "https://github.com/gleam-lang/gleam.git", ref = "bd9fe02f", path = "packages/sub" }
gleam_stdlib = { version = "~> 0.17" }
gleeunit = { version = "~> 0.1" }
zzz = { version = "> 0.0.0" }
"#
        );
    }

    #[test]
    fn git_package_path_with_backslashes_is_normalised() {
        let manifest = Manifest {
            requirements: HashMap::new(),
            packages: vec![ManifestPackage {
                name: "wibble".into(),
                version: Version::new(1, 0, 0),
                build_tools: ["gleam".into()].into(),
                otp_app: None,
                requirements: vec![],
                source: ManifestPackageSource::Git {
                    repo: "https://github.com/gleam-lang/gleam.git".into(),
                    commit: "bd9fe02f72250e6a136967917bcb1bdccaffa3c8".into(),
                    path: Some("packages\\wibble".into()),
                },
            }],
        };

        let buffer = manifest.to_toml(HOME.into());
        assert_eq!(
            buffer,
            r#"# Do not manually edit this file, it is managed by Gleam.
#
# This file locks the dependency versions used, to make your build
# deterministic and to prevent unexpected versions from being included
# in your application.
#
# You should check this file into your source control repository.

packages = [
  { name = "wibble", version = "1.0.0", build_tools = ["gleam"], requirements = [], source = "git", repo = "https://github.com/gleam-lang/gleam.git", commit = "bd9fe02f72250e6a136967917bcb1bdccaffa3c8", path = "packages/wibble" },
]

[requirements]
"#
        );
    }

    #[test]
    fn manifest_toml_escapes_strings() {
        let manifest = Manifest {
            requirements: HashMap::new(),
            packages: vec![ManifestPackage {
                name: "wibble".into(),
                version: Version::new(1, 0, 0),
                build_tools: ["wob\"ble".into(), "wub\\".into(), "line\nbreak".into()].into(),
                otp_app: Some("wibble".into()),
                requirements: vec![],
                source: ManifestPackageSource::Hex {
                    outer_checksum: Base16Checksum(vec![1, 22]),
                },
            }],
        };

        let parsed: Manifest = toml::from_str(&manifest.to_toml(HOME.into())).unwrap();
        assert_eq!(parsed.packages, manifest.packages);
    }

    #[cfg(windows)]
    #[test]
    fn manifest_toml_format_with_unc() {
        let manifest = Manifest {
            requirements: [
                ("zzz".into(), Requirement::hex("> 0.0.0").unwrap()),
                ("aaa".into(), Requirement::hex("> 0.0.0").unwrap()),
                (
                    "awsome_local2".into(),
                    Requirement::git("https://github.com/gleam-lang/gleam.git", "main"),
                ),
                (
                    "awsome_local1".into(),
                    Requirement::path("../path/to/package"),
                ),
                ("gleam_stdlib".into(), Requirement::hex("~> 0.17").unwrap()),
                ("gleeunit".into(), Requirement::hex("~> 0.1").unwrap()),
            ]
            .into(),
            packages: vec![
                ManifestPackage {
                    name: "gleam_stdlib".into(),
                    version: Version::new(0, 17, 1),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![1, 22]),
                    },
                },
                ManifestPackage {
                    name: "aaa".into(),
                    version: Version::new(0, 4, 0),
                    build_tools: ["rebar3".into(), "make".into()].into(),
                    otp_app: Some("aaa_app".into()),
                    requirements: vec!["zzz".into(), "gleam_stdlib".into()],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![3, 22]),
                    },
                },
                ManifestPackage {
                    name: "zzz".into(),
                    version: Version::new(0, 4, 0),
                    build_tools: ["mix".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![3, 22]),
                    },
                },
                ManifestPackage {
                    name: "awsome_local2".into(),
                    version: Version::new(1, 2, 3),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Git {
                        repo: "https://github.com/gleam-lang/gleam.git".into(),
                        commit: "bd9fe02f72250e6a136967917bcb1bdccaffa3c8".into(),
                        path: None,
                    },
                },
                ManifestPackage {
                    name: "awsome_local1".into(),
                    version: Version::new(1, 2, 3),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec![],
                    source: ManifestPackageSource::Local {
                        path: PACKAGE_WITH_UNC.into(),
                    },
                },
                ManifestPackage {
                    name: "gleeunit".into(),
                    version: Version::new(0, 4, 0),
                    build_tools: ["gleam".into()].into(),
                    otp_app: None,
                    requirements: vec!["gleam_stdlib".into()],
                    source: ManifestPackageSource::Hex {
                        outer_checksum: Base16Checksum(vec![3, 46]),
                    },
                },
            ],
        };

        let buffer = manifest.to_toml(HOME.into());
        assert_eq!(
            buffer,
            r#"# Do not manually edit this file, it is managed by Gleam.
#
# This file locks the dependency versions used, to make your build
# deterministic and to prevent unexpected versions from being included
# in your application.
#
# You should check this file into your source control repository.

packages = [
  { name = "aaa", version = "0.4.0", build_tools = ["rebar3", "make"], requirements = ["gleam_stdlib", "zzz"], otp_app = "aaa_app", source = "hex", outer_checksum = "0316" },
  { name = "awsome_local1", version = "1.2.3", build_tools = ["gleam"], requirements = [], source = "local", path = "../path/to/package" },
  { name = "awsome_local2", version = "1.2.3", build_tools = ["gleam"], requirements = [], source = "git", repo = "https://github.com/gleam-lang/gleam.git", commit = "bd9fe02f72250e6a136967917bcb1bdccaffa3c8" },
  { name = "gleam_stdlib", version = "0.17.1", build_tools = ["gleam"], requirements = [], source = "hex", outer_checksum = "0116" },
  { name = "gleeunit", version = "0.4.0", build_tools = ["gleam"], requirements = ["gleam_stdlib"], source = "hex", outer_checksum = "032E" },
  { name = "zzz", version = "0.4.0", build_tools = ["mix"], requirements = [], source = "hex", outer_checksum = "0316" },
]

[requirements]
aaa = { version = "> 0.0.0" }
awsome_local1 = { path = "../path/to/package" }
awsome_local2 = { git = "https://github.com/gleam-lang/gleam.git", ref = "main" }
gleam_stdlib = { version = "~> 0.17" }
gleeunit = { version = "~> 0.1" }
zzz = { version = "> 0.0.0" }
"#
        );
    }
}

#[derive(Debug)]
pub struct Resolved {
    pub manifest: Manifest,
    pub package_changes: PackageChanges,
    pub requirements_changed: bool,
    pub packages_needing_metadata: HashSet<EcoString>,
}

#[derive(Debug)]
pub struct PackageChanges {
    pub added: Vec<(EcoString, Version)>,
    pub changed: Vec<Changed>,
    /// When updating git dependencies, it is possible to update to a newer commit
    /// without updating the version of the package (which is specified in
    /// `gleam.toml`). In this case, we still want to record the change, but it
    /// must be stored differently.
    pub changed_git: Vec<ChangedGit>,
    pub removed: Vec<EcoString>,
}

#[derive(Debug, PartialEq)]
pub struct Changed {
    pub name: EcoString,
    pub old: Version,
    pub new: Version,
    /// Hex packages can be diffed on hex.pm, git and path dependencies cannot.
    pub from_hex: bool,
}

#[derive(Debug, PartialEq)]
pub struct ChangedGit {
    pub name: EcoString,
    pub old_hash: EcoString,
    pub new_hash: EcoString,
}

impl Resolved {
    pub fn any_changes(&self) -> bool {
        self.requirements_changed || self.package_changes.any_changes()
    }

    pub fn all_added(
        manifest: Manifest,
        packages_needing_metadata: HashSet<EcoString>,
    ) -> Resolved {
        let added = manifest
            .packages
            .iter()
            .map(|package| (package.name.clone(), package.version.clone()))
            .collect();
        Self {
            manifest,
            requirements_changed: true,
            packages_needing_metadata,
            package_changes: PackageChanges {
                added,
                changed: vec![],
                changed_git: vec![],
                removed: vec![],
            },
        }
    }

    pub fn no_change(manifest: Manifest) -> Self {
        Self {
            manifest,
            requirements_changed: false,
            packages_needing_metadata: HashSet::new(),
            package_changes: PackageChanges {
                added: vec![],
                changed: vec![],
                changed_git: vec![],
                removed: vec![],
            },
        }
    }
}

impl PackageChanges {
    pub fn any_changes(&self) -> bool {
        !self.added.is_empty()
            || !self.changed.is_empty()
            || !self.changed_git.is_empty()
            || !self.removed.is_empty()
    }

    /// Compare the old and new versions of the manifest and determine the package changes
    pub fn between_manifests(old: &Manifest, new: &Manifest) -> Self {
        let mut added = vec![];
        let mut changed = vec![];
        let mut changed_git = vec![];
        let mut removed = vec![];
        let mut old: HashMap<_, _> = old
            .packages
            .iter()
            .map(|package| (&package.name, package))
            .collect();

        for new in &new.packages {
            match old.remove(&new.name) {
                // If the kind of source changed, the packages bear essentially no connection
                Some(old) if new.source.kind() != old.source.kind() => {
                    removed.push(old.name.clone());
                    added.push((new.name.clone(), new.version.clone()));
                }
                Some(old) if old.version == new.version => match (&old.source, &new.source) {
                    (
                        ManifestPackageSource::Git {
                            commit: old_hash,
                            path: old_path,
                            ..
                        },
                        ManifestPackageSource::Git {
                            commit: new_hash,
                            path: new_path,
                            ..
                        },
                    ) if old_hash != new_hash || old_path != new_path => {
                        changed_git.push(ChangedGit {
                            name: new.name.clone(),
                            old_hash: old_hash.clone(),
                            new_hash: new_hash.clone(),
                        });
                    }
                    (
                        ManifestPackageSource::Hex { .. }
                        | ManifestPackageSource::Local { .. }
                        | ManifestPackageSource::Git { .. },
                        _,
                    ) => {}
                },
                Some(old) => {
                    changed.push(Changed {
                        name: new.name.clone(),
                        old: old.version.clone(),
                        new: new.version.clone(),
                        from_hex: matches!(new.source, ManifestPackageSource::Hex { .. }),
                    });
                }
                None => {
                    added.push((new.name.clone(), new.version.clone()));
                }
            }
        }

        removed.extend(old.into_keys().cloned());

        Self {
            added,
            changed,
            changed_git,
            removed,
        }
    }
}

#[cfg(test)]
mod manifest_update_tests {
    use std::collections::HashMap;

    use ecow::EcoString;
    use hexpm::version::Version;

    use crate::manifest::{
        Base16Checksum, Changed, ChangedGit, Manifest, ManifestPackage, ManifestPackageSource,
        PackageChanges,
    };

    #[test]
    fn resolved_with_updated() {
        let package = |name: &str, version| ManifestPackage {
            name: EcoString::from(name),
            version,
            build_tools: vec![],
            otp_app: None,
            requirements: vec![],
            source: ManifestPackageSource::Hex {
                outer_checksum: Base16Checksum(vec![]),
            },
        };

        let old = Manifest {
            requirements: HashMap::new(),
            packages: vec![
                package("unchanged1", Version::new(3, 0, 0)),
                package("unchanged2", Version::new(0, 1, 0)),
                package("changed1", Version::new(3, 0, 0)),
                package("changed2", Version::new(0, 1, 0)),
                package("removed1", Version::new(10, 0, 0)),
                package("removed2", Version::new(20, 1, 0)),
            ],
        };

        let new = Manifest {
            requirements: HashMap::new(),
            packages: vec![
                package("new1", Version::new(1, 0, 0)),
                package("new2", Version::new(2, 1, 0)),
                package("unchanged1", Version::new(3, 0, 0)),
                package("unchanged2", Version::new(0, 1, 0)),
                package("changed1", Version::new(5, 0, 0)),
                package("changed2", Version::new(3, 0, 0)),
            ],
        };

        let mut changes = PackageChanges::between_manifests(&old, &new);
        changes.added.sort();
        changes.changed.sort_by(|a, b| a.name.cmp(&b.name));
        changes.removed.sort();

        assert_eq!(
            changes.added,
            vec![
                ("new1".into(), Version::new(1, 0, 0)),
                ("new2".into(), Version::new(2, 1, 0)),
            ]
        );

        assert_eq!(
            changes.changed,
            vec![
                Changed {
                    name: "changed1".into(),
                    old: Version::new(3, 0, 0),
                    new: Version::new(5, 0, 0),
                    from_hex: true
                },
                Changed {
                    name: "changed2".into(),
                    old: Version::new(0, 1, 0),
                    new: Version::new(3, 0, 0),
                    from_hex: true
                },
            ]
        );

        assert_eq!(
            changes.removed,
            vec![EcoString::from("removed1"), EcoString::from("removed2")]
        );
    }

    #[test]
    fn resolved_with_source_type_change() {
        let name = EcoString::from("wibble");
        let version = Version::new(1, 0, 0);
        let package = |source| ManifestPackage {
            name: name.clone(),
            version: version.clone(),
            build_tools: vec![],
            otp_app: None,
            requirements: vec![],
            source,
        };

        let old = Manifest {
            requirements: HashMap::new(),
            packages: vec![package(ManifestPackageSource::Local {
                path: "wibble".into(),
            })],
        };

        let new = Manifest {
            requirements: HashMap::new(),
            packages: vec![package(ManifestPackageSource::Hex {
                outer_checksum: Base16Checksum(vec![]),
            })],
        };

        let changes = PackageChanges::between_manifests(&old, &new);
        assert!(changes.changed.is_empty());
        assert_eq!(changes.removed, vec![name.clone()]);
        assert_eq!(changes.added, vec![(name.clone(), version.clone())]);
    }

    #[test]
    fn resolved_with_local_version_change_is_not_from_hex() {
        let package = |version| ManifestPackage {
            name: "wibble".into(),
            version,
            build_tools: vec![],
            otp_app: None,
            requirements: vec![],
            source: ManifestPackageSource::Local {
                path: "wibble".into(),
            },
        };

        let old = Manifest {
            requirements: HashMap::new(),
            packages: vec![package(Version::new(1, 0, 0))],
        };
        let new = Manifest {
            requirements: HashMap::new(),
            packages: vec![package(Version::new(2, 0, 0))],
        };

        let changes = PackageChanges::between_manifests(&old, &new);
        assert_eq!(
            changes.changed,
            vec![Changed {
                name: "wibble".into(),
                old: Version::new(1, 0, 0),
                new: Version::new(2, 0, 0),
                from_hex: false
            }]
        );
    }

    #[test]
    fn resolved_with_git_path_change_same_commit() {
        let name = EcoString::from("wibble");
        let commit = EcoString::from("bd9fe02f72250e6a136967917bcb1bdccaffa3c8");
        let package = |path: &str| ManifestPackage {
            name: name.clone(),
            version: Version::new(1, 0, 0),
            build_tools: vec![],
            otp_app: None,
            requirements: vec![],
            source: ManifestPackageSource::Git {
                repo: "https://github.com/gleam-lang/gleam.git".into(),
                commit: commit.clone(),
                path: Some(path.into()),
            },
        };

        let old = Manifest {
            requirements: HashMap::new(),
            packages: vec![package("packages/a")],
        };
        let new = Manifest {
            requirements: HashMap::new(),
            packages: vec![package("packages/b")],
        };

        let changes = PackageChanges::between_manifests(&old, &new);
        assert_eq!(
            changes.changed_git,
            vec![ChangedGit {
                name: name.clone(),
                old_hash: commit.clone(),
                new_hash: commit.clone(),
            }]
        );
        assert!(changes.added.is_empty());
        assert!(changes.changed.is_empty());
        assert!(changes.removed.is_empty());
    }
}

#[test]
fn invalid_requirements_dependency_name() {
    // This is valid toml but wibble/wobble is not a valid package name
    let toml = r#"# This file was generated by Gleam
# You typically do not need to edit this file

packages = [
  { name = "gleam_stdlib", version = "0.58.0", build_tools = ["gleam"], requirements = [], otp_app = "gleam_stdlib", source = "hex", outer_checksum = "091F2D2C4A3A4E2047986C47E2C2C9D728A4E068ABB31FDA17B0D347E6248467" },
]

[requirements]
"wibble/wobble" = { version = ">= 0.58.0 and < 2.0.0" }
"#;

    let manifest: Result<Manifest, _> = toml::from_str(toml);
    let error = manifest.expect_err("should fail to deserialise because invalid name");
    insta::assert_snapshot!(insta::internals::AutoName, error.to_string());
}

#[test]
fn invalid_packages_dependency_name() {
    // This is valid toml but wibble/wobble is not a valid package name
    let toml = r#"# This file was generated by Gleam
# You typically do not need to edit this file

packages = [
  { name = "wibble/wobble", version = "0.58.0", build_tools = ["gleam"], requirements = [], otp_app = "gleam_stdlib", source = "hex", outer_checksum = "091F2D2C4A3A4E2047986C47E2C2C9D728A4E068ABB31FDA17B0D347E6248467" },
]

[requirements]
gleam_stdlib = { version = ">= 0.58.0 and < 2.0.0" }
"#;

    let manifest: Result<Manifest, _> = toml::from_str(toml);
    let error = manifest.expect_err("should fail to deserialise because invalid name");
    insta::assert_snapshot!(insta::internals::AutoName, error.to_string());
}

#[test]
fn invalid_packages_otp_app_name() {
    // This is valid toml but wibble/wobble is not a valid package name
    let toml = r#"# This file was generated by Gleam
# You typically do not need to edit this file

packages = [
  { name = "gleam_stdlib", version = "0.58.0", build_tools = ["gleam"], requirements = [], otp_app = "wibble/wobble", source = "hex", outer_checksum = "091F2D2C4A3A4E2047986C47E2C2C9D728A4E068ABB31FDA17B0D347E6248467" },
]

[requirements]
gleam_stdlib = { version = ">= 0.58.0 and < 2.0.0" }
"#;

    let manifest: Result<Manifest, _> = toml::from_str(toml);
    let error = manifest.expect_err("should fail to deserialise because invalid name");
    insta::assert_snapshot!(insta::internals::AutoName, error.to_string());
}

#[test]
fn git_package_with_escaping_path() {
    let toml = r#"# This file was generated by Gleam
# You typically do not need to edit this file

packages = [
  { name = "wibble", version = "0.1.0", build_tools = ["gleam"], requirements = [], source = "git", repo = "https://github.com/gleam-lang/gleam.git", commit = "bd9fe02f72250e6a136967917bcb1bdccaffa3c8", path = "../escape" },
]

[requirements]
wibble = { git = "https://github.com/gleam-lang/gleam.git", ref = "main", path = "wibble" }
"#;

    let manifest: Result<Manifest, _> = toml::from_str(toml);
    let error =
        manifest.expect_err("should fail to deserialise because path escapes the repository");
    insta::assert_snapshot!(insta::internals::AutoName, error.to_string());
}

#[test]
fn no_otp_app() {
    // This is valid toml but wibble/wobble is not a valid package name
    let toml = r#"# This file was generated by Gleam
# You typically do not need to edit this file

packages = [
  { name = "gleam_stdlib", version = "0.58.0", build_tools = ["gleam"], requirements = [], source = "hex", outer_checksum = "091F2D2C4A3A4E2047986C47E2C2C9D728A4E068ABB31FDA17B0D347E6248467" },
]

[requirements]
gleam_stdlib = { version = ">= 0.58.0 and < 2.0.0" }
"#;

    let manifest: Result<Manifest, _> = toml::from_str(toml);
    assert!(manifest.is_ok());
}
