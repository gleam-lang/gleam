// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

use camino::{Utf8Path, Utf8PathBuf};
use ecow::EcoString;
use flate2::{Compression, write::GzEncoder};
use gleam_core::{
    Error, Result,
    analyse::TargetSupport,
    ast::{CallArg, Statement, TypedExpr, TypedFunction},
    build::{Codegen, Compile, ErlangOutput, Mode, Options, Package, Target},
    config::{GleamVersion, PackageConfig, Repository, SpdxLicense},
    dependency::PackageFetcher as _,
    docs::{Dependency, DependencyKind, DocContext},
    error::{FileIoCause, InvalidReadmeReason, SmallVersion, wrap},
    hex,
    io::HttpClient as _,
    manifest::ManifestPackageSource,
    paths::{self, ProjectPaths},
    requirement::Requirement,
    type_::ModuleInterface,
    version_bump::{VersionBump, VersionChanges, detect_changes, show_diffs},
};
use hexpm::version::{Range, Version};
use itertools::Itertools;
use regex::Regex;
use sha2::Digest;
use std::{collections::HashMap, io::Write, sync::OnceLock};

use crate::{
    build, cli, dependencies::HttpPackageFetcher, docs, fs, http::HttpClient, new::default_readme,
};

const CORE_TEAM_PUBLISH_PASSWORD: &str = "Trans rights are human rights";

pub fn command(paths: &ProjectPaths, replace: bool, i_am_sure: bool) -> Result<()> {
    let mut config = crate::config::root_config(paths)?;

    let should_publish = check_for_gleam_prefix(&config)? && check_repo_url(&config, i_am_sure)?;
    check_for_invalid_readme(&config, paths)?;
    check_for_version_zero(&config)?;

    if !should_publish {
        println!("Not publishing.");
        return Ok(());
    }

    let Tarball {
        mut compile_result,
        cached_modules,
        data: package_tarball,
        src_files_added,
        generated_files_added,
        dependencies,
    } = do_build_hex_tarball(paths, &mut config)?;

    let runtime = tokio::runtime::Runtime::new().expect("Unable to start Tokio async runtime");
    let http = HttpClient::new();
    let hex_config = hexpm::Config::new();

    check_for_name_squatting(&compile_result)?;
    check_for_multiple_top_level_modules(&compile_result, i_am_sure)?;
    check_for_default_main(&compile_result)?;

    // Build HTML documentation
    let docs_tarball = fs::create_tar_archive(docs::build_documentation(
        paths,
        &config,
        dependencies,
        &mut compile_result,
        DocContext::HexPublish,
        &cached_modules,
    )?)?;

    if !check_version_changes(&config, cached_modules, &runtime, &hex_config, &http)? {
        println!("Not publishing.");
        return Ok(());
    }

    // Ask user if this is correct
    if !generated_files_added.is_empty() {
        println!("\nGenerated files:");
        for file in generated_files_added.iter().sorted() {
            println!("  - {}", file.0);
        }
    }
    println!("\nSource files:");
    for file in src_files_added.iter().sorted() {
        println!("  - {file}");
    }
    println!("\nName: {}", config.name);
    println!("Version: {}", config.version);

    let should_publish = i_am_sure || cli::confirm("\nDo you wish to publish this package?")?;
    if !should_publish {
        println!("Not publishing.");
        return Ok(());
    }

    let credentials = crate::hex::HexAuthentication::new(&runtime, &http, hex_config.clone())
        .get_or_create_api_credentials()?;
    let credentials = crate::hex::write_credentials(&credentials)?;
    cli::print_publishing(&config.name, &config.version);

    runtime.block_on(hex::publish_package(
        package_tarball,
        config.version.to_string(),
        &config.name,
        &credentials,
        &hex_config,
        replace,
        &http,
    ))?;

    cli::print_publishing_documentation();
    runtime.block_on(hex::publish_documentation(
        &config.name,
        &config.version,
        docs_tarball,
        &credentials,
        &hex_config,
        &http,
    ))?;
    cli::print_published("package and documentation");
    println!(
        "\nView your package at https://hex.pm/packages/{}",
        config.name
    );

    // Prompt the user to make a git tag if they have not.
    let has_repo = config.repository.is_some();
    let repository_root = fs::get_git_repository_root(".".into());
    if has_repo && let Some(repository_root) = repository_root {
        let git = repository_root.join(".git");

        let tag_name = config.tag_for_version(&config.version);
        let git_tag = git.join("refs").join("tags").join(&tag_name);
        let tag_exists = git_tag.exists();

        if !tag_exists {
            println!(
                "
Please push a git tag for this release so source code links in the
HTML documentation will work:

    git tag {tag_name}
    git push origin {tag_name}
"
            );
        }
    }
    Ok(())
}

static MARKDOWN_COMMENT: OnceLock<Regex> = OnceLock::new();

fn check_for_invalid_readme(config: &PackageConfig, paths: &ProjectPaths) -> Result<(), Error> {
    let normalise = |string: String| {
        // We need to start by stripping away all markdown comments, otherwise
        // an empty markdown document with just some comments would erroneously
        // be considered not empty!
        MARKDOWN_COMMENT
            .get_or_init(|| {
                Regex::new("<!--(?s:.*?)-->")
                    //              ^^^ ^^^ Match with any character until you run
                    //                  into a '-->'
                    //           ^^^ This means: within this non capturing group
                    //               '.' should also match with newlines.
                    //               We need it because comments can span multiple lines!
                    .expect("readme comment RE regex")
            })
            .replace_all(&string, "")
            .trim()
            .replace("\r\n", "")
            .replace("\n", "")
            .replace("\t", "")
            .replace(" ", "")
    };

    let project_readme = match fs::read(paths.readme()) {
        Err(Error::FileIo {
            cause: FileIoCause::NotFound,
            ..
        }) => {
            return Err(Error::CannotPublishWithInvalidReadme {
                reason: InvalidReadmeReason::Missing,
            });
        }
        Err(error) => return Err(error),
        Ok(project_readme) => project_readme,
    };

    let normalised_project_readme = normalise(project_readme);
    if normalised_project_readme.is_empty() {
        return Err(Error::CannotPublishWithInvalidReadme {
            reason: InvalidReadmeReason::Empty,
        });
    }

    let default_readme = default_readme(config.name.as_str());
    if normalised_project_readme == normalise(default_readme) {
        return Err(Error::CannotPublishWithInvalidReadme {
            reason: InvalidReadmeReason::Default,
        });
    }

    Ok(())
}

fn check_for_name_squatting(package: &Package) -> Result<(), Error> {
    if package.modules.len() > 1 {
        return Ok(());
    }

    let Some(module) = package.modules.first() else {
        return Err(Error::HexPackageSquatting);
    };

    if module.dependencies.len() > 1 {
        return Ok(());
    }

    if module.ast.definitions_len() > 2 {
        return Ok(());
    }

    let Some(main) = module
        .ast
        .definitions
        .functions
        .iter()
        .find_map(|function| function.main_function())
    else {
        return Ok(());
    };

    if let Some(first) = &main.body.first()
        && first.is_println()
    {
        return Err(Error::HexPackageSquatting);
    }

    Ok(())
}

/// Checks if publishing packages contain default main functions.
/// Main functions with documentation are considered intentional and allowed.
fn check_for_default_main(package: &Package) -> Result<(), Error> {
    let package_name = &package.config.name;

    let has_default_main = package
        .modules
        .iter()
        .flat_map(|module| module.ast.definitions.functions.iter())
        .filter_map(|function| function.main_function())
        .any(|main| main.documentation.is_none() && is_default_main(main, package_name));

    if has_default_main {
        return Err(Error::CannotPublishWithDefaultMain {
            package_name: package_name.clone(),
        });
    }

    Ok(())
}

fn is_default_main(main: &TypedFunction, package_name: &EcoString) -> bool {
    if main.body.len() != 1 {
        return false;
    }

    let Some(Statement::Expression(expression)) = main.body.first() else {
        return false;
    };

    if !expression.is_println() {
        return false;
    }

    match expression {
        TypedExpr::Call { arguments, .. } => {
            if arguments.len() != 1 {
                return false;
            }

            match arguments.first() {
                Some(CallArg {
                    value: TypedExpr::String { value, .. },
                    ..
                }) => {
                    let default_argument = format!("Hello from {}!", package_name);
                    value == &default_argument
                }
                _ => false,
            }
        }
        _ => false,
    }
}

fn check_for_multiple_top_level_modules(package: &Package, i_am_sure: bool) -> Result<(), Error> {
    // Collect top-level module names
    let mut top_level_module_names = package
        .modules
        .iter()
        .filter_map(|module| {
            // Top-level modules are those that don't contain any path separators
            if module.name.contains('/') {
                None
            } else {
                Some(module.name.clone())
            }
        })
        .collect::<Vec<_>>();

    // Remove duplicates
    top_level_module_names.sort_unstable();
    top_level_module_names.dedup();

    // If more than one top-level module name is found, prompt for confirmation
    if top_level_module_names.len() > 1 {
        let text = wrap(&format!(
            "Your package defines multiple top-level modules: {}.

Defining multiple top-level modules can lead to namespace pollution \
and potential conflicts for consumers.

To fix this, move all your modules under a single top-level module of your choice.

For example:
  src/{1}.gleam
  src/{1}/module1.gleam
  src/{1}/module2.gleam",
            top_level_module_names.join(", "),
            package.config.name
        ));
        println!("{text}\n");

        let should_publish =
            i_am_sure || cli::confirm("\nDo you wish to continue publishing this package?")?;
        println!();

        if !should_publish {
            println!("Not publishing.");
            std::process::exit(0);
        }
    }

    Ok(())
}

fn check_repo_url(config: &PackageConfig, i_am_sure: bool) -> Result<bool, Error> {
    let Some(repo) = config.repository.as_ref() else {
        return Ok(true);
    };
    let url = repo.url();

    let runtime = tokio::runtime::Runtime::new().expect("Unable to start Tokio async runtime");
    let response = runtime
        .block_on(reqwest::get(&url))
        .map_err(Error::http_reqwest_error)?;

    if response.status().is_success() {
        return Ok(true);
    }

    println!(
        "The repository configuration in your `gleam.toml` file does not appear to be
valid, {} returned status {}",
        url,
        response.status()
    );
    let should_publish = i_am_sure || cli::confirm("\nDo you wish to continue?")?;
    println!();
    Ok(should_publish)
}

/// Ask for confirmation if the package name if a v0.x.x version
fn check_for_version_zero(config: &PackageConfig) -> Result<(), Error> {
    if config.version.major == 0 {
        Err(Error::CannotPublishV0)
    } else {
        Ok(())
    }
}

/// Checks that the changes in this version match up with the bump in version
/// number (major, minor, or patch)
fn check_version_changes(
    config: &PackageConfig,
    modules: imbl::HashMap<EcoString, ModuleInterface>,
    runtime: &tokio::runtime::Runtime,
    hex_config: &hexpm::Config,
    http: &HttpClient,
) -> Result<bool, Error> {
    // v0 means there are no semver rules so breaking changes are allowed with
    // any release; we discourage publishing v0 packages but that code is handled
    // elsewhere so we don't need to worry about it here.
    if config.version.major == 0 {
        return Ok(true);
    }

    // Pre-release versions allow arbitrary breaking changes, so there's nothing
    // to check here.
    if config.version.is_pre() {
        return Ok(true);
    }

    let package_fetcher = HttpPackageFetcher::new(runtime.handle().clone());
    let Ok(hex_package) = package_fetcher.get_package(&config.name) else {
        // If the package is not found on Hex, we are publishing the first version
        // so there's nothing to compare with.
        return Ok(true);
    };
    let current_version = &config.version;

    // Find the latest non-pre-release version which is less than this one, i.e.
    // the version that this is updating.
    let Some(previous_version) = previous_version(
        current_version,
        hex_package
            .releases
            .iter()
            .map(|release| &release.version)
            .collect(),
    ) else {
        // The package has no versions or only pre-release versions, which means
        // there's nothing to compare to. Versions can have breaking changes compared
        // to pre-releases, so we shouldn't compare those here.
        return Ok(true);
    };

    let version_bump = version_difference(previous_version, current_version);

    let request = hexpm::repository_get_package_interface_request(
        &config.name,
        &previous_version.to_string(),
        None,
        hex_config,
    );

    let response = runtime.handle().block_on(http.send(request))?;

    let package_interface =
        hexpm::repository_get_package_interface_response(response).map_err(Error::hex)?;

    let Ok(parsed) = serde_json::from_str(&package_interface) else {
        // If the package interface is invalid or missing (as may be the case for
        // packages published before v1), we can't do any comparison so we have
        // to assume that the user is making the correct bump.
        return Ok(true);
    };

    // Only pass in modules which are part of the public API of the current package.
    let modules = modules
        .into_iter()
        .filter(|(_, module)| module.package == config.name && !module.is_internal)
        .collect();

    let api_changes = detect_changes(&parsed, &modules);
    let api_bump = api_changes.bump();

    let bump_is_sufficient = version_bump >= api_bump;

    if bump_is_sufficient {
        return Ok(true);
    }

    let suggested_version = apply_bump(previous_version, api_bump);

    let diffs = match api_changes {
        VersionChanges::Major(changed) => show_diffs(changed, &parsed, &modules),
        VersionChanges::Minor(changed) => show_diffs(changed, &parsed, &modules),
        VersionChanges::Patch => EcoString::new(),
    };

    println!(
        "You are about to publish a release which makes a {} version bump.

Based on changes to the public API in this version, this should be a {} version
bump instead, meaning the next version should be v{}. Unless you have a very
good reason, you should follow semantic versioning for your package.

Changes:\n\n{}",
        version_bump.to_string(),
        api_bump.to_string(),
        suggested_version,
        diffs,
    );

    let should_publish =
        cli::confirm_with_text("I have a good reason to not use semantic versioning")?;
    println!();
    Ok(should_publish)
}

/// Finds the most recent version which is before the current one.
fn previous_version<'a>(
    current_version: &Version,
    versions: Vec<&'a Version>,
) -> Option<&'a Version> {
    versions
        .into_iter()
        .filter(|version| !version.is_pre() && *version < current_version)
        .max()
}

fn apply_bump(version: &Version, bump: VersionBump) -> Version {
    match bump {
        VersionBump::Major => Version::new(version.major + 1, 0, 0),
        VersionBump::Minor => Version::new(version.major, version.minor + 1, 0),
        VersionBump::Patch => Version::new(version.major, version.minor, version.patch + 1),
    }
}

fn version_difference(previous_version: &Version, current_version: &Version) -> VersionBump {
    if previous_version.major != current_version.major {
        VersionBump::Major
    } else if previous_version.minor != current_version.minor {
        VersionBump::Minor
    } else {
        VersionBump::Patch
    }
}

/// Ask for confirmation if the package name if `gleam_*`
fn check_for_gleam_prefix(config: &PackageConfig) -> Result<bool, Error> {
    if !config.name.starts_with("gleam_") || config.name.starts_with("gleam_community_") {
        return Ok(true);
    }

    println!(
        "You are about to publish a package with a name that starts with
the prefix `gleam_`, which is preferred for packages maintained by the
Gleam core team.

Security: do not assume the owner of a package from the name, always check
the maintainers listed on https://hex.pm/.
\n",
    );
    let password = cli::ask_password("Please enter the core team password to continue")?;
    println!();
    Ok(password == CORE_TEAM_PUBLISH_PASSWORD)
}

struct Tarball {
    compile_result: Package,
    cached_modules: imbl::HashMap<EcoString, ModuleInterface>,
    data: Vec<u8>,
    src_files_added: Vec<Utf8PathBuf>,
    generated_files_added: Vec<(Utf8PathBuf, String)>,
    dependencies: HashMap<EcoString, Dependency>,
}

pub fn build_hex_tarball(paths: &ProjectPaths, config: &mut PackageConfig) -> Result<Vec<u8>> {
    let Tarball { data, .. } = do_build_hex_tarball(paths, config)?;
    Ok(data)
}

fn do_build_hex_tarball(paths: &ProjectPaths, config: &mut PackageConfig) -> Result<Tarball> {
    let target = config.target;
    check_config_for_publishing(config)?;

    // Reset the build directory so we know the state of the project
    fs::delete_directory(&paths.build_directory_for_target(Mode::Prod, target))?;

    let manifest = build::download_dependencies(paths, cli::Reporter::new())?;
    let dependencies = manifest
        .packages
        .iter()
        .map(|package| {
            (
                package.name.clone(),
                Dependency {
                    version: package.version.clone(),
                    kind: match &package.source {
                        ManifestPackageSource::Hex { .. } => DependencyKind::Hex,
                        ManifestPackageSource::Git { .. } => DependencyKind::Git,
                        ManifestPackageSource::Local { .. } => DependencyKind::Path,
                    },
                },
            )
        })
        .collect();

    // Build a lookup from hex package name to OTP application name
    let hex_to_otp_app = manifest
        .packages
        .iter()
        .filter_map(|package| {
            package
                .otp_app
                .as_ref()
                .map(|otp_app_name| (package.name.clone(), otp_app_name.clone()))
        })
        .collect::<HashMap<_, _>>();

    // Build the project to check that it is valid
    let built = build::main(
        paths,
        Options {
            root_target_support: TargetSupport::Enforced,
            warnings_as_errors: false,
            mode: Mode::Prod,
            target: Some(target),
            codegen: Codegen::All,
            compile: Compile::All,
            no_print_progress: false,
            erlang_output: ErlangOutput::Textual,
        },
        manifest,
    )?;

    let minimum_required_version = built.minimum_required_version();
    match &config.gleam_version {
        // If the package has no explicit `gleam` version in its `gleam.toml`
        // then we want to add the automatically inferred one so we know it's
        // correct and folks getting the package from Hex won't have unpleasant
        // surprises if the author forgot to manualy write it down.
        None => {
            // If we're automatically adding the minimum required version
            // constraint we want it to at least be `>= 1.0.0`, even if the
            // inferred lower bound could be lower.
            let minimum_required_version =
                std::cmp::max(minimum_required_version, Version::new(1, 0, 0));
            let inferred_version_range = pubgrub::Range::higher_than(minimum_required_version);
            config.gleam_version = Some(GleamVersion::from_pubgrub(inferred_version_range));
        }
        // Otherwise we need to check that the annotated version range is
        // correct and includes the minimum required version.
        Some(gleam_version) => {
            if let Some(lowest_allowed_version) = gleam_version.lowest_version()
                && lowest_allowed_version < minimum_required_version
            {
                return Err(Error::CannotPublishWrongVersion {
                    minimum_required_version: SmallVersion::from_hexpm(minimum_required_version),
                    wrongfully_allowed_version: SmallVersion::from_hexpm(lowest_allowed_version),
                });
            }
        }
    }

    // If any of the modules in the package contain a todo or an echo then
    // refuse to publish as the package is not yet finished.
    let mut modules_containing_todo = vec![];
    let mut modules_containing_echo = vec![];

    for module in built.root_package.modules.iter() {
        if module.ast.type_info.contains_todo() {
            modules_containing_todo.push(module.name.clone());
        } else if !module.ast.type_info.references.echo_usages.is_empty() {
            modules_containing_echo.push(module.name.clone());
        }
    }

    if !modules_containing_todo.is_empty() {
        return Err(Error::CannotPublishTodo {
            unfinished: modules_containing_todo,
        });
    }

    if !modules_containing_echo.is_empty() {
        return Err(Error::CannotPublishEcho {
            unfinished: modules_containing_echo,
        });
    }

    // empty_modules is a list of modules that do not export any values or types.
    // We do not allow publishing packages that contain empty modules.
    let empty_modules: Vec<_> = built
        .root_package
        .modules
        .iter()
        .filter(|module| {
            built
                .module_interfaces
                .get(&module.name)
                .map(|interface| {
                    // Check if the module exports any values or types
                    interface.values.is_empty() && interface.types.is_empty()
                })
                .unwrap_or(false)
        })
        .map(|module| module.name.clone())
        .collect();

    if !empty_modules.is_empty() {
        return Err(Error::CannotPublishEmptyModules {
            unfinished: empty_modules,
        });
    }

    // TODO: If any of the modules in the package contain a leaked internal type then
    // refuse to publish as the package is not yet finished.
    // We need to move aliases in to the type system first.
    // context: https://discord.com/channels/768594524158427167/768594524158427170/1227250677734969386

    // Collect all the files we want to include in the tarball
    let generated_files = match target {
        Target::Erlang => generated_erlang_files(paths, &built.root_package)?,
        Target::JavaScript => vec![],
    };
    let src_files = project_files(Utf8Path::new(""))?;
    let contents_tar_gz = contents_tarball(paths, &src_files, &generated_files)?;
    let version = "3";
    let metadata = metadata_config(
        &built.root_package.config,
        &hex_to_otp_app,
        &src_files,
        &generated_files,
    )?;

    // Calculate checksum
    let mut hasher = sha2::Sha256::new();
    hasher.update(version.as_bytes());
    hasher.update(metadata.as_bytes());
    hasher.update(contents_tar_gz.as_slice());
    let checksum = base16::encode_upper(&hasher.finalize());
    tracing::info!(checksum = %checksum, "Generated Hex package inner checksum");

    // Build tarball
    let mut tarball = Vec::new();
    {
        let mut tarball = tar::Builder::new(&mut tarball);
        add_to_tar_from_memory(&mut tarball, "VERSION", version.as_bytes())?;
        add_to_tar_from_memory(&mut tarball, "metadata.config", metadata.as_bytes())?;
        add_to_tar_from_memory(&mut tarball, "contents.tar.gz", contents_tar_gz.as_slice())?;
        add_to_tar_from_memory(&mut tarball, "CHECKSUM", checksum.as_bytes())?;
        tarball.finish().map_err(Error::finish_tar)?;
    }
    tracing::info!("Generated package Hex release tarball");
    Ok(Tarball {
        compile_result: built.root_package,
        cached_modules: built.module_interfaces,
        data: tarball,
        src_files_added: src_files,
        generated_files_added: generated_files,
        dependencies,
    })
}

fn check_config_for_publishing(config: &PackageConfig) -> Result<()> {
    // These fields are required to publish a Hex package. Hex will reject
    // packages without them.
    if config.description.is_empty() || config.licences.is_empty() {
        Err(Error::MissingHexPublishFields {
            description_missing: config.description.is_empty(),
            licence_missing: config.licences.is_empty(),
        })
    } else {
        Ok(())
    }
}

fn metadata_config<'a>(
    config: &'a PackageConfig,
    hex_to_otp_app: &'a HashMap<EcoString, EcoString>,
    source_files: &[Utf8PathBuf],
    generated_files: &[(Utf8PathBuf, String)],
) -> Result<String> {
    let repo_url = http::Uri::try_from(
        config
            .repository
            .as_ref()
            .map(|r| r.url())
            .unwrap_or_default(),
    )
    .ok();
    let requirements: Result<Vec<ReleaseRequirement<'a>>> = config
        .dependencies
        .iter()
        .map(|(name, requirement)| match requirement {
            Requirement::Hex { version } => Ok(ReleaseRequirement {
                name,
                otp_app: hex_to_otp_app
                    .get(name)
                    .map(EcoString::as_str)
                    .unwrap_or(name.as_str()),
                requirement: version,
            }),
            _ => Err(Error::PublishNonHexDependencies {
                package: name.to_string(),
            }),
        })
        .collect();
    let metadata = ReleaseMetadata {
        name: &config.name,
        version: &config.version,
        description: &config.description,
        source_files,
        generated_files,
        licenses: &config.licences,
        source: ReleaseSource::from_config(config),
        links: config
            .links
            .iter()
            .map(|l| (l.title.as_str(), l.href.clone()))
            .chain(repo_url.into_iter().map(|u| ("Repository", u)))
            .collect(),
        requirements: requirements?,
        build_tools: vec!["gleam"],
    }
    .as_erlang();
    tracing::info!(contents = ?metadata, "Generated Hex metadata.config");
    Ok(metadata)
}

fn contents_tarball(
    paths: &ProjectPaths,
    files: &[Utf8PathBuf],
    data_files: &[(Utf8PathBuf, String)],
) -> Result<Vec<u8>, Error> {
    let mut contents_tar_gz = Vec::new();
    {
        let mut tarball =
            tar::Builder::new(GzEncoder::new(&mut contents_tar_gz, Compression::default()));
        for path in files {
            add_to_tar_from_file_system(&mut tarball, paths, path)?;
        }
        for (path, contents) in data_files {
            add_to_tar_from_memory(&mut tarball, path, contents.as_bytes())?;
        }
        tarball.finish().map_err(Error::finish_tar)?;
    }
    tracing::info!("Generated contents.tar.gz");
    Ok(contents_tar_gz)
}

fn project_files(base_path: &Utf8Path) -> Result<Vec<Utf8PathBuf>> {
    let src = base_path.join(Utf8Path::new("src"));
    let mut files: Vec<Utf8PathBuf> = fs::gleam_files(&src)
        .chain(fs::native_files(&src))
        .collect();
    let private = base_path.join(Utf8Path::new("priv"));
    let mut private_files: Vec<Utf8PathBuf> = fs::priv_directory_files(&private).collect();
    files.append(&mut private_files);
    let mut add = |path| {
        let path = base_path.join(path);
        if path.exists() {
            files.push(path);
        }
    };
    add("README");
    add("README.md");
    add("README.txt");
    add("gleam.toml");
    add("LICENSE");
    add("LICENCE");
    add("LICENSE.md");
    add("LICENCE.md");
    add("LICENSE.txt");
    add("LICENCE.txt");
    add("NOTICE");
    add("NOTICE.md");
    add("NOTICE.txt");
    Ok(files)
}

// TODO: test
fn generated_erlang_files(
    paths: &ProjectPaths,
    package: &Package,
) -> Result<Vec<(Utf8PathBuf, String)>> {
    let mut files = vec![];

    let dir = paths.build_directory_for_package(Mode::Prod, Target::Erlang, &package.config.name);
    let ebin = dir.join("ebin");
    let build = dir.join(paths::ARTEFACT_DIRECTORY_NAME);
    let include = dir.join("include");

    let tar_src = Utf8Path::new("src");
    let tar_include = Utf8Path::new("include");

    // Erlang modules
    for module in &package.modules {
        // Do not publish test/ and dev/ code
        if !module.origin.is_src() {
            continue;
        }

        let name = module.compiled_textual_erlang_path();
        files.push((tar_src.join(&name), fs::read(build.join(name))?));
    }

    // Erlang headers
    if include.is_dir() {
        for file in fs::erlang_files(&include) {
            let name = file.file_name().expect("generated_files include file name");
            files.push((tar_include.join(name), fs::read(file)?));
        }
    }

    // src/package.app.src file
    let app = format!("{}.app", package.config.name);
    let appsrc = format!("{}.src", app);
    files.push((tar_src.join(appsrc), fs::read(ebin.join(app))?));

    Ok(files)
}

fn add_to_tar_from_memory<P, W>(tarball: &mut tar::Builder<W>, path: P, data: &[u8]) -> Result<()>
where
    P: AsRef<Utf8Path>,
    W: Write,
{
    let path = path.as_ref();
    tracing::info!(file=?path, "Adding in memory file to tarball");

    let mut header = tar::Header::new_gnu();
    header.set_mode(0o600);
    header.set_size(data.len() as u64);
    header.set_cksum();
    tarball
        .append_data(&mut header, path, data)
        .map_err(|error| Error::add_tar(path, error))
}

fn add_to_tar_from_file_system<P, W>(
    tarball: &mut tar::Builder<W>,
    paths: &ProjectPaths,
    path: P,
) -> Result<()>
where
    P: AsRef<Utf8Path>,
    W: Write,
{
    let path = path.as_ref();
    tracing::info!(file=?&path, "Adding file system file to tarball");

    let path = fs::canonicalise(path)?;
    let root = fs::canonicalise(paths.root())?;

    let Ok(relative_path) = path.strip_prefix(&root) else {
        return Err(Error::TarPathOutsideOfProjectRoot { path });
    };

    tarball
        .append_path_with_name(&path, relative_path)
        .map_err(|error| Error::add_tar(relative_path, error))
}

#[test]
fn add_to_tar_symlink_rejection_test() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let path = std::fs::canonicalize(tmp_dir.path()).unwrap();
    let path = Utf8Path::from_path(&path).expect("Non Utf-8 Path");
    let root = path.join("package");
    fs::mkdir(&root).expect("Create directory");
    let paths = ProjectPaths::new(root);
    let mut contents_tar_gz = Vec::new();
    let mut tarball = tar::Builder::new(&mut contents_tar_gz);

    // This file is outside the root of the project, so it should
    // not be possible to add it to the tar archive.
    let outside_path = path.join("outside.txt");
    std::fs::write(&outside_path, "Hello").unwrap();
    match add_to_tar_from_file_system(&mut tarball, &paths, &outside_path).unwrap_err() {
        Error::TarPathOutsideOfProjectRoot { path } => assert_eq!(path, outside_path),
        other => panic!("Unexpected error {other:?}"),
    }
}

#[test]
fn add_to_tar_accepts_file_inside_project_test() {
    let tmp_dir = tempfile::tempdir().unwrap();
    let root = Utf8Path::from_path(tmp_dir.path())
        .expect("Non Utf-8 Path")
        .join("package");
    let paths = ProjectPaths::new(root.clone());

    let source_path = root.join("src").join("package.gleam");
    fs::write(&source_path, "pub fn main() { 1 }").expect("Write file");

    let mut contents_tar = Vec::new();
    let mut tarball = tar::Builder::new(&mut contents_tar);
    add_to_tar_from_file_system(&mut tarball, &paths, &source_path).unwrap();
    tarball.finish().unwrap();
    drop(tarball);

    let mut archive = tar::Archive::new(contents_tar.as_slice());
    let entries = archive
        .entries()
        .unwrap()
        .map(|entry| {
            let entry = entry.unwrap();
            let path = Utf8PathBuf::from_path_buf(entry.path().unwrap().into_owned())
                .expect("Non UTF-8 Path");
            let contents = std::io::read_to_string(entry).unwrap();
            (path, contents)
        })
        .collect_vec();

    assert_eq!(
        entries,
        vec![(
            Utf8PathBuf::from("src/package.gleam"),
            "pub fn main() { 1 }".into()
        )]
    );
}

#[derive(Debug, Clone)]
pub struct ReleaseMetadata<'a> {
    name: &'a str,
    version: &'a Version,
    description: &'a str,
    source_files: &'a [Utf8PathBuf],
    generated_files: &'a [(Utf8PathBuf, String)],
    licenses: &'a Vec<SpdxLicense>,
    source: Option<ReleaseSource<'a>>,
    links: Vec<(&'a str, http::Uri)>,
    requirements: Vec<ReleaseRequirement<'a>>,
    build_tools: Vec<&'a str>,
    // What should this be? I can't find it in the API anywhere.
    // extra: (kvlist(string => kvlist(...))) (optional)
}

impl ReleaseMetadata<'_> {
    pub fn as_erlang(&self) -> String {
        fn link(link: &(&str, http::Uri)) -> String {
            format!(
                "\n  {{<<\"{name}\"/utf8>>, <<\"{url}\"/utf8>>}}",
                name = link.0,
                url = link.1
            )
        }
        fn file(name: impl AsRef<Utf8Path>) -> String {
            // Package paths must use `/` separators regardless of the platform
            // the package was built on. Erlang treats `\` as an escape
            // character inside a string literal, so native Windows separators
            // would either silently corrupt the paths or stop other tools from
            // parsing the metadata at all.
            let name = name.as_ref().components().map(|c| c.as_str()).join("/");
            format!("\n  <<\"{name}\"/utf8>>")
        }

        format!(
            r#"{{<<"name">>, <<"{name}"/utf8>>}}.
{{<<"app">>, <<"{name}"/utf8>>}}.
{{<<"version">>, <<"{version}"/utf8>>}}.
{{<<"description">>, <<"{description}"/utf8>>}}.
{{<<"licenses">>, [{licenses}]}}.
{{<<"build_tools">>, [{build_tools}]}}.
{source}{{<<"links">>, [{links}
]}}.
{{<<"requirements">>, [{requirements}
]}}.
{{<<"files">>, [{files}
]}}.
"#,
            name = self.name,
            version = self.version,
            description = self.description,
            files = self
                .source_files
                .iter()
                .chain(self.generated_files.iter().map(|(p, _)| p))
                .map(file)
                .sorted()
                .join(","),
            source = self
                .source
                .as_ref()
                .map(ReleaseSource::as_erlang)
                .unwrap_or_default(),
            links = self.links.iter().map(link).join(","),
            licenses = self.licenses.iter().map(|l| quotes(l.as_ref())).join(", "),
            build_tools = self.build_tools.iter().map(|l| quotes(l)).join(", "),
            requirements = self
                .requirements
                .iter()
                .map(ReleaseRequirement::as_erlang)
                .join(",")
        )
    }
}

#[derive(Debug, Clone)]
struct ReleaseSource<'a> {
    url: String,
    revision: Option<String>,
    directory: Option<&'a str>,
}

impl<'a> ReleaseSource<'a> {
    fn from_config(config: &'a PackageConfig) -> Option<Self> {
        let repository = config.repository.as_ref()?;
        let root = match repository {
            Repository::BitBucket { user, repo, .. } => {
                format!("https://bitbucket.org/{user}/{repo}")
            }
            _ => repository.url(),
        };
        let root = root.trim_end_matches('/');
        let url = root.parse::<http::Uri>().ok()?;

        // Hex requires a repository root and relative, decoded tag and directory paths.
        let valid_path = |path: &str| {
            path.len() <= 4096
                && !path.bytes().any(|b| b.is_ascii_control() || b == b'\\')
                && path.split('/').all(|part| !matches!(part, "" | "." | ".."))
        };
        if url.scheme_str() != Some("https")
            || url.authority().is_none_or(|a| a.as_str().contains('@'))
            || url.query().is_some()
            || root.len() > 2048
            || root.contains(['%', '#'])
            || !url.path().strip_prefix('/').is_some_and(valid_path)
        {
            return None;
        }

        let revision = (!matches!(repository, Repository::Custom { .. }))
            .then(|| config.tag_for_version(&config.version))
            .filter(|tag| valid_path(tag));
        let directory = repository
            .path()
            .map(|path| path.trim_end_matches('/'))
            .filter(|path| valid_path(path));
        Some(Self {
            url: root.to_string(),
            revision,
            directory,
        })
    }

    fn as_erlang(&self) -> String {
        fn field(key: &str, value: &str) -> String {
            let value = quotes(&value.replace('"', "\\\""));
            format!("{{<<\"{key}\">>, {value}}}.\n")
        }

        let mut source = field("source_url", &self.url);
        if let Some(revision) = &self.revision {
            source.push_str(&field("source_ref", revision));
        }
        if let Some(directory) = self.directory {
            source.push_str(&field("source_directory", directory));
        }
        source
    }
}

#[derive(Debug, Clone)]
struct ReleaseRequirement<'a> {
    name: &'a str,
    // optional: bool,
    requirement: &'a Range,
    // Support alternate repositories at a later date.
    // repository: String,
    otp_app: &'a str,
}
impl ReleaseRequirement<'_> {
    pub fn as_erlang(&self) -> String {
        format!(
            r#"
  {{<<"{name}"/utf8>>, [
  {{<<"app">>, <<"{otp_app}"/utf8>>}},
    {{<<"optional">>, false}},
    {{<<"requirement">>, <<"{requirement}"/utf8>>}}
  ]}}"#,
            name = self.name,
            otp_app = self.otp_app,
            requirement = self.requirement,
        )
    }
}

#[test]
fn release_metadata_as_erlang() {
    let licences = vec![
        SpdxLicense {
            licence: "MIT".into(),
        },
        SpdxLicense {
            licence: "MPL-2.0".into(),
        },
    ];
    let version = "1.2.3".try_into().unwrap();
    let homepage = "https://gleam.run".parse().unwrap();
    let github = "https://github.com/lpil/myapp".parse().unwrap();
    let req1 = Range::new("~> 1.2.3 or >= 5.0.0".into()).unwrap();
    let req2 = Range::new("~> 1.2".into()).unwrap();
    let src = Utf8Path::new("src");
    let meta = ReleaseMetadata {
        name: "myapp",
        version: &version,
        description: "description goes here 🌈",
        source_files: &[
            Utf8PathBuf::from("gleam.toml"),
            src.join("thingy.gleam"),
            src.join("whatever.gleam"),
        ],
        generated_files: &[
            (src.join("myapp.app"), "".into()),
            (src.join("thingy.erl"), "".into()),
            (src.join("whatever.erl"), "".into()),
        ],
        licenses: &licences,
        source: None,
        links: vec![("homepage", homepage), ("github", github)],
        requirements: vec![
            ReleaseRequirement {
                name: "wibble",
                otp_app: "wibble",
                requirement: &req1,
            },
            ReleaseRequirement {
                name: "wobble",
                otp_app: "wobble",
                requirement: &req2,
            },
            ReleaseRequirement {
                name: "weeble_erl",
                otp_app: "weeble",
                requirement: &req2,
            },
        ],
        build_tools: vec!["gleam", "rebar3"],
    };
    let erlang = meta.as_erlang();
    assert_eq!(
        erlang,
        r#"{<<"name">>, <<"myapp"/utf8>>}.
{<<"app">>, <<"myapp"/utf8>>}.
{<<"version">>, <<"1.2.3"/utf8>>}.
{<<"description">>, <<"description goes here 🌈"/utf8>>}.
{<<"licenses">>, [<<"MIT"/utf8>>, <<"MPL-2.0"/utf8>>]}.
{<<"build_tools">>, [<<"gleam"/utf8>>, <<"rebar3"/utf8>>]}.
{<<"links">>, [
  {<<"homepage"/utf8>>, <<"https://gleam.run/"/utf8>>},
  {<<"github"/utf8>>, <<"https://github.com/lpil/myapp"/utf8>>}
]}.
{<<"requirements">>, [
  {<<"wibble"/utf8>>, [
  {<<"app">>, <<"wibble"/utf8>>},
    {<<"optional">>, false},
    {<<"requirement">>, <<"~> 1.2.3 or >= 5.0.0"/utf8>>}
  ]},
  {<<"wobble"/utf8>>, [
  {<<"app">>, <<"wobble"/utf8>>},
    {<<"optional">>, false},
    {<<"requirement">>, <<"~> 1.2"/utf8>>}
  ]},
  {<<"weeble_erl"/utf8>>, [
  {<<"app">>, <<"weeble"/utf8>>},
    {<<"optional">>, false},
    {<<"requirement">>, <<"~> 1.2"/utf8>>}
  ]}
]}.
{<<"files">>, [
  <<"gleam.toml"/utf8>>,
  <<"src/myapp.app"/utf8>>,
  <<"src/thingy.erl"/utf8>>,
  <<"src/thingy.gleam"/utf8>>,
  <<"src/whatever.erl"/utf8>>,
  <<"src/whatever.gleam"/utf8>>
]}.
"#
        .to_string()
    );
    let terms = erlang_consult::read_all(erlang.as_bytes()).unwrap();
    assert!(terms.contains(&erlang_consult::Term::Tuple(vec![
        erlang_consult::Term::Binary(b"app".to_vec()),
        erlang_consult::Term::Binary(b"myapp".to_vec()),
    ])));
    assert!(terms.contains(&erlang_consult::Term::Tuple(vec![
        erlang_consult::Term::Binary(b"build_tools".to_vec()),
        erlang_consult::Term::List(vec![
            erlang_consult::Term::Binary(b"gleam".to_vec()),
            erlang_consult::Term::Binary(b"rebar3".to_vec()),
        ]),
    ])));
}

#[test]
fn repository_metadata() {
    let config = PackageConfig {
        version: "1.2.3".try_into().unwrap(),
        repository: Some(Repository::GitHub {
            user: "acme".into(),
            repo: "project".into(),
            tag_prefix: Some("demo-".into()),
            path: Some("packages/demo".into()),
        }),
        ..PackageConfig::default()
    };
    let metadata = metadata_config(&config, &HashMap::new(), &[], &[]).unwrap();
    let terms = erlang_consult::read_all(metadata.as_bytes()).unwrap();
    for (key, value) in [
        ("source_url", "https://github.com/acme/project"),
        ("source_ref", "demo-v1.2.3"),
        ("source_directory", "packages/demo"),
    ] {
        assert!(terms.contains(&erlang_consult::Term::Tuple(vec![
            erlang_consult::Term::Binary(key.as_bytes().to_vec()),
            erlang_consult::Term::Binary(value.as_bytes().to_vec()),
        ])));
    }
    assert!(
        metadata.contains(r#"{<<"Repository"/utf8>>, <<"https://github.com/acme/project"/utf8>>}"#)
    );
}

#[test]
fn bitbucket_repository_metadata() {
    let config = PackageConfig {
        repository: Some(Repository::BitBucket {
            user: "acme".into(),
            repo: "project".into(),
            tag_prefix: None,
            path: None,
        }),
        ..PackageConfig::default()
    };
    let source = ReleaseSource::from_config(&config).unwrap();
    assert_eq!(source.url, "https://bitbucket.org/acme/project");
    assert_eq!(source.revision.as_deref(), Some("v0.1.0"));
    assert_eq!(source.directory, None);
}

#[test]
fn custom_repository_metadata() {
    let mut config = PackageConfig::default();
    assert!(ReleaseSource::from_config(&config).is_none());
    config.repository = Some(Repository::Custom {
        url: "https://example.com/project/".into(),
        tag_prefix: None,
    });
    let source = ReleaseSource::from_config(&config).unwrap();
    assert_eq!(
        source.as_erlang(),
        "{<<\"source_url\">>, <<\"https://example.com/project\"/utf8>>}.\n"
    );
    for url in [
        "http://example.com/project",
        "https://example.com/project#readme",
    ] {
        config.repository = Some(Repository::Custom {
            url: url.into(),
            tag_prefix: None,
        });
        assert!(ReleaseSource::from_config(&config).is_none());
    }
}

#[test]
fn prevent_publish_local_dependency() {
    let config = PackageConfig {
        dependencies: [("provided".into(), Requirement::path("./path/to/package"))].into(),
        ..PackageConfig::default()
    };
    assert_eq!(
        metadata_config(&config, &HashMap::new(), &[], &[]),
        Err(Error::PublishNonHexDependencies {
            package: "provided".into()
        })
    );
}

#[test]
fn prevent_publish_local_dependency_error_message() {
    let config = PackageConfig {
        dependencies: [("provided".into(), Requirement::path("./path/to/package"))].into(),
        ..PackageConfig::default()
    };
    let result = metadata_config(&config, &HashMap::new(), &[], &[]);
    insta::assert_snapshot!(
        insta::internals::AutoName,
        result.unwrap_err().pretty_string()
    );
}

#[test]
fn prevent_publish_git_dependency() {
    let config = PackageConfig {
        dependencies: [(
            "provided".into(),
            Requirement::git("https://github.com/gleam-lang/gleam.git", "da6e917"),
        )]
        .into(),
        ..PackageConfig::default()
    };
    assert_eq!(
        metadata_config(&config, &HashMap::new(), &[], &[]),
        Err(Error::PublishNonHexDependencies {
            package: "provided".into()
        })
    );
}

#[test]
fn prevent_publish_git_dependency_error_message() {
    let config = PackageConfig {
        dependencies: [(
            "provided".into(),
            Requirement::git("https://github.com/gleam-lang/gleam.git", "da6e917"),
        )]
        .into(),
        ..PackageConfig::default()
    };
    let result = metadata_config(&config, &HashMap::new(), &[], &[]);
    insta::assert_snapshot!(
        insta::internals::AutoName,
        result.unwrap_err().pretty_string()
    );
}

fn quotes(x: &str) -> String {
    format!(r#"<<"{x}"/utf8>>"#)
}

#[test]
fn exported_project_files_test() {
    let tmp = tempfile::tempdir().unwrap();
    let path = Utf8PathBuf::from_path_buf(tmp.path().join("my_project")).expect("Non Utf8 Path");

    let exported_project_files = &[
        "LICENCE",
        "LICENCE.md",
        "LICENCE.txt",
        "LICENSE",
        "LICENSE.md",
        "LICENSE.txt",
        "NOTICE",
        "NOTICE.md",
        "NOTICE.txt",
        "README",
        "README.md",
        "README.txt",
        "gleam.toml",
        "priv/ignored",
        "priv/wibble",
        "priv/wobble.js",
        "src/.hidden/hidden_ffi.erl",
        "src/.hidden/hidden_ffi.mjs",
        "src/.hidden_ffi.erl",
        "src/.hidden_ffi.mjs",
        "src/exported.gleam",
        "src/exported_ffi.erl",
        "src/exported_ffi.ex",
        "src/exported_ffi.hrl",
        "src/exported_ffi.js",
        "src/exported_ffi.mjs",
        "src/exported_ffi.ts",
        "src/ignored.gleam",
        "src/ignored_ffi.erl",
        "src/ignored_ffi.mjs",
        "src/nested/exported.gleam",
        "src/nested/exported_ffi.erl",
        "src/nested/exported_ffi.ex",
        "src/nested/exported_ffi.hrl",
        "src/nested/exported_ffi.js",
        "src/nested/exported_ffi.mjs",
        "src/nested/exported_ffi.ts",
        "src/nested/ignored.gleam",
        "src/nested/ignored_ffi.erl",
        "src/nested/ignored_ffi.mjs",
    ];

    let unexported_project_files = &[
        ".git/",
        ".github/workflows/test.yml",
        ".gitignore",
        "build/",
        "ignored.txt",
        "src/.hidden/hidden.gleam", // Not a valid Gleam module path
        "src/.hidden.gleam",        // Not a valid Gleam module name
        "src/also-ignored.gleam",   // Not a valid Gleam module name
        "test/exported_test.gleam",
        "test/exported_test_ffi.erl",
        "test/exported_test_ffi.ex",
        "test/exported_test_ffi.hrl",
        "test/exported_test_ffi.js",
        "test/exported_test_ffi.mjs",
        "test/exported_test_ffi.ts",
        "test/ignored_test.gleam",
        "test/ignored_test_ffi.erl",
        "test/ignored_test_ffi.mjs",
        "test/nested/exported_test.gleam",
        "test/nested/exported_test_ffi.erl",
        "test/nested/exported_test_ffi.ex",
        "test/nested/exported_test_ffi.hrl",
        "test/nested/exported_test_ffi.js",
        "test/nested/exported_test_ffi.mjs",
        "test/nested/exported_test_ffi.ts",
        "test/nested/ignored.gleam",
        "test/nested/ignored_test_ffi.erl",
        "test/nested/ignored_test_ffi.mjs",
        "dev/exported_test_ffi.erl",
        "dev/exported_test_ffi.ex",
        "dev/exported_test_ffi.hrl",
        "dev/exported_test_ffi.js",
        "dev/exported_test_ffi.mjs",
        "dev/exported_test_ffi.ts",
        "dev/ignored_test.gleam",
        "dev/ignored_test_ffi.erl",
        "dev/ignored_test_ffi.mjs",
        "dev/nested/exported_test.gleam",
        "dev/nested/exported_test_ffi.erl",
        "dev/nested/exported_test_ffi.ex",
        "dev/nested/exported_test_ffi.hrl",
        "dev/nested/exported_test_ffi.js",
        "dev/nested/exported_test_ffi.mjs",
        "dev/nested/exported_test_ffi.ts",
        "dev/nested/ignored.gleam",
        "dev/nested/ignored_test_ffi.erl",
        "dev/nested/ignored_test_ffi.mjs",
        "unrelated-file.txt",
    ];

    let gitignore = "ignored*
src/also-ignored.gleam";

    for &file in exported_project_files
        .iter()
        .chain(unexported_project_files)
    {
        if file.ends_with("/") {
            fs::mkdir(path.join(file)).unwrap();
            continue;
        }

        let contents = match file {
            ".gitignore" => gitignore,
            _ => "",
        };

        fs::write(&path.join(file), contents).unwrap();
    }

    let mut chosen_exported_files = project_files(&path).unwrap();
    chosen_exported_files.sort_unstable();

    let expected_exported_files = exported_project_files
        .iter()
        .map(|s| path.join(s))
        .collect_vec();

    assert_eq!(expected_exported_files, chosen_exported_files);
}

#[test]
fn find_git_repo_root_at_same_level() {
    let tmp = tempfile::tempdir().unwrap();
    let path = Utf8PathBuf::from_path_buf(tmp.path().join("my_project")).expect("Non Utf8 Path");

    fs::mkdir(path.join(".git")).expect("Create directory");

    let repository_root = fs::get_git_repository_root(path);
    assert!(
        repository_root
            .expect("There should be repo root")
            .ends_with("my_project")
    );
}

#[test]
fn find_missing_git_repo_root_at_same_level() {
    let tmp = tempfile::tempdir().unwrap();
    let path = Utf8PathBuf::from_path_buf(tmp.path().join("my_project")).expect("Non Utf8 Path");

    let repository_root = fs::get_git_repository_root(path);
    assert!(repository_root.is_none());
}

#[test]
fn find_git_repo_root_at_lower_level() {
    let tmp = tempfile::tempdir().unwrap();
    let path = Utf8PathBuf::from_path_buf(tmp.path().join("my_project")).expect("Non Utf8 Path");

    fs::mkdir(path.join(".git")).expect("Create directory");

    let current_path = path.join("subdirectory").join("another_subdirectory");
    fs::mkdir(&current_path).expect("Create directory");

    let repository_root = fs::get_git_repository_root(current_path);
    assert!(
        repository_root
            .expect("There should be repo root")
            .ends_with("my_project")
    );
}

#[test]
fn find_missing_git_repo_root_at_lower_level() {
    let tmp = tempfile::tempdir().unwrap();
    let path = Utf8PathBuf::from_path_buf(tmp.path().join("my_project")).expect("Non Utf8 Path");

    let current_path = path.join("subdirectory").join("another_subdirectory");
    fs::mkdir(&current_path).expect("Create directory");

    let repository_root = fs::get_git_repository_root(current_path);
    assert!(repository_root.is_none());
}

#[test]
fn previous_version_is_patch() {
    assert_eq!(
        previous_version(
            &Version::new(1, 2, 2),
            vec![
                &Version::new(1, 0, 0),
                &Version::new(1, 1, 0),
                &Version::new(1, 2, 0),
                &Version::new(1, 2, 1),
                &Version::new(1, 3, 0)
            ]
        ),
        Some(&Version::new(1, 2, 1))
    );
}

#[test]
fn previous_version_is_minor() {
    assert_eq!(
        previous_version(
            &Version::new(1, 3, 0),
            vec![
                &Version::new(1, 0, 0),
                &Version::new(1, 1, 0),
                &Version::new(1, 2, 0),
                &Version::new(1, 2, 1),
            ]
        ),
        Some(&Version::new(1, 2, 1))
    );
}

#[test]
fn previous_version_is_major() {
    assert_eq!(
        previous_version(
            &Version::new(2, 0, 0),
            vec![
                &Version::new(1, 0, 0),
                &Version::new(1, 1, 0),
                &Version::new(1, 2, 0),
                &Version::new(1, 2, 1),
            ]
        ),
        Some(&Version::new(1, 2, 1))
    );
}

#[test]
fn apply_patch_bump() {
    assert_eq!(
        apply_bump(&Version::new(1, 2, 1), VersionBump::Patch),
        Version::new(1, 2, 2)
    );
}

#[test]
fn apply_minor_bump() {
    assert_eq!(
        apply_bump(&Version::new(1, 2, 1), VersionBump::Minor),
        Version::new(1, 3, 0)
    );
}

#[test]
fn apply_major_bump() {
    assert_eq!(
        apply_bump(&Version::new(1, 2, 1), VersionBump::Major),
        Version::new(2, 0, 0)
    );
}

#[test]
fn patch_version_difference() {
    assert_eq!(
        version_difference(&Version::new(1, 2, 1), &Version::new(1, 2, 2)),
        VersionBump::Patch,
    )
}

#[test]
fn minor_version_difference() {
    assert_eq!(
        version_difference(&Version::new(1, 2, 1), &Version::new(1, 3, 2)),
        VersionBump::Minor,
    )
}

#[test]
fn major_version_difference() {
    assert_eq!(
        version_difference(&Version::new(1, 2, 1), &Version::new(2, 0, 0)),
        VersionBump::Major,
    )
}
