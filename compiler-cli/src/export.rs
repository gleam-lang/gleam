// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2022 The Gleam contributors

use crate::fs::{self, ZipArchive};
use camino::Utf8PathBuf;
use ecow::{EcoString, string::ToEcoString};
use gleam_core::{
    Result,
    analyse::TargetSupport,
    build::{Codegen, Compile, ErlangOutput, Mode, Options, Target},
    docs, io,
    paths::ProjectPaths,
    type_::ModuleFunction,
    version,
};
use serde::{Deserialize, Serialize};
use std::process::Command;
use std::{env, io::Cursor, path::PathBuf};
use which::which;

static ENTRYPOINT_FILENAME_POWERSHELL: &str = "entrypoint.ps1";
static ENTRYPOINT_FILENAME_POSIX_SHELL: &str = "entrypoint.sh";

static ENTRYPOINT_TEMPLATE_POWERSHELL: &str =
    include_str!("../templates/erlang-shipment-entrypoint.ps1");
static ENTRYPOINT_TEMPLATE_POSIX_SHELL: &str =
    include_str!("../templates/erlang-shipment-entrypoint.sh");

#[derive(PartialEq, Debug, Serialize, Deserialize)]
struct VersionInformation {
    pub version: EcoString,
    pub location: PathBuf,
}

#[derive(PartialEq, Debug, Serialize, Deserialize)]
struct SystemInformation {
    pub os: EcoString,
    pub arch: EcoString,

    pub gleam: Option<VersionInformation>,
    pub bun: Option<VersionInformation>,
    pub node: Option<VersionInformation>,
    pub deno: Option<VersionInformation>,
    pub elixir: Option<VersionInformation>,
    pub erlang: Option<VersionInformation>,
}

/// Generate a single file of precompiled Erlang, suitable for CLIs.
///
pub fn escript(paths: &ProjectPaths) -> Result<()> {
    let target = Target::Erlang;
    let mode = Mode::Prod;
    let build = paths.build_directory_for_target(mode, target);

    // Reset the directories to ensure we have a clean slate and no old code
    fs::delete_directory(&build)?;

    let manifest = crate::build::download_dependencies(paths, crate::cli::Reporter::new())?;

    // Build project in production mode
    let build_options = Options {
        root_target_support: TargetSupport::Enforced,
        warnings_as_errors: false,
        codegen: Codegen::All,
        compile: Compile::All,
        mode,
        target: Some(target),
        no_print_progress: false,
        erlang_output: ErlangOutput::Binary,
    };
    let built = crate::build::main(paths, build_options, manifest)?;
    let package_name = &built.root_package.config.name;

    // The main function must exist for the escript to call. This will return an
    // error if it could not be found.
    let _: ModuleFunction = built.get_main_function(package_name, target)?;

    // Create the zip archive for the code
    let mut zip = ZipArchive::new(Cursor::new(Vec::new()));

    for entry in fs::read_dir(&build)?.filter_map(Result::ok) {
        let ebin = entry.path().join("ebin");

        // We want the ebin code directories for each package
        if !ebin.is_dir() {
            continue;
        }

        for entry in fs::read_dir(&ebin)?.filter_map(Result::ok) {
            let path = entry.path();
            let extension = path.extension().unwrap_or_default();

            let Some(name) = path.file_name() else {
                continue;
            };

            if !path.is_file() {
                continue;
            }

            // We want to copy compiled BEAM bytecode and app configuration files
            if extension != "beam" && extension != "app" {
                continue;
            }

            zip.add_file_from_disc(path, name)?;
        }
    }

    let zip = zip.finish()?.into_inner();

    let escript_path = paths.root().join(package_name.as_str());
    let mut file = fs::open_file(&escript_path)?;

    // The -escript flag in the header instructs the BEAM `escript` program
    // to run the regular Gleam entrypoint module when running this escript.
    let header = format!(
        "#!/usr/bin/env escript
%%
%%!-escript main {package_name}@@main
"
    );

    fs::write_to_open_file(&mut file, &escript_path, header)?;
    fs::write_to_open_file(&mut file, &escript_path, zip)?;
    fs::make_executable(&escript_path)?;

    // Windows shells largely do not use shebangs, so for the escript to be
    // directly executable a .cmd wrapper script is provided.
    if cfg!(windows) {
        let cmd_path = escript_path.with_extension("cmd");
        fs::write(&cmd_path, "@echo off\r\nescript.exe \"%~dpn0\" %*\r\n")?;
    }

    println!(
        "
Your escript has been generated to {escript_path}.
",
    );

    Ok(())
}

/// Generate a directory of precompiled Erlang along with a start script.
/// Suitable for deployment to a server.
///
/// For each Erlang application (aka package) directory these directories are
/// copied across:
/// - ebin
/// - include
/// - priv
pub(crate) fn erlang_shipment(paths: &ProjectPaths) -> Result<()> {
    let target = Target::Erlang;
    let mode = Mode::Prod;
    let build = paths.build_directory_for_target(mode, target);
    let out = paths.erlang_shipment_directory();

    fs::mkdir(&out)?;

    // Reset the directories to ensure we have a clean slate and no old code
    fs::delete_directory(&build)?;
    fs::delete_directory(&out)?;

    // Build project in production mode
    let built = crate::build::main(
        paths,
        Options {
            root_target_support: TargetSupport::Enforced,
            warnings_as_errors: false,
            codegen: Codegen::All,
            compile: Compile::All,
            mode,
            target: Some(target),
            no_print_progress: false,
            erlang_output: ErlangOutput::Binary,
        },
        crate::build::download_dependencies(paths, crate::cli::Reporter::new())?,
    )?;

    for entry in fs::read_dir(&build)?.filter_map(Result::ok) {
        let path = entry.path();

        // We are only interested in package directories
        if !path.is_dir() {
            continue;
        }

        let name = path.file_name().expect("Directory name");
        let build = build.join(name);
        let out = out.join(name);
        fs::mkdir(&out)?;

        // Copy desired package subdirectories
        for subdirectory in ["ebin", "priv", "include"] {
            let source = build.join(subdirectory);
            if source.is_dir() {
                let source = fs::canonicalise(&source)?;
                let out = out.join(subdirectory);
                fs::copy_dir(source, &out)?;
            }
        }
    }

    // PowerShell entry point script.
    write_entrypoint_script(
        &out.join(ENTRYPOINT_FILENAME_POWERSHELL),
        ENTRYPOINT_TEMPLATE_POWERSHELL,
        &built.root_package.config.name,
    )?;

    // POSIX Shell entry point script.
    write_entrypoint_script(
        &out.join(ENTRYPOINT_FILENAME_POSIX_SHELL),
        ENTRYPOINT_TEMPLATE_POSIX_SHELL,
        &built.root_package.config.name,
    )?;

    crate::cli::print_exported(&built.root_package.config.name);

    println!(
        "
Your Erlang shipment has been generated to {out}.

It can be copied to a compatible server with Erlang installed and run with
one of the following scripts:
    - {ENTRYPOINT_FILENAME_POWERSHELL} (PowerShell script)
    - {ENTRYPOINT_FILENAME_POSIX_SHELL} (POSIX Shell script)
",
    );

    Ok(())
}

fn write_entrypoint_script(
    entrypoint_output_path: &Utf8PathBuf,
    entrypoint_template_path: &str,
    package_name: &str,
) -> Result<()> {
    let text = entrypoint_template_path.replace("$PACKAGE_NAME_FROM_GLEAM", package_name);
    fs::write(entrypoint_output_path, &text)?;
    fs::make_executable(entrypoint_output_path)?;
    Ok(())
}

pub fn hex_tarball(paths: &ProjectPaths) -> Result<()> {
    let mut config = crate::config::root_config(paths)?;
    let data: Vec<u8> = crate::publish::build_hex_tarball(paths, &mut config)?;

    let path = paths.build_export_hex_tarball(&config.name, &config.version.to_string());
    fs::write_bytes(&path, &data)?;
    println!(
        "
Your hex tarball has been generated in {}.
",
        path
    );
    Ok(())
}

fn write_scoped_path_or_stdout(
    paths: &ProjectPaths,
    out: Option<Utf8PathBuf>,
    content: String,
) -> Result<()> {
    match out {
        Some(out) => {
            let out = io::OutputFile::text(out, content);
            fs::write_outputs_under(&[out], paths.root())?;
        }
        None => print!("{}", content),
    }
    Ok(())
}

fn write_path_or_stdout(out: Option<Utf8PathBuf>, content: &str) -> Result<()> {
    match out {
        Some(out) => {
            fs::write(&out, content)?;
        }
        None => print!("{}", content),
    }
    Ok(())
}

pub fn javascript_prelude(out: Option<Utf8PathBuf>) -> Result<()> {
    write_path_or_stdout(out, gleam_core::javascript::PRELUDE)
}

pub fn typescript_prelude(out: Option<Utf8PathBuf>) -> Result<()> {
    write_path_or_stdout(out, gleam_core::javascript::PRELUDE_TS_DEF)
}

pub fn package_interface(paths: &ProjectPaths, out: Option<Utf8PathBuf>) -> Result<()> {
    // Build the project
    let mut built = crate::build::main(
        paths,
        Options {
            mode: Mode::Prod,
            target: None,
            codegen: Codegen::None,
            compile: Compile::All,
            warnings_as_errors: false,
            root_target_support: TargetSupport::Enforced,
            no_print_progress: false,
            erlang_output: ErlangOutput::Binary,
        },
        crate::build::download_dependencies(paths, crate::cli::Reporter::new())?,
    )?;
    built.root_package.attach_doc_and_module_comments();
    let interface = docs::package_interface(&built.root_package, &built.module_interfaces);
    write_scoped_path_or_stdout(paths, out, interface)
}

pub fn package_information(paths: &ProjectPaths, out: Option<Utf8PathBuf>) -> Result<()> {
    let config = crate::config::root_config(paths)?;
    let information = docs::package_information_as_json(config);
    write_scoped_path_or_stdout(paths, out, information)
}

fn version_information<A, S>(program: EcoString, args: A) -> Option<VersionInformation>
where
    A: IntoIterator<Item = S>,
    S: AsRef<std::ffi::OsStr>,
{
    // Initially make sure the program exists, this also ensure existence
    let location = which(&program).ok()?;

    // Prepare the baseline command to be used
    let mut binding = Command::new(&program);
    let command = binding.args(args);

    // Execute the command and get the output
    tracing::info!("Running OS process {:?}", command);
    let output = command.output().ok()?;

    // Exit early if our status code is != 0
    output.status.success().then_some(())?;

    // Trim the incoming version we wanted
    let version: EcoString = String::from_utf8(output.stdout)
        .ok()?
        .trim()
        .to_string()
        .into();

    // Return the found version information
    Some(VersionInformation {
        version: version,
        location: location,
    })
}

fn system_information_as_json(system: SystemInformation) -> String {
    serde_json::to_string_pretty(&system).expect("JSON module system information serialisation")
}

fn system_gleam_information() -> Option<VersionInformation> {
    Some(VersionInformation {
        version: version::COMPILER_VERSION.into(),
        location: env::current_exe().ok()?,
    })
}

fn system_bun_information() -> Option<VersionInformation> {
    version_information("bun".to_eco_string(), ["-p", "Bun.version"])
}

fn system_deno_information() -> Option<VersionInformation> {
    version_information("deno".to_eco_string(), ["eval", "-p", "Deno.version.deno"])
}

fn system_node_information() -> Option<VersionInformation> {
    version_information("node".to_eco_string(), ["-p", "process.versions.node"])
}

fn system_elixir_information() -> Option<VersionInformation> {
    version_information("elixir".to_eco_string(), ["--short-version"])
}

fn system_erlang_information() -> Option<VersionInformation> {
    version_information(
        "erl".to_eco_string(),
        [
            "-noshell",
            "-eval",
            r#"{ok, V} = file:read_file(filename:join([code:root_dir(), "releases", erlang:system_info(otp_release), "OTP_VERSION"])), io:format("~s", [V]), halt()."#,
        ],
    )
}

pub fn system_information(out: Option<Utf8PathBuf>) -> Result<()> {
    // Read all the various runtime versions
    let information = system_information_as_json(SystemInformation {
        os: env::consts::OS.into(),
        arch: env::consts::ARCH.into(),

        gleam: system_gleam_information(),
        bun: system_bun_information(),
        node: system_deno_information(),
        deno: system_node_information(),
        elixir: system_elixir_information(),
        erlang: system_erlang_information(),
    });

    // Finally output the resulting system-information
    write_path_or_stdout(out, information.as_str())
}
