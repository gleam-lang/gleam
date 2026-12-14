// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2022 The Gleam contributors

use crate::fs::{self, ZipArchive};
use camino::{Utf8Path, Utf8PathBuf};
use gleam_core::{
    Error, Result,
    analyse::TargetSupport,
    build::{Codegen, Compile, ErlangOutput, Mode, Options, Target},
    docs,
    error::ShellCommandFailureReason,
    io,
    paths::ProjectPaths,
    type_::ModuleFunction,
};
use std::collections::HashSet;
use std::io::Cursor;

static ENTRYPOINT_FILENAME_POWERSHELL: &str = "entrypoint.ps1";
static ENTRYPOINT_FILENAME_POSIX_SHELL: &str = "entrypoint.sh";

static ENTRYPOINT_TEMPLATE_POWERSHELL: &str =
    include_str!("../templates/erlang-shipment-entrypoint.ps1");
static ENTRYPOINT_TEMPLATE_OTP_RELEASE_POWERSHELL: &str =
    include_str!("../templates/otp-release-entrypoint.ps1");
static ENTRYPOINT_TEMPLATE_OTP_RELEASE_POSIX_SHELL: &str =
    include_str!("../templates/otp-release-entrypoint.sh");
static ENTRYPOINT_TEMPLATE_POSIX_SHELL: &str =
    include_str!("../templates/erlang-shipment-entrypoint.sh");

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

/// Generate a real OTP release: a `.rel` file plus a boot script
/// (`<name>.script` and `<name>.boot`), suitable for deployment to a
/// server, the same as `erlang-shipment` but booted by `init` the normal
/// OTP way rather than via a blocking `-eval` call to a `main` function.
///
/// This matters to anything that watches `init:get_status/0` to learn
/// whether the node has finished starting (a deployment tool's readiness
/// probe, for example): the `erlang-shipment` entrypoint calls `main`
/// directly, which blocks forever to keep the node alive, so `init` never
/// reports anything but `{starting, started}`. Booting through a real boot
/// script instead starts the application supervision tree the ordinary way
/// and lets `init` reach `{started, started}` once it is up.
///
/// Because of that difference the root package must declare
/// `application_start_module` in its `gleam.toml`: there is no `main` call
/// here for it to fall back on.
pub(crate) fn otp_release(paths: &ProjectPaths) -> Result<()> {
    let target = Target::Erlang;
    let mode = Mode::Prod;
    let build = paths.build_directory_for_target(mode, target);
    let out = paths.otp_release_directory();

    // Reset the directories to ensure we have a clean slate and no old code
    fs::delete_directory(&build)?;
    fs::delete_directory(&out)?;
    fs::mkdir(&out)?;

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

    let config = &built.root_package.config;
    if config.erlang.application_start_module.is_none() {
        return Err(Error::OtpReleaseRequiresApplicationStartModule {
            package: config.name.clone(),
        });
    }

    let release_name = config.name.to_string();
    let release_version = config.version.to_string();

    // Copy each package's compiled code across, same layout as
    // `erlang-shipment`, and read the {name, version} of each straight out
    // of its freshly generated `.app` file. That file is the actual source
    // of truth systools will boot from, so the `.rel` we write has to match
    // it exactly rather than a separately recomputed name.
    //
    // Each `.app` file's own `applications` list may also name OTP-bundled
    // applications that are not one of this project's packages at all (for
    // example `ssl`, declared via `extra_applications` in `gleam.toml`, or
    // one of a dependency's own `extra_applications`). Those still need an
    // entry in the `.rel` file, so every such name is collected here and
    // resolved afterwards, against the Erlang installation rather than
    // against anything we built.
    let mut own_applications = Vec::new();
    let mut own_names = HashSet::new();
    let mut external_seed = vec!["kernel".to_string(), "stdlib".to_string()];

    for entry in fs::read_dir(&build)?.filter_map(Result::ok) {
        let path = entry.path();

        // We are only interested in package directories
        if !path.is_dir() {
            continue;
        }

        let directory_name = path.file_name().expect("Directory name");
        let package_build = build.join(directory_name);

        // Read the application's own name and version before copying
        // anything, so the destination directory can be named the
        // `<name>-<version>` way `systools:make_script`'s `variables`
        // substitution (used below, in `make_boot_script`) expects -
        // otherwise the boot script ends up looking for a directory that
        // does not exist.
        let metadata = find_app_file(&package_build.join("ebin"))?
            .map(|app_file| read_application_metadata(&app_file))
            .transpose()?;

        let package_out_name = match &metadata {
            Some((name, version, _)) => format!("{name}-{version}"),
            None => directory_name.to_string(),
        };
        let package_out = out.join(&package_out_name);
        fs::mkdir(&package_out)?;

        // Copy desired package subdirectories
        for subdirectory in ["ebin", "priv", "include"] {
            let source = package_build.join(subdirectory);
            if source.is_dir() {
                let source = fs::canonicalise(&source)?;
                fs::copy_dir(source, package_out.join(subdirectory))?;
            }
        }

        if let Some((name, version, dependencies)) = metadata {
            let _ = own_names.insert(name.clone());
            own_applications.push((name, version));
            for dependency in dependencies {
                if !external_seed.contains(&dependency) {
                    external_seed.push(dependency);
                }
            }
        }
    }

    // Packages are visited in an arbitrary order, so a name collected above
    // might actually be one of our own packages rather than an external
    // one; that is only knowable once every package has been seen.
    external_seed.retain(|name| !own_names.contains(name));

    let (erts_version, external_applications) = resolve_application_closure(&external_seed)?;

    let mut applications = own_applications;
    applications.extend(external_applications);
    applications.sort();
    applications.dedup();

    let release_directory = out.join("releases").join(&release_version);
    fs::mkdir(&release_directory)?;

    let rel_path = release_directory.join(format!("{release_name}.rel"));
    write_rel_file(
        &rel_path,
        &release_name,
        &release_version,
        &erts_version,
        &applications,
    )?;
    make_boot_script(&rel_path, &out)?;

    // The entry point scripts are named after the release version, rather
    // than reusing `erlang-shipment`'s fixed `entrypoint.{sh,ps1}` names,
    // because unlike that command's output, this one is designed to have
    // several versions of it copied into the same directory (so that an
    // older version already running can still be restarted), and a fixed
    // name would mean the newest version's entry point silently overwrote
    // every older one's as soon as it was copied in.
    let entrypoint_posix_shell = format!("entrypoint_{release_version}.sh");
    let entrypoint_powershell = format!("entrypoint_{release_version}.ps1");

    // POSIX Shell entry point script.
    write_otp_release_entrypoint_script(
        &out.join(&entrypoint_posix_shell),
        ENTRYPOINT_TEMPLATE_OTP_RELEASE_POSIX_SHELL,
        &release_name,
        &release_version,
    )?;

    // PowerShell entry point script.
    write_otp_release_entrypoint_script(
        &out.join(&entrypoint_powershell),
        ENTRYPOINT_TEMPLATE_OTP_RELEASE_POWERSHELL,
        &release_name,
        &release_version,
    )?;

    crate::cli::print_exported(&release_name);

    println!(
        "
Your OTP release has been generated to {out}.

It can be copied to a compatible server with Erlang installed and run with
one of the following scripts:
    - {entrypoint_powershell} (PowerShell script)
    - {entrypoint_posix_shell} (POSIX Shell script)
",
    );

    Ok(())
}

fn find_app_file(ebin: &Utf8Path) -> Result<Option<Utf8PathBuf>> {
    if !ebin.is_dir() {
        return Ok(None);
    }

    let mut app_files = fs::read_dir(ebin)?
        .filter_map(Result::ok)
        .map(|entry| entry.path().to_path_buf())
        .filter(|path| path.extension() == Some("app"));

    let app_file = app_files.next();

    // An ebin directory with more than one `.app` file is not something a
    // normal build produces, and there would be no principled way to pick
    // between them, so treat it the same as a malformed one rather than
    // silently using whichever the filesystem happened to list first.
    if let (Some(app_file), Some(_)) = (&app_file, app_files.next()) {
        return Err(Error::OtpReleaseMalformedAppFile {
            path: app_file.clone(),
        });
    }

    Ok(app_file)
}

/// Read the `{application, Name, [..., {vsn, "Version"}, {applications,
/// [...]}, ...]}` term that `ErlangApp::render` (in `gleam_core::codegen`)
/// wrote for this package, so the `.rel` file's application list matches it
/// exactly, including any `otp_app` name override, and so that any
/// dependency this package declares (for example an OTP-bundled
/// application named through `extra_applications`) can be resolved too.
fn read_application_metadata(app_file: &Utf8Path) -> Result<(String, String, Vec<String>)> {
    let malformed = || Error::OtpReleaseMalformedAppFile {
        path: app_file.to_path_buf(),
    };
    let text = fs::read(app_file)?;

    let name = text
        .strip_prefix("{application, ")
        .and_then(|rest| rest.split(',').next())
        .map(str::trim)
        .ok_or_else(malformed)?
        .to_string();

    let version = text
        .split_once("{vsn, \"")
        .and_then(|(_, rest)| rest.split_once('"'))
        .map(|(version, _)| version)
        .ok_or_else(malformed)?
        .to_string();

    let dependencies = text
        .split_once("{applications, [")
        .and_then(|(_, rest)| rest.split_once(']'))
        .map(|(dependencies, _)| dependencies)
        .ok_or_else(malformed)?
        .split(',')
        .map(str::trim)
        .filter(|name| !name.is_empty())
        .map(str::to_string)
        .collect();

    Ok((name, version, dependencies))
}

/// Resolve the ERTS version and the full transitive closure of the given
/// application names against the Erlang installation doing the build, by
/// following each one's own `applications` key the same way a real release
/// build would. This is how an application named only through
/// `extra_applications` (`ssl`, say) still gets every application it
/// itself depends on (`crypto`, `public_key`, ...) into the `.rel` file,
/// without this project needing to know OTP's own dependency graph.
fn resolve_application_closure(seed_names: &[String]) -> Result<(String, Vec<(String, String)>)> {
    let names = seed_names.join(",");

    let script = "
        ErtsVsn = erlang:system_info(version),
        Closure = fun Closure(Name, Seen) ->
            case sets:is_element(Name, Seen) of
                true -> Seen;
                false ->
                    case application:load(Name) of
                        ok -> ok;
                        {error, {already_loaded, Name}} -> ok;
                        {error, Reason} ->
                            io:format(standard_error, \"could not load application ~p: ~p~n\", [Name, Reason]),
                            halt(1)
                    end,
                    {ok, Deps} = application:get_key(Name, applications),
                    lists:foldl(Closure, sets:add_element(Name, Seen), Deps)
            end
        end,
        AllApps = lists:foldl(Closure, sets:new(), [__NAMES__]),
        io:format(\"~s~n\", [ErtsVsn]),
        lists:foreach(fun(Name) ->
            {ok, Vsn} = application:get_key(Name, vsn),
            io:format(\"~s ~s~n\", [Name, Vsn])
        end, sets:to_list(AllApps)),
        halt()."
        .replace("__NAMES__", &names);

    let output = std::process::Command::new("erl")
        .args(["-noshell", "-eval", &script])
        .output()
        .map_err(|error| shell_io_error("erl", error))?;

    if !output.status.success() {
        eprint!("{}", String::from_utf8_lossy(&output.stderr));
        return Err(Error::ShellCommand {
            program: "erl".into(),
            reason: ShellCommandFailureReason::Unknown,
        });
    }

    let stdout = String::from_utf8_lossy(&output.stdout);
    let mut lines = stdout.lines();

    let erts_version = lines
        .next()
        .expect("erl application version query produced no output")
        .to_string();

    let applications = lines
        .filter_map(|line| {
            let mut parts = line.split_whitespace();
            Some((parts.next()?.to_string(), parts.next()?.to_string()))
        })
        .collect();

    Ok((erts_version, applications))
}

fn shell_io_error(program: &str, error: std::io::Error) -> Error {
    match error.kind() {
        std::io::ErrorKind::NotFound => Error::ShellProgramNotFound {
            program: program.into(),
            os: fs::get_os(),
        },
        other => Error::ShellCommand {
            program: program.into(),
            reason: ShellCommandFailureReason::IoError(other),
        },
    }
}

fn write_rel_file(
    path: &Utf8Path,
    name: &str,
    version: &str,
    erts_version: &str,
    applications: &[(String, String)],
) -> Result<()> {
    let apps = applications
        .iter()
        .map(|(name, version)| format!("    {{{name}, \"{version}\"}}"))
        .collect::<Vec<_>>()
        .join(",\n");

    let text = format!(
        "{{release, {{\"{name}\", \"{version}\"}}, {{erts, \"{erts_version}\"}}, [\n{apps}\n]}}.\n"
    );

    fs::write(path, &text)
}

/// Shell out to the `erl` already required to compile the project (rather
/// than re-implementing OTP's boot script format) to turn the `.rel` file
/// into a `.script`/`.boot` pair via `systools:make_script/2`.
fn make_boot_script(rel_path: &Utf8Path, out: &Utf8Path) -> Result<()> {
    let name = rel_path.with_extension("");
    let ebin_glob = format!("{out}/*/ebin");

    // Every application that lives under `out` (this project's own
    // packages) gets a path of the form "$RELEASE_ROOT/<pkg>/ebin" in the
    // generated script, in place of the absolute path it was found at
    // during this build, by telling systools to treat `out` as standing
    // for the boot-time variable RELEASE_ROOT wherever it is a path
    // prefix. That is what makes the release relocatable: the entrypoint
    // script resolves RELEASE_ROOT to wherever it actually finds itself
    // running from (see `-boot_var` in the entrypoint templates), rather
    // than this build's own directory, which will not exist on whatever
    // server the release is copied to.
    //
    // Anything systools instead resolves from the real Erlang installation
    // (kernel, stdlib, ssl, ...) is left on its default $ROOT-relative
    // path, which is correct as-is: those applications are not bundled
    // with the release (the same as `erlang-shipment`), so they have to
    // come from whatever compatible Erlang installation is already on the
    // deployment target, the same as $ROOT already assumes.
    let script = format!(
        "case systools:make_script(\"{name}\", \
         [{{variables, [{{\"RELEASE_ROOT\", \"{out}\"}}]}}, {{path, [\"{ebin_glob}\"]}}]) of \
         ok -> halt(0); \
         {{ok, _, _}} -> halt(0); \
         Other -> io:format(standard_error, \"~p~n\", [Other]), halt(1) \
         end."
    );

    let output = std::process::Command::new("erl")
        .args(["-noshell", "-eval", script.as_str()])
        .output()
        .map_err(|error| shell_io_error("erl", error))?;

    if output.status.success() {
        Ok(())
    } else {
        eprint!("{}", String::from_utf8_lossy(&output.stderr));
        Err(Error::ShellCommand {
            program: "erl (systools:make_script)".into(),
            reason: ShellCommandFailureReason::Unknown,
        })
    }
}

fn write_otp_release_entrypoint_script(
    entrypoint_output_path: &Utf8PathBuf,
    entrypoint_template: &str,
    release_name: &str,
    release_version: &str,
) -> Result<()> {
    let text = entrypoint_template
        .replace("$PACKAGE_NAME_FROM_GLEAM", release_name)
        .replace("$RELEASE_VERSION_FROM_GLEAM", release_version);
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
