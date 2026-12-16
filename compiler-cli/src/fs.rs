// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2020 The Gleam contributors

#[cfg(test)]
mod tests;

use gleam_core::{
    Result, Warning,
    build::{NullTelemetry, Target},
    error::{Error, FileIoAction, FileIoCause, FileKind, OS, ShellCommandFailureReason, parse_os},
    io::{
        BeamCompilerIO, Command, CommandExecutor, CompileUnit, Content, DirEntry, FileSystemReader,
        FileSystemWriter, OutputFile, ReadDir, Stdio, WrappedReader, is_native_file_extension,
    },
    manifest::Manifest,
    paths::ProjectPaths,
    warning::WarningEmitterIO,
};
use gleam_language_server::{DownloadDependencies, Locker, MakeLocker};
use regex::Regex;
use std::{
    collections::HashSet,
    fmt::Debug,
    fs::{File, exists},
    io::{self, BufRead, BufReader, Write},
    sync::{Arc, Mutex, OnceLock},
    time::SystemTime,
};

use camino::{ReadDirUtf8, Utf8Path, Utf8PathBuf};

use crate::{beam_compiler::BeamCompilerInstance, dependencies, lsp::LspLocker};

/// Return the current directory as a UTF-8 Path
pub fn get_current_directory() -> Result<Utf8PathBuf, Error> {
    let current_directory = std::env::current_dir().map_err(|error| Error::FileIo {
        kind: FileKind::Directory,
        action: FileIoAction::Open,
        path: ".".into(),
        cause: FileIoCause::std_io(error),
    })?;
    Utf8PathBuf::from_path_buf(current_directory.clone()).map_err(|_| Error::NonUtf8Path {
        path: current_directory,
    })
}

// Return the first directory with a gleam.toml as a UTF-8 Path
pub fn get_project_root(original_path: Utf8PathBuf) -> Result<Utf8PathBuf, Error> {
    let mut path = original_path.clone();
    loop {
        if path.join("gleam.toml").is_file() {
            return Ok(path);
        }

        path = match path.parent() {
            Some(path) => path.into(),
            None => {
                return Err(Error::UnableToFindProjectRoot {
                    path: original_path.to_string(),
                });
            }
        }
    }
}

pub fn get_os() -> OS {
    parse_os(std::env::consts::OS, get_distro_str().as_str())
}

// try to extract the distro id from /etc/os-release
pub fn extract_distro_id(os_release: String) -> String {
    let distro = os_release.lines().find(|line| line.starts_with("ID="));
    if let Some(distro) = distro {
        let id = distro.split('=').nth(1).unwrap_or("").replace("\"", "");
        return id;
    }
    "".to_string()
}

pub fn get_distro_str() -> String {
    let path = Utf8Path::new("/etc/os-release");
    if std::env::consts::OS != "linux" || !path.exists() {
        return "other".to_string();
    }
    let os_release = read(path);
    match os_release {
        Ok(os_release) => extract_distro_id(os_release),
        Err(_) => "other".to_string(),
    }
}

/// A `FileWriter` implementation that writes to the file system.
#[derive(Debug, Clone, Default)]
pub struct ProjectIO {
    beam_compiler: Arc<Mutex<Option<BeamCompilerInstance>>>,
}

impl ProjectIO {
    pub fn new() -> Self {
        Self {
            beam_compiler: Arc::new(Mutex::new(None)),
        }
    }

    pub fn boxed() -> Box<Self> {
        Box::new(Self::new())
    }

    pub(crate) fn initialise_beam_compiler(&self) -> Result<(), Error> {
        let mut guard = self
            .beam_compiler
            .lock()
            .expect("could not lock beam_compiler");
        if guard.is_none() {
            *guard = Some(BeamCompilerInstance::new(self)?);
        }
        Ok(())
    }
}

impl FileSystemReader for ProjectIO {
    fn read(&self, path: &Utf8Path) -> Result<String, Error> {
        read(path)
    }

    fn read_bytes(&self, path: &Utf8Path) -> Result<Vec<u8>, Error> {
        read_bytes(path)
    }

    fn is_file(&self, path: &Utf8Path) -> bool {
        path.is_file()
    }

    fn is_directory(&self, path: &Utf8Path) -> bool {
        path.is_dir()
    }

    fn reader(&self, path: &Utf8Path) -> Result<WrappedReader, Error> {
        reader(path)
    }

    fn read_directory(&self, path: &Utf8Path) -> Result<ReadDir> {
        read_directory(path).map(|entries| {
            entries
                .map(|result| result.map(|entry| DirEntry::from_path(entry.path())))
                .collect()
        })
    }

    fn modification_time(&self, path: &Utf8Path) -> Result<SystemTime, Error> {
        modification_time(path)
    }

    fn canonicalise(&self, path: &Utf8Path) -> Result<Utf8PathBuf, Error> {
        canonicalise(path)
    }

    fn is_same_file(&self, left: &Utf8Path, right: &Utf8Path) -> Result<bool, Error> {
        is_same_file(left, right)
    }
}

fn is_same_file(left: &Utf8Path, right: &Utf8Path) -> Result<bool, Error> {
    same_file::is_same_file(left, right).map_err(|error| Error::FileIo {
        action: FileIoAction::ReadMetadata,
        kind: FileKind::File,
        path: left.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })
}

pub fn modification_time(path: &Utf8Path) -> std::result::Result<SystemTime, Error> {
    read_metadata(path).map(|m| m.modified().unwrap_or_else(|_| SystemTime::now()))
}

/// Read the metadata of the file.
///
/// If it is a symlink then the symlink metadata is read.
///
fn read_metadata(path: &Utf8Path) -> std::result::Result<std::fs::Metadata, Error> {
    std::fs::symlink_metadata(path).map_err(|error| Error::FileIo {
        action: FileIoAction::ReadMetadata,
        kind: FileKind::File,
        path: path.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })
}

/// Read the target of a symlink.
///
pub fn read_link(path: &Utf8Path) -> std::result::Result<std::path::PathBuf, Error> {
    std::fs::read_link(path).map_err(|error| Error::FileIo {
        action: FileIoAction::ReadLink,
        kind: FileKind::File,
        path: path.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })
}

impl FileSystemWriter for ProjectIO {
    fn delete_directory(&self, path: &Utf8Path) -> Result<()> {
        delete_directory(path)
    }

    fn copy(&self, from: &Utf8Path, to: &Utf8Path) -> Result<()> {
        copy(from, to)
    }

    fn copy_directory(&self, from: &Utf8Path, to: &Utf8Path) -> Result<()> {
        copy_directory(from, to)
    }

    fn make_directory(&self, path: &Utf8Path) -> Result<(), Error> {
        make_directory(path)
    }

    fn hardlink(&self, from: &Utf8Path, to: &Utf8Path) -> Result<(), Error> {
        hardlink(from, to)
    }

    fn symlink(&self, from: &Utf8Path, to: &Utf8Path) -> Result<(), Error> {
        symlink(from, to)
    }

    fn delete_file(&self, path: &Utf8Path) -> Result<()> {
        delete_file(path)
    }

    fn write(&self, path: &Utf8Path, content: &str) -> Result<(), Error> {
        write(path, content)
    }

    fn write_bytes(&self, path: &Utf8Path, content: &[u8]) -> Result<(), Error> {
        write_bytes(path, content)
    }

    fn exists(&self, path: &Utf8Path) -> bool {
        path.exists()
    }
}

impl CommandExecutor for ProjectIO {
    fn exec(&self, command: Command) -> Result<i32, Error> {
        let Command {
            program,
            args,
            env,
            cwd,
            stdio,
        } = command;
        tracing::debug!(program=program, args=?args.join(" "), env=?env, cwd=?cwd, "command_exec");
        let result = std::process::Command::new(&program)
            .args(args)
            .stdin(stdio.get_process_stdio())
            .stdout(stdio.get_process_stdio())
            .envs(env.iter().map(|pair| (&pair.0, &pair.1)))
            .current_dir(cwd.unwrap_or_else(|| Utf8Path::new("./").to_path_buf()))
            .status();

        match result {
            Ok(status) => Ok(status.code().unwrap_or_default()),

            Err(error) => Err(match error.kind() {
                io::ErrorKind::NotFound => Error::ShellProgramNotFound {
                    program,
                    os: get_os(),
                },

                other => Error::ShellCommand {
                    program,
                    reason: ShellCommandFailureReason::IoError(other),
                },
            }),
        }
    }
}

impl BeamCompilerIO for ProjectIO {
    fn compile_beam(
        &self,
        out: &Utf8Path,
        lib: &Utf8Path,
        modules: &HashSet<CompileUnit>,
        stdio: Stdio,
    ) -> Result<(), Error> {
        let mut guard = self
            .beam_compiler
            .lock()
            .expect("could not lock beam_compiler");

        match &mut *guard {
            Some(compiler) => compiler.compile(out, lib, modules, stdio),
            None => {
                let mut compiler = BeamCompilerInstance::new(self)?;
                let result = compiler.compile(out, lib, modules, stdio);
                *guard = Some(compiler);
                result
            }
        }
    }
}

impl MakeLocker for ProjectIO {
    fn make_locker(&self, paths: &ProjectPaths, target: Target) -> Result<Box<dyn Locker>> {
        let locker = LspLocker::new(paths, target)?;
        Ok(Box::new(locker))
    }
}

impl DownloadDependencies for ProjectIO {
    fn download_dependencies(&self, paths: &ProjectPaths) -> Result<Manifest> {
        dependencies::resolve_and_download(
            paths,
            NullTelemetry,
            None,
            Vec::new(),
            dependencies::DependencyManagerConfig {
                use_manifest: dependencies::UseManifest::Yes,
                check_major_versions: dependencies::CheckMajorVersions::No,
            },
        )
    }
}

pub fn delete_directory(path: &Utf8Path) -> Result<(), Error> {
    tracing::debug!(path=?path, "deleting_directory");
    if path.exists() {
        std::fs::remove_dir_all(path).map_err(|error| Error::FileIo {
            action: FileIoAction::Delete,
            kind: FileKind::Directory,
            path: path.to_path_buf(),
            cause: FileIoCause::std_io(error),
        })?;
    } else {
        tracing::debug!(path=?path, "directory_did_not_exist_for_deletion");
    }
    Ok(())
}

pub fn delete_file(file: &Utf8Path) -> Result<(), Error> {
    tracing::debug!("Deleting file {:?}", file);
    if file.exists() {
        std::fs::remove_file(file).map_err(|error| Error::FileIo {
            action: FileIoAction::Delete,
            kind: FileKind::File,
            path: file.to_path_buf(),
            cause: FileIoCause::std_io(error),
        })?;
    } else {
        tracing::debug!("Did not exist for deletion: {:?}", file);
    }
    Ok(())
}

pub fn write_outputs_under(outputs: &[OutputFile], base: &Utf8Path) -> Result<(), Error> {
    for file in outputs {
        let path = base.join(&file.path);
        match &file.content {
            Content::Binary(buffer) => write_bytes(&path, buffer),
            Content::Text(buffer) => write(&path, buffer),
        }?;
    }
    Ok(())
}

pub fn write_output(file: &OutputFile) -> Result<(), Error> {
    let OutputFile { path, content } = file;
    match content {
        Content::Binary(buffer) => write_bytes(path, buffer),
        Content::Text(buffer) => write(path, buffer),
    }
}

pub fn write(path: &Utf8Path, text: &str) -> Result<(), Error> {
    write_bytes(path, text.as_bytes())
}

#[cfg(target_family = "unix")]
pub fn make_executable(path: impl AsRef<Utf8Path>) -> Result<(), Error> {
    use std::os::unix::fs::PermissionsExt;
    tracing::debug!(path = ?path.as_ref(), "setting_permissions");
    set_permissions(path.as_ref(), std::fs::Permissions::from_mode(0o755))
}

fn set_permissions(path: &Utf8Path, permissions: std::fs::Permissions) -> Result<()> {
    std::fs::set_permissions(path, permissions).map_err(|error| Error::FileIo {
        action: FileIoAction::UpdatePermissions,
        kind: FileKind::File,
        path: path.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })
}

#[cfg(not(target_family = "unix"))]
pub fn make_executable(_path: impl AsRef<Utf8Path>) -> Result<(), Error> {
    Ok(())
}

#[cfg(target_family = "unix")]
pub fn write_private(path: &Utf8Path, text: &str) -> Result<(), Error> {
    use std::os::unix::fs::OpenOptionsExt;
    tracing::debug!(path=?path, "writing_private_file");

    let dir_path = path.parent().ok_or_else(|| Error::FileIo {
        action: FileIoAction::FindParent,
        kind: FileKind::Directory,
        path: path.to_path_buf(),
        cause: FileIoCause::NotFound,
    })?;

    std::fs::create_dir_all(dir_path).map_err(|e| Error::FileIo {
        action: FileIoAction::Create,
        kind: FileKind::Directory,
        path: dir_path.to_path_buf(),
        cause: FileIoCause::std_io(e),
    })?;

    let mut f = std::fs::OpenOptions::new()
        .write(true)
        .create(true)
        .truncate(true)
        .mode(0o600)
        .open(path)
        .map_err(|e| Error::FileIo {
            action: FileIoAction::Create,
            kind: FileKind::File,
            path: path.to_path_buf(),
            cause: FileIoCause::std_io(e),
        })?;

    f.write_all(text.as_bytes()).map_err(|e| Error::FileIo {
        action: FileIoAction::WriteTo,
        kind: FileKind::File,
        path: path.to_path_buf(),
        cause: FileIoCause::std_io(e),
    })?;
    Ok(())
}

#[cfg(not(target_family = "unix"))]
pub fn write_private(path: &Utf8Path, text: &str) -> Result<(), Error> {
    write(path, text)
}

pub fn write_bytes(path: &Utf8Path, bytes: &[u8]) -> Result<(), Error> {
    tracing::debug!(path=?path, "writing_file");

    let dir_path = path.parent().ok_or_else(|| Error::FileIo {
        action: FileIoAction::FindParent,
        kind: FileKind::Directory,
        path: path.to_path_buf(),
        cause: FileIoCause::Other("Could not find parent".into()),
    })?;

    std::fs::create_dir_all(dir_path).map_err(|error| Error::FileIo {
        action: FileIoAction::Create,
        kind: FileKind::Directory,
        path: dir_path.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })?;

    let mut f = File::create(path).map_err(|error| Error::FileIo {
        action: FileIoAction::Create,
        kind: FileKind::File,
        path: path.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })?;

    f.write_all(bytes).map_err(|error| Error::FileIo {
        action: FileIoAction::WriteTo,
        kind: FileKind::File,
        path: path.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })?;
    Ok(())
}

pub fn write_to_open_file(
    file: &mut File,
    path: &Utf8PathBuf,
    data: impl AsRef<[u8]>,
) -> Result<()> {
    file.write_all(data.as_ref())
        .map_err(|error| Error::FileIo {
            action: FileIoAction::WriteTo,
            kind: FileKind::File,
            path: path.clone(),
            cause: FileIoCause::std_io(error),
        })
}

static IS_GLEAM_PATH_PATTERN: OnceLock<Regex> = OnceLock::new();

fn is_gleam_path(path: &Utf8Path, directory: impl AsRef<Utf8Path>) -> bool {
    IS_GLEAM_PATH_PATTERN
        .get_or_init(|| {
            Regex::new(&format!(
                "^({module}{slash})*{module}\\.gleam$",
                module = "[a-z][_a-z0-9]*",
                slash = "(/|\\\\)",
            ))
            .expect("is_gleam_path() RE regex")
        })
        .is_match(
            path.strip_prefix(directory.as_ref())
                .expect("is_gleam_path(): strip_prefix")
                .as_str(),
        )
}

fn is_gleam_build_directory(e: &ignore::DirEntry) -> bool {
    if !e.path().is_dir() || !e.path().ends_with("build") {
        return false;
    }

    let Some(parent_path) = e.path().parent() else {
        return false;
    };

    parent_path.join("gleam.toml").exists()
}

/// Walks through all Gleam module files in the directory, even if ignored,
/// except for those in the `build/` directory. Excludes any Gleam files within
/// invalid module paths, for example if they or a folder they're in contain a
/// dot or a hyphen within their names.
pub fn gleam_files(directory: &Utf8Path) -> impl Iterator<Item = Utf8PathBuf> + '_ {
    ignore::WalkBuilder::new(directory)
        .follow_links(true)
        .standard_filters(false)
        .filter_entry(|entry| !is_gleam_build_directory(entry))
        .build()
        .filter_map(Result::ok)
        .filter(|entry| {
            entry
                .file_type()
                .map(|type_| type_.is_file())
                .unwrap_or(false)
        })
        .map(ignore::DirEntry::into_path)
        .map(|path| Utf8PathBuf::from_path_buf(path).expect("Non Utf-8 Path"))
        .filter(move |d| is_gleam_path(d, directory))
}

/// Walks through all native files in the directory, such as `.mjs` and `.erl`,
/// even if ignored.
pub fn native_files(directory: &Utf8Path) -> impl Iterator<Item = Utf8PathBuf> + '_ {
    ignore::WalkBuilder::new(directory)
        .follow_links(true)
        .standard_filters(false)
        .filter_entry(|entry| !is_gleam_build_directory(entry))
        .build()
        .filter_map(Result::ok)
        .filter(|entry| {
            entry
                .file_type()
                .map(|type_| type_.is_file())
                .unwrap_or(false)
        })
        .map(ignore::DirEntry::into_path)
        .map(|path| Utf8PathBuf::from_path_buf(path).expect("Non Utf-8 Path"))
        .filter(|path| {
            let extension = path.extension().unwrap_or_default();
            is_native_file_extension(extension)
        })
}

/// Walks through all files in the directory, even if ignored.
pub fn priv_directory_files(directory: &Utf8Path) -> impl Iterator<Item = Utf8PathBuf> + '_ {
    ignore::WalkBuilder::new(directory)
        .follow_links(true)
        .standard_filters(false)
        .build()
        .filter_map(Result::ok)
        .filter(|entry| {
            entry
                .file_type()
                .map(|type_| type_.is_file())
                .unwrap_or(false)
        })
        .map(ignore::DirEntry::into_path)
        .map(|path| Utf8PathBuf::from_path_buf(path).expect("Non Utf-8 Path"))
}

/// Walks through all `.erl` and `.hrl` files in the directory, even if ignored.
pub fn erlang_files(directory: &Utf8Path) -> impl Iterator<Item = Utf8PathBuf> + '_ {
    ignore::WalkBuilder::new(directory)
        .follow_links(true)
        .standard_filters(false)
        .build()
        .filter_map(Result::ok)
        .filter(|entry| {
            entry
                .file_type()
                .map(|type_| type_.is_file())
                .unwrap_or(false)
        })
        .map(ignore::DirEntry::into_path)
        .map(|path| Utf8PathBuf::from_path_buf(path).expect("Non Utf-8 Path"))
        .filter(|path| {
            let extension = path.extension().unwrap_or_default();
            extension == "erl" || extension == "hrl"
        })
}

pub fn create_tar_archive(outputs: Vec<OutputFile>) -> Result<Vec<u8>, Error> {
    tracing::debug!("creating_tar_archive");

    let encoder = flate2::write::GzEncoder::new(vec![], flate2::Compression::default());
    let mut builder = tar::Builder::new(encoder);

    for file in outputs {
        let mut header = tar::Header::new_gnu();
        header.set_path(&file.path).map_err(|error| Error::AddTar {
            path: file.path.clone(),
            err: error.to_string(),
        })?;
        header.set_mode(0o600);
        header.set_size(file.content.as_bytes().len() as u64);
        header.set_cksum();
        builder
            .append(&header, file.content.as_bytes())
            .map_err(|error| Error::AddTar {
                path: file.path.clone(),
                err: error.to_string(),
            })?;
    }

    builder
        .into_inner()
        .map_err(|error| Error::TarFinish(error.to_string()))?
        .finish()
        .map_err(|error| Error::Gzip(error.to_string()))
}

pub fn make_directory(path: impl AsRef<Utf8Path>) -> Result<(), Error> {
    let path = path.as_ref();
    if path.exists() {
        return Ok(());
    }

    tracing::debug!(path=?path, "creating_directory");

    std::fs::create_dir_all(path).map_err(|error| Error::FileIo {
        kind: FileKind::Directory,
        path: Utf8PathBuf::from(&path),
        action: FileIoAction::Create,
        cause: FileIoCause::std_io(error),
    })
}

pub fn read_directory(path: impl AsRef<Utf8Path> + Debug) -> Result<ReadDirUtf8, Error> {
    tracing::debug!(path=?path,"reading_directory");

    Utf8Path::read_dir_utf8(path.as_ref()).map_err(|error| Error::FileIo {
        action: FileIoAction::Read,
        kind: FileKind::Directory,
        path: Utf8PathBuf::from(path.as_ref()),
        cause: FileIoCause::std_io(error),
    })
}

pub fn module_caches_paths(
    path: impl AsRef<Utf8Path> + Debug,
) -> Result<impl Iterator<Item = Utf8PathBuf>, Error> {
    Ok(read_directory(path)?
        .filter_map(Result::ok)
        .map(|f| f.into_path())
        .filter(|p| p.extension() == Some("cache")))
}

pub fn read(path: impl AsRef<Utf8Path>) -> Result<String, Error> {
    let path = path.as_ref();
    tracing::debug!(path=?path,"reading_file");

    std::fs::read_to_string(path).map_err(|error| Error::FileIo {
        action: FileIoAction::Read,
        kind: FileKind::File,
        path: Utf8PathBuf::from(path),
        cause: FileIoCause::std_io(error),
    })
}

pub fn open_file(path: impl AsRef<Utf8Path>) -> Result<File, Error> {
    let path = path.as_ref();
    tracing::debug!(path=?path,"opening_file");

    File::create(path).map_err(|error| Error::FileIo {
        action: FileIoAction::Open,
        kind: FileKind::File,
        path: Utf8PathBuf::from(path),
        cause: FileIoCause::std_io(error),
    })
}

pub fn read_bytes(path: impl AsRef<Utf8Path>) -> Result<Vec<u8>, Error> {
    let path = path.as_ref();
    tracing::debug!(path=?path,"reading_file");

    std::fs::read(path).map_err(|error| Error::FileIo {
        action: FileIoAction::Read,
        kind: FileKind::File,
        path: Utf8PathBuf::from(path),
        cause: FileIoCause::std_io(error),
    })
}

pub fn reader(path: impl AsRef<Utf8Path>) -> Result<WrappedReader, Error> {
    let path = path.as_ref();
    tracing::debug!(path=?path,"opening_file_reader");

    let reader = File::open(path).map_err(|error| Error::FileIo {
        action: FileIoAction::Open,
        kind: FileKind::File,
        path: Utf8PathBuf::from(path),
        cause: FileIoCause::std_io(error),
    })?;

    Ok(WrappedReader::new(path, Box::new(reader)))
}

pub fn buffered_reader<P: AsRef<Utf8Path>>(path: P) -> Result<impl BufRead, Error> {
    let path = path.as_ref();
    tracing::debug!(path=?path,"opening_file_buffered_reader");
    let reader = File::open(path).map_err(|error| Error::FileIo {
        action: FileIoAction::Open,
        kind: FileKind::File,
        path: Utf8PathBuf::from(path),
        cause: FileIoCause::std_io(error),
    })?;
    Ok(BufReader::new(reader))
}

fn copy_symlink(path: impl AsRef<Utf8Path>, to: impl AsRef<Utf8Path>) -> Result<(), Error> {
    let path = path.as_ref();
    let to = to.as_ref();
    tracing::debug!(from=?path, to=?to, "copying_symlink");
    let link_target = read_link(path)?;
    let link_target = Utf8PathBuf::from_path_buf(link_target).expect("non UTF8 path");
    symlink(link_target, to)
}

pub fn copy(path: impl AsRef<Utf8Path>, to: impl AsRef<Utf8Path>) -> Result<(), Error> {
    let path = path.as_ref();
    let to = to.as_ref();
    tracing::debug!(from=?path, to=?to, "copying_file");

    std::fs::copy(path, to)
        .map_err(|error| Error::FileIo {
            action: FileIoAction::Copy(Some(to.to_path_buf())),
            kind: FileKind::File,
            path: Utf8PathBuf::from(path),
            cause: FileIoCause::std_io(error),
        })
        .map(|_| ())
}

/// Copy a directory and its contents to a new location.
///
/// Panics when copying a directory into itself.
///
/// Symlinks are copied as-is. They are not dereferenced.
///
/// Hardlinks are not checked for in any way, so they could be used to trick
/// the check that prevents copying a directory into itself. This would not
/// be desireable.
///
pub fn copy_directory(from: impl AsRef<Utf8Path>, to: impl AsRef<Utf8Path>) -> Result<(), Error> {
    let from = from.as_ref();
    let to = to.as_ref();

    // Simplest case: it's not a directory. Copy the file and move on.
    if from.is_file() {
        return copy(from, to);
    }

    tracing::debug!(from=?from, to=?to, "copying_directory");

    assert!(
        !to.starts_with(from),
        "invalid file operation: attempting to copy directory into itself"
    );

    make_directory(to)?;

    let paths = ignore::WalkBuilder::new(from)
        .follow_links(false)
        .standard_filters(false)
        .build()
        .filter_map(Result::ok)
        .map(ignore::DirEntry::into_path)
        .map(|path| Utf8PathBuf::from_path_buf(path).expect("Non Utf-8 Path"));

    for path in paths {
        let relative_path = path
            .strip_prefix(from)
            .expect("child must be relative to parent");

        let target_path = {
            let mut target_path = to.to_path_buf();
            target_path.push(relative_path);
            target_path
        };

        let metadata = read_metadata(&path)?;

        if metadata.is_symlink() {
            copy_symlink(path, &target_path)?;
        } else if metadata.is_dir() {
            make_directory(&target_path)?;
            set_permissions(&target_path, metadata.permissions())?;
        } else {
            copy(path, &target_path)?;
        }
    }

    Ok(())
}

pub fn symlink(src: impl AsRef<Utf8Path>, dest: impl AsRef<Utf8Path>) -> Result<(), Error> {
    let src = src.as_ref();
    let dest = dest.as_ref();
    tracing::debug!(src=?src, dest=?dest, "symlinking");

    #[cfg(target_family = "windows")]
    let result = std::fs::metadata(&src).and_then(|metadata| {
        if metadata.is_dir() {
            std::os::windows::fs::symlink_dir(&src, dest)
        } else {
            std::os::windows::fs::symlink_file(&src, dest)
        }
    });

    #[cfg(not(target_family = "windows"))]
    let result = std::os::unix::fs::symlink(src, dest);

    result.map_err(|error| Error::FileIo {
        action: FileIoAction::Link(dest.to_path_buf()),
        kind: FileKind::File,
        path: src.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })?;
    Ok(())
}

pub fn hardlink(from: impl AsRef<Utf8Path>, to: impl AsRef<Utf8Path>) -> Result<(), Error> {
    let from = from.as_ref();
    let to = to.as_ref();
    tracing::debug!(from=?from, to=?to, "hardlinking");
    std::fs::hard_link(from, to)
        .map_err(|error| Error::FileIo {
            action: FileIoAction::Link(to.to_path_buf()),
            kind: FileKind::File,
            path: Utf8PathBuf::from(from),
            cause: FileIoCause::std_io(error),
        })
        .map(|_| ())
}

/// Recursively hardlinks all files from one directory into another.
pub fn hardlink_directory(
    from: impl AsRef<Utf8Path> + Debug,
    to: impl AsRef<Utf8Path> + Debug,
) -> Result<(), Error> {
    tracing::debug!(from=?from, to=?to, "hardlinking_directory");
    hardlink_directory_recursive(from.as_ref(), from.as_ref(), to.as_ref())
}

fn hardlink_directory_recursive(
    base: &Utf8Path,
    current: &Utf8Path,
    dest_base: &Utf8Path,
) -> Result<(), Error> {
    let entries = std::fs::read_dir(current).map_err(|error| Error::FileIo {
        action: FileIoAction::Read,
        kind: FileKind::Directory,
        path: current.to_path_buf(),
        cause: FileIoCause::std_io(error),
    })?;

    for entry in entries {
        let entry = entry.map_err(|error| Error::FileIo {
            action: FileIoAction::Read,
            kind: FileKind::Directory,
            path: current.to_path_buf(),
            cause: FileIoCause::std_io(error),
        })?;

        let source_path =
            Utf8PathBuf::from_path_buf(entry.path()).expect("Non-UTF8 path in hardlink_directory");

        let relative = source_path
            .strip_prefix(base)
            .expect("Source path should be under base");
        let dest_path = dest_base.join(relative);

        let file_type = entry.file_type().map_err(|error| Error::FileIo {
            action: FileIoAction::Read,
            kind: FileKind::File,
            path: source_path.clone(),
            cause: FileIoCause::std_io(error),
        })?;

        // Skip symlinks to prevent path traversal outside the source tree
        if file_type.is_symlink() {
            tracing::trace!(path=?source_path, "skipping_symlink_in_hardlink_directory");
            continue;
        }

        if file_type.is_dir() {
            make_directory(&dest_path)?;
            hardlink_directory_recursive(base, &source_path, dest_base)?;
        } else {
            hardlink(&source_path, &dest_path)?;
        }
    }

    Ok(())
}

/// Check if the given path is inside a git work tree.
/// This is done by running `git rev-parse --is-inside-work-tree --quiet` in the
/// given path. If git is not installed then we assume we're not in a git work
/// tree.
///
fn is_inside_git_work_tree(path: &Utf8Path) -> Result<bool, Error> {
    tracing::debug!(path=?path, "checking_for_git_repo");

    let args: Vec<&str> = vec!["rev-parse", "--is-inside-work-tree", "--quiet"];

    // Ignore all output, rely on the exit code instead.
    // git will display a fatal error on stderr if rev-parse isn't run inside of a git work tree,
    // so send stderr to /dev/null
    let result = std::process::Command::new("git")
        .args(args)
        .stdin(std::process::Stdio::null())
        .stdout(std::process::Stdio::null())
        .stderr(std::process::Stdio::null())
        .current_dir(path)
        .status();

    match result {
        Ok(status) => Ok(status.success()),
        Err(error) => match error.kind() {
            io::ErrorKind::NotFound => Ok(false),

            other => Err(Error::ShellCommand {
                program: "git".into(),
                reason: ShellCommandFailureReason::IoError(other),
            }),
        },
    }
}

pub(crate) fn is_git_work_tree_root(path: &Utf8Path) -> bool {
    tracing::debug!(path=?path, "checking_for_git_repo_root");
    exists(path.join(".git")).unwrap_or(false)
}

pub(crate) fn is_bare_git_repo_root(path: &Utf8Path) -> bool {
    tracing::debug!(path=?path, "checking_for_bare_git_repo_root");
    exists(path.join("HEAD")).unwrap_or(false) && exists(path.join("objects")).unwrap_or(false)
}

/// Run `git init` in the given path.
/// If git is not installed then we do nothing.
pub fn git_init(path: &Utf8Path) -> Result<(), Error> {
    tracing::debug!(path=?path, "initializing git");

    if is_inside_git_work_tree(path)? {
        tracing::debug!(path=?path, "git_repo_already_exists");
        return Ok(());
    }

    let args = vec!["init".into(), "--quiet".into(), path.to_string()];

    let command = Command {
        program: "git".to_string(),
        args,
        env: vec![],
        cwd: None,
        stdio: Stdio::Inherit,
    };
    match ProjectIO::new().exec(command) {
        Ok(_) => Ok(()),
        Err(error) => match error {
            Error::ShellProgramNotFound { .. } => Ok(()),
            _ => Err(Error::GitInitialization {
                error: Box::new(error),
            }),
        },
    }
}

pub fn canonicalise(path: &Utf8Path) -> Result<Utf8PathBuf, Error> {
    std::fs::canonicalize(path)
        .map_err(|error| Error::FileIo {
            action: FileIoAction::Canonicalise,
            kind: FileKind::File,
            path: Utf8PathBuf::from(path),
            cause: FileIoCause::std_io(error),
        })
        .map(|pb| Utf8PathBuf::from_path_buf(pb).expect("Non Utf8 Path"))
}

#[derive(Debug, Clone, Copy)]
pub struct ConsoleWarningEmitter;

impl WarningEmitterIO for ConsoleWarningEmitter {
    fn emit_warning(&self, warning: Warning) {
        let buffer_writer = crate::cli::stderr_buffer_writer();
        let mut buffer = buffer_writer.buffer();
        warning.pretty(&mut buffer);
        buffer_writer
            .print(&buffer)
            .expect("Writing warning to stderr");
    }
}

/// Returns root of Git repository in base path if it is initialised.
pub fn get_git_repository_root(mut path: Utf8PathBuf) -> Option<Utf8PathBuf> {
    loop {
        if path.join(".git").is_dir() {
            return Some(path);
        }

        path = {
            let path = path.parent()?;
            path.into()
        }
    }
}

#[derive(Debug)]
pub struct ZipArchive<W: Write + io::Seek> {
    zip: zip::ZipWriter<W>,
}

impl<W: Write + io::Seek> ZipArchive<W> {
    pub fn new(writer: W) -> Self {
        Self {
            zip: zip::ZipWriter::new(writer),
        }
    }

    pub fn finish(self) -> Result<W> {
        self.zip
            .finish()
            .map_err(|error| Error::ZipFinish(error.to_string()))
    }

    pub fn add_file_from_disc(
        &mut self,
        disc_path: impl AsRef<Utf8Path>,
        zip_path: impl Into<String>,
    ) -> Result<()> {
        let disc_path = disc_path.as_ref();
        let zip_path = zip_path.into();
        self.zip
            .start_file(zip_path.clone(), self.options())
            .map_err(|error| Error::ZipAdd {
                path: zip_path,
                error: error.to_string(),
            })?;
        let mut file = File::open(disc_path).map_err(|error| Error::FileIo {
            kind: FileKind::File,
            action: FileIoAction::Open,
            path: disc_path.to_path_buf(),
            cause: FileIoCause::std_io(error),
        })?;
        let _: u64 = io::copy(&mut file, &mut self.zip).map_err(|error| Error::FileIo {
            kind: FileKind::File,
            action: FileIoAction::Copy(None),
            path: disc_path.to_path_buf(),
            cause: FileIoCause::std_io(error),
        })?;
        Ok(())
    }

    fn options(&self) -> zip::write::FileOptions<'static, 'static, ()> {
        zip::write::SimpleFileOptions::default()
    }
}
