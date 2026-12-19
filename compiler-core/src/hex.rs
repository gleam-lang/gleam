// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2021 The Gleam contributors

#[cfg(test)]
mod tests;

use crate::{
    Error, Result, config,
    error::{FileIoAction, FileIoCause, FileKind},
    io::{FileReader, FileSystemReader, FileSystemWriter, HttpClient},
    manifest::{Base16Checksum, ManifestPackage, ManifestPackageSource},
    paths::{self, ProjectPaths},
};
use camino::Utf8Path;
use clap::ValueEnum;
use debug_ignore::DebugIgnore;
use ecow::EcoString;
use erlang_consult::Term;
use flate2::read::GzDecoder;
use futures::future;
use hexpm::{ApiError, WriteActionCredentials, version::Version};
use itertools::Itertools;
use std::io::Read;
use strum::{EnumString, VariantNames};

pub const HEXPM_PUBLIC_KEY: &[u8] = b"-----BEGIN PUBLIC KEY-----
MIIBIjANBgkqhkiG9w0BAQEFAAOCAQ8AMIIBCgKCAQEApqREcFDt5vV21JVe2QNB
Edvzk6w36aNFhVGWN5toNJRjRJ6m4hIuG4KaXtDWVLjnvct6MYMfqhC79HAGwyF+
IqR6Q6a5bbFSsImgBJwz1oadoVKD6ZNetAuCIK84cjMrEFRkELtEIPNHblCzUkkM
3rS9+DPlnfG8hBvGi6tvQIuZmXGCxF/73hU0/MyGhbmEjIKRtG6b0sJYKelRLTPW
XgK7s5pESgiwf2YC/2MGDXjAJfpfCd0RpLdvd4eRiXtVlE9qO9bND94E7PgQ/xqZ
J1i2xWFndWa6nfFnRxZmCStCOZWYYPlaxr+FZceFbpMwzTNs4g3d4tLNUcbKAIH4
0wIDAQAB
-----END PUBLIC KEY-----
";

fn key_name(hostname: &str) -> String {
    format!("gleam-{hostname}")
}

pub async fn publish_package<Http: HttpClient>(
    release_tarball: Vec<u8>,
    version: String,
    name: &str,
    api_key: &WriteActionCredentials,
    config: &hexpm::Config,
    replace: bool,
    http: &Http,
) -> Result<()> {
    tracing::info!("Publishing package, replace: {}", replace);
    let request = hexpm::api_publish_package_request(release_tarball, api_key, config, replace);
    let response = http.send(request).await?;
    hexpm::api_publish_package_response(response).map_err(|error| match error {
        ApiError::NotReplacing => Error::HexPublishReplaceRequired { version },
        ApiError::Forbidden => Error::HexPublishAccessDenied {
            name: name.into(),
            version,
        },
        ApiError::Json(_)
        | ApiError::Io(_)
        | ApiError::RateLimited
        | ApiError::InvalidCredentials
        | ApiError::UnexpectedResponse(..)
        | ApiError::InvalidPackageNameFormat(_)
        | ApiError::IncorrectPayloadSignature
        | ApiError::InvalidProtobuf(_)
        | ApiError::InvalidVersionFormat(_)
        | ApiError::NotFound
        | ApiError::InvalidVersionRequirementFormat(_)
        | ApiError::IncorrectChecksum
        | ApiError::OAuthTimeout
        | ApiError::OAuthAccessDenied
        | ApiError::ExpiredToken
        | ApiError::OAuthRefreshTokenRejected
        | ApiError::IncorrectOneTimePassword
        | ApiError::LateDeletion
        | ApiError::LateModification => Error::hex(error),
    })
}

pub async fn add_owner<Http: HttpClient>(
    api_key: &WriteActionCredentials,
    package_name: String,
    new_owner_username_or_email: String,
    level: hexpm::OwnerLevel,
    config: &hexpm::Config,
    http: &Http,
) -> Result<()> {
    tracing::info!(
        "Adding {} as owner of `{}`",
        new_owner_username_or_email,
        package_name
    );
    let request = hexpm::api_add_owner_request(
        &package_name,
        &new_owner_username_or_email,
        level,
        api_key,
        config,
    );
    let response = http.send(request).await?;
    hexpm::api_add_owner_response(response).map_err(Error::hex)
}

pub async fn transfer_owner<Http: HttpClient>(
    api_key: &WriteActionCredentials,
    package_name: String,
    new_owner_username_or_email: String,
    config: &hexpm::Config,
    http: &Http,
) -> Result<()> {
    tracing::info!(
        "Transferring ownership of `{}` to {}",
        package_name,
        new_owner_username_or_email
    );
    let request = hexpm::api_transfer_owner_request(
        &package_name,
        &new_owner_username_or_email,
        api_key,
        config,
    );
    let response = http.send(request).await?;
    hexpm::api_transfer_owner_response(response).map_err(Error::hex)
}

#[derive(Debug, EnumString, VariantNames, ValueEnum, Clone, Copy, PartialEq, Eq)]
#[strum(serialize_all = "lowercase")]
pub enum RetirementReason {
    Other,
    Invalid,
    Security,
    Deprecated,
    Renamed,
}

impl RetirementReason {
    pub fn to_library_enum(&self) -> hexpm::RetirementReason {
        match self {
            RetirementReason::Other => hexpm::RetirementReason::Other,
            RetirementReason::Invalid => hexpm::RetirementReason::Invalid,
            RetirementReason::Security => hexpm::RetirementReason::Security,
            RetirementReason::Deprecated => hexpm::RetirementReason::Deprecated,
            RetirementReason::Renamed => hexpm::RetirementReason::Renamed,
        }
    }
}

pub async fn retire_release<Http: HttpClient>(
    package: &str,
    version: &str,
    reason: RetirementReason,
    message: Option<&str>,
    api_key: &WriteActionCredentials,
    config: &hexpm::Config,
    http: &Http,
) -> Result<()> {
    tracing::info!(package=%package, version=%version, "retiring_hex_release");
    let request = hexpm::api_retire_release_request(
        package,
        version,
        reason.to_library_enum(),
        message,
        api_key,
        config,
    );
    let response = http.send(request).await?;
    hexpm::api_retire_release_response(response).map_err(Error::hex)
}

pub async fn unretire_release<Http: HttpClient>(
    package: &str,
    version: &str,
    api_key: &WriteActionCredentials,
    config: &hexpm::Config,
    http: &Http,
) -> Result<()> {
    tracing::info!(package=%package, version=%version, "retiring_hex_release");
    let request = hexpm::api_unretire_release_request(package, version, api_key, config);
    let response = http.send(request).await?;
    hexpm::api_unretire_release_response(response).map_err(Error::hex)
}

pub async fn remove_api_key<Http: HttpClient>(
    hostname: &str,
    config: &hexpm::Config,
    auth_key: &WriteActionCredentials,
    http: &Http,
) -> Result<()> {
    tracing::info!("Deleting API key from Hex");
    let request = hexpm::api_remove_api_key_request(&key_name(hostname), auth_key, config);
    let response = http.send(request).await?;
    hexpm::api_remove_api_key_response(response).map_err(Error::hex)
}

#[derive(Debug)]
pub struct Downloader {
    fs_reader: DebugIgnore<Box<dyn FileSystemReader>>,
    fs_writer: DebugIgnore<Box<dyn FileSystemWriter>>,
    http: DebugIgnore<Box<dyn HttpClient>>,
    hex_config: hexpm::Config,
    credentials: DebugIgnore<Option<hexpm::Credentials>>,
    paths: ProjectPaths,
}

impl Downloader {
    pub fn new(
        fs_reader: Box<dyn FileSystemReader>,
        fs_writer: Box<dyn FileSystemWriter>,
        http: Box<dyn HttpClient>,
        credentials: Option<hexpm::Credentials>,
        paths: ProjectPaths,
    ) -> Self {
        Self {
            fs_reader: DebugIgnore(fs_reader),
            fs_writer: DebugIgnore(fs_writer),
            http: DebugIgnore(http),
            hex_config: hexpm::Config::new(),
            credentials: DebugIgnore(credentials),
            paths,
        }
    }

    pub async fn ensure_package_downloaded(
        &self,
        package: &ManifestPackage,
    ) -> Result<bool, Error> {
        let outer_checksum = hex_outer_checksum(package);
        let tarball_path = paths::global_package_cache_package_tarball(outer_checksum);
        if self.fs_reader.is_file(&tarball_path) {
            tracing::info!(
                package = package.name.as_str(),
                version = %package.version,
                "package_in_cache"
            );
            return Ok(false);
        }
        tracing::info!(
            package = package.name.as_str(),
            version = %package.version,
            "downloading_package_to_cache"
        );

        let request = hexpm::repository_get_package_tarball_request(
            &package.name,
            &package.version.to_string(),
            self.credentials.as_ref(),
            &self.hex_config,
        );
        let response = self.http.send(request).await?;

        let tarball = hexpm::repository_get_package_tarball_response(response, &outer_checksum.0)
            .map_err(|error| Error::FailedToDownloadPackageVersionFromHex {
            name: package.name.to_string(),
            version: package.version.to_string(),
            error: error.summarise(),
        })?;
        self.fs_writer.write_bytes(&tarball_path, &tarball)?;
        Ok(true)
    }

    pub async fn ensure_package_in_build_directory(
        &self,
        package: &ManifestPackage,
    ) -> Result<bool> {
        let _ = self.ensure_package_downloaded(package).await?;
        self.extract_package_from_cache(package)
    }

    pub fn extract_package_from_cache(&self, package: &ManifestPackage) -> Result<bool> {
        let contents_path = Utf8Path::new("contents.tar.gz");
        let destination = self.paths.build_packages_package(&package.name);
        let outer_checksum = hex_outer_checksum(package);

        // If the directory already exists then there's nothing for us to do
        if self.fs_reader.is_directory(&destination) {
            tracing::info!(
                package = package.name.as_str(),
                "Package already in build directory"
            );
            return Ok(false);
        }

        tracing::info!(package = package.name.as_str(), "writing_package_to_target");
        let tarball = paths::global_package_cache_package_tarball(outer_checksum);
        let reader = self.fs_reader.reader(&tarball)?;

        // Find the source code from within the outer tarball
        let Some((reader, _info)) = seek_to_tar_entry(reader, contents_path)? else {
            return Err(Error::ExpandTar {
                error: "Unable to locate Hex package contents.tar.gz".into(),
            });
        };

        // Expand this inner source code and write to the file system
        let mut archive = tar::Archive::new(GzDecoder::new(reader));
        let result = archive.unpack(&destination).map_err(|error| Error::FileIo {
            action: FileIoAction::WriteTo,
            kind: FileKind::Directory,
            path: destination.clone(),
            cause: FileIoCause::std_io(error),
        });

        // If we failed to expand the tarball remove any source code
        // that was partially written so that we don't mistakenly think
        // the operation succeeded next time we run.
        match result {
            Ok(()) => Ok(true),
            Err(err) => {
                self.fs_writer.delete_directory(&destination)?;
                Err(err)
            }
        }
    }

    /// Read the release's OTP application name and build tools from the
    /// metadata.config in its tarball, downloading it to the cache first if
    /// needed.
    pub async fn read_release_meta(&self, package: &ManifestPackage) -> Result<ReleaseMeta> {
        let _ = self.ensure_package_downloaded(package).await?;

        let outer_checksum = hex_outer_checksum(package);
        let tarball = paths::global_package_cache_package_tarball(outer_checksum);
        let reader = self.fs_reader.reader(&tarball)?;

        self.read_metadata_config(reader)
            .and_then(|config| release_meta_from_config(&config))
            .map_err(|error| Error::ReadPackageMetadata {
                package: package.name.clone(),
                version: package.version.clone(),
                error: error.to_string(),
            })
    }

    fn read_metadata_config(&self, reader: FileReader) -> Result<Vec<u8>, ReleaseMetaError> {
        let Some((mut file, info)) = seek_to_tar_entry(reader, Utf8Path::new("metadata.config"))
            .map_err(|error| ReleaseMetaError::Tar(error.summarise().into()))?
        else {
            return Err(ReleaseMetaError::MissingMetadata);
        };

        // Same limit as hex_core's MAX_METADATA_SIZE.
        const MAX_METADATA_SIZE: u64 = 1024 * 1024;
        if info.size_in_bytes > MAX_METADATA_SIZE {
            return Err(ReleaseMetaError::MetadataTooLarge);
        }

        let mut config = vec![0; info.size_in_bytes as usize];
        file.read_exact(&mut config)?;
        Ok(config)
    }

    pub async fn download_hex_packages<'a, Packages: Iterator<Item = &'a ManifestPackage>>(
        &self,
        packages: Packages,
        project_name: &str,
    ) -> Result<()> {
        let futures = packages
            .filter(|package| project_name != package.name)
            .map(|package| self.ensure_package_in_build_directory(package));

        // Run the futures to download the packages concurrently
        let results = future::join_all(futures).await;

        // Count the number of packages downloaded while checking for errors
        for result in results {
            let _ = result?;
        }
        Ok(())
    }
}

#[derive(Debug, Clone, Copy)]
pub struct TarEntryInformation {
    reader_position: u64,
    size_in_bytes: u64,
}

fn seek_to_tar_entry<'a>(
    reader: FileReader,
    target: &Utf8Path,
) -> Result<Option<(FileReader, TarEntryInformation)>> {
    let mut archive = tar::Archive::new(reader);

    let mut found = None;

    for entry in archive.entries_with_seek().map_err(Error::expand_tar)? {
        let file = entry.map_err(Error::expand_tar)?;
        let path = file.header().path().map_err(Error::expand_tar)?;

        // If this entry is for a different path then continue to the next entry.
        if path.as_ref() != target {
            continue;
        }

        // If there are multiple entries for this path then we cannot safely use
        // any of them as there is no way to know which one is correct to use.
        // Multiple entries implies a bug or malicious action in construction of
        // the tarball.
        if found.is_some() {
            return Err(Error::DuplicateEntryInTar {
                path: target.to_path_buf(),
            });
        }

        found = Some(TarEntryInformation {
            reader_position: file.raw_file_position(),
            size_in_bytes: file.size(),
        });
    }

    match found {
        Some(info) => {
            let mut reader = archive.into_inner();
            reader.seek_from_start(info.reader_position)?;
            Ok(Some((reader, info)))
        }
        None => Ok(None),
    }
}

fn hex_outer_checksum(package: &ManifestPackage) -> &Base16Checksum {
    match &package.source {
        ManifestPackageSource::Hex { outer_checksum } => outer_checksum,
        ManifestPackageSource::Git { .. } | ManifestPackageSource::Local { .. } => {
            panic!("Attempt to download non-hex package from hex")
        }
    }
}

pub async fn publish_documentation<Http: HttpClient>(
    name: &str,
    version: &Version,
    archive: Vec<u8>,
    api_key: &WriteActionCredentials,
    config: &hexpm::Config,
    http: &Http,
) -> Result<()> {
    tracing::info!("publishing_documentation");
    let request =
        hexpm::api_publish_docs_request(name, &version.to_string(), archive, api_key, config)
            .map_err(Error::hex)?;
    let response = http.send(request).await?;
    hexpm::api_publish_docs_response(response).map_err(Error::hex)
}

/// Build metadata read from a Hex package tarball's metadata.config
#[derive(Debug, PartialEq, Eq)]
pub struct ReleaseMeta {
    pub app: EcoString,
    pub build_tools: Vec<EcoString>,
}

const BUILD_TOOL_FILES: [(&str, &str); 3] = [
    ("mix.exs", "mix"),
    ("rebar.config", "rebar3"),
    ("rebar", "rebar3"),
];

#[derive(Debug, PartialEq, Eq)]
enum ReleaseMetaError {
    Tar(String),
    MissingMetadata,
    MetadataTooLarge,
    Parse(erlang_consult::Error),
    InvalidApp,
    InvalidBuildTools,
}

impl std::fmt::Display for ReleaseMetaError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Self::Tar(error) => f.write_str(error),
            Self::MissingMetadata => f.write_str("Unable to locate Hex package metadata.config"),
            Self::MetadataTooLarge => f.write_str("Hex package metadata.config is too large"),
            Self::Parse(error) => {
                let message = match error.kind {
                    erlang_consult::ErrorKind::UnexpectedEnd => "unexpected end of input",
                    erlang_consult::ErrorKind::UnexpectedSyntax => "unexpected syntax",
                    erlang_consult::ErrorKind::NestingLimit => "nesting limit exceeded",
                };
                write!(
                    f,
                    "Unable to parse Hex package metadata.config: {message} at byte {}",
                    error.offset
                )
            }
            Self::InvalidApp => {
                f.write_str("Hex package metadata.config has a missing or invalid app")
            }
            Self::InvalidBuildTools => {
                f.write_str("Hex package metadata.config has invalid build_tools")
            }
        }
    }
}

impl From<erlang_consult::Error> for ReleaseMetaError {
    fn from(error: erlang_consult::Error) -> Self {
        Self::Parse(error)
    }
}

impl From<std::io::Error> for ReleaseMetaError {
    fn from(error: std::io::Error) -> Self {
        Self::Tar(error.to_string())
    }
}

fn release_meta_from_config(config: &[u8]) -> Result<ReleaseMeta, ReleaseMetaError> {
    let terms = erlang_consult::read_all(config)?;

    let mut app = None;
    let mut build_tools = None;
    let mut files = None;
    for term in &terms {
        let Term::Tuple(pair) = term else { continue };
        let [key, value] = pair.as_slice() else {
            continue;
        };
        match binary_text(key) {
            Some("app") => app = binary_text(value).map(EcoString::from),
            Some("build_tools") => build_tools = Some(value),
            Some("files") => files = Some(value),
            _ => {}
        }
    }

    let app = app
        .filter(|app| config::is_valid_package_name(app))
        .ok_or(ReleaseMetaError::InvalidApp)?;

    let build_tools = match (build_tools, files) {
        (Some(Term::List(tools)), _) => tools
            .iter()
            .map(|tool| binary_text(tool).map(EcoString::from))
            .collect::<Option<Vec<_>>>()
            .ok_or(ReleaseMetaError::InvalidBuildTools)?
            .into_iter()
            .unique()
            .collect(),
        (_, Some(Term::List(files))) => guess_build_tools(files),
        // We can also have no build tools
        _ => vec![],
    };

    Ok(ReleaseMeta { app, build_tools })
}

fn binary_text(term: &Term) -> Option<&str> {
    match term {
        Term::Binary(bytes) => std::str::from_utf8(bytes).ok(),
        Term::Atom(_) | Term::Tuple(_) | Term::List(_) | Term::Map(_) | Term::Integer(_) => None,
    }
}

/// Some old hex packages don't have build tools specified so we guess build
/// tools from a release's top-level files the way Hex does.
fn guess_build_tools(files: &[Term]) -> Vec<EcoString> {
    BUILD_TOOL_FILES
        .iter()
        .filter(|(file, _)| files.iter().any(|name| binary_text(name) == Some(*file)))
        .map(|(_, tool)| *tool)
        .sorted()
        .dedup()
        .map(EcoString::from)
        .collect()
}
