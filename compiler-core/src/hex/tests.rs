// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::*;
use crate::io::memory::InMemoryFileSystem;
use camino::Utf8PathBuf;
use std::sync::{
    Arc, Mutex,
    atomic::{AtomicUsize, Ordering},
};

struct Untar;

impl TarUnpacker for Untar {
    fn io_result_entries<'a>(
        &self,
        archive: &'a mut Archive<WrappedReader>,
    ) -> std::io::Result<tar::Entries<'a, WrappedReader>> {
        archive.entries()
    }

    fn io_result_unpack(
        &self,
        _path: &Utf8Path,
        _archive: Archive<GzDecoder<tar::Entry<'_, WrappedReader>>>,
    ) -> std::io::Result<()> {
        unreachable!("these tests never unpack a package")
    }
}

#[derive(Clone)]
struct TarballHttpClient {
    tarball: Vec<u8>,
    downloads: Arc<AtomicUsize>,
    last_authorization: Arc<Mutex<Option<String>>>,
}

impl TarballHttpClient {
    fn new(tarball: Vec<u8>) -> Self {
        Self {
            tarball,
            downloads: Arc::new(AtomicUsize::new(0)),
            last_authorization: Arc::new(Mutex::new(None)),
        }
    }

    fn downloads(&self) -> usize {
        self.downloads.load(Ordering::SeqCst)
    }

    fn last_authorization(&self) -> Option<String> {
        self.last_authorization.lock().unwrap().clone()
    }
}

#[async_trait::async_trait]
impl HttpClient for TarballHttpClient {
    async fn send(
        &self,
        request: http::Request<Vec<u8>>,
    ) -> Result<http::Response<Vec<u8>>, Error> {
        let authorization = request
            .headers()
            .get("authorization")
            .map(|value| value.to_str().unwrap().to_string());
        *self.last_authorization.lock().unwrap() = authorization;
        let _ = self.downloads.fetch_add(1, Ordering::SeqCst);
        Ok(http::Response::builder()
            .status(200)
            .body(self.tarball.clone())
            .unwrap())
    }
}

fn tarball(entries: &[(&str, &[u8])]) -> Vec<u8> {
    let mut builder = tar::Builder::new(Vec::new());
    for (path, contents) in entries {
        let mut header = tar::Header::new_gnu();
        header.set_size(contents.len() as u64);
        header.set_mode(0o644);
        builder.append_data(&mut header, path, *contents).unwrap();
    }
    builder.into_inner().unwrap()
}

fn checksum(sha256: &str) -> Base16Checksum {
    Base16Checksum(base16::decode(sha256).unwrap())
}

fn release(outer_checksum: Base16Checksum) -> ManifestPackage {
    ManifestPackage {
        name: "wibble".into(),
        version: Version::new(1, 0, 0),
        build_tools: vec![],
        otp_app: None,
        requirements: vec![],
        source: ManifestPackageSource::Hex { outer_checksum },
    }
}

fn downloader(
    fs: &InMemoryFileSystem,
    http: TarballHttpClient,
    credentials: Option<hexpm::Credentials>,
) -> Downloader {
    Downloader::new(
        Box::new(fs.clone()),
        Box::new(fs.clone()),
        Box::new(http),
        Box::new(Untar),
        credentials,
        ProjectPaths::new(Utf8PathBuf::from("/project")),
    )
}

fn cache_tarball(fs: &InMemoryFileSystem, tarball: &[u8]) -> ManifestPackage {
    let outer_checksum = Base16Checksum(vec![1]);
    fs.write_bytes(
        &paths::global_package_cache_package_tarball(&outer_checksum),
        tarball,
    )
    .unwrap();
    release(outer_checksum)
}

fn rebar3_meta() -> ReleaseMeta {
    ReleaseMeta {
        app: "wibble_app".into(),
        build_tools: vec!["rebar3".into()],
    }
}

const METADATA: &[u8] = br#"{<<"app">>,<<"wibble_app">>}.
{<<"build_tools">>,[<<"rebar3">>]}.
"#;

const METADATA_TARBALL_SHA256: &str =
    "CA60E38E6E4F85698A3A9B30049CC33EDDA7C18F2412CCA9F5813B9E6D51E66A";

#[test]
fn release_meta_from_gleam_config() {
    let config = br#"{<<"name">>, <<"wibble"/utf8>>}.
{<<"app">>, <<"wibble"/utf8>>}.
{<<"build_tools">>, [<<"gleam"/utf8>>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec!["gleam".into()],
        })
    );
}

#[test]
fn release_meta_from_mix_config() {
    let config = br#"{<<"app">>,<<"wibble">>}.
{<<"build_tools">>,[<<"mix">>,<<"rebar3">>,<<"mix">>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec!["mix".into(), "rebar3".into()],
        })
    );
}

#[test]
fn release_meta_guesses_build_tools_from_files() {
    let config = br#"{<<"app">>,<<"wibble">>}.
{<<"files">>,[<<"src/mix.exs">>,<<"rebar.config">>,<<"Makefile">>,<<"mix.exs">>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec!["mix".into(), "rebar3".into()],
        })
    );
}

#[test]
fn release_meta_guesses_build_tools_when_not_a_list() {
    let config = br#"{<<"app">>,<<"wibble">>}.
{<<"build_tools">>,<<"mix">>}.
{<<"files">>,[<<"rebar.config">>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec!["rebar3".into()],
        })
    );
}

#[test]
fn release_meta_rejects_invalid_app() {
    let config = br#"{<<"app">>,<<"../wibble">>}.
{<<"build_tools">>,[<<"mix">>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Err(ReleaseMetaError::InvalidApp)
    );
}

#[test]
fn release_meta_rejects_missing_app() {
    let config = br#"{<<"build_tools">>,[<<"mix">>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Err(ReleaseMetaError::InvalidApp)
    );
}

#[test]
fn release_meta_defaults_missing_build_tools_and_files_to_empty() {
    let config = br#"{<<"app">>,<<"wibble">>}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec![],
        })
    );
}

#[test]
fn release_meta_rejects_non_text_build_tool() {
    let config = br#"{<<"app">>,<<"wibble">>}.
{<<"build_tools">>,[mix]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Err(ReleaseMetaError::InvalidBuildTools)
    );
}

#[test]
fn release_meta_preserves_build_tool_labels() {
    let config = br#"{<<"app">>,<<"wibble">>}.
{<<"build_tools">>,[<<"rebar3">>,<<"erlang.mk">>,<<"tool-name">>]}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec!["rebar3".into(), "erlang.mk".into(), "tool-name".into()],
        })
    );
}

#[test]
fn release_meta_ignores_charlist_keys() {
    let config = br#"{<<"app">>,<<"wibble">>}.
{<<"build_tools">>,[<<"gleam">>]}.
{"build_tools",[<<"rebar3">>]}.
{"app",<<"wobble">>}.
"#;
    assert_eq!(
        release_meta_from_config(config),
        Ok(ReleaseMeta {
            app: "wibble".into(),
            build_tools: vec!["gleam".into()],
        })
    );
}

#[test]
fn read_release_meta_uses_cached_tarball() {
    let fs = InMemoryFileSystem::new();
    let package = cache_tarball(&fs, &tarball(&[("metadata.config", METADATA)]));
    let http = TarballHttpClient::new(vec![]);
    let downloader = downloader(&fs, http.clone(), None);

    let meta = futures::executor::block_on(downloader.read_release_meta(&package));

    assert_eq!(meta, Ok(rebar3_meta()));
    assert_eq!(http.downloads(), 0);
}

#[test]
fn read_release_meta_uses_first_metadata_entry() {
    let decoy = br#"{<<"app">>,<<"wobble_app">>}.
{<<"build_tools">>,[<<"gleam">>]}.
"#;
    let fs = InMemoryFileSystem::new();
    let package = cache_tarball(
        &fs,
        &tarball(&[("metadata.config", METADATA), ("metadata.config", decoy)]),
    );
    let downloader = downloader(&fs, TarballHttpClient::new(vec![]), None);

    let meta = futures::executor::block_on(downloader.read_release_meta(&package));

    assert_eq!(meta, Ok(rebar3_meta()));
}

#[test]
fn read_release_meta_ignores_unreadable_trailing_entry() {
    let mut tarball = tarball(&[("metadata.config", METADATA)]);
    let end_of_archive = tarball.split_off(tarball.len() - 1024);
    tarball.extend([b'x'; 512]);
    tarball.extend(end_of_archive);
    let fs = InMemoryFileSystem::new();
    let package = cache_tarball(&fs, &tarball);
    let downloader = downloader(&fs, TarballHttpClient::new(vec![]), None);

    let meta = futures::executor::block_on(downloader.read_release_meta(&package));

    assert_eq!(meta, Ok(rebar3_meta()));
}

#[test]
fn read_release_meta_reports_missing_metadata() {
    let fs = InMemoryFileSystem::new();
    let package = cache_tarball(&fs, &tarball(&[("VERSION", b"3")]));
    let downloader = downloader(&fs, TarballHttpClient::new(vec![]), None);

    let error = futures::executor::block_on(downloader.read_release_meta(&package)).unwrap_err();
    insta::assert_snapshot!(insta::internals::AutoName, error.pretty_string());
}

#[test]
fn read_release_meta_rejects_oversized_metadata() {
    let fs = InMemoryFileSystem::new();
    let package = cache_tarball(
        &fs,
        &tarball(&[("metadata.config", &vec![b' '; 1024 * 1024 + 1])]),
    );
    let downloader = downloader(&fs, TarballHttpClient::new(vec![]), None);

    let error = futures::executor::block_on(downloader.read_release_meta(&package)).unwrap_err();
    insta::assert_snapshot!(insta::internals::AutoName, error.pretty_string());
}

#[test]
fn read_release_meta_authenticates_with_api_key() {
    let fs = InMemoryFileSystem::new();
    let http = TarballHttpClient::new(tarball(&[("metadata.config", METADATA)]));
    let package = release(checksum(METADATA_TARBALL_SHA256));
    let credentials = hexpm::Credentials::ApiKey("secret-key".into());
    let downloader = downloader(&fs, http.clone(), Some(credentials));

    let meta = futures::executor::block_on(downloader.read_release_meta(&package));

    assert_eq!(meta, Ok(rebar3_meta()));
    assert_eq!(http.downloads(), 1);
    assert_eq!(http.last_authorization().as_deref(), Some("secret-key"));
}

#[test]
fn read_release_meta_is_anonymous_without_api_key() {
    let fs = InMemoryFileSystem::new();
    let http = TarballHttpClient::new(tarball(&[("metadata.config", METADATA)]));
    let package = release(checksum(METADATA_TARBALL_SHA256));
    let downloader = downloader(&fs, http.clone(), None);

    let meta = futures::executor::block_on(downloader.read_release_meta(&package));

    assert_eq!(meta, Ok(rebar3_meta()));
    assert_eq!(http.downloads(), 1);
    assert_eq!(http.last_authorization(), None);
}
