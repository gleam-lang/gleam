// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

mod proto;

#[cfg(test)]
mod tests;

pub mod version;

use crate::proto::{signed::Signed, versions::Versions};
use bytes::buf::Buf;
use clap::ValueEnum;
use ecow::EcoString;
use flate2::read::GzDecoder;
use http::{Method, StatusCode};
use prost::Message;
use regex::Regex;
use ring::digest::{SHA256, digest};
use serde::{Deserialize, Serialize};
use serde_json::json;
use std::sync::OnceLock;
use std::time::{Duration, Instant};
use std::{
    collections::HashMap,
    convert::{TryFrom, TryInto},
    io::Read,
};
use version::{Range, Version};
use x509_parser::prelude::FromDer;

#[derive(Debug, Clone)]
pub struct Config {
    /// Defaults to https://hex.pm/api/
    pub api_base: http::Uri,
    /// Defaults to https://repo.hex.pm/
    pub repository_base: http::Uri,
    /// Defaults to `hexdocs.pm`
    pub documentation_url: String,
}

impl Config {
    pub fn new() -> Self {
        Self {
            api_base: http::Uri::from_static("https://hex.pm/api/"),
            repository_base: http::Uri::from_static("https://repo.hex.pm/"),
            documentation_url: "hexdocs.pm".into(),
        }
    }

    fn api_request(&self, method: http::Method, path_suffix: &str) -> RequestBuilder {
        RequestBuilder {
            builder: make_request(self.api_base.clone(), method, path_suffix)
                .header("content-type", "application/json")
                .header("accept", "application/json"),
        }
    }

    fn repository_request(
        &self,
        method: http::Method,
        path_suffix: &str,
        credentials: Option<&Credentials>,
    ) -> http::request::Builder {
        RequestBuilder {
            builder: make_request(self.repository_base.clone(), method, path_suffix),
        }
        .read_credentials(credentials)
    }

    fn hexdocs_request(
        &self,
        method: http::Method,
        package: &str,
        path_suffix: &str,
        credentials: Option<&Credentials>,
    ) -> http::request::Builder {
        RequestBuilder {
            builder: make_request(
                http::Uri::try_from(format!(
                    "https://{}.{}",
                    package.replace("_", "-"),
                    self.documentation_url
                ))
                .expect("Url is valid"),
                method,
                path_suffix,
            ),
        }
        .read_credentials(credentials)
    }
}

impl Default for Config {
    fn default() -> Self {
        Self::new()
    }
}

struct RequestBuilder {
    builder: http::request::Builder,
}

impl RequestBuilder {
    pub fn read_credentials(self, credentials: Option<&Credentials>) -> http::request::Builder {
        let mut builder = self.builder;
        match credentials {
            Some(Credentials::OAuthAccessToken(token)) => {
                builder = builder.header("authorization", format!("Bearer {token}"));
            }
            Some(Credentials::ApiKey(key)) => {
                builder = builder.header("authorization", key.to_string());
            }
            None => (),
        }
        builder
    }

    pub fn write_credentials(self, credentials: &WriteActionCredentials) -> http::request::Builder {
        let mut builder = self.builder;
        match credentials {
            WriteActionCredentials::OAuthAccessToken {
                access_token,
                one_time_password,
            } => {
                builder = builder.header("authorization", format!("Bearer {access_token}"));
                builder = builder.header("x-hex-otp", one_time_password.to_string());
            }
            WriteActionCredentials::WorkloadIdentity(authorization) => {
                builder = builder.header("authorization", authorization);
            }
            WriteActionCredentials::ApiKey(key) => {
                builder = builder.header("authorization", key.to_string());
            }
        }
        builder
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Credentials {
    // Short lived credential from OAuth
    OAuthAccessToken(EcoString),
    // Long lived API key
    ApiKey(EcoString),
}

#[derive(Debug, Clone)]
pub enum WriteActionCredentials {
    // A user session requires a one-time password for write actions.
    OAuthAccessToken {
        access_token: EcoString,
        one_time_password: EcoString,
    },
    // A package-scoped bearer token for publishing a release and its docs.
    WorkloadIdentity(http::HeaderValue),
    // Long lived API key
    ApiKey(EcoString),
}

fn make_request(
    base: http::Uri,
    method: http::Method,
    path_suffix: &str,
) -> http::request::Builder {
    let mut parts = base.into_parts();
    parts.path_and_query = Some(
        match parts.path_and_query {
            Some(path_and_query) => {
                let mut path = path_and_query.path().to_owned();
                if !path.ends_with('/') {
                    path.push('/');
                }
                path += path_suffix;

                // Drop query parameters
                path.try_into()
            }
            None => path_suffix.try_into(),
        }
        .expect("api_uri path"),
    );
    let uri = http::Uri::from_parts(parts).expect("api_uri building");
    http::Request::builder()
        .method(method)
        .uri(uri)
        .header("user-agent", USER_AGENT)
}

/// Create a request that deletes an Hex API key.
///
/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.user.ex#L291
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/key.ex#L15
pub fn api_remove_api_key_request(
    name_of_key_to_delete: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let path = format!("keys/{name_of_key_to_delete}");
    config
        .api_request(Method::DELETE, &path)
        .write_credentials(credentials)
        .body(vec![])
        .expect("remove_api_key_request request")
}

/// Parses a request that deleted a Hex API key.
pub fn api_remove_api_key_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();

    match parts.status {
        // Key was removed
        StatusCode::NO_CONTENT | StatusCode::OK => Ok(()),
        // Key has already been removed
        StatusCode::NOT_FOUND => Ok(()),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

fn unauthorised_response(headers: &http::HeaderMap) -> ApiError {
    let authenticate_header = headers
        .get("www-authenticate")
        .and_then(|header| header.to_str().ok())
        .unwrap_or_default();

    if authenticate_header.starts_with("Bearer realm=\"hex\", error=\"invalid_totp\"") {
        return ApiError::IncorrectOneTimePassword;
    }

    ApiError::InvalidCredentials
}

/// Retire an existing package release from Hex.
///
/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.retire.ex#L75
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/release.ex#L28
pub fn api_retire_release_request(
    package: &str,
    version: &str,
    reason: RetirementReason,
    message: Option<&str>,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = json!({
        "reason": reason.to_str(),
        "message": message,
    });
    let path = format!("packages/{package}/releases/{version}/retire");
    config
        .api_request(Method::POST, &path)
        .write_credentials(credentials)
        .body(body.to_string().into_bytes())
        .expect("retire_release_request request")
}

/// Parses a request that retired a release.
pub fn api_retire_release_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT | StatusCode::OK => Ok(()),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// Un-retire an existing retired package release from Hex.
///
/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.retire.ex#L89
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/release.ex#L35
pub fn api_unretire_release_request(
    package: &str,
    version: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let path = format!("packages/{package}/releases/{version}/retire");
    config
        .api_request(Method::DELETE, &path)
        .write_credentials(credentials)
        .body(vec![])
        .expect("unretire_release_request request")
}

/// Parses a request that un-retired a package version.
pub fn api_unretire_release_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT | StatusCode::OK => Ok(()),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// Create a request that get the names and versions of all of the packages on
/// the package registry.
///
/// https://github.com/hexpm/specifications/blob/main/registry-v2.md
pub fn repository_v2_get_versions_request(
    credentials: Option<&Credentials>,
    config: &Config,
) -> http::Request<Vec<u8>> {
    config
        .repository_request(Method::GET, "versions", credentials)
        .header("accept", "application/json")
        .body(vec![])
        .expect("get_repository_versions_request request")
}

/// Parse a request that gets the names and versions of all of the packages on
/// the package registry.
pub fn repository_v2_get_versions_response(
    response: http::Response<Vec<u8>>,
    public_key: &[u8],
) -> Result<HashMap<String, Vec<Version>>, ApiError> {
    let (parts, body) = response.into_parts();

    match parts.status {
        StatusCode::OK => (),
        status => return Err(ApiError::unexpected_response(status, body)),
    };

    let mut decoder = GzDecoder::new(body.reader());
    let mut body = Vec::new();
    decoder.read_to_end(&mut body).map_err(ApiError::Io)?;

    repository_v2_get_versions_body(&body, public_key)
}

/// Parse a signed binary message containing all of the packages on the package registry.
pub fn repository_v2_get_versions_body(
    protobuf_bytes: &Vec<u8>,
    public_key: &[u8],
) -> Result<HashMap<String, Vec<Version>>, ApiError> {
    let signed = Signed::decode(protobuf_bytes.as_slice()).map_err(ApiError::InvalidProtobuf)?;

    let payload =
        verify_payload(signed, public_key).map_err(|_| ApiError::IncorrectPayloadSignature)?;

    let versions = Versions::decode(payload.as_slice())
        .map_err(ApiError::InvalidProtobuf)?
        .packages
        .into_iter()
        .map(|package| {
            let parse_version = |version: &str| {
                let error = |_| ApiError::InvalidVersionFormat(version.to_string());
                Version::parse(version).map_err(error)
            };
            let versions = package
                .versions
                .iter()
                .map(|version| parse_version(version.as_str()))
                .collect::<Result<Vec<Version>, ApiError>>()?;
            Ok((package.name, versions))
        })
        .collect::<Result<HashMap<_, _>, ApiError>>()?;

    Ok(versions)
}

/// Create a request to get the information for a package in the repository.
///
/// https://github.com/hexpm/specifications/blob/main/registry-v2.md
///
pub fn repository_v2_get_package_request(
    name: &str,
    credentials: Option<&Credentials>,
    config: &Config,
) -> http::Request<Vec<u8>> {
    config
        .repository_request(Method::GET, &format!("packages/{name}"), credentials)
        .header("accept", "application/json")
        .body(vec![])
        .expect("get_package_request request")
}

/// Parse a response to get the information for a package in the repository.
///
pub fn repository_v2_get_package_response(
    response: http::Response<Vec<u8>>,
    public_key: &[u8],
) -> Result<Package, ApiError> {
    let (parts, body) = response.into_parts();

    match parts.status {
        StatusCode::OK => (),
        StatusCode::TOO_MANY_REQUESTS => return Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => return Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => return Err(ApiError::NotFound),
        StatusCode::NOT_FOUND => return Err(ApiError::NotFound),
        status => {
            return Err(ApiError::unexpected_response(status, body));
        }
    };

    let mut decoder = GzDecoder::new(body.reader());
    let mut body = Vec::new();
    decoder.read_to_end(&mut body).map_err(ApiError::Io)?;

    repository_v2_package_parse_body(&body, public_key)
}

/// Parse a signed binary message containing the information for a package in the repository.
pub fn repository_v2_package_parse_body(
    protobuf_bytes: &Vec<u8>,
    public_key: &[u8],
) -> Result<Package, ApiError> {
    let signed = Signed::decode(protobuf_bytes.as_slice()).map_err(ApiError::InvalidProtobuf)?;

    let payload =
        verify_payload(signed, public_key).map_err(|_| ApiError::IncorrectPayloadSignature)?;

    let package =
        proto::package::Package::decode(payload.as_slice()).map_err(ApiError::InvalidProtobuf)?;
    let proto::package::Package {
        name,
        repository,
        advisories: proto_advisories,
        releases: proto_releases,
    } = package;

    let advisories = proto_advisories
        .into_iter()
        .map(proto_to_security_advisory)
        .collect::<Result<Vec<_>, _>>()?;
    let releases = proto_releases
        .into_iter()
        .map(|release| proto_to_release(release, &advisories))
        .collect::<Result<Vec<_>, _>>()?;
    let package = Package {
        name,
        repository,
        advisories,
        releases,
    };

    Ok(package)
}

/// Create a request to download a version of a package as a tarball
pub fn repository_get_package_tarball_request(
    name: &str,
    version: &str,
    credentials: Option<&Credentials>,
    config: &Config,
) -> http::Request<Vec<u8>> {
    config
        .repository_request(
            Method::GET,
            &format!("tarballs/{name}-{version}.tar"),
            credentials,
        )
        .header("accept", "application/x-tar")
        .body(vec![])
        .expect("get_package_tarball_request request")
}

/// Parse a response to download a version of a package as a tarball
///
pub fn repository_get_package_tarball_response(
    response: http::Response<Vec<u8>>,
    checksum: &[u8],
) -> Result<Vec<u8>, ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::OK => (),
        StatusCode::TOO_MANY_REQUESTS => return Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => return Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => return Err(ApiError::NotFound),
        StatusCode::NOT_FOUND => return Err(ApiError::NotFound),
        status => {
            return Err(ApiError::unexpected_response(status, body));
        }
    };

    verify_tarball_checksum(&body, checksum)?;
    Ok(body)
}

pub fn repository_get_package_interface_request(
    name: &str,
    version: &str,
    credentials: Option<&Credentials>,
    config: &Config,
) -> http::Request<Vec<u8>> {
    config
        .hexdocs_request(
            Method::GET,
            name,
            &format!("{version}/package-interface.json"),
            credentials,
        )
        .header("accept", "application/json")
        .body(vec![])
        .expect("repository_get_package_interface_request request")
}

pub fn repository_get_package_interface_response(
    response: http::Response<Vec<u8>>,
) -> Result<String, ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::OK => (),
        StatusCode::FORBIDDEN => return Err(ApiError::NotFound),
        StatusCode::NOT_FOUND => return Err(ApiError::NotFound),
        status => {
            return Err(ApiError::unexpected_response(status, body));
        }
    };
    Ok(String::try_from(body).expect("valid UTF-8 from Hex"))
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.publish.ex#L384
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/release_docs.ex#L19
pub fn api_remove_docs_request(
    package_name: &str,
    version: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> Result<http::Request<Vec<u8>>, ApiError> {
    validate_package_and_version(package_name, version)?;
    let path = format!("packages/{package_name}/releases/{version}/docs");
    Ok(config
        .api_request(Method::DELETE, &path)
        .write_credentials(credentials)
        .body(vec![])
        .expect("remove_docs_request request"))
}

pub fn api_remove_docs_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT => Ok(()),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.publish.ex#L429
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/release_docs.ex#L11
pub fn api_publish_docs_request(
    package_name: &str,
    version: &str,
    gzipped_tarball: Vec<u8>,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> Result<http::Request<Vec<u8>>, ApiError> {
    validate_package_and_version(package_name, version)?;
    let path = format!("packages/{package_name}/releases/{version}/docs");
    let mut builder = config
        .api_request(Method::POST, &path)
        .write_credentials(credentials);
    let headers = builder.headers_mut().expect("headers");
    headers.insert("content-encoding", "x-gzip".parse().unwrap());
    headers.insert("content-type", "application/x-tar".parse().unwrap());
    Ok(builder
        .body(gzipped_tarball)
        .expect("publish_docs_request request"))
}

#[derive(Debug, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum StagedKind {
    Release,
    Docs,
}

#[derive(Debug, Deserialize)]
pub struct StagedRelease {
    pub kind: StagedKind,
    pub html_url: String,
    pub expires_at: String,
    pub checksum: String,
    pub approval_checksum: String,
}

#[derive(Debug, Deserialize, PartialEq, Eq)]
#[serde(rename_all = "lowercase")]
pub enum ApprovalStatus {
    Staged,
    Approved,
    Rejected,
    Expired,
}

// Direct and staged uploads both return 201. A direct docs upload has no body.
fn publish_response(status: StatusCode, body: &[u8]) -> Result<Option<StagedRelease>, ApiError> {
    if body.is_empty() {
        return Ok(None);
    }
    let invalid = || ApiError::UnexpectedResponse(status, "Invalid publish response".into());
    let data: serde_json::Map<String, serde_json::Value> =
        serde_json::from_slice(body).map_err(|_| invalid())?;
    match data.get("status") {
        None => Ok(None),
        Some(value) if value == "staged" => {
            let staged: StagedRelease =
                serde_json::from_value(data.into()).map_err(|_| invalid())?;
            if !staged
                .html_url
                .starts_with("https://hex.pm/dashboard/staged-releases/")
                || !staged.html_url.bytes().all(|b| b.is_ascii_graphic())
                || staged.expires_at.is_empty()
                || !staged.expires_at.bytes().all(|b| b.is_ascii_graphic())
                || staged.checksum.is_empty()
                || staged.approval_checksum.is_empty()
            {
                return Err(invalid());
            }
            Ok(Some(staged))
        }
        Some(_) => Err(invalid()),
    }
}

impl StagedRelease {
    pub fn status_request(
        &self,
        package: &str,
        version: &str,
        credentials: &WriteActionCredentials,
        config: &Config,
    ) -> Result<http::Request<Vec<u8>>, ApiError> {
        // Construct the path on the configured API, never send credentials
        // to a URL supplied by the upload response.
        validate_package_and_version(package, version)?;
        let suffix = match self.kind {
            StagedKind::Release => "staged",
            StagedKind::Docs => "docs/staged",
        };
        let path = format!("packages/{package}/releases/{version}/{suffix}");
        let mut request = config
            .api_request(Method::GET, &path)
            .write_credentials(credentials)
            .body(vec![])
            .expect("staged release status request");
        request.headers_mut().remove("x-hex-otp");
        Ok(request)
    }

    pub fn status_response(
        &self,
        response: http::Response<Vec<u8>>,
    ) -> Result<ApprovalStatus, ApiError> {
        #[derive(Deserialize)]
        struct Status {
            status: ApprovalStatus,
            approval_checksum: String,
        }

        let status = response.status();
        let invalid = || {
            ApiError::UnexpectedResponse(status, "Could not read the staged release status".into())
        };
        if status != StatusCode::OK {
            return Err(invalid());
        }
        let data: Status = serde_json::from_slice(response.body()).map_err(|_| invalid())?;
        if data.approval_checksum != self.approval_checksum {
            return Err(ApiError::UnexpectedResponse(
                status,
                "Staged release changed while waiting for approval".into(),
            ));
        }
        Ok(data.status)
    }
}

pub fn api_publish_docs_response(
    response: http::Response<Vec<u8>>,
) -> Result<Option<StagedRelease>, ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::CREATED => publish_response(parts.status, &body),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.publish.ex#L512
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/release.ex#L13
pub fn api_publish_package_request(
    release_tarball: Vec<u8>,
    credentials: &WriteActionCredentials,
    config: &Config,
    replace: bool,
) -> http::Request<Vec<u8>> {
    let path = format!("publish?replace={replace}");
    let mut builder = config
        .api_request(Method::POST, &path)
        .write_credentials(credentials);
    builder
        .headers_mut()
        .expect("headers")
        .insert("content-type", "application/x-tar".parse().unwrap());
    builder
        .body(release_tarball)
        .expect("publish_package_request request")
}

pub fn api_publish_package_response(
    response: http::Response<Vec<u8>>,
) -> Result<Option<StagedRelease>, ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::OK | StatusCode::CREATED => publish_response(parts.status, &body),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        StatusCode::UNPROCESSABLE_ENTITY => {
            let body = String::from_utf8_lossy(&body);
            if body.contains("--replace") {
                Err(ApiError::NotReplacing)
            } else if body.contains("can only modify a release up to one hour after publication") {
                Err(ApiError::LateModification)
            } else {
                Err(ApiError::UnexpectedResponse(
                    StatusCode::UNPROCESSABLE_ENTITY,
                    body.to_string(),
                ))
            }
        }
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.publish.ex#L371
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/release.ex#L21
pub fn api_revert_release_request(
    package_name: &str,
    version: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> Result<http::Request<Vec<u8>>, ApiError> {
    validate_package_and_version(package_name, version)?;
    let path = format!("packages/{package_name}/releases/{version}");
    Ok(config
        .api_request(Method::DELETE, &path)
        .write_credentials(credentials)
        .body(vec![])
        .expect("publish_package_request request"))
}

pub fn api_revert_release_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT => Ok(()),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        StatusCode::UNPROCESSABLE_ENTITY if is_late_deletion(&body) => Err(ApiError::LateDeletion),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

fn is_late_deletion(body: &[u8]) -> bool {
    String::from_utf8_lossy(body)
        .contains("can only delete a release up to one hour after publication")
}

/// See: https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.owner.ex#L47
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, ValueEnum)]
pub enum OwnerLevel {
    /// Has every package permission EXCEPT the ability to change who owns the package
    Maintainer,
    /// Has every package permission including the ability to change who owns the package
    Full,
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.owner.ex#L107
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/package.ex#L19
pub fn api_add_owner_request(
    package_name: &str,
    owner: &str,
    level: OwnerLevel,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = json!({
        "level": owner_level_to_json_string(level),
        "transfer": false,
    });
    let path = format!("packages/{package_name}/owners/{owner}");
    config
        .api_request(Method::PUT, &path)
        .write_credentials(credentials)
        .body(body.to_string().into_bytes())
        .expect("add_owner_request request")
}

/// Turns an `OwnerLevel` into a string that can be used with the json payload
/// of requests to the Hex API expecting an owner level.
fn owner_level_to_json_string(level: OwnerLevel) -> &'static str {
    match level {
        OwnerLevel::Maintainer => "maintainer",
        OwnerLevel::Full => "full",
    }
}

pub fn api_add_owner_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT => Ok(()),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.owner.ex#L125
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/package.ex#L19
pub fn api_transfer_owner_request(
    package_name: &str,
    owner: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = json!({
        "level": owner_level_to_json_string(OwnerLevel::Full),
        "transfer": true,
    });
    let path = format!("packages/{package_name}/owners/{owner}");
    config
        .api_request(Method::PUT, &path)
        .write_credentials(credentials)
        .body(body.to_string().into_bytes())
        .expect("transfer_owner_request request")
}

pub fn api_transfer_owner_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT => Ok(()),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

/// API Docs:
///
/// https://github.com/hexpm/hex/blob/main/lib/mix/tasks/hex.owner.ex#L139
///
/// https://github.com/hexpm/hex/blob/main/lib/hex/api/package.ex#L28
pub fn api_remove_owner_request(
    package_name: &str,
    owner: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let path = format!("packages/{package_name}/owners/{owner}");
    config
        .api_request(Method::DELETE, &path)
        .write_credentials(credentials)
        .body(vec![])
        .expect("remove_owner_request request")
}

pub fn api_remove_owner_response(response: http::Response<Vec<u8>>) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::NO_CONTENT => Ok(()),
        StatusCode::NOT_FOUND => Err(ApiError::NotFound),
        StatusCode::TOO_MANY_REQUESTS => Err(ApiError::RateLimited),
        StatusCode::UNAUTHORIZED => Err(unauthorised_response(&parts.headers)),
        StatusCode::FORBIDDEN => Err(ApiError::Forbidden),
        status => Err(ApiError::unexpected_response(status, body)),
    }
}

#[derive(Debug)]
pub enum ApiError {
    Json(serde_json::Error),
    Io(std::io::Error),
    RateLimited,
    InvalidCredentials,
    UnexpectedResponse(StatusCode, String),
    InvalidPackageNameFormat(String),
    IncorrectPayloadSignature,
    InvalidProtobuf(prost::DecodeError),
    InvalidVersionFormat(String),
    NotFound,
    InvalidVersionRequirementFormat(String),
    IncorrectChecksum,
    Forbidden,
    NotReplacing,
    LateModification,
    LateDeletion,
    OAuthTimeout,
    OAuthAccessDenied,
    ExpiredToken,
    OAuthRefreshTokenRejected,
    IncorrectOneTimePassword,
}

impl ApiError {
    fn unexpected_response(status: StatusCode, body: Vec<u8>) -> Self {
        ApiError::UnexpectedResponse(status, String::from_utf8_lossy(&body).to_string())
    }

    /// Returns `true` if the api error is [`NotFound`].
    ///
    /// [`NotFound`]: ApiError::NotFound
    pub fn is_not_found(&self) -> bool {
        matches!(self, Self::NotFound)
    }

    pub fn is_invalid_protobuf(&self) -> bool {
        matches!(self, Self::InvalidProtobuf(_))
    }

    pub fn summarise(&self) -> String {
        match self {
            ApiError::Json(error) => error.to_string(),
            ApiError::Io(error) => error.to_string(),
            ApiError::RateLimited => "The rate limit for the Hex API has been exceeded".into(),
            ApiError::InvalidCredentials => "Invalid authentication credentials".into(),
            ApiError::UnexpectedResponse(status_code, message) => {
                format!("An unexpected response was sent by Hex: {status_code}: {message}")
            }
            ApiError::InvalidPackageNameFormat(package) => {
                format!("The given package name {package} is not valid")
            }
            ApiError::IncorrectPayloadSignature => {
                "The payload signature does not match the downloaded payload".into()
            }
            ApiError::InvalidProtobuf(decode_error) => decode_error.to_string(),
            ApiError::InvalidVersionFormat(error) => format!("Unexpected version format {error}"),
            ApiError::NotFound => "Resource was not found".into(),
            ApiError::InvalidVersionRequirementFormat(error) => {
                format!("The version requirement format {error} is not valid")
            }
            ApiError::IncorrectChecksum => {
                "The downloaded data did not have the expected checksum".into()
            }
            ApiError::Forbidden => "This account is not authorized for this action".into(),
            ApiError::NotReplacing => {
                "Must explicitly express your intention to replace the release".into()
            }
            ApiError::LateModification => {
                "Can only modify a release up to one hour after publication".into()
            }
            ApiError::LateDeletion => {
                "Can only delete a release up to one hour after publication".into()
            }
            ApiError::OAuthTimeout => "The oauth request wasn't approved in time".into(),
            ApiError::OAuthAccessDenied => "The oauth request was rejected".into(),
            ApiError::ExpiredToken => {
                "The oauth token expired before the request was approved".into()
            }
            ApiError::OAuthRefreshTokenRejected => {
                "The oauth refresh token was expired, revoked, or already used".into()
            }
            ApiError::IncorrectOneTimePassword => {
                "The supplied one-time-password was not correct".into()
            }
        }
    }
}

fn verify_tarball_checksum(tarball: &[u8], checksum: &[u8]) -> Result<(), ApiError> {
    if digest(&SHA256, tarball).as_ref() == checksum {
        Ok(())
    } else {
        Err(ApiError::IncorrectChecksum)
    }
}

fn proto_to_retirement_status(
    status: Option<proto::package::RetirementStatus>,
) -> Option<RetirementStatus> {
    status.map(|stat| RetirementStatus {
        message: stat.message().into(),
        reason: proto_to_retirement_reason(stat.reason()),
    })
}

fn proto_to_retirement_reason(reason: proto::package::RetirementReason) -> RetirementReason {
    use proto::package::RetirementReason::*;
    match reason {
        RetiredOther => RetirementReason::Other,
        RetiredInvalid => RetirementReason::Invalid,
        RetiredSecurity => RetirementReason::Security,
        RetiredDeprecated => RetirementReason::Deprecated,
        RetiredRenamed => RetirementReason::Renamed,
    }
}

fn proto_to_dependency(
    dependency: proto::package::Dependency,
) -> Result<(String, Dependency), ApiError> {
    let proto::package::Dependency {
        app,
        package,
        requirement,
        optional,
        repository,
    } = dependency;
    let requirement =
        Range::new(requirement.clone()).map_err(|_| ApiError::InvalidVersionFormat(requirement))?;
    Ok((
        package,
        Dependency {
            requirement,
            optional: optional.is_some(),
            app,
            repository,
        },
    ))
}

fn proto_to_release(
    release: proto::package::Release,
    package_advisories: &[SecurityAdvisory],
) -> Result<Release, ApiError> {
    let dependencies = release
        .dependencies
        .into_iter()
        .map(proto_to_dependency)
        .collect::<Result<HashMap<_, _>, _>>()?;
    let version =
        Version::try_from(release.version.as_str()).expect("valid version format from Hex");
    let security_advisories = release
        .advisory_indexes
        .iter()
        .map(|index| package_advisories[*index as usize].clone())
        .collect();
    Ok(Release {
        version,
        outer_checksum: release.outer_checksum.unwrap_or_default(),
        retirement_status: proto_to_retirement_status(release.retired),
        requirements: dependencies,
        security_advisories,
    })
}

fn proto_to_security_advisory(
    advisory: proto::package::SecurityAdvisory,
) -> Result<SecurityAdvisory, ApiError> {
    let proto::package::SecurityAdvisory {
        id,
        summary,
        aliases,
        api_url,
        cvss_score,
        html_url,
        severity,
    } = advisory;
    // We use this instead of just `SecurityAdvisory::severity()` to save `None`
    // state, since otherwise it will be lost.
    let cvss_rating = severity
        .and_then(|severity| severity.try_into().ok())
        .map(proto_to_advisory_severity);
    Ok(SecurityAdvisory {
        id,
        summary,
        html_url,
        cvss_rating,
        cvss_score,
        api_url,
        aliases,
    })
}

fn proto_to_advisory_severity(severity: proto::package::AdvisorySeverity) -> AdvisorySeverity {
    use proto::package::AdvisorySeverity::*;
    match severity {
        SeverityNone => AdvisorySeverity::None,
        SeverityLow => AdvisorySeverity::Low,
        SeverityMedium => AdvisorySeverity::Medium,
        SeverityHigh => AdvisorySeverity::High,
        SeverityCritical => AdvisorySeverity::Critical,
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct Package {
    /// Name of package
    pub name: String,
    /// Name of repository
    pub repository: String,
    /// All releases of the package
    pub releases: Vec<Release>,
    /// All security advisories affecting any release of the package
    pub advisories: Vec<SecurityAdvisory>,
}

#[derive(Debug, PartialEq, Clone)]
pub struct Release {
    /// Release version
    pub version: Version,
    /// All dependencies of the release
    pub requirements: HashMap<String, Dependency>,
    /// If set the release is retired, a retired release should only be
    /// resolved if it has already been locked in a project
    pub retirement_status: Option<RetirementStatus>,
    /// sha256 checksum of outer package tarball
    /// required when encoding but optional when decoding
    pub outer_checksum: Vec<u8>,
    /// Security advisories affecting this release of the package
    pub security_advisories: Vec<SecurityAdvisory>,
}

impl Release {
    pub fn is_retired(&self) -> bool {
        self.retirement_status.is_some()
    }
}

#[derive(Debug, PartialEq, Eq, Clone, serde::Deserialize, serde::Serialize)]
pub struct RetirementStatus {
    pub reason: RetirementReason,
    pub message: String,
}

#[derive(Debug, PartialEq, Eq, Clone, serde::Deserialize, serde::Serialize)]
pub enum RetirementReason {
    #[serde(rename = "other")]
    Other,
    #[serde(rename = "invalid")]
    Invalid,
    #[serde(rename = "security")]
    Security,
    #[serde(rename = "deprecated")]
    Deprecated,
    #[serde(rename = "renamed")]
    Renamed,
}

impl RetirementReason {
    pub fn to_str(&self) -> &'static str {
        match self {
            RetirementReason::Other => "other",
            RetirementReason::Invalid => "invalid",
            RetirementReason::Security => "security",
            RetirementReason::Deprecated => "deprecated",
            RetirementReason::Renamed => "renamed",
        }
    }
}

#[derive(Debug, PartialEq, Clone)]
pub struct SecurityAdvisory {
    /// Advisory identifier (e.g. GHSA-xxxx-xxxx-xxxx or CVE-xxxx-xxxxx)
    pub id: String,
    /// Short description of the advisory
    pub summary: String,
    /// OSV web URL for the advisory
    pub html_url: String,
    /// Severity of the advisory
    pub cvss_rating: Option<AdvisorySeverity>,
    /// CVSS score (0.0–10.0)
    pub cvss_score: Option<f32>,
    /// OSV API URL for the advisory
    pub api_url: String,
    /// Other identifiers for the same vulnerability (e.g. a CVE id when the
    /// primary id is a GHSA id, or vice versa).
    pub aliases: Vec<String>,
}

#[derive(Debug, PartialEq, Eq, Clone, serde::Serialize, serde::Deserialize)]
pub enum AdvisorySeverity {
    #[serde(rename = "none")]
    None,
    #[serde(rename = "low")]
    Low,
    #[serde(rename = "medium")]
    Medium,
    #[serde(rename = "high")]
    High,
    #[serde(rename = "critical")]
    Critical,
}

impl AdvisorySeverity {
    pub fn to_str(&self) -> &'static str {
        match self {
            AdvisorySeverity::None => "none",
            AdvisorySeverity::Low => "low",
            AdvisorySeverity::Medium => "medium",
            AdvisorySeverity::High => "high",
            AdvisorySeverity::Critical => "critical",
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct Dependency {
    /// Version requirement of dependency
    pub requirement: Range,
    /// If true the package is optional and does not need to be resolved
    /// unless another package has specified it as a non-optional dependency.
    pub optional: bool,
    /// If set is the OTP application name of the dependency, if not set the
    /// application name is the same as the package name
    pub app: Option<String>,
    /// If set, the repository where the dependency is located
    pub repository: Option<String>,
}

static USER_AGENT: &str = concat!("Gleam v", env!("CARGO_PKG_VERSION"));

static PACKAGE_PATTERN: OnceLock<Regex> = OnceLock::new();
static VERSION_PATTERN: OnceLock<Regex> = OnceLock::new();

fn validate_package_and_version(package: &str, version: &str) -> Result<(), ApiError> {
    let package_pattern = PACKAGE_PATTERN.get_or_init(|| Regex::new(r"^[a-z]\w*$").unwrap());
    let version_pattern =
        VERSION_PATTERN.get_or_init(|| Regex::new(r"^[a-zA-Z-0-9\._-]+$").unwrap());

    if !package_pattern.is_match(package) {
        return Err(ApiError::InvalidPackageNameFormat(package.to_string()));
    }
    if !version_pattern.is_match(version) {
        return Err(ApiError::InvalidVersionFormat(version.to_string()));
    }
    Ok(())
}

// To quote the docs:
//
// > All resources will be signed by the repository's private key.
// > A signed resource is wrapped in a Signed message. The data under
// > the payload field is signed by the signature field.
// >
// > The signature is an (unencoded) RSA signature of the (unencoded)
// > SHA-512 digest of the payload.
//
// https://github.com/hexpm/specifications/blob/master/registry-v2.md#signing
//
fn verify_payload(mut signed: Signed, pem_public_key: &[u8]) -> Result<Vec<u8>, ApiError> {
    let (_, pem) = x509_parser::pem::parse_x509_pem(pem_public_key)
        .map_err(|_| ApiError::IncorrectPayloadSignature)?;
    let (_, spki) = x509_parser::prelude::SubjectPublicKeyInfo::from_der(&pem.contents)
        .map_err(|_| ApiError::IncorrectPayloadSignature)?;
    let payload = std::mem::take(&mut signed.payload);
    let verification = ring::signature::UnparsedPublicKey::new(
        &ring::signature::RSA_PKCS1_2048_8192_SHA512,
        &spki.subject_public_key,
    )
    .verify(payload.as_slice(), signed.signature());

    if verification.is_ok() {
        Ok(payload)
    } else {
        Err(ApiError::IncorrectPayloadSignature)
    }
}

pub fn oidc_audience_request(config: &Config) -> http::Request<Vec<u8>> {
    config
        .api_request(Method::GET, "oidc/audience")
        .builder
        .body(vec![])
        .expect("oidc_audience_request")
}

pub fn oidc_audience_response(
    response: http::Response<Vec<u8>>,
    expected: &str,
) -> Result<(), ApiError> {
    #[derive(Deserialize)]
    struct Audience {
        audience: String,
    }

    let status = response.status();
    if status == StatusCode::OK
        && let Ok(data) = serde_json::from_slice::<Audience>(response.body())
        && data.audience == expected
    {
        return Ok(());
    }
    Err(ApiError::UnexpectedResponse(
        status,
        "Could not verify the Hex workload identity audience".into(),
    ))
}

pub fn workload_identity_token_request(
    package: &str,
    assertion: &str,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = form_urlencoded::Serializer::new(String::new())
        .append_pair("grant_type", "urn:ietf:params:oauth:grant-type:jwt-bearer")
        .append_pair("assertion", assertion)
        .append_pair("scope", &format!("package:hexpm/{package}"))
        .finish();
    let mut request = config
        .api_request(Method::POST, "oauth/token")
        .builder
        .body(body.into_bytes())
        .expect("workload_identity_token_request");
    request.headers_mut().insert(
        http::header::CONTENT_TYPE,
        http::HeaderValue::from_static("application/x-www-form-urlencoded"),
    );
    request
}

pub fn workload_identity_token_response(
    package: &str,
    response: http::Response<Vec<u8>>,
) -> Result<WriteActionCredentials, ApiError> {
    #[derive(Deserialize)]
    struct Token {
        access_token: String,
        token_type: String,
        expires_in: u64,
        scope: String,
    }

    // Neither response bodies nor JSON errors may appear in diagnostics.
    let status = response.status();
    if status == StatusCode::TOO_MANY_REQUESTS {
        return Err(ApiError::RateLimited);
    }
    if status != StatusCode::OK {
        return Err(ApiError::UnexpectedResponse(
            status,
            format!(
                "Workload identity exchange failed. Check the workload identity for {package} on Hex."
            ),
        ));
    }
    let invalid =
        || ApiError::UnexpectedResponse(status, "Invalid workload identity token response".into());
    let token: Token = serde_json::from_slice(response.body()).map_err(|_| invalid())?;
    if !token.token_type.eq_ignore_ascii_case("bearer")
        || token.expires_in == 0
        || token.scope != format!("package:hexpm/{package}")
        || token.access_token.is_empty()
        || token.access_token.contains(char::is_whitespace)
    {
        return Err(invalid());
    }
    let mut authorization = http::HeaderValue::from_str(&format!("Bearer {}", token.access_token))
        .map_err(|_| invalid())?;
    authorization.set_sensitive(true);
    Ok(WriteActionCredentials::WorkloadIdentity(authorization))
}

/// Create a device authorisation, kicking off the Hex oauth flow.
pub fn oauth_device_authorisation_request(
    hex_oauth_client_id: &str,
    client_name: &str,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = json!({
        "client_id": hex_oauth_client_id,
        "scope": "api:write",
        "name": client_name,
    })
    .to_string()
    .into_bytes();
    config
        .api_request(Method::POST, "oauth/device_authorization")
        .builder
        .body(body)
        .expect("oauth_device_authorisation_request")
}

/// Parse the response of creating a device authorisation, kicking off the Hex oauth flow.
pub fn oauth_device_authorisation_response(
    hex_oauth_client_id: String,
    response: http::Response<Vec<u8>>,
) -> Result<OAuthDeviceAuthorisation, ApiError> {
    let (parts, body) = response.into_parts();

    match parts.status {
        StatusCode::OK => (),
        StatusCode::TOO_MANY_REQUESTS => return Err(ApiError::RateLimited),
        status => return Err(ApiError::unexpected_response(status, body)),
    };

    let data: DeviceAuthorisationResponseBody =
        serde_json::from_slice(&body).map_err(ApiError::Json)?;
    let poll_interval = Duration::from_secs(data.poll_interval_seconds);
    let verification_uri = data
        .verification_uri_complete
        .unwrap_or(data.verification_uri);

    Ok(OAuthDeviceAuthorisation {
        user_code: data.user_code,
        device_code: data.device_code,
        start_time: Instant::now(),
        client_id: hex_oauth_client_id,
        poll_interval,
        verification_uri,
    })
}

#[derive(Debug)]
pub struct OAuthDeviceAuthorisation {
    /// Show this code to the user for them to match against the one in the Hex UI.
    pub user_code: String,
    /// Send the user to this URI after showing them the code.
    pub verification_uri: String,
    client_id: String,
    device_code: String,
    poll_interval: Duration,
    start_time: Instant,
}

impl OAuthDeviceAuthorisation {
    pub fn poll_token_request(&self, config: &Config) -> http::Request<Vec<u8>> {
        let body = json!({
            "grant_type": "urn:ietf:params:oauth:grant-type:device_code",
            "client_id": &self.client_id,
            "device_code": &self.device_code,
        })
        .to_string()
        .into_bytes();
        config
            .api_request(Method::POST, "oauth/token")
            .builder
            .body(body)
            .expect("poll_token_request")
    }

    pub fn poll_token_response(
        &mut self,
        response: http::Response<Vec<u8>>,
    ) -> Result<PollStep, ApiError> {
        if self.start_time.elapsed() > Duration::from_mins(10) {
            return Err(ApiError::OAuthTimeout);
        }

        let (parts, body) = response.into_parts();

        match parts.status {
            StatusCode::OK | StatusCode::BAD_REQUEST | StatusCode::FORBIDDEN => (),
            status => return Err(ApiError::unexpected_response(status, body)),
        };

        let data: PollResponseBody = serde_json::from_slice(&body).map_err(ApiError::Json)?;
        match data.into_result() {
            Ok(tokens) => Ok(PollStep::Done(tokens)),

            Err(PollResponseBodyError::AuthorizationPending) => {
                Ok(PollStep::SleepThenPollAgain(self.poll_interval))
            }

            Err(PollResponseBodyError::SlowDown) => {
                let max_interval = Duration::from_secs(30);
                self.poll_interval = self.poll_interval.saturating_mul(2).min(max_interval);
                Ok(PollStep::SleepThenPollAgain(self.poll_interval))
            }

            Err(PollResponseBodyError::AccessDenied) => Err(ApiError::OAuthAccessDenied),

            Err(PollResponseBodyError::ExpiredToken) => Err(ApiError::ExpiredToken),
        }
    }
}

#[derive(Debug)]
pub enum PollStep {
    Done(OAuthTokens),
    SleepThenPollAgain(Duration),
}

#[derive(Debug, Serialize, Deserialize)]
pub struct OAuthTokens {
    pub access_token: EcoString,
    pub refresh_token: EcoString,
}

impl OAuthTokens {
    pub fn as_credentials(&self) -> Credentials {
        Credentials::OAuthAccessToken(self.access_token.clone())
    }
}

#[derive(Debug, Deserialize)]
struct DeviceAuthorisationResponseBody {
    #[serde(default = "default_poll_interval_seconds", rename = "interval")]
    poll_interval_seconds: u64,
    device_code: String,
    user_code: String,
    verification_uri: String,
    verification_uri_complete: Option<String>,
}

#[derive(Debug, Deserialize)]
#[serde(untagged)]
enum PollResponseBody {
    Success {
        access_token: EcoString,
        refresh_token: EcoString,
    },
    Fail {
        error: PollResponseBodyError,
    },
}

impl PollResponseBody {
    pub fn into_result(self) -> Result<OAuthTokens, PollResponseBodyError> {
        match self {
            PollResponseBody::Success {
                access_token,
                refresh_token,
            } => Ok(OAuthTokens {
                access_token,
                refresh_token,
            }),
            PollResponseBody::Fail { error } => Err(error),
        }
    }
}

#[derive(Debug, Deserialize)]
enum PollResponseBodyError {
    #[serde(rename = "authorization_pending")]
    AuthorizationPending,
    #[serde(rename = "slow_down")]
    SlowDown,
    #[serde(rename = "access_denied")]
    AccessDenied,
    #[serde(rename = "expired_token")]
    ExpiredToken,
}

fn default_poll_interval_seconds() -> u64 {
    5
}

/// Use a refresh token to get an access token that can be used to
/// authenticate with the API.
pub fn oauth_refresh_token_request(
    hex_oauth_client_id: &str,
    refresh_token: &str,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = json!({
        "grant_type": "refresh_token",
        "client_id": hex_oauth_client_id,
        "refresh_token": refresh_token,
    })
    .to_string()
    .into_bytes();
    config
        .api_request(Method::POST, "oauth/token")
        .builder
        .body(body)
        .expect("oauth_refresh_token_request")
}

pub fn oauth_refresh_token_response(
    response: http::Response<Vec<u8>>,
) -> Result<OAuthTokens, ApiError> {
    let (parts, body) = response.into_parts();

    match parts.status {
        StatusCode::OK => (),
        StatusCode::TOO_MANY_REQUESTS => return Err(ApiError::RateLimited),
        StatusCode::BAD_REQUEST => return Err(ApiError::OAuthRefreshTokenRejected),
        status => return Err(ApiError::unexpected_response(status, body)),
    };

    serde_json::from_slice(&body).map_err(ApiError::Json)
}

/// Get information about the currently authenticated user.
pub fn get_me_request(credentials: &Credentials, config: &Config) -> http::Request<Vec<u8>> {
    config
        .api_request(Method::GET, "users/me")
        .read_credentials(Some(credentials))
        .body(vec![])
        .expect("me_request")
}

/// Get information about the currently authenticated user.
pub fn get_me_response(response: http::Response<Vec<u8>>) -> Result<Me, ApiError> {
    let (parts, body) = response.into_parts();

    match parts.status {
        StatusCode::OK => (),
        status => return Err(ApiError::unexpected_response(status, body)),
    };

    serde_json::from_slice(&body).map_err(ApiError::Json)
}

#[derive(Debug, PartialEq, Eq, Clone, serde::Deserialize)]
pub struct Me {
    pub username: String,
}

/// Create a request to revoke an OAuth token.
///
pub fn revoke_oauth_token_by_hash_request(
    refresh_token_hash: &str,
    credentials: &WriteActionCredentials,
    config: &Config,
) -> http::Request<Vec<u8>> {
    let body = json!({
        "token_hash": refresh_token_hash,
    })
    .to_string()
    .into_bytes();
    config
        .api_request(Method::POST, "oauth/revoke_by_hash")
        .write_credentials(credentials)
        .header("accept", "application/json")
        .body(body)
        .expect("revoke_oauth_token_by_hash_request request")
}

/// Parse a response to revoke an OAuth token.
///
pub fn revoke_oauth_token_by_hash_response(
    response: http::Response<Vec<u8>>,
) -> Result<(), ApiError> {
    let (parts, body) = response.into_parts();
    match parts.status {
        StatusCode::OK => (),
        status => return Err(ApiError::unexpected_response(status, body)),
    };
    Ok(())
}
