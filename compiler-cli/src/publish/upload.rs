// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use crate::{cli, hex::WorkloadIdentity, http::HttpClient};
use gleam_core::{Error, Result, config::PackageConfig, hex};
use hexpm::{ApprovalStatus, StagedKind, StagedRelease, WriteActionCredentials};
use sha2::{Digest, Sha256};
use std::time::Duration;

pub(super) enum PublishAuth {
    Configured(WriteActionCredentials),
    WorkloadIdentity(WorkloadIdentity),
}

#[derive(Debug, PartialEq, Eq)]
pub(crate) enum Publication {
    Published,
    Staged,
}

pub(crate) struct Publisher<'a, Http> {
    pub(super) config: &'a PackageConfig,
    pub(super) hex_config: hexpm::Config,
    pub(super) http: Http,
    pub(super) auth: PublishAuth,
}

impl<'a> Publisher<'a, HttpClient> {
    pub(crate) fn new(
        runtime: &tokio::runtime::Runtime,
        config: &'a PackageConfig,
    ) -> Result<Self> {
        let hex_config = hexpm::Config::new();
        let (http, auth) = match WorkloadIdentity::for_publish() {
            Some(identity) => (
                HttpClient::for_workload_identity()?,
                PublishAuth::WorkloadIdentity(identity),
            ),
            None => {
                let http = HttpClient::new();
                let credentials =
                    crate::hex::HexAuthentication::new(runtime, &http, hex_config.clone())
                        .get_or_create_api_credentials()?;
                (
                    http,
                    PublishAuth::Configured(crate::hex::write_credentials(&credentials)?),
                )
            }
        };
        Ok(Self {
            config,
            hex_config,
            http,
            auth,
        })
    }
}

impl<Http: gleam_core::io::HttpClient> Publisher<'_, Http> {
    pub(crate) async fn upload(
        &self,
        package: Option<Vec<u8>>,
        docs: Vec<u8>,
        replace: bool,
        wait: bool,
    ) -> Result<Publication> {
        let name = &self.config.name;
        let version = &self.config.version;
        let mut credentials = match &self.auth {
            PublishAuth::Configured(credentials) => credentials.clone(),
            PublishAuth::WorkloadIdentity(identity) => {
                let credentials = identity
                    .exchange(name, &self.hex_config, &self.http)
                    .await?;
                println!("Authenticated with Hex workload identity");
                credentials
            }
        };

        let mut staged = vec![];
        if let Some(package) = package {
            cli::print_publishing(name, version);
            let checksum = Sha256::digest(&package);
            if let Some(release) = hex::publish_package(
                package,
                version.to_string(),
                name,
                &credentials,
                &self.hex_config,
                replace,
                &self.http,
            )
            .await?
            {
                print_staged("package", &release, &checksum);
                staged.push(release);
            }
        }

        cli::print_publishing_documentation();
        let checksum = Sha256::digest(&docs);
        if let Some(documentation) = hex::publish_documentation(
            name,
            version,
            docs,
            &credentials,
            &self.hex_config,
            &self.http,
        )
        .await?
        {
            // Docs may join the staged release. The package checksum stays
            // the same, but the approval checksum now covers both uploads.
            if documentation.kind == StagedKind::Release
                && let Some(release) = staged.pop()
                && release.checksum != documentation.checksum
            {
                return Err(Error::Hex(
                    "Staged release changed before its documentation was staged".into(),
                ));
            }
            print_staged("documentation", &documentation, &checksum);
            staged.push(documentation);
        }

        if !wait && !staged.is_empty() {
            return Ok(Publication::Staged);
        }
        for release in staged {
            self.wait_for_approval(&release, &mut credentials).await?;
        }
        Ok(Publication::Published)
    }

    async fn wait_for_approval(
        &self,
        release: &StagedRelease,
        credentials: &mut WriteActionCredentials,
    ) -> Result<()> {
        cli::print_colourful_prefix("Waiting", "for Hex approval");
        let name = &self.config.name;
        let version = self.config.version.to_string();
        let request = |credentials: &WriteActionCredentials| {
            release
                .status_request(name, &version, credentials, &self.hex_config)
                .map_err(Error::hex)
        };
        loop {
            let mut response = self.http.send(request(credentials)?).await?;
            // Workload tokens expire after 15 minutes and have no refresh token.
            if response.status() == http::StatusCode::UNAUTHORIZED
                && let PublishAuth::WorkloadIdentity(identity) = &self.auth
            {
                *credentials = identity
                    .exchange(name, &self.hex_config, &self.http)
                    .await?;
                response = self.http.send(request(credentials)?).await?;
            }
            match release.status_response(response).map_err(Error::hex)? {
                ApprovalStatus::Approved => return Ok(()),
                ApprovalStatus::Staged => tokio::time::sleep(Duration::from_secs(5)).await,
                ApprovalStatus::Rejected => {
                    return Err(Error::Hex("The staged upload was rejected".into()));
                }
                ApprovalStatus::Expired => {
                    return Err(Error::Hex("The staged upload expired".into()));
                }
            }
        }
    }
}

fn print_staged(kind: &str, staged: &StagedRelease, checksum: &[u8]) {
    cli::print_colourful_prefix(
        "Staged",
        &format!(
            "{kind} for approval at {} (expires at {})",
            staged.html_url, staged.expires_at
        ),
    );
    println!("{kind} SHA-256: {}", base16::encode_lower(checksum));
}
