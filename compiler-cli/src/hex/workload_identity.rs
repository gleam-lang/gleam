// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::auth::{API_ENV_NAME, api_key_credentials};
use gleam_core::{Error, Result, io::HttpClient, paths};
use http::{HeaderValue, Request};
use reqwest::Url;

pub struct WorkloadIdentity {
    provider: GitHubActions,
    audience: String,
}

impl WorkloadIdentity {
    pub fn for_publish() -> Option<Self> {
        Self::detect(
            |name| std::env::var(name).ok(),
            || paths::global_hexpm_oauth_credentials_path().exists(),
        )
    }

    pub fn detect(
        env: impl Fn(&str) -> Option<String>,
        stored_session: impl FnOnce() -> bool,
    ) -> Option<Self> {
        if env(API_ENV_NAME)
            .as_deref()
            .and_then(api_key_credentials)
            .is_some()
            || stored_session()
        {
            return None;
        }
        Some(Self {
            provider: GitHubActions::detect(&env)?,
            audience: env("HEX_WORKLOAD_IDENTITY_AUDIENCE").unwrap_or_else(|| "hexpm".into()),
        })
    }

    pub async fn exchange(
        &self,
        package: &str,
        config: &hexpm::Config,
        http: &impl HttpClient,
    ) -> Result<hexpm::WriteActionCredentials> {
        if self.audience.trim().is_empty() {
            return Err(Error::Hex(
                "HEX_WORKLOAD_IDENTITY_AUDIENCE cannot be empty".into(),
            ));
        }
        // Confirm the locally configured audience before requesting an OIDC token.
        let response = http.send(hexpm::oidc_audience_request(config)).await?;
        hexpm::oidc_audience_response(response, &self.audience).map_err(Error::hex)?;

        let token = self.provider.fetch_token(&self.audience, http).await?;
        let request = hexpm::workload_identity_token_request(package, &token, config);
        let response = http
            .send(request)
            .await
            .map_err(|_| Error::Hex("Could not exchange the OIDC token with Hex".into()))?;
        hexpm::workload_identity_token_response(package, response).map_err(Error::hex)
    }
}

struct GitHubActions {
    request_url: String,
    request_token: String,
}

impl GitHubActions {
    fn detect(env: impl Fn(&str) -> Option<String>) -> Option<Self> {
        let request_url = env("ACTIONS_ID_TOKEN_REQUEST_URL")?;
        let request_token = env("ACTIONS_ID_TOKEN_REQUEST_TOKEN")?;
        if request_url.trim().is_empty() || request_token.trim().is_empty() {
            return None;
        }
        Some(Self {
            request_url,
            request_token,
        })
    }

    async fn fetch_token(&self, audience: &str, http: &impl HttpClient) -> Result<String> {
        let response = http
            .send(self.token_request(audience)?)
            .await
            .map_err(|_| {
                Error::Hex("Could not request an OIDC token from GitHub Actions".into())
            })?;
        if response.status() != http::StatusCode::OK {
            return Err(Error::Hex(format!(
                "GitHub Actions rejected the OIDC token request ({})",
                response.status()
            )));
        }
        #[derive(serde::Deserialize)]
        struct GitHubToken {
            value: String,
        }
        serde_json::from_slice::<GitHubToken>(response.body())
            .ok()
            .map(|token| token.value)
            .filter(|token| !token.trim().is_empty())
            .ok_or_else(|| Error::Hex("GitHub Actions returned an invalid OIDC token".into()))
    }

    fn token_request(&self, audience: &str) -> Result<Request<Vec<u8>>> {
        let invalid = || Error::Hex("Invalid GitHub Actions OIDC configuration".into());
        let mut url = Url::parse(&self.request_url).map_err(|_| invalid())?;
        if url.scheme() != "https"
            || !url.username().is_empty()
            || url.password().is_some()
            || url.query_pairs().any(|(name, _)| name == "audience")
        {
            return Err(invalid());
        }
        let _ = url.query_pairs_mut().append_pair("audience", audience);
        let mut authorization = HeaderValue::from_str(&format!("Bearer {}", self.request_token))
            .map_err(|_| invalid())?;
        authorization.set_sensitive(true);
        Request::get(url.as_str())
            .header("authorization", authorization)
            .header("accept", "application/json")
            .body(vec![])
            .map_err(|_| invalid())
    }
}
