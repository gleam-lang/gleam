// SPDX-License-Identifier: Apache-2.0
// SPDX-FileCopyrightText: 2026 The Gleam contributors

use super::upload::PublishAuth;
use super::*;
use crate::hex::WorkloadIdentity;
use http::{Method, Request, Response};
use std::sync::Mutex;

const AUDIENCE: (u16, &str) = (200, r#"{"audience":"hexpm"}"#);
const OIDC: (u16, &str) = (200, r#"{"value":"synthetic.jwt.assertion"}"#);
const TOKEN: (u16, &str) = (
    200,
    r#"{"access_token":"synthetic-hex-token","token_type":"bearer","expires_in":900,"scope":"package:hexpm/wibble"}"#,
);
const CREATED: (u16, &str) = (201, "");

fn github_env(name: &str) -> Option<String> {
    match name {
        "ACTIONS_ID_TOKEN_REQUEST_URL" => Some("https://runner.example/id?api-version=2.0".into()),
        "ACTIONS_ID_TOKEN_REQUEST_TOKEN" => Some("synthetic-request-token".into()),
        _ => None,
    }
}

struct MockHttp<'a> {
    responses: &'a [(u16, &'a str)],
    requests: Mutex<Vec<Request<Vec<u8>>>>,
}

#[async_trait::async_trait]
impl gleam_core::io::HttpClient for MockHttp<'_> {
    async fn send(&self, request: Request<Vec<u8>>) -> Result<Response<Vec<u8>>> {
        let mut requests = self.requests.lock().unwrap();
        let &(status, body) = self
            .responses
            .get(requests.len())
            .expect("unexpected request");
        requests.push(request);
        Ok(Response::builder()
            .status(status)
            .body(body.as_bytes().to_vec())
            .unwrap())
    }
}

fn publish(
    auth: PublishAuth,
    responses: &[(u16, &str)],
) -> (Result<Publication>, Vec<Request<Vec<u8>>>) {
    run_upload(auth, responses, true, false)
}

fn run_upload(
    auth: PublishAuth,
    responses: &[(u16, &str)],
    package: bool,
    wait: bool,
) -> (Result<Publication>, Vec<Request<Vec<u8>>>) {
    let http = MockHttp {
        responses,
        requests: Mutex::default(),
    };
    let config = PackageConfig {
        name: "wibble".into(),
        version: Version::new(1, 2, 3),
        ..PackageConfig::default()
    };
    let publisher = Publisher {
        config: &config,
        hex_config: hexpm::Config::new(),
        http,
        auth,
    };
    let runtime = tokio::runtime::Builder::new_current_thread()
        .enable_time()
        .start_paused(true)
        .build()
        .unwrap();
    let result = runtime.block_on(publisher.upload(
        package.then(|| b"package".to_vec()),
        b"docs".to_vec(),
        false,
        wait,
    ));
    let requests = publisher.http.requests.into_inner().unwrap();
    assert_eq!(requests.len(), responses.len());
    (result, requests)
}

fn job() -> PublishAuth {
    PublishAuth::WorkloadIdentity(WorkloadIdentity::detect(github_env, || false).unwrap())
}

#[test]
fn workload_identity_publishes_package_and_docs_with_one_exchange() {
    let (result, requests) = publish(job(), &[AUDIENCE, OIDC, TOKEN, CREATED, CREATED]);
    assert_eq!(result.unwrap(), Publication::Published);
    let [audience, github, exchange, package, docs] = requests.as_slice() else {
        unreachable!()
    };
    assert_eq!(audience.method(), Method::GET);
    assert_eq!(audience.uri(), "https://hex.pm/api/oidc/audience");
    assert!(!audience.headers().contains_key("authorization"));

    assert_eq!(github.method(), Method::GET);
    assert_eq!(
        github.uri(),
        "https://runner.example/id?api-version=2.0&audience=hexpm"
    );
    assert_eq!(
        github.headers()["authorization"],
        "Bearer synthetic-request-token"
    );
    assert!(github.headers()["authorization"].is_sensitive());

    assert_eq!(exchange.method(), Method::POST);
    assert_eq!(exchange.uri(), "https://hex.pm/api/oauth/token");
    assert!(!exchange.headers().contains_key("authorization"));
    assert_eq!(
        exchange.headers()["content-type"],
        "application/x-www-form-urlencoded"
    );
    assert_eq!(exchange.body(), b"grant_type=urn%3Aietf%3Aparams%3Aoauth%3Agrant-type%3Ajwt-bearer&assertion=synthetic.jwt.assertion&scope=package%3Ahexpm%2Fwibble");

    assert_eq!(package.uri(), "https://hex.pm/api/publish?replace=false");
    assert_eq!(package.body(), b"package");
    assert_eq!(
        docs.uri(),
        "https://hex.pm/api/packages/wibble/releases/1.2.3/docs"
    );
    assert_eq!(docs.body(), b"docs");
    for request in [package, docs] {
        assert_eq!(request.method(), Method::POST);
        assert_eq!(
            request.headers()["authorization"],
            "Bearer synthetic-hex-token"
        );
        assert!(request.headers()["authorization"].is_sensitive());
        assert!(!request.headers().contains_key("x-hex-otp"));
    }
}

#[test]
fn configured_credentials_take_precedence_over_workload_identity() {
    let with_key = |name: &str| match name {
        "HEXPM_API_KEY" => Some("my-key".into()),
        _ => panic!("unexpected lookup of {name} with a configured API key"),
    };
    assert!(WorkloadIdentity::detect(with_key, || false).is_none());
    let saved_session = |name: &str| match name {
        "HEXPM_API_KEY" => None,
        _ => panic!("unexpected lookup of {name} with a saved session"),
    };
    assert!(WorkloadIdentity::detect(saved_session, || true).is_none());
    let with_read_key = |name: &str| match name {
        "HEXPM_API_KEY" => Some("  ".into()),
        "HEXPM_READ_API_KEY" => Some("read-only".into()),
        _ => github_env(name),
    };
    assert!(WorkloadIdentity::detect(with_read_key, || false).is_some());
}

#[test]
fn local_authentication_without_both_github_actions_variables() {
    assert!(WorkloadIdentity::detect(|_| None, || false).is_none());
    for missing in [
        "ACTIONS_ID_TOKEN_REQUEST_URL",
        "ACTIONS_ID_TOKEN_REQUEST_TOKEN",
    ] {
        for value in [None, Some(" ".to_string())] {
            let env = |name: &str| {
                if name == missing {
                    value.clone()
                } else {
                    github_env(name)
                }
            };
            assert!(WorkloadIdentity::detect(env, || false).is_none());
        }
    }
}

#[test]
fn workload_identity_failures_stop_without_disclosing_token_responses() {
    for responses in [
        vec![(200, r#"{"audience":"other"}"#)],
        vec![(503, "synthetic-error")],
        vec![AUDIENCE, (403, "synthetic-error")],
        vec![AUDIENCE, (200, r#"{"value":""}"#)],
        vec![AUDIENCE, (200, "synthetic-error")],
        vec![
            AUDIENCE,
            OIDC,
            (
                400,
                r#"{"error":"access_denied","error_description":"synthetic-error"}"#,
            ),
        ],
        vec![
            AUDIENCE,
            OIDC,
            (200, r#"{"access_token":"synthetic-error"}"#),
        ],
        vec![AUDIENCE, OIDC, TOKEN, (500, "synthetic-hex-token")],
        vec![AUDIENCE, OIDC, TOKEN, CREATED, (500, "synthetic-hex-token")],
        vec![AUDIENCE, OIDC, TOKEN, (422, "synthetic-hex-token")],
        vec![AUDIENCE, OIDC, TOKEN, (403, "")],
        vec![AUDIENCE, OIDC, TOKEN, CREATED, (401, "")],
    ] {
        let (result, _) = publish(job(), &responses);
        let error = result.unwrap_err();
        assert!(!format!("{error:?}").contains("synthetic"));
    }
}

#[test]
fn workload_identity_reports_hex_validation_errors_without_credentials() {
    let package_error = (
        422,
        r#"{"errors":{"tar":"tarball has more than 10000 files"},"message":"Validation error"}"#,
    );
    let docs_error = (
        422,
        r#"{"errors":{"tar":"too big (uncompressed)","detail":"Bearer synthetic-hex-token"},"message":"synthetic-hex-token"}"#,
    );
    for (responses, reason) in [
        (
            vec![AUDIENCE, OIDC, TOKEN, package_error],
            "tarball has more than 10000 files",
        ),
        (
            vec![AUDIENCE, OIDC, TOKEN, CREATED, docs_error],
            "too big (uncompressed)",
        ),
    ] {
        let (result, _) = publish(job(), &responses);
        let message = result.unwrap_err().pretty_string();
        assert!(message.contains(reason), "{message}");
        assert!(!message.contains("synthetic-hex-token"));
    }
}

#[test]
fn workload_identity_uses_configured_audience() {
    let env = |name: &str| match name {
        "HEX_WORKLOAD_IDENTITY_AUDIENCE" => Some("hex/test&ci".into()),
        "ACTIONS_ID_TOKEN_REQUEST_URL" => Some("https://runner.example/id".into()),
        _ => github_env(name),
    };
    let job = WorkloadIdentity::detect(env, || false).unwrap();
    let (result, requests) = publish(
        PublishAuth::WorkloadIdentity(job),
        &[(200, r#"{"audience":"hex/test&ci"}"#), (403, "")],
    );
    assert!(result.is_err());
    assert_eq!(
        requests.last().unwrap().uri(),
        "https://runner.example/id?audience=hex%2Ftest%26ci"
    );
}

fn staged(kind: &str, checksum: &str, approval: &str) -> String {
    serde_json::json!({
        "kind": kind,
        "status": "staged",
        "name": "wibble",
        "version": "1.2.3",
        "checksum": checksum,
        "approval_checksum": approval,
        "html_url": "https://hex.pm/dashboard/staged-releases/hexpm/wibble/1.2.3",
        "url": "https://other.example/untrusted",
        "expires_at": "2027-01-01T10:00:00Z",
    })
    .to_string()
}

fn api_key() -> PublishAuth {
    PublishAuth::Configured(hexpm::WriteActionCredentials::ApiKey("my-key".into()))
}

#[test]
fn staged_uploads_return_without_waiting_by_default() {
    let package = staged("release", "package", "initial");
    let combined = staged("release", "package", "combined");
    let docs = staged("docs", "docs", "docs-only");
    for uploads in [
        [(201, package.as_str()), (201, combined.as_str())],
        [(201, package.as_str()), CREATED],
        [CREATED, (201, docs.as_str())],
    ] {
        let (result, requests) = publish(api_key(), &uploads);
        assert_eq!(result.unwrap(), Publication::Staged);
        for request in requests {
            assert_eq!(request.headers()["authorization"], "my-key");
        }
    }
}

#[test]
fn staged_docs_must_match_the_release() {
    let package = staged("release", "package", "initial");
    let changed = staged("release", "different", "combined");
    let (result, _) = publish(api_key(), &[(201, &package), (201, &changed)]);
    assert!(matches!(result, Err(Error::Hex(message)) if message.contains("changed")));
}

#[test]
fn wait_for_combined_approval_renews_expired_workload_token() {
    let package = staged("release", "package", "initial");
    let combined = staged("release", "package", "combined");
    let renewed_token = TOKEN.1.replace("synthetic-hex-token", "renewed-token");
    let (result, requests) = run_upload(
        job(),
        &[
            AUDIENCE,
            OIDC,
            TOKEN,
            (201, &package),
            (201, &combined),
            (200, r#"{"status":"staged","approval_checksum":"combined"}"#),
            (401, ""),
            AUDIENCE,
            (200, r#"{"value":"fresh.jwt.assertion"}"#),
            (200, &renewed_token),
            (
                200,
                r#"{"status":"approved","approval_checksum":"combined"}"#,
            ),
        ],
        true,
        true,
    );
    assert_eq!(result.unwrap(), Publication::Published);
    let status = requests.last().unwrap();
    assert_eq!(status.method(), Method::GET);
    assert_eq!(
        status.uri(),
        "https://hex.pm/api/packages/wibble/releases/1.2.3/staged"
    );
    assert_eq!(status.headers()["authorization"], "Bearer renewed-token");
    assert!(!status.headers().contains_key("x-hex-otp"));
    assert!(requests.iter().any(|request| {
        String::from_utf8_lossy(request.body()).contains("assertion=fresh.jwt.assertion")
    }));
}

#[test]
fn wait_checks_both_approvals_for_separately_staged_docs() {
    let package = staged("release", "package", "initial");
    let docs = staged("docs", "docs", "docs-only");
    let (result, requests) = run_upload(
        api_key(),
        &[
            (201, &package),
            (201, &docs),
            (
                200,
                r#"{"status":"approved","approval_checksum":"initial"}"#,
            ),
            (
                200,
                r#"{"status":"approved","approval_checksum":"docs-only"}"#,
            ),
        ],
        true,
        true,
    );
    assert_eq!(result.unwrap(), Publication::Published);
    let [_, _, release, docs] = requests.as_slice() else {
        unreachable!()
    };
    assert_eq!(
        release.uri().path(),
        "/api/packages/wibble/releases/1.2.3/staged"
    );
    assert_eq!(
        docs.uri().path(),
        "/api/packages/wibble/releases/1.2.3/docs/staged"
    );
    assert_eq!(docs.headers()["authorization"], "my-key");
}

#[test]
fn docs_publish_wait_fails_on_rejection_expiry_or_replacement() {
    let docs = staged("docs", "docs", "docs-only");
    for response in [
        (
            200,
            r#"{"status":"rejected","approval_checksum":"docs-only"}"#,
        ),
        (
            200,
            r#"{"status":"expired","approval_checksum":"docs-only"}"#,
        ),
        (
            200,
            r#"{"status":"approved","approval_checksum":"replacement"}"#,
        ),
        (
            200,
            r#"{"status":"unexpected","approval_checksum":"docs-only"}"#,
        ),
        (401, "synthetic-error"),
    ] {
        let (result, requests) = run_upload(api_key(), &[(201, &docs), response], false, true);
        let error = result.unwrap_err();
        assert!(!format!("{error:?}").contains("synthetic"));
        assert_eq!(
            requests.first().unwrap().uri().path(),
            "/api/packages/wibble/releases/1.2.3/docs"
        );
    }
}

#[test]
fn docs_publish_uses_workload_identity_without_uploading_a_package() {
    let docs = staged("docs", "docs", "docs-only");
    let (result, requests) =
        run_upload(job(), &[AUDIENCE, OIDC, TOKEN, (201, &docs)], false, false);
    assert_eq!(result.unwrap(), Publication::Staged);
    let request = requests.last().unwrap();
    assert_eq!(
        request.uri().path(),
        "/api/packages/wibble/releases/1.2.3/docs"
    );
    assert_eq!(
        request.headers()["authorization"],
        "Bearer synthetic-hex-token"
    );
    assert!(!request.headers().contains_key("x-hex-otp"));
}

#[test]
fn local_session_keeps_otp_on_both_uploads() {
    let auth = PublishAuth::Configured(hexpm::WriteActionCredentials::OAuthAccessToken {
        access_token: "synthetic-session".into(),
        one_time_password: "123456".into(),
    });
    let (result, requests) = publish(auth, &[CREATED, CREATED]);
    assert_eq!(result.unwrap(), Publication::Published);
    for request in requests {
        assert_eq!(
            request.headers()["authorization"],
            "Bearer synthetic-session"
        );
        assert_eq!(request.headers()["x-hex-otp"], "123456");
    }
}

#[test]
fn invalid_oidc_urls_stop_before_requesting_a_token() {
    for url in [
        "http://runner.example/id",
        "https://runner.example/id?audience=other",
        "invalid",
    ] {
        let job = WorkloadIdentity::detect(
            |name| match name {
                "ACTIONS_ID_TOKEN_REQUEST_URL" => Some(url.into()),
                _ => github_env(name),
            },
            || false,
        )
        .unwrap();
        let (result, _) = publish(PublishAuth::WorkloadIdentity(job), &[AUDIENCE]);
        assert!(result.is_err());
    }
}
