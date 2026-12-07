use std::env;
use std::time::Duration;

use serde::Deserialize;
use thiserror::Error;

use crate::transport::{HttpRequest, HttpTransport, UreqTransport};

#[derive(Debug, Error)]
pub enum AuthError {
    #[error(
        "missing ingest credentials: pass --token / BENCHY_TOKEN or run in GitHub Actions with id-token: write"
    )]
    MissingCredentials,
    #[error("failed to request GitHub Actions OIDC token: {0}")]
    OidcRequestFailed(String),
    #[error("GitHub Actions OIDC endpoint returned an invalid payload: {0}")]
    InvalidOidcResponse(String),
}

#[derive(Debug, Clone)]
pub struct AuthOptions {
    pub static_token: Option<String>,
    pub oidc_audience: String,
    pub oidc_request_url: Option<String>,
    pub oidc_request_token: Option<String>,
}

impl AuthOptions {
    #[must_use]
    pub fn from_env(
        static_token: Option<&str>,
        oidc_audience: Option<&str>,
        api_url: &str,
    ) -> Self {
        let audience = oidc_audience
            .map(str::trim)
            .filter(|value| !value.is_empty())
            .unwrap_or_else(|| api_url.trim().trim_end_matches('/'))
            .to_owned();

        Self {
            static_token: static_token
                .map(str::trim)
                .filter(|value| !value.is_empty())
                .map(str::to_owned),
            oidc_audience: audience,
            oidc_request_url: env::var("ACTIONS_ID_TOKEN_REQUEST_URL")
                .ok()
                .map(|value| value.trim().to_owned())
                .filter(|value| !value.is_empty()),
            oidc_request_token: env::var("ACTIONS_ID_TOKEN_REQUEST_TOKEN")
                .ok()
                .map(|value| value.trim().to_owned())
                .filter(|value| !value.is_empty()),
        }
    }
}

#[derive(Debug, Deserialize)]
struct OidcTokenResponse {
    value: String,
}

fn percent_encode_query_value(input: &str) -> String {
    let mut encoded = String::with_capacity(input.len());
    for byte in input.bytes() {
        if byte.is_ascii_alphanumeric() || matches!(byte, b'-' | b'_' | b'.' | b'~') {
            encoded.push(char::from(byte));
        } else {
            use std::fmt::Write as _;
            let _ = write!(&mut encoded, "%{byte:02X}");
        }
    }
    encoded
}

/// Builds the GitHub Actions OIDC request URL with the requested audience query parameter.
#[must_use]
pub fn build_oidc_request_url(base_url: &str, audience: &str) -> String {
    let separator = if base_url.contains('?') { '&' } else { '?' };
    format!(
        "{base_url}{separator}audience={}",
        percent_encode_query_value(audience)
    )
}

/// Resolves an ingest Bearer token from explicit static credentials or GitHub Actions OIDC.
///
/// # Errors
///
/// Returns [`AuthError::MissingCredentials`] if neither a static token nor GitHub OIDC
/// environment variables are configured, or an OIDC error if token exchange fails.
pub fn resolve_auth_token(options: &AuthOptions) -> Result<String, AuthError> {
    let transport = UreqTransport::new(Duration::from_secs(15));
    resolve_auth_token_with_transport(options, &transport)
}

/// Resolves an ingest Bearer token using a custom [`HttpTransport`] (useful for tests).
///
/// # Errors
///
/// Returns [`AuthError::MissingCredentials`] if neither a static token nor GitHub OIDC
/// environment variables are configured, or an OIDC error if token exchange fails.
pub fn resolve_auth_token_with_transport(
    options: &AuthOptions,
    transport: &dyn HttpTransport,
) -> Result<String, AuthError> {
    if let Some(ref token) = options.static_token {
        let trimmed = token.trim();
        if !trimmed.is_empty() {
            return Ok(trimmed.to_owned());
        }
    }

    let (Some(request_url), Some(request_token)) = (
        options.oidc_request_url.as_deref(),
        options.oidc_request_token.as_deref(),
    ) else {
        return Err(AuthError::MissingCredentials);
    };

    let url = build_oidc_request_url(request_url, &options.oidc_audience);
    let response = transport
        .send(&HttpRequest {
            method: "GET".to_owned(),
            url,
            headers: vec![
                (
                    "Authorization".to_owned(),
                    format!("Bearer {request_token}"),
                ),
                (
                    "Accept".to_owned(),
                    "application/json; api-version=2.0".to_owned(),
                ),
            ],
            body: Vec::new(),
        })
        .map_err(AuthError::OidcRequestFailed)?;

    let status = response.status;
    let body_text = String::from_utf8(response.body)
        .map_err(|err| AuthError::InvalidOidcResponse(err.to_string()))?;

    if !(200..300).contains(&status) {
        return Err(AuthError::OidcRequestFailed(format!(
            "HTTP {status}: {body_text}"
        )));
    }

    let parsed: OidcTokenResponse = serde_json::from_str(&body_text)
        .map_err(|err| AuthError::InvalidOidcResponse(err.to_string()))?;
    let jwt = parsed.value.trim();
    if jwt.is_empty() {
        return Err(AuthError::InvalidOidcResponse(
            "empty OIDC token value".to_owned(),
        ));
    }

    Ok(jwt.to_owned())
}
