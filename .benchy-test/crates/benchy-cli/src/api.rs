use std::collections::BTreeMap;
use std::sync::{Arc, Mutex};
use std::thread;
use std::time::Duration;

use benchy_callgrind::{SimulationEvents, SimulationMetrics};
use serde::{Deserialize, Serialize};
use thiserror::Error;

use crate::transport::{HttpRequest, HttpTransport, UreqTransport};

const DEFAULT_MAX_RETRIES: usize = 3;
const DEFAULT_BASE_BACKOFF_MS: u64 = 250;

#[derive(Debug, Error)]
pub enum ApiError {
    #[error("HTTP transport error for {method} {url}: {message}")]
    Transport {
        method: &'static str,
        url: String,
        message: String,
    },
    #[error("Benchy API returned HTTP {status} for {method} {url}: {body}")]
    HttpStatus {
        method: &'static str,
        url: String,
        status: u16,
        body: String,
    },
    #[error("failed to parse JSON response from {url}: {message}")]
    InvalidJson { url: String, message: String },
    #[error("missing local profile payload for hash '{0}' requested by server")]
    MissingProfilePayload(String),
    #[error("both --cf-access-client-id and --cf-access-client-secret must be provided together")]
    IncompleteAccessCredentials,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct AccessServiceToken {
    pub client_id: String,
    pub client_secret: String,
}

impl AccessServiceToken {
    /// Builds a Cloudflare Access service token if both credentials are non-empty.
    ///
    /// # Errors
    ///
    /// Returns [`ApiError::IncompleteAccessCredentials`] if only one of client ID or secret is set.
    pub fn from_options(
        client_id: Option<&str>,
        client_secret: Option<&str>,
    ) -> Result<Option<Self>, ApiError> {
        let trimmed_id = client_id.map(str::trim).filter(|value| !value.is_empty());
        let trimmed_secret = client_secret
            .map(str::trim)
            .filter(|value| !value.is_empty());
        match (trimmed_id, trimmed_secret) {
            (Some(id), Some(secret)) => Ok(Some(Self {
                client_id: id.to_owned(),
                client_secret: secret.to_owned(),
            })),
            (None, None) => Ok(None),
            _ => Err(ApiError::IncompleteAccessCredentials),
        }
    }
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestMeasurementPayload {
    pub uri: String,
    pub name: String,
    pub group: String,
    pub file_path: Option<String>,
    pub events: SimulationEvents,
    pub metrics: SimulationMetrics,
    pub profile_hash: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestInitRequest {
    pub repository: String,
    pub commit_sha: String,
    pub commit_message: String,
    pub author: String,
    pub branch: String,
    pub pr_number: Option<u64>,
    pub pr_title: Option<String>,
    pub base_ref: Option<String>,
    pub merge_base_sha: Option<String>,
    pub github_run_id: String,
    pub github_job_id: Option<String>,
    pub shard: String,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub expected_shards: Option<Vec<String>>,
    pub mode: String,
    pub profile_hashes: Vec<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestInitResponse {
    pub upload_id: String,
    pub run_id: String,
    pub upload_urls: BTreeMap<String, String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestCompleteRequest {
    pub upload_id: String,
    pub measurements: Vec<IngestMeasurementPayload>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestCompleteResponse {
    pub run_id: String,
    pub shard: String,
    pub stored_count: u64,
    pub run_status: String,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestFinalizeRequest {
    pub repository: String,
    pub github_run_id: String,
    pub status: String,
    pub skipped_shards: Vec<String>,
    pub failed_shards: Vec<String>,
}

#[derive(Debug, Clone, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct IngestFinalizeResponse {
    pub run_id: String,
    pub status: String,
    pub completed_shards: u64,
    pub total_shards: u64,
}

#[derive(Clone)]
pub struct BenchyClient {
    base_url: String,
    bearer_token: String,
    access_token: Option<AccessServiceToken>,
    transport: Arc<dyn HttpTransport>,
    max_retries: usize,
    base_backoff: Duration,
}

impl BenchyClient {
    #[must_use]
    pub fn new(base_url: &str, bearer_token: String) -> Self {
        Self::with_transport(
            base_url,
            bearer_token,
            Arc::new(UreqTransport::new(Duration::from_secs(60))),
            DEFAULT_MAX_RETRIES,
            Duration::from_millis(DEFAULT_BASE_BACKOFF_MS),
        )
    }

    #[must_use]
    pub fn with_transport(
        base_url: &str,
        bearer_token: String,
        transport: Arc<dyn HttpTransport>,
        max_retries: usize,
        base_backoff: Duration,
    ) -> Self {
        Self {
            base_url: base_url.trim().trim_end_matches('/').to_owned(),
            bearer_token,
            access_token: None,
            transport,
            max_retries: max_retries.max(1),
            base_backoff,
        }
    }

    #[must_use]
    pub fn with_access_token(mut self, access_token: Option<AccessServiceToken>) -> Self {
        self.access_token = access_token;
        self
    }

    fn endpoint(&self, path: &str) -> String {
        format!("{}{path}", self.base_url)
    }

    fn auth_header(&self) -> String {
        format!("Bearer {}", self.bearer_token)
    }

    fn append_access_headers(&self, headers: &mut Vec<(String, String)>) {
        if let Some(ref token) = self.access_token {
            headers.push(("CF-Access-Client-Id".to_owned(), token.client_id.clone()));
            headers.push((
                "CF-Access-Client-Secret".to_owned(),
                token.client_secret.clone(),
            ));
        }
    }

    fn backoff_for_attempt(&self, attempt: usize) -> Duration {
        let shift = u32::try_from(attempt).unwrap_or(4);
        let multiplier = 1_u32.checked_shl(shift).unwrap_or(16);
        self.base_backoff.saturating_mul(multiplier)
    }

    fn post_json<Req: Serialize, Resp: for<'de> Deserialize<'de>>(
        &self,
        path: &str,
        payload: &Req,
    ) -> Result<Resp, ApiError> {
        let url = self.endpoint(path);
        let auth = self.auth_header();
        let body_bytes = serde_json::to_vec(payload).map_err(|err| ApiError::InvalidJson {
            url: url.clone(),
            message: err.to_string(),
        })?;

        for attempt in 0..self.max_retries {
            let mut headers = vec![
                ("Authorization".to_owned(), auth.clone()),
                ("Content-Type".to_owned(), "application/json".to_owned()),
                ("Accept".to_owned(), "application/json".to_owned()),
            ];
            self.append_access_headers(&mut headers);
            let call_result = self.transport.send(&HttpRequest {
                method: "POST".to_owned(),
                url: url.clone(),
                headers,
                body: body_bytes.clone(),
            });

            match call_result {
                Ok(response) => {
                    let status = response.status;
                    let body = String::from_utf8_lossy(&response.body).into_owned();

                    if (200..300).contains(&status) {
                        return serde_json::from_str::<Resp>(&body).map_err(|err| {
                            ApiError::InvalidJson {
                                url: url.clone(),
                                message: err.to_string(),
                            }
                        });
                    }

                    if is_retryable_status(status) && attempt + 1 < self.max_retries {
                        thread::sleep(self.backoff_for_attempt(attempt));
                        continue;
                    }

                    return Err(ApiError::HttpStatus {
                        method: "POST",
                        url,
                        status,
                        body,
                    });
                }
                Err(err) => {
                    if attempt + 1 < self.max_retries {
                        thread::sleep(self.backoff_for_attempt(attempt));
                        continue;
                    }
                    return Err(ApiError::Transport {
                        method: "POST",
                        url,
                        message: err,
                    });
                }
            }
        }

        unreachable!("retry loop always returns on final attempt")
    }

    /// Initializes a two-phase ingest session and returns deduplicated upload URLs.
    ///
    /// # Errors
    ///
    /// Returns [`ApiError`] on transport, HTTP status, or JSON decoding failure.
    pub fn init_ingest(&self, request: &IngestInitRequest) -> Result<IngestInitResponse, ApiError> {
        self.post_json("/api/ingest/init", request)
    }

    /// Uploads a single gzipped `BenchyProfileV1` payload to an upload URL.
    ///
    /// # Errors
    ///
    /// Returns [`ApiError`] on transport or non-2xx HTTP response after retries.
    pub fn upload_profile(&self, upload_url: &str, gzip_bytes: &[u8]) -> Result<(), ApiError> {
        let auth = self.auth_header();

        for attempt in 0..self.max_retries {
            let mut headers = vec![
                ("Authorization".to_owned(), auth.clone()),
                ("Content-Type".to_owned(), "application/json".to_owned()),
                ("Content-Encoding".to_owned(), "gzip".to_owned()),
            ];
            self.append_access_headers(&mut headers);
            let call_result = self.transport.send(&HttpRequest {
                method: "PUT".to_owned(),
                url: upload_url.to_owned(),
                headers,
                body: gzip_bytes.to_vec(),
            });

            match call_result {
                Ok(response) => {
                    let status = response.status;
                    if (200..300).contains(&status) {
                        return Ok(());
                    }
                    let body = String::from_utf8_lossy(&response.body).into_owned();
                    if is_retryable_status(status) && attempt + 1 < self.max_retries {
                        thread::sleep(self.backoff_for_attempt(attempt));
                        continue;
                    }
                    return Err(ApiError::HttpStatus {
                        method: "PUT",
                        url: upload_url.to_owned(),
                        status,
                        body,
                    });
                }
                Err(err) => {
                    if attempt + 1 < self.max_retries {
                        thread::sleep(self.backoff_for_attempt(attempt));
                        continue;
                    }
                    return Err(ApiError::Transport {
                        method: "PUT",
                        url: upload_url.to_owned(),
                        message: err,
                    });
                }
            }
        }

        unreachable!("retry loop always returns on final attempt")
    }

    /// Uploads all missing profile blobs with bounded worker-thread concurrency.
    ///
    /// # Errors
    ///
    /// Returns [`ApiError::MissingProfilePayload`] if the server requests a hash absent locally,
    /// or the first upload [`ApiError`] encountered.
    pub fn upload_profiles_parallel(
        &self,
        upload_urls: &BTreeMap<String, String>,
        gzip_by_hash: &BTreeMap<String, Vec<u8>>,
        concurrency: usize,
    ) -> Result<usize, ApiError> {
        if upload_urls.is_empty() {
            return Ok(0);
        }

        let mut tasks: Vec<(&str, &[u8])> = Vec::with_capacity(upload_urls.len());
        for (hash, url) in upload_urls {
            let bytes = gzip_by_hash
                .get(hash)
                .ok_or_else(|| ApiError::MissingProfilePayload(hash.clone()))?;
            tasks.push((url.as_str(), bytes.as_slice()));
        }

        let worker_count = concurrency.clamp(1, tasks.len());
        if worker_count == 1 {
            for (url, bytes) in &tasks {
                self.upload_profile(url, bytes)?;
            }
            return Ok(tasks.len());
        }

        let next_index = Mutex::new(0_usize);
        let first_error: Mutex<Option<ApiError>> = Mutex::new(None);
        let total = tasks.len();

        thread::scope(|scope| {
            for _ in 0..worker_count {
                scope.spawn(|| {
                    loop {
                        if first_error.lock().is_ok_and(|guard| guard.is_some()) {
                            break;
                        }
                        let idx = {
                            let Ok(mut guard) = next_index.lock() else {
                                break;
                            };
                            if *guard >= total {
                                break;
                            }
                            let current = *guard;
                            *guard += 1;
                            current
                        };
                        let (url, bytes) = tasks[idx];
                        if let Err(err) = self.upload_profile(url, bytes) {
                            if let Ok(mut guard) = first_error.lock()
                                && guard.is_none()
                            {
                                *guard = Some(err);
                            }
                            break;
                        }
                    }
                });
            }
        });

        if let Some(err) = first_error.into_inner().ok().flatten() {
            return Err(err);
        }

        Ok(total)
    }

    /// Commits benchmark measurements for an active upload session.
    ///
    /// # Errors
    ///
    /// Returns [`ApiError`] on transport, HTTP status, or JSON decoding failure.
    pub fn complete_ingest(
        &self,
        request: &IngestCompleteRequest,
    ) -> Result<IngestCompleteResponse, ApiError> {
        self.post_json("/api/ingest/complete", request)
    }

    /// Marks a sharded benchmark run finalized.
    ///
    /// # Errors
    ///
    /// Returns [`ApiError`] on transport, HTTP status, or JSON decoding failure.
    pub fn finalize_ingest(
        &self,
        request: &IngestFinalizeRequest,
    ) -> Result<IngestFinalizeResponse, ApiError> {
        self.post_json("/api/ingest/finalize", request)
    }
}

const fn is_retryable_status(status: u16) -> bool {
    status == 429 || status >= 500
}
