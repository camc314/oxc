pub mod api;
pub mod auth;
pub mod cli;
pub mod commands;
pub mod context;
pub mod transport;

use std::io;

use clap::Parser;

use crate::cli::{Cli, Command};
use crate::commands::{CliError, run_finalize, run_parse, run_upload};

/// Parses CLI arguments from the process environment and executes the requested subcommand.
///
/// # Errors
///
/// Returns a [`CliError`] if the selected subcommand fails.
pub fn run() -> Result<(), CliError> {
    let cli = Cli::parse();
    let mut stdout = io::stdout().lock();
    execute(cli, &mut stdout)
}

/// Executes an already-parsed [`Cli`] invocation, writing user output to `output`.
///
/// # Errors
///
/// Returns a [`CliError`] if the selected subcommand fails.
pub fn execute<W: io::Write>(cli: Cli, output: &mut W) -> Result<(), CliError> {
    match cli.command {
        Command::Parse(args) => {
            run_parse(&args, output)?;
            Ok(())
        }
        Command::Upload(args) => {
            run_upload(&args, output)?;
            Ok(())
        }
        Command::Finalize(args) => {
            run_finalize(&args, output)?;
            Ok(())
        }
    }
}

#[cfg(test)]
mod tests {
    use std::collections::BTreeMap;
    use std::fs;
    use std::io::Read;
    use std::path::PathBuf;
    use std::sync::{Arc, Mutex};
    use std::time::{Duration, SystemTime, UNIX_EPOCH};

    use flate2::read::GzDecoder;
    use serde_json::{Value, json};

    use crate::api::{
        AccessServiceToken, ApiError, BenchyClient, IngestCompleteRequest, IngestInitRequest,
        IngestInitResponse,
    };
    use crate::auth::{AuthOptions, build_oidc_request_url, resolve_auth_token_with_transport};
    use crate::cli::{FinalizeArgs, FinalizeStatus, ParseArgs, UploadArgs, parse_shard_list};
    use crate::commands::{execute_finalize_with_client, execute_upload_with_client, run_parse};
    use crate::context::{
        UploadContext, parse_github_event_json, parse_github_remote_url, parse_pr_number_from_ref,
    };
    use crate::transport::{HttpRequest, HttpResponse, HttpTransport};

    type MockHandler =
        Box<dyn Fn(usize, &HttpRequest) -> Result<HttpResponse, String> + Send + Sync>;

    struct MockTransport {
        handler: MockHandler,
        recorded: Mutex<Vec<HttpRequest>>,
    }

    impl MockTransport {
        fn new<F>(handler: F) -> Self
        where
            F: Fn(usize, &HttpRequest) -> Result<HttpResponse, String> + Send + Sync + 'static,
        {
            Self {
                handler: Box::new(handler),
                recorded: Mutex::new(Vec::new()),
            }
        }

        fn recorded(&self) -> Vec<HttpRequest> {
            self.recorded.lock().expect("lock recorded").clone()
        }
    }

    impl HttpTransport for MockTransport {
        fn send(&self, request: &HttpRequest) -> Result<HttpResponse, String> {
            let index = {
                let mut guard = self.recorded.lock().expect("lock recorded");
                let idx = guard.len();
                guard.push(request.clone());
                idx
            };
            (self.handler)(index, request)
        }
    }

    fn header_value<'a>(request: &'a HttpRequest, name: &str) -> Option<&'a str> {
        request
            .headers
            .iter()
            .find(|(key, _)| key.eq_ignore_ascii_case(name))
            .map(|(_, value)| value.as_str())
    }

    fn make_temp_profile_folder(label: &str) -> PathBuf {
        let nanos = SystemTime::now()
            .duration_since(UNIX_EPOCH)
            .expect("clock")
            .as_nanos();
        let dir = std::env::temp_dir().join(format!("benchy_cli_{label}_{nanos}"));
        fs::create_dir_all(&dir).expect("create temp folder");

        let bench_one = "\
events: Ir I1mr ILmr Dr D1mr DLmr Dw D1mw DLmw
positions: line
pid: 201
# codspeed: benches/parser.rs::parser[antd.js]
ob=/target/parser
fl=crates/oxc_parser/src/lib.rs
fn=__codspeed_root_frame__
1 0 0 0 0 0 0 0 0 0
cfn=_ZN10oxc_parser5parse17h1111111111111111E
calls=1 10
1 2500 10 2 800 5 1 400 2 0
fn=_ZN10oxc_parser5parse17h1111111111111111E
10 2500 10 2 800 5 1 400 2 0
";
        let bench_two = "\
events: Ir I1mr ILmr Dr D1mr DLmr Dw D1mw DLmw
positions: line
pid: 202
# codspeed: benches/lexer.rs::lexer[react.js]
ob=/target/lexer
fl=crates/oxc_parser/src/lexer.rs
fn=__codspeed_root_frame__
1 0 0 0 0 0 0 0 0 0
cfn=_ZN10oxc_parser5lexer17h2222222222222222E
calls=1 20
1 1200 4 1 300 2 0 100 1 0
fn=_ZN10oxc_parser5lexer17h2222222222222222E
20 1200 4 1 300 2 0 100 1 0
";
        fs::write(dir.join("callgrind.201.out"), bench_one).expect("write profile 1");
        fs::write(dir.join("callgrind.202.out"), bench_two).expect("write profile 2");
        dir
    }

    fn sample_upload_context() -> UploadContext {
        UploadContext {
            repository: "oxc-project/oxc".to_owned(),
            commit_sha: "abcdef1234567890".to_owned(),
            commit_message: "perf(parser): inline trivia check".to_owned(),
            author: "camc314".to_owned(),
            branch: "perf/parser".to_owned(),
            pr_number: Some(42),
            pr_title: Some("Inline trivia check".to_owned()),
            base_ref: Some("main".to_owned()),
            merge_base_sha: Some("0000111122223333".to_owned()),
            github_run_id: "12345678".to_owned(),
            github_job_id: Some("job-parser".to_owned()),
        }
    }

    fn sample_upload_args(folder: PathBuf) -> UploadArgs {
        UploadArgs {
            profile_folder: folder,
            api_url: "https://benchy.voidzero.dev".to_owned(),
            token: Some("test-token".to_owned()),
            oidc_audience: None,
            cf_access_client_id: None,
            cf_access_client_secret: None,
            repository: Some("oxc-project/oxc".to_owned()),
            commit_sha: None,
            commit_message: None,
            author: None,
            branch: None,
            pr_number: None,
            pr_title: None,
            base_ref: None,
            merge_base_sha: None,
            github_run_id: None,
            github_job_id: None,
            shard: "parser".to_owned(),
            expected_shards: vec![r#"["parser","linter"]"#.to_owned()],
            concurrency: 2,
            dry_run: false,
            json: true,
        }
    }

    #[test]
    fn parses_shard_lists_from_csv_json_and_repeated_flags() {
        let input = vec![
            "parser, linter".to_owned(),
            r#"["codegen", "parser", "transformer"]"#.to_owned(),
            "  minifier  ".to_owned(),
        ];
        assert_eq!(
            parse_shard_list(&input),
            vec!["parser", "linter", "codegen", "transformer", "minifier"]
        );
    }

    #[test]
    fn parses_git_remote_urls_and_github_event_metadata() {
        assert_eq!(
            parse_github_remote_url("git@github.com:oxc-project/oxc.git").as_deref(),
            Some("oxc-project/oxc")
        );
        assert_eq!(
            parse_github_remote_url("https://github.com/rolldown/rolldown.git").as_deref(),
            Some("rolldown/rolldown")
        );
        assert_eq!(parse_pr_number_from_ref("refs/pull/4821/merge"), Some(4821));

        let event = parse_github_event_json(
            r#"{
                "pull_request": {
                    "number": 9142,
                    "title": "perf(parser): fast identifier scan",
                    "base": { "ref": "main", "sha": "1111111111111111" },
                    "head": { "ref": "perf/lexer", "sha": "2222222222222222" }
                }
            }"#,
        );
        assert_eq!(event.pr_number, Some(9142));
        assert_eq!(
            event.pr_title.as_deref(),
            Some("perf(parser): fast identifier scan")
        );
        assert_eq!(event.base_ref.as_deref(), Some("main"));
        assert_eq!(event.head_sha.as_deref(), Some("2222222222222222"));
    }

    #[test]
    fn resolves_static_and_github_oidc_tokens() {
        let transport = MockTransport::new(|_idx, req| {
            assert_eq!(req.method, "GET");
            assert_eq!(
                header_value(req, "authorization"),
                Some("Bearer gh-actions-req-token")
            );
            assert!(
                req.url
                    .contains("audience=https%3A%2F%2Fbenchy.voidzero.dev")
            );
            Ok(HttpResponse {
                status: 200,
                body: br#"{"value":"header.payload.signature"}"#.to_vec(),
            })
        });

        let static_token = resolve_auth_token_with_transport(
            &AuthOptions {
                static_token: Some("benchy_live_123".to_owned()),
                oidc_audience: "https://benchy.voidzero.dev".to_owned(),
                oidc_request_url: None,
                oidc_request_token: None,
            },
            &transport,
        )
        .expect("static token");
        assert_eq!(static_token, "benchy_live_123");

        assert_eq!(
            build_oidc_request_url("https://oidc.local/token?foo=1", "https://benchy.dev"),
            "https://oidc.local/token?foo=1&audience=https%3A%2F%2Fbenchy.dev"
        );

        let jwt = resolve_auth_token_with_transport(
            &AuthOptions {
                static_token: None,
                oidc_audience: "https://benchy.voidzero.dev".to_owned(),
                oidc_request_url: Some(
                    "https://token.actions.githubusercontent.com/oidc?v=2".to_owned(),
                ),
                oidc_request_token: Some("gh-actions-req-token".to_owned()),
            },
            &transport,
        )
        .expect("oidc token");
        assert_eq!(jwt, "header.payload.signature");
        assert_eq!(transport.recorded().len(), 1);
    }

    #[test]
    fn parse_command_writes_json_summary_and_profiles() {
        let folder = make_temp_profile_folder("parse_cmd");
        let out_dir = folder.join("exported");
        let mut output = Vec::new();

        let summaries = run_parse(
            &ParseArgs {
                profile_folder: folder.clone(),
                json: true,
                out_dir: Some(out_dir.clone()),
                gzip: true,
            },
            &mut output,
        )
        .expect("run_parse");

        assert_eq!(summaries.len(), 2);
        let parsed_stdout: Value = serde_json::from_slice(&output).expect("valid stdout json");
        assert_eq!(parsed_stdout.as_array().map(Vec::len), Some(2));
        for item in &summaries {
            let exported = out_dir.join(format!("{}.json.gz", item.profile_hash));
            assert!(exported.exists(), "missing exported gzip profile");
        }

        let _ = fs::remove_dir_all(&folder);
    }

    #[test]
    fn upload_command_performs_deduplicated_two_phase_ingest_with_retry() {
        let folder = make_temp_profile_folder("upload_cmd");
        let transport = Arc::new(MockTransport::new(|idx, req| match idx {
            0 => {
                assert_eq!(req.method, "POST");
                assert_eq!(req.url, "https://benchy.voidzero.dev/api/ingest/init");
                let init_req: IngestInitRequest =
                    serde_json::from_slice(&req.body).expect("parse init request");
                assert_eq!(init_req.repository, "oxc-project/oxc");
                assert_eq!(init_req.shard, "parser");
                assert_eq!(init_req.profile_hashes.len(), 2);

                let first_hash = init_req.profile_hashes[0].clone();
                let mut upload_urls = BTreeMap::new();
                upload_urls.insert(
                    first_hash.clone(),
                    format!("https://benchy.voidzero.dev/api/ingest/upload/up_1/{first_hash}"),
                );
                let resp = IngestInitResponse {
                    upload_id: "up_1".to_owned(),
                    run_id: "run_99".to_owned(),
                    upload_urls,
                };
                Ok(HttpResponse {
                    status: 200,
                    body: serde_json::to_vec(&resp).expect("serialize init resp"),
                })
            }
            1 => Ok(HttpResponse {
                status: 503,
                body: br#"{"error":"temporary overload"}"#.to_vec(),
            }),
            2 => {
                assert_eq!(req.method, "PUT");
                assert_eq!(header_value(req, "content-encoding"), Some("gzip"));
                let mut decoder = GzDecoder::new(req.body.as_slice());
                let mut json_text = String::new();
                decoder.read_to_string(&mut json_text).expect("valid gzip");
                let profile_json: Value =
                    serde_json::from_str(&json_text).expect("valid BenchyProfileV1");
                assert_eq!(profile_json["version"], json!(1));
                Ok(HttpResponse {
                    status: 200,
                    body: br#"{"ok":true}"#.to_vec(),
                })
            }
            3 => {
                assert_eq!(req.method, "POST");
                assert_eq!(req.url, "https://benchy.voidzero.dev/api/ingest/complete");
                let complete_req: IngestCompleteRequest =
                    serde_json::from_slice(&req.body).expect("parse complete");
                assert_eq!(complete_req.upload_id, "up_1");
                assert_eq!(complete_req.measurements.len(), 2);
                Ok(HttpResponse {
                    status: 200,
                    body: br#"{"runId":"run_99","shard":"parser","storedCount":2,"runStatus":"in_progress"}"#
                        .to_vec(),
                })
            }
            _ => panic!("unexpected request index {idx}"),
        }));

        let client = BenchyClient::with_transport(
            "https://benchy.voidzero.dev",
            "test-token".to_owned(),
            Arc::clone(&transport) as Arc<dyn HttpTransport>,
            3,
            Duration::from_millis(1),
        )
        .with_access_token(Some(AccessServiceToken {
            client_id: "cf-id.access".to_owned(),
            client_secret: "cf-secret-value".to_owned(),
        }));
        let (summary, complete_resp) = execute_upload_with_client(
            &client,
            &sample_upload_context(),
            &sample_upload_args(folder.clone()),
        )
        .expect("upload flow");
        assert_eq!(summary.benchmark_count, 2);
        assert_eq!(summary.unique_profiles, 2);
        assert_eq!(summary.uploaded_profiles, 1);
        assert_eq!(summary.deduplicated_profiles, 1);
        assert_eq!(complete_resp.stored_count, 2);

        let recorded = transport.recorded();
        assert_eq!(recorded.len(), 4);
        assert_eq!(
            header_value(&recorded[0], "authorization"),
            Some("Bearer test-token")
        );
        for request in &recorded {
            assert_eq!(
                header_value(request, "cf-access-client-id"),
                Some("cf-id.access")
            );
            assert_eq!(
                header_value(request, "cf-access-client-secret"),
                Some("cf-secret-value")
            );
        }

        let _ = fs::remove_dir_all(&folder);
    }

    #[test]
    fn rejects_partial_cloudflare_access_credentials() {
        let only_id = AccessServiceToken::from_options(Some("id-only"), None);
        assert!(matches!(
            only_id,
            Err(ApiError::IncompleteAccessCredentials)
        ));

        let only_secret = AccessServiceToken::from_options(Some("   "), Some("secret-only"));
        assert!(matches!(
            only_secret,
            Err(ApiError::IncompleteAccessCredentials)
        ));

        let neither = AccessServiceToken::from_options(None, None).expect("empty is ok");
        assert!(neither.is_none());
    }

    #[test]
    fn finalize_command_sends_skipped_and_failed_shards() {
        let transport = Arc::new(MockTransport::new(|_idx, req| {
            assert_eq!(req.method, "POST");
            assert_eq!(req.url, "https://benchy.voidzero.dev/api/ingest/finalize");
            let body: Value = serde_json::from_slice(&req.body).expect("valid finalize json");
            assert_eq!(body["repository"], json!("oxc-project/oxc"));
            assert_eq!(body["githubRunId"], json!("99887766"));
            assert_eq!(body["status"], json!("completed"));
            assert_eq!(body["skippedShards"], json!(["minifier", "codegen"]));
            assert_eq!(body["failedShards"], json!(["transformer"]));
            Ok(HttpResponse {
                status: 200,
                body: br#"{"runId":"run_55","status":"completed","completedShards":7,"totalShards":10}"#
                    .to_vec(),
            })
        }));

        let client = BenchyClient::with_transport(
            "https://benchy.voidzero.dev",
            "repo-secret".to_owned(),
            Arc::clone(&transport) as Arc<dyn HttpTransport>,
            1,
            Duration::from_millis(1),
        );
        let mut output = Vec::new();
        let args = FinalizeArgs {
            api_url: "https://benchy.voidzero.dev".to_owned(),
            token: Some("repo-secret".to_owned()),
            oidc_audience: None,
            cf_access_client_id: None,
            cf_access_client_secret: None,
            repository: Some("oxc-project/oxc".to_owned()),
            github_run_id: "99887766".to_owned(),
            status: FinalizeStatus::Completed,
            skipped_shards: vec!["minifier,codegen".to_owned()],
            failed_shards: vec![r#"["transformer"]"#.to_owned()],
            json: true,
        };

        let response = execute_finalize_with_client(&client, "oxc-project/oxc", &args, &mut output)
            .expect("finalize");
        assert_eq!(response.run_id, "run_55");
        assert_eq!(response.completed_shards, 7);
        assert_eq!(response.total_shards, 10);
        assert_eq!(transport.recorded().len(), 1);
    }
}
