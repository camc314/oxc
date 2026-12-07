use std::collections::BTreeSet;
use std::path::PathBuf;

use clap::{Args, Parser, Subcommand, ValueEnum};

#[derive(Debug, Parser)]
#[command(
    name = "benchy",
    version,
    about = "Deterministic CPU simulation benchmark parser and uploader for Benchy"
)]
pub struct Cli {
    #[command(subcommand)]
    pub command: Command,
}

#[derive(Debug, Subcommand)]
pub enum Command {
    /// Parse a CodSpeed/Valgrind Callgrind profile folder locally and inspect metrics.
    Parse(ParseArgs),
    /// Parse a Callgrind profile folder and upload measurements + profiles via two-phase ingest.
    Upload(Box<UploadArgs>),
    /// Mark a sharded benchmark run finalized on the Benchy API.
    Finalize(FinalizeArgs),
}

#[derive(Debug, Clone, Args)]
pub struct ParseArgs {
    /// Path to the profile folder produced by codspeed/valgrind.
    #[arg(long)]
    pub profile_folder: PathBuf,

    /// Emit machine-readable JSON instead of a summary table.
    #[arg(long, default_value_t = false)]
    pub json: bool,

    /// Optional directory where canonical `BenchyProfileV1` files will be written.
    #[arg(long)]
    pub out_dir: Option<PathBuf>,

    /// Compress files written to --out-dir with gzip (.json.gz).
    #[arg(long, default_value_t = false)]
    pub gzip: bool,
}

#[derive(Debug, Clone, Args)]
pub struct UploadArgs {
    /// Path to the profile folder produced by codspeed/valgrind.
    #[arg(long)]
    pub profile_folder: PathBuf,

    /// Base URL of the Benchy Worker API (e.g. <https://benchy.voidzero.dev>).
    #[arg(long, env = "BENCHY_API_URL")]
    pub api_url: String,

    /// Static repository ingest token (optional when GitHub Actions OIDC is available).
    #[arg(long, env = "BENCHY_TOKEN")]
    pub token: Option<String>,

    /// OIDC audience claim to request from GitHub Actions (defaults to --api-url).
    #[arg(long, env = "BENCHY_OIDC_AUDIENCE")]
    pub oidc_audience: Option<String>,

    /// Cloudflare Access service token client ID (when the Benchy deployment is behind Access).
    #[arg(long, env = "CF_ACCESS_CLIENT_ID")]
    pub cf_access_client_id: Option<String>,

    /// Cloudflare Access service token client secret (when the Benchy deployment is behind Access).
    #[arg(long, env = "CF_ACCESS_CLIENT_SECRET")]
    pub cf_access_client_secret: Option<String>,

    /// Repository full name in owner/name format (defaults to `GITHUB_REPOSITORY` or git origin).
    #[arg(long, env = "GITHUB_REPOSITORY")]
    pub repository: Option<String>,

    /// Head commit SHA (defaults to PR head SHA, `GITHUB_SHA`, or git HEAD).
    #[arg(long)]
    pub commit_sha: Option<String>,

    /// Commit message summary (defaults to git log -1).
    #[arg(long)]
    pub commit_message: Option<String>,

    /// Commit/run author (defaults to `GITHUB_ACTOR` or git log -1).
    #[arg(long)]
    pub author: Option<String>,

    /// Branch name (defaults to `GITHUB_HEAD_REF`, `GITHUB_REF_NAME`, or git branch).
    #[arg(long)]
    pub branch: Option<String>,

    /// Pull request number (auto-detected from `GITHUB_EVENT_PATH` or `GITHUB_REF` when omitted).
    #[arg(long)]
    pub pr_number: Option<u64>,

    /// Pull request title (auto-detected from `GITHUB_EVENT_PATH` when omitted).
    #[arg(long)]
    pub pr_title: Option<String>,

    /// Base branch ref for PR comparisons (defaults to `GITHUB_BASE_REF` or PR base ref).
    #[arg(long)]
    pub base_ref: Option<String>,

    /// Merge-base commit SHA (auto-detected via git merge-base or PR base SHA when omitted).
    #[arg(long)]
    pub merge_base_sha: Option<String>,

    /// GitHub Actions workflow run ID (defaults to `GITHUB_RUN_ID` or local-<short-sha>).
    #[arg(long, env = "GITHUB_RUN_ID")]
    pub github_run_id: Option<String>,

    /// GitHub Actions job ID (defaults to `GITHUB_JOB`).
    #[arg(long, env = "GITHUB_JOB")]
    pub github_job_id: Option<String>,

    /// Shard name for matrix runs (e.g. parser, linter, default).
    #[arg(long, default_value = "default")]
    pub shard: String,

    /// Expected shard names (comma-separated, repeated, or JSON string array).
    #[arg(long = "expected-shards")]
    pub expected_shards: Vec<String>,

    /// Maximum concurrent profile PUT uploads to R2.
    #[arg(long, default_value_t = 4)]
    pub concurrency: usize,

    /// Parse and print the ingest plan without making HTTP requests.
    #[arg(long, default_value_t = false)]
    pub dry_run: bool,

    /// Emit machine-readable JSON output.
    #[arg(long, default_value_t = false)]
    pub json: bool,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, ValueEnum)]
pub enum FinalizeStatus {
    Completed,
    Failed,
    Cancelled,
}

impl FinalizeStatus {
    #[must_use]
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Completed => "completed",
            Self::Failed => "failed",
            Self::Cancelled => "cancelled",
        }
    }
}

#[derive(Debug, Clone, Args)]
pub struct FinalizeArgs {
    /// Base URL of the Benchy Worker API.
    #[arg(long, env = "BENCHY_API_URL")]
    pub api_url: String,

    /// Static repository ingest token (optional when GitHub Actions OIDC is available).
    #[arg(long, env = "BENCHY_TOKEN")]
    pub token: Option<String>,

    /// OIDC audience claim to request from GitHub Actions (defaults to --api-url).
    #[arg(long, env = "BENCHY_OIDC_AUDIENCE")]
    pub oidc_audience: Option<String>,

    /// Cloudflare Access service token client ID (when the Benchy deployment is behind Access).
    #[arg(long, env = "CF_ACCESS_CLIENT_ID")]
    pub cf_access_client_id: Option<String>,

    /// Cloudflare Access service token client secret (when the Benchy deployment is behind Access).
    #[arg(long, env = "CF_ACCESS_CLIENT_SECRET")]
    pub cf_access_client_secret: Option<String>,

    /// Repository full name in owner/name format (defaults to `GITHUB_REPOSITORY` or git origin).
    #[arg(long, env = "GITHUB_REPOSITORY")]
    pub repository: Option<String>,

    /// GitHub Actions workflow run ID to finalize.
    #[arg(long, env = "GITHUB_RUN_ID")]
    pub github_run_id: String,

    /// Final status for the benchmark run.
    #[arg(long, value_enum, default_value_t = FinalizeStatus::Completed)]
    pub status: FinalizeStatus,

    /// Shards skipped by path filters (comma-separated, repeated, or JSON string array).
    #[arg(long = "skipped-shards")]
    pub skipped_shards: Vec<String>,

    /// Shards whose jobs failed (comma-separated, repeated, or JSON string array).
    #[arg(long = "failed-shards")]
    pub failed_shards: Vec<String>,

    /// Emit machine-readable JSON output.
    #[arg(long, default_value_t = false)]
    pub json: bool,
}

/// Parses shard lists supplied as comma-separated values, repeated flags, or JSON arrays.
#[must_use]
pub fn parse_shard_list(raw_values: &[String]) -> Vec<String> {
    let mut seen = BTreeSet::new();
    let mut ordered = Vec::new();

    for raw in raw_values {
        let trimmed = raw.trim();
        if trimmed.is_empty() {
            continue;
        }
        if trimmed.starts_with('[')
            && let Ok(parsed_json) = serde_json::from_str::<Vec<String>>(trimmed)
        {
            for entry in parsed_json {
                let candidate = entry.trim();
                if !candidate.is_empty() && seen.insert(candidate.to_owned()) {
                    ordered.push(candidate.to_owned());
                }
            }
            continue;
        }
        for part in trimmed.split(',') {
            let candidate = part.trim();
            if !candidate.is_empty() && seen.insert(candidate.to_owned()) {
                ordered.push(candidate.to_owned());
            }
        }
    }

    ordered
}
