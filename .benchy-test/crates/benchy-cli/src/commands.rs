use std::collections::BTreeMap;
use std::fs;
use std::io::Write;
use std::path::Path;

use benchy_callgrind::{
    FolderParseError, ParsedBenchmark, encode_profile_json, parse_profile_folder,
};
use serde::Serialize;
use thiserror::Error;

use crate::api::{
    AccessServiceToken, ApiError, BenchyClient, IngestCompleteRequest, IngestCompleteResponse,
    IngestFinalizeRequest, IngestFinalizeResponse, IngestInitRequest, IngestMeasurementPayload,
};
use crate::auth::{AuthError, AuthOptions, resolve_auth_token};
use crate::cli::{FinalizeArgs, ParseArgs, UploadArgs, parse_shard_list};
use crate::context::{ContextError, UploadContext, resolve_repository, resolve_upload_context};

#[derive(Debug, Error)]
pub enum CliError {
    #[error("failed to parse Callgrind profiles: {0}")]
    FolderParse(#[from] FolderParseError),
    #[error("I/O error: {0}")]
    Io(#[from] std::io::Error),
    #[error("JSON serialization error: {0}")]
    Json(#[from] serde_json::Error),
    #[error("authentication error: {0}")]
    Auth(#[from] AuthError),
    #[error("CI/git context error: {0}")]
    Context(#[from] ContextError),
    #[error("Benchy API error: {0}")]
    Api(#[from] ApiError),
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct ParsedBenchmarkSummary {
    pub uri: String,
    pub name: String,
    pub group: String,
    pub file_path: Option<String>,
    pub cycles: u64,
    pub estimated_ns: f64,
    pub ir: u64,
    pub l1_misses: u64,
    pub ll_misses: u64,
    pub profile_hash: String,
    pub profile_gzip_bytes: usize,
}

#[derive(Debug, Serialize)]
#[serde(rename_all = "camelCase")]
pub struct UploadSummary {
    pub dry_run: bool,
    pub run_id: Option<String>,
    pub shard: String,
    pub benchmark_count: usize,
    pub unique_profiles: usize,
    pub uploaded_profiles: usize,
    pub deduplicated_profiles: usize,
    pub run_status: Option<String>,
}

fn summarize_benchmark(item: &ParsedBenchmark) -> ParsedBenchmarkSummary {
    ParsedBenchmarkSummary {
        uri: item.uri.clone(),
        name: item.name.clone(),
        group: item.group.clone(),
        file_path: item.file_path.clone(),
        cycles: item.metrics.cycles,
        estimated_ns: item.metrics.estimated_ns,
        ir: item.metrics.ir,
        l1_misses: item.metrics.l1_misses,
        ll_misses: item.metrics.ll_misses,
        profile_hash: item.profile_hash.clone(),
        profile_gzip_bytes: item.profile_gzip.len(),
    }
}

fn write_profiles_to_dir(
    benchmarks: &[ParsedBenchmark],
    out_dir: &Path,
    gzip: bool,
) -> Result<(), CliError> {
    fs::create_dir_all(out_dir)?;
    for benchmark in benchmarks {
        let ext = if gzip { "json.gz" } else { "json" };
        let path = out_dir.join(format!("{}.{ext}", benchmark.profile_hash));
        if gzip {
            fs::write(path, &benchmark.profile_gzip)?;
        } else {
            let json_bytes = encode_profile_json(&benchmark.profile)?;
            fs::write(path, json_bytes)?;
        }
    }
    Ok(())
}

fn format_duration_ns(ns: f64) -> String {
    if ns >= 1_000_000_000.0 {
        format!("{:.3} s", ns / 1_000_000_000.0)
    } else if ns >= 1_000_000.0 {
        format!("{:.3} ms", ns / 1_000_000.0)
    } else if ns >= 1_000.0 {
        format!("{:.2} us", ns / 1_000.0)
    } else {
        format!("{ns:.1} ns")
    }
}

/// Parses a Callgrind profile folder locally, optionally writes profiles to disk, and prints results.
///
/// # Errors
///
/// Returns a [`CliError`] if folder scanning, Callgrind parsing, or output writing fails.
pub fn run_parse<W: Write>(
    args: &ParseArgs,
    output: &mut W,
) -> Result<Vec<ParsedBenchmarkSummary>, CliError> {
    let benchmarks = parse_profile_folder(&args.profile_folder)?;

    if let Some(ref out_dir) = args.out_dir {
        write_profiles_to_dir(&benchmarks, out_dir, args.gzip)?;
    }

    let summaries: Vec<ParsedBenchmarkSummary> =
        benchmarks.iter().map(summarize_benchmark).collect();

    if args.json {
        writeln!(output, "{}", serde_json::to_string_pretty(&summaries)?)?;
    } else {
        writeln!(
            output,
            "{:<52} {:>14} {:>12} {:>12} {:>10}",
            "BENCHMARK", "CYCLES", "EST. TIME", "GZIP", "HASH"
        )?;
        for item in &summaries {
            let short_hash: String = item.profile_hash.chars().take(10).collect();
            writeln!(
                output,
                "{:<52} {:>14} {:>12} {:>10} B {:>10}",
                item.uri,
                item.cycles,
                format_duration_ns(item.estimated_ns),
                item.profile_gzip_bytes,
                short_hash
            )?;
        }
    }

    Ok(summaries)
}

fn build_ingest_payloads(
    benchmarks: &[ParsedBenchmark],
) -> (
    Vec<String>,
    BTreeMap<String, Vec<u8>>,
    Vec<IngestMeasurementPayload>,
) {
    let mut gzip_by_hash: BTreeMap<String, Vec<u8>> = BTreeMap::new();
    let mut measurements = Vec::with_capacity(benchmarks.len());

    for item in benchmarks {
        gzip_by_hash
            .entry(item.profile_hash.clone())
            .or_insert_with(|| item.profile_gzip.clone());

        measurements.push(IngestMeasurementPayload {
            uri: item.uri.clone(),
            name: item.name.clone(),
            group: item.group.clone(),
            file_path: item.file_path.clone(),
            events: item.events,
            metrics: item.metrics,
            profile_hash: item.profile_hash.clone(),
        });
    }

    let unique_hashes: Vec<String> = gzip_by_hash.keys().cloned().collect();
    (unique_hashes, gzip_by_hash, measurements)
}

fn build_init_request(
    context: &UploadContext,
    args: &UploadArgs,
    profile_hashes: Vec<String>,
) -> IngestInitRequest {
    let expected = parse_shard_list(&args.expected_shards);
    let expected_shards = if expected.is_empty() {
        None
    } else {
        Some(expected)
    };

    IngestInitRequest {
        repository: context.repository.clone(),
        commit_sha: context.commit_sha.clone(),
        commit_message: context.commit_message.clone(),
        author: context.author.clone(),
        branch: context.branch.clone(),
        pr_number: context.pr_number,
        pr_title: context.pr_title.clone(),
        base_ref: context.base_ref.clone(),
        merge_base_sha: context.merge_base_sha.clone(),
        github_run_id: context.github_run_id.clone(),
        github_job_id: context.github_job_id.clone(),
        shard: args.shard.clone(),
        expected_shards,
        mode: "simulation".to_owned(),
        profile_hashes,
    }
}

/// Runs the two-phase upload pipeline using a pre-constructed [`BenchyClient`] and [`UploadContext`].
///
/// # Errors
///
/// Returns a [`CliError`] if profile parsing or any API step fails.
pub fn execute_upload_with_client(
    client: &BenchyClient,
    context: &UploadContext,
    args: &UploadArgs,
) -> Result<(UploadSummary, IngestCompleteResponse), CliError> {
    let benchmarks = parse_profile_folder(&args.profile_folder)?;
    let (unique_hashes, gzip_by_hash, measurements) = build_ingest_payloads(&benchmarks);
    let unique_count = unique_hashes.len();

    let init_request = build_init_request(context, args, unique_hashes);
    let init_response = client.init_ingest(&init_request)?;

    let uploaded_count = client.upload_profiles_parallel(
        &init_response.upload_urls,
        &gzip_by_hash,
        args.concurrency,
    )?;
    let deduplicated_count = unique_count.saturating_sub(uploaded_count);

    let complete_response = client.complete_ingest(&IngestCompleteRequest {
        upload_id: init_response.upload_id,
        measurements,
    })?;

    let summary = UploadSummary {
        dry_run: false,
        run_id: Some(complete_response.run_id.clone()),
        shard: complete_response.shard.clone(),
        benchmark_count: benchmarks.len(),
        unique_profiles: unique_count,
        uploaded_profiles: uploaded_count,
        deduplicated_profiles: deduplicated_count,
        run_status: Some(complete_response.run_status.clone()),
    };

    Ok((summary, complete_response))
}

/// Parses a Callgrind profile folder and uploads measurements and deduplicated profiles to Benchy.
///
/// # Errors
///
/// Returns a [`CliError`] on profile parsing, CI context resolution, auth, or API failure.
pub fn run_upload<W: Write>(args: &UploadArgs, output: &mut W) -> Result<UploadSummary, CliError> {
    let context = resolve_upload_context(args)?;

    if args.dry_run {
        let benchmarks = parse_profile_folder(&args.profile_folder)?;
        let (unique_hashes, _, _) = build_ingest_payloads(&benchmarks);
        let summary = UploadSummary {
            dry_run: true,
            run_id: None,
            shard: args.shard.clone(),
            benchmark_count: benchmarks.len(),
            unique_profiles: unique_hashes.len(),
            uploaded_profiles: 0,
            deduplicated_profiles: 0,
            run_status: None,
        };
        write_upload_summary(&summary, args.json, output)?;
        return Ok(summary);
    }

    let auth_options = AuthOptions::from_env(
        args.token.as_deref(),
        args.oidc_audience.as_deref(),
        &args.api_url,
    );
    let bearer_token = resolve_auth_token(&auth_options)?;
    let access_token = AccessServiceToken::from_options(
        args.cf_access_client_id.as_deref(),
        args.cf_access_client_secret.as_deref(),
    )?;
    let client = BenchyClient::new(&args.api_url, bearer_token).with_access_token(access_token);
    let (summary, _) = execute_upload_with_client(&client, &context, args)?;

    write_upload_summary(&summary, args.json, output)?;
    Ok(summary)
}

fn write_upload_summary<W: Write>(
    summary: &UploadSummary,
    as_json: bool,
    output: &mut W,
) -> Result<(), CliError> {
    if as_json {
        writeln!(output, "{}", serde_json::to_string_pretty(summary)?)?;
    } else if summary.dry_run {
        writeln!(
            output,
            "Dry run complete: parsed {} benchmarks ({} unique profiles) for shard '{}'",
            summary.benchmark_count, summary.unique_profiles, summary.shard
        )?;
    } else {
        writeln!(
            output,
            "Uploaded {} benchmarks for shard '{}' (run {}, status: {}, uploaded {} / deduplicated {} profiles)",
            summary.benchmark_count,
            summary.shard,
            summary.run_id.as_deref().unwrap_or("unknown"),
            summary.run_status.as_deref().unwrap_or("unknown"),
            summary.uploaded_profiles,
            summary.deduplicated_profiles
        )?;
    }
    Ok(())
}

/// Finalizes a sharded benchmark run via `POST /api/ingest/finalize`.
///
/// # Errors
///
/// Returns a [`CliError`] on repository resolution, auth, or API failure.
pub fn run_finalize<W: Write>(
    args: &FinalizeArgs,
    output: &mut W,
) -> Result<IngestFinalizeResponse, CliError> {
    let repository = resolve_repository(args.repository.as_deref())?;
    let auth_options = AuthOptions::from_env(
        args.token.as_deref(),
        args.oidc_audience.as_deref(),
        &args.api_url,
    );
    let bearer_token = resolve_auth_token(&auth_options)?;
    let access_token = AccessServiceToken::from_options(
        args.cf_access_client_id.as_deref(),
        args.cf_access_client_secret.as_deref(),
    )?;
    let client = BenchyClient::new(&args.api_url, bearer_token).with_access_token(access_token);
    execute_finalize_with_client(&client, &repository, args, output)
}

/// Finalizes a sharded benchmark run using a pre-constructed [`BenchyClient`].
///
/// # Errors
///
/// Returns a [`CliError`] on API or output writing failure.
pub fn execute_finalize_with_client<W: Write>(
    client: &BenchyClient,
    repository: &str,
    args: &FinalizeArgs,
    output: &mut W,
) -> Result<IngestFinalizeResponse, CliError> {
    let response = client.finalize_ingest(&IngestFinalizeRequest {
        repository: repository.to_owned(),
        github_run_id: args.github_run_id.clone(),
        status: args.status.as_str().to_owned(),
        skipped_shards: parse_shard_list(&args.skipped_shards),
        failed_shards: parse_shard_list(&args.failed_shards),
    })?;

    if args.json {
        writeln!(output, "{}", serde_json::to_string_pretty(&response)?)?;
    } else {
        writeln!(
            output,
            "Finalized run {} with status '{}' ({}/{} shards completed)",
            response.run_id, response.status, response.completed_shards, response.total_shards
        )?;
    }

    Ok(response)
}
