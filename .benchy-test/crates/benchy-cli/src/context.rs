use std::env;
use std::fs;
use std::path::Path;
use std::process::Command;

use serde::Deserialize;
use thiserror::Error;

use crate::cli::UploadArgs;

#[derive(Debug, Error)]
pub enum ContextError {
    #[error("unable to determine repository (pass --repository or set GITHUB_REPOSITORY)")]
    MissingRepository,
    #[error("unable to determine commit SHA (pass --commit-sha or run inside a git checkout)")]
    MissingCommitSha,
    #[error("unable to determine branch name (pass --branch or run inside a git checkout)")]
    MissingBranch,
}

#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct GitHubEventMetadata {
    pub pr_number: Option<u64>,
    pub pr_title: Option<String>,
    pub base_ref: Option<String>,
    pub base_sha: Option<String>,
    pub head_ref: Option<String>,
    pub head_sha: Option<String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct UploadContext {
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
}

#[derive(Debug, Deserialize)]
struct RawGitHubEvent {
    number: Option<u64>,
    pull_request: Option<RawPullRequest>,
}

#[derive(Debug, Deserialize)]
struct RawPullRequest {
    number: Option<u64>,
    title: Option<String>,
    base: Option<RawGitRef>,
    head: Option<RawGitRef>,
}

#[derive(Debug, Deserialize)]
struct RawGitRef {
    #[serde(rename = "ref")]
    git_ref: Option<String>,
    sha: Option<String>,
}

/// Parses pull request metadata from a GitHub Actions event JSON payload.
#[must_use]
pub fn parse_github_event_json(raw: &str) -> GitHubEventMetadata {
    let Ok(event) = serde_json::from_str::<RawGitHubEvent>(raw) else {
        return GitHubEventMetadata::default();
    };
    let pr = event.pull_request;
    let pr_number = pr
        .as_ref()
        .and_then(|item| item.number)
        .or(event.number)
        .filter(|value| *value > 0);
    let pr_title = pr
        .as_ref()
        .and_then(|item| item.title.as_deref())
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned);
    let base_ref = pr
        .as_ref()
        .and_then(|item| item.base.as_ref())
        .and_then(|base| base.git_ref.as_deref())
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned);
    let base_sha = pr
        .as_ref()
        .and_then(|item| item.base.as_ref())
        .and_then(|base| base.sha.as_deref())
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned);
    let head_ref = pr
        .as_ref()
        .and_then(|item| item.head.as_ref())
        .and_then(|head| head.git_ref.as_deref())
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned);
    let head_sha = pr
        .as_ref()
        .and_then(|item| item.head.as_ref())
        .and_then(|head| head.sha.as_deref())
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned);

    GitHubEventMetadata {
        pr_number,
        pr_title,
        base_ref,
        base_sha,
        head_ref,
        head_sha,
    }
}

/// Extracts `owner/repo` from HTTPS or SSH Git remote URLs.
#[must_use]
pub fn parse_github_remote_url(remote_url: &str) -> Option<String> {
    let trimmed = remote_url.trim().trim_end_matches('/');
    let without_git = trimmed.strip_suffix(".git").unwrap_or(trimmed);

    let path_part = if let Some(rest) = without_git.strip_prefix("git@") {
        rest.split_once(':')?.1
    } else if let Some((_, rest)) = without_git.split_once("://") {
        rest.split_once('/')?.1
    } else {
        without_git
    };

    let segments: Vec<&str> = path_part
        .trim_matches('/')
        .split('/')
        .filter(|part| !part.is_empty())
        .collect();
    if segments.len() >= 2 {
        let owner = segments[segments.len() - 2];
        let name = segments[segments.len() - 1];
        return Some(format!("{owner}/{name}"));
    }
    None
}

/// Extracts a PR number from a GitHub ref like `refs/pull/42/merge`.
#[must_use]
pub fn parse_pr_number_from_ref(git_ref: &str) -> Option<u64> {
    let rest = git_ref.trim().strip_prefix("refs/pull/")?;
    let number_str = rest.split('/').next()?;
    number_str.parse::<u64>().ok().filter(|value| *value > 0)
}

fn non_empty_env(name: &str) -> Option<String> {
    env::var(name)
        .ok()
        .map(|value| value.trim().to_owned())
        .filter(|value| !value.is_empty())
}

fn run_git(args: &[&str]) -> Option<String> {
    let output = Command::new("git").args(args).output().ok()?;
    if !output.status.success() {
        return None;
    }
    let stdout = String::from_utf8(output.stdout).ok()?;
    let trimmed = stdout.trim();
    if trimmed.is_empty() {
        None
    } else {
        Some(trimmed.to_owned())
    }
}

fn load_github_event_from_env() -> GitHubEventMetadata {
    let Some(event_path) = non_empty_env("GITHUB_EVENT_PATH") else {
        return GitHubEventMetadata::default();
    };
    let Ok(contents) = fs::read_to_string(Path::new(&event_path)) else {
        return GitHubEventMetadata::default();
    };
    parse_github_event_json(&contents)
}

/// Resolves `owner/repo` from an explicit CLI option, `GITHUB_REPOSITORY`, or git origin.
///
/// # Errors
///
/// Returns [`ContextError::MissingRepository`] if the repository cannot be determined.
pub fn resolve_repository(explicit: Option<&str>) -> Result<String, ContextError> {
    if let Some(value) = explicit.map(str::trim).filter(|value| !value.is_empty()) {
        return Ok(value.to_owned());
    }
    if let Some(env_repo) = non_empty_env("GITHUB_REPOSITORY") {
        return Ok(env_repo);
    }
    if let Some(remote_url) = run_git(&["remote", "get-url", "origin"])
        && let Some(parsed) = parse_github_remote_url(&remote_url)
    {
        return Ok(parsed);
    }
    Err(ContextError::MissingRepository)
}

fn resolve_merge_base(base_ref: Option<&str>, event_base_sha: Option<&str>) -> Option<String> {
    if let Some(base) = base_ref {
        let origin_ref = format!("origin/{base}");
        if let Some(sha) = run_git(&["merge-base", "HEAD", &origin_ref]) {
            return Some(sha);
        }
        if let Some(sha) = run_git(&["merge-base", "HEAD", base]) {
            return Some(sha);
        }
    }
    if let Some(base_sha) = event_base_sha {
        if let Some(sha) = run_git(&["merge-base", "HEAD", base_sha]) {
            return Some(sha);
        }
        return Some(base_sha.to_owned());
    }
    None
}

/// Resolves CI and git metadata required to initialize an ingest session.
///
/// # Errors
///
/// Returns a [`ContextError`] if required metadata (`repository`, `commit_sha`, or `branch`)
/// cannot be resolved from CLI arguments, GitHub Actions environment variables, or local git.
pub fn resolve_upload_context(args: &UploadArgs) -> Result<UploadContext, ContextError> {
    let event = load_github_event_from_env();
    let repository = resolve_repository(args.repository.as_deref())?;

    let commit_sha = args
        .commit_sha
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or_else(|| event.head_sha.clone())
        .or_else(|| non_empty_env("GITHUB_SHA"))
        .or_else(|| run_git(&["rev-parse", "HEAD"]))
        .ok_or(ContextError::MissingCommitSha)?;

    let commit_message = args
        .commit_message
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or_else(|| run_git(&["log", "-1", "--pretty=%s", &commit_sha]))
        .or_else(|| run_git(&["log", "-1", "--pretty=%s"]))
        .unwrap_or_default();

    let author = args
        .author
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or_else(|| non_empty_env("GITHUB_ACTOR"))
        .or_else(|| run_git(&["log", "-1", "--pretty=%an", &commit_sha]))
        .or_else(|| run_git(&["log", "-1", "--pretty=%an"]))
        .unwrap_or_else(|| "unknown".to_owned());

    let branch = args
        .branch
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or_else(|| event.head_ref.clone())
        .or_else(|| non_empty_env("GITHUB_HEAD_REF"))
        .or_else(|| non_empty_env("GITHUB_REF_NAME"))
        .or_else(|| run_git(&["rev-parse", "--abbrev-ref", "HEAD"]))
        .ok_or(ContextError::MissingBranch)?;

    let pr_number = args.pr_number.or(event.pr_number).or_else(|| {
        non_empty_env("GITHUB_REF").and_then(|git_ref| parse_pr_number_from_ref(&git_ref))
    });

    let pr_title = args
        .pr_title
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or(event.pr_title);

    let base_ref = args
        .base_ref
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or_else(|| non_empty_env("GITHUB_BASE_REF"))
        .or(event.base_ref);

    let merge_base_sha = args
        .merge_base_sha
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned)
        .or_else(|| resolve_merge_base(base_ref.as_deref(), event.base_sha.as_deref()));

    let short_sha: String = commit_sha.chars().take(12).collect();
    let github_run_id = args
        .github_run_id
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map_or_else(|| format!("local-{short_sha}"), str::to_owned);

    let github_job_id = args
        .github_job_id
        .as_deref()
        .map(str::trim)
        .filter(|value| !value.is_empty())
        .map(str::to_owned);

    Ok(UploadContext {
        repository,
        commit_sha,
        commit_message,
        author,
        branch,
        pr_number,
        pr_title,
        base_ref,
        merge_base_sha,
        github_run_id,
        github_job_id,
    })
}
