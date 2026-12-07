use std::collections::BTreeMap;
use std::fs;
use std::path::{Path, PathBuf};

use rustc_hash::FxHashMap;
use serde::Deserialize;
use thiserror::Error;

use crate::metrics::{SimulationEvents, SimulationMetrics};
use crate::parser::{CallgrindParseError, ParsedCallgrindFile, parse_callgrind_file};
use crate::profile::{BenchyProfileV1, build_profile_from_files};

#[derive(Debug, Error)]
pub enum FolderParseError {
    #[error("I/O error scanning profile folder: {0}")]
    Io(#[from] std::io::Error),
    #[error("failed to parse callgrind file {path}: {source}")]
    Callgrind {
        path: PathBuf,
        #[source]
        source: CallgrindParseError,
    },
    #[error("no callgrind profile files found in {0}")]
    NoProfilesFound(PathBuf),
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct ParsedBenchmarkUri {
    pub uri: String,
    pub name: String,
    pub group: String,
    pub file_path: Option<String>,
}

#[derive(Debug, Clone)]
pub struct ParsedBenchmark {
    pub uri: String,
    pub name: String,
    pub group: String,
    pub file_path: Option<String>,
    pub events: SimulationEvents,
    pub metrics: SimulationMetrics,
    pub profile: BenchyProfileV1,
    pub profile_hash: String,
    pub profile_gzip: Vec<u8>,
}

/// Splits a CodSpeed/Criterion benchmark URI into file path, group, and name.
#[must_use]
pub fn parse_benchmark_uri(raw_uri: &str) -> ParsedBenchmarkUri {
    let trimmed = raw_uri.trim();
    let segments: Vec<&str> = trimmed
        .split("::")
        .map(str::trim)
        .filter(|segment| !segment.is_empty())
        .collect();
    let uri = trimmed.to_owned();

    match segments.as_slice() {
        [] => ParsedBenchmarkUri {
            uri,
            name: "benchmark".to_owned(),
            group: "default".to_owned(),
            file_path: None,
        },
        [only] => ParsedBenchmarkUri {
            uri,
            name: (*only).to_owned(),
            group: "default".to_owned(),
            file_path: None,
        },
        [first, second] => {
            if looks_like_file_path(first) {
                let group = stem_from_path(first).unwrap_or_else(|| "default".to_owned());
                ParsedBenchmarkUri {
                    uri,
                    name: (*second).to_owned(),
                    group,
                    file_path: Some((*first).to_owned()),
                }
            } else {
                ParsedBenchmarkUri {
                    uri,
                    name: (*second).to_owned(),
                    group: (*first).to_owned(),
                    file_path: None,
                }
            }
        }
        [first, rest @ .., last] => {
            if looks_like_file_path(first) {
                let group = if rest.is_empty() {
                    stem_from_path(first).unwrap_or_else(|| "default".to_owned())
                } else {
                    rest.join("::")
                };
                ParsedBenchmarkUri {
                    uri,
                    name: (*last).to_owned(),
                    group,
                    file_path: Some((*first).to_owned()),
                }
            } else {
                let mut group_parts = vec![*first];
                group_parts.extend_from_slice(rest);
                ParsedBenchmarkUri {
                    uri,
                    name: (*last).to_owned(),
                    group: group_parts.join("::"),
                    file_path: None,
                }
            }
        }
    }
}

fn looks_like_file_path(segment: &str) -> bool {
    segment.contains('/')
        || Path::new(segment)
            .extension()
            .is_some_and(|ext| ext.eq_ignore_ascii_case("rs") || ext.eq_ignore_ascii_case("ts"))
}

fn stem_from_path(path: &str) -> Option<String> {
    Path::new(path)
        .file_stem()
        .and_then(|stem| stem.to_str())
        .filter(|stem| !stem.is_empty())
        .map(str::to_owned)
}

#[derive(Debug, Deserialize)]
struct MetadataEntry {
    uri: Option<String>,
    pid: Option<u32>,
    file: Option<String>,
}

#[derive(Debug, Deserialize)]
struct MetadataWrapper {
    benchmarks: Option<Vec<MetadataEntry>>,
    uri: Option<String>,
    pid: Option<u32>,
    file: Option<String>,
}

#[derive(Default)]
struct FolderMetadata {
    uri_by_pid: FxHashMap<u32, String>,
    uri_by_filename: FxHashMap<String, String>,
}

fn collect_files_recursive(dir: &Path, out: &mut Vec<PathBuf>) -> Result<(), std::io::Error> {
    for entry_result in fs::read_dir(dir)? {
        let entry = entry_result?;
        let path = entry.path();
        if path.is_dir() {
            collect_files_recursive(&path, out)?;
        } else if path.is_file() {
            out.push(path);
        }
    }
    Ok(())
}

fn load_folder_metadata(files: &[PathBuf]) -> FolderMetadata {
    let mut metadata = FolderMetadata::default();
    for path in files {
        if path.extension().and_then(|ext| ext.to_str()) != Some("json") {
            continue;
        }
        let Ok(raw) = fs::read_to_string(path) else {
            continue;
        };
        let Ok(wrapper) = serde_json::from_str::<MetadataWrapper>(&raw) else {
            continue;
        };
        let filename_pid = path
            .file_stem()
            .and_then(|stem| stem.to_str())
            .and_then(|stem| stem.parse::<u32>().ok());

        if let Some(uri) = wrapper.uri {
            if let Some(pid) = wrapper.pid.or(filename_pid) {
                metadata.uri_by_pid.insert(pid, uri.clone());
            }
            if let Some(file_name) = wrapper.file {
                metadata.uri_by_filename.insert(file_name, uri);
            }
        }
        if let Some(entries) = wrapper.benchmarks {
            for entry in entries {
                let Some(uri) = entry.uri else {
                    continue;
                };
                if let Some(pid) = entry.pid {
                    metadata.uri_by_pid.insert(pid, uri.clone());
                }
                if let Some(file_name) = entry.file {
                    metadata.uri_by_filename.insert(file_name, uri);
                }
            }
        }
    }
    metadata
}

fn is_callgrind_output_file(path: &Path) -> bool {
    let Some(file_name) = path.file_name().and_then(|name| name.to_str()) else {
        return false;
    };
    if path
        .extension()
        .is_some_and(|ext| ext.eq_ignore_ascii_case("log") || ext.eq_ignore_ascii_case("json"))
    {
        return false;
    }
    file_name.starts_with("callgrind.")
        || path.extension().is_some_and(|ext| {
            ext.eq_ignore_ascii_case("callgrind") || ext.eq_ignore_ascii_case("out")
        })
        || file_name.contains(".out.")
        || file_name.contains(".out-")
}

fn parse_pid_from_filename(file_name: &str) -> Option<u32> {
    let rest = file_name.strip_prefix("callgrind.")?;
    let pid_part = rest.split('.').next()?;
    pid_part.parse::<u32>().ok()
}

fn should_skip_callgrind_file(parsed: &ParsedCallgrindFile) -> bool {
    if parsed.functions.is_empty() {
        return true;
    }
    if parsed.metadata.codspeed_uri.is_some() {
        return false;
    }
    parsed.metadata.triggers.iter().any(|trigger| {
        trigger.starts_with("Client Request: Metadata:")
            || trigger.eq_ignore_ascii_case("Program termination")
    })
}

fn resolve_uri_for_file(
    path: &Path,
    parsed: &ParsedCallgrindFile,
    metadata: &FolderMetadata,
) -> String {
    if let Some(ref uri) = parsed.metadata.codspeed_uri {
        return uri.clone();
    }
    let file_name = path
        .file_name()
        .and_then(|name| name.to_str())
        .unwrap_or("unknown");
    if let Some(uri) = metadata.uri_by_filename.get(file_name) {
        return uri.clone();
    }
    let pid = parsed
        .metadata
        .pid
        .or_else(|| parse_pid_from_filename(file_name));
    if let Some(pid_val) = pid
        && let Some(uri) = metadata.uri_by_pid.get(&pid_val)
    {
        return uri.clone();
    }
    if let Some(ref cmd) = parsed.metadata.command {
        let first_token = cmd.split_whitespace().next().unwrap_or(cmd);
        let stem = stem_from_path(first_token).unwrap_or_else(|| first_token.to_owned());
        if let Some(part) = parsed.metadata.part {
            return format!("{stem}::part_{part}");
        }
        return format!("{stem}::default");
    }
    if let Some(pid_val) = pid {
        return format!("callgrind::pid_{pid_val}");
    }
    format!("callgrind::{file_name}")
}

/// Scans a CodSpeed/Valgrind profile folder, groups multi-thread Callgrind outputs per
/// benchmark, and builds `BenchyProfileV1` profiles and simulation metrics.
///
/// # Errors
///
/// Returns [`FolderParseError::Io`], [`FolderParseError::Callgrind`], or
/// [`FolderParseError::NoProfilesFound`].
pub fn parse_profile_folder(dir: &Path) -> Result<Vec<ParsedBenchmark>, FolderParseError> {
    let mut all_files = Vec::new();
    collect_files_recursive(dir, &mut all_files)?;
    all_files.sort();

    let metadata = load_folder_metadata(&all_files);
    let mut grouped: BTreeMap<String, Vec<ParsedCallgrindFile>> = BTreeMap::new();

    for path in all_files {
        if !is_callgrind_output_file(&path) {
            continue;
        }
        if fs::metadata(&path)?.len() == 0 {
            continue;
        }
        let parsed = parse_callgrind_file(&path).map_err(|source| FolderParseError::Callgrind {
            path: path.clone(),
            source,
        })?;
        if should_skip_callgrind_file(&parsed) {
            continue;
        }
        let uri = resolve_uri_for_file(&path, &parsed, &metadata);
        grouped.entry(uri).or_default().push(parsed);
    }

    if grouped.is_empty() {
        return Err(FolderParseError::NoProfilesFound(dir.to_path_buf()));
    }

    let mut benchmarks = Vec::with_capacity(grouped.len());
    for (uri, files) in grouped {
        let uri_parts = parse_benchmark_uri(&uri);
        let built = build_profile_from_files(&uri_parts.uri, &files)?;
        benchmarks.push(ParsedBenchmark {
            uri: uri_parts.uri,
            name: uri_parts.name,
            group: uri_parts.group,
            file_path: uri_parts.file_path,
            events: built.events,
            metrics: built.metrics,
            profile: built.profile,
            profile_hash: built.profile_hash,
            profile_gzip: built.profile_gzip,
        });
    }

    Ok(benchmarks)
}
