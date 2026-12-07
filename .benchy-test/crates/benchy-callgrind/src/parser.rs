use std::fs::File;
use std::io::{BufRead, BufReader};
use std::path::Path;

use rustc_hash::FxHashMap;
use thiserror::Error;

use crate::demangle::demangle_symbol;
use crate::metrics::{EventColumnMap, SimulationEvents};

#[derive(Debug, Error)]
pub enum CallgrindParseError {
    #[error("I/O error reading callgrind profile: {0}")]
    Io(#[from] std::io::Error),
    #[error("callgrind profile missing required events header")]
    MissingEventsHeader,
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, PartialOrd, Ord)]
pub struct FunctionKey {
    pub object: Option<String>,
    pub function: String,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct CallEdge {
    pub callee: FunctionKey,
    pub call_count: u64,
    pub inclusive_events: SimulationEvents,
}

#[derive(Debug, Clone, Default)]
pub struct FunctionRecord {
    pub file: Option<String>,
    pub line: Option<u32>,
    pub self_events: SimulationEvents,
    pub calls: Vec<CallEdge>,
}

#[derive(Debug, Clone, Default)]
pub struct CallgrindMetadata {
    pub pid: Option<u32>,
    pub thread: Option<u32>,
    pub part: Option<u32>,
    pub command: Option<String>,
    pub triggers: Vec<String>,
    pub codspeed_uri: Option<String>,
    pub totals: Option<SimulationEvents>,
}

#[derive(Debug, Clone)]
pub struct ParsedCallgrindFile {
    pub metadata: CallgrindMetadata,
    pub functions: FxHashMap<FunctionKey, FunctionRecord>,
}

#[derive(Debug, Clone, Copy, Default)]
struct PositionSpec {
    has_instr: bool,
    has_line: bool,
}

impl PositionSpec {
    fn from_header(header: &str) -> Self {
        let mut spec = Self::default();
        for token in header.split_whitespace() {
            match token {
                "instr" => spec.has_instr = true,
                "line" => spec.has_line = true,
                _ => {}
            }
        }
        if !spec.has_instr && !spec.has_line {
            spec.has_line = true;
        }
        spec
    }

    fn column_count(self) -> usize {
        usize::from(self.has_instr) + usize::from(self.has_line)
    }

    fn line_column_index(self) -> Option<usize> {
        if self.has_line {
            Some(usize::from(self.has_instr))
        } else {
            None
        }
    }
}

#[derive(Default)]
struct NameTable {
    entries: FxHashMap<u32, String>,
}

impl NameTable {
    fn resolve(&mut self, raw: &str) -> String {
        let trimmed = raw.trim();
        if let Some(rest) = trimmed.strip_prefix('(')
            && let Some((id_str, after_paren)) = rest.split_once(')')
            && let Ok(id) = id_str.parse::<u32>()
        {
            let name_part = after_paren.trim();
            if !name_part.is_empty() {
                self.entries.insert(id, name_part.to_owned());
                return name_part.to_owned();
            }
            if let Some(existing) = self.entries.get(&id) {
                return existing.clone();
            }
        }
        trimmed.to_owned()
    }
}

fn normalize_optional_name(value: &str) -> Option<String> {
    let trimmed = value.trim();
    if trimmed.is_empty() || trimmed == "???" {
        None
    } else {
        Some(trimmed.to_owned())
    }
}

fn parse_line_position(token: &str, current_line: Option<u32>) -> Option<u32> {
    if token == "*" {
        return current_line;
    }
    if let Some(delta_str) = token.strip_prefix('+')
        && let Ok(delta) = delta_str.parse::<u32>()
    {
        return Some(current_line.unwrap_or(0).saturating_add(delta));
    }
    if let Some(delta_str) = token.strip_prefix('-')
        && let Ok(delta) = delta_str.parse::<u32>()
    {
        return Some(current_line.unwrap_or(0).saturating_sub(delta));
    }
    token.parse::<u32>().ok().or(current_line)
}

fn extract_trigger_uri(trigger: &str) -> Option<String> {
    let trimmed = trigger.trim();
    for prefix in [
        "Client Request:",
        "Benchmark:",
        "codspeed:",
        "CodSpeed:",
        "URI:",
    ] {
        if let Some(rest) = trimmed.strip_prefix(prefix) {
            let candidate = rest.trim();
            if !candidate.is_empty() && candidate.contains("::") {
                return Some(candidate.to_owned());
            }
        }
    }
    None
}

/// Parses a Callgrind profile file from disk.
///
/// # Errors
///
/// Returns [`CallgrindParseError::Io`] on file read failure or
/// [`CallgrindParseError::MissingEventsHeader`] if no events header is present.
pub fn parse_callgrind_file(path: &Path) -> Result<ParsedCallgrindFile, CallgrindParseError> {
    let file = File::open(path)?;
    parse_callgrind_reader(BufReader::new(file))
}

/// Parses a Callgrind profile from an in-memory string slice.
///
/// # Errors
///
/// Returns [`CallgrindParseError::MissingEventsHeader`] if no events header is present.
pub fn parse_callgrind_str(input: &str) -> Result<ParsedCallgrindFile, CallgrindParseError> {
    parse_callgrind_reader(input.as_bytes())
}

/// Parses a Callgrind profile from any buffered reader.
///
/// # Errors
///
/// Returns [`CallgrindParseError::Io`] on stream read failure or
/// [`CallgrindParseError::MissingEventsHeader`] if no events header is present.
pub fn parse_callgrind_reader<R: BufRead>(
    reader: R,
) -> Result<ParsedCallgrindFile, CallgrindParseError> {
    let mut state = ParserState::new();

    for line_result in reader.lines() {
        let raw_line = line_result?;
        state.process_line(raw_line.trim());
    }

    state.finish()
}

struct ParserState {
    metadata: CallgrindMetadata,
    event_map: EventColumnMap,
    position_spec: PositionSpec,
    object_table: NameTable,
    file_table: NameTable,
    func_table: NameTable,
    current_object: Option<String>,
    current_file: Option<String>,
    current_function: Option<String>,
    current_line: Option<u32>,
    call_object: Option<String>,
    call_file: Option<String>,
    call_function: Option<String>,
    pending_call_count: Option<u64>,
    functions: FxHashMap<FunctionKey, FunctionRecord>,
}

impl ParserState {
    fn new() -> Self {
        Self {
            metadata: CallgrindMetadata::default(),
            event_map: EventColumnMap::default(),
            position_spec: PositionSpec::from_header("line"),
            object_table: NameTable::default(),
            file_table: NameTable::default(),
            func_table: NameTable::default(),
            current_object: None,
            current_file: None,
            current_function: None,
            current_line: None,
            call_object: None,
            call_file: None,
            call_function: None,
            pending_call_count: None,
            functions: FxHashMap::default(),
        }
    }

    fn process_line(&mut self, line: &str) {
        if line.is_empty() {
            return;
        }
        if let Some(comment) = line.strip_prefix('#') {
            self.handle_comment(comment.trim());
            return;
        }
        if self.handle_header(line) || self.handle_specifier(line) {
            return;
        }
        self.handle_cost_line(line);
    }

    fn handle_comment(&mut self, comment: &str) {
        if let Some(uri) = comment
            .strip_prefix("codspeed:")
            .or_else(|| comment.strip_prefix("benchy-uri:"))
        {
            let candidate = uri.trim();
            if !candidate.is_empty() {
                self.metadata.codspeed_uri = Some(candidate.to_owned());
            }
        }
    }

    fn handle_header(&mut self, line: &str) -> bool {
        if let Some(value) = line.strip_prefix("events:") {
            self.event_map = EventColumnMap::from_header(value);
            return true;
        }
        if let Some(value) = line.strip_prefix("positions:") {
            self.position_spec = PositionSpec::from_header(value);
            return true;
        }
        if let Some(value) = line.strip_prefix("pid:") {
            self.metadata.pid = value.trim().parse::<u32>().ok();
            return true;
        }
        if let Some(value) = line.strip_prefix("thread:") {
            self.metadata.thread = value.trim().parse::<u32>().ok();
            return true;
        }
        if let Some(value) = line.strip_prefix("part:") {
            self.metadata.part = value.trim().parse::<u32>().ok();
            return true;
        }
        if let Some(value) = line.strip_prefix("cmd:") {
            self.metadata.command = Some(value.trim().to_owned());
            return true;
        }
        if let Some(value) = line.strip_prefix("desc:") {
            if let Some(trigger) = value.trim().strip_prefix("Trigger:") {
                let trigger_text = trigger.trim().to_owned();
                if self.metadata.codspeed_uri.is_none() {
                    self.metadata.codspeed_uri = extract_trigger_uri(&trigger_text);
                }
                self.metadata.triggers.push(trigger_text);
            }
            return true;
        }
        if let Some(value) = line.strip_prefix("totals:") {
            let tokens: Vec<&str> = value.split_whitespace().collect();
            if !self.event_map.is_empty() {
                self.metadata.totals = Some(self.event_map.parse_values(&tokens));
            }
            return true;
        }
        if let Some(value) = line.strip_prefix("summary:") {
            if self.metadata.totals.is_none() && !self.event_map.is_empty() {
                let tokens: Vec<&str> = value.split_whitespace().collect();
                self.metadata.totals = Some(self.event_map.parse_values(&tokens));
            }
            return true;
        }
        line.starts_with("version:")
            || line.starts_with("creator:")
            || line.starts_with("event:")
            || line.starts_with("jcnd=")
            || line.starts_with("jump=")
    }

    fn handle_specifier(&mut self, line: &str) -> bool {
        if let Some(value) = line.strip_prefix("ob=") {
            let resolved = self.object_table.resolve(value);
            self.current_object = normalize_optional_name(&resolved);
            return true;
        }
        if let Some(value) = line.strip_prefix("fl=") {
            let resolved = self.file_table.resolve(value);
            self.current_file = normalize_optional_name(&resolved);
            return true;
        }
        if let Some(value) = line
            .strip_prefix("fi=")
            .or_else(|| line.strip_prefix("fe="))
        {
            let _ = self.file_table.resolve(value);
            return true;
        }
        if let Some(value) = line.strip_prefix("fn=") {
            let resolved = self.func_table.resolve(value);
            self.current_function = Some(demangle_symbol(&resolved));
            self.current_line = None;
            return true;
        }
        if let Some(value) = line.strip_prefix("cob=") {
            let resolved = self.object_table.resolve(value);
            self.call_object = normalize_optional_name(&resolved);
            return true;
        }
        if let Some(value) = line
            .strip_prefix("cfl=")
            .or_else(|| line.strip_prefix("cfi="))
        {
            let resolved = self.file_table.resolve(value);
            self.call_file = normalize_optional_name(&resolved);
            return true;
        }
        if let Some(value) = line.strip_prefix("cfn=") {
            let resolved = self.func_table.resolve(value);
            self.call_function = Some(demangle_symbol(&resolved));
            return true;
        }
        if let Some(value) = line.strip_prefix("calls=") {
            let count = value
                .split_whitespace()
                .next()
                .and_then(|token| token.parse::<u64>().ok())
                .unwrap_or(1);
            self.pending_call_count = Some(count);
            return true;
        }
        false
    }

    fn handle_cost_line(&mut self, line: &str) {
        if self.event_map.is_empty() {
            return;
        }
        let Some(ref caller_name) = self.current_function else {
            return;
        };

        let tokens: Vec<&str> = line.split_whitespace().collect();
        let pos_cols = self.position_spec.column_count();
        if tokens.len() <= pos_cols {
            return;
        }

        if let Some(line_idx) = self.position_spec.line_column_index()
            && let Some(pos_token) = tokens.get(line_idx)
        {
            self.current_line = parse_line_position(pos_token, self.current_line);
        }

        let events = self.event_map.parse_values(&tokens[pos_cols..]);
        let caller_key = FunctionKey {
            object: self.current_object.clone(),
            function: caller_name.clone(),
        };

        if let Some(call_count) = self.pending_call_count.take() {
            let callee_name = self
                .call_function
                .take()
                .unwrap_or_else(|| "unknown".to_owned());
            let callee_file = self.call_file.take();
            let callee_key = FunctionKey {
                object: self
                    .call_object
                    .take()
                    .or_else(|| self.current_object.clone()),
                function: callee_name,
            };
            if let Some(file) = callee_file {
                let callee_record = self.functions.entry(callee_key.clone()).or_default();
                if callee_record.file.is_none() {
                    callee_record.file = Some(file);
                }
            }
            let record = self.functions.entry(caller_key).or_default();
            if record.file.is_none() {
                record.file.clone_from(&self.current_file);
            }
            if record.line.is_none() {
                record.line = self.current_line;
            }
            record.calls.push(CallEdge {
                callee: callee_key,
                call_count,
                inclusive_events: events,
            });
        } else {
            let record = self.functions.entry(caller_key).or_default();
            if record.file.is_none() {
                record.file.clone_from(&self.current_file);
            }
            if record.line.is_none() {
                record.line = self.current_line;
            }
            record.self_events.add_assign(events);
        }
    }

    fn finish(self) -> Result<ParsedCallgrindFile, CallgrindParseError> {
        if self.event_map.is_empty() {
            return Err(CallgrindParseError::MissingEventsHeader);
        }
        Ok(ParsedCallgrindFile {
            metadata: self.metadata,
            functions: self.functions,
        })
    }
}
