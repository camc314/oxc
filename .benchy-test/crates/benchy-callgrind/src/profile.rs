use std::collections::{BTreeMap, HashSet};
use std::io::Write;

use flate2::Compression;
use flate2::write::GzEncoder;
use rustc_hash::FxHashMap;
use serde::{Deserialize, Serialize};
use sha2::{Digest, Sha256};

use crate::metrics::{
    FORMULA_VERSION, REFERENCE_FREQ_GHZ, SimulationEvents, SimulationMetrics,
    compute_simulation_metrics,
};
use crate::parser::{FunctionKey, ParsedCallgrindFile};

const MAX_CALL_TREE_DEPTH: usize = 96;
const MAX_PROFILE_NODES: usize = 8_000;
const MIN_EDGE_FRACTION: f64 = 0.0005;

#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ProfileCost {
    pub cycles: u64,
    pub ir: u64,
    pub l1_misses: u64,
    pub ll_misses: u64,
    #[serde(skip_serializing_if = "Option::is_none")]
    pub sys: Option<u64>,
}

impl ProfileCost {
    #[must_use]
    pub fn from_events(events: SimulationEvents) -> Self {
        let metrics = compute_simulation_metrics(events);
        Self {
            cycles: metrics.cycles,
            ir: metrics.ir,
            l1_misses: metrics.l1_misses,
            ll_misses: metrics.ll_misses,
            sys: events.sys.filter(|value| *value > 0),
        }
    }

    pub fn add_assign(&mut self, other: Self) {
        self.cycles = self.cycles.saturating_add(other.cycles);
        self.ir = self.ir.saturating_add(other.ir);
        self.l1_misses = self.l1_misses.saturating_add(other.l1_misses);
        self.ll_misses = self.ll_misses.saturating_add(other.ll_misses);
        self.sys = match (self.sys, other.sys) {
            (Some(left), Some(right)) => Some(left.saturating_add(right)),
            (Some(left), None) => Some(left),
            (None, Some(right)) => Some(right),
            (None, None) => None,
        };
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ProfileFrame {
    pub function_index: usize,
    pub file_index: Option<usize>,
    pub object_index: Option<usize>,
    pub line: Option<u32>,
}

#[derive(Debug, Clone, PartialEq, Eq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct ProfileNode {
    pub frame_index: usize,
    #[serde(rename = "self")]
    pub self_cost: ProfileCost,
    pub inclusive: ProfileCost,
    pub children: Vec<ProfileNode>,
}

#[derive(Debug, Clone, PartialEq, Serialize, Deserialize)]
#[serde(rename_all = "camelCase")]
pub struct BenchyProfileV1 {
    pub version: u32,
    pub benchmark_uri: String,
    pub formula_version: u32,
    pub reference_freq_ghz: f64,
    pub strings: Vec<String>,
    pub frames: Vec<ProfileFrame>,
    pub root: ProfileNode,
}

#[derive(Debug, Clone)]
pub struct BuiltProfile {
    pub events: SimulationEvents,
    pub metrics: SimulationMetrics,
    pub profile: BenchyProfileV1,
    pub profile_json: Vec<u8>,
    pub profile_hash: String,
    pub profile_gzip: Vec<u8>,
}

#[derive(Default)]
struct MergedFunction {
    file: Option<String>,
    line: Option<u32>,
    self_events: SimulationEvents,
    outgoing: BTreeMap<FunctionKey, SimulationEvents>,
}

#[derive(Default)]
struct StringInterner {
    strings: Vec<String>,
    lookup: FxHashMap<String, usize>,
}

impl StringInterner {
    fn intern(&mut self, value: &str) -> usize {
        if let Some(&idx) = self.lookup.get(value) {
            return idx;
        }
        let idx = self.strings.len();
        self.strings.push(value.to_owned());
        self.lookup.insert(value.to_owned(), idx);
        idx
    }
}

#[derive(Default)]
struct FrameInterner {
    frames: Vec<ProfileFrame>,
    lookup: FxHashMap<ProfileFrame, usize>,
}

impl FrameInterner {
    fn intern(&mut self, frame: ProfileFrame) -> usize {
        if let Some(&idx) = self.lookup.get(&frame) {
            return idx;
        }
        let idx = self.frames.len();
        self.frames.push(frame.clone());
        self.lookup.insert(frame, idx);
        idx
    }
}

fn is_codspeed_marker_frame(function_name: &str) -> bool {
    function_name == "__codspeed_root_frame__"
        || function_name.contains("__codspeed_root_frame__")
        || function_name.starts_with("codspeed::codspeed::CodSpeed::")
        || function_name.starts_with("codspeed::measurement::")
        || function_name.starts_with("codspeed_criterion_compat::")
        || function_name.starts_with("codspeed_divan_compat::")
        || function_name.starts_with("criterion2::codspeed::")
}

fn merge_files(files: &[ParsedCallgrindFile]) -> BTreeMap<FunctionKey, MergedFunction> {
    let mut merged: BTreeMap<FunctionKey, MergedFunction> = BTreeMap::new();

    for file in files {
        for (key, record) in &file.functions {
            let entry = merged.entry(key.clone()).or_default();
            if entry.file.is_none() {
                entry.file.clone_from(&record.file);
            }
            if entry.line.is_none() {
                entry.line = record.line;
            }
            entry.self_events.add_assign(record.self_events);
            for edge in &record.calls {
                if edge.callee == *key {
                    continue;
                }
                entry
                    .outgoing
                    .entry(edge.callee.clone())
                    .or_default()
                    .add_assign(edge.inclusive_events);
            }
        }
    }

    merged
}

fn edge_weight(events: SimulationEvents) -> u64 {
    if events.ir > 0 {
        events.ir
    } else {
        events.cycles()
    }
}

fn mark_reachable(
    merged: &BTreeMap<FunctionKey, MergedFunction>,
    start: &FunctionKey,
    visited: &mut HashSet<FunctionKey>,
) {
    let mut stack = vec![start.clone()];
    while let Some(node) = stack.pop() {
        if !visited.insert(node.clone()) {
            continue;
        }
        if let Some(record) = merged.get(&node) {
            for callee in record.outgoing.keys() {
                if !visited.contains(callee) {
                    stack.push(callee.clone());
                }
            }
        }
    }
}

struct SelectedRoots {
    entries: Vec<(FunctionKey, Option<SimulationEvents>)>,
    marker_isolated: bool,
}

fn select_root_entries(merged: &BTreeMap<FunctionKey, MergedFunction>) -> SelectedRoots {
    // 1. Prefer CodSpeed marker isolation if a marker frame has benchmark children.
    let mut marker_children: BTreeMap<FunctionKey, SimulationEvents> = BTreeMap::new();
    for (key, record) in merged {
        if is_codspeed_marker_frame(&key.function) {
            for (callee, edge_events) in &record.outgoing {
                if !is_codspeed_marker_frame(&callee.function) {
                    marker_children
                        .entry(callee.clone())
                        .or_default()
                        .add_assign(*edge_events);
                }
            }
        }
    }
    if !marker_children.is_empty() {
        return SelectedRoots {
            entries: marker_children
                .into_iter()
                .map(|(key, events)| (key, Some(events)))
                .collect(),
            marker_isolated: true,
        };
    }

    // 2. Otherwise select functions with zero incoming calls (true roots).
    let mut called_keys: HashSet<&FunctionKey> = HashSet::new();
    for record in merged.values() {
        for callee in record.outgoing.keys() {
            called_keys.insert(callee);
        }
    }

    let mut roots: Vec<(FunctionKey, Option<SimulationEvents>)> = merged
        .keys()
        .filter(|key| !called_keys.contains(key))
        .cloned()
        .map(|key| (key, None))
        .collect();

    let mut reachable: HashSet<FunctionKey> = HashSet::new();
    for (root_key, _) in &roots {
        mark_reachable(merged, root_key, &mut reachable);
    }

    // 3. Cover any remaining purely-cyclic components by picking their hottest function.
    loop {
        let next_seed = merged
            .iter()
            .filter(|(key, record)| !reachable.contains(*key) && !record.self_events.is_zero())
            .max_by_key(|(_, record)| {
                let mut total = record.self_events.cycles();
                for edge in record.outgoing.values() {
                    total = total.saturating_add(edge.cycles());
                }
                total
            })
            .map(|(key, _)| key.clone());

        let Some(seed) = next_seed else {
            break;
        };
        mark_reachable(merged, &seed, &mut reachable);
        roots.push((seed, None));
    }

    SelectedRoots {
        entries: roots,
        marker_isolated: false,
    }
}

struct CallDag {
    edges: FxHashMap<FunctionKey, Vec<(FunctionKey, u64)>>,
    incoming_weight: FxHashMap<FunctionKey, u64>,
    dag_inclusive: FxHashMap<FunctionKey, SimulationEvents>,
}

struct DagBuilder<'a> {
    merged: &'a BTreeMap<FunctionKey, MergedFunction>,
    root_set: HashSet<FunctionKey>,
    visited: HashSet<FunctionKey>,
    on_stack: HashSet<FunctionKey>,
    edges: FxHashMap<FunctionKey, Vec<(FunctionKey, u64)>>,
    incoming_weight: FxHashMap<FunctionKey, u64>,
    postorder: Vec<FunctionKey>,
}

impl DagBuilder<'_> {
    fn visit(&mut self, node: &FunctionKey) {
        if !self.visited.insert(node.clone()) {
            return;
        }
        self.on_stack.insert(node.clone());

        if let Some(record) = self.merged.get(node) {
            let mut sorted_targets: Vec<(&FunctionKey, u64)> = record
                .outgoing
                .iter()
                .map(|(callee, events)| (callee, edge_weight(*events)))
                .filter(|(_, weight)| *weight > 0)
                .collect();
            sorted_targets
                .sort_by(|left, right| right.1.cmp(&left.1).then_with(|| left.0.cmp(right.0)));

            let mut kept: Vec<(FunctionKey, u64)> = Vec::new();
            for (callee, weight) in sorted_targets {
                if self.on_stack.contains(callee) || self.root_set.contains(callee) {
                    continue;
                }
                kept.push((callee.clone(), weight));
                *self.incoming_weight.entry(callee.clone()).or_insert(0) += weight;
                self.visit(callee);
            }
            self.edges.insert(node.clone(), kept);
        }

        self.on_stack.remove(node);
        self.postorder.push(node.clone());
    }
}

fn build_call_dag(
    merged: &BTreeMap<FunctionKey, MergedFunction>,
    root_entries: &[(FunctionKey, Option<SimulationEvents>)],
) -> CallDag {
    let mut builder = DagBuilder {
        merged,
        root_set: root_entries.iter().map(|(k, _)| k.clone()).collect(),
        visited: HashSet::new(),
        on_stack: HashSet::new(),
        edges: FxHashMap::default(),
        incoming_weight: FxHashMap::default(),
        postorder: Vec::new(),
    };

    for (root_key, _) in root_entries {
        builder.visit(root_key);
    }

    let mut dag_inclusive: FxHashMap<FunctionKey, SimulationEvents> = FxHashMap::default();
    for node in &builder.postorder {
        let mut total = merged
            .get(node)
            .map_or_else(SimulationEvents::default, |rec| rec.self_events);
        if let Some(children) = builder.edges.get(node) {
            for (callee, weight) in children {
                let denom = builder.incoming_weight.get(callee).copied().unwrap_or(0);
                if denom == 0 {
                    continue;
                }
                if let Some(&child_total) = dag_inclusive.get(callee) {
                    #[allow(clippy::cast_precision_loss)]
                    let share = (*weight as f64) / (denom as f64);
                    total.add_assign(child_total.scale(share));
                }
            }
        }
        dag_inclusive.insert(node.clone(), total);
    }

    CallDag {
        edges: builder.edges,
        incoming_weight: builder.incoming_weight,
        dag_inclusive,
    }
}

struct TreeBuilder<'a> {
    merged: &'a BTreeMap<FunctionKey, MergedFunction>,
    dag: &'a CallDag,
    min_edge_cycles: u64,
    node_count: usize,
    strings: StringInterner,
    frames: FrameInterner,
}

impl TreeBuilder<'_> {
    fn frame_index_for(
        &mut self,
        key: &FunctionKey,
        file: Option<&str>,
        line: Option<u32>,
    ) -> usize {
        let function_index = self.strings.intern(&key.function);
        let file_index = file.map(|path| self.strings.intern(path));
        let object_index = key.object.as_deref().map(|obj| self.strings.intern(obj));
        self.frames.intern(ProfileFrame {
            function_index,
            file_index,
            object_index,
            line,
        })
    }

    fn build_subtree(
        &mut self,
        key: &FunctionKey,
        scale: f64,
        depth: usize,
    ) -> Option<ProfileNode> {
        let record = self.merged.get(key);
        let frame_index = self.frame_index_for(
            key,
            record.and_then(|rec| rec.file.as_deref()),
            record.and_then(|rec| rec.line),
        );

        if depth >= MAX_CALL_TREE_DEPTH {
            let fallback = self
                .dag
                .dag_inclusive
                .get(key)
                .copied()
                .unwrap_or_default()
                .scale(scale);
            if fallback.is_zero() {
                return None;
            }
            self.node_count += 1;
            let cost = ProfileCost::from_events(fallback);
            return Some(ProfileNode {
                frame_index,
                self_cost: cost,
                inclusive: cost,
                children: Vec::new(),
            });
        }

        let record = record?;

        self.node_count += 1;

        let scaled_self = record.self_events.scale(scale);
        let mut self_cost = ProfileCost::from_events(scaled_self);
        let mut inclusive_cost = self_cost;
        let mut children: Vec<ProfileNode> = Vec::new();

        if let Some(dag_children) = self.dag.edges.get(key) {
            let mut ordered: Vec<(&FunctionKey, f64, SimulationEvents)> = dag_children
                .iter()
                .filter_map(|(callee, weight)| {
                    let denom = self.dag.incoming_weight.get(callee).copied().unwrap_or(0);
                    if denom == 0 {
                        return None;
                    }
                    #[allow(clippy::cast_precision_loss)]
                    let child_scale = scale * ((*weight as f64) / (denom as f64));
                    let estimated = self
                        .dag
                        .dag_inclusive
                        .get(callee)
                        .copied()
                        .unwrap_or_default()
                        .scale(child_scale);
                    if estimated.is_zero() {
                        return None;
                    }
                    Some((callee, child_scale, estimated))
                })
                .collect();
            ordered.sort_by(|left, right| {
                right
                    .2
                    .cycles()
                    .cmp(&left.2.cycles())
                    .then_with(|| left.0.cmp(right.0))
            });

            for (callee_key, child_scale, estimated) in ordered {
                if self.node_count >= MAX_PROFILE_NODES || estimated.cycles() < self.min_edge_cycles
                {
                    let pruned_cost = ProfileCost::from_events(estimated);
                    self_cost.add_assign(pruned_cost);
                    inclusive_cost.add_assign(pruned_cost);
                    continue;
                }
                if let Some(child_node) = self.build_subtree(callee_key, child_scale, depth + 1) {
                    inclusive_cost.add_assign(child_node.inclusive);
                    children.push(child_node);
                }
            }
        }

        if inclusive_cost.cycles == 0 && children.is_empty() {
            return None;
        }

        self.sort_children(&mut children);

        Some(ProfileNode {
            frame_index,
            self_cost,
            inclusive: inclusive_cost,
            children,
        })
    }

    fn sort_children(&self, children: &mut [ProfileNode]) {
        children.sort_by(|left, right| {
            right
                .inclusive
                .cycles
                .cmp(&left.inclusive.cycles)
                .then_with(|| {
                    let left_name = self.frame_name(left.frame_index);
                    let right_name = self.frame_name(right.frame_index);
                    left_name.cmp(right_name)
                })
        });
    }

    fn frame_name(&self, frame_index: usize) -> &str {
        self.frames
            .frames
            .get(frame_index)
            .and_then(|frame| self.strings.strings.get(frame.function_index))
            .map_or("", String::as_str)
    }
}

/// Encodes a `BenchyProfileV1` into canonical compact JSON bytes.
///
/// # Errors
///
/// Returns a JSON error if serialization fails.
pub fn encode_profile_json(profile: &BenchyProfileV1) -> Result<Vec<u8>, serde_json::Error> {
    serde_json::to_vec(profile)
}

/// Computes lowercase SHA-256 hex digest for content-addressed profile deduplication.
#[must_use]
pub fn hash_profile_sha256(json_bytes: &[u8]) -> String {
    let digest = Sha256::digest(json_bytes);
    let mut hex = String::with_capacity(digest.len() * 2);
    for byte in digest {
        use std::fmt::Write as _;
        let _ = write!(&mut hex, "{byte:02x}");
    }
    hex
}

/// Compresses profile JSON bytes using gzip for R2 upload.
///
/// # Errors
///
/// Returns an I/O error if gzip compression fails.
pub fn encode_profile_gzip(json_bytes: &[u8]) -> Result<Vec<u8>, std::io::Error> {
    let mut encoder = GzEncoder::new(Vec::new(), Compression::default());
    encoder.write_all(json_bytes)?;
    encoder.finish()
}

/// Merges one or more Callgrind files (e.g. multi-thread outputs) into a single
/// deterministic `BenchyProfileV1`, summary metrics, SHA-256 hash, and gzip payload.
///
/// # Errors
///
/// Returns an I/O error if serialization or gzip encoding fails.
pub fn build_profile_from_files(
    benchmark_uri: &str,
    files: &[ParsedCallgrindFile],
) -> Result<BuiltProfile, std::io::Error> {
    let merged = merge_files(files);
    let selected = select_root_entries(&merged);
    let exact_events = if selected.marker_isolated {
        let mut total = SimulationEvents::default();
        for (_, incoming) in &selected.entries {
            if let Some(edge_events) = incoming {
                total.add_assign(*edge_events);
            }
        }
        total
    } else {
        let mut total = SimulationEvents::default();
        for record in merged.values() {
            total.add_assign(record.self_events);
        }
        total
    };
    let dag = build_call_dag(&merged, &selected.entries);
    #[allow(
        clippy::cast_precision_loss,
        clippy::cast_possible_truncation,
        clippy::cast_sign_loss
    )]
    let min_edge_cycles = ((exact_events.cycles() as f64) * MIN_EDGE_FRACTION).floor() as u64;

    let mut builder = TreeBuilder {
        merged: &merged,
        dag: &dag,
        min_edge_cycles,
        node_count: 1,
        strings: StringInterner::default(),
        frames: FrameInterner::default(),
    };

    let root_func_idx = builder.strings.intern("root");
    let root_frame_idx = builder.frames.intern(ProfileFrame {
        function_index: root_func_idx,
        file_index: None,
        object_index: None,
        line: None,
    });

    let mut root_children: Vec<ProfileNode> = Vec::new();
    let mut root_inclusive = ProfileCost::default();

    for (entry_key, _) in &selected.entries {
        if let Some(child_node) = builder.build_subtree(entry_key, 1.0, 1) {
            root_inclusive.add_assign(child_node.inclusive);
            root_children.push(child_node);
        }
    }

    builder.sort_children(&mut root_children);

    let profile = BenchyProfileV1 {
        version: 1,
        benchmark_uri: benchmark_uri.to_owned(),
        formula_version: FORMULA_VERSION,
        reference_freq_ghz: REFERENCE_FREQ_GHZ,
        strings: builder.strings.strings,
        frames: builder.frames.frames,
        root: ProfileNode {
            frame_index: root_frame_idx,
            self_cost: ProfileCost::default(),
            inclusive: root_inclusive,
            children: root_children,
        },
    };

    let profile_json = encode_profile_json(&profile).map_err(std::io::Error::other)?;
    let profile_hash = hash_profile_sha256(&profile_json);
    let profile_gzip = encode_profile_gzip(&profile_json)?;
    let metrics = compute_simulation_metrics(exact_events);

    Ok(BuiltProfile {
        events: exact_events,
        metrics,
        profile,
        profile_json,
        profile_hash,
        profile_gzip,
    })
}
