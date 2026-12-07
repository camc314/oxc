pub mod demangle;
pub mod folder;
pub mod metrics;
pub mod parser;
pub mod profile;

pub use demangle::demangle_symbol;
pub use folder::{
    FolderParseError, ParsedBenchmark, ParsedBenchmarkUri, parse_benchmark_uri,
    parse_profile_folder,
};
pub use metrics::{
    EventColumnMap, EventKind, FORMULA_VERSION, L1_MISS_PENALTY, LL_MISS_PENALTY,
    REFERENCE_FREQ_GHZ, SimulationEvents, SimulationMetrics, compute_simulation_metrics,
};
pub use parser::{
    CallEdge, CallgrindMetadata, CallgrindParseError, FunctionKey, FunctionRecord,
    ParsedCallgrindFile, parse_callgrind_file, parse_callgrind_reader, parse_callgrind_str,
};
pub use profile::{
    BenchyProfileV1, BuiltProfile, ProfileCost, ProfileFrame, ProfileNode,
    build_profile_from_files, encode_profile_gzip, encode_profile_json, hash_profile_sha256,
};

#[cfg(test)]
mod tests {
    use std::fs;
    use std::io::Read;

    use flate2::read::GzDecoder;

    use super::*;

    #[test]
    fn computes_cycles_from_ir_and_cache_misses() {
        let metrics = compute_simulation_metrics(SimulationEvents {
            ir: 1_000,
            i1mr: 10,
            d1mr: 20,
            d1mw: 30,
            ilmr: 1,
            dlmr: 2,
            dlmw: 3,
            ..SimulationEvents::default()
        });

        assert_eq!(metrics.l1_misses, 60);
        assert_eq!(metrics.ll_misses, 6);
        assert_eq!(metrics.cycles, 1_000 + 60 * 5 + 6 * 35);
        assert!((metrics.estimated_ns - 503.333_333_333_333_3).abs() < 1e-6);
    }

    #[test]
    fn prefers_icycles_when_present() {
        let metrics = compute_simulation_metrics(SimulationEvents {
            ir: 1_000,
            icycles: Some(1_250),
            sys: Some(50),
            ..SimulationEvents::default()
        });

        assert_eq!(metrics.cycles, 1_300);
        assert_eq!(metrics.ir, 1_000);
    }

    #[test]
    fn demangles_rust_cpp_and_strips_callgrind_cycle_suffixes() {
        assert_eq!(
            demangle_symbol("_ZN10oxc_parser6Parser5parse17h0123456789abcdefE'2"),
            "oxc_parser::Parser::parse"
        );
        assert_eq!(demangle_symbol("_ZN3foo3barEi"), "foo::bar(int)");
        assert_eq!(
            demangle_symbol("oxc_lexer::Lexer::next_token::hdeadbeef01234567"),
            "oxc_lexer::Lexer::next_token"
        );
    }

    #[test]
    fn parses_compressed_names_instr_line_positions_and_isolates_codspeed_marker() {
        let sample = r"
# callgrind format
# codspeed: tasks/benchmark/benches/parser.rs::parser::antd.js
version: 1
creator: callgrind-3.22.0
pid: 4242
cmd: ./target/release/deps/parser-abc
positions: instr line
events: Ir Dr Dw I1mr D1mr D1mw ILmr DLmr DLmw

ob=(1) /repo/target/release/deps/parser
fl=(1) /repo/crates/oxc_parser/src/lib.rs
fn=(1) main
0x1000 10 50000 1000 500 0 0 0 0 0 0
cfn=(2) __codspeed_root_frame__
calls=1 20
0x1010 +2 100000 2000 1000 10 20 0 1 2 0

fn=(2)
0x2000 20 500 0 0 0 0 0 0 0 0
cfn=(3) _ZN10oxc_parser6Parser5parse17h0123456789abcdefE
calls=1 42
0x2008 +1 99500 2000 1000 10 20 0 1 2 0

fn=(3)
0x3000 42 40000 1000 500 4 6 0 1 0 0
cfl=(2) /repo/crates/oxc_parser/src/lexer.rs
cfn=(4) _ZN9oxc_lexer5Lexer10next_token17hfedcba9876543210E
calls=120 88
0x3010 +3 59500 1000 500 6 14 0 0 2 0

fl=(2)
fn=(4)
0x4000 88 59500 1000 500 6 14 0 0 2 0
";

        let parsed = parse_callgrind_str(sample).expect("parse sample callgrind");
        assert_eq!(parsed.metadata.pid, Some(4242));
        assert_eq!(
            parsed.metadata.codspeed_uri.as_deref(),
            Some("tasks/benchmark/benches/parser.rs::parser::antd.js")
        );

        let built = build_profile_from_files(
            "tasks/benchmark/benches/parser.rs::parser::antd.js",
            &[parsed],
        )
        .expect("build profile");

        // main() (50_000 Ir) and __codspeed_root_frame__ (500 Ir) must be excluded.
        assert_eq!(built.events.ir, 99_500);
        assert_eq!(built.metrics.l1_misses, 30);
        assert_eq!(built.metrics.ll_misses, 3);
        assert_eq!(built.metrics.cycles, 99_500 + 30 * 5 + 3 * 35);
        assert_eq!(built.profile.version, 1);
        assert_eq!(built.profile.root.inclusive.cycles, built.metrics.cycles);
        assert_eq!(built.profile.root.children.len(), 1);

        let parser_node = &built.profile.root.children[0];
        let parser_name =
            &built.profile.strings[built.profile.frames[parser_node.frame_index].function_index];
        assert_eq!(parser_name, "oxc_parser::Parser::parse");
        assert_eq!(parser_node.children.len(), 1);

        // Verify gzip + JSON roundtrip matches canonical JSON and SHA-256 hash.
        let mut decoder = GzDecoder::new(built.profile_gzip.as_slice());
        let mut decompressed = Vec::new();
        decoder.read_to_end(&mut decompressed).expect("gunzip");
        assert_eq!(decompressed, built.profile_json);
        assert_eq!(built.profile_hash.len(), 64);
        assert_eq!(hash_profile_sha256(&decompressed), built.profile_hash);

        let roundtrip: BenchyProfileV1 =
            serde_json::from_slice(&decompressed).expect("deserialize BenchyProfileV1");
        assert_eq!(roundtrip, built.profile);
    }

    #[test]
    fn handles_recursive_call_cycles_without_infinite_recursion_or_inflation() {
        let sample = r"
events: Ir
fl=expr.rs
fn=parse_expr
10 1000
cfn=parse_binary
calls=1 20
11 2500

fn=parse_binary
20 1500
cfn=parse_expr
calls=1 10
21 1000
";
        let parsed = parse_callgrind_str(sample).expect("parse cyclic callgrind");
        let built = build_profile_from_files("parser::expr", &[parsed]).expect("build profile");
        assert_eq!(built.events.ir, 2_500);
        assert_eq!(built.metrics.cycles, 2_500);
        assert_eq!(built.profile.root.inclusive.cycles, built.metrics.cycles);
    }

    #[test]
    fn ignores_inline_fi_fe_file_switches_and_conserves_diamond_totals() {
        let sample = r"
events: Ir I1mr ILmr
ob=(1) /repo/target/release/parser
fl=(1) /repo/crates/oxc_parser/src/lib.rs
fn=(1) oxc_parser::Parser::parse
10 1000 4 1
fi=(2) /rustc/library/core/src/mem/maybe_uninit.rs
20 500 2 0
fe=(1)
cfn=(2) oxc_parser::Parser::parse_stmt
calls=1 30
12 3000 6 1
cfn=(3) oxc_parser::Parser::parse_expr
calls=1 40
13 2000 4 1

fl=(1)
fn=(2)
30 1500 3 0
cfn=(4) oxc_parser::Lexer::next_token
calls=3 50
31 1500 3 1

fl=(1)
fn=(3)
40 1000 2 0
cfn=(4)
calls=2 50
41 1000 2 1

fl=(3) /repo/crates/oxc_parser/src/lexer.rs
fn=(4)
50 2500 5 2
";
        let parsed = parse_callgrind_str(sample).expect("parse fi/fe diamond");
        let built = build_profile_from_files("parser::diamond", &[parsed]).expect("build profile");

        // Exact sum of self_events: 1000 + 500 + 1500 + 1000 + 2500 = 6500 Ir
        assert_eq!(built.events.ir, 6_500);
        assert_eq!(built.metrics.l1_misses, 16);
        assert_eq!(built.metrics.ll_misses, 3);
        // Single root (Parser::parse), NOT split by fi=(2) maybe_uninit.rs!
        assert_eq!(built.profile.root.children.len(), 1);
        let root_fn = &built.profile.root.children[0];
        assert_eq!(
            built.profile.strings[built.profile.frames[root_fn.frame_index].function_index],
            "oxc_parser::Parser::parse"
        );
        assert_eq!(root_fn.self_cost.ir, 1_500);
        assert_eq!(built.profile.root.inclusive.ir, 6_500);
        assert_eq!(built.profile.root.inclusive.cycles, built.metrics.cycles);
    }

    #[test]
    fn merges_multi_thread_files_and_parses_profile_folder_metadata() {
        let tmp_dir =
            std::env::temp_dir().join(format!("benchy-callgrind-test-{}", std::process::id()));
        let _ = fs::remove_dir_all(&tmp_dir);
        fs::create_dir_all(tmp_dir.join("results")).expect("mkdir results");

        fs::write(
            tmp_dir.join("results/7777.json"),
            r#"{"pid": 7777, "uri": "crates/rolldown_bench/benches/bundle.rs::bundle::rome_ts"}"#,
        )
        .expect("write metadata");

        let thread1 = r"
pid: 7777
thread: 1
events: Ir I1mr ILmr
fl=crates/rolldown/src/bundler.rs
fn=rolldown::Bundler::scan
10 10000 10 1
";
        let thread2 = r"
pid: 7777
thread: 2
events: Ir I1mr ILmr
fl=crates/rolldown/src/bundler.rs
fn=rolldown::Bundler::scan
10 6000 4 2
";
        fs::write(tmp_dir.join("callgrind.7777.out"), thread1).expect("write thread1");
        fs::write(tmp_dir.join("callgrind.7777.out-02"), thread2).expect("write thread2");

        let benchmarks = parse_profile_folder(&tmp_dir).expect("parse folder");
        let _ = fs::remove_dir_all(&tmp_dir);

        assert_eq!(benchmarks.len(), 1);
        let bench = &benchmarks[0];
        assert_eq!(
            bench.uri,
            "crates/rolldown_bench/benches/bundle.rs::bundle::rome_ts"
        );
        assert_eq!(
            bench.file_path.as_deref(),
            Some("crates/rolldown_bench/benches/bundle.rs")
        );
        assert_eq!(bench.group, "bundle");
        assert_eq!(bench.name, "rome_ts");
        assert_eq!(bench.events.ir, 16_000);
        assert_eq!(bench.metrics.l1_misses, 14);
        assert_eq!(bench.metrics.ll_misses, 3);
        assert_eq!(bench.metrics.cycles, 16_000 + 14 * 5 + 3 * 35);
    }

    #[test]
    fn skips_codspeed_metadata_and_program_termination_dumps() {
        let tmp_dir =
            std::env::temp_dir().join(format!("benchy-callgrind-skip-{}", std::process::id()));
        let _ = fs::remove_dir_all(&tmp_dir);
        fs::create_dir_all(&tmp_dir).expect("mkdir");

        let metadata_dump = r"
pid: 9001
part: 1
desc: Trigger: Client Request: Metadata: codspeed-rust 6.1.0
events: Ir
fl=main.rs
fn=main
1 10
";
        let bench_dump = r"
pid: 9001
part: 2
desc: Trigger: Client Request: tasks/benchmark/benches/parser.rs::parser::parser[antd.js]
events: Ir I1mr ILmr
fl=crates/oxc_parser/src/lib.rs
fn=criterion2::codspeed::bencher::WrapperRunner::run
10 50 0 0
cfn=oxc_parser::Parser::parse
calls=1 42
11 100000 10 2
fn=oxc_parser::Parser::parse
42 99990 10 2
cfn=tiny_helper
calls=1 50
43 10 0 0
fn=tiny_helper
50 10 0 0
";
        let termination_dump = r"
pid: 9001
desc: Trigger: Program termination
events: Ir
fl=main.rs
fn=main
1 5
";

        fs::write(tmp_dir.join("callgrind.9001.out.1"), metadata_dump).expect("write metadata");
        fs::write(tmp_dir.join("callgrind.9001.out.2"), bench_dump).expect("write bench");
        fs::write(tmp_dir.join("callgrind.9001.out"), "").expect("write empty placeholder");
        fs::write(tmp_dir.join("callgrind.9001.out-01"), termination_dump).expect("write term");

        let benchmarks = parse_profile_folder(&tmp_dir).expect("parse folder");
        let _ = fs::remove_dir_all(&tmp_dir);

        assert_eq!(benchmarks.len(), 1);
        let bench = &benchmarks[0];
        assert_eq!(
            bench.uri,
            "tasks/benchmark/benches/parser.rs::parser::parser[antd.js]"
        );
        assert_eq!(bench.group, "parser");
        assert_eq!(bench.name, "parser[antd.js]");
        // tiny_helper (10 Ir < 0.05% of 100_000) is pruned into parent self_cost without losing cycles.
        assert_eq!(bench.events.ir, 100_000);
        assert_eq!(bench.metrics.cycles, 100_000 + 10 * 5 + 2 * 35);
        assert_eq!(bench.profile.root.children.len(), 1);
        assert_eq!(bench.profile.root.children[0].children.len(), 0);
        assert_eq!(bench.profile.root.children[0].self_cost.ir, 100_000);
    }
}
