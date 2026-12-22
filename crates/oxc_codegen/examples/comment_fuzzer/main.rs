//! Deterministically mutate tiny programs at Oxc token boundaries.
//! cargo run -p oxc_codegen --example comment_fuzzer -- [--pairs] [seed-substring]
//! Findings go to stdout, counts to stderr. See FINDINGS.md for interpretation.
#![expect(clippy::print_stdout, clippy::print_stderr)]

use std::collections::BTreeMap;

use oxc_allocator::Allocator;
use oxc_ast::ast::Program;
use oxc_codegen::{Codegen, CodegenOptions};
use oxc_parser::{ParseOptions, Source, config::TokensParserConfig};
use oxc_semantic::SemanticBuilder;
use oxc_span::{ContentEq, SourceType};
use pico_args::Arguments;

#[derive(Clone, Copy)]
struct Mode {
    ty: SourceType,
    preserve_parens: bool,
    minify: bool,
}

impl Mode {
    fn parse<'a>(self, arena: &'a Allocator, text: &str) -> Result<Program<'a>, String> {
        let parsed = Source::from_str(text, self.ty, arena).parse_with_options(ParseOptions {
            preserve_parens: self.preserve_parens,
            ..ParseOptions::default()
        });
        if let Some(error) = parsed.diagnostics.first() {
            return Err(error.to_string());
        }
        if let Some(error) =
            SemanticBuilder::new_compiler().build(&parsed.program).diagnostics.first()
        {
            return Err(error.to_string());
        }
        Ok(parsed.program)
    }

    fn print(self, program: &Program<'_>) -> String {
        // CodegenOptions::minify() would disable the very comments we want to test.
        Codegen::new()
            .with_options(CodegenOptions { minify: self.minify, ..CodegenOptions::default() })
            .build(program)
            .code
    }
}

fn comments<'a>(program: &Program<'a>) -> Vec<&'a str> {
    program.comments.iter().map(|c| c.span.source_text(program.source_text)).collect()
}

#[derive(Default)]
struct Stats {
    skipped: usize,
    checked: usize,
    issues: BTreeMap<&'static str, usize>,
}

// Compare without redundant grouping even when the printer receives explicit paren nodes.
fn same_tree(mode: Mode, arena: &Allocator, seed: &Program<'_>, program: &Program<'_>) -> bool {
    if mode.preserve_parens {
        let normalized = Mode { preserve_parens: false, ..mode };
        normalized.parse(arena, program.source_text).is_ok_and(|p| seed.content_eq(&p))
    } else {
        seed.content_eq(program)
    }
}

fn check(mode: Mode, seed: &Program<'_>, input: &str, markers: &[&str], stats: &mut Stats) {
    let arena = Allocator::default();
    let Ok(program) = mode.parse(&arena, input) else {
        assert!(!markers.is_empty(), "Invalid control: {input}");
        stats.skipped += 1;
        return;
    };
    // A newline can insert a semicolon. JSX can swallow markers as text.
    if comments(&program) != markers || !same_tree(mode, &arena, seed, &program) {
        assert!(!markers.is_empty(), "Invalid control: {input}");
        stats.skipped += 1;
        return;
    }

    let first = mode.print(&program);
    let mut second = String::new();
    let mut issues = vec![];
    let mut error = String::new();
    for pass in 1..=2 {
        let text = if pass == 1 { &first } else { &second };
        let printed = match mode.parse(&arena, text) {
            Ok(p) => p,
            Err(message) => {
                issues.push(if pass == 1 { "syntax1" } else { "syntax2" });
                error = message;
                break;
            }
        };
        if !same_tree(mode, &arena, seed, &printed) {
            issues.push(if pass == 1 { "ast1" } else { "ast2" });
        }
        let mut actual = comments(&printed);
        if actual != markers {
            let mut expected = markers.to_vec();
            expected.sort_unstable();
            actual.sort_unstable();
            if actual == expected {
                issues.push(if pass == 1 { "order1" } else { "order2" });
            } else {
                issues.push(if pass == 1 { "comments1" } else { "comments2" });
            }
        }
        if pass == 1 {
            second = mode.print(&printed);
            if first == second {
                break;
            }
            issues.push("unstable");
        }
    }

    if markers.is_empty() {
        assert!(issues.is_empty(), "Unstable control: {input:?} {issues:?} {first:?} {second:?}");
        return;
    }
    stats.checked += 1;
    if !issues.is_empty() {
        for issue in &issues {
            *stats.issues.entry(issue).or_default() += 1;
        }
        println!(
            "{}\t{}\t{}\t{:?}\t{input:?}\t{first:?}\t{second:?}\t{error:?}",
            issues.join(","),
            if mode.minify { "min" } else { "pretty" },
            if mode.preserve_parens { "keep" } else { "strip" },
            seed.source_text
        );
    }
}

fn fuzz(ty: SourceType, source: &str, pairs: bool, stats: &mut Stats) {
    let arena = Allocator::default();
    let parsed = Source::from_str(source, ty, &arena).parse_with_config(
        ParseOptions { preserve_parens: false, ..ParseOptions::default() },
        TokensParserConfig,
    );
    assert!(parsed.diagnostics.is_empty(), "{source}: {:?}", parsed.diagnostics);
    let seed = &parsed.program;
    let mut gaps: Vec<_> = parsed.tokens.iter().map(|token| token.start() as usize).collect();
    gaps.push(source.len());

    for preserve_parens in [true, false] {
        for minify in [false, true] {
            let mode = Mode { ty, preserve_parens, minify };
            check(mode, seed, source, &[], stats);
            for (i, &start) in gaps.iter().enumerate() {
                for marker in
                    ["/*a*/", "//a\n", "\n/*a*/\n", "\n//a\n", "/*!a*/", "/** a */", "\n//!a\n"]
                {
                    let mut input = source.to_owned();
                    input.insert_str(start, marker);
                    check(mode, seed, &input, &[marker.trim()], stats);
                }
                if pairs {
                    for &end in &gaps[i..] {
                        for (a, b) in [("/*a*/", "//b\n"), ("//a\n", "/*b*/")] {
                            let mut input = source.to_owned();
                            input.insert_str(end, b);
                            input.insert_str(start, a);
                            check(mode, seed, &input, &[a.trim(), b.trim()], stats);
                        }
                    }
                }
            }
        }
    }
}

fn main() {
    let mut args = Arguments::from_env();
    let pairs = args.contains("--pairs");
    let filter: String = args.opt_free_from_str().unwrap().unwrap_or_default();
    assert!(args.finish().is_empty(), "expected [--pairs] [seed-substring]");
    let mut stats = Stats::default();
    let mut seeds = 0;
    for line in include_str!("seeds.txt").lines() {
        let (lang, source) = line.split_once(' ').unwrap();
        if !source.contains(&filter) {
            continue;
        }
        let ty = match lang {
            "js" => SourceType::mjs(),
            "ts" => SourceType::ts(),
            "tsx" => SourceType::tsx(),
            _ => panic!("Unknown language: {lang}"),
        };
        fuzz(ty, source, pairs, &mut stats);
        seeds += 1;
    }
    assert!(seeds > 0, "No seeds matched");
    eprintln!(
        "{seeds} seeds, {} checked, {} skipped, {:?}",
        stats.checked, stats.skipped, stats.issues
    );
}
