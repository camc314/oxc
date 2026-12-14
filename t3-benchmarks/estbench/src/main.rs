use oxc_allocator::Allocator;
use oxc_parser::{ParseOptions, Parser};
use oxc_span::SourceType;
use std::{fs, hint::black_box, time::Instant};
fn main() {
    let files: Vec<_> = fs::read_to_string("paths")
        .unwrap()
        .lines()
        .map(|p| {
            let dts = [".d.ts", ".d.cts", ".d.mts"]
                .iter()
                .any(|ext| p.ends_with(ext));
            let cjs = !dts && (p.ends_with(".cts") || p.ends_with(".cjs"));
            let ty = if dts {
                SourceType::d_ts()
            } else if p.ends_with("tsx") {
                SourceType::tsx()
            } else if p.ends_with("jsx") {
                SourceType::jsx()
            } else if p.ends_with("ts") {
                SourceType::ts()
            } else {
                SourceType::mjs()
            };
            let ty = if cjs {
                ty.with_commonjs(true)
            } else {
                ty.with_module(true)
            };
            (fs::read_to_string(format!("bench/corpus/{p}")).unwrap(), ty)
        })
        .collect();
    let alloc = Allocator::default();
    let mut programs = Vec::with_capacity(files.len());
    for (text, ty) in &files {
        let ret = Parser::new(&alloc, text, *ty)
            .with_options(ParseOptions {
                enable_ident_hashes: false,
                ..Default::default()
            })
            .parse();
        assert!(ret.diagnostics.is_empty());
        let mut program = ret.program;
        oxc_ast_visit::utf8_to_utf16::Utf8ToUtf16::new(text)
            .convert_program_and_comments(&mut program);
        programs.push((program, ty.is_typescript()));
    }
    for i in 0..4 {
        for ranges in [false, true] {
            let now = Instant::now();
            let mut size = 0;
            for (program, ts) in &programs {
                size += black_box(program.to_estree_json_with_fixes(*ts, ranges)).len();
            }
            if i > 0 {
                println!(
                    "{} {} {}",
                    ranges,
                    now.elapsed().as_secs_f64() * 1000.,
                    size
                );
            }
        }
    }
}
