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
    let mut alloc = Allocator::default();
    for i in 0..5 {
        let now = Instant::now();
        let mut count = 0;
        for (text, ty) in &files {
            alloc.reset();
            let result = black_box(
                Parser::new(&alloc, text, *ty)
                    .with_options(ParseOptions {
                        enable_ident_hashes: false,
                        ..Default::default()
                    })
                    .parse(),
            );
            assert!(result.diagnostics.is_empty());
            count += result.program.body.len();
        }
        if i > 0 {
            println!("{} {}", now.elapsed().as_secs_f64() * 1000., count);
        }
    }
}
