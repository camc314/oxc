#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
# Extract the exact implementation from the worktree, avoiding a test-only copy.
sed -n '/^\/\/\/ One bit per byte/,/^}$/p' idscan/crates/oxc_parser/src/lexer/identifier.rs > scratch/idmask.rs
cat >>scratch/idmask.rs <<'RS'
fn check(chunk: [u8; 16]) {
    let mut reference = 0;
    for (lane, byte) in chunk.into_iter().enumerate() {
        if !(byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'$')) {
            reference |= 1 << lane;
        }
    }
    assert_eq!(identifier_end_mask(&chunk), reference, "{chunk:?}");
}
fn main() {
    let mut cases = 0;
    for base in [b'x', b'!', 0xff, 0] {
        for lane in 0..16 {
            for b in 0..=255 {
                let mut chunk = [base; 16];
                chunk[lane] = b;
                check(chunk);
                cases += 1;
            }
        }
    }
    let mut seed = 0xc2b2ae3d_u32;
    for _ in 0..1_000_000 {
        let mut chunk = [0; 16];
        for b in &mut chunk {
            seed ^= seed << 13;
            seed ^= seed >> 17;
            seed ^= seed << 5;
            *b = (seed >> 24) as u8;
        }
        check(chunk);
        cases += 1;
    }
    println!("Matched scalar: {cases} chunks, {} lanes", cases * 16);
}
RS
(cd idscan && rustc -O --edition 2024 ../scratch/idmask.rs -o ../scratch/idmask)
scratch/idmask > evidence/idscan-mask.log
