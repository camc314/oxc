from pathlib import Path
d=Path("experiments/keyword")
d.mkdir(parents=True,exist_ok=True)
s=Path('combined/crates/oxc_parser/src/lexer/keyword.rs').read_text()
for packed,center in [(False,True),(True,False),(True,True)]:
 out=s
 if center:
  out=out.replace('middle: [u8; 7]', 'middle: [u8; 8]').replace('middle: [0; 7]', 'middle: [0; 8]')
  a=out.index('        let mut middle =')
  b=out.index('        let slot =',a)
  out=out[:a]+'''        // Four central bytes cover the unchecked interior of 5..=8 byte
        // words. Eight central bytes suffice for the remaining lengths.
        let mut middle = [0; 8];
        if bytes.len() > 4 {
            let width = if bytes.len() <= 8 { 4 } else { 8 };
            let start = (bytes.len() - width) / 2;
            let mut i = 0;
            while i < width {
                middle[i] = bytes[start + i];
                i += 1;
            }
        }
'''+out[b:]
  out=out.replace('&& (len <= 4 || bytes[2..len - 2] == entry.middle[..len - 4])','''&& match len {
            2..=4 => true,
            5..=8 => {
                let start = (len - 4) / 2;
                bytes[start..start + 4] == entry.middle[..4]
            }
            _ => {
                let start = (len - 8) / 2;
                bytes[start..start + 8] == entry.middle
            }
        }''')
 if packed:
  out=out.replace('    edges: u32,','    key: u64,').replace('    len: u8,\n','').replace('Entry { edges: 0,','Entry { key: 0,').replace(', len: 0, kind:',', kind:').replace('table[slot].len == 0','table[slot].key == 0').replace('{ edges, middle, len, kind }','{ key: key(edges, len), middle, kind }').replace('if entry.edges == edges\n        && entry.len == short_len','if entry.key == key(edges, short_len)')
  out=out.replace('// Collision-free','''#[inline]
const fn key(edges: u32, len: u8) -> u64 {
    ((len as u64) << 32) | edges as u64
}

// Collision-free''')
 name='both' if packed and center else 'packed' if packed else 'center'
 (d/(name+'.rs')).write_text(out)
