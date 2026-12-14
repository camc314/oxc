from pathlib import Path
import re
d=Path('oxc/crates/oxc_parser/src/lexer')
s=(d/'kind.rs').read_text().split('pub const fn to_str')[1]
items=re.findall(r'(\w+) => "([a-z]+)"',s)
items=[(k,w) for k,w in items if k not in 'Decimal NegativeExponential Binary Octal Hex JSXText'.split()]
assert len(items)==87
words=[w for _,w in items]
source='''#[repr(u8)]
#[derive(Clone,Copy)]
enum Kind { Ident, '''+', '.join(k for k,w in items)+''' }
impl Kind {
 const VARIANTS:[Self;87]=['''+','.join('Self::'+k for k,w in items)+'''];
 const fn is_any_keyword(self)->bool { !matches!(self,Self::Ident) }
 const fn to_str(self)->&'static str { match self {
 Self::Ident=>"Identifier",
'''+''.join('Self::'+k+'=>"'+w+'",\n' for k,w in items)+''' } }
}
#[path="original.rs"] mod original;
mod keyword;
fn main(){
 let data=std::fs::read("idents").unwrap();
 let ids:Vec<_>=data.split(|b|*b==0).collect();
 for v in &ids {assert_eq!(original::match_keyword(v) as u8,keyword::match_keyword(v) as u8);}
 for i in 0..24 {
  let before=std::time::Instant::now();
  let first=matches!(i%4,0|3);
  let sum:usize=if first { ids.iter().map(|v|original::match_keyword(v) as usize).sum() } else { ids.iter().map(|v|keyword::match_keyword(v) as usize).sum() };
  println!("{} {} {}",if first{"main"}else{"edges"},before.elapsed().as_secs_f64()*1000.,sum);
 }
}
'''
Path('keybench.rs').write_text(source)
with open('idents','wb') as f:
 pattern=re.compile(rb'[a-zA-Z_$][a-zA-Z_$0-9]*')
 allowed=set(ord(w[0]) for w in words)
 for path in Path('paths').read_text().splitlines():
  for ident in pattern.findall((Path('bench/corpus')/path).read_bytes()):
   if ident[0] in allowed: f.write(ident+b'\0')
