#!/bin/bash
set -euo pipefail
cd /workspace
. ./env.sh
test ! -e runs/keyword-variants.log
test -f idents || python3 keybench.py
python3 keyword-variants.py
python3 - <<'PY'
from pathlib import Path
src=Path('keybench.rs').read_text().split('mod keyword;')[0]
variants=['original','edges','center','packed','both']
src+='#[path="keyword.rs"] mod edges;\n'
for x in variants[2:]:
 src+=f'#[path="experiments/keyword/{x}.rs"] mod {x};\n'
src+='''fn main(){
 let data=std::fs::read("idents").unwrap();
 let ids:Vec<_>=data.split_terminator(|b|*b==0).collect();
 let names=["original","edges","center","packed","both"];
 for v in &ids {
'''.replace("data.split_terminator","data[..data.len()-1].split")
for x in variants[1:]:
 src+=f' assert_eq!(original::match_keyword(v) as u8,{x}::match_keyword(v) as u8);\n'
src+=''' }
 for i in 0..22 {
  for j in 0..5 {
   let k=(i/2+if i%2==0{j}else{4-j})%5;
   let before=std::time::Instant::now();
   let sum:usize=match k{
'''
for i,x in enumerate(variants):
 src+=f'{i}=>ids.iter().map(|v|{x}::match_keyword(v) as usize).sum(),\n'
src+='''_=>unreachable!()};
   let elapsed=before.elapsed().as_secs_f64()*1000.;
   if i>=2 {println!("{} {} {} {} {}",names[k],elapsed,sum,i-2,ids.len());}
  }
 }
}
'''
Path('keyvariants.rs').write_text(src)
PY
rustc -O --edition 2024 keyvariants.rs
./keyvariants |tee runs/keyword-variants.log
