#![allow(dead_code)]
#[path="chosen.rs"] mod translation;
use std::hint::black_box;
fn main() {
 let files:Vec<_>=std::fs::read_to_string("paths").unwrap().lines()
  .map(|path|std::fs::read_to_string(format!("bench/corpus/{path}")).unwrap()).collect();
 for _ in 0..7 {
  let now=std::time::Instant::now();
  let mut count=0;
  for _ in 0..10 {
   for text in &files {
    let mut v=Vec::with_capacity(16);
    v.push(translation::Translation{utf8_offset:0,utf16_difference:0});
    translation::build_translations(black_box(text), &mut v,0);
    count+=black_box(&v).len();
   }
  }
  println!("{} {}", now.elapsed().as_secs_f64()*100., count);
 }
}
