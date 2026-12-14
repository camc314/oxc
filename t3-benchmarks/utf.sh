set -e
. ./env.sh
for dir in oxc chunks; do
 cp "$dir/crates/oxc_ast_visit/src/utf8_to_utf16/translation.rs" chosen.rs
 rustc --edition 2024 -C opt-level=3 -C codegen-units=1 -C lto=fat utf.rs -o "utf-$dir"
done
for dir in oxc chunks chunks oxc; do
 ./utf-$dir | sed "s/^/$dir /"
done
