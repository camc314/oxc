use cpp_demangle::{DemangleOptions, Symbol as CppSymbol};
use rustc_demangle::try_demangle;

/// Strips Callgrind recursion-instance suffix before demangling and removes
/// Rust trailing disambiguator hashes so names match cleanly across commits.
#[must_use]
pub fn demangle_symbol(raw: &str) -> String {
    let trimmed = raw.trim();
    if trimmed.is_empty() {
        return String::new();
    }

    let base = strip_callgrind_cycle_suffix(trimmed);

    if let Ok(demangled) = try_demangle(base) {
        return format!("{demangled:#}");
    }

    if (base.starts_with("_Z") || base.starts_with("__Z"))
        && let Ok(symbol) = CppSymbol::new(base)
        && let Ok(formatted) = symbol.demangle(&DemangleOptions::default())
    {
        return formatted;
    }

    strip_rust_hash_suffix(base).to_owned()
}

fn strip_callgrind_cycle_suffix(symbol: &str) -> &str {
    if let Some((prefix, suffix)) = symbol.rsplit_once('\'')
        && !suffix.is_empty()
        && suffix.bytes().all(|byte| byte.is_ascii_digit())
    {
        return prefix;
    }
    symbol
}

fn strip_rust_hash_suffix(symbol: &str) -> &str {
    if let Some((prefix, suffix)) = symbol.rsplit_once("::h")
        && suffix.len() == 16
        && suffix.bytes().all(|byte| byte.is_ascii_hexdigit())
    {
        return prefix;
    }
    symbol
}
