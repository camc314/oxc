//! Classify an identifier using a perfect hash of its length and boundary bytes.
//! The first and last two bytes overlap for short words. Together they cover
//! all bytes up to length four, so only longer hits require a middle check.
//! Both loads are in bounds even for unpadded, decoded escaped identifiers.

use super::Kind;

#[derive(Clone, Copy)]
struct Entry {
    edges: u32,
    middle: [u8; 7],
    len: u8,
    kind: Kind,
}

#[inline]
const fn edges(bytes: &[u8]) -> u32 {
    let len = bytes.len();
    u32::from_le_bytes([bytes[0], bytes[1], bytes[len - 2], bytes[len - 1]])
}

// Collision-free for current keywords. Table construction rejects collisions.
#[inline]
const fn slot(edges: u32, len: u8) -> usize {
    ((edges ^ ((len as u32) << 8)).wrapping_mul(924_334_929) >> 23) as usize
}

static TABLE: [Entry; 512] = {
    let mut table = [Entry { edges: 0, middle: [0; 7], len: 0, kind: Kind::Ident }; 512];
    let mut index = 0;
    while index < Kind::VARIANTS.len() {
        let kind = Kind::VARIANTS[index];
        index += 1;
        if !kind.is_any_keyword() {
            continue;
        }
        let bytes = kind.to_str().as_bytes();
        assert!(bytes.len() >= 2 && bytes.len() <= 11);
        #[expect(clippy::cast_possible_truncation)]
        let len = bytes.len() as u8;
        let edges = edges(bytes);
        let mut middle = [0; 7];
        let mut i = 2;
        while i + 2 < bytes.len() {
            middle[i - 2] = bytes[i];
            i += 1;
        }
        let slot = slot(edges, len);
        assert!(table[slot].len == 0, "keyword hash collision");
        table[slot] = Entry { edges, middle, len, kind };
    }
    table
};

#[expect(clippy::inline_always)]
#[inline(always)]
pub(super) fn match_keyword(bytes: &[u8]) -> Kind {
    let len = bytes.len();
    if !(2..12).contains(&len) {
        return Kind::Ident;
    }
    #[expect(clippy::cast_possible_truncation)]
    let short_len = len as u8;
    let edges = edges(bytes);
    let entry = &TABLE[slot(edges, short_len)];
    if entry.edges == edges
        && entry.len == short_len
        && (len <= 4 || bytes[2..len - 2] == entry.middle[..len - 4])
    {
        entry.kind
    } else {
        Kind::Ident
    }
}

#[cfg(test)]
mod tests {
    use super::{Kind, match_keyword};

    #[test]
    fn verify_complete_spelling() {
        for &kind in Kind::VARIANTS.iter().filter(|kind| kind.is_any_keyword()) {
            let mut bytes = kind.to_str().as_bytes().to_vec();
            assert_eq!(match_keyword(&bytes), kind);
            // For longer keywords, mutations to interior bytes hit the same slot.
            for i in 0..bytes.len() {
                let original = bytes[i];
                bytes[i] = b'_';
                assert_eq!(match_keyword(&bytes), Kind::Ident);
                bytes[i] = original;
            }
        }
    }
}
