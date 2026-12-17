//! Chunked byte searches for comments, strings, JSX text and whitespace.

/// Finds which bytes of a chunk of `LEN` bytes of source are any of a few byte values.
///
/// All bytes of the chunk are checked at once, so what it costs does not depend on what the chunk
/// contains, or on how many byte values are searched for. Unlike a search for the first matching
/// byte, every match in the chunk is found, so code which wants to look at each of them
/// does not start a new search after each one.
///
/// Each matcher is only compiled on the platforms which use it.
///
/// | Matcher   | Chunk    | Used on                                                 |
/// |-----------|----------|---------------------------------------------------------|
/// | `Neon`    | 16 bytes | 64-bit ARM                                              |
/// | `Avx2`    | 32 bytes | x86-64 with AVX2 enabled, or detected for long comments |
/// | `Sse2`    | 16 bytes | x86-64, otherwise                                       |
/// | `Simd128` | 16 bytes | 32-bit WebAssembly built with `simd128`                 |
/// | `Swar`    | 8 bytes  | Everything else                                         |
pub(super) trait ChunkMatcher<const LEN: usize>: Copy {
    /// Indexes of the bytes of a chunk which matched, in ascending order.
    type Matches: Iterator<Item = usize>;

    /// Find the bytes of `chunk` which are any of `needles`.
    fn find<const N: usize>(self, chunk: &[u8; LEN], needles: [u8; N]) -> Self::Matches;
}

/// Indexes of the bytes of a chunk which matched, in ascending order.
///
/// `mask` has one bit set for each byte which matched.
/// The bit for byte `index` is one of the `1 << SHIFT` bits from `index << SHIFT`.
pub(super) struct ByteMatches<const SHIFT: u32> {
    mask: u64,
}

impl<const SHIFT: u32> ByteMatches<SHIFT> {
    /// Number of consecutive matching bytes from the start of the chunk.
    #[inline]
    fn prefix_len(self) -> usize {
        // Invert just the bit which each matcher sets for a match, keeping the gaps
        // between them clear. Counting zero bits now finds the first non-match.
        let all = match SHIFT {
            0 => u64::MAX,              // SSE2, AVX2 and Wasm
            2 => 0x1111_1111_1111_1111, // NEON
            3 => 0x8080_8080_8080_8080, // SWAR
            _ => unreachable!(),
        };
        ((self.mask ^ all).trailing_zeros() >> SHIFT) as usize
    }
}

/// Return the index of the first byte equal to any needle, or `bytes.len()`.
#[inline]
pub(super) fn first_match<const N: usize>(bytes: &[u8], needles: [u8; N]) -> usize {
    let mut rest = bytes;
    while let Some((chunk, tail)) = rest.split_first_chunk() {
        if let Some(n) = BASELINE.find(chunk, needles).next() {
            return bytes.len() - rest.len() + n;
        }
        rest = tail;
    }
    bytes.len() - rest.len() + rest.iter().take_while(|b| !needles.contains(b)).count()
}

/// Count the leading bytes which match any of `needles`.
#[inline]
pub(super) fn matching_prefix_len<const N: usize>(bytes: &[u8], needles: [u8; N]) -> usize {
    let mut rest = bytes;
    while let Some((chunk, tail)) = rest.split_first_chunk() {
        let len = BASELINE.find(chunk, needles).prefix_len();
        if len < chunk.len() {
            return bytes.len() - rest.len() + len;
        }
        rest = tail;
    }
    bytes.len() - rest.len() + rest.iter().take_while(|b| needles.contains(b)).count()
}

impl<const SHIFT: u32> Iterator for ByteMatches<SHIFT> {
    type Item = usize;

    #[inline]
    fn next(&mut self) -> Option<usize> {
        if self.mask == 0 {
            return None;
        }
        let index = (self.mask.trailing_zeros() >> SHIFT) as usize;
        // Clear lowest bit
        self.mask &= self.mask - 1;
        Some(index)
    }
}

/// The matcher which this build can use without checking what the CPU supports.
#[cfg(all(target_arch = "aarch64", target_feature = "neon", target_endian = "little"))]
pub(super) const BASELINE: Neon = Neon(());
#[cfg(all(target_arch = "x86_64", target_feature = "avx2"))]
pub(super) const BASELINE: Avx2 = Avx2(());
#[cfg(all(target_arch = "x86_64", target_feature = "sse2", not(target_feature = "avx2")))]
pub(super) const BASELINE: Sse2 = Sse2(());
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
pub(super) const BASELINE: Simd128 = Simd128(());
#[cfg(not(any(
    all(target_arch = "aarch64", target_feature = "neon", target_endian = "little"),
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "wasm32", target_feature = "simd128"),
)))]
pub(super) const BASELINE: Swar = Swar;

/// Checks 16 bytes at once with NEON instructions.
#[cfg(all(target_arch = "aarch64", target_feature = "neon", target_endian = "little"))]
#[derive(Clone, Copy)]
pub(super) struct Neon(());

#[cfg(all(target_arch = "aarch64", target_feature = "neon", target_endian = "little"))]
impl ChunkMatcher<16> for Neon {
    type Matches = ByteMatches<2>;

    #[inline(always)]
    fn find<const N: usize>(self, chunk: &[u8; 16], needles: [u8; N]) -> Self::Matches {
        use std::arch::aarch64::{
            vceqzq_u8, vdupq_n_u8, veorq_u8, vget_lane_u64, vld1q_u8, vminq_u8,
            vreinterpret_u64_u8, vreinterpretq_u16_u8, vshrn_n_u16,
        };

        // SAFETY: `Neon` is only compiled if NEON is enabled, so the intrinsics are available.
        // `chunk` is 16 bytes, which is what `vld1q_u8` reads.
        let mask = unsafe {
            let bytes = vld1q_u8(chunk.as_ptr());
            // XOR of a byte with a needle is 0 if they are equal, so the smallest of the XORs
            // is 0 if the byte is any of the needles.
            // Comparing with each needle and ORing the results is the obvious way to do this,
            // but LLVM compiles that to 2 more instructions per chunk than this
            // (it loses track of each byte of the result being `0xFF` or 0, and recomputes that).
            let mut smallest_diff = vdupq_n_u8(0xFF);
            for needle in needles {
                smallest_diff = vminq_u8(smallest_diff, veorq_u8(bytes, vdupq_n_u8(needle)));
            }
            let matches = vceqzq_u8(smallest_diff);
            // Each byte of `matches` is `0xFF` or 0. Narrow each to 4 bits, to fit them all
            // in a `u64`, then keep 1 bit of each.
            let nibbles = vshrn_n_u16::<4>(vreinterpretq_u16_u8(matches));
            vget_lane_u64::<0>(vreinterpret_u64_u8(nibbles)) & 0x1111_1111_1111_1111
        };
        ByteMatches { mask }
    }
}

/// Checks 16 bytes at once with SSE2 instructions.
#[cfg(all(target_arch = "x86_64", target_feature = "sse2", not(target_feature = "avx2")))]
#[derive(Clone, Copy)]
pub(super) struct Sse2(());

#[cfg(all(target_arch = "x86_64", target_feature = "sse2", not(target_feature = "avx2")))]
impl ChunkMatcher<16> for Sse2 {
    type Matches = ByteMatches<0>;

    #[inline(always)]
    fn find<const N: usize>(self, chunk: &[u8; 16], needles: [u8; N]) -> Self::Matches {
        use std::arch::x86_64::{
            __m128i, _mm_cmpeq_epi8, _mm_loadu_si128, _mm_movemask_epi8, _mm_or_si128,
            _mm_set1_epi8, _mm_setzero_si128,
        };

        // SAFETY: `Sse2` is only compiled if SSE2 is enabled, so the intrinsics are available.
        // `chunk` is 16 bytes, which is what `_mm_loadu_si128` reads. It does not require
        // the pointer to be aligned.
        let mask = unsafe {
            #[expect(clippy::cast_ptr_alignment)]
            let bytes = _mm_loadu_si128(chunk.as_ptr().cast::<__m128i>());
            let mut matches = _mm_setzero_si128();
            for needle in needles {
                #[expect(clippy::cast_possible_wrap)]
                let needle = _mm_set1_epi8(needle as i8);
                matches = _mm_or_si128(matches, _mm_cmpeq_epi8(bytes, needle));
            }
            // Top bit of each byte of `matches`. The mask is 16 bits, so is not negative.
            #[expect(clippy::cast_sign_loss)]
            let mask = _mm_movemask_epi8(matches) as u32;
            mask
        };
        ByteMatches { mask: u64::from(mask) }
    }
}

/// Checks 32 bytes at once with AVX2 instructions.
///
/// An `Avx2` only exists if the CPU supports AVX2. Code which uses it must be compiled
/// with AVX2 enabled, or it is very slow, as the intrinsics are not inlined.
#[cfg(target_arch = "x86_64")]
#[derive(Clone, Copy)]
pub(super) struct Avx2(());

#[cfg(target_arch = "x86_64")]
impl Avx2 {
    /// Returns an `Avx2` if the CPU supports AVX2.
    /// What the CPU supports is only looked up once. After that, this is a load and a test.
    #[cfg(not(target_feature = "avx2"))]
    #[inline]
    pub(super) fn detect() -> Option<Self> {
        if std::arch::is_x86_feature_detected!("avx2") { Some(Self(())) } else { None }
    }
}

#[cfg(target_arch = "x86_64")]
impl ChunkMatcher<32> for Avx2 {
    type Matches = ByteMatches<0>;

    #[inline(always)]
    fn find<const N: usize>(self, chunk: &[u8; 32], needles: [u8; N]) -> Self::Matches {
        use std::arch::x86_64::{
            __m256i, _mm256_cmpeq_epi8, _mm256_loadu_si256, _mm256_movemask_epi8, _mm256_or_si256,
            _mm256_set1_epi8, _mm256_setzero_si256,
        };

        // SAFETY: `Avx2` only exists if the CPU supports AVX2, so the intrinsics are available.
        // `chunk` is 32 bytes, which is what `_mm256_loadu_si256` reads. It does not require
        // the pointer to be aligned.
        let mask = unsafe {
            #[expect(clippy::cast_ptr_alignment)]
            let bytes = _mm256_loadu_si256(chunk.as_ptr().cast::<__m256i>());
            let mut matches = _mm256_setzero_si256();
            for needle in needles {
                #[expect(clippy::cast_possible_wrap)]
                let needle = _mm256_set1_epi8(needle as i8);
                matches = _mm256_or_si256(matches, _mm256_cmpeq_epi8(bytes, needle));
            }
            // Top bit of each byte of `matches`. Cast to `u32` keeps all 32 bits.
            #[expect(clippy::cast_sign_loss)]
            let mask = _mm256_movemask_epi8(matches) as u32;
            mask
        };
        ByteMatches { mask: u64::from(mask) }
    }
}

/// Checks 16 bytes at once with WebAssembly SIMD instructions.
#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
#[derive(Clone, Copy)]
pub(super) struct Simd128(());

#[cfg(all(target_arch = "wasm32", target_feature = "simd128"))]
impl ChunkMatcher<16> for Simd128 {
    type Matches = ByteMatches<0>;

    #[inline(always)]
    fn find<const N: usize>(self, chunk: &[u8; 16], needles: [u8; N]) -> Self::Matches {
        use std::arch::wasm32::{u8x16_bitmask, u8x16_eq, u8x16_splat, v128, v128_load, v128_or};

        // SAFETY: `Simd128` is only compiled if `simd128` is enabled, so the intrinsics
        // are available. `chunk` is 16 bytes, which is what `v128_load` reads. It does not
        // require the pointer to be aligned.
        let mask = unsafe {
            #[expect(clippy::cast_ptr_alignment)]
            let bytes = v128_load(chunk.as_ptr().cast::<v128>());
            let mut matches = u8x16_splat(0);
            for needle in needles {
                matches = v128_or(matches, u8x16_eq(bytes, u8x16_splat(needle)));
            }
            // Top bit of each byte of `matches`
            u8x16_bitmask(matches)
        };
        ByteMatches { mask: u64::from(mask) }
    }
}

/// Checks 8 bytes at once with integer arithmetic.
#[cfg(not(any(
    all(target_arch = "aarch64", target_feature = "neon", target_endian = "little"),
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "wasm32", target_feature = "simd128"),
)))]
#[derive(Clone, Copy)]
pub(super) struct Swar;

#[cfg(not(any(
    all(target_arch = "aarch64", target_feature = "neon", target_endian = "little"),
    all(target_arch = "x86_64", target_feature = "sse2"),
    all(target_arch = "wasm32", target_feature = "simd128"),
)))]
impl ChunkMatcher<8> for Swar {
    type Matches = ByteMatches<3>;

    #[inline]
    fn find<const N: usize>(self, chunk: &[u8; 8], needles: [u8; N]) -> Self::Matches {
        /// The lower 7 bits of each byte of a chunk.
        const LOW_7_BITS: u64 = u64::from_ne_bytes([0x7F; 8]);
        /// The top bit of each byte of a chunk.
        const TOP_BITS: u64 = u64::from_ne_bytes([0x80; 8]);

        // Little-endian, so that lower bits are for earlier bytes
        let bytes = u64::from_le_bytes(*chunk);
        // Top bit of each byte is set if that byte of `chunk` is none of `needles`
        let mut differs = TOP_BITS;
        for needle in needles {
            let diff = bytes ^ u64::from_ne_bytes([needle; 8]);
            // Adding `0x7F` to the lower 7 bits of a byte sets its top bit if any of them is set,
            // and does not carry into the next byte
            differs &= ((diff & LOW_7_BITS) + LOW_7_BITS) | diff;
        }
        ByteMatches { mask: !differs & TOP_BITS }
    }
}
