/// A translation from UTF-8 offset to UTF-16 offset.
#[derive(Clone, Copy)]
#[repr(align(8))]
pub struct Translation {
    /// UTF-8 byte offset of the end of a Unicode character.
    ///
    /// Exceptions are the entries pushed before the source text is scanned:
    /// * Dummy first entry, where it's 0.
    /// * Entry for a trimmed prefix, where it's the length of the prefix.
    ///
    /// `utf8_offset - utf16_difference` is the UTF-16 offset of the same position.
    /// [`Utf8ToUtf16Converter::convert_offset_back`] relies on that, so this must be the end of the
    /// character, not a position within it.
    ///
    /// [`Utf8ToUtf16Converter::convert_offset_back`]: super::Utf8ToUtf16Converter::convert_offset_back
    pub utf8_offset: u32,
    /// Number to subtract from UTF-8 byte offset to get UTF-16 char offset
    /// for UTF-8 offsets on or after `utf8_offset`
    pub utf16_difference: u32,
}

const CHUNK_SIZE: usize = 64;

/// Build table of translations from UTF-8 offsets to UTF-16 offsets.
///
/// `offset` is the number of bytes trimmed off the start of the source text.
/// Those bytes should be trimmed off, *before* passing the source text to this function.
/// Usually 0, unless trimming a BOM, or the leading newline of a partial source, from start of file.
/// Offsets recorded in the table are relative to the *untrimmed* source.
///
/// Process bulk of source text in chunks of 64 bytes, using SIMD instructions.
/// This should be much faster than byte-by-byte processing, assuming non-ASCII chars are rare in source code.
///
/// Translation as follows:
///
/// * 1-byte UTF-8 sequence
///   = 1st byte 0xxxxxxx (0 - 0x7F)
///   -> 1 x UTF-16 char
///   UTF-16 len = UTF-8 len
/// * 2-byte UTF-8 sequence
///   = 1st byte 110xxxxx (0xC0 - 0xDF), remaining bytes 10xxxxxx (0x80 - 0xBF)
///   -> 1 x UTF-16
///   UTF-16 len = UTF-8 len - 1
/// * 3-byte UTF-8 sequence
///   = 1st byte 1110xxxx (0xE0 - 0xEF), remaining bytes 10xxxxxx (0x80 - 0xBF)
///   -> 1 x UTF-16
///   UTF-16 len = UTF-8 len - 2
/// * 4-byte UTF-8 sequence
///   = 1st byte 1111xxxx (0xF0 - 0xFF), remaining bytes 10xxxxxx (0x80 - 0xBF)
///   -> 2 x UTF-16
///   UTF-16 len = UTF-8 len - 2
///
/// So UTF-16 offset = UTF-8 offset - count of bytes `>= 0xC0` - count of bytes `>= 0xE0`
pub fn build_translations(source_text: &str, translations: &mut Vec<Translation>, offset: u32) {
    // Running counter of difference between UTF-8 and UTF-16 offset
    let mut utf16_difference = offset;

    // Closure that processes a slice of bytes
    let mut process_slice = |slice: &[u8], start_offset: usize| {
        for (index, &byte) in slice.iter().enumerate() {
            if byte >= 0xC0 {
                let difference_for_this_byte = u32::from(byte >= 0xE0) + 1;
                utf16_difference += difference_for_this_byte;

                // Record the index of the end of this Unicode character, because it's only offsets
                // *after* this Unicode character that need to be shifted.
                // Offsets are relative to the start of the untrimmed source, so `offset` is added
                // back on. Addition cannot overflow because the untrimmed source text is less than
                // `u32::MAX` bytes long (bounded by `MAX_LEN`, defined in `oxc_parser`).
                let bytes_in_char =
                    difference_for_this_byte as usize + usize::from(byte >= 0xF0) + 1;
                #[expect(clippy::cast_possible_truncation)]
                let utf8_offset = (start_offset + index + bytes_in_char) as u32 + offset;
                translations.push(Translation { utf8_offset, utf16_difference });
            }
        }
    };

    // Fixed-size chunks let LLVM vectorize the ASCII check without a scalar
    // alignment prefix. A character spanning chunks is counted once because
    // only its leading byte can be >= 0xC0.
    let (chunks, tail) = source_text.as_bytes().as_chunks::<CHUNK_SIZE>();
    for (index, chunk) in chunks.iter().enumerate() {
        if has_unicode(chunk) {
            process_slice(chunk, index * CHUNK_SIZE);
        }
    }
    process_slice(tail, chunks.len() * CHUNK_SIZE);
}

#[inline]
fn has_unicode(chunk: &[u8; CHUNK_SIZE]) -> bool {
    for byte in chunk {
        if !byte.is_ascii() {
            return true;
        }
    }
    false
}
