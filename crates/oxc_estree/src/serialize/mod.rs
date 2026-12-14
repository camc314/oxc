// Methods which are trivial or just delegate to other methods are marked `#[inline(always)]`
#![expect(clippy::inline_always)]

use itoa::Buffer as ItoaBuffer;

use oxc_data_structures::{
    code_buffer::{CodeBuffer, IndentChar},
    stack::NonEmptyStack,
};

mod blanket;
mod concat;
mod config;
mod formatter;
mod primitives;
mod sequences;
mod strings;
mod structs;
use sequences::ESTreeSequenceSerializer;
use structs::ESTreeStructSerializer;

pub use concat::{Concat2, Concat3, ConcatElement};
pub use config::{Config, ConfigFixes, ConfigNoFixes};
pub use formatter::{CompactFormatter, Formatter, PrettyFormatter};
pub use sequences::SequenceSerializer;
pub use strings::{JsonSafeString, LoneSurrogatesString};
pub use structs::{ESTreeSpan, FlatStructSerializer, StructSerializer};

/// Trait for types which can be serialized to ESTree.
pub trait ESTree {
    fn serialize<S: Serializer>(&self, serializer: S);
}

/// Trait for serializers.
pub trait Serializer {
    /// `true` if serializer's formatter produces compact JSON (not pretty-printed JSON).
    const IS_COMPACT: bool = Self::Formatter::IS_COMPACT;

    /// Type of `Formatter` this serializer uses.
    type Formatter: Formatter;

    /// Type of struct serializer this serializer uses.
    type StructSerializer: StructSerializer;
    /// Type of sequence serializer this serializer uses.
    type SequenceSerializer: SequenceSerializer;

    /// Get whether output should contain TS fields.
    fn include_ts_fields(&self) -> bool;

    /// Get whether output should contain `range` fields.
    fn ranges(&self) -> bool;

    /// Try to write a complete standalone ESTree identifier. Returning false leaves
    /// the serializer unchanged and requests ordinary field-by-field serialization.
    #[doc(hidden)]
    fn try_serialize_identifier(
        &mut self,
        _name: JsonSafeString<'_>,
        _span: impl ESTreeSpan,
    ) -> bool {
        false
    }

    /// Serialize struct.
    fn serialize_struct(self) -> Self::StructSerializer;

    /// Start an object with a JSON-safe ESTree type name.
    fn serialize_struct_with_type(self, name: JsonSafeString<'_>) -> Self::StructSerializer
    where
        Self: Sized,
    {
        let mut state = self.serialize_struct();
        state.serialize_field("type", &name);
        state
    }

    /// Serialize sequence.
    fn serialize_sequence(self) -> Self::SequenceSerializer;

    /// Record path to current node in `fixes_buffer`.
    ///
    /// Used by serializers for the `value` field of `BigIntLiteral` and `RegExpLiteral`.
    /// These nodes cannot be serialized to JSON, because JSON doesn't support `BigInt`s or `RegExp`s.
    /// "Fix paths" can be used on JS side to locate these nodes and set their `value` fields correctly.
    fn record_fix_path(&mut self);

    /// Get mutable reference to buffer.
    fn buffer_mut(&mut self) -> &mut CodeBuffer;

    /// Get mutable references to buffer and formatter.
    fn buffer_and_formatter_mut(&mut self) -> (&mut CodeBuffer, &mut Self::Formatter);
}

/// ESTree serializer which produces compact JSON.
pub type CompactSerializer = ESTreeSerializer<ConfigNoFixes, CompactFormatter>;

/// ESTree serializer which produces pretty JSON.
pub type PrettySerializer = ESTreeSerializer<ConfigNoFixes, PrettyFormatter>;

/// ESTree serializer which produces compact JSON.
pub type CompactFixesSerializer = ESTreeSerializer<ConfigFixes, CompactFormatter>;

/// ESTree serializer which produces pretty JSON.
pub type PrettyFixesSerializer = ESTreeSerializer<ConfigFixes, PrettyFormatter>;

/// ESTree serializer.
pub struct ESTreeSerializer<C: Config, F: Formatter> {
    buffer: CodeBuffer,
    formatter: F,
    trace_path: NonEmptyStack<TracePathPart>,
    fixes_buffer: CodeBuffer,
    config: C,
}

impl<C: Config, F: Formatter> ESTreeSerializer<C, F> {
    /// Create new [`ESTreeSerializer`].
    pub fn new(include_ts_fields: bool, ranges: bool) -> Self {
        Self {
            buffer: CodeBuffer::with_indent(IndentChar::Space, 2),
            formatter: F::new(),
            trace_path: NonEmptyStack::new(TracePathPart::Index(0)),
            fixes_buffer: CodeBuffer::new(),
            config: C::new(include_ts_fields, ranges),
        }
    }

    /// Create new [`ESTreeSerializer`] with specified buffer capacity.
    pub fn with_capacity(capacity: usize, include_ts_fields: bool, ranges: bool) -> Self {
        Self {
            buffer: CodeBuffer::with_capacity_and_indent(capacity, IndentChar::Space, 2),
            formatter: F::new(),
            trace_path: NonEmptyStack::new(TracePathPart::Index(0)),
            fixes_buffer: CodeBuffer::new(),
            config: C::new(include_ts_fields, ranges),
        }
    }

    /// Serialize `node` and output a `JSON` string containing
    /// `{ "node": { ... }, "fixes": [ ... ]}`, where `node` is the serialized AST node,
    /// and `fixes` is a list of paths to any `Literal`s which are `BigInt`s or `RegExp`s.
    ///
    /// The `value` field of these nodes cannot be serialized to JSON, because JSON doesn't support
    /// `BigInt`s or `RegExp`s. The `fixes` paths can be used on JS side to locate these nodes
    /// and set their `value` fields correctly.
    ///
    /// # Panics
    ///
    /// Panics if serializer's config does not enable fixes.
    pub fn serialize_with_fixes<T: ESTree>(mut self, node: &T) -> String {
        // For the built-in configs in this crate, `fixes()` is `#[inline(always)]` and returns a constant,
        // so compiler will remove this assertion when fixes are enabled
        assert!(
            self.config.fixes(),
            "Cannot call `serialize_with_fixes` on a serializer without fixes enabled"
        );

        self.buffer.print_str("{\"node\":\n");

        node.serialize(&mut self);

        debug_assert!(self.trace_path.is_exhausted());
        debug_assert_eq!(self.trace_path[0], TracePathPart::DUMMY);

        self.buffer.print_str("\n,\"fixes\":[");
        if !self.fixes_buffer.is_empty() {
            let fixes_buffer = self.fixes_buffer.as_str();
            // Omit leading `,`
            self.buffer.print_str(&fixes_buffer[1..]);
        }
        self.buffer.print_str("]}");

        self.buffer.into_string()
    }

    /// Consume this [`ESTreeSerializer`] and convert buffer to string.
    pub fn into_string(self) -> String {
        self.buffer.into_string()
    }
}

impl<C: Config, F: Formatter> Default for ESTreeSerializer<C, F> {
    #[inline(always)]
    fn default() -> Self {
        Self::new(true, false)
    }
}

impl<'s, C: Config, F: Formatter> Serializer for &'s mut ESTreeSerializer<C, F> {
    type Formatter = F;
    type StructSerializer = ESTreeStructSerializer<'s, C, F>;
    type SequenceSerializer = ESTreeSequenceSerializer<'s, C, F>;

    /// Get whether output should contain TS fields.
    #[inline(always)]
    fn include_ts_fields(&self) -> bool {
        self.config.include_ts_fields()
    }

    /// Get whether output should contain `range` fields.
    #[inline(always)]
    fn ranges(&self) -> bool {
        self.config.ranges()
    }

    fn try_serialize_identifier(
        &mut self,
        name: JsonSafeString<'_>,
        span: impl ESTreeSpan,
    ) -> bool {
        if !F::IS_COMPACT || !F::CAN_SKIP_CALLBACKS {
            return false;
        }

        // All three TS-only fields are constant on these leaves. No child can record
        // a BigInt or RegExp fix, so the parent's trace path can stay untouched.
        let (prefix, suffix) = if self.include_ts_fields() {
            (
                r#"{"type":"Identifier","decorators":[],"name":""#,
                r#"","optional":false,"typeAnnotation":null,"start":"#,
            )
        } else {
            (r#"{"type":"Identifier","name":""#, r#"","start":"#)
        };
        let [start, end] = span.range();
        let mut start_buf = ItoaBuffer::new();
        let mut end_buf = ItoaBuffer::new();
        let start = start_buf.format(start);
        let end = end_buf.format(end);

        if self.ranges() {
            self.buffer.print_strs_array([
                prefix,
                name.0,
                suffix,
                start,
                r#","end":"#,
                end,
                r#","range":["#,
                start,
                ",",
                end,
                "]}",
            ]);
        } else {
            self.buffer.print_strs_array([prefix, name.0, suffix, start, r#","end":"#, end, "}"]);
        }
        true
    }

    /// Serialize struct.
    #[inline(always)]
    fn serialize_struct(self) -> ESTreeStructSerializer<'s, C, F> {
        ESTreeStructSerializer::new(self)
    }

    #[inline(always)]
    fn serialize_struct_with_type(self, name: JsonSafeString<'_>) -> Self::StructSerializer {
        ESTreeStructSerializer::new_with_type(self, name)
    }

    /// Serialize sequence.
    #[inline(always)]
    fn serialize_sequence(self) -> ESTreeSequenceSerializer<'s, C, F> {
        ESTreeSequenceSerializer::new(self)
    }

    /// Record path to current node in `fixes_buffer`.
    ///
    /// Used by serializers for the `value` field of `BigIntLiteral` and `RegExpLiteral`.
    /// These nodes cannot be serialized to JSON, because JSON doesn't support `BigInt`s or `RegExp`s.
    /// "Fix paths" can be used on JS side to locate these nodes and set their `value` fields correctly.
    fn record_fix_path(&mut self) {
        if !self.config.fixes() {
            return;
        }

        self.fixes_buffer.print_str(",[");

        // First part is a dummy, last part is `"value"`, so skip them
        let parts = self.trace_path.as_slice();
        let parts = &parts[1..parts.len() - 1];
        for (index, part) in parts.iter().enumerate() {
            if index > 0 {
                self.fixes_buffer.print_ascii_byte(b',');
            }
            match *part {
                TracePathPart::Key(key) => {
                    self.fixes_buffer.print_strs_array(["\"", key, "\""]);
                }
                TracePathPart::Index(index) => {
                    let mut buffer = ItoaBuffer::new();
                    let s = buffer.format(index);
                    self.fixes_buffer.print_str(s);
                }
            }
        }

        self.fixes_buffer.print_ascii_byte(b']');
    }

    /// Get mutable reference to buffer.
    #[inline(always)]
    fn buffer_mut(&mut self) -> &mut CodeBuffer {
        &mut self.buffer
    }

    /// Get mutable references to buffer and formatter.
    #[inline(always)]
    fn buffer_and_formatter_mut(&mut self) -> (&mut CodeBuffer, &mut F) {
        (&mut self.buffer, &mut self.formatter)
    }
}

/// Element of a trace path.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum TracePathPart {
    Key(&'static str),
    Index(usize),
}

impl TracePathPart {
    pub const DUMMY: Self = TracePathPart::Index(0);
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Clone, Copy)]
    struct Span;

    impl ESTreeSpan for Span {
        fn range(self) -> [u32; 2] {
            [0, u32::MAX]
        }
    }

    // Custom formatters can request compact output and still use callbacks.
    struct CustomFormatter;

    impl Formatter for CustomFormatter {
        const IS_COMPACT: bool = true;

        fn new() -> Self {
            Self
        }

        fn before_first_element(&mut self, buffer: &mut CodeBuffer) {
            buffer.print_ascii_byte(b' ');
        }

        fn before_later_element(&mut self, _buffer: &mut CodeBuffer) {}

        fn before_field_value(&mut self, buffer: &mut CodeBuffer) {
            buffer.print_ascii_byte(b' ');
        }

        fn after_last_element(&mut self, _buffer: &mut CodeBuffer) {}
    }

    #[test]
    fn custom_compact_callbacks() {
        let mut serializer = ESTreeSerializer::<ConfigNoFixes, CustomFormatter>::new(false, false);
        let mut state =
            (&mut serializer).serialize_struct_with_type(JsonSafeString("ThisExpression"));
        state.serialize_span(Span);
        state.end();
        assert_eq!(
            serializer.into_string(),
            r#"{ "type": "ThisExpression","start": 0,"end": 4294967295}"#
        );
    }

    #[test]
    fn compact_identifier() {
        for ts in [false, true] {
            for ranges in [false, true] {
                let mut serializer = CompactSerializer::new(ts, ranges);
                let name = JsonSafeString("π");
                assert!((&mut serializer).try_serialize_identifier(JsonSafeString(name.0), Span));
                let mut expected = CompactSerializer::new(ts, ranges);
                let mut state = (&mut expected).serialize_struct();
                state.serialize_field("type", &JsonSafeString("Identifier"));
                state.serialize_ts_field("decorators", &[false; 0]);
                state.serialize_field("name", &name);
                state.serialize_ts_field("optional", &false);
                state.serialize_ts_field("typeAnnotation", &None::<bool>);
                state.serialize_span(Span);
                state.end();
                assert_eq!(serializer.into_string(), expected.into_string());

                let mut pretty = PrettySerializer::new(ts, ranges);
                assert!(!(&mut pretty).try_serialize_identifier(JsonSafeString(name.0), Span));
                assert_eq!(pretty.into_string(), "");

                let mut custom =
                    ESTreeSerializer::<ConfigNoFixes, CustomFormatter>::new(ts, ranges);
                assert!(!(&mut custom).try_serialize_identifier(JsonSafeString(name.0), Span));
                assert_eq!(custom.into_string(), "");
            }
        }
    }
}
