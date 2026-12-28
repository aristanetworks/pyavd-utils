// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

//! A YAML 1.2 parser with error recovery, span tracking, and optional serde support.
//!
//! `yaml-parser` is designed for tooling and configuration workloads where
//! callers need more than a simple "parse or fail" interface. The crate
//! exposes the following public APIs:
//!
//! - [`parse`] builds an owned AST with spans, comments, anchors, and tags.
//! - [`parse_with_source`] also attaches a shared caller-provided source identifier to every node.
//! - [`parse_with_options`] configures AST parsing with [`ParseOptions`].
//! - [`ParsedYaml`] owns the input text and retains an AST borrowing from it.
//! - [`emit_events`] exposes a lower-level event stream for SAX-style consumers.
//! - [`writer`] and the optional [`serde`] module provide YAML output.
//!
//! # What This Crate Guarantees
//!
//! - Parsing is recovery-oriented: a call may return both parsed documents and
//!   errors.
//! - [`parse`] and [`parse_with_source`] return owned [`Node<'static>`][Node]
//!   values that can outlive the input string. [`ParsedYaml`] instead keeps the
//!   input and borrowing AST together in one self-contained object.
//! - Every public AST node and event carries span information.
//! - Comments, anchors, and tags are preserved where they have a stable public
//!   representation.
//! - Empty input, whitespace-only input, and comments-only input produce zero
//!   documents and zero parse errors.
//! - Multi-document input is represented as one top-level [`Node`] per YAML
//!   document.
//!
//! # Choosing an API
//!
//! Use [`parse`] when you need:
//!
//! - the AST,
//! - spans and comments,
//! - anchors and tags on nodes,
//! - or partial results from malformed input.
//!
//! Use [`emit_events`] when you need:
//!
//! - event-stream access,
//! - scalar presentation style,
//! - flow vs block collection style,
//! - or explicit alias events.
//!
//! Use [`ParsedYaml::parse`] when you can transfer ownership of the input text
//! and want to avoid copying AST strings that can borrow directly from it.
//!
//! Use [`writer::write_yaml_from_events`] when you already have events and want
//! to emit valid YAML text.
//!
//! Enable the `serde` feature and use [`serde`] when you want direct
//! `T: DeserializeOwned` / `T: Serialize` integration.
//!
//! # High-Level Parsing
//!
//! ```
//! use yaml_parser::{Value, parse};
//!
//! let input = "name: jane\nactive: true\n";
//! let (docs, errors) = parse(input);
//!
//! assert!(errors.is_empty());
//! assert_eq!(docs.len(), 1);
//!
//! match &docs[0].value {
//!     Value::Mapping(pairs) => assert_eq!(pairs.len(), 2),
//!     other => panic!("expected mapping, got {other:?}"),
//! }
//! ```
//!
//! [`parse`] returns a [`Stream<'static>`][Stream], which is an alias for
//! `Vec<Node<'static>>`.
//!
//! Important behavior:
//!
//! - Errors do not imply an empty result.
//! - Root-level unresolved aliases are dropped from the AST.
//! - Unresolved aliases inside sequences or mappings cause only the affected
//!   item or mapping pair to be dropped while surrounding content is retained.
//! - Plain untagged scalars follow YAML 1.2 Core implicit resolution.
//! - Quoted and block scalars do not undergo implicit scalar resolution.
//! - Explicit built-in scalar tags override implicit resolution.
//! - Custom/local tags and the non-specific `!` tag preserve scalar text
//!   rather than implicitly interpreting it as a built-in native type.
//!
//! # AST Model
//!
//! The AST is centered around [`Node`] and [`Value`].
//!
//! - [`Node`] stores a semantic value, a [`Span`], optional [`Properties`], and
//!   an optional trailing same-line [`Comment`].
//! - [`Value`] is one of null, bool, integer, float, string, sequence, or
//!   mapping.
//! - [`Integer`] preserves large integers without forcing numeric truncation.
//!   Values that do not fit supported integer widths are represented as
//!   [`Integer::BigIntStr`].
//! - [`SequenceItem`] and [`MappingPair`] expose both semantic nodes and
//!   structural spans.
//!
//! Comments are preserved in the AST in two places:
//!
//! - [`Node::trailing_comment`] for same-line comments such as
//!   `key: value # trailing`
//! - [`SequenceItem::header_comment`] and [`MappingPair::header_comment`] for
//!   comments attached to a header line before a nested block value
//!
//! Anchors and tags are modeled as node properties, not as wrapper nodes.
//! Aliases are resolved eagerly in the AST, so there is no `Value::Alias`
//! variant in the high-level tree.
//!
//! # Spans and Source Locations
//!
//! Source locations are byte-based.
//!
//! - [`Span`] is a half-open byte range `[start, end)`.
//! - [`Position`] uses 1-based line and column numbers.
//! - [`SourceMap`] converts byte offsets into line/column positions.
//!
//! ```
//! use yaml_parser::{SourceMap, parse};
//!
//! let input = "key: value\n";
//! let (docs, errors) = parse(input);
//! assert!(errors.is_empty());
//!
//! let map = SourceMap::new(input);
//! let pos = map.position(docs[0].span.start_usize());
//! assert_eq!((pos.line, pos.column), (1, 1));
//! ```
//!
//! # Event API
//!
//! [`emit_events`] exposes the lower-level event stream:
//!
//! ```
//! use yaml_parser::{Event, emit_events};
//!
//! let (events, errors) = emit_events("a: [1, 2]\n");
//! assert!(errors.is_empty());
//! assert!(matches!(events.first(), Some(Event::StreamStart)));
//! ```
//!
//! This layer preserves presentation details such as [`ScalarStyle`],
//! [`CollectionStyle`], anchors, tags, and aliases. On malformed input,
//! [`Event::InvalidatePair`] may appear as a recovery sentinel for
//! event-stream consumers.
//!
//! # Errors
//!
//! Parse failures are returned as [`ParseError`] values.
//!
//! - [`ParseError::kind`] identifies the failure category.
//! - [`ParseError::span`] points at the relevant source region.
//! - [`ErrorKind::suggestion`] provides a short fix-up hint for many error kinds.
//!
//! # Optional Serde Support
//!
//! Enable the `serde` feature to use [`serde::from_str`],
//! [`serde::from_reader`], [`serde::stream_from_str_docs`],
//! [`serde::to_string`], and [`serde::to_writer`].
//!
//! - `from_str` expects exactly one document.
//! - `stream_from_str_docs` is the multi-document API.
//! - Anchor state is document-scoped when streaming across documents.
//! - `from_reader` currently reads the full input into memory before parsing.
//!
//! # See Also
//!
//! - `README.md` for a short crate overview
//! - `ARCHITECTURE.md` for implementation details

mod ast_event;
mod emitter;
mod error;
mod event;
mod lexer;
mod parsed_yaml;
mod parser;
mod scalar_resolver;
#[cfg(feature = "schema-data")]
mod schema_data_impl;
mod span;
mod stream;
mod value;

#[cfg(feature = "serde")]
mod ast_to_events;
#[cfg(feature = "serde")]
mod string_style;

pub mod writer;

#[cfg(feature = "serde")]
pub mod serde;

// Public API: high-level parsing, AST, spans, and errors.
pub use error::ErrorKind;
pub use error::ParseError;
pub use event::CollectionStyle;
pub use event::Event;
pub use event::ScalarStyle;
pub use parsed_yaml::ParsedYaml;
#[cfg(feature = "schema-data")]
pub use schema_data_impl::YamlMapping;
pub use span::BytePosition;
pub use span::IndentLevel;
pub use span::Position;
pub use span::SourceMap;
pub use span::Span;
pub use span::Spanned;
pub use span::pos_to_usize;
pub use span::usize_to_indent;
pub use span::usize_to_pos;
pub use stream::Stream;
pub use value::Comment;
pub use value::Float;
pub use value::Integer;
pub use value::MappingPair;
pub use value::Node;
pub use value::Properties;
pub use value::Property;
pub use value::SequenceItem;
pub use value::Value;

/// Parse YAML input and return the parsed documents and any errors encountered.
///
/// This function implements error recovery, so it may return partial values
/// even when errors are present. Each top-level item in the returned stream is
/// a separate YAML document represented as a [`Node`].
///
/// This function returns owned data (`Node<'static>`) for convenience. The
/// returned nodes can outlive the input string. If you need event-level access
/// without building the AST, use [`emit_events`]. If you need serde-driven
/// deserialization, use [`serde::from_str`] when the `serde` feature is enabled.
///
/// # Arguments
///
/// * `input` - The YAML source code to parse
///
/// # Returns
///
/// A tuple of:
/// - `Stream<'static>` (`Vec<Node<'static>>`) containing the parsed documents
/// - `Vec<ParseError>` containing any errors reported by the lexer, emitter, or AST parser
///
/// # Architecture
///
/// Internally this function uses the three-layer architecture described in
/// `ARCHITECTURE.md`:
/// 1. Tokenize input with the unified lexer
/// 2. Emit events with the internal event emitter
/// 3. Build the AST with the event-to-AST parser
///
/// # Example
///
/// ```
/// # use yaml_parser::parse;
/// let input = "key: value";
/// let (nodes, errors) = parse(input);
/// // nodes can outlive input
/// drop(input);
/// assert_eq!(nodes.len(), 1);
/// ```
pub fn parse(input: &str) -> (Stream<'static>, Vec<ParseError>) {
    parse_with_source(input, None)
}

/// Parse YAML and attach a shared source identifier to every node, including mapping keys.
///
/// The source is cloned as a shared handle during node construction, without an
/// additional traversal or a copy of the identifier per node. It is diagnostic
/// metadata and is not emitted when serializing the parsed data.
pub fn parse_with_source(
    input: &str,
    source: Option<std::sync::Arc<str>>,
) -> (Stream<'static>, Vec<ParseError>) {
    parse_with_options(input, source, ParseOptions::default())
}

/// Options for parsing YAML into an AST.
#[derive(Debug, Default, Clone, Copy)]
pub struct ParseOptions {
    /// Reclaim unused collection capacity as mappings and sequences finish parsing.
    ///
    /// This is useful when the AST will be retained. Defaults to `false` to avoid
    /// extra allocator calls for callers that use the AST briefly.
    pub compact_collections: bool,
}

/// Parse YAML into an owned AST with the given options and optional source identifier.
///
/// The source identifier has the same behavior as in [`parse_with_source`].
pub fn parse_with_options(
    input: &str,
    source: Option<std::sync::Arc<str>>,
    options: ParseOptions,
) -> (Stream<'static>, Vec<ParseError>) {
    let (nodes, errors) = parse_borrowed(input, source, options);
    (nodes.into_iter().map(Node::into_owned).collect(), errors)
}

/// Build an AST borrowing from the input wherever no text transformation is needed.
fn parse_borrowed(
    input: &str,
    source: Option<std::sync::Arc<str>>,
    options: ParseOptions,
) -> (Stream<'_>, Vec<ParseError>) {
    // 1. Create emitter with streaming lexer (lexes on demand, no pre-buffering).
    let mut emitter = emitter::Emitter::new(input);

    // 2. Feed events from emitter directly into the event-to-AST parser.
    //    This avoids building an intermediate Vec<Event>.
    let mut all_errors = Vec::new();
    let nodes = {
        let mut ast_emitter = emitter.ast_events();
        let mut parser = parser::Parser::new(&mut ast_emitter)
            .with_source(source)
            .with_options(options);
        let nodes = parser.parse();
        all_errors.extend(parser.take_errors());
        nodes
    };
    all_errors.extend(emitter.take_errors());

    (nodes, all_errors)
}

/// Emit raw YAML events from input without building an AST.
///
/// This is an advanced API intended primarily for tests and tooling.
/// Typical library users should prefer [`parse`], which builds a typed AST.
/// Use `emit_events` when you need:
/// - Direct access to the YAML event stream (SAX-style processing)
/// - Integration with the YAML Test Suite event format
/// - Custom tooling for round-tripping or formatting based on events
///
/// The event stream follows the YAML Test Suite format:
/// `StreamStart`, `DocumentStart`, content events, `DocumentEnd`, `StreamEnd`
///
/// When the input contains parse errors, [`Event::InvalidatePair`] may also
/// appear in the stream. It is not part of the test-suite format; consumers
/// should skip it and treat the preceding key event as orphaned.
///
/// This function performs zero-copy parsing where possible: event payloads
/// borrow string data directly from the input. Escaped strings and processed
/// block scalars allocate only when transformation is required.
///
/// # Returns
///
/// A tuple of:
/// - `Vec<Event<'_>>` - The emitted events (borrowing from input)
/// - `Vec<ParseError>` - Any errors encountered during lexing/parsing
#[must_use]
pub fn emit_events(input: &str) -> (Vec<Event<'_>>, Vec<ParseError>) {
    // Create emitter with streaming lexer (lexes on demand, no pre-buffering).
    let mut emitter = emitter::Emitter::new(input);

    // Collect events and errors
    let events: Vec<Event<'_>> = emitter.by_ref().collect();
    let all_errors = emitter.take_errors();

    (events, all_errors)
}

#[cfg(test)]
mod tests;
