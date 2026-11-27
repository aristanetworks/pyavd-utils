// Copyright (c) 2025-2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::collections::HashMap;
use std::fmt::Debug;
use std::fmt::Display;
use std::sync::Arc;

use serde::Serialize;

/// Value Wrapper of `serde_json::Value` to allow us to apply conversion traits on these.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From, derive_more::Display)]
pub enum Value {
    #[display("null")]
    Null(),
    Bool(bool),
    #[display("{_0:?}")]
    Dict(HashMap<String, Value>),
    Float(f64),
    Int(i64),
    #[display("{_0:?}")]
    List(Vec<Value>),
    #[display("\"{_0}\"")]
    Str(String),
}
impl From<serde_json::Value> for Value {
    fn from(value: serde_json::Value) -> Self {
        match value {
            serde_json::Value::Array(value) => {
                Self::List(value.into_iter().map(Value::from).collect::<Vec<_>>())
            }
            serde_json::Value::Null => Self::Null(),
            serde_json::Value::Bool(value) => Self::Bool(value),
            serde_json::Value::Number(number) => json_number_to_feedback(&number),
            serde_json::Value::Object(value) => Self::Dict(
                // By using hashmap we accept that keys may be reordered here.
                value
                    .into_iter()
                    .map(|(key, value)| (key, Value::from(value)))
                    .collect::<HashMap<_, _>>(),
            ),
            serde_json::Value::String(value) => Self::Str(value),
        }
    }
}
impl From<&serde_json::Value> for Value {
    fn from(value: &serde_json::Value) -> Self {
        match value {
            serde_json::Value::Array(values) => Self::List(values.iter().map(Self::from).collect()),
            serde_json::Value::Null => Self::Null(),
            serde_json::Value::Bool(value) => Self::Bool(*value),
            serde_json::Value::Number(number) => json_number_to_feedback(number),
            serde_json::Value::Object(values) => Self::Dict(
                values
                    .iter()
                    .map(|(key, child)| (key.clone(), Self::from(child)))
                    .collect(),
            ),
            serde_json::Value::String(value) => Self::Str(value.clone()),
        }
    }
}

fn json_number_to_feedback(number: &serde_json::Number) -> Value {
    if let Some(integer) = number.as_i64() {
        Value::Int(integer)
    } else if let Some(float) = number.as_f64() {
        Value::Float(float)
    } else {
        Value::Str(number.as_str().to_owned())
    }
}

impl From<&str> for Value {
    fn from(value: &str) -> Self {
        Self::Str(value.to_owned())
    }
}

#[derive(Clone, Debug, Default, PartialEq, Serialize, derive_more::From)]
pub struct Path(Vec<String>);
impl Path {
    pub(crate) fn push(&mut self, step: String) {
        self.0.push(step);
    }
    pub(crate) fn pop(&mut self) -> Option<String> {
        self.0.pop()
    }
    pub(crate) fn is_empty(&self) -> bool {
        self.0.is_empty()
    }
    pub(crate) fn len(&self) -> usize {
        self.0.len()
    }
    pub(crate) fn clone_with_slice(&self, slice: &[String]) -> Self {
        let mut new = self.clone();
        new.0.extend_from_slice(slice);
        new
    }
}
impl From<&str> for Path {
    fn from(value: &str) -> Self {
        Self(value.split('.').map(ToOwned::to_owned).collect())
    }
}

/// Display the path using dotted keys and bracketed indices, such as `outer[1].inner.lst[23]`.
impl Display for Path {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let mut string = String::default();
        for (index, element) in self.0.iter().enumerate() {
            if element.parse::<u64>().is_ok() {
                string.push('[');
                string.push_str(element);
                string.push(']');
            } else {
                if index > 0 {
                    string.push('.');
                }
                string.push_str(element);
            }
        }
        f.write_str(&string)
    }
}
impl From<Path> for Vec<String> {
    fn from(value: Path) -> Self {
        value.0
    }
}
impl<'a> FromIterator<&'a str> for Path {
    fn from_iter<T: IntoIterator<Item = &'a str>>(iter: T) -> Self {
        Self(iter.into_iter().map(ToOwned::to_owned).collect())
    }
}

/// Feedback wrapper around errors, warnings or infos providing context for the issue.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
#[display("Feedback for path {path:?}: {issue}.")]
pub struct Feedback<T: Clone + Debug + PartialEq + Serialize + Display> {
    /// Data path which the feedback concerns.
    pub path: Path,
    /// Opaque identifier of the input source, if available.
    pub source: Option<String>,
    pub span: Option<SourceSpan>,
    /// Additional collection declarations participating in a partial merge.
    /// The primary source/span remains above. These locations are context, not exact blame.
    #[serde(skip_serializing_if = "Vec::is_empty")]
    pub contributing_locations: Vec<SourceLocation>,
    pub issue: T,
}

/// Input-wide diagnostic found while decoding or selecting the input.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
pub enum InputDiagnostic {
    ParseDiagnostic(ParseDiagnostic),
}

/// `ErrorIssue` is wrapped in Feedback and added to the Context during validation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From, derive_more::Display)]
pub enum ErrorIssue {
    /// Violation found during validation.
    Violation(Violation),
    /// Some internal error occurred.
    #[display("An internal error occurred: {message}.")]
    InternalError { message: String },
}

/// `WarningIssue` is wrapped in Feedback and added to the Context during validation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From, derive_more::Display)]
pub enum WarningIssue {
    /// Deprecation of data model.
    Deprecated(Deprecated),
    /// Ignore `EOSConfig` keys
    IgnoredEosConfigKey(IgnoredEosConfigKey),
}

/// `InfoIssue` is wrapped in Feedback and added to the Context during validation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From, derive_more::Display)]
pub enum InfoIssue {
    /// Coercion performed during validation.
    Coercion(CoercionNote),
    /// String lowered during validation.
    StringLowered(StringLoweredNote),
    /// Default value as specified in the schema was inserted into the data.
    #[display("Inserted default value.")]
    DefaultValueInserted(),
}

/// One coercion performed during validation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
#[display("Coerced value from {found} to {made}.")]
pub struct CoercionNote {
    pub found: Value,
    pub made: Value,
}

/// String value lowered during validation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
#[display("Lowered string from {found} to {made}.")]
pub struct StringLoweredNote {
    pub found: String,
    pub made: String,
}

/// A declaration in an original input, with a shared opaque source identifier.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct SourceLocation {
    pub source: Option<Arc<str>>,
    pub span: Option<SourceSpan>,
}

/// Absolute byte range within the original source input.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct SourceSpan {
    pub start: usize,
    pub end: usize,
}

/// 1-based line and column location within the original source input.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct LineColumn {
    pub line: usize,
    pub column: usize,
}

/// Parser-native location for an input diagnostic.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub enum DiagnosticLocation {
    SourceSpan(SourceSpan),
    LineColumn(LineColumn),
}

impl LineColumn {
    fn to_source_span(&self, input: &str) -> SourceSpan {
        if self.line == 0 || self.column == 0 {
            let end = input.len();
            return SourceSpan { start: end, end };
        }

        let mut current_line = 1;
        let mut current_column = 1;

        for (index, ch) in input.char_indices() {
            if current_line == self.line && current_column == self.column {
                return SourceSpan {
                    start: index,
                    end: index,
                };
            }

            if ch == '\n' {
                current_line += 1;
                current_column = 1;
            } else {
                current_column += 1;
            }
        }

        let end = input.len();
        SourceSpan { start: end, end }
    }
}

impl DiagnosticLocation {
    fn to_source_span(&self, input: &str) -> SourceSpan {
        match self {
            Self::SourceSpan(span) => span.clone(),
            Self::LineColumn(position) => position.to_source_span(input),
        }
    }
}

/// A parser-specific error that can be normalized into a [`ParseDiagnostic`].
///
/// This stays separate from `ValidatableValue`: parse diagnostics are emitted
/// before we have a validated value to work with.
pub trait ParseDiagnosticSource {
    /// Category of diagnostic emitted by this parser.
    fn diagnostic_kind(&self) -> ParseDiagnosticKind;

    /// Human-readable parser message.
    fn diagnostic_message(&self) -> String;

    /// Optional parser-provided fix suggestion.
    fn diagnostic_suggestion(&self) -> Option<String> {
        None
    }

    /// Parser-native location for this diagnostic.
    fn as_diagnostic_location(&self) -> DiagnosticLocation;
}

/// Parse diagnostic reported while decoding structured input.
#[derive(Clone, Debug, PartialEq, Serialize)]
pub struct ParseDiagnostic {
    pub kind: ParseDiagnosticKind,
    pub message: String,
    pub suggestion: Option<String>,
    pub location: DiagnosticLocation,
}

impl ParseDiagnostic {
    pub fn from_source<S>(value: &S) -> Self
    where
        S: ParseDiagnosticSource + ?Sized,
    {
        Self {
            kind: value.diagnostic_kind(),
            message: value.diagnostic_message(),
            suggestion: value.diagnostic_suggestion(),
            location: value.as_diagnostic_location(),
        }
    }

    pub fn to_source_span(&self, input: &str) -> SourceSpan {
        self.location.to_source_span(input)
    }

    fn capitalize_first(input: &str) -> String {
        let mut chars = input.chars();
        match chars.next() {
            Some(first) => first.to_uppercase().chain(chars).collect(),
            None => String::new(),
        }
    }
}

impl Display for ParseDiagnostic {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "{}: {}.",
            self.kind,
            ParseDiagnostic::capitalize_first(&self.message)
        )?;
        if let Some(suggestion) = &self.suggestion {
            write!(f, " {}.", ParseDiagnostic::capitalize_first(suggestion))?;
        }
        Ok(())
    }
}

/// Parse diagnostic category.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
pub enum ParseDiagnosticKind {
    #[display("JSON syntax error")]
    JsonSyntax,
    #[display("YAML syntax error")]
    YamlSyntax,
}

impl ParseDiagnosticSource for yaml_parser::ParseError {
    fn diagnostic_kind(&self) -> ParseDiagnosticKind {
        ParseDiagnosticKind::YamlSyntax
    }

    fn diagnostic_message(&self) -> String {
        self.to_string()
    }

    fn diagnostic_suggestion(&self) -> Option<String> {
        self.suggestion().map(str::to_owned)
    }

    fn as_diagnostic_location(&self) -> DiagnosticLocation {
        DiagnosticLocation::SourceSpan(SourceSpan {
            start: self.span.start_usize(),
            end: self.span.end_usize(),
        })
    }
}

impl ParseDiagnosticSource for serde_json::Error {
    fn diagnostic_kind(&self) -> ParseDiagnosticKind {
        ParseDiagnosticKind::JsonSyntax
    }

    fn diagnostic_message(&self) -> String {
        self.to_string()
    }

    fn as_diagnostic_location(&self) -> DiagnosticLocation {
        DiagnosticLocation::LineColumn(LineColumn {
            line: self.line(),
            column: self.column(),
        })
    }
}

/// One violation found during recursive validation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
pub enum Violation {
    /// The length is above the maximum allowed.
    #[display("The length ({found}) is above the maximum allowed ({maximum}).")]
    LengthAboveMaximum { maximum: u64, found: u64 },
    /// The length is below the minimum allowed.
    #[display("The length ({found}) is below the minimum allowed ({minimum}).")]
    LengthBelowMinimum { minimum: u64, found: u64 },
    /// The dictionary key is required, but was not set.
    #[display("Missing the required key '{key}'.")]
    MissingRequiredKey { key: String },
    /// The value is not of the expected type.
    #[display("Invalid type '{found}'. Expected '{expected}'.")]
    InvalidType { expected: Type, found: Type },
    /// The value is not among the valid values.
    #[display("The value '{found}' is not among the valid values {expected}.")]
    InvalidValue {
        expected: ViolationValidValues,
        found: Value,
    },
    /// The value is not matching the allowed pattern.
    #[display("The value '{found}' does not match the allowed pattern '{pattern}'.")]
    NotMatchingPattern { pattern: String, found: String },
    /// The dictionary key is not allowed by the schema.
    #[display("Invalid key.")]
    UnexpectedKey(),
    /// The dictionary key is repeated in the same mapping.
    #[display("Duplicate key.")]
    DuplicateKey(),
    /// The integer value is outside the supported range.
    #[display(
        "The integer value '{found}' is outside the supported range '{min}' to '{max}'.",
        min = i64::MIN,
        max = i64::MAX
    )]
    IntegerOutOfRange { found: String },
    /// The value is above the maximum allowed.
    #[display("The value '{found}' is above the maximum allowed '{maximum}'.")]
    ValueAboveMaximum { maximum: i64, found: i64 },
    /// The value is below the minimum allowed.
    #[display("The value '{found}' is below the minimum allowed '{minimum}'.")]
    ValueBelowMinimum { minimum: i64, found: i64 },
    /// The value is not unique as required.
    #[display("The value is not unique among similar items. Conflicting item: {other_path}")]
    ValueNotUnique {
        other_path: Path,
        other_span: Option<SourceSpan>,
        other_source: Option<String>,
    },
    /// The input data model is deprecated and cannot be used in conjunction with the new data model.
    #[display(
        "The input data model is deprecated and cannot be used in conjunction with the new data model '{other_path}'.{url}"
    )]
    DeprecatedConflict { other_path: Path, url: UrlField },
    /// Removed after deprecation of data model.
    Removed(Removed),
}

/// Data Type used in Violation.
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
pub enum Type {
    Null,
    Bool,
    Int,
    Float,
    Str,
    List,
    Dict,
}
impl From<&serde_json::Value> for Type {
    fn from(value: &serde_json::Value) -> Self {
        match value {
            serde_json::Value::Null => Self::Null,
            serde_json::Value::Bool(_) => Self::Bool,
            serde_json::Value::Number(number) => {
                if number.is_f64() {
                    Self::Float
                } else {
                    Self::Int
                }
            }
            serde_json::Value::String(_) => Self::Str,
            serde_json::Value::Array(_) => Self::List,
            serde_json::Value::Object(_) => Self::Dict,
        }
    }
}

/// List of valid values used in Violation
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From, derive_more::Display)]
pub enum ViolationValidValues {
    #[display("{_0:?}")]
    Bool(Vec<bool>),
    #[display("{_0:?}")]
    Int(Vec<i64>),
    #[display("{_0:?}")]
    Str(Vec<String>),
}

#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From)]
pub struct ReplacementField(Option<String>);
impl Display for ReplacementField {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some(replacement) = &self.0 {
            write!(f, " Use '{replacement}' instead.")
        } else {
            Ok(())
        }
    }
}
impl From<ReplacementField> for Option<String> {
    fn from(value: ReplacementField) -> Self {
        value.0
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From)]
pub struct VersionField(Option<String>);
impl Display for VersionField {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some(version) = &self.0 {
            write!(f, " in AVD version {version}")
        } else {
            Ok(())
        }
    }
}
impl From<VersionField> for Option<String> {
    fn from(value: VersionField) -> Self {
        value.0
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, derive_more::From)]
pub struct UrlField(Option<String>);
impl Display for UrlField {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if let Some(url) = &self.0 {
            write!(f, " See '{url}' for details.")
        } else {
            Ok(())
        }
    }
}
impl From<UrlField> for Option<String> {
    fn from(value: UrlField) -> Self {
        value.0
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
#[display(
    "The input data model '{path}' is deprecated and will be removed{version}.{replacement}{url}"
)]
pub struct Deprecated {
    pub path: Path,
    pub replacement: ReplacementField,
    pub version: VersionField,
    pub url: UrlField,
}
impl Deprecated {
    pub(crate) fn from_parts(
        path: &Path,
        replacement: Option<&str>,
        version: Option<&str>,
        url: Option<&str>,
    ) -> Self {
        Self {
            path: path.to_owned(),
            replacement: replacement.map(ToOwned::to_owned).into(),
            version: version.map(ToOwned::to_owned).into(),
            url: url.map(ToOwned::to_owned).into(),
        }
    }

    #[cfg(test)]
    pub(crate) fn from_schema(path: &Path, deprecation: &avdschema::base::Deprecation) -> Self {
        Self::from_parts(
            path,
            deprecation.new_key.as_deref(),
            deprecation.remove_in_version.as_deref(),
            deprecation.url.as_deref(),
        )
    }
}

#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
#[display("The input data model '{path}' was removed{version}.{replacement}{url}")]
pub struct Removed {
    pub path: Path,
    pub replacement: ReplacementField,
    pub version: VersionField,
    pub url: UrlField,
    pub upgrade_handler: Option<String>,
}
impl Removed {
    pub(crate) fn from_parts(
        path: &Path,
        replacement: Option<&str>,
        version: Option<&str>,
        url: Option<&str>,
        upgrade_handler: Option<&str>,
    ) -> Self {
        Self {
            path: path.to_owned(),
            replacement: replacement.map(ToOwned::to_owned).into(),
            version: version.map(ToOwned::to_owned).into(),
            url: url.map(ToOwned::to_owned).into(),
            upgrade_handler: upgrade_handler.map(ToOwned::to_owned),
        }
    }

    #[cfg(test)]
    pub(crate) fn from_schema(path: &Path, deprecation: &avdschema::base::Deprecation) -> Self {
        Self::from_parts(
            path,
            deprecation.new_key.as_deref(),
            deprecation.remove_in_version.as_deref(),
            deprecation.url.as_deref(),
            deprecation.upgrade_handler.as_deref(),
        )
    }
}
#[derive(Clone, Debug, PartialEq, Serialize, derive_more::Display)]
#[display("Ignoring key from the EOS Config schema when validating with the AVD Design schema.")]
pub struct IgnoredEosConfigKey {}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn value_from_json_value() {
        assert_eq!(Value::from(serde_json::json!(true)), Value::Bool(true));
        assert_eq!(Value::from(serde_json::json!(-123)), Value::Int(-123));
        assert_eq!(Value::from(serde_json::json!(123.45)), Value::Float(123.45));
        assert_eq!(Value::from(serde_json::json!(null)), Value::Null());
        assert_eq!(
            Value::from(serde_json::json!("string")),
            Value::Str("string".to_owned())
        );
        assert_eq!(
            Value::from(serde_json::json!({"key": "value"})),
            Value::Dict([("key".to_owned(), Value::Str("value".to_owned()))].into())
        );
        assert_eq!(
            Value::from(serde_json::json!(["item", 123])),
            Value::List([Value::Str("item".to_owned()), Value::Int(123)].into())
        );
    }

    #[test]
    fn value_from_borrowed_json_matches_consuming_conversion() {
        for input in [
            serde_json::json!(null),
            serde_json::json!(true),
            serde_json::json!(i64::MIN),
            serde_json::json!(u64::MAX),
            serde_json::json!(1.5),
            serde_json::json!("text"),
            serde_json::json!({"nested": [null, true, -42, 1.5, "text", {"empty": []}]}),
            serde_json::from_str("1e400").expect("arbitrary-precision JSON number"),
        ] {
            assert_eq!(Value::from(&input), Value::from(input));
        }
    }

    #[test]
    fn type_from_json_value() {
        assert_eq!(Type::from(&serde_json::json!(null)), Type::Null);
        assert_eq!(Type::from(&serde_json::json!(true)), Type::Bool);
        assert_eq!(Type::from(&serde_json::json!(-123)), Type::Int);
        assert_eq!(Type::from(&serde_json::json!(123.45)), Type::Float);
        assert_eq!(Type::from(&serde_json::json!("string")), Type::Str);
        assert_eq!(Type::from(&serde_json::json!({"key": "value"})), Type::Dict);
        assert_eq!(Type::from(&serde_json::json!(["item", 123])), Type::List);
    }

    #[test]
    fn value_display() {
        assert_eq!(format!("{}", Value::Bool(true)).as_str(), "true");
        assert_eq!(format!("{}", Value::Int(-123)).as_str(), "-123");
        assert_eq!(format!("{}", Value::Float(123.45)).as_str(), "123.45");
        assert_eq!(format!("{}", Value::Null()).as_str(), "null");
        assert_eq!(
            format!("{}", Value::Str("string".to_owned())).as_str(),
            "\"string\""
        );
        // TODO: Improve the output format for dicts. Not really used currently.
        assert_eq!(
            format!(
                "{}",
                Value::Dict([("key".to_owned(), Value::Str("value".to_owned()))].into())
            )
            .as_str(),
            "{\"key\": Str(\"value\")}"
        );
        // TODO: Improve the output format for lists. Not really used currently.
        assert_eq!(
            format!(
                "{}",
                Value::List([Value::Str("item".to_owned()), Value::Int(123)].into())
            )
            .as_str(),
            "[Str(\"item\"), Int(123)]"
        );
    }
    #[test]
    fn deprecated_display() {
        let deprecated = Deprecated {
            path: Path::from(vec!["key".to_owned(), "1".to_owned(), "subkey".to_owned()]),
            replacement: Some("another_key".to_owned()).into(),
            version: Some("6.0.0".to_owned()).into(),
            url: Some("foo.bar".to_owned()).into(),
        };
        assert_eq!(
            format!("{deprecated}").as_str(),
            "The input data model 'key[1].subkey' is deprecated and will be removed in AVD version 6.0.0. Use 'another_key' instead. See 'foo.bar' for details."
        );
    }

    #[test]
    fn removed_display() {
        let removed = Removed {
            path: Path::from(vec!["key".to_owned(), "1".to_owned(), "subkey".to_owned()]),
            replacement: Some("another_key".to_owned()).into(),
            version: Some("6.0.0".to_owned()).into(),
            url: Some("foo.bar".to_owned()).into(),
            upgrade_handler: Some("simple".to_owned()),
        };
        assert_eq!(
            format!("{removed}").as_str(),
            "The input data model 'key[1].subkey' was removed in AVD version 6.0.0. Use 'another_key' instead. See 'foo.bar' for details."
        );
    }

    fn get_deprecation_test_schema() -> avdschema::base::Deprecation {
        avdschema::base::Deprecation {
            warning: true,
            new_key: Some("new_key".to_owned()),
            removed: Some(true),
            remove_in_version: Some("6.0.0".to_owned()),
            url: Some("my.url".to_owned()),
            upgrade_handler: Some("simple".to_owned()),
            ..Default::default()
        }
    }

    #[test]
    fn deprecated_from_schema() {
        let deprecated =
            Deprecated::from_schema(&Path::from_iter(["foo"]), &get_deprecation_test_schema());
        let expected_deprecated = Deprecated {
            path: Path::from(vec!["foo".to_owned()]),
            replacement: Some("new_key".to_owned()).into(),
            version: Some("6.0.0".to_owned()).into(),
            url: Some("my.url".to_owned()).into(),
        };
        assert_eq!(deprecated, expected_deprecated);
    }

    #[test]
    fn removed_from_schema() {
        let removed =
            Removed::from_schema(&Path::from_iter(["foo"]), &get_deprecation_test_schema());
        let expected_removed = Removed {
            path: Path::from(vec!["foo".to_owned()]),
            replacement: Some("new_key".to_owned()).into(),
            version: Some("6.0.0".to_owned()).into(),
            url: Some("my.url".to_owned()).into(),
            upgrade_handler: Some("simple".to_owned()),
        };
        assert_eq!(removed, expected_removed);
        assert_eq!(removed.replacement.0, Some("new_key".to_owned()));
        assert_eq!(removed.upgrade_handler, Some("simple".to_owned()));
    }

    #[test]
    fn parse_diagnostic_from_yaml_parse_error() {
        let parse_error = yaml_parser::ParseError::new(
            yaml_parser::ErrorKind::MissingColon,
            yaml_parser::Span::from_usize_range(3..6),
        );
        let diagnostic = ParseDiagnostic::from_source(&parse_error);
        assert_eq!(diagnostic.kind, ParseDiagnosticKind::YamlSyntax);
        assert_eq!(diagnostic.message, "missing colon after mapping key");
        assert_eq!(
            diagnostic.suggestion,
            Some("add a colon after the mapping key".to_owned())
        );
        assert_eq!(
            diagnostic.location,
            DiagnosticLocation::SourceSpan(SourceSpan { start: 3, end: 6 })
        );
    }

    #[test]
    fn parse_diagnostic_from_json_parse_error() {
        let input = "{\"foo\":";
        let parse_error = serde_json::from_str::<serde_json::Value>(input).unwrap_err();
        let diagnostic = ParseDiagnostic::from_source(&parse_error);

        assert_eq!(diagnostic.kind, ParseDiagnosticKind::JsonSyntax);
        assert_eq!(diagnostic.suggestion, None);
        assert_eq!(
            diagnostic.location,
            DiagnosticLocation::LineColumn(LineColumn { line: 1, column: 7 })
        );
        assert_eq!(
            diagnostic.to_source_span(input),
            SourceSpan { start: 6, end: 6 }
        );
        assert_ne!(diagnostic.message, "");
    }
}
