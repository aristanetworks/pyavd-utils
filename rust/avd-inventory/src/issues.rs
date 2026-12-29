// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

use std::fmt::Debug;
use std::fmt::Display;
use std::sync::Arc;

use indexmap::IndexSet;
use serde::Serialize;
use validation::ValidationResult;
use validation::feedback::ErrorIssue;
use validation::feedback::Feedback;
use validation::feedback::SourceSpan;
use validation::feedback::Violation;
use validation::feedback::WarningIssue;

use crate::AddFragmentError;
use crate::FragmentErrorKind;

/// Whether the issue prevents the inventory from supplying validated inputs.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IssueSeverity {
    /// An error must be reported before the build can proceed.
    Error,
    /// An advisory finding that permits the build to proceed.
    Warning,
}

impl IssueSeverity {
    /// A stable label for consumers that report issues as text.
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::Error => "error",
            Self::Warning => "warning",
        }
    }
}

/// Classification for consumers that route issues differently by their meaning.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum IssueKind {
    /// Input could not be parsed or failed a schema check.
    InvalidInput,
    /// A deprecated or removed input key was used.
    Deprecation,
    /// An EOS Config key was ignored in AVD Design inputs.
    IgnoredEosConfigKey,
    /// A validation check encountered an internal failure.
    Internal,
}

impl IssueKind {
    /// A stable label for consumers that report issues as text.
    pub const fn as_str(self) -> &'static str {
        match self {
            Self::InvalidInput => "invalid_input",
            Self::Deprecation => "deprecation",
            Self::IgnoredEosConfigKey => "ignored_eos_config_key",
            Self::Internal => "internal",
        }
    }
}

/// One reported input issue and the devices it affects.
#[derive(Debug, Clone, PartialEq)]
pub struct ValidationIssue {
    /// Whether this issue stops the build.
    pub severity: IssueSeverity,
    /// What the issue reports, independent of when it was detected.
    pub kind: IssueKind,
    /// Affected devices in inventory order.
    pub devices: Arc<[String]>,
    /// Path to the input the issue concerns. An empty path refers to the whole input.
    pub path: Vec<String>,
    /// Human-readable description of the issue.
    pub message: String,
    /// Opaque identifier of the original input, when known.
    pub source: Option<String>,
    /// Zero-based byte range within the original uncompressed UTF-8 input, when available.
    pub span: Option<SourceSpan>,
}

impl AddFragmentError {
    /// Report rejected fragment findings in the same format as inventory validation issues.
    pub fn validation_issues(&self) -> Vec<ValidationIssue> {
        let devices: Arc<[_]> = self
            .devices
            .iter()
            .cloned()
            .collect::<IndexSet<_>>()
            .into_iter()
            .collect();
        let issue = |message, span| ValidationIssue {
            severity: IssueSeverity::Error,
            kind: IssueKind::InvalidInput,
            devices: Arc::clone(&devices),
            path: Vec::new(),
            message,
            source: known_source(&self.source),
            span,
        };
        match &self.kind {
            FragmentErrorKind::Yaml(errors) => errors
                .iter()
                .map(|error| {
                    let range = error.span.to_range();
                    issue(
                        error.kind.to_string(),
                        Some(SourceSpan {
                            start: range.start,
                            end: range.end,
                        }),
                    )
                })
                .collect(),
            _ => vec![issue(self.kind.to_string(), None)],
        }
    }
}

pub(crate) fn append_issues(
    issues: &mut Vec<ValidationIssue>,
    result: &ValidationResult,
    devices: &[String],
    source: Option<&str>,
) {
    if result.errors.is_empty() && result.warnings.is_empty() {
        return;
    }
    let devices = Arc::from(devices);
    issues.extend(result.errors.iter().map(|feedback| {
        let kind = match &feedback.issue {
            ErrorIssue::Violation(Violation::Removed(_)) => IssueKind::Deprecation,
            ErrorIssue::Violation(_) => IssueKind::InvalidInput,
            ErrorIssue::InternalError { .. } => IssueKind::Internal,
        };
        from_feedback(feedback, &devices, source, IssueSeverity::Error, kind)
    }));
    issues.extend(result.warnings.iter().map(|feedback| {
        let kind = match &feedback.issue {
            WarningIssue::Deprecated(_) => IssueKind::Deprecation,
            WarningIssue::IgnoredEosConfigKey(_) => IssueKind::IgnoredEosConfigKey,
        };
        from_feedback(feedback, &devices, source, IssueSeverity::Warning, kind)
    }));
}

fn from_feedback<T: Clone + Debug + PartialEq + Serialize + Display>(
    feedback: &Feedback<T>,
    devices: &Arc<[String]>,
    source: Option<&str>,
    severity: IssueSeverity,
    kind: IssueKind,
) -> ValidationIssue {
    ValidationIssue {
        severity,
        kind,
        devices: Arc::clone(devices),
        path: feedback.path.clone().into(),
        message: feedback.issue.to_string(),
        source: feedback
            .source
            .as_deref()
            .and_then(known_source)
            .or_else(|| source.and_then(known_source)),
        span: feedback.span.clone(),
    }
}

fn known_source(source: &str) -> Option<String> {
    (!source.is_empty()).then(|| source.to_owned())
}
