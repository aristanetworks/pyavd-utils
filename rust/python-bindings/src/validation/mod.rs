// Copyright (c) 2026 Arista Networks, Inc.
// Use of this source code is governed by the Apache License 2.0
// that can be found in the LICENSE file.

pub(crate) mod errors;
pub(crate) mod exceptions;

#[cfg(test)]
pub(crate) use _validation::ValidationResult;
#[cfg(test)]
pub(crate) use _validation::first_input_diagnostic_as_pyerr;

/// Schema validation helpers.
#[pyo3::pymodule]
pub(crate) mod _validation {
    use ::validation::StoreValidate as _;
    use ::validation::StoreValidateInput as _;
    use ::validation::feedback::InputDiagnostic;
    use avdschema::SchemaName;
    use avdschema::Store;
    use avdschema::StoreSource;
    use log::debug;
    use pyo3::Py;
    use pyo3::PyResult;
    use pyo3::Python;
    use pyo3::pyclass;
    use pyo3::pyfunction;
    use pyo3::pymethods;

    use crate::schema_store::_schema_store::ResolvedRootKeys;
    use crate::schema_store::get_store;
    use crate::validation::errors::ValidationPyError;

    #[rustfmt::skip]
    #[pymodule_export]
    pub(crate) use super::exceptions::{
        ValidationError,
        ValidationInternalError,
        ValidationInvalidAdhocSchemaJsonError,
        ValidationInvalidCoercedDataJsonError,
        ValidationInvalidJsonDataError,
        ValidationInvalidSchemaNameError,
        ValidationSchemaPathError,
        ValidationStoreAlreadyInitializedError,
        ValidationStoreLoadError,
        ValidationStoreLoadIoError,
        ValidationStoreNotInitializedError,
    };

    // Use a supported schema identity for locally compiled definitions.
    const ADHOC_SCHEMA_NAME: SchemaName = SchemaName::CvDeploy;

    fn invalid_json_in_data_err(message: impl std::fmt::Display) -> pyo3::PyErr {
        ValidationPyError::InvalidJsonData(message.to_string()).into()
    }

    pub(crate) fn first_input_diagnostic_as_pyerr(
        diagnostic: Option<&InputDiagnostic>,
    ) -> Option<pyo3::PyErr> {
        diagnostic.map(|InputDiagnostic::ParseDiagnostic(diagnostic)| {
            invalid_json_in_data_err(&diagnostic.message)
        })
    }

    /// Zero-based byte range in the original uncompressed UTF-8 input.
    #[pyclass(from_py_object, frozen, get_all)]
    #[derive(Clone, Debug, PartialEq)]
    pub(crate) struct SourceSpan {
        pub start: usize,
        pub end: usize,
    }

    impl From<::validation::feedback::SourceSpan> for SourceSpan {
        fn from(span: ::validation::feedback::SourceSpan) -> Self {
            Self {
                start: span.start,
                end: span.end,
            }
        }
    }

    #[pyclass(from_py_object, frozen, get_all)]
    #[derive(Clone)]
    pub(crate) struct Violation {
        pub message: String,
        pub path: Vec<String>,
        pub source: Option<String>,
        pub span: Option<SourceSpan>,
    }

    #[pyclass(from_py_object, frozen, get_all)]
    #[derive(Clone)]
    pub(crate) struct Deprecation {
        pub message: String,
        pub path: Vec<String>,
        pub source: Option<String>,
        pub span: Option<SourceSpan>,
        pub removed: bool,
        pub version: Option<String>,
        pub replacement: Option<String>,
        pub url: Option<String>,
        pub upgrade_handler: Option<String>,
    }

    #[pyclass(from_py_object, frozen, get_all)]
    #[derive(Clone)]
    pub(crate) struct IgnoredEosConfigKey {
        pub message: String,
        pub path: Vec<String>,
        pub source: Option<String>,
        pub span: Option<SourceSpan>,
    }

    #[pyclass(from_py_object, get_all, set_all)]
    #[derive(Clone, Default)]
    pub(crate) struct Configuration {
        pub ignore_required_keys_on_root_dict: bool,
        pub omit_unknown_keys_on_root_dict: bool,
        pub prevent_unknown_custom_structured_config_keys: bool,
        pub return_coercion_infos: bool,
        pub restrict_null_values: bool,
        pub warn_eos_config_keys: bool,
    }

    #[pymethods]
    impl Configuration {
        #[new]
        #[pyo3(signature = (*, ignore_required_keys_on_root_dict=false, omit_unknown_keys_on_root_dict=false, prevent_unknown_custom_structured_config_keys=false, return_coercion_infos=false, restrict_null_values=false, warn_eos_config_keys=false))]
        fn new(
            ignore_required_keys_on_root_dict: bool,
            omit_unknown_keys_on_root_dict: bool,
            prevent_unknown_custom_structured_config_keys: bool,
            return_coercion_infos: bool,
            restrict_null_values: bool,
            warn_eos_config_keys: bool,
        ) -> Self {
            Self {
                ignore_required_keys_on_root_dict,
                omit_unknown_keys_on_root_dict,
                prevent_unknown_custom_structured_config_keys,
                return_coercion_infos,
                restrict_null_values,
                warn_eos_config_keys,
            }
        }
    }

    impl From<Configuration> for ::validation::Configuration {
        fn from(config: Configuration) -> Self {
            Self {
                ignore_required_keys_on_root_dict: config.ignore_required_keys_on_root_dict,
                omit_unknown_keys_on_root_dict: config.omit_unknown_keys_on_root_dict,
                prevent_unknown_custom_structured_config_keys: config
                    .prevent_unknown_custom_structured_config_keys,
                return_coercion_infos: config.return_coercion_infos,
                restrict_null_values: config.restrict_null_values,
                warn_eos_config_keys: config.warn_eos_config_keys,
                ..Default::default()
            }
        }
    }

    #[pyclass(frozen, get_all)]
    pub(crate) struct ValidationResult {
        /// Resolved root keys for use with `schema_store.get_schema_info`.
        ///
        /// Includes dynamic and custom structured configuration keys. AVD Design returns
        /// this object even when no keys match; other schemas return `None`.
        pub resolved_root_keys: Option<Py<ResolvedRootKeys>>,
        pub violations: Vec<Violation>,
        pub deprecations: Vec<Deprecation>,
        pub ignored_eos_config_keys: Vec<IgnoredEosConfigKey>,
    }

    impl ValidationResult {
        pub(crate) fn from_validation_result(
            py: Python<'_>,
            value: ::validation::ValidationResult,
            schema_name: SchemaName,
        ) -> PyResult<ValidationResult> {
            let mut result = ValidationResult {
                resolved_root_keys: if schema_name == SchemaName::AvdDesign {
                    Some(Py::new(
                        py,
                        ResolvedRootKeys::from(value.resolved_root_keys),
                    )?)
                } else {
                    None
                },
                violations: Vec::new(),
                deprecations: Vec::new(),
                ignored_eos_config_keys: Vec::new(),
            };
            for feedback in value.errors {
                let source = feedback.source;
                let span = feedback.span.map(SourceSpan::from);
                match feedback.issue {
                    ::validation::feedback::ErrorIssue::Violation(
                        ::validation::feedback::Violation::Removed(removed),
                    ) => {
                        let message = removed.to_string();
                        let path: Vec<String> = feedback.path.into();
                        result.violations.push(Violation {
                            message: message.clone(),
                            path: path.clone(),
                            source: source.clone(),
                            span: span.clone(),
                        });
                        result.deprecations.push(Deprecation {
                            message,
                            path,
                            source,
                            span,
                            removed: true,
                            version: removed.version.into(),
                            replacement: removed.replacement.into(),
                            url: removed.url.into(),
                            upgrade_handler: removed.upgrade_handler,
                        });
                    }
                    ::validation::feedback::ErrorIssue::Violation(violation) => {
                        result.violations.push(Violation {
                            message: violation.to_string(),
                            path: feedback.path.into(),
                            source,
                            span,
                        });
                    }
                    ::validation::feedback::ErrorIssue::InternalError { message } => {
                        return Err(ValidationInternalError::new_err(format!(
                            "Error occurred during validation: {message}"
                        )));
                    }
                }
            }
            for feedback in value.warnings {
                let source = feedback.source;
                let span = feedback.span.map(SourceSpan::from);
                match feedback.issue {
                    ::validation::feedback::WarningIssue::Deprecated(deprecated) => {
                        result.deprecations.push(Deprecation {
                            message: deprecated.to_string(),
                            path: feedback.path.into(),
                            source,
                            span,
                            removed: false,
                            version: deprecated.version.into(),
                            replacement: deprecated.replacement.into(),
                            url: deprecated.url.into(),
                            upgrade_handler: None,
                        });
                    }
                    ::validation::feedback::WarningIssue::IgnoredEosConfigKey(ignored) => {
                        result.ignored_eos_config_keys.push(IgnoredEosConfigKey {
                            message: ignored.to_string(),
                            path: feedback.path.into(),
                            source,
                            span,
                        });
                    }
                }
            }
            Ok(result)
        }
    }

    #[pyclass(frozen, get_all)]
    pub(crate) struct ValidatedDataResult {
        pub validation_result: Py<ValidationResult>,
        pub validated_data: Option<String>,
    }

    #[pyfunction]
    #[pyo3(signature = (data_as_json, schema_name, configuration=None))]
    pub(crate) fn validate_json(
        py: Python<'_>,
        data_as_json: &str,
        schema_name: SchemaName,
        configuration: Option<Configuration>,
    ) -> Result<ValidationResult, ValidationPyError> {
        let config = configuration.map(Into::into);
        let output = get_store()?.validate_json(data_as_json, schema_name, config.as_ref())?;
        if let Some(err) = first_input_diagnostic_as_pyerr(output.input_diagnostics.first()) {
            return Err(ValidationPyError::from(err));
        }
        Ok(ValidationResult::from_validation_result(
            py,
            output.document.result,
            schema_name,
        )?)
    }

    #[pyfunction]
    #[pyo3(signature = (data_as_json, schema_name, configuration=None))]
    pub(crate) fn get_validated_data(
        py: Python<'_>,
        data_as_json: &str,
        schema_name: SchemaName,
        configuration: Option<Configuration>,
    ) -> Result<ValidatedDataResult, ValidationPyError> {
        debug!("python_bindings::get_validated_data Begin");
        let result: Result<_, ValidationPyError> = py.detach(|| {
            let mut config: ::validation::Configuration =
                configuration.map(Into::into).unwrap_or_default();
            config.return_coerced_data = true;
            let output = get_store()?.validate_json(data_as_json, schema_name, Some(&config))?;
            if let Some(err) = first_input_diagnostic_as_pyerr(output.input_diagnostics.first()) {
                return Err(err.into());
            }
            debug!("python_bindings::get_validated_data Validation Done");
            let validated_data = if output.document.result.errors.is_empty() {
                output
                    .document
                    .coerced
                    .map(|coerced| {
                        serde_json::to_string(&coerced)
                            .map_err(|err| ValidationPyError::InvalidCoercedDataJson(err))
                    })
                    .transpose()?
            } else {
                None
            };
            Ok((output.document.result, validated_data))
        });
        let (validation_result, validated_data) = result?;
        debug!("python_bindings::get_validated_data End");
        Ok(ValidatedDataResult {
            validation_result: Py::new(
                py,
                ValidationResult::from_validation_result(py, validation_result, schema_name)?,
            )?,
            validated_data,
        })
    }

    #[pyfunction]
    #[pyo3(signature = (data_as_json, schema_as_json, configuration=None))]
    pub(crate) fn validate_json_with_adhoc_schema(
        py: Python<'_>,
        data_as_json: &str,
        schema_as_json: &str,
        configuration: Option<Configuration>,
    ) -> Result<ValidationResult, ValidationPyError> {
        let raw_store =
            StoreSource::from_schema_json(ADHOC_SCHEMA_NAME, schema_as_json).map_err(|err| {
                ValidationPyError::InvalidAdhocSchema(format!(
                    "Invalid JSON in adhoc schema: {err}"
                ))
            })?;
        let data: serde_json::Value =
            serde_json::from_str(data_as_json).map_err(invalid_json_in_data_err)?;

        let archive = Store::compile_schema(&raw_store, ADHOC_SCHEMA_NAME).map_err(|err| {
            ValidationPyError::InvalidAdhocSchema(format!("Invalid adhoc schema: {err}"))
        })?;
        let config: Option<::validation::Configuration> = configuration.map(Into::into);
        let output = archive.validate_value(&data, ADHOC_SCHEMA_NAME, config.as_ref())?;

        Ok(ValidationResult::from_validation_result(
            py,
            output.result,
            ADHOC_SCHEMA_NAME,
        )?)
    }
}
