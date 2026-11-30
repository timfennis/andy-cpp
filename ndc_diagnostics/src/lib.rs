//! Interpreter errors as codespan reports: the source line, a caret under the
//! offending span, and any help text as a note.

use codespan_reporting::diagnostic::{Diagnostic, Label};
use codespan_reporting::files;
use codespan_reporting::term;
use ndc_interpreter::InterpreterError;
use ndc_lexer::{SourceDb, SourceId};
use std::ops::Range;

struct DiagnosticFiles<'a>(&'a SourceDb);

impl<'a> files::Files<'a> for DiagnosticFiles<'a> {
    type FileId = SourceId;
    type Name = &'a str;
    type Source = &'a str;

    fn name(&'a self, id: SourceId) -> Result<&'a str, files::Error> {
        if id == SourceId::SYNTHETIC {
            return Ok("<synthetic>");
        }
        Ok(self.0.name(id))
    }

    fn source(&'a self, id: SourceId) -> Result<&'a str, files::Error> {
        if id == SourceId::SYNTHETIC {
            return Ok("");
        }
        Ok(self.0.source(id))
    }

    fn line_index(&'a self, id: SourceId, byte_index: usize) -> Result<usize, files::Error> {
        let source = self.source(id)?;
        Ok(files::line_starts(source)
            .take_while(|&start| start <= byte_index)
            .count()
            .saturating_sub(1))
    }

    fn line_range(&'a self, id: SourceId, line_index: usize) -> Result<Range<usize>, files::Error> {
        let source = self.source(id)?;
        let line_starts: Vec<usize> = files::line_starts(source).collect();
        let start = *line_starts
            .get(line_index)
            .ok_or(files::Error::LineTooLarge {
                given: line_index,
                max: line_starts.len().saturating_sub(1),
            })?;
        let end = line_starts
            .get(line_index + 1)
            .copied()
            .unwrap_or(source.len());
        Ok(start..end)
    }
}

fn into_diagnostics(err: InterpreterError) -> Vec<Diagnostic<SourceId>> {
    match err {
        InterpreterError::Lexer { cause } => {
            let span = cause.span();
            let mut d = Diagnostic::error()
                .with_code("lexer")
                .with_message(cause.to_string())
                .with_labels(vec![
                    Label::primary(span.source_id(), span.range()).with_message("here"),
                ]);
            if let Some(help) = cause.help_text() {
                d = d.with_notes(vec![help.to_owned()]);
            }
            vec![d]
        }
        InterpreterError::Parser { cause } => {
            let span = cause.span();
            let mut d = Diagnostic::error()
                .with_code("parser")
                .with_message(cause.to_string())
                .with_labels(vec![
                    Label::primary(span.source_id(), span.range()).with_message("here"),
                ]);
            if let Some(help) = cause.help_text() {
                d = d.with_notes(vec![help.to_owned()]);
            }
            vec![d]
        }
        InterpreterError::Analysis { causes } => causes
            .iter()
            .map(|cause| {
                let span = cause.span();
                let mut labels = vec![
                    Label::primary(span.source_id(), span.range())
                        .with_message(cause.label().unwrap_or("related to this")),
                ];
                labels.extend(cause.notes().iter().map(|(span, note)| {
                    Label::secondary(span.source_id(), span.range()).with_message(note)
                }));
                let mut d = Diagnostic::error()
                    .with_code("analysis")
                    .with_message(cause.to_string())
                    .with_labels(labels);
                if let Some(help) = cause.help_text() {
                    d = d.with_notes(vec![help.to_owned()]);
                }
                d
            })
            .collect(),
        InterpreterError::Compiler { cause } => {
            let span = cause.span();
            vec![
                Diagnostic::error()
                    .with_code("compiler")
                    .with_message(cause.to_string())
                    .with_labels(vec![
                        Label::primary(span.source_id(), span.range())
                            .with_message("related to this"),
                    ]),
            ]
        }
        InterpreterError::Vm(err) => {
            let mut d = Diagnostic::error()
                .with_code("vm")
                .with_message(&err.message);
            if let Some(span) = err.span {
                d = d.with_labels(vec![
                    Label::primary(span.source_id(), span.range()).with_message("related to this"),
                ]);
            }
            if let Some(help) = err.help {
                d = d.with_notes(vec![help.0.to_owned()]);
            }
            vec![d]
        }
    }
}

/// Renders the error without colours, as one string.
#[must_use]
pub fn render(source_db: &SourceDb, err: InterpreterError) -> String {
    let files = DiagnosticFiles(source_db);
    let config = term::Config::default();
    into_diagnostics(err)
        .iter()
        .map(|diagnostic| {
            term::emit_into_string(&config, &files, diagnostic)
                .unwrap_or_else(|_| diagnostic.message.clone())
        })
        .collect()
}

/// Prints the error to stderr, in colour when stderr is a terminal.
#[cfg(feature = "color")]
pub fn emit_error(source_db: &SourceDb, err: InterpreterError) {
    use codespan_reporting::term::termcolor::{ColorChoice, StandardStream};

    let diagnostics = into_diagnostics(err);
    let files = DiagnosticFiles(source_db);
    let writer = StandardStream::stderr(ColorChoice::Auto);
    let config = term::Config::default();
    for diagnostic in &diagnostics {
        let _ = term::emit_to_write_style(&mut writer.lock(), &config, &files, diagnostic);
    }
}
