use ls_types::{Diagnostic, DiagnosticRelatedInformation, DiagnosticSeverity, Location, Uri};
use ndc_interpreter::{AnalysisError, AnalysisResult, InterpreterError};
use ndc_lexer::{SourceId, Span};
use ndc_parser::ExpressionLocation;

use crate::util::LineIndex;

/// Turns the errors found in the document at `uri`, whose text is `text`,
/// into LSP diagnostics.
struct Diagnostics<'a> {
    text: &'a str,
    uri: &'a Uri,
    lines: LineIndex,
}

impl Diagnostics<'_> {
    /// An LSP diagnostic has no field for help the way a terminal report
    /// has, so help goes in the message, on a line of its own after it.
    fn make(&self, span: Span, message: String, help: Option<&str>) -> Diagnostic {
        let message = match help {
            Some(help) => format!("{message}\n{help}"),
            None => message,
        };
        Diagnostic {
            range: self.lines.range(self.text, span),
            severity: Some(DiagnosticSeverity::ERROR),
            message,
            ..Default::default()
        }
    }

    /// An [`AnalysisError`] as a diagnostic. What it says at its own span
    /// and the other places that explain it, as `this is an Int` at one of
    /// two values that share no type, are its related information, in the
    /// order a terminal report shows them: its own span first.
    fn analysis_error(&self, err: &AnalysisError) -> Diagnostic {
        let related = err
            .label()
            .map(|label| (err.span(), label))
            .into_iter()
            .chain(
                err.notes()
                    .iter()
                    .map(|(span, note)| (*span, note.as_str())),
            )
            .map(|(span, message)| DiagnosticRelatedInformation {
                location: Location {
                    uri: self.uri.clone(),
                    range: self.lines.range(self.text, span),
                },
                message: message.to_string(),
            })
            .collect::<Vec<_>>();
        Diagnostic {
            related_information: (!related.is_empty()).then_some(related),
            ..self.make(err.span(), err.to_string(), err.help_text())
        }
    }

    /// An error that stopped the analysis as diagnostics.
    fn interpreter_error(&self, err: &InterpreterError) -> Vec<Diagnostic> {
        match err {
            InterpreterError::Lexer { cause } => {
                vec![self.make(cause.span(), cause.to_string(), cause.help_text())]
            }
            InterpreterError::Parser { cause } => {
                vec![self.make(cause.span(), cause.to_string(), cause.help_text())]
            }
            InterpreterError::Analysis { causes } => causes
                .iter()
                .map(|cause| self.analysis_error(cause))
                .collect(),
            InterpreterError::Compiler { cause } => {
                vec![self.make(cause.span(), cause.to_string(), None)]
            }
            InterpreterError::Vm(err) => {
                let span = err.span.unwrap_or(Span::new(SourceId::SYNTHETIC, 0, 0));
                vec![self.make(span, err.message.to_string(), err.help.map(|help| help.0))]
            }
        }
    }
}

/// Every diagnostic from one analysis of `text`, the text of the document at
/// `uri`: one per error the analysis found, or those of the error that
/// stopped it.
pub fn analysis_diagnostics(
    text: &str,
    uri: &Uri,
    analysed: &Result<(Vec<ExpressionLocation>, AnalysisResult), InterpreterError>,
) -> Vec<Diagnostic> {
    let diagnostics = Diagnostics {
        text,
        uri,
        lines: LineIndex::new(text),
    };
    match analysed {
        Ok((_, result)) => result
            .errors
            .iter()
            .map(|err| diagnostics.analysis_error(err))
            .collect(),
        Err(err) => diagnostics.interpreter_error(err),
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use ndc_interpreter::Interpreter;
    use std::str::FromStr;

    fn uri() -> Uri {
        Uri::from_str("file:///t.ndc").expect("a valid uri")
    }

    fn diagnostics(source: &str) -> Vec<Diagnostic> {
        let mut interpreter = Interpreter::capturing();
        interpreter.configure(ndc_stdlib::register);
        analysis_diagnostics(source, &uri(), &interpreter.analyse_str(source))
    }

    #[test]
    fn a_parse_error_is_reported_where_it_happens() {
        let diagnostics = diagnostics("let x = 1;\nlet = 2;");
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].range.start.line, 1);
    }

    #[test]
    fn a_lexer_error_is_reported_where_it_happens() {
        let diagnostics = diagnostics("let x = 1;\nlet y = \"open");
        assert_eq!(diagnostics.len(), 1);
        assert_eq!(diagnostics[0].range.start.line, 1);
    }

    #[test]
    fn an_analysis_error_is_reported_at_its_span_with_its_help() {
        // Redefining an overload in the same scope is an error with help text.
        let source = "fn f(x) { 1 }\nfn f(y) { 2 }";
        let mut interpreter = Interpreter::capturing();
        let analysed = interpreter.analyse_str(source);
        let (_, result) = analysed.as_ref().expect("source parses");
        let [error] = result.errors.as_slice() else {
            panic!("expected one analysis error, got {:?}", result.errors);
        };
        let help = error.help_text().expect("the error has help text");

        let diagnostics = analysis_diagnostics(source, &uri(), &analysed);
        let [diagnostic] = diagnostics.as_slice() else {
            panic!("expected one diagnostic, got {diagnostics:?}");
        };
        assert_eq!(
            diagnostic.range,
            LineIndex::new(source).range(source, error.span())
        );
        assert_eq!(diagnostic.range.start.line, 1);
        assert_eq!(diagnostic.message, format!("{error}\n{help}"));
        assert_eq!(diagnostic.related_information, None);
    }

    // What the error says at each place, its own span first, is its related
    // information: here the two returns of a generic function, found while
    // checking a call of it.
    #[test]
    fn what_an_error_says_at_each_place_is_its_related_information() {
        let source = "fn f(x) {\n    if x == 0 { return x * 2; }\n    let best = Inf;\n    return best;\n}\nf(0);";
        let diagnostics = diagnostics(source);
        let [diagnostic] = diagnostics.as_slice() else {
            panic!("expected one diagnostic, got {diagnostics:?}");
        };
        assert_eq!(diagnostic.range.start.line, 5);
        let related = diagnostic
            .related_information
            .iter()
            .flatten()
            .map(|related| {
                assert_eq!(related.location.uri, uri());
                (related.location.range.start.line, related.message.as_str())
            })
            .collect::<Vec<_>>();
        assert_eq!(
            related,
            [
                (5, "in this call of `f`"),
                (3, "this is a Float"),
                (1, "this is an Int"),
            ]
        );
    }

    #[test]
    fn every_analysis_error_becomes_a_diagnostic() {
        let diagnostics = diagnostics("let x: Nonsense = 1;\nlet y: Gibberish = 2;");
        let lines = diagnostics
            .iter()
            .map(|diagnostic| diagnostic.range.start.line)
            .collect::<Vec<_>>();
        assert_eq!(lines, [0, 1]);
    }
}
