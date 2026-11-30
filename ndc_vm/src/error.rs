use ndc_lexer::Span;

/// An error that stops the program. It's what every native returns besides
/// its value, so it's kept small: a message that doesn't change and help
/// that points at a text written in the code take 24 bytes.
#[derive(Debug, Clone)]
pub struct VmError {
    pub message: Box<str>,
    pub span: Option<Span>,
    /// What to do about it, shown below the error: `Make one operand a
    /// Number, as in 2n ^ 100, …` for an `Int` that overflows.
    pub help: Option<&'static Help>,
}

/// Help that says what to do about an error, written in the code:
/// `static OVERFLOW: Help = Help("An Int holds 64 bits. …")`.
#[derive(Debug)]
pub struct Help(pub &'static str);

impl VmError {
    /// Create an error with a known source span (from VM instruction execution).
    pub fn new(message: impl Into<Box<str>>, span: Span) -> Self {
        Self {
            message: message.into(),
            span: Some(span),
            help: None,
        }
    }

    /// Create an error from a native function (no source span available yet;
    /// the VM will fill in the call-site span when it catches this).
    pub fn native(message: impl Into<Box<str>>) -> Self {
        Self {
            message: message.into(),
            span: None,
            help: None,
        }
    }

    /// This error with `help` to show below it.
    #[must_use]
    pub fn with_help(self, help: &'static Help) -> Self {
        Self {
            help: Some(help),
            ..self
        }
    }
}

impl std::fmt::Display for VmError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.message)
    }
}

impl std::error::Error for VmError {}
