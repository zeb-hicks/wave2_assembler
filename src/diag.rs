use crate::{lexer::Span, source::Source};
use core::fmt;
use std::ops::Range;

pub struct Context {
    source: Source,
    diags: Vec<Diagnostic>,
}

impl Context {
    pub fn new(source: Source) -> Self {
        Self {
            source,
            diags: Vec::new(),
        }
    }

    pub fn source(&self) -> &Source {
        &self.source
    }

    pub fn add_diag(&mut self, diag: Diagnostic) {
        self.diags.push(diag);
    }

    pub fn diagnostic_count(&self) -> usize {
        self.diags.len()
    }

    pub fn has_errors(&self) -> bool {
        !self.diags.is_empty()
    }

    pub fn has_errors_since(&self, count: usize) -> bool {
        self.diags.len() > count
    }

    pub fn formatted_diagnostics_with_spans(&self) -> Vec<(String, String, Range<usize>)> {
        self.diags
            .iter()
            .map(|diagnostic| {
                (
                    diagnostic.format(self),
                    diagnostic.message().to_owned(),
                    diagnostic.span.low() as usize..diagnostic.span.high() as usize,
                )
            })
            .collect()
    }

    pub fn format_diagnostic(&self, diagnostic: &Diagnostic) -> String {
        diagnostic.format(self)
    }

    /// gets the 1-indexed line and column of the start of the given span
    fn line_info(&self, span: Span) -> (u32, u32) {
        // get the current line (0-indexed) by finding the first line that is past
        // the span, and then going back one
        let line_idx = self
            .source
            .line_starts()
            .partition_point(|start| *start <= span.low())
            .saturating_sub(1);

        let line = line_idx as u32 + 1; // human lines are 1 indexed

        let col = span
            .low()
            .checked_sub(
                *self
                    .source
                    .line_starts()
                    .get(line_idx)
                    .expect("line should exist"),
            )
            .expect("span low should be >= line start");

        // TODO: column number
        (line, col)
    }

    fn get_line_text(&self, line_idx: u32) -> Option<&str> {
        let line_start = *self.source.line_starts().get(line_idx as usize)? as usize;
        let line_end = self
            .source
            .line_starts()
            .get((line_idx + 1) as usize)
            .map_or(self.source.src().len(), |end| *end as usize);

        Some(&self.source.src()[line_start..line_end])
    }
}

impl fmt::Debug for Context {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Context")
            .field("diags", &self.diags)
            .finish_non_exhaustive()
    }
}

#[derive(Debug)]
pub struct Diagnostic {
    msg: String,
    span: Span,
    notes: Vec<String>,
}

impl Diagnostic {
    pub fn new(msg: String, span: Span) -> Self {
        Self {
            msg,
            span,
            notes: Vec::new(),
        }
    }

    pub fn with_note(mut self, note: String) -> Self {
        self.notes.push(note);
        self
    }

    pub fn span(&self) -> Span {
        self.span
    }

    pub fn message(&self) -> &str {
        &self.msg
    }

    fn format(&self, ctx: &Context) -> String {
        let (line, col) = ctx.line_info(self.span);
        let src_str = ctx.get_line_text(line - 1).unwrap_or("");
        format!(
            "{}\n  {}:{}:{}  {}",
            self.msg,
            ctx.source().filename(),
            line,
            col,
            src_str,
        )
    }
}
