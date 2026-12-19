//! Diagnostics: source spans and error rendering.

use std::fmt;

/// A byte range in the source file.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq)]
pub struct Span {
    pub start: usize,
    pub end: usize,
}

impl Span {
    pub fn new(start: usize, end: usize) -> Self {
        Span { start, end }
    }

    pub fn to(self, other: Span) -> Span {
        Span::new(self.start.min(other.start), self.end.max(other.end))
    }
}

#[derive(Clone, Debug)]
pub struct Diagnostic {
    pub message: String,
    pub span: Span,
    pub notes: Vec<String>,
}

impl Diagnostic {
    pub fn error(span: Span, message: impl Into<String>) -> Self {
        Diagnostic {
            message: message.into(),
            span,
            notes: Vec::new(),
        }
    }

    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }
}

pub type Result<T> = std::result::Result<T, Diagnostic>;

/// A source file plus a line index, used to render diagnostics.
pub struct SourceFile {
    pub name: String,
    pub text: String,
    line_starts: Vec<usize>,
}

impl SourceFile {
    pub fn new(name: impl Into<String>, text: impl Into<String>) -> Self {
        let text = text.into();
        let mut line_starts = vec![0];
        for (i, b) in text.bytes().enumerate() {
            if b == b'\n' {
                line_starts.push(i + 1);
            }
        }
        SourceFile {
            name: name.into(),
            text,
            line_starts,
        }
    }

    /// 1-based line and column for a byte offset.
    pub fn line_col(&self, offset: usize) -> (usize, usize) {
        let line = match self.line_starts.binary_search(&offset) {
            Ok(l) => l,
            Err(l) => l - 1,
        };
        let col = self.text[self.line_starts[line]..offset.min(self.text.len())]
            .chars()
            .count();
        (line + 1, col + 1)
    }

    fn line_text(&self, line: usize) -> &str {
        let start = self.line_starts[line - 1];
        let end = self
            .line_starts
            .get(line)
            .map(|e| e - 1)
            .unwrap_or(self.text.len());
        self.text[start..end.max(start)].trim_end_matches('\r')
    }

    pub fn render(&self, d: &Diagnostic) -> String {
        RenderedDiagnostic {
            file: self,
            diag: d,
        }
        .to_string()
    }

    /// Render as a single-line JSON object (for editors and AI agents).
    pub fn render_json(&self, d: &Diagnostic) -> String {
        let (line, col) = self.line_col(d.span.start);
        let (end_line, end_col) = self.line_col(d.span.end);
        let notes: Vec<String> = d.notes.iter().map(|n| json_str(n)).collect();
        format!(
            "{{\"severity\":\"error\",\"file\":{},\"line\":{},\"column\":{},\"endLine\":{},\"endColumn\":{},\"message\":{},\"notes\":[{}]}}",
            json_str(&self.name),
            line,
            col,
            end_line,
            end_col,
            json_str(&d.message),
            notes.join(",")
        )
    }
}

fn json_str(s: &str) -> String {
    let mut out = String::from("\"");
    for c in s.chars() {
        match c {
            '"' => out.push_str("\\\""),
            '\\' => out.push_str("\\\\"),
            '\n' => out.push_str("\\n"),
            '\t' => out.push_str("\\t"),
            c if (c as u32) < 0x20 => out.push_str(&format!("\\u{:04x}", c as u32)),
            c => out.push(c),
        }
    }
    out.push('"');
    out
}

struct RenderedDiagnostic<'a> {
    file: &'a SourceFile,
    diag: &'a Diagnostic,
}

impl fmt::Display for RenderedDiagnostic<'_> {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let (line, col) = self.file.line_col(self.diag.span.start);
        writeln!(
            f,
            "{}:{}:{}: error: {}",
            self.file.name, line, col, self.diag.message
        )?;
        let text = self.file.line_text(line);
        let gutter = line.to_string().len();
        writeln!(f, "{:>w$} |", "", w = gutter)?;
        writeln!(f, "{} | {}", line, text)?;
        let (end_line, end_col) = self.file.line_col(self.diag.span.end);
        let width = if end_line == line && end_col > col {
            end_col - col
        } else {
            1
        };
        write!(
            f,
            "{:>w$} | {}{}",
            "",
            " ".repeat(col - 1),
            "^".repeat(width),
            w = gutter
        )?;
        for note in &self.diag.notes {
            write!(f, "\n{:>w$} = note: {}", "", note, w = gutter)?;
        }
        Ok(())
    }
}
