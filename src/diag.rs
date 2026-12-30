//! Diagnostics: source spans and error rendering.

use std::fmt;

/// A byte range in the source file.
#[derive(Clone, Copy, Debug, Default, PartialEq, Eq, Hash)]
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
    /// Suggested edits that fix the error (for editors and agents).
    pub fixes: Vec<Fix>,
}

/// A suggested edit: replace `span` with `text`.
#[derive(Clone, Debug, PartialEq, Eq)]
pub struct Fix {
    pub title: String,
    pub span: Span,
    pub text: String,
    /// The text `span` must hold for the fix to apply (unchecked if empty).
    pub old: String,
}

impl Diagnostic {
    pub fn error(span: Span, message: impl Into<String>) -> Self {
        let message = crate::modules::plain_message(&message.into()).into_owned();
        Diagnostic { message, span, notes: Vec::new(), fixes: Vec::new() }
    }

    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(crate::modules::plain_message(&note.into()).into_owned());
        self
    }

    /// A fix that replaces `span`, which must hold `old`, with `text`.
    pub fn with_fix(mut self, title: impl Into<String>, span: Span, old: &str, text: impl Into<String>) -> Self {
        let plain = |s: &str| crate::modules::plain(s).into_owned();
        self.fixes.push(Fix { title: plain(&title.into()), span, text: plain(&text.into()), old: plain(old) });
        self
    }
}

pub type Result<T> = std::result::Result<T, Diagnostic>;

/// The source of a module: one or more files, concatenated (with a
/// line break after each but the last, so that the end of one is not the
/// start of the next), plus a line index, used to render diagnostics. Spans are
/// byte offsets into the concatenated text.
#[derive(Clone)]
pub struct SourceFile {
    /// The file name (of the first file, for a module of several files).
    pub name: String,
    pub text: String,
    line_starts: Vec<usize>,
    parts: Vec<Part>,
    /// The module being built (empty if it has no dependencies).
    root: String,
    /// The modules (package dependencies) whose sources are part of this
    /// one, which `import` may name.
    pub modules: Vec<String>,
    /// What `#if` conditions see: the target and `-D` flags.
    pub conditions: crate::conditional::Conditions,
}

#[derive(Clone)]
struct Part {
    name: String,
    /// The dependency it belongs to, or the module being built.
    module: String,
    start: usize,
    /// Index into `line_starts` of the file's first line.
    first_line: usize,
}

impl SourceFile {
    pub fn new(name: impl Into<String>, text: impl Into<String>) -> Self {
        Self::concat(vec![(name.into(), text.into())])
    }

    /// A module made of several files, in the given order.
    pub fn concat(files: Vec<(String, String)>) -> Self {
        let mut text = String::new();
        let mut parts = Vec::new();
        for (name, t) in files {
            if !parts.is_empty() {
                text.push('\n');
            }
            parts.push(Part { name, module: String::new(), start: text.len(), first_line: 0 });
            text.push_str(&t);
        }
        let mut line_starts = vec![0];
        for (i, b) in text.bytes().enumerate() {
            if b == b'\n' {
                line_starts.push(i + 1);
            }
        }
        for p in &mut parts {
            p.first_line = line_starts.binary_search(&p.start).unwrap_or_else(|l| l - 1);
        }
        let name = parts.first().map(|p| p.name.clone()).unwrap_or_default();
        SourceFile {
            name,
            text,
            line_starts,
            parts,
            root: String::new(),
            modules: Vec::new(),
            conditions: Default::default(),
        }
    }

    /// Says which modules the files belong to.
    pub fn set_modules(&mut self, modules: &crate::modules::Modules) {
        self.modules = modules.names.clone();
        self.root = modules.root.clone();
        let of: std::collections::HashMap<&str, &str> =
            modules.files.iter().map(|(f, m)| (f.as_str(), m.as_str())).collect();
        for p in &mut self.parts {
            p.module = of.get(p.name.as_str()).map_or(&*self.root, |m| *m).to_string();
        }
    }

    /// Whether some files are a dependency's.
    pub fn has_dependencies(&self) -> bool {
        !self.modules.is_empty()
    }

    /// The module being built.
    pub fn root_module(&self) -> &str {
        &self.root
    }

    /// The module of the file containing byte `offset`.
    pub fn module_at(&self, offset: usize) -> &str {
        &self.parts[self.file_of(offset)].module
    }

    /// The number of files.
    pub fn file_count(&self) -> usize {
        self.parts.len()
    }

    /// The name of file `i`.
    pub fn file_name(&self, i: usize) -> &str {
        &self.parts[i].name
    }

    /// Where file `i` starts in the text.
    pub fn file_start(&self, i: usize) -> usize {
        self.parts[i].start
    }

    /// Where the text of file `i` ends.
    pub fn file_end(&self, i: usize) -> usize {
        self.parts.get(i + 1).map_or(self.text.len(), |p| p.start - 1)
    }

    /// The index of the file containing byte `offset`.
    pub fn file_of(&self, offset: usize) -> usize {
        self.parts.iter().rposition(|p| p.start <= offset).unwrap_or(0)
    }

    fn global_line(&self, offset: usize) -> usize {
        match self.line_starts.binary_search(&offset) {
            Ok(l) => l,
            Err(l) => l - 1,
        }
    }

    /// 1-based line and column, within its file, for a byte offset.
    pub fn line_col(&self, offset: usize) -> (usize, usize) {
        let line = self.global_line(offset);
        let col = self.text[self.line_starts[line]..offset.min(self.text.len())].chars().count();
        (line - self.parts[self.file_of(offset)].first_line + 1, col + 1)
    }

    /// Where files and lines start.
    pub fn places(&self) -> crate::sema::magic::Places {
        let module = |p: &Part| match self.parts.as_slice() {
            _ if !p.module.is_empty() => p.module.clone(),
            [one] => crate::module_name(std::path::Path::new(&one.name)),
            _ => "main".to_string(),
        };
        crate::sema::magic::Places {
            files: self.parts.iter().map(|p| (p.start, p.name.clone(), module(p))).collect(),
            lines: self.line_starts.clone(),
        }
    }

    /// `file:line:col` for a byte offset.
    pub fn location(&self, offset: usize) -> String {
        let (l, c) = self.line_col(offset);
        format!("{}:{l}:{c}", self.parts[self.file_of(offset)].name)
    }

    /// The text of the line containing byte `offset`.
    fn line_text_at(&self, offset: usize) -> &str {
        let line = self.global_line(offset);
        let start = self.line_starts[line];
        let end = self.line_starts.get(line + 1).map(|e| e - 1).unwrap_or(self.text.len());
        self.text[start..end.max(start)].trim_end_matches('\r')
    }

    pub fn render(&self, d: &Diagnostic) -> String {
        RenderedDiagnostic { file: self, diag: d }.to_string()
    }

    /// The fixes of `d` that apply to this source.
    pub fn fixes<'a>(&self, d: &'a Diagnostic) -> Vec<&'a Fix> {
        d.fixes
            .iter()
            .filter(|x| {
                x.span.start <= x.span.end
                    && self.text.get(x.span.start..x.span.end).is_some_and(|t| x.old.is_empty() || t == x.old)
            })
            .collect()
    }

    /// Render as a single-line JSON object (for editors and AI agents).
    pub fn render_json(&self, d: &Diagnostic) -> String {
        let (line, col) = self.line_col(d.span.start);
        let (end_line, end_col) = self.line_col(d.span.end);
        let notes: Vec<String> = d.notes.iter().map(|n| json_str(n)).collect();
        let fixes: Vec<String> = self
            .fixes(d)
            .into_iter()
            .map(|x| {
                let (line, col) = self.line_col(x.span.start);
                let (end_line, end_col) = self.line_col(x.span.end);
                format!(
                    "{{\"title\":{},\"file\":{},\"line\":{line},\"column\":{col},\"endLine\":{end_line},\"endColumn\":{end_col},\"text\":{}}}",
                    json_str(&x.title),
                    json_str(&self.parts[self.file_of(x.span.start)].name),
                    json_str(&x.text)
                )
            })
            .collect();
        format!(
            "{{\"severity\":\"error\",\"file\":{},\"line\":{},\"column\":{},\"endLine\":{},\"endColumn\":{},\"message\":{},\"notes\":[{}],\"fixes\":[{}]}}",
            json_str(&self.parts[self.file_of(d.span.start)].name),
            line,
            col,
            end_line,
            end_col,
            json_str(&d.message),
            notes.join(","),
            fixes.join(",")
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
        let start = self.diag.span.start;
        let (line, col) = self.file.line_col(start);
        let name = &self.file.parts[self.file.file_of(start)].name;
        writeln!(f, "{}:{}:{}: error: {}", name, line, col, self.diag.message)?;
        let text = self.file.line_text_at(start);
        let gutter = line.to_string().len();
        writeln!(f, "{:>w$} |", "", w = gutter)?;
        writeln!(f, "{} | {}", line, text)?;
        let (end_line, end_col) = self.file.line_col(self.diag.span.end);
        let width = if end_line == line && end_col > col { end_col - col } else { 1 };
        write!(f, "{:>w$} | {}{}", "", " ".repeat(col - 1), "^".repeat(width), w = gutter)?;
        for note in &self.diag.notes {
            write!(f, "\n{:>w$} = note: {}", "", note, w = gutter)?;
        }
        for fix in self.file.fixes(self.diag) {
            let (line, col) = self.file.line_col(fix.span.start);
            write!(f, "\n{:>w$} = fix-it: {} (at {line}:{col})", "", fix.title, w = gutter)?;
        }
        Ok(())
    }
}
