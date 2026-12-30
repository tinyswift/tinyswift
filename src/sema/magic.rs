//! `#line`, `#column`, `#function`, `#file`, `#fileID` and `#filePath`:
//! literals for where they are written. As the default value of a parameter,
//! they are about the call.

use super::*;

/// Where the files and lines of the program start.
#[derive(Clone, Debug, Default)]
pub struct Places {
    /// The name and the module of each file.
    pub files: Vec<(usize, String, String)>,
    pub lines: Vec<usize>,
}

impl Checker {
    /// What the name `name` at `span` stands for, if it is one of these.
    pub(super) fn magic(&self, name: &str, span: Span) -> Option<ExprKind> {
        if !name.starts_with('#') || self.places.files.is_empty() {
            return None;
        }
        let outside = |c: &(Span, usize)| span.start < c.0.start || span.start >= c.0.end;
        let at = self.call_at.filter(outside).map_or(span.start, |c| c.1);
        let starts: Vec<usize> = self.places.files.iter().map(|f| f.0).collect();
        let (start, path, module) = &self.places.files[last_before(&starts, at)];
        let line = last_before(&self.places.lines, at);
        let text = |s: String| Some(ExprKind::Str(vec![InterpPart::Lit(s)]));
        match name {
            "#line" => Some(ExprKind::Int((line - last_before(&self.places.lines, *start) + 1) as i128)),
            "#column" => Some(ExprKind::Int((at - self.places.lines[line] + 1) as i128)),
            "#function" => text(self.function.clone().unwrap_or_else(|| module.clone())),
            "#file" | "#fileID" => text(format!("{module}/{}", path.rsplit('/').next().unwrap_or(path))),
            "#filePath" => text(path.clone()),
            _ => None,
        }
    }
}

/// The index of the last of `starts` that is not after `at`.
fn last_before(starts: &[usize], at: usize) -> usize {
    starts.partition_point(|&s| s <= at).saturating_sub(1)
}

/// What `#function` is in `f`.
pub(super) fn function_name(f: &FuncDecl) -> String {
    let name = f.name.split(crate::modules::MARK).next().unwrap_or(&f.name);
    match f.kind {
        FuncKind::Getter | FuncKind::Setter | FuncKind::StaticGetter if name != "subscript" => name.to_string(),
        FuncKind::Deinit => "deinit".to_string(),
        _ => {
            let name = if is_named(name, FAILABLE) { "init" } else { name };
            let params = f.params.iter().filter(|p| f.kind != FuncKind::Setter || p.name != "newValue");
            let labels: String = params.map(|p| format!("{}:", p.label.as_deref().unwrap_or("_"))).collect();
            format!("{name}({labels})")
        }
    }
}
