//! Access control across package modules: a dependency's top-level
//! declarations are visible to the modules that import it only when they
//! are `public` (or `open`), as in Swift. Dependencies are compiled into
//! one program with the root module, so this check works on the sources:
//! a use of a name that another module declares at top level without
//! `public`, and that the using module does not declare itself, is an
//! error.

use std::collections::{HashMap, HashSet};

use crate::diag::{Diagnostic, SourceFile, Span};
use crate::lexer::{self, Tok, Token};

/// The names declared at the top level of a file (functions, types,
/// global variables), and which of them are `public` or `open`.
fn top_level(toks: &[Token]) -> (Vec<String>, HashSet<String>) {
    let (mut names, mut public) = (Vec::new(), HashSet::new());
    let mut depth = 0usize;
    let mut marked = false;
    let mut i = 0;
    while i < toks.len() {
        match &toks[i].tok {
            Tok::LBrace => depth += 1,
            Tok::RBrace => depth = depth.saturating_sub(1),
            Tok::Ident(m) if depth == 0 && (m == "public" || m == "open") => marked = true,
            Tok::Func | Tok::Struct | Tok::Enum | Tok::Let | Tok::Var if depth == 0 => {
                if let Some(Tok::Ident(n)) = toks.get(i + 1).map(|t| &t.tok) {
                    names.push(n.clone());
                    if marked {
                        public.insert(n.clone());
                    }
                }
                marked = false;
            }
            Tok::Ident(k) if depth == 0 && matches!(k.as_str(), "class" | "protocol" | "typealias" | "actor") => {
                if let Some(Tok::Ident(n)) = toks.get(i + 1).map(|t| &t.tok) {
                    names.push(n.clone());
                    if marked {
                        public.insert(n.clone());
                    }
                }
                marked = false;
            }
            Tok::Ident(k) if depth == 0 && k == "extension" => marked = false,
            _ => {}
        }
        i += 1;
    }
    (names, public)
}

/// Every name a file declares anywhere: declarations, variables,
/// parameters and pattern bindings.
fn declared_anywhere(toks: &[Token], out: &mut HashSet<String>) {
    for (i, t) in toks.iter().enumerate() {
        let Some(Tok::Ident(n)) = toks.get(i + 1).map(|t| &t.tok) else { continue };
        let decl = match &t.tok {
            Tok::Func | Tok::Struct | Tok::Enum | Tok::Let | Tok::Var | Tok::Case | Tok::For => true,
            Tok::Ident(k) => matches!(k.as_str(), "class" | "protocol" | "typealias" | "actor" | "associatedtype"),
            // Parameters: `(name: T`, `, name: T`, `label name: T`.
            Tok::LParen | Tok::Comma => matches!(toks.get(i + 2).map(|t| &t.tok), Some(Tok::Colon)),
            _ => false,
        };
        if decl {
            out.insert(n.clone());
        }
        if let (Tok::Ident(_), Some(Tok::Colon)) = (&t.tok, toks.get(i + 2).map(|t| &t.tok)) {
            // `label name: T`
            out.insert(n.clone());
        }
    }
}

/// Checks the uses of names across modules. `dep_files` maps the file
/// names of dependency sources to their modules; other files belong to
/// the root module.
pub fn check(file: &SourceFile, dep_files: &[(String, String)]) -> Result<(), Diagnostic> {
    if dep_files.is_empty() {
        return Ok(());
    }
    let module_of: HashMap<&str, &str> = dep_files.iter().map(|(f, m)| (f.as_str(), m.as_str())).collect();
    struct Part {
        module: String,
        start: usize,
        toks: Vec<Token>,
    }
    let mut parts = Vec::new();
    for i in 0..file.file_count() {
        let start = file.file_start(i);
        let end = if i + 1 < file.file_count() { file.file_start(i + 1) } else { file.text.len() };
        let Ok(toks) = lexer::lex(&file.text[start..end])
            .and_then(|t| crate::conditional::resolve(t, &file.conditions, &file.modules))
        else {
            return Ok(());
        };
        let module = module_of.get(file.file_name(i)).map_or(String::new(), |m| m.to_string());
        parts.push(Part { module, start, toks });
    }
    // Per module: the top-level names it keeps to itself, the ones it
    // makes public, and every name it declares.
    let mut internal: HashMap<String, String> = HashMap::new();
    let mut public: HashSet<String> = HashSet::new();
    let mut declared: HashMap<&str, HashSet<String>> = HashMap::new();
    for p in &parts {
        declared_anywhere(&p.toks, declared.entry(p.module.as_str()).or_default());
        if p.module.is_empty() {
            continue;
        }
        let (names, pubs) = top_level(&p.toks);
        for n in names {
            if !pubs.contains(&n) {
                internal.entry(n).or_insert_with(|| p.module.clone());
            }
        }
        public.extend(pubs);
    }
    internal.retain(|n, _| !public.contains(n));
    for p in &parts {
        let own = &declared[p.module.as_str()];
        for (i, t) in p.toks.iter().enumerate() {
            let Tok::Ident(n) = &t.tok else { continue };
            let Some(owner) = internal.get(n) else { continue };
            if *owner == p.module || own.contains(n) {
                continue;
            }
            // A member (`x.name`) or an argument label (`name:`).
            let prev = i.checked_sub(1).map(|j| &p.toks[j].tok);
            if matches!(prev, Some(Tok::Dot)) || matches!(p.toks.get(i + 1).map(|t| &t.tok), Some(Tok::Colon)) {
                continue;
            }
            let span = Span::new(p.start + t.span.start, p.start + t.span.end);
            return Err(Diagnostic::error(span, format!("'{n}' is inaccessible due to 'internal' protection level"))
                .with_note(format!("'{n}' is declared in module '{owner}' without 'public'")));
        }
    }
    Ok(())
}
