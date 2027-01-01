//! Swift Testing and XCTest for `tinyswift test`. What marks tests in the
//! source becomes plain code on tokens, before parsing:
//!
//! ```swift
//! @Test(arguments: [1, 2]) func small(n: Int) { #expect(n < 3) }
//! ```
//!
//! gets a function that runs the test with what `testing/runner.swift` has:
//!
//! ```swift
//! func __tsTest_a_swift_1_1() {
//!     __tsTest("small(n:)", [], [], {
//!         let __tsX: [Int] = [1, 2]
//!         for __tsA in __tsX { __tsCase([__tsShow(__tsA)], { try small(n: __tsA) }) }
//!     })
//! }
//! func small(n: Int) { __tsExpect(n < 3, "n < 3", "a.swift:1:49", { "(n → " + __tsShow(n) + ") < 3" }) }
//! ```
//!
//! The main file of a test run calls these. As selfhost/testing.swift.

use crate::ast::TestDecl;
use crate::diag::{Diagnostic, Result, SourceFile, Span};
use crate::lexer::{StrPart, Tok, Token};
use crate::wrappers::{close, close_angle, quote, split};
use std::collections::HashMap;

const RUNNER: &str = include_str!("testing/runner.swift");
const ASYNC: &str = include_str!("testing/async.swift");
const XCTEST: &str = include_str!("testing/xctest.swift");
const EXPECTATIONS: &str = include_str!("testing/expectations.swift");

/// The parts of a test run's main file, for the port.
pub(crate) const PARTS: [(&str, &str); 4] =
    [("testRunner", RUNNER), ("testAsync", ASYNC), ("testXCTest", XCTEST), ("testExpectations", EXPECTATIONS)];

/// The names of Swift Testing that stand for others here, unless the program
/// has its own.
const NAMES: [(&str, &str); 7] = [
    ("Tag", "__TsTag"),
    ("Comment", "__TsComment"),
    ("Issue", "__TsIssue"),
    ("Test", "__TsTest"),
    ("Confirmation", "__TsConfirmation"),
    ("confirmation", "__tsConfirmation"),
    ("withKnownIssue", "__tsKnownIssue"),
];

/// What may stand between an attribute and the declaration's keyword.
const MODIFIERS: [&str; 9] =
    ["public", "package", "internal", "fileprivate", "private", "open", "final", "static", "nonisolated"];

fn word(t: Option<&Token>) -> &str {
    match t.map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n,
        _ => "",
    }
}

fn is(t: Option<&Token>, tok: &Tok) -> bool {
    t.is_some_and(|t| t.tok == *tok)
}

/// A string literal at `at`.
fn text(s: &str, at: Span) -> Token {
    let parts = if s.is_empty() { Vec::new() } else { vec![StrPart::Lit(s.to_string())] };
    Token { tok: Tok::Str(parts), span: at, newline_before: false, space_before: true }
}

/// `+` between two operands.
fn plus(at: Span) -> Vec<Token> {
    let mut plus = quote("+", at);
    plus[0].space_before = true;
    plus
}

/// The declaration of a type, or an extension of one.
#[derive(Clone)]
struct Scope {
    /// Where its keyword is, and its braces.
    at: usize,
    open: usize,
    close: usize,
    /// Its name as written (`A.B` in an extension).
    name: Vec<Token>,
    /// What it inherits from first.
    parent: String,
    /// An actor, or marked `@MainActor`.
    isolated: bool,
}

/// What goes before the declaration at `k`: where its attributes and
/// modifiers start.
fn first_mark(tokens: &[Token], k: usize) -> usize {
    let mut i = k;
    while i > 0 {
        let before = word(tokens.get(i - 1));
        if before.starts_with('@') || MODIFIERS.contains(&before) || tokens[i - 1].tok == Tok::Mutating {
            i -= 1;
        } else if tokens[i - 1].tok == Tok::RParen {
            let mut depth = 0;
            let mut j = i - 1;
            loop {
                match tokens[j].tok {
                    Tok::RParen => depth += 1,
                    Tok::LParen => depth -= 1,
                    _ => {}
                }
                if depth == 0 || j == 0 {
                    break;
                }
                j -= 1;
            }
            if j == 0 || !word(tokens.get(j - 1)).starts_with('@') || tokens[j].space_before {
                break;
            }
            i = j - 1;
        } else {
            break;
        }
    }
    i
}

/// The types and extensions in `tokens`, the outer ones first.
fn scopes(tokens: &[Token]) -> Vec<Scope> {
    let mut out = Vec::new();
    for k in 0..tokens.len() {
        let w = word(tokens.get(k));
        let named = matches!(tokens.get(k + 1).map(|t| &t.tok), Some(Tok::Ident(_)));
        let keyword = matches!(tokens[k].tok, Tok::Struct | Tok::Enum) || ["class", "actor", "extension"].contains(&w);
        if !keyword || !named || k > 0 && tokens[k - 1].tok == Tok::Dot {
            continue;
        }
        let mut i = k + 2;
        while w == "extension" && is(tokens.get(i), &Tok::Dot) {
            i += 2;
        }
        let name = tokens[k + 1..i.min(tokens.len())].to_vec();
        if is(tokens.get(i), &Tok::Lt) {
            i = close_angle(tokens, i) + 1;
        }
        let parent = if is(tokens.get(i), &Tok::Colon) { word(tokens.get(i + 1)).to_string() } else { String::new() };
        let Some(open) = (i..tokens.len()).find(|j| tokens[*j].tok == Tok::LBrace) else { continue };
        // (Its members wait for it.)
        let isolated = w == "actor" || (first_mark(tokens, k)..k).any(|j| word(tokens.get(j)) == "@MainActor");
        out.push(Scope { at: k, open, close: close(tokens, open), name, parent, isolated });
    }
    out
}

/// Whether the function whose parameters open at `open` says `async`.
fn is_async(tokens: &[Token], open: usize) -> bool {
    let after = &tokens[close(tokens, open) + 1..];
    after.iter().take_while(|t| !matches!(t.tok, Tok::LBrace | Tok::Arrow)).any(|t| word(Some(t)) == "async")
}

/// Makes plain code of the tests in `tokens`, and says which there are.
pub fn expand(tokens: &mut Vec<Token>, source: Option<&SourceFile>) -> Result<Vec<TestDecl>> {
    let marked = |t: &Token| ["@Test", "@Suite", "#expect", "#require", "@Tag", "XCTestCase"].contains(&word(Some(t)));
    if !tokens.iter().any(marked) {
        return Ok(Vec::new());
    }
    let mut pass = Pass { source, tests: Vec::new() };
    names(tokens);
    for k in (0..tokens.len()).rev() {
        match word(tokens.get(k)) {
            "#expect" | "#require" => pass.check_macro(tokens, k)?,
            "@Tag" => tag(tokens, k),
            _ => {}
        }
    }
    pass.declarations(tokens)?;
    Ok(pass.tests)
}

/// Gives what Swift Testing declares its name here, and `await
/// withKnownIssue` that of the one that waits.
fn names(tokens: &mut [Token]) {
    let own = |n: &str| {
        tokens.windows(2).any(|w| {
            let declares = matches!(w[0].tok, Tok::Struct | Tok::Enum | Tok::Func)
                || ["class", "actor", "protocol", "typealias"].contains(&word(w.first()));
            declares && word(w.get(1)) == n
        })
    };
    let used: Vec<_> = NAMES.iter().filter(|(n, _)| !own(n)).collect();
    for k in 0..tokens.len() {
        let Some((_, new)) = used.iter().find(|(n, _)| *n == word(tokens.get(k))) else { continue };
        let member = k > 0 && tokens[k - 1].tok == Tok::Dot;
        if member || is(tokens.get(k + 1), &Tok::Colon) {
            continue;
        }
        let waits = k > 0 && word(tokens.get(k - 1)) == "await" && *new == "__tsKnownIssue";
        tokens[k].tok = Tok::Ident(format!("{new}{}", if waits { "Async" } else { "" }));
    }
}

/// `@Tag static var fast: Self` gets its value.
fn tag(tokens: &mut Vec<Token>, k: usize) {
    let newline = tokens.remove(k).newline_before;
    tokens[k].newline_before |= newline;
    let Some(colon) = (k..tokens.len()).find(|i| tokens[*i].tok == Tok::Colon) else { return };
    let (name, at) = (word(tokens.get(colon - 1)).to_string(), tokens[colon - 1].span);
    let end = (colon + 1..tokens.len())
        .find(|i| *i > colon + 1 && (tokens[*i].newline_before || tokens[*i].tok == Tok::RBrace))
        .unwrap_or(tokens.len() - 1);
    let mut value = quote("{ __TsTag(name:", at);
    value.push(text(&name, at));
    value.extend(quote(") }", at));
    tokens.splice(end..end, value);
}

/// Whether `list` only reads variables and properties, so that it can be
/// worked out again for a message.
fn is_plain(list: &[Token]) -> bool {
    let first = match list.first().map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n.starts_with(|c: char| c.is_lowercase()) && n != "await" && n != "try",
        Some(Tok::SelfKw) => list.len() > 1,
        _ => false,
    };
    first
        && list[1..].chunks(2).all(|p| {
            p.len() == 2 && p[0].tok == Tok::Dot && matches!(&p[1].tok, Tok::Ident(n) if !n.contains('`'))
                || p.len() == 2 && p[0].tok == Tok::Dot && matches!(p[1].tok, Tok::Int(_))
        })
}

struct Pass<'a> {
    source: Option<&'a SourceFile>,
    tests: Vec<TestDecl>,
}

impl Pass<'_> {
    fn location(&self, at: Span) -> String {
        self.source.map(|f| f.location(at.start)).unwrap_or_default()
    }

    /// `list` as written.
    fn written(&self, list: &[Token]) -> String {
        let (Some(f), Some(first)) = (self.source, list.first()) else { return String::new() };
        let end = list.iter().map(|t| t.span.end).max().unwrap();
        f.text.get(first.span.start..end).unwrap_or_default().to_string()
    }

    /// `#expect(...)` and `#require(...)` at `k` as calls of the runner.
    fn check_macro(&self, tokens: &mut Vec<Token>, k: usize) -> Result<()> {
        let at = tokens[k].span;
        let needs = word(tokens.get(k)) == "#require";
        let mut i = k + 1;
        let mut args: Vec<Vec<Token>> = Vec::new();
        let parens = is(tokens.get(i), &Tok::LParen);
        if parens {
            let end = close(tokens, i);
            if tokens[end].tok != Tok::RParen {
                // (The parser says what is wrong.)
                return Ok(());
            }
            args = split(&tokens[i + 1..end]).into_iter().map(|a| a.to_vec()).collect();
            i = end + 1;
        }
        let labelled = |a: &[Token], l: &str| word(a.first()) == l && is(a.get(1), &Tok::Colon);
        args.retain(|a| !labelled(a, "sourceLocation"));
        let throwing = args.first().is_some_and(|a| labelled(a, "throws"));
        let mut body = Vec::new();
        let mut matches = Vec::new();
        if let Some(p) = args.iter().position(|a| labelled(a, "performing")) {
            body = args.remove(p).split_off(2);
        } else if (throwing || !parens) && is(tokens.get(i), &Tok::LBrace) {
            let end = close(tokens, i);
            body = tokens[i..=end].to_vec();
            i = end + 1;
            let label = word(tokens.get(i)) == "throws" && is(tokens.get(i + 1), &Tok::Colon);
            if label && is(tokens.get(i + 2), &Tok::LBrace) {
                let end = close(tokens, i + 2);
                matches = tokens[i + 2..=end].to_vec();
                i = end + 1;
            }
        }
        let name = word(tokens.get(k)).to_string();
        if args.is_empty() && body.is_empty() {
            return Err(Diagnostic::error(at, format!("expected a condition in '{name}'")));
        }
        let comma = || quote(",", at);
        let comment = args.iter().skip(1).find(|a| !is(a.get(1), &Tok::Colon)).cloned();
        let loc = text(&self.location(at), at);
        let mut out = Vec::new();
        if body.is_empty() {
            let cond = args[0].clone();
            out.extend(quote(if needs { "__tsRequire(" } else { "__tsExpect(" }, at));
            out.extend(cond.iter().cloned());
            for t in [text(&self.written(&cond), at), loc] {
                out.extend(comma());
                out.push(t);
            }
            out.extend(comma());
            out.extend(self.values(&cond, at));
            if let Some(c) = comment {
                out.extend(comma());
                out.extend(c);
            }
            out.extend(quote(")", at));
        } else {
            let waits = body.iter().any(|t| word(Some(t)) == "await");
            let mut kind = "Where";
            let mut want = Vec::new();
            if throwing {
                want = args[0].split_off(2);
                let of = match want.as_slice() {
                    [ty @ .., dot, this] if dot.tok == Tok::Dot && this.tok == Tok::SelfKw => Some(ty),
                    _ => None,
                };
                kind = match of.map(|ty| (word(ty.first()), ty.len(), word(ty.get(1)), word(ty.last()))) {
                    Some(("Never", 1, ..)) => "Nothing",
                    Some(("Error", 1, ..)) | Some((_, 4, "any", _)) | Some(("any", 2, _, "Error")) => "Any",
                    Some(_) => "Type",
                    None => "Value",
                };
                if kind == "Any" || kind == "Nothing" {
                    want.clear();
                }
            }
            if needs {
                out.extend(quote("__tsNeeded(", at));
            }
            out.extend(quote(&format!("__tsThrows{kind}{}(", if waits { "Async" } else { "" }), at));
            if !want.is_empty() {
                out.extend(want);
                out.extend(comma());
            }
            out.push(loc);
            out.extend(comma());
            out.extend(comment.unwrap_or_else(|| quote("nil", at)));
            out.extend(comma());
            out.extend(body);
            if !matches.is_empty() {
                out.extend(comma());
                out.extend(matches);
            }
            out.extend(quote(if needs { "))" } else { ")" }, at));
        }
        (out[0].newline_before, out[0].space_before) = (tokens[k].newline_before, tokens[k].space_before);
        tokens.splice(k..i, out);
        Ok(())
    }

    /// A closure that gives the text of the comparison `cond` with the values
    /// of its variables; an empty text if there is nothing to add.
    fn values(&self, cond: &[Token], at: Span) -> Vec<Token> {
        let none = || quote("{ \"\" }", at);
        let mut depth = 0;
        let mut places = Vec::new();
        for (k, t) in cond.iter().enumerate() {
            match t.tok {
                Tok::LParen | Tok::LBracket | Tok::LBrace => depth += 1,
                Tok::RParen | Tok::RBracket | Tok::RBrace => depth -= 1,
                Tok::AndAnd | Tok::OrOr | Tok::Question | Tok::QuestionQuestion if depth == 0 => return none(),
                Tok::EqEq | Tok::NotEq | Tok::Lt | Tok::Le | Tok::Gt | Tok::Ge if depth == 0 => places.push(k),
                _ => {}
            }
        }
        let [place] = places[..] else { return none() };
        let (left, right) = (&cond[..place], &cond[place + 1..]);
        if !is_plain(left) && !is_plain(right) {
            return none();
        }
        let mut out = quote("{", at);
        out.extend(self.side(left, at));
        out.extend(plus(at));
        out.push(text(&format!(" {} ", self.written(&cond[place..=place])), at));
        out.extend(plus(at));
        out.extend(self.side(right, at));
        out.extend(quote("}", at));
        out
    }

    /// The text of one side of a comparison.
    fn side(&self, list: &[Token], at: Span) -> Vec<Token> {
        let shown = self.written(list);
        if !is_plain(list) {
            return vec![text(&shown, at)];
        }
        let mut out = vec![text(&format!("({shown} → "), at)];
        out.extend(plus(at));
        out.extend(quote("__tsShow(", at));
        out.extend(list.iter().cloned());
        out.extend(quote(") + \")\"", at));
        out
    }

    /// `@Test`, `@Suite` and classes of XCTest: notes the tests and gives
    /// each a function that runs it.
    fn declarations(&mut self, tokens: &mut Vec<Token>) -> Result<()> {
        let scopes = scopes(tokens);
        let mut edits: Vec<(usize, usize, Vec<Token>)> = Vec::new();
        let mut suites: HashMap<String, Attribute> = HashMap::new();
        for k in 0..tokens.len() {
            if word(tokens.get(k)) != "@Suite" {
                continue;
            }
            let attribute = Attribute::read(tokens, k);
            let Some(s) = scopes.iter().find(|s| s.at >= k && first_mark(tokens, s.at) <= k) else {
                return Err(Diagnostic::error(tokens[k].span, "'@Suite' can only be applied to a type"));
            };
            edits.push((k, attribute.end, Vec::new()));
            suites.insert(path_of(&scopes, s), attribute);
        }
        let mut found = Vec::new();
        for k in 0..tokens.len() {
            if word(tokens.get(k)) == "@Test" {
                let attribute = Attribute::read(tokens, k);
                let end = attribute.end;
                let (test, new, outer) = self.test(tokens, &scopes, &suites, k, attribute)?;
                edits.push((k, end, new));
                edits.extend(outer);
                found.push((k, test));
            }
        }
        self.classes(tokens, &scopes, &mut edits, &mut found);
        edits.sort_by_key(|e| (e.0, e.1));
        for (from, to, new) in edits.into_iter().rev() {
            let first = tokens.get(from).is_some_and(|t| t.newline_before);
            if to < tokens.len() {
                // (What follows is a declaration of its own.)
                tokens[to].newline_before |= first || !new.is_empty();
            }
            tokens.splice(from..to, new);
        }
        found.sort_by_key(|f| f.0);
        self.tests = found.into_iter().map(|f| f.1).collect();
        Ok(())
    }

    /// The test at the attribute `@Test` at `k`, the function that runs it,
    /// and if it is a member of a type, one outside that calls that.
    #[allow(clippy::type_complexity)]
    fn test(
        &self,
        tokens: &[Token],
        scopes: &[Scope],
        suites: &HashMap<String, Attribute>,
        k: usize,
        attribute: Attribute,
    ) -> Result<(TestDecl, Vec<Token>, Option<(usize, usize, Vec<Token>)>)> {
        let at = tokens[k].span;
        let q = |s: &str| quote(s, at);
        let mut func = attribute.end;
        loop {
            let w = word(tokens.get(func));
            if MODIFIERS.contains(&w) || is(tokens.get(func), &Tok::Mutating) {
                func += 1;
            } else if w.starts_with('@') {
                let args = is(tokens.get(func + 1), &Tok::LParen) && !tokens[func + 1].space_before;
                func = if args { close(tokens, func + 1) + 1 } else { func + 1 };
            } else {
                break;
            }
        }
        if !is(tokens.get(func), &Tok::Func) || func + 1 == tokens.len() {
            return Err(Diagnostic::error(at, "'@Test' can only be applied to a function"));
        }
        let name = tokens[func + 1].clone();
        // (`a name with spaces` is shown as one that '@Test' gives.)
        let mut attribute = attribute;
        if word(Some(&name)).contains(|c: char| !c.is_alphanumeric() && c != '_') {
            attribute.display.get_or_insert(word(Some(&name)).to_string());
        }
        let Some(open) = (func..tokens.len()).find(|i| tokens[*i].tok == Tok::LParen) else {
            return Err(Diagnostic::error(name.span, "expected '(' after the function's name"));
        };
        let mut params: Vec<&[Token]> = split(&tokens[open + 1..close(tokens, open).max(open + 1)]);
        params.retain(|p| !p.is_empty());
        let around: Vec<&Scope> = scopes.iter().filter(|s| s.open < k && k < s.close).collect();
        let marks = first_mark(tokens, func)..func;
        let has = |w: &str| marks.clone().any(|i| word(tokens.get(i)) == w);
        let mut waits = is_async(tokens, open) || has("@MainActor") || around.iter().any(|s| s.isolated);
        let inner = around.last();
        if let Some(s) = inner {
            let path = path_of(scopes, s);
            for s in scopes.iter().filter(|s| path_of(scopes, s) == path) {
                waits |= (s.open..s.close).any(|i| {
                    tokens[i].tok == Tok::Init && is(tokens.get(i + 1), &Tok::LParen) && is_async(tokens, i + 1)
                });
            }
        }
        let (suffix, wait, is_async) = if waits { ("Async", "await ", " async") } else { ("", "", "") };

        // What a call of it needs, for each parameter.
        if params.is_empty() != attribute.collections.is_empty() {
            let message = match params.is_empty() {
                true => "a test function without parameters cannot have 'arguments:'",
                false => "a test function with parameters needs 'arguments:' in '@Test'",
            };
            return Err(Diagnostic::error(name.span, message));
        }
        let collections = &attribute.collections;
        if collections.len() > 1 && collections.len() != params.len() {
            return Err(Diagnostic::error(name.span, "a test function needs one parameter for each collection"));
        }
        let mut shown = match &attribute.display {
            Some(d) => format!("\"{d}\""),
            None => format!("{}(", word(Some(&name))),
        };
        let mut call = vec![name.clone()];
        call.extend(q("("));
        let mut values = Vec::new();
        let mut types = Vec::new();
        for (i, p) in params.iter().enumerate() {
            let label = if p[0].tok == Tok::Underscore { "_" } else { word(p.first()) };
            if attribute.display.is_none() {
                shown += &format!("{label}:");
            }
            let value = match collections.len() {
                1 if params.len() > 1 => format!("__tsA.{i}"),
                _ => ["__tsA", "__tsB", "__tsC"][i.min(2)].to_string(),
            };
            if i > 0 {
                call.extend(q(","));
                values.extend(q(","));
            }
            if label != "_" {
                call.push(p[0].clone());
                call.extend(q(":"));
            }
            call.extend(q(&value));
            values.extend(q(&format!("__tsShow({value})")));
            let colon = p.iter().position(|t| t.tok == Tok::Colon).unwrap_or(0);
            types.push(p[colon + 1..].iter().take_while(|t| t.tok != Tok::Assign).cloned().collect::<Vec<_>>());
        }
        call.extend(q(")"));
        if attribute.display.is_none() {
            shown += ")";
        }

        let loc = self.location(at);
        let symbol = symbol(&loc, word(Some(&name)));
        let mut out = q(&format!("func {symbol}(){is_async} {{ {wait}__tsTest{suffix}("));
        if inner.is_some() {
            out.splice(0..0, q("static"));
        }
        out.push(text(&shown, at));
        out.extend(q(", ["));
        let mut traits: Vec<Token> = Vec::new();
        for (i, s) in around.iter().enumerate() {
            let path = path_of(scopes, s);
            let suite = suites.get(&path);
            let name = match suite.and_then(|s| s.display.as_ref()) {
                Some(d) => format!("\"{d}\""),
                None => path.rsplit('.').next().unwrap_or_default().to_string(),
            };
            if i > 0 {
                out.extend(q(","));
            }
            out.push(text(&name, at));
            for t in suite.iter().flat_map(|s| &s.traits) {
                traits.extend(t.iter().cloned());
                traits.extend(q(","));
            }
        }
        for t in &attribute.traits {
            traits.extend(t.iter().cloned());
            traits.extend(q(","));
        }
        traits.pop();
        out.extend(q("], ["));
        out.extend(traits);
        out.extend(q("], {"));
        for (i, c) in collections.iter().enumerate() {
            // A literal is one of what the parameters take.
            let mut ty = Vec::new();
            let literal = c[0].tok == Tok::LBracket && close(c, 0) == c.len() - 1;
            let pairs = literal && c.len() > 2 && split(&c[1..c.len() - 1])[0].iter().any(|t| t.tok == Tok::Colon);
            if literal && collections.len() == params.len() {
                ty.extend(q(": ["));
                ty.extend(types[i].iter().cloned());
                ty.extend(q("]"));
            } else if literal {
                ty.extend(q(if pairs { ": KeyValuePairs<" } else { ": [(" }));
                for (j, t) in types.iter().enumerate() {
                    if j > 0 {
                        ty.extend(q(","));
                    }
                    ty.extend(t.iter().cloned());
                }
                ty.extend(q(if pairs { ">" } else { ")]" }));
            }
            out.extend(q(&format!("let __tsX{i}")));
            out.extend(ty);
            out.extend(q("="));
            out.extend(c.iter().cloned());
            out.extend(q(";"));
        }
        for i in 0..collections.len() {
            out.extend(q(&format!("for {} in __tsX{i} {{", ["__tsA", "__tsB", "__tsC"][i.min(2)])));
        }
        if !collections.is_empty() {
            out.extend(q(&format!("{wait}__tsCase{suffix}([")));
            out.extend(values);
            out.extend(q("], {"));
        }
        match inner {
            Some(s) if !has("static") => {
                let hold = if marks.clone().any(|i| tokens[i].tok == Tok::Mutating) { "var" } else { "let" };
                out.extend(q(&format!("{hold} __tsS = try {wait}")));
                out.extend(s.name.iter().cloned());
                out.extend(q(&format!("(); _ = try {wait}__tsS.")));
            }
            _ => out.extend(q(&format!("_ = try {wait}"))),
        }
        out.extend(call);
        if !collections.is_empty() {
            out.extend(q("})"));
            for _ in collections {
                out.extend(q("}"));
            }
        }
        out.extend(q("}) }"));
        out[0].newline_before = true;
        let outer = around.first().map(|first| {
            let path: Vec<_> = around.iter().flat_map(|s| s.name.iter().chain([&tokens[first.at]]).cloned()).collect();
            (first.close + 1, first.close + 1, outside(&symbol, &path, &tokens[first.at], waits, at))
        });
        Ok((TestDecl { func: symbol, waits, span: name.span }, out, outer))
    }

    /// The classes of XCTest: their methods `test...()`.
    fn classes(
        &self,
        tokens: &mut [Token],
        scopes: &[Scope],
        edits: &mut Vec<(usize, usize, Vec<Token>)>,
        found: &mut Vec<(usize, TestDecl)>,
    ) {
        let mut cases = vec!["XCTestCase".to_string()];
        while let Some(s) = scopes.iter().find(|s| cases.contains(&s.parent) && !cases.contains(&path_of(scopes, s))) {
            cases.push(path_of(scopes, s));
        }
        let classes: Vec<&Scope> = scopes.iter().filter(|s| cases.contains(&path_of(scopes, s))).collect();
        // (`setUp() async` is another method than `setUp()`.)
        let mut waiting = false;
        for s in &classes {
            for i in s.open..s.close {
                let n = word(tokens.get(i)).to_string();
                if n != "setUp" && n != "tearDown" {
                    continue;
                }
                let declared = tokens[i - 1].tok == Tok::Func && is_async(tokens, i + 1);
                if declared || word(tokens.get(i - 2)) == "super" && word(tokens.get(i - 3)) == "await" {
                    tokens[i].tok = Tok::Ident(format!("__{n}Async"));
                    waiting = true;
                }
            }
        }
        for s in classes {
            let around: Vec<&Scope> = scopes.iter().filter(|o| o.open <= s.open && s.close <= o.close).collect();
            let class = path_of(scopes, s);
            let class = class.rsplit('.').next().unwrap_or_default();
            let mut i = s.open + 1;
            while i < s.close {
                if matches!(tokens[i].tok, Tok::LBrace | Tok::LParen | Tok::LBracket) {
                    i = close(tokens, i) + 1;
                    continue;
                }
                let name = word(tokens.get(i + 1)).to_string();
                let marks = first_mark(tokens, i)..i;
                let hidden = marks.clone().any(|k| ["static", "private", "class"].contains(&word(tokens.get(k))))
                    || word(tokens.get(i - 1)) == "class";
                let plain = is(tokens.get(i + 2), &Tok::LParen) && is(tokens.get(i + 3), &Tok::RParen);
                if tokens[i].tok == Tok::Func && name.starts_with("test") && plain && !hidden {
                    let at = tokens[i + 1].span;
                    let waits = waiting
                        || is_async(tokens, i + 2)
                        || around.iter().any(|s| s.isolated)
                        || marks.clone().any(|k| word(tokens.get(k)) == "@MainActor");
                    let (suffix, wait, is_async) = if waits { ("Async", "await ", " async") } else { ("", "", "") };
                    let symbol = symbol(&self.location(at), &name);
                    let mut out = quote(&format!("static func {symbol}(){is_async} {{ {wait}__tsXCTest{suffix}("), at);
                    out.push(text(class, at));
                    out.extend(quote(",", at));
                    out.push(text(&format!("{class}.{name}()"), at));
                    out.extend(quote(",", at));
                    out.extend(s.name.iter().cloned());
                    out.extend(quote(&format!("(), {{ __tsT in _ = try {wait}__tsT."), at));
                    out.push(tokens[i + 1].clone());
                    out.extend(quote("() }) }", at));
                    out[0].newline_before = true;
                    edits.push((s.close, s.close, out));
                    let first = around[0];
                    let path: Vec<_> =
                        around.iter().flat_map(|s| s.name.iter().chain([&tokens[first.at]]).cloned()).collect();
                    let call = outside(&symbol, &path, &tokens[first.at], waits, at);
                    edits.push((first.close + 1, first.close + 1, call));
                    found.push((i, TestDecl { func: symbol, waits, span: at }));
                }
                i += 1;
            }
        }
    }
}

/// `@Test(...)` or `@Suite(...)` as written.
#[derive(Default)]
struct Attribute {
    /// Where what follows it starts.
    end: usize,
    display: Option<String>,
    traits: Vec<Vec<Token>>,
    collections: Vec<Vec<Token>>,
}

impl Attribute {
    fn read(tokens: &[Token], k: usize) -> Attribute {
        let mut out = Attribute { end: k + 1, ..Attribute::default() };
        if !is(tokens.get(k + 1), &Tok::LParen) || tokens[k + 1].space_before {
            return out;
        }
        let end = close(tokens, k + 1);
        out.end = end + 1;
        for (i, arg) in split(&tokens[k + 2..end.max(k + 2)]).into_iter().enumerate() {
            // (Nothing between two commas: an error of the parser.)
            if arg.is_empty() {
                continue;
            }
            match &arg[0].tok {
                Tok::Str(parts) if i == 0 && arg.len() == 1 => {
                    let lit = |p: &StrPart| if let StrPart::Lit(s) = p { s.clone() } else { String::new() };
                    out.display = Some(parts.iter().map(lit).collect());
                }
                Tok::Ident(n) if n == "arguments" && arg.len() > 2 && arg[1].tok == Tok::Colon => {
                    out.collections.push(arg[2..].to_vec());
                }
                _ if !out.collections.is_empty() => out.collections.push(arg.to_vec()),
                _ => out.traits.push(arg.to_vec()),
            }
        }
        out
    }
}

/// `A.B` for the type `B` in `A`.
fn path_of(scopes: &[Scope], s: &Scope) -> String {
    let around = scopes.iter().filter(|o| o.open <= s.open && s.close <= o.close);
    let names =
        around.flat_map(|o| o.name.iter().filter_map(|t| if let Tok::Ident(n) = &t.tok { Some(n) } else { None }));
    names.cloned().collect::<Vec<_>>().join(".")
}

/// The name of the function that runs the test at `loc`.
fn symbol(loc: &str, name: &str) -> String {
    let from = if loc.is_empty() { name } else { loc };
    let plain: String = from.chars().map(|c| if c.is_ascii_alphanumeric() { c } else { '_' }).collect();
    format!("__tsTest_{plain}")
}

/// A function outside of all types that calls the one in the type at `path`,
/// names which the token `between` stands between.
fn outside(symbol: &str, path: &[Token], between: &Token, waits: bool, at: Span) -> Vec<Token> {
    let (wait, is_async) = if waits { ("await ", " async") } else { ("", "") };
    let mut out = quote(&format!("func {symbol}(){is_async} {{ {wait}"), at);
    for t in path {
        match t.tok == between.tok && t.span == between.span {
            true => out.extend(quote(".", at)),
            false => out.push(t.clone()),
        }
    }
    out.extend(quote(&format!("{symbol}() }}"), at));
    out[0].newline_before = true;
    out
}

/// The main file of a test run.
pub fn main_file(tests: &[TestDecl], uses: Uses) -> String {
    // (Lines of what waits are only there if something does.)
    let part = |s: &str| -> String {
        let lines = s.lines().filter_map(|l| match l.strip_prefix("//async ") {
            Some(rest) => uses.waits.then_some(rest),
            None => Some(l),
        });
        lines.flat_map(|l| [l, "\n"]).collect()
    };
    let mut s = String::new();
    if uses.expectations {
        s += "import Foundation\n";
    }
    s += RUNNER;
    if uses.waits {
        s += ASYNC;
    }
    if uses.xctest {
        s += &part(XCTEST);
    }
    if uses.expectations {
        s += &part(EXPECTATIONS);
    }
    for t in tests {
        s += &format!("{}{}()\n", if t.waits { "await " } else { "" }, t.func);
    }
    if uses.xctest {
        s += "__tsLeaveClasses()\n";
    }
    s + "__tsEnd()\n"
}

/// Which parts of the runner a module's tests need.
#[derive(Clone, Copy, Debug, Default)]
pub struct Uses {
    pub waits: bool,
    pub xctest: bool,
    pub expectations: bool,
}

/// The needs of the tests `tests` in `tokens`, which `expand` made plain.
pub fn uses(tokens: &[Token], tests: &[TestDecl]) -> Uses {
    let any = |names: &[&str]| tokens.iter().any(|t| names.contains(&word(Some(t))));
    let waits = tokens.iter().any(|t| {
        let n = word(Some(t));
        n.starts_with("__ts") && (n.ends_with("Async") || n == "__tsConfirmation")
    });
    let expectations = any(&["XCTestExpectation", "expectation", "fulfillment"]);
    let xctest = tokens.windows(2).any(|w| word(w.first()) == "import" && word(w.get(1)) == "XCTest");
    Uses { waits: waits || tests.iter().any(|t| t.waits), xctest, expectations: expectations && xctest }
}
