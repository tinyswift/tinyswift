//! `tinyswift fmt`: a source formatter in the spirit of gofmt.
//!
//! It works on tokens, not the syntax tree, so it keeps every comment and
//! never needs the program to type-check. It only changes whitespace:
//!
//! * indentation: four spaces per enclosing `{ ( [` (several brackets
//!   opened on one line count once), `case` and `default` level with their
//!   `switch`, and one extra level for a line that continues an expression
//!   (it starts with `.` or the line before ends with a binary operator or
//!   a comma);
//! * spacing inside a line: one space around binary operators and after
//!   `,` and `:`, none inside `( )` and `[ ]`, one inside a one-line
//!   `{ ... }`, and runs of spaces collapsed to one;
//! * at most one blank line in a row, no trailing whitespace, and one
//!   newline at the end of the file.
//!
//! Line breaks stay where they are. Spacing that changes meaning in Swift
//! (postfix `?` and `!`, `<` of generic arguments, the `(` of a call) is
//! left as written, and the result is lexed again and checked to hold the
//! same tokens and comments before it is returned.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{self, Tok, Token};
use crate::operators::Fix;

const INDENT: &str = "    ";

/// Formats Swift source text.
pub fn format(src: &str) -> Result<String> {
    let toks = lexer::lex(src)?;
    let items = items(src, &toks);
    let generic = generics(&toks);
    let out = Printer { src, toks: &toks, items: &items, generic, ..Printer::default() }.print();
    verify(src, &toks, &out)?;
    Ok(out)
}

#[derive(Clone, Copy, PartialEq, Debug)]
enum Kind {
    /// An index into the tokens.
    Tok(usize),
    /// A comment: its byte range in the source.
    Comment(usize, usize),
}

#[derive(Clone, Copy, Debug)]
struct Item {
    kind: Kind,
    /// Newlines between this item and the one before.
    nl: usize,
    /// Whitespace between this item and the one before.
    sp: bool,
}

/// The tokens and comments of the file, in order, with the whitespace
/// before each.
fn items(src: &str, toks: &[Token]) -> Vec<Item> {
    let b = src.as_bytes();
    let mut out = Vec::new();
    let mut pos = 0;
    for (i, t) in toks.iter().enumerate() {
        let end = if t.tok == Tok::Eof { b.len() } else { t.span.start };
        let (mut nl, mut sp) = (0, false);
        while pos < end {
            match b[pos] {
                b'\n' => {
                    nl += 1;
                    sp = true;
                    pos += 1;
                }
                b'/' if b.get(pos + 1) == Some(&b'/') => {
                    let start = pos;
                    while pos < end && b[pos] != b'\n' {
                        pos += 1;
                    }
                    let mut stop = pos;
                    while stop > start && matches!(b[stop - 1], b' ' | b'\t' | b'\r') {
                        stop -= 1;
                    }
                    out.push(Item { kind: Kind::Comment(start, stop), nl, sp });
                    (nl, sp) = (0, false);
                }
                b'/' if b.get(pos + 1) == Some(&b'*') => {
                    let start = pos;
                    pos += 2;
                    let mut depth = 1;
                    while depth > 0 && pos < end {
                        if b[pos..].starts_with(b"/*") {
                            depth += 1;
                            pos += 2;
                        } else if b[pos..].starts_with(b"*/") {
                            depth -= 1;
                            pos += 2;
                        } else {
                            pos += 1;
                        }
                    }
                    out.push(Item { kind: Kind::Comment(start, pos), nl, sp });
                    (nl, sp) = (0, false);
                }
                _ => {
                    sp = true;
                    pos += 1;
                }
            }
        }
        if t.tok == Tok::Eof {
            break;
        }
        out.push(Item { kind: Kind::Tok(i), nl, sp });
        pos = t.span.end;
    }
    out
}

/// Marks the `<` and `>` (or `>>`) of generic parameter and argument
/// lists: a `<` right after a name, up to a matching `>` with only type
/// syntax in between.
fn generics(toks: &[Token]) -> Vec<bool> {
    use crate::ast::BinOp;
    let mut out = vec![false; toks.len()];
    for i in 1..toks.len() {
        // `func +++ <T>(...)`
        let operator = i > 1 && toks[i - 2].tok == Tok::Func && matches!(toks[i - 1].tok, Tok::Custom(..));
        // `init?<T>(...)`
        let failable = i > 1 && toks[i - 2].tok == Tok::Init && matches!(toks[i - 1].tok, Tok::Question | Tok::Bang);
        let named = failable || generic_name(&toks[i - 1].tok);
        if toks[i].tok != Tok::Lt || !operator && (toks[i].space_before || !named) {
            continue;
        }
        let mut depth = 0;
        for (k, t) in toks.iter().enumerate().skip(i) {
            match t.tok {
                Tok::Lt => depth += 1,
                Tok::Gt => depth -= 1,
                Tok::Op(BinOp::Shr) => depth -= 2,
                Tok::Ident(_)
                | Tok::Comma
                | Tok::Colon
                | Tok::Dot
                | Tok::Question
                | Tok::Bang
                | Tok::LBracket
                | Tok::RBracket
                | Tok::LParen
                | Tok::RParen
                | Tok::Arrow
                | Tok::Amp
                | Tok::Op(BinOp::BitAnd)
                | Tok::Repeat
                | Tok::Underscore
                | Tok::Tilde => {}
                // `Grid<3, -2>`, `struct Grid<let rows: Int>`.
                Tok::Int(_) | Tok::Minus | Tok::Let if matches!(toks[k - 1].tok, Tok::Lt | Tok::Comma) => {}
                Tok::Int(_) if toks[k - 1].tok == Tok::Minus => {}
                _ => break,
            }
            if depth <= 0 {
                out[i] = true;
                out[k] = true;
                break;
            }
        }
    }
    out
}

fn generic_name(t: &Tok) -> bool {
    matches!(t, Tok::Ident(_) | Tok::Init)
}

/// A bracket that is still open.
struct Open {
    /// The line it was opened on.
    line: usize,
    /// The `{` of a `switch`.
    switch: bool,
    /// For `{`: whether it is a brace (commas inside continue a statement).
    brace: bool,
}

#[derive(Default)]
struct Printer<'a> {
    src: &'a str,
    toks: &'a [Token],
    items: &'a [Item],
    /// Tokens that delimit generic arguments.
    generic: Vec<bool>,
    out: String,
    stack: Vec<Open>,
    /// The bracket depth at a `switch` whose `{` has not been seen yet.
    switch_at: Option<usize>,
    /// Bracket depths of the `?` of ternaries whose `:` has not been seen.
    ternaries: Vec<usize>,
    /// Whether the last `:` printed was a ternary's.
    ternary_colon: bool,
    /// The last token of the previous line with code on it.
    prev_last: Option<usize>,
    /// Lines that hold only comments, waiting for the next line of code
    /// to decide their indentation.
    pending: Vec<Vec<usize>>,
}

fn is_open(t: &Tok) -> bool {
    matches!(t, Tok::LParen | Tok::LBracket | Tok::LBrace)
}

fn is_close(t: &Tok) -> bool {
    matches!(t, Tok::RParen | Tok::RBracket | Tok::RBrace)
}

/// Operators that get a space on each side when used as binary operators
/// (and `<`, `>`, `>>` when they do not delimit generic arguments).
fn spaced_op(t: &Tok) -> bool {
    use crate::ast::BinOp;
    match t {
        Tok::Op(op) => *op != BinOp::Shr,
        Tok::Assign
        | Tok::Arrow
        | Tok::Plus
        | Tok::Minus
        | Tok::Star
        | Tok::Slash
        | Tok::Percent
        | Tok::PlusEq
        | Tok::MinusEq
        | Tok::StarEq
        | Tok::SlashEq
        | Tok::PercentEq
        | Tok::EqEq
        | Tok::NotEq
        | Tok::Le
        | Tok::Ge
        | Tok::AndAnd
        | Tok::OrOr
        | Tok::Amp
        | Tok::QuestionQuestion
        | Tok::OpEq(_)
        | Tok::Custom(Fix::Infix, _) => true,
        _ => false,
    }
}

/// Tokens that can end a callee, a type or an operand: a `(`, `?` or `!`
/// right after one means something else than after a space.
fn operand_end(t: &Tok) -> bool {
    matches!(
        t,
        Tok::Ident(_)
            | Tok::Int(_)
            | Tok::Float(_)
            | Tok::Str(_)
            | Tok::Regex(..)
            | Tok::True
            | Tok::False
            | Tok::Nil
            | Tok::SelfKw
            | Tok::Init
            | Tok::RParen
            | Tok::RBracket
            | Tok::RBrace
            | Tok::Gt
            | Tok::Question
            | Tok::Bang
    )
}

impl<'a> Printer<'a> {
    fn tok(&self, item: usize) -> Option<&Tok> {
        match self.items[item].kind {
            Kind::Tok(t) => Some(&self.toks[t].tok),
            Kind::Comment(..) => None,
        }
    }

    fn text(&self, item: usize) -> &'a str {
        match self.items[item].kind {
            Kind::Tok(t) => &self.src[self.toks[t].span.start..self.toks[t].span.end],
            Kind::Comment(s, e) => &self.src[s..e],
        }
    }

    fn print(mut self) -> String {
        let mut lines: Vec<Vec<usize>> = Vec::new();
        for (i, item) in self.items.iter().enumerate() {
            if item.nl > 0 || lines.is_empty() {
                lines.push(Vec::new());
            }
            lines.last_mut().unwrap().push(i);
        }
        for (n, line) in lines.into_iter().enumerate() {
            if line.iter().all(|&i| self.tok(i).is_none()) {
                self.pending.push(line);
            } else {
                self.line(n, &line);
            }
        }
        let pending = std::mem::take(&mut self.pending);
        let indent = self.indent_of(self.stack.len());
        for line in pending {
            self.emit(&line, indent);
        }
        if !self.out.is_empty() {
            self.out.push('\n');
        }
        self.out
    }

    /// The indentation inside the first `depth` open brackets.
    fn indent_of(&self, depth: usize) -> usize {
        let mut n = 0;
        let mut last = None;
        for o in &self.stack[..depth] {
            if last != Some(o.line) {
                n += 1;
                last = Some(o.line);
            }
        }
        n
    }

    fn line(&mut self, n: usize, line: &[usize]) {
        let first = self.tok(line[0]).cloned();
        let closers = line.iter().take_while(|&&i| self.tok(i).is_some_and(is_close)).count();
        let depth = self.stack.len().saturating_sub(closers);
        let mut indent = self.indent_of(depth);
        if matches!(first, Some(Tok::Case | Tok::Default)) && depth > 0 && self.stack[depth - 1].switch {
            indent -= 1;
        }
        let in_brace = self.stack.last().is_none_or(|o| o.brace);
        // `prefix operator √` ends there.
        let declares = |t: usize| t > 0 && matches!(&self.toks[t - 1].tok, Tok::Ident(n) if n == "operator");
        let continues = match self.prev_last.filter(|&t| !declares(t)).map(|t| &self.toks[t].tok) {
            Some(Tok::Comma) => in_brace,
            Some(t) => spaced_op(t),
            None => false,
        };
        // A line that starts with `.member` or a binary operator continues
        // the one before.
        // So does one that starts with the `?` or the `:` of a choice.
        let choice = match first {
            Some(Tok::Question) => {
                self.ternaries.push(self.stack.len());
                true
            }
            Some(Tok::Colon) if self.ternaries.last() == Some(&self.stack.len()) => {
                self.ternaries.pop();
                self.ternary_colon = true;
                true
            }
            _ => false,
        };
        let leading_op = choice || self.binary(line, 0);
        if closers == 0 && (first == Some(Tok::Dot) || leading_op || continues) {
            indent += 1;
        }
        let comment_indent = if closers > 0 { self.indent_of(self.stack.len()) } else { indent };
        for c in std::mem::take(&mut self.pending) {
            self.emit(&c, comment_indent);
        }
        self.emit(line, indent);
        for &i in line {
            let Kind::Tok(t) = self.items[i].kind else { continue };
            self.prev_last = Some(t);
            match &self.toks[t].tok {
                Tok::Switch => self.switch_at = Some(self.stack.len()),
                tok if is_open(tok) => {
                    let switch = *tok == Tok::LBrace && self.switch_at == Some(self.stack.len());
                    if switch {
                        self.switch_at = None;
                    }
                    self.stack.push(Open { line: n, switch, brace: *tok == Tok::LBrace });
                }
                tok if is_close(tok) => {
                    self.stack.pop();
                    let depth = self.stack.len();
                    self.ternaries.retain(|&d| d <= depth);
                }
                _ => {}
            }
        }
    }

    /// Prints one line at the given indentation.
    fn emit(&mut self, line: &[usize], indent: usize) {
        let nl = self.items[line[0]].nl.min(2);
        if !self.out.is_empty() {
            for _ in 0..nl.max(1) {
                self.out.push('\n');
            }
        }
        for _ in 0..indent {
            self.out.push_str(INDENT);
        }
        let mut depth = self.stack.len();
        for (j, &i) in line.iter().enumerate() {
            if j > 0 && self.space(line, j, depth) {
                self.out.push(' ');
            }
            let text = self.text(i);
            self.out.push_str(text);
            // Track bracket depth within the line for ternaries; the stack
            // itself is updated once the line is printed.
            match self.tok(i) {
                Some(t) if is_open(t) => depth += 1,
                Some(t) if is_close(t) => depth = depth.saturating_sub(1),
                _ => {}
            }
        }
    }

    /// Whether operand-like tokens touch the operator at `line[j]` on the
    /// left / right (Swift's rule for telling prefix, postfix and binary
    /// operators apart).
    fn bound(&self, line: &[usize], j: usize) -> (bool, bool) {
        let opens =
            |i: usize| matches!(self.items[i].kind, Kind::Tok(t) if self.generic[t] && self.toks[t].tok == Tok::Lt);
        let left = j > 0
            && !self.items[line[j]].sp
            && !opens(line[j - 1])
            && self.tok(line[j - 1]).is_some_and(|t| {
                !matches!(t, Tok::LParen | Tok::LBracket | Tok::LBrace | Tok::Comma | Tok::Semi | Tok::Colon)
            });
        let right = j + 1 < line.len()
            && !self.items[line[j + 1]].sp
            && self.tok(line[j + 1]).is_some_and(|t| {
                !matches!(t, Tok::RParen | Tok::RBracket | Tok::RBrace | Tok::Comma | Tok::Semi | Tok::Colon)
            });
        (left, right)
    }

    /// The word before the operator at `line[j - 1]`, if the two declare it
    /// or a function for it.
    fn named_by(&self, line: &[usize], j: usize) -> Option<Tok> {
        let word = self.tok(line[j.checked_sub(2)?])?;
        let names = *word == Tok::Func || matches!(word, Tok::Ident(n) if n == "operator");
        names.then(|| word.clone())
    }

    fn binary(&self, line: &[usize], j: usize) -> bool {
        let Kind::Tok(t) = self.items[line[j]].kind else { return false };
        let op = match &self.toks[t].tok {
            Tok::Lt | Tok::Gt | Tok::Op(crate::ast::BinOp::Shr) => !self.generic[t],
            Tok::Custom(..) if self.named_by(line, j + 1).is_some() => return false,
            tok => spaced_op(tok),
        };
        op && {
            let (l, r) = self.bound(line, j);
            // `a??.b` looks into an optional in an optional.
            let chain = self.toks[t].tok == Tok::QuestionQuestion
                && matches!(line.get(j + 1).and_then(|i| self.tok(*i)), Some(Tok::Dot | Tok::LBracket));
            l == r && !(chain && l)
        }
    }

    /// Whether to print a space between `line[j - 1]` and `line[j]`.
    /// `depth` is the bracket depth before `line[j]`'s line, plus the
    /// brackets opened on the line so far.
    fn space(&mut self, line: &[usize], j: usize, depth: usize) -> bool {
        let orig = self.items[line[j]].sp;
        let (Some(a), Some(b)) = (self.tok(line[j - 1]).cloned(), self.tok(line[j]).cloned()) else {
            return self.tok(line[j]).is_none() || orig;
        };
        if b == Tok::Question && orig {
            self.ternaries.push(depth);
        }
        let colon = if b == Tok::Colon {
            let ternary = self.ternaries.last() == Some(&depth);
            if ternary {
                self.ternaries.pop();
            }
            Some(ternary)
        } else {
            None
        };
        if matches!(&a, Tok::Ident(n) if n == "operator") && matches!(b, Tok::Custom(..)) {
            return true;
        }
        if matches!(a, Tok::Custom(..))
            && matches!(b, Tok::Colon | Tok::LParen | Tok::Lt)
            && matches!(self.named_by(line, j), Some(Tok::Func | Tok::Ident(_)))
        {
            return orig;
        }
        if matches!(a, Tok::LParen | Tok::LBracket) || matches!(b, Tok::RParen | Tok::RBracket) {
            return false;
        }
        if matches!(b, Tok::Comma | Tok::Semi) {
            return false;
        }
        if matches!(a, Tok::Comma | Tok::Semi) {
            return true;
        }
        if matches!(&a, Tok::Ident(n) if n == "try") {
            return orig;
        }
        if self.binary(line, j - 1) || self.binary(line, j) {
            return true;
        }
        if b == Tok::LBrace {
            return true;
        }
        if matches!(a, Tok::RParen | Tok::RBracket) && matches!(b, Tok::Ident(_) | Tok::In | Tok::Where) {
            // `() throws`, `(a) in`, `[T] where`
            return true;
        }
        if matches!(a, Tok::Lt | Tok::Gt | Tok::Question | Tok::Bang) || matches!(b, Tok::Lt | Tok::Gt) {
            return orig;
        }
        if matches!(b, Tok::LParen | Tok::Question | Tok::Bang) && operand_end(&a) {
            return orig;
        }
        if let Some(ternary) = colon {
            self.ternary_colon = ternary;
            return ternary;
        }
        if a == Tok::Colon {
            if self.ternary_colon {
                return true;
            }
            // `f(_:x:)`: an argument label list.
            let selector = !orig
                && matches!(b, Tok::Ident(_) | Tok::Underscore)
                && line.get(j + 1).is_some_and(|&k| self.tok(k) == Some(&Tok::Colon) && !self.items[k].sp);
            return !selector;
        }
        if a == Tok::Dot || a == Tok::Backslash {
            return false;
        }
        if b == Tok::Dot {
            return orig;
        }
        if a == Tok::LBrace {
            return b != Tok::RBrace;
        }
        if b == Tok::RBrace {
            return true;
        }
        orig
    }
}

/// Whether two tokens are the same, ignoring the source positions of
/// interpolated expressions (which move when indentation changes).
fn same_tok(a: &Tok, b: &Tok) -> bool {
    use lexer::StrPart;
    match (a, b) {
        (Tok::Str(x), Tok::Str(y)) => {
            x.len() == y.len()
                && x.iter().zip(y).all(|p| match p {
                    (StrPart::Lit(s), StrPart::Lit(t)) => s == t,
                    (StrPart::Interp(s), StrPart::Interp(t)) => {
                        s.len() == t.len()
                            && s.iter()
                                .zip(t)
                                .all(|(i, j)| same_tok(&i.tok, &j.tok) && i.newline_before == j.newline_before)
                    }
                    _ => false,
                })
        }
        _ => a == b,
    }
}

/// Checks that `out` holds the same tokens, line breaks, comments and
/// meaningful spacing as `src`.
fn verify(src: &str, toks: &[Token], out: &str) -> Result<()> {
    let fail = |why: &str| {
        Diagnostic::error(Span::new(0, 0), format!("internal error: the formatter would change the program ({why})"))
    };
    let new = lexer::lex(out).map_err(|_| fail("it no longer lexes"))?;
    let generic = generics(toks);
    if new.len() != toks.len() {
        return Err(fail("token count"));
    }
    for (k, (a, b)) in toks.iter().zip(&new).enumerate() {
        if !same_tok(&a.tok, &b.tok) || a.newline_before != b.newline_before {
            return Err(fail("tokens"));
        }
        let prev = k.checked_sub(1).map(|p| &toks[p].tok);
        let sensitive = match &a.tok {
            Tok::Lt => generic[k],
            Tok::LParen | Tok::Question | Tok::Bang => prev.is_some_and(operand_end),
            _ => false,
        } || matches!(prev, Some(Tok::Ident(n)) if n == "try");
        if sensitive && a.space_before != b.space_before {
            if std::env::var_os("TINYSWIFT_DEBUG_FMT").is_some() {
                eprintln!("{:?} at {}", a.tok, a.span.start);
            }
            return Err(fail("spacing"));
        }
    }
    let comments = |s: &str, t: &[Token]| -> Vec<String> {
        items(s, t)
            .iter()
            .filter_map(|i| match i.kind {
                Kind::Comment(a, b) => Some(s[a..b].to_string()),
                Kind::Tok(_) => None,
            })
            .collect()
    };
    if comments(src, toks) != comments(out, &new) {
        return Err(fail("comments"));
    }
    Ok(())
}

#[cfg(test)]
mod tests {
    use super::format;

    #[test]
    fn reindented_interpolation() {
        check(
            "enum E {\nstatic func f() {\nprint(\"\\(1)\")\n}\n}\n",
            "enum E {\n    static func f() {\n        print(\"\\(1)\")\n    }\n}\n",
        );
    }

    fn check(input: &str, expected: &str) {
        let got = format(input).unwrap();
        assert_eq!(got, expected, "\n--- got ---\n{got}");
        assert_eq!(format(&got).unwrap(), got, "not idempotent");
    }

    #[test]
    fn indentation() {
        check(
            "func f(x:Int)->Int{\nif x>1{\nreturn x*2\n}\n  return x\n}\n",
            "func f(x: Int) -> Int {\n    if x > 1 {\n        return x * 2\n    }\n    return x\n}\n",
        );
    }

    #[test]
    fn switch_cases() {
        check(
            "switch v {\n    case .a:\n        print(1)\n    default:\n        break\n}\n",
            "switch v {\ncase .a:\n    print(1)\ndefault:\n    break\n}\n",
        );
    }

    #[test]
    fn comments_and_blank_lines() {
        check(
            "\n\n// top\nlet a = 1   // one\n\n\n\nstruct S {\n// inside\n    var x: Int\n        // last\n}\n",
            "// top\nlet a = 1 // one\n\nstruct S {\n    // inside\n    var x: Int\n    // last\n}\n",
        );
    }

    #[test]
    fn keeps_meaningful_spacing() {
        check(
            "let x: Int? = a?.b ?? c!\nlet y = Array<Int>()\nlet z = t ? [1:2] : [:]\nlet n = -x+1\n",
            "let x: Int? = a?.b ?? c!\nlet y = Array<Int>()\nlet z = t ? [1: 2] : [:]\nlet n = -x + 1\n",
        );
    }

    #[test]
    fn closures_and_calls() {
        check(
            "let s = xs.map{$0*2}.filter { x in x>2 }\nfunc g()throws->Box<T>{}\nfoo(a,b,{\nprint(1)\n})\nlet c = xs\n.map { $0 }\n",
            "let s = xs.map { $0 * 2 }.filter { x in x > 2 }\nfunc g() throws -> Box<T> {}\nfoo(a, b, {\n    print(1)\n})\nlet c = xs\n    .map { $0 }\n",
        );
    }

    #[test]
    fn numbers_as_type_arguments() {
        check(
            "struct G<T, let n: Int> {}\nlet g = G<Int,-5>()\nlet h = H<-1>.x\n",
            "struct G<T, let n: Int> {}\nlet g = G<Int, -5>()\nlet h = H<-1>.x\n",
        );
    }

    #[test]
    fn choices_over_lines() {
        check(
            "let n = a\n? max(1,2):f()\nlet m = a\n? b\n: c\nlet d = [\n1: a\n? 2 : 3,\n]\n",
            "let n = a\n    ? max(1, 2) : f()\nlet m = a\n    ? b\n    : c\nlet d = [\n    1: a\n        ? 2 : 3,\n]\n",
        );
    }

    #[test]
    fn continuation_lines() {
        check(
            "let total = a +\nb\nlet ok = a\n|| b\nguard let x = y,\nlet z = w else {\nreturn\n}\n",
            "let total = a +\n    b\nlet ok = a\n    || b\nguard let x = y,\n    let z = w else {\n    return\n}\n",
        );
    }
}
