//! Literals of regular expressions. Before parsing,
//!
//! ```swift
//! /(\d+)-(?<rest>x)?/
//! ```
//!
//! becomes
//!
//! ```swift
//! Regex<(Substring, Substring, rest: Substring?)>(__pattern: "(\\d+)-(?<rest>x)?", __flags: 0,
//!     __output: { (g: __RegexGroups) -> (Substring, Substring, rest: Substring?) in
//!         (g[0]!, g[1]!, rest: g[2]) })
//! ```
//!
//! The library reads the pattern and matches it (`sema/regex.swift`); here
//! only its groups are found. As selfhost/regex.swift.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{StrPart, Tok, Token};
use crate::wrappers::{close_angle, quote};

/// Where the literal at `at` in `src` ends, or none if there is none: `/.../`,
/// `#/.../#`. Also how many `#` it has.
pub(crate) fn literal_end(src: &[u8], at: usize) -> Option<(usize, usize)> {
    let hashes = src[at..].iter().take_while(|&&c| c == b'#').count();
    let open = at + hashes + 1;
    if src.get(open - 1) != Some(&b'/') {
        return None;
    }
    if hashes > 0 {
        let line_end = src[open..].iter().position(|&c| c == b'\n').map_or(src.len(), |k| open + k);
        let lines = src[open..line_end].iter().all(u8::is_ascii_whitespace) && line_end < src.len();
        let mut i = open;
        while i < if lines { src.len() } else { line_end } {
            if src[i] == b'\\' {
                i += 2;
                continue;
            }
            let end = i + 1 + hashes;
            if src[i] == b'/' && end <= src.len() && src[i + 1..end].iter().all(|&c| c == b'#') {
                return Some((end, hashes));
            }
            i += 1;
        }
        return None;
    }
    // Not after an operand.
    let after = |c: u8| c.is_ascii_whitespace() || b"([{,;:".contains(&c);
    if at > 0 && !after(src[at - 1]) || matches!(src.get(open), None | Some(b' ' | b'\t' | b'\n' | b'\r' | b'/' | b'*'))
    {
        return None;
    }
    let (mut classes, mut groups, mut i) = (0, 0, open);
    loop {
        match src.get(i)? {
            b'\n' | b'\r' => return None,
            b'\\' => i += 1,
            b'/' => break,
            b'(' if classes == 0 => groups += 1,
            b')' if classes == 0 && groups == 0 => return None,
            b')' if classes == 0 => groups -= 1,
            b'[' => classes += 1,
            b']' if classes > 0 => classes -= 1,
            _ => {}
        }
        i += 1;
    }
    // A comment is more likely.
    if matches!(src.get(i + 1), Some(b'/' | b'*')) {
        return None;
    }
    if i - open > 1 && matches!(src[i - 1], b' ' | b'\t') && src[i - 2] != b'\\' {
        return None;
    }
    Some((i + 1, 0))
}

/// The groups of a pattern: their names, and whether they may have no text.
struct Groups {
    chars: Vec<char>,
    i: usize,
    spaced: bool,
    found: Vec<(String, bool)>,
}

impl Groups {
    fn peek(&self, k: usize) -> char {
        self.chars.get(self.i + k).copied().unwrap_or('\0')
    }

    fn eat(&mut self, text: &str) -> bool {
        let is = text.chars().enumerate().all(|(k, c)| self.chars.get(self.i + k) == Some(&c));
        if is {
            self.i += text.chars().count();
        }
        is
    }

    fn may_miss(&mut self, from: usize) {
        for g in &mut self.found[from..] {
            g.1 = true;
        }
    }

    fn alternatives(&mut self) -> std::result::Result<(), String> {
        let (from, spaced) = (self.found.len(), self.spaced);
        self.sequence()?;
        let mut more = false;
        while self.eat("|") {
            more = true;
            self.sequence()?;
        }
        if more {
            self.may_miss(from);
        }
        self.spaced = spaced;
        Ok(())
    }

    fn skip_spaces(&mut self) {
        while self.spaced && self.i < self.chars.len() {
            if self.peek(0).is_whitespace() {
                self.i += 1;
            } else if self.peek(0) == '#' {
                while self.i < self.chars.len() && self.peek(0) != '\n' {
                    self.i += 1;
                }
            } else {
                break;
            }
        }
    }

    fn sequence(&mut self) -> std::result::Result<(), String> {
        loop {
            self.skip_spaces();
            if self.i >= self.chars.len() || self.peek(0) == '|' || self.peek(0) == ')' {
                return Ok(());
            }
            let from = self.found.len();
            let start = self.i;
            self.atom()?;
            let place = self.is_place(start);
            self.skip_spaces();
            let count = self.i;
            if self.eat("*") || self.eat("?") {
                self.may_miss(from);
            } else if self.eat("+") {
            } else if let Some((least, most, end)) = self.amount() {
                if most < least {
                    return Err(format!(
                        "range lower bound '{least}' must be less than or equal to upper bound '{most}'"
                    ));
                }
                self.i = end;
                if least == 0 {
                    self.may_miss(from);
                }
            } else {
                continue;
            }
            if place {
                self.i = count;
                return Err("expression is not quantifiable".into());
            }
            let _ = self.eat("?") || self.eat("+");
        }
    }

    /// Whether what starts at `at` matches a place, not text.
    fn is_place(&self, at: usize) -> bool {
        let next = |k: usize| self.chars.get(at + k).copied().unwrap_or('\0');
        match next(0) {
            '^' | '$' => true,
            '\\' => "bBAzZG".contains(next(1)),
            '(' => next(1) == '?' && (next(2) == '=' || next(2) == '!'),
            _ => false,
        }
    }

    /// The least and most counts of `{n,m}` here, and where it ends.
    fn amount(&self) -> Option<(usize, usize, usize)> {
        if self.peek(0) != '{' {
            return None;
        }
        let close = self.i + self.chars[self.i..].iter().position(|&c| c == '}')?;
        let inside: String = self.chars[self.i + 1..close].iter().collect();
        let digits: String = inside.chars().take_while(char::is_ascii_digit).collect();
        let rest = &inside[digits.len()..];
        let (alone, open) = (rest.is_empty(), rest.starts_with("..<"));
        let rest = [",", "...", "..<"].iter().find_map(|p| rest.strip_prefix(p)).or(alone.then_some(""))?;
        let fits = rest.bytes().all(|c| c.is_ascii_digit()) && !(digits.is_empty() && rest.is_empty());
        let number = |d: &str| d.parse::<usize>().unwrap_or(1_000_000).min(1_000_000);
        let least = if digits.is_empty() { 0 } else { number(&digits) };
        let most = match rest {
            _ if alone => least,
            "" => usize::MAX,
            _ => number(rest).saturating_sub(open as usize),
        };
        fits.then_some((least, most, close + 1))
    }

    fn close(&mut self) -> std::result::Result<(), String> {
        if self.eat(")") { Ok(()) } else { Err("expected ')'".into()) }
    }

    fn capture(&mut self, end: Option<char>) -> std::result::Result<(), String> {
        let mut name = String::new();
        if let Some(end) = end {
            while self.i < self.chars.len() && self.peek(0) != end {
                name.push(self.peek(0));
                self.i += 1;
            }
            // (Problems with the name are at its end.)
            if name.is_empty() {
                return Err("expected group name".into());
            }
            if !name.chars().all(|c| c.is_alphanumeric() || c == '_') || name.starts_with(|c: char| c.is_ascii_digit())
            {
                return Err("group name must only contain alphanumeric characters".into());
            }
            if self.found.iter().any(|g| g.0 == name) {
                return Err(format!("group named '{name}' already exists"));
            }
            self.i += 1;
        }
        self.found.push((name, false));
        self.alternatives()?;
        self.close()
    }

    fn atom(&mut self) -> std::result::Result<(), String> {
        let c = self.peek(0);
        self.i += 1;
        match c {
            '\\' => {
                if self.i >= self.chars.len() {
                    return Err("expected escape sequence".into());
                }
                if self.eat("Q") {
                    while self.i < self.chars.len() && !self.eat("\\E") {
                        self.i += 1;
                    }
                    return Ok(());
                }
                let c = self.peek(0);
                if c.is_ascii_alphabetic() && !"nrtfaexuUdDwWsShHvVRNpPbBAzZGXOkQE".contains(c) {
                    return Err(format!("invalid escape sequence '\\{c}'"));
                }
                self.i += 1;
                if "pPxukU".contains(c) && self.peek(0) == '{' {
                    while self.i < self.chars.len() && !self.eat("}") {
                        self.i += 1;
                    }
                }
            }
            '[' => {
                self.eat("^");
                self.eat("]");
                let mut depth = 1;
                while depth > 0 {
                    if self.i >= self.chars.len() {
                        return Err("expected ']'".into());
                    }
                    match self.peek(0) {
                        '\\' => self.i += 1,
                        '[' => depth += 1,
                        ']' => depth -= 1,
                        _ => {}
                    }
                    self.i += 1;
                }
            }
            '(' if !self.eat("?") => return self.capture(None),
            '(' if self.eat("#") => {
                while self.i < self.chars.len() && self.peek(0) != ')' {
                    self.i += 1;
                }
                return self.close();
            }
            '(' if self.eat("<=") || self.eat("<!") => return Err("lookbehind is not currently supported".into()),
            '(' if self.eat("P<") || self.eat("<") => return self.capture(Some('>')),
            '(' if self.eat("'") => return self.capture(Some('\'')),
            '(' => {
                let (before, mut on) = (self.spaced, true);
                while !")".contains(self.peek(0)) && self.i < self.chars.len() {
                    let c = self.peek(0);
                    self.i += 1;
                    match c {
                        ':' | '=' | '!' | '>' => {
                            self.alternatives()?;
                            self.spaced = before;
                            break;
                        }
                        '-' => on = false,
                        '^' => self.spaced = false,
                        'x' => self.spaced = on,
                        _ => {}
                    }
                }
                return self.close();
            }
            '*' | '+' | '?' => {
                self.i -= 1;
                return Err(format!("quantifier '{c}' must appear after expression"));
            }
            _ => {}
        }
        Ok(())
    }

    fn all(&mut self) -> std::result::Result<(), String> {
        self.alternatives()?;
        if self.i < self.chars.len() {
            return Err("closing ')' does not balance any groups openings".into());
        }
        Ok(())
    }
}

/// The tokens for the literal of `pattern`, which may be one of several lines.
fn expression(pattern: &str, lines: bool, at: Span) -> Result<Vec<Token>> {
    let mut groups = Groups { chars: pattern.chars().collect(), i: 0, spaced: lines, found: Vec::new() };
    if let Err(m) = groups.all() {
        let mut span = at;
        if !lines {
            // (`#/` and `/#` have the same length.)
            let before: usize = groups.chars.iter().take(groups.i).map(|c| c.len_utf8()).sum();
            span.start += (at.end - at.start - pattern.len()) / 2 + before;
        }
        return Err(Diagnostic::error(span, format!("cannot parse regular expression: {m}")));
    }
    let (mut ty, mut value) = ("Substring".to_string(), "g[0]!".to_string());
    for (k, (name, may_miss)) in groups.found.iter().enumerate() {
        let label = if name.is_empty() { String::new() } else { format!("{name}: ") };
        ty += &format!(", {label}Substring{}", if *may_miss { "?" } else { "" });
        value += &format!(", {label}g[{}]{}", k + 1, if *may_miss { "" } else { "!" });
    }
    if !groups.found.is_empty() {
        (ty, value) = (format!("({ty})"), format!("({value})"));
    }
    let flags = if lines { 8 } else { 0 };
    let text = format!(
        "Regex<{ty}>(__pattern: \"\", __flags: {flags}, __output: {{ (g: __RegexGroups) -> {ty} in {value} }})"
    );
    let mut out = quote(&text, at);
    for t in &mut out {
        if let Tok::Str(parts) = &mut t.tok {
            *parts = vec![StrPart::Lit(pattern.to_string())];
        }
    }
    Ok(out)
}

/// The builders of the RegexBuilder library and what takes them, for
/// `parser/builders.rs`. (The functions are in `sema/regex_builder.swift`.)
pub const BUILDERS: &str = "
@resultBuilder enum RegexComponentBuilder {
    static func buildBlock() {}
    static func buildPartialBlock(first: R) {}
    static func buildPartialBlock(accumulated: R, next: S) {}
}
@resultBuilder enum AlternationBuilder {
    static func buildPartialBlock(first: R) {}
    static func buildPartialBlock(accumulated: R, next: S) {}
}
protocol RegexComponent {
    @RegexComponentBuilder var regex: R { get }
}
func __RegexOf(@RegexComponentBuilder _ content: () -> R) {}
func OneOrMore(_ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
func OneOrMore(@RegexComponentBuilder _ content: () -> R) {}
func ZeroOrMore(_ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
func ZeroOrMore(@RegexComponentBuilder _ content: () -> R) {}
func Optionally(_ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
func Optionally(@RegexComponentBuilder _ content: () -> R) {}
func Repeat(count: Int, @RegexComponentBuilder _ content: () -> R) {}
func Repeat(_ counts: C, @RegexComponentBuilder _ content: () -> R) {}
func Repeat(_ counts: C, _ behavior: B, @RegexComponentBuilder _ content: () -> R) {}
func ChoiceOf(@AlternationBuilder _ content: () -> R) {}
func Local(@RegexComponentBuilder _ content: () -> R) {}
func Lookahead(@RegexComponentBuilder _ content: () -> R) {}
func NegativeLookahead(@RegexComponentBuilder _ content: () -> R) {}
func Capture(@RegexComponentBuilder _ content: () -> R) {}
func Capture(as reference: F, @RegexComponentBuilder _ content: () -> R) {}
func Capture(@RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
func Capture(as reference: F, @RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
func TryCapture(@RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
func TryCapture(as reference: F, @RegexComponentBuilder _ content: () -> R, transform: (W) -> V) {}
";

/// What takes characters, where `"a"..."z"` stands for those.
const CLASS_TAKERS: [&str; 11] = [
    "CharacterClass",
    "One",
    "OneOrMore",
    "ZeroOrMore",
    "Optionally",
    "Repeat",
    "Capture",
    "union",
    "intersection",
    "subtracting",
    "symmetricDifference",
];

/// What takes a closure that gives its parts.
pub const CONTENT_TAKERS: [&str; 12] = [
    "__RegexOf",
    "OneOrMore",
    "ZeroOrMore",
    "Optionally",
    "Repeat",
    "ChoiceOf",
    "Local",
    "Lookahead",
    "NegativeLookahead",
    "Capture",
    "TryCapture",
    "One",
];

/// Whether the program imports RegexBuilder.
pub fn imports_builder(tokens: &[Token]) -> bool {
    let is = |t: &Token, word: &str| matches!(&t.tok, Tok::Ident(n) if n == word);
    tokens.windows(2).any(|w| is(&w[0], "import") && is(&w[1], "RegexBuilder"))
}

/// Makes `CharacterClass.__range("a", "z")` of `"a"..."z"` where one is
/// wanted, and `__RegexOf { ... }` of `Regex { ... }`.
fn builder_calls(tokens: Vec<Token>) -> Vec<Token> {
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    // The names before the parentheses around.
    let mut around: Vec<bool> = Vec::new();
    let mut i = 0;
    while i < tokens.len() {
        let t = &tokens[i];
        match &t.tok {
            Tok::LParen | Tok::LBrace | Tok::LBracket => {
                let before = i.checked_sub(1).map(|k| &tokens[k].tok);
                around.push(matches!(before, Some(Tok::Ident(n)) if CLASS_TAKERS.contains(&n.as_str())));
            }
            Tok::RParen | Tok::RBrace | Tok::RBracket => _ = around.pop(),
            Tok::Str(_)
                if around.last() == Some(&true)
                    && matches!(tokens[i - 1].tok, Tok::LParen | Tok::Comma)
                    && let [dots, to, end, ..] = &tokens[i + 1..]
                    && dots.tok == Tok::Closed
                    && matches!(to.tok, Tok::Str(_))
                    && matches!(end.tok, Tok::RParen | Tok::Comma) =>
            {
                let mut call = quote("CharacterClass.__range(,)", t.span.to(to.span));
                call.insert(5, to.clone());
                call.insert(4, t.clone());
                (call[0].newline_before, call[0].space_before) = (t.newline_before, t.space_before);
                out.append(&mut call);
                i += 3;
                continue;
            }
            Tok::Ident(n) if n == "Regex" && i > 0 => {
                let end = match &tokens[i + 1].tok {
                    Tok::Lt if !tokens[i + 1].space_before => close_angle(&tokens, i + 1),
                    _ => i,
                };
                let opens = tokens.get(end + 1).is_some_and(|t| t.tok == Tok::LBrace && !t.newline_before);
                // (Not `var regex: Regex<Substring> { ... }` or `-> Regex<...> {`.)
                if opens && !matches!(tokens[i - 1].tok, Tok::Colon | Tok::Arrow | Tok::Dot) {
                    let mut name = t.clone();
                    name.tok = Tok::Ident("__RegexOf".into());
                    out.push(name);
                    i = end + 1;
                    continue;
                }
            }
            _ => {}
        }
        out.push(t.clone());
        i += 1;
    }
    out
}

/// Replaces the literals in `tokens`.
pub fn expand(tokens: Vec<Token>) -> Result<Vec<Token>> {
    let tokens = if imports_builder(&tokens) { builder_calls(tokens) } else { tokens };
    let mut out = Vec::with_capacity(tokens.len());
    for mut t in tokens {
        match &mut t.tok {
            Tok::Regex(pattern, lines) => {
                let mut all = expression(pattern, *lines, t.span)?;
                (all[0].newline_before, all[0].space_before) = (t.newline_before, t.space_before);
                out.append(&mut all);
                continue;
            }
            Tok::Str(parts) => {
                for p in parts {
                    if let StrPart::Interp(inner) = p {
                        *inner = expand(std::mem::take(inner))?;
                    }
                }
            }
            _ => {}
        }
        out.push(t);
    }
    Ok(out)
}
