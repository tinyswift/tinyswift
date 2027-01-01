//! Operators that the program declares: `infix operator +++ : MyGroup`.
//!
//! The lexer has to know them, for `+++` is three tokens otherwise, so it
//! looks for their declarations first (`Declared::scan`). `resolve` then
//! reads the declarations and drops them. An operator is a function of that
//! name; a unary one is named `prefix -` or `postfix ++`, which no other
//! function can be.

use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{Tok, Token};
use std::collections::{HashMap, HashSet};

#[derive(Clone, Copy, Debug, PartialEq, Eq, Hash)]
pub enum Fix {
    Prefix,
    Infix,
    Postfix,
}

impl Fix {
    fn by_word(t: &Token) -> Option<Fix> {
        match &t.tok {
            Tok::Ident(w) if w == "prefix" => Some(Fix::Prefix),
            Tok::Ident(w) if w == "infix" => Some(Fix::Infix),
            Tok::Ident(w) if w == "postfix" => Some(Fix::Postfix),
            _ => None,
        }
    }

    /// The name of the function for the operator `op`.
    pub fn function(self, op: &str) -> String {
        match self {
            Fix::Prefix => format!("prefix {op}"),
            Fix::Infix => op.to_string(),
            Fix::Postfix => format!("postfix {op}"),
        }
    }
}

/// Punctuation that functions cannot be named after.
const RESERVED: [&str; 4] = ["=", "->", ".", "?"];

/// Whether `name` is an operator's function.
pub fn is_operator(name: &str) -> bool {
    let op = name.strip_prefix("prefix ").or_else(|| name.strip_prefix("postfix ")).unwrap_or(name);
    !op.is_empty() && op.chars().all(is_operator_char)
}

pub fn is_operator_char(c: char) -> bool {
    matches!(c, '/' | '=' | '-' | '+' | '!' | '*' | '%' | '<' | '>' | '&' | '|' | '^' | '~' | '?' | '.')
        || matches!(c as u32,
            0xA1..=0xA7 | 0xA9 | 0xAB | 0xAC | 0xAE | 0xB0 | 0xB1 | 0xB6 | 0xBB | 0xBF | 0xD7 | 0xF7
            | 0x2016 | 0x2017 | 0x2020..=0x2027 | 0x2030..=0x203E | 0x2041..=0x2053 | 0x2055..=0x205E
            | 0x2190..=0x23FF | 0x2500..=0x2775 | 0x2794..=0x2BFF | 0x2E00..=0x2E7F | 0x3001..=0x3003
            | 0x3008..=0x3020 | 0x3030)
}

/// The operator that `text` starts with.
pub fn run(text: &str) -> &str {
    let dots = text.starts_with('.');
    let mut end = 0;
    for (i, c) in text.char_indices() {
        let comment = text[i..].starts_with("//") || text[i..].starts_with("/*");
        if !is_operator_char(c) || c == '.' && !dots || comment {
            break;
        }
        end = i + c.len_utf8();
    }
    &text[..end]
}

/// The operators that have tokens of their own, or mean something else.
const INFIX: [&str; 43] = [
    "+", "-", "*", "/", "%", "==", "!=", "<", ">", "<=", ">=", "&&", "||", "??", "..<", "...", "&", "|", "^", "<<",
    ">>", "&+", "&-", "&*", "&<<", "&>>", "===", "!==", "+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "<<=", ">>=",
    "&+=", "&-=", "&*=", "=", "->",
];
const PREFIX: [&str; 8] = ["+", "-", "!", "~", "&", "..<", "...", "."];
const POSTFIX: [&str; 4] = ["!", "?", "...", "."];

/// Operators that Swift's library declares, and their groups: of patterns,
/// and of the vectors and masks in `simd.swift`. (`.!` stands before.)
const LIBRARY: [(&str, usize); 14] = [
    ("~=", 4),
    (".<", 4),
    (".<=", 4),
    (".>", 4),
    (".>=", 4),
    (".==", 4),
    (".!=", 4),
    (".&", 9),
    (".|", 8),
    (".^", 8),
    (".&=", 0),
    (".|=", 0),
    (".^=", 0),
    (".!", DEFAULT),
];

/// The operators that the lexer does not know by itself.
#[derive(Clone, Default)]
pub struct Declared {
    all: HashSet<(Fix, String)>,
}

impl Declared {
    /// Looks for `infix operator +++` and the like in `text`.
    pub fn scan(text: &str) -> Declared {
        let mut all = HashSet::new();
        let bytes = text.as_bytes();
        let dotted = bytes.windows(3).any(|w| w[0] != b'.' && w[1] == b'.' && b"<>=!&|^".contains(&w[2]));
        for (op, _) in LIBRARY {
            if if op == "~=" { text.contains(op) } else { dotted } {
                all.insert((if op == ".!" { Fix::Prefix } else { Fix::Infix }, op.to_string()));
            }
        }
        for (at, word) in text.match_indices("operator") {
            let before = text[..at].trim_end_matches([' ', '\t']);
            let fix = [("prefix", Fix::Prefix), ("infix", Fix::Infix), ("postfix", Fix::Postfix)]
                .into_iter()
                .find(|(w, _)| before.ends_with(w) && before.len() < at);
            let Some((_, fix)) = fix else { continue };
            let op = run(text[at + word.len()..].trim_start_matches([' ', '\t']));
            let known: &[&str] = match fix {
                Fix::Prefix => &PREFIX,
                Fix::Infix => &INFIX,
                Fix::Postfix => &POSTFIX,
            };
            if !op.is_empty() && !known.contains(&op) {
                all.insert((fix, op.to_string()));
            }
        }
        Declared { all }
    }

    /// The operator at `pos` in `text`, if it is a declared one.
    pub fn at(&self, text: &str, pos: usize) -> Option<(Fix, String)> {
        let op = run(&text[pos..]);
        if self.all.is_empty() || op.is_empty() {
            return None;
        }
        let before = text[..pos].chars().next_back();
        let left = !before.is_none_or(|c| c.is_whitespace() || "([{,;:".contains(c)) && !text[..pos].ends_with("*/");
        let rest = &text[pos + op.len()..];
        let right = match rest.chars().next() {
            Some('.') => !left,
            Some('/') => false,
            c => !c.is_none_or(|c| c.is_whitespace() || ")]},;:".contains(c)),
        };
        let fix = match (left, right) {
            (true, false) => Fix::Postfix,
            (false, true) => Fix::Prefix,
            _ => Fix::Infix,
        };
        let is = |fix: Fix| self.all.contains(&(fix, op.to_string()));
        // `map(√)`: the operator as a function.
        let value = !left && !right && !is(fix) && rest.trim_start().starts_with([')', ',', ']']);
        let fix = if !value {
            fix
        } else if is(Fix::Prefix) {
            Fix::Prefix
        } else {
            Fix::Postfix
        };
        is(fix).then(|| (fix, op.to_string()))
    }
}

/// The operator that a declaration names at `pos`. In `func +<T>(...)` the
/// `<` starts the generic parameters.
pub fn declared_name(text: &str, pos: usize) -> &str {
    let op = run(&text[pos..]);
    let after = text[pos + op.len()..].chars().next();
    match op.strip_suffix('<') {
        Some(name) if !name.is_empty() && after.is_some_and(|c| c.is_alphabetic() || c == '_') => name,
        _ => op,
    }
}

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Assoc {
    Left,
    Right,
    None,
}

#[derive(Clone, Debug)]
pub struct Group {
    pub name: String,
    pub assoc: Assoc,
    /// Its place among the groups: it binds tighter than those below. Two
    /// groups may be unrelated, whatever their numbers.
    pub level: u32,
    /// The groups it binds tighter than.
    above: HashSet<usize>,
}

/// How far apart Swift's own groups are, which leaves room between them.
pub const STEP: u32 = 1 << 16;

const STANDARD: [(&str, Assoc); 11] = [
    ("AssignmentPrecedence", Assoc::Right),
    ("TernaryPrecedence", Assoc::Right),
    ("LogicalDisjunctionPrecedence", Assoc::Left),
    ("LogicalConjunctionPrecedence", Assoc::Left),
    ("ComparisonPrecedence", Assoc::None),
    ("NilCoalescingPrecedence", Assoc::Right),
    ("CastingPrecedence", Assoc::None),
    ("RangeFormationPrecedence", Assoc::None),
    ("AdditionPrecedence", Assoc::Left),
    ("MultiplicationPrecedence", Assoc::Left),
    ("BitwiseShiftPrecedence", Assoc::None),
];

/// The group of operators declared without one.
const DEFAULT: usize = STANDARD.len();

/// The precedence groups, and which one each declared operator is in.
pub struct Table {
    pub groups: Vec<Group>,
    operators: HashMap<String, usize>,
}

impl Default for Table {
    fn default() -> Table {
        let mut groups: Vec<Group> = STANDARD
            .iter()
            .enumerate()
            .map(|(i, (name, assoc))| Group {
                name: name.to_string(),
                assoc: *assoc,
                level: (i as u32 + 1) * STEP,
                above: (0..i).collect(),
            })
            .collect();
        groups.push(Group {
            name: "DefaultPrecedence".into(),
            assoc: Assoc::None,
            level: 2 * STEP + STEP / 2,
            above: HashSet::from([0, 1]),
        });
        Table { groups, operators: LIBRARY.iter().map(|(op, group)| (op.to_string(), *group)).collect() }
    }
}

/// An operator's declaration, with the name of its group.
type Found = (Fix, String, Span, Option<(String, Span)>);

struct GroupDecl {
    name: String,
    at: Span,
    assoc: Assoc,
    higher: Vec<(String, Span)>,
    lower: Vec<(String, Span)>,
}

impl Table {
    pub fn group(&self, op: &str) -> usize {
        self.operators.get(op).copied().unwrap_or(DEFAULT)
    }

    /// Swift's own group at `level`.
    pub fn standard(level: u32) -> usize {
        (level / STEP) as usize - 1
    }

    /// Whether `a` and `b`, two different groups, can stand side by side.
    pub fn related(&self, a: usize, b: usize) -> bool {
        self.groups[a].above.contains(&b) || self.groups[b].above.contains(&a)
    }

    fn named(&self, name: &str, at: Span) -> Result<usize> {
        let found = self.groups.iter().position(|g| g.name == name);
        found.ok_or_else(|| Diagnostic::error(at, format!("unknown precedence group '{name}'")))
    }

    fn add(&mut self, decls: Vec<GroupDecl>) -> Result<()> {
        // Groups may be declared after those that name them.
        let mut left = decls;
        while !left.is_empty() {
            let known: HashSet<String> = self.groups.iter().map(|g| g.name.clone()).collect();
            let (ready, waiting): (Vec<_>, Vec<_>) =
                left.into_iter().partition(|d| d.higher.iter().chain(&d.lower).all(|(n, _)| known.contains(n)));
            if ready.is_empty() {
                let own: Vec<&str> = waiting.iter().map(|d| d.name.as_str()).collect();
                for d in &waiting {
                    for (n, at) in d.higher.iter().chain(&d.lower) {
                        if !own.contains(&n.as_str()) {
                            self.named(n, *at)?;
                        }
                    }
                }
                return Err(Diagnostic::error(waiting[0].at, "cycle in 'higherThan' relation"));
            }
            for d in ready {
                if self.groups.iter().any(|g| g.name == d.name) {
                    return Err(Diagnostic::error(d.at, "precedence group redeclared"));
                }
                self.insert(d)?;
            }
            left = waiting;
        }
        Ok(())
    }

    fn insert(&mut self, d: GroupDecl) -> Result<()> {
        let mut above = HashSet::new();
        for (n, at) in &d.higher {
            let g = self.named(n, *at)?;
            above.insert(g);
            above.extend(self.groups[g].above.iter().copied());
        }
        let mut below = HashSet::new();
        for (n, at) in &d.lower {
            let g = self.named(n, *at)?;
            below.insert(g);
            below.extend((0..self.groups.len()).filter(|i| self.groups[*i].above.contains(&g)));
        }
        let own = self.groups.len();
        for b in &below {
            let all: Vec<usize> = above.iter().copied().chain([own]).collect();
            self.groups[*b].above.extend(all);
        }
        let from = above.iter().map(|g| self.groups[*g].level).max().unwrap_or(0);
        let limit = below.iter().map(|g| self.groups[*g].level).min().unwrap_or(u32::MAX);
        let next = self.groups.iter().map(|g| g.level).filter(|l| *l > from).min();
        let to = limit.min(next.unwrap_or(from + 2 * STEP));
        // A group without relations leaves room for groups above it.
        let level = if from == 0 { limit.min(u32::MAX / 2) - 1 } else { from + (to.max(from) - from) / 2 };
        self.groups.push(Group { name: d.name, assoc: d.assoc, level, above });
        Ok(())
    }
}

/// Reads and drops the declarations of operators and precedence groups, and
/// turns `prefix func -` into a function of its own name.
pub fn resolve(tokens: Vec<Token>) -> Result<(Vec<Token>, Table)> {
    let mut table = Table::default();
    let word = |i: usize| match tokens.get(i).map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n.as_str(),
        _ => "",
    };
    let named = |t: &Token| matches!(t.tok, Tok::Custom(..));
    let modifies =
        |i: usize| Fix::by_word(&tokens[i]).is_some() && tokens.get(i + 1).is_some_and(|t| t.tok == Tok::Func);
    if !tokens.iter().enumerate().any(|(i, t)| named(t) || word(i) == "precedencegroup" || modifies(i)) {
        return Ok((tokens, table));
    }
    let tok = |i: usize| tokens.get(i).map(|t| &t.tok);
    let error = |i: usize, m: String| Err(Diagnostic::error(tokens[i.min(tokens.len() - 1)].span, m));
    let mut groups = Vec::new();
    // The operators, each with where its group's name is.
    let mut found: Vec<Found> = Vec::new();
    let mut out: Vec<Token> = Vec::with_capacity(tokens.len());
    let mut fix = None;
    let mut newline = false;
    let mut depth = 0usize;
    let mut i = 0;
    while i < tokens.len() {
        let t = &tokens[i];
        match &t.tok {
            Tok::LBrace => depth += 1,
            Tok::RBrace => depth = depth.saturating_sub(1),
            Tok::Eof => depth = 0,
            _ => {}
        }
        let bare = i == 0 || Fix::by_word(&tokens[i - 1]).is_none();
        if word(i) == "operator" && matches!(tok(i + 1), Some(Tok::Custom(..))) && bare {
            return error(i, "operator must be declared as 'prefix', 'postfix', or 'infix'".into());
        }
        if Fix::by_word(t).is_some()
            && word(i + 1) == "operator"
            && !matches!(tok(i + 2), Some(Tok::Custom(..)))
            && !tokens[i + 1].newline_before
            && tokens.get(i + 2).is_some_and(|t| t.newline_before || t.tok == Tok::Eof)
        {
            return error(i + 1, "expected operator name in operator declaration".into());
        }
        if let Some(f) = Fix::by_word(t)
            && word(i + 1) == "operator"
            && let Some(Tok::Custom(_, op)) = tok(i + 2)
        {
            let taken = match f {
                Fix::Prefix => matches!(op.as_str(), "&" | "<" | "?"),
                Fix::Infix => matches!(op.as_str(), "=" | "->" | "?"),
                Fix::Postfix => matches!(op.as_str(), "!" | ">" | "?"),
            };
            let named = f.function("");
            let named = if named.is_empty() { "infix" } else { named.trim_end() };
            if taken {
                return error(i + 2, format!("cannot declare a custom '{named}' '{op}' operator"));
            }
            if f == Fix::Postfix && op.starts_with(['?', '!']) {
                let text = "postfix operator names starting with '?' or '!' are disallowed to avoid collisions with built-in unwrapping operators";
                return error(i + 2, text.into());
            }
            if depth > 0 {
                return error(i, "'operator' may only be declared at file scope".into());
            }
            let mut end = i + 3;
            let mut group = None;
            if tok(end) == Some(&Tok::Colon) {
                if word(end + 1).is_empty() {
                    return error(end, "expected precedence group name after ':' in operator declaration".into());
                }
                if f != Fix::Infix {
                    return error(end, "only infix operators may declare a precedence".into());
                }
                group = Some((word(end + 1).to_string(), tokens[end + 1].span));
                end += 2;
            }
            if tok(end) == Some(&Tok::LBrace) && !tokens[end].newline_before {
                return error(end, "operator should no longer be declared with body".into());
            }
            if found.iter().any(|(g, o, ..)| *g == f && o == op) {
                return error(i, "operator redeclared".into());
            }
            found.push((f, op.clone(), t.span, group));
            newline |= t.newline_before;
            i = end;
            continue;
        }
        if word(i) == "precedencegroup" && !word(i + 1).is_empty() {
            let end = group_decl(&tokens, i, &mut groups)?;
            newline |= t.newline_before;
            i = end;
            continue;
        }
        if let Some(f) = Fix::by_word(t)
            && tokens[i + 1..]
                .iter()
                .take(8)
                .find(|t| !matches!(&t.tok, Tok::Ident(n) if !n.starts_with('@')) && t.tok != Tok::Mutating)
                .is_some_and(|t| t.tok == Tok::Func && !t.newline_before)
        {
            if let Some(old) = fix.replace(f) {
                let name = |f: Fix| (["prefix", "infix", "postfix"])[f as usize];
                return error(i, format!("'{}' contradicts previous modifier '{}'", name(f), name(old)));
            }
            if f == Fix::Infix {
                let text = "'infix' modifier is not required or allowed on func declarations";
                return error(i, text.into());
            }
            newline |= t.newline_before;
            i += 1;
            continue;
        }
        let mut t = t.clone();
        t.newline_before |= newline;
        newline = false;
        if t.tok == Tok::Func {
            let f = fix.take();
            if let Some(name) = tokens.get(i + 1) {
                match (&name.tok, f) {
                    (Tok::Custom(_, op), _) => {
                        out.push(t);
                        let tok = Tok::Custom(f.unwrap_or(Fix::Infix), op.clone());
                        out.push(Token { tok, ..name.clone() });
                        i += 2;
                        continue;
                    }
                    (_, Some(f)) => {
                        let word = Fix::function(f, "");
                        let text = format!("'{}' requires a function with an operator identifier", word.trim_end());
                        return Err(Diagnostic::error(name.span, text));
                    }
                    _ => {}
                }
            }
        }
        out.push(t);
        i += 1;
    }
    table.add(groups)?;
    for (f, op, _, group) in &found {
        if *f == Fix::Infix {
            let group = match group {
                Some((name, at)) => table.named(name, *at)?,
                None => DEFAULT,
            };
            table.operators.insert(op.clone(), group);
        }
    }
    check(&out, &found)?;
    Ok((out, table))
}

/// Every operator function implements a declared operator.
fn check(tokens: &[Token], found: &[Found]) -> Result<()> {
    for (i, t) in tokens.iter().enumerate() {
        let Tok::Custom(fix, op) = &t.tok else { continue };
        if i == 0 || tokens[i - 1].tok != Tok::Func {
            continue;
        }
        if RESERVED.contains(&op.as_str()) {
            return Err(Diagnostic::error(t.span, "expected identifier in function declaration"));
        }
        let known = |f: Fix| {
            let own: &[&str] = match f {
                Fix::Prefix => &PREFIX,
                Fix::Infix => &INFIX,
                Fix::Postfix => &POSTFIX,
            };
            own.contains(&op.as_str())
                || LIBRARY.iter().any(|(n, _)| n == op) && (f == Fix::Prefix) == (op == ".!")
                || found.iter().any(|(g, o, ..)| *g == f && o == op)
        };
        if known(*fix) {
            continue;
        }
        let text = if *fix == Fix::Infix && (known(Fix::Prefix) || known(Fix::Postfix)) {
            "unary operator implementation must have a 'prefix' or 'postfix' modifier"
        } else {
            "operator implementation without matching operator declaration"
        };
        return Err(Diagnostic::error(t.span, text));
    }
    Ok(())
}

/// The precedence group declared at `i`; returns where its declaration ends.
fn group_decl(tokens: &[Token], i: usize, out: &mut Vec<GroupDecl>) -> Result<usize> {
    let word = |i: usize| match tokens.get(i).map(|t| &t.tok) {
        Some(Tok::Ident(n)) => n.as_str(),
        _ => "",
    };
    let is = |i: usize, tok: &Tok| tokens.get(i).is_some_and(|t| t.tok == *tok);
    let error = |i: usize, m: String| Err(Diagnostic::error(tokens[i.min(tokens.len() - 1)].span, m));
    let mut d = GroupDecl {
        name: word(i + 1).to_string(),
        at: tokens[i + 1].span,
        assoc: Assoc::None,
        higher: Vec::new(),
        lower: Vec::new(),
    };
    if !is(i + 2, &Tok::LBrace) {
        return error(i + 2, "expected '{' after name of precedence group".into());
    }
    let mut at = i + 3;
    let mut seen = HashSet::new();
    while !is(at, &Tok::RBrace) {
        if is(at, &Tok::Semi) {
            at += 1;
            continue;
        }
        let key = word(at).to_string();
        if key.is_empty() {
            return error(at, "expected operator attribute identifier in precedence group body".into());
        }
        if !matches!(key.as_str(), "associativity" | "assignment" | "higherThan" | "lowerThan") {
            return error(at, format!("'{key}' is not a valid precedence group attribute"));
        }
        if !seen.insert(key.clone()) {
            return error(at, format!("'{key}' attribute for precedence group declared multiple times"));
        }
        if !is(at + 1, &Tok::Colon) {
            return error(at + 1, "expected colon after attribute name in precedence group".into());
        }
        at += 2;
        match key.as_str() {
            "associativity" => {
                d.assoc = match word(at) {
                    "left" => Assoc::Left,
                    "right" => Assoc::Right,
                    "none" => Assoc::None,
                    _ => return error(at, "expected 'none', 'left', or 'right' after 'associativity'".into()),
                };
                at += 1;
            }
            "assignment" => {
                if !is(at, &Tok::True) && !is(at, &Tok::False) {
                    return error(at, "expected 'true' or 'false' after 'assignment'".into());
                }
                at += 1;
            }
            _ => loop {
                if word(at).is_empty() {
                    return error(at, format!("expected name of related precedence group after '{key}'"));
                }
                let list = if key == "higherThan" { &mut d.higher } else { &mut d.lower };
                list.push((word(at).to_string(), tokens[at].span));
                at += 1;
                if !is(at, &Tok::Comma) {
                    break;
                }
                at += 1;
            },
        }
    }
    out.push(d);
    Ok(at + 1)
}
