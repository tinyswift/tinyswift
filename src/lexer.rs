//! Lexer: turns source text into tokens.

use crate::ast::BinOp;
use crate::diag::{Diagnostic, Result, SourceFile, Span};

#[derive(Clone, Debug, PartialEq)]
pub enum StrPart {
    Lit(String),
    /// An interpolated expression `\( ... )`: its tokens, already lexed.
    Interp(Vec<Token>),
}

#[derive(Clone, Debug, PartialEq)]
pub enum Tok {
    Ident(String),
    Int(i128),
    Float(f64),
    Str(Vec<StrPart>),
    // keywords
    Func,
    Let,
    Var,
    If,
    Else,
    While,
    For,
    In,
    Return,
    Break,
    Continue,
    True,
    False,
    Underscore,
    Struct,
    SelfKw,
    Mutating,
    Guard,
    Repeat,
    Init,
    Enum,
    Case,
    Switch,
    Default,
    Where,
    Nil,
    // punctuation
    Dot,
    LParen,
    RParen,
    LBrace,
    RBrace,
    LBracket,
    RBracket,
    Comma,
    Colon,
    Semi,
    Arrow,
    Assign,
    // operators
    Plus,
    Minus,
    Star,
    Slash,
    Percent,
    PlusEq,
    MinusEq,
    StarEq,
    SlashEq,
    PercentEq,
    EqEq,
    NotEq,
    Lt,
    Le,
    Gt,
    Ge,
    AndAnd,
    Amp,
    OrOr,
    Bang,
    Question,
    QuestionQuestion,
    /// Bitwise, shift and wrapping operators.
    Op(BinOp),
    /// Their compound assignments (`&=`, `<<=`, `&+=`, ...).
    OpEq(BinOp),
    Tilde,
    HalfOpen, // ..<
    Closed,   // ...
    Eof,
}

impl Tok {
    pub fn describe(&self) -> String {
        match self {
            Tok::Ident(n) => format!("identifier '{n}'"),
            Tok::Int(v) => format!("integer literal '{v}'"),
            Tok::Float(v) => format!("floating-point literal '{v}'"),
            Tok::Str(_) => "string literal".into(),
            Tok::Eof => "end of file".into(),
            other => format!("'{}'", other.spelling()),
        }
    }

    pub fn spelling(&self) -> &'static str {
        match self {
            Tok::Func => "func",
            Tok::Let => "let",
            Tok::Var => "var",
            Tok::If => "if",
            Tok::Else => "else",
            Tok::While => "while",
            Tok::For => "for",
            Tok::In => "in",
            Tok::Return => "return",
            Tok::Break => "break",
            Tok::Continue => "continue",
            Tok::True => "true",
            Tok::False => "false",
            Tok::Underscore => "_",
            Tok::Struct => "struct",
            Tok::SelfKw => "self",
            Tok::Mutating => "mutating",
            Tok::Guard => "guard",
            Tok::Repeat => "repeat",
            Tok::Init => "init",
            Tok::Enum => "enum",
            Tok::Case => "case",
            Tok::Switch => "switch",
            Tok::Default => "default",
            Tok::Where => "where",
            Tok::Nil => "nil",
            Tok::Dot => ".",
            Tok::LParen => "(",
            Tok::RParen => ")",
            Tok::LBrace => "{",
            Tok::RBrace => "}",
            Tok::LBracket => "[",
            Tok::RBracket => "]",
            Tok::Comma => ",",
            Tok::Colon => ":",
            Tok::Semi => ";",
            Tok::Arrow => "->",
            Tok::Assign => "=",
            Tok::Plus => "+",
            Tok::Minus => "-",
            Tok::Star => "*",
            Tok::Slash => "/",
            Tok::Percent => "%",
            Tok::PlusEq => "+=",
            Tok::MinusEq => "-=",
            Tok::StarEq => "*=",
            Tok::SlashEq => "/=",
            Tok::PercentEq => "%=",
            Tok::EqEq => "==",
            Tok::NotEq => "!=",
            Tok::Lt => "<",
            Tok::Le => "<=",
            Tok::Gt => ">",
            Tok::Ge => ">=",
            Tok::Amp => "&",
            Tok::AndAnd => "&&",
            Tok::OrOr => "||",
            Tok::Bang => "!",
            Tok::Question => "?",
            Tok::QuestionQuestion => "??",
            Tok::Op(op) => op.symbol(),
            Tok::OpEq(op) => match op {
                BinOp::BitAnd => "&=",
                BinOp::BitOr => "|=",
                BinOp::BitXor => "^=",
                BinOp::Shl => "<<=",
                BinOp::Shr => ">>=",
                BinOp::WAdd => "&+=",
                BinOp::WSub => "&-=",
                BinOp::WMul => "&*=",
                BinOp::MShl => "&<<=",
                BinOp::MShr => "&>>=",
                _ => unreachable!(),
            },
            Tok::Tilde => "~",
            Tok::HalfOpen => "..<",
            Tok::Closed => "...",
            Tok::Ident(_) | Tok::Int(_) | Tok::Float(_) | Tok::Str(_) | Tok::Eof => "",
        }
    }
}

#[derive(Clone, Debug, PartialEq)]
pub struct Token {
    pub tok: Tok,
    pub span: Span,
    /// True if a newline appears between the previous token and this one.
    pub newline_before: bool,
    /// True if whitespace or a comment appears right before this token
    /// (distinguishes postfix `x!` / `x?` from binary and ternary uses).
    pub space_before: bool,
}

pub fn lex(src: &str) -> Result<Vec<Token>> {
    Lexer { src: src.as_bytes(), text: src, pos: 0, base: 0 }.run()
}

/// The tokens of a module's files, one file after the other, each ending
/// with `Tok::Eof`.
pub fn lex_files(file: &SourceFile) -> Result<Vec<Token>> {
    let mut out = Vec::new();
    for i in 0..file.file_count() {
        let base = file.file_start(i);
        let text = &file.text[base..file.file_end(i)];
        out.append(&mut Lexer { src: text.as_bytes(), text, pos: 0, base }.run()?);
    }
    Ok(out)
}

struct Lexer<'a> {
    src: &'a [u8],
    text: &'a str,
    pos: usize,
    /// Offset of `text` within the original file (for interpolations).
    base: usize,
}

impl<'a> Lexer<'a> {
    fn peek(&self) -> u8 {
        self.src.get(self.pos).copied().unwrap_or(0)
    }

    fn peek_at(&self, n: usize) -> u8 {
        self.src.get(self.pos + n).copied().unwrap_or(0)
    }

    fn span(&self, start: usize) -> Span {
        Span::new(self.base + start, self.base + self.pos)
    }

    fn err(&self, start: usize, msg: impl Into<String>) -> Diagnostic {
        Diagnostic::error(Span::new(self.base + start, self.base + self.pos.max(start + 1)), msg)
    }

    /// Skips whitespace and comments; returns whether a newline was seen.
    fn skip_trivia(&mut self) -> Result<bool> {
        let mut newline = false;
        loop {
            match self.peek() {
                b'\n' => {
                    newline = true;
                    self.pos += 1;
                }
                b' ' | b'\t' | b'\r' => self.pos += 1,
                b'/' if self.peek_at(1) == b'/' => {
                    while self.pos < self.src.len() && self.peek() != b'\n' {
                        self.pos += 1;
                    }
                }
                b'/' if self.peek_at(1) == b'*' => {
                    // Swift block comments nest.
                    let start = self.pos;
                    self.pos += 2;
                    let mut depth = 1;
                    while depth > 0 {
                        if self.pos >= self.src.len() {
                            return Err(self.err(start, "unterminated '/*' comment"));
                        }
                        if self.peek() == b'/' && self.peek_at(1) == b'*' {
                            depth += 1;
                            self.pos += 2;
                        } else if self.peek() == b'*' && self.peek_at(1) == b'/' {
                            depth -= 1;
                            self.pos += 2;
                        } else {
                            if self.peek() == b'\n' {
                                newline = true;
                            }
                            self.pos += 1;
                        }
                    }
                }
                _ => return Ok(newline),
            }
        }
    }

    fn run(mut self) -> Result<Vec<Token>> {
        let mut out = Vec::new();
        loop {
            let before = self.pos;
            let newline_before = self.skip_trivia()? || out.is_empty();
            let space_before = self.pos != before || out.is_empty();
            let start = self.pos;
            if self.pos >= self.src.len() {
                out.push(Token { tok: Tok::Eof, span: self.span(start), newline_before: true, space_before: true });
                return Ok(out);
            }
            let after_dot = matches!(out.last(), Some(Token { tok: Tok::Dot, .. }));
            let tok = if after_dot && self.peek().is_ascii_digit() {
                self.tuple_index(start)?
            } else {
                self.next_tok(start)?
            };
            out.push(Token { tok, span: self.span(start), newline_before, space_before });
        }
    }

    fn next_tok(&mut self, start: usize) -> Result<Tok> {
        let c = self.peek();
        if c.is_ascii_alphabetic() || c == b'_' || c >= 0x80 {
            return Ok(self.ident());
        }
        // `$0`: an implicit closure parameter; `@escaping`: an attribute;
        // `#expect`: a macro.
        if (c == b'$' && self.src.get(self.pos + 1).is_some_and(u8::is_ascii_digit))
            || (c == b'@' && self.src.get(self.pos + 1).is_some_and(|c| c.is_ascii_alphabetic() || *c == b'_'))
            || (c == b'#' && self.src.get(self.pos + 1).is_some_and(u8::is_ascii_alphabetic))
        {
            self.pos += 1;
            while self.peek().is_ascii_alphanumeric() || self.peek() == b'_' {
                self.pos += 1;
            }
            return Ok(Tok::Ident(self.text[start..self.pos].to_string()));
        }
        if c == b'`' {
            // Escaped identifier: `func`
            self.pos += 1;
            let s = self.pos;
            while self.pos < self.src.len() && self.peek() != b'`' && self.peek() != b'\n' {
                self.pos += 1;
            }
            if self.peek() != b'`' || self.pos == s {
                return Err(self.err(start, "malformed escaped identifier"));
            }
            let name = self.text[s..self.pos].to_string();
            self.pos += 1;
            return Ok(Tok::Ident(name));
        }
        if c.is_ascii_digit() {
            return self.number(start);
        }
        if c == b'"' {
            return self.string(start);
        }
        // Bitwise, shift and wrapping operators, longest first.
        const OPS: [(&str, BinOp); 10] = [
            ("&<<", BinOp::MShl),
            ("&>>", BinOp::MShr),
            ("<<", BinOp::Shl),
            (">>", BinOp::Shr),
            ("&+", BinOp::WAdd),
            ("&-", BinOp::WSub),
            ("&*", BinOp::WMul),
            ("&", BinOp::BitAnd),
            ("|", BinOp::BitOr),
            ("^", BinOp::BitXor),
        ];
        let rest = &self.text.as_bytes()[self.pos..];
        if c == b'~' {
            self.pos += 1;
            return Ok(Tok::Tilde);
        }
        for (text, op) in [("===", BinOp::Identical), ("!==", BinOp::NotIdentical)] {
            if rest.starts_with(text.as_bytes()) {
                self.pos += 3;
                return Ok(Tok::Op(op));
            }
        }
        if !rest.starts_with(b"&&") && !rest.starts_with(b"||") {
            for (text, op) in OPS {
                if rest.starts_with(text.as_bytes()) {
                    self.pos += text.len();
                    if self.peek() == b'=' {
                        self.pos += 1;
                        return Ok(Tok::OpEq(op));
                    }
                    return Ok(Tok::Op(op));
                }
            }
        }
        let three = [c, self.peek_at(1), self.peek_at(2)];
        let (tok, len) = match three {
            [b'.', b'.', b'<'] => (Tok::HalfOpen, 3),
            [b'.', b'.', b'.'] => (Tok::Closed, 3),
            [b'-', b'>', _] => (Tok::Arrow, 2),
            [b'+', b'=', _] => (Tok::PlusEq, 2),
            [b'-', b'=', _] => (Tok::MinusEq, 2),
            [b'*', b'=', _] => (Tok::StarEq, 2),
            [b'/', b'=', _] => (Tok::SlashEq, 2),
            [b'%', b'=', _] => (Tok::PercentEq, 2),
            [b'=', b'=', _] => (Tok::EqEq, 2),
            [b'!', b'=', _] => (Tok::NotEq, 2),
            [b'<', b'=', _] => (Tok::Le, 2),
            [b'>', b'=', _] => (Tok::Ge, 2),
            [b'&', b'&', _] => (Tok::AndAnd, 2),
            [b'&', ..] => (Tok::Amp, 1),
            [b'?', b'?', _] => (Tok::QuestionQuestion, 2),
            [b'?', ..] => (Tok::Question, 1),
            [b'|', b'|', _] => (Tok::OrOr, 2),
            [b'.', ..] => (Tok::Dot, 1),
            [b'(', ..] => (Tok::LParen, 1),
            [b')', ..] => (Tok::RParen, 1),
            [b'{', ..] => (Tok::LBrace, 1),
            [b'}', ..] => (Tok::RBrace, 1),
            [b'[', ..] => (Tok::LBracket, 1),
            [b']', ..] => (Tok::RBracket, 1),
            [b',', ..] => (Tok::Comma, 1),
            [b':', ..] => (Tok::Colon, 1),
            [b';', ..] => (Tok::Semi, 1),
            [b'=', ..] => (Tok::Assign, 1),
            [b'+', ..] => (Tok::Plus, 1),
            [b'-', ..] => (Tok::Minus, 1),
            [b'*', ..] => (Tok::Star, 1),
            [b'/', ..] => (Tok::Slash, 1),
            [b'%', ..] => (Tok::Percent, 1),
            [b'<', ..] => (Tok::Lt, 1),
            [b'>', ..] => (Tok::Gt, 1),
            [b'!', ..] => (Tok::Bang, 1),
            _ => {
                let ch = self.text[self.pos..].chars().next().unwrap();
                self.pos += ch.len_utf8();
                return Err(self.err(start, format!("unexpected character '{ch}'")));
            }
        };
        self.pos += len;
        Ok(tok)
    }

    /// `t.0`: after a '.', digits are a tuple index, never a fraction.
    fn tuple_index(&mut self, start: usize) -> Result<Tok> {
        while self.peek().is_ascii_digit() {
            self.pos += 1;
        }
        self.text[start..self.pos].parse().map(Tok::Int).map_err(|_| self.err(start, "invalid tuple index"))
    }

    fn ident(&mut self) -> Tok {
        let start = self.pos;
        while self.pos < self.src.len() {
            let c = self.peek();
            if c.is_ascii_alphanumeric() || c == b'_' || c >= 0x80 {
                self.pos += 1;
            } else {
                break;
            }
        }
        match &self.text[start..self.pos] {
            "func" => Tok::Func,
            "let" => Tok::Let,
            "var" => Tok::Var,
            "if" => Tok::If,
            "else" => Tok::Else,
            "while" => Tok::While,
            "for" => Tok::For,
            "in" => Tok::In,
            "return" => Tok::Return,
            "break" => Tok::Break,
            "continue" => Tok::Continue,
            "true" => Tok::True,
            "false" => Tok::False,
            "_" => Tok::Underscore,
            "struct" => Tok::Struct,
            "self" => Tok::SelfKw,
            "mutating" => Tok::Mutating,
            "guard" => Tok::Guard,
            "repeat" => Tok::Repeat,
            "init" => Tok::Init,
            "enum" => Tok::Enum,
            "case" => Tok::Case,
            "switch" => Tok::Switch,
            "default" => Tok::Default,
            "where" => Tok::Where,
            "nil" => Tok::Nil,
            s => Tok::Ident(s.to_string()),
        }
    }

    fn number(&mut self, start: usize) -> Result<Tok> {
        let radix = match (self.peek(), self.peek_at(1)) {
            (b'0', b'x') => 16,
            (b'0', b'o') => 8,
            (b'0', b'b') => 2,
            _ => 10,
        };
        if radix == 16
            && let Some(tok) = self.hex_float(start)?
        {
            return Ok(tok);
        }
        if radix != 10 {
            self.pos += 2;
            let s = self.pos;
            while self.peek().is_ascii_alphanumeric() || self.peek() == b'_' {
                self.pos += 1;
            }
            let digits: String = self.text[s..self.pos].chars().filter(|&c| c != '_').collect();
            return i128::from_str_radix(&digits, radix)
                .ok()
                .filter(|v| *v <= u64::MAX as i128)
                .map(Tok::Int)
                .ok_or_else(|| self.err(start, "invalid integer literal"));
        }
        while self.peek().is_ascii_digit() || self.peek() == b'_' {
            self.pos += 1;
        }
        let mut is_float = false;
        // A '.' followed by a digit is a fraction; `1..<3` is a range.
        if self.peek() == b'.' && self.peek_at(1).is_ascii_digit() {
            is_float = true;
            self.pos += 1;
            while self.peek().is_ascii_digit() || self.peek() == b'_' {
                self.pos += 1;
            }
        }
        if matches!(self.peek(), b'e' | b'E') {
            let save = self.pos;
            self.pos += 1;
            if matches!(self.peek(), b'+' | b'-') {
                self.pos += 1;
            }
            if self.peek().is_ascii_digit() {
                is_float = true;
                while self.peek().is_ascii_digit() {
                    self.pos += 1;
                }
            } else {
                self.pos = save;
            }
        }
        if self.peek().is_ascii_alphabetic() {
            while self.peek().is_ascii_alphanumeric() {
                self.pos += 1;
            }
            return Err(self.err(start, "invalid character in numeric literal"));
        }
        let text: String = self.text[start..self.pos].chars().filter(|&c| c != '_').collect();
        if is_float {
            text.parse().map(Tok::Float).map_err(|_| self.err(start, "invalid floating-point literal"))
        } else {
            text.parse::<i128>()
                .ok()
                .filter(|v| *v <= u64::MAX as i128)
                .map(Tok::Int)
                .ok_or_else(|| self.err(start, "integer literal is too large"))
        }
    }

    /// `0x1.8p3`, `0x1p-53`: a hexadecimal float (which needs the
    /// exponent); `None`, consuming nothing, for anything else.
    fn hex_float(&mut self, start: usize) -> Result<Option<Tok>> {
        let save = self.pos;
        let hex = |c: u8| c.is_ascii_hexdigit() || c == b'_';
        let mut i = save + 2;
        let at = |i: usize| self.src.get(i).copied().unwrap_or(0);
        while hex(at(i)) {
            i += 1;
        }
        let int_end = i;
        let mut frac_end = i;
        if at(i) == b'.' && at(i + 1).is_ascii_hexdigit() {
            let mut j = i + 1;
            while hex(at(j)) {
                j += 1;
            }
            frac_end = j;
        }
        let p = frac_end;
        if !matches!(at(p), b'p' | b'P') || int_end == save + 2 {
            return Ok(None);
        }
        let mut k = p + 1;
        let negative = at(k) == b'-';
        if matches!(at(k), b'+' | b'-') {
            k += 1;
        }
        if !at(k).is_ascii_digit() {
            return Ok(None);
        }
        let exp_start = k;
        while at(k).is_ascii_digit() || at(k) == b'_' {
            k += 1;
        }
        self.pos = k;
        let digits = |a: usize, b: usize| -> String { self.text[a..b].chars().filter(|&c| c != '_').collect() };
        let int_digits = digits(save + 2, int_end);
        let frac_digits = if frac_end > int_end { digits(int_end + 1, frac_end) } else { String::new() };
        let mut mantissa: u128 = 0;
        let mut shift: i64 = 0;
        for c in int_digits.chars().chain(frac_digits.chars()) {
            let d = c.to_digit(16).unwrap() as u128;
            if mantissa >> 120 == 0 {
                mantissa = mantissa * 16 + d;
            } else {
                // Beyond 30 digits: only the exponent grows (the rest is
                // far below a double's precision).
                shift += 4;
            }
        }
        shift -= 4 * frac_digits.len() as i64;
        let exp: i64 = digits(exp_start, k).parse().unwrap_or(i64::MAX / 4);
        let exp = if negative { -exp } else { exp };
        let mut v = mantissa as f64;
        let mut e = exp.saturating_add(shift);
        while e > 0 && v.is_finite() {
            v *= 2.0;
            e -= 1;
        }
        while e < 0 && v != 0.0 {
            v /= 2.0;
            e += 1;
        }
        if self.peek().is_ascii_alphanumeric() {
            return Err(self.err(start, "invalid character in numeric literal"));
        }
        Ok(Some(Tok::Float(v)))
    }

    fn string(&mut self, start: usize) -> Result<Tok> {
        self.pos += 1; // opening quote
        let mut parts = Vec::new();
        let mut cur = String::new();
        loop {
            if self.pos >= self.src.len() || self.peek() == b'\n' {
                return Err(self.err(start, "unterminated string literal"));
            }
            match self.peek() {
                b'"' => {
                    self.pos += 1;
                    break;
                }
                b'\\' => {
                    let esc_start = self.pos;
                    self.pos += 1;
                    let e = self.peek();
                    self.pos += 1;
                    match e {
                        b'n' => cur.push('\n'),
                        b't' => cur.push('\t'),
                        b'r' => cur.push('\r'),
                        b'0' => cur.push('\0'),
                        b'\\' => cur.push('\\'),
                        b'"' => cur.push('"'),
                        b'\'' => cur.push('\''),
                        b'(' => {
                            if !cur.is_empty() {
                                parts.push(StrPart::Lit(std::mem::take(&mut cur)));
                            }
                            let inner_start = self.pos;
                            let inner_end = self.find_interp_end(esc_start)?;
                            let mut sub = Lexer {
                                src: &self.src[..inner_end],
                                text: &self.text[..inner_end],
                                pos: inner_start,
                                base: self.base,
                            };
                            let mut toks = Vec::new();
                            loop {
                                let before = sub.pos;
                                let nl = sub.skip_trivia()?;
                                let sp = sub.pos != before || toks.is_empty();
                                let s = sub.pos;
                                if sub.pos >= inner_end {
                                    toks.push(Token {
                                        tok: Tok::Eof,
                                        span: sub.span(s),
                                        newline_before: true,
                                        space_before: true,
                                    });
                                    break;
                                }
                                let t = sub.next_tok(s)?;
                                toks.push(Token { tok: t, span: sub.span(s), newline_before: nl, space_before: sp });
                            }
                            parts.push(StrPart::Interp(toks));
                            self.pos = inner_end + 1; // skip ')'
                        }
                        b'u' if self.peek() == b'{' => {
                            self.pos += 1;
                            let s = self.pos;
                            while self.peek().is_ascii_hexdigit() {
                                self.pos += 1;
                            }
                            let ch = u32::from_str_radix(&self.text[s..self.pos], 16).ok().and_then(char::from_u32);
                            if self.peek() != b'}' || ch.is_none() {
                                return Err(self.err(esc_start, "invalid unicode scalar escape"));
                            }
                            self.pos += 1;
                            cur.push(ch.unwrap());
                        }
                        _ => {
                            // The whole character after the backslash.
                            self.pos = self.pos.min(self.src.len());
                            while !self.text.is_char_boundary(self.pos) {
                                self.pos += 1;
                            }
                            return Err(self.err(esc_start, "invalid escape sequence in literal"));
                        }
                    }
                }
                _ => {
                    let ch = self.text[self.pos..].chars().next().unwrap();
                    cur.push(ch);
                    self.pos += ch.len_utf8();
                }
            }
        }
        if !cur.is_empty() || parts.is_empty() {
            parts.push(StrPart::Lit(cur));
        }
        Ok(Tok::Str(parts))
    }

    /// Finds the ')' that closes an interpolation, skipping nested parens and strings.
    fn find_interp_end(&self, esc_start: usize) -> Result<usize> {
        let mut depth = 1;
        let mut i = self.pos;
        let mut in_str = false;
        while i < self.src.len() && self.src[i] != b'\n' {
            let c = self.src[i];
            if in_str {
                if c == b'\\' {
                    i += 1;
                } else if c == b'"' {
                    in_str = false;
                }
            } else if c == b'"' {
                in_str = true;
            } else if c == b'(' {
                depth += 1;
            } else if c == b')' {
                depth -= 1;
                if depth == 0 {
                    return Ok(i);
                }
            }
            i += 1;
        }
        Err(self.err(esc_start, "unterminated string interpolation"))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn toks(s: &str) -> Vec<Tok> {
        lex(s).unwrap().into_iter().map(|t| t.tok).collect()
    }

    #[test]
    fn ranges_and_floats() {
        assert_eq!(toks("1..<3"), vec![Tok::Int(1), Tok::HalfOpen, Tok::Int(3), Tok::Eof]);
        assert_eq!(toks("1.5e3"), vec![Tok::Float(1500.0), Tok::Eof]);
        assert_eq!(toks("0xff_ff"), vec![Tok::Int(0xffff), Tok::Eof]);
        assert_eq!(toks("0x1.8p3"), vec![Tok::Float(12.0), Tok::Eof]);
        assert_eq!(toks("0x1p-2"), vec![Tok::Float(0.25), Tok::Eof]);
    }

    #[test]
    fn escaped_non_ascii() {
        let e = lex("\"\\é\"").unwrap_err();
        assert_eq!((e.span.start, e.span.end), (1, 4));
        assert!(lex("\"\\").is_err());
    }

    #[test]
    fn nested_comments() {
        assert_eq!(toks("/* a /* b */ c */ x"), vec![Tok::Ident("x".into()), Tok::Eof]);
    }

    #[test]
    fn interpolation() {
        let t = toks(r#""a\(f(1) + 2)b""#);
        match &t[0] {
            Tok::Str(parts) => {
                assert_eq!(parts.len(), 3);
                assert!(matches!(&parts[1], StrPart::Interp(ts) if ts.len() == 7));
            }
            other => panic!("{other:?}"),
        }
    }
}
