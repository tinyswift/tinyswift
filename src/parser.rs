//! Recursive-descent parser producing the AST.

use crate::ast::*;
use crate::diag::{Diagnostic, Result, Span};
use crate::lexer::{StrPart, Tok, Token};

pub fn parse(tokens: Vec<Token>) -> Result<Program> {
    let mut p = Parser { toks: tokens, pos: 0, loop_depth: 0, switch_depth: 0 };
    p.program()
}

struct Parser {
    toks: Vec<Token>,
    pos: usize,
    loop_depth: usize,
    switch_depth: usize,
}

impl Parser {
    fn peek(&self) -> &Tok {
        &self.toks[self.pos].tok
    }

    fn peek_at(&self, n: usize) -> &Tok {
        let i = (self.pos + n).min(self.toks.len() - 1);
        &self.toks[i].tok
    }

    fn tok(&self) -> &Token {
        &self.toks[self.pos]
    }

    fn span(&self) -> Span {
        self.toks[self.pos].span
    }

    fn prev_span(&self) -> Span {
        self.toks[self.pos.saturating_sub(1)].span
    }

    fn bump(&mut self) -> Token {
        let t = self.toks[self.pos].clone();
        if self.pos < self.toks.len() - 1 {
            self.pos += 1;
        }
        t
    }

    fn eat(&mut self, t: &Tok) -> bool {
        if self.peek() == t {
            self.bump();
            true
        } else {
            false
        }
    }

    fn expect(&mut self, t: &Tok, what: &str) -> Result<Span> {
        if self.peek() == t {
            Ok(self.bump().span)
        } else {
            Err(Diagnostic::error(
                self.span(),
                format!("expected '{}' {}, found {}", t.spelling(), what, self.peek().describe()),
            ))
        }
    }

    fn ident(&mut self, what: &str) -> Result<(String, Span)> {
        match self.peek().clone() {
            Tok::Ident(n) => Ok((n, self.bump().span)),
            other => Err(Diagnostic::error(self.span(), format!("expected {what}, found {}", other.describe()))),
        }
    }

    /// After a statement: require a newline, ';', '}' or end of file.
    fn end_of_stmt(&mut self) -> Result<()> {
        if self.eat(&Tok::Semi) {
            return Ok(());
        }
        let t = self.tok();
        if t.newline_before || matches!(t.tok, Tok::RBrace | Tok::Eof) {
            Ok(())
        } else {
            Err(Diagnostic::error(t.span, "consecutive statements on a line must be separated by ';'"))
        }
    }

    fn program(&mut self) -> Result<Program> {
        let mut items = Vec::new();
        while *self.peek() != Tok::Eof {
            if self.eat(&Tok::Semi) {
                continue;
            }
            if *self.peek() == Tok::Func {
                items.push(Item::Func(self.func(false)?));
                self.end_of_stmt()?;
            } else if *self.peek() == Tok::Mutating {
                return Err(Diagnostic::error(self.span(), "'mutating' is only valid on methods"));
            } else if *self.peek() == Tok::Enum {
                items.push(Item::Enum(self.enum_decl()?));
                self.end_of_stmt()?;
            } else if *self.peek() == Tok::Struct {
                items.push(Item::Struct(self.struct_decl()?));
                self.end_of_stmt()?;
            } else {
                items.push(Item::Stmt(self.stmt()?));
            }
        }
        Ok(Program { items })
    }

    fn type_ref(&mut self) -> Result<TypeRef> {
        let start = self.span();
        let mut t = if self.eat(&Tok::LParen) {
            let mut elems = Vec::new();
            while *self.peek() != Tok::RParen {
                let label = match (self.peek().clone(), self.peek_at(1)) {
                    (Tok::Ident(l), Tok::Colon) => {
                        self.bump();
                        self.bump();
                        Some(l)
                    }
                    _ => None,
                };
                elems.push((label, self.type_ref()?));
                if !self.eat(&Tok::Comma) {
                    break;
                }
            }
            let end = self.expect(&Tok::RParen, "to end tuple type")?;
            match elems.len() {
                0 => TypeRef { kind: TypeRefKind::Name("Void".into()), span: start.to(end) },
                1 if elems[0].0.is_none() => elems.pop().unwrap().1,
                1 => {
                    return Err(Diagnostic::error(
                        start.to(end),
                        "cannot create a single-element tuple with an element label",
                    ));
                }
                _ => TypeRef { kind: TypeRefKind::Tuple(elems), span: start.to(end) },
            }
        } else {
            let (name, span) = self.ident("type name")?;
            TypeRef { kind: TypeRefKind::Name(name), span }
        };
        while *self.peek() == Tok::Question && !self.tok().space_before {
            let end = self.bump().span;
            let span = t.span.to(end);
            t = TypeRef { kind: TypeRefKind::Optional(Box::new(t)), span };
        }
        Ok(t)
    }

    /// A condition list: `let x = y, x > 0`.
    fn conds(&mut self) -> Result<Vec<Cond>> {
        let mut out = Vec::new();
        loop {
            match self.peek() {
                Tok::Let | Tok::Var => {
                    let mutable = self.bump().tok == Tok::Var;
                    let (name, name_span) = self.ident("variable name")?;
                    if *self.peek() == Tok::Colon {
                        return Err(Diagnostic::error(
                            self.span(),
                            "type annotations in conditions are not supported yet",
                        ));
                    }
                    let value = if self.eat(&Tok::Assign) {
                        self.expr()?
                    } else {
                        Expr::new(ExprKind::Name(name.clone()), name_span)
                    };
                    out.push(Cond::Let { mutable, name, name_span, value, ty: Type::Unknown });
                }
                Tok::Case => {
                    return Err(Diagnostic::error(
                        self.span(),
                        "'if case' patterns are not supported yet; use 'switch'",
                    ));
                }
                _ => out.push(Cond::Expr(self.expr()?)),
            }
            if !self.eat(&Tok::Comma) {
                return Ok(out);
            }
        }
    }

    fn enum_decl(&mut self) -> Result<EnumDecl> {
        self.expect(&Tok::Enum, "")?;
        let (name, name_span) = self.ident("enum name")?;
        let raw_type = if self.eat(&Tok::Colon) {
            let t = self.type_ref()?;
            if *self.peek() == Tok::Comma {
                return Err(Diagnostic::error(self.span(), "protocol conformances are not supported yet"));
            }
            Some(t)
        } else {
            None
        };
        self.expect(&Tok::LBrace, "to start enum body")?;
        let mut cases = Vec::new();
        let mut methods = Vec::new();
        loop {
            match self.peek().clone() {
                Tok::RBrace => {
                    self.bump();
                    break;
                }
                Tok::Semi => {
                    self.bump();
                }
                Tok::Case => {
                    self.bump();
                    loop {
                        let (cname, span) = self.ident("enum case name")?;
                        let mut payload = Vec::new();
                        if *self.peek() == Tok::LParen && !self.tok().newline_before {
                            self.bump();
                            while *self.peek() != Tok::RParen {
                                let label = match (self.peek().clone(), self.peek_at(1)) {
                                    (Tok::Ident(l), Tok::Colon) => {
                                        self.bump();
                                        self.bump();
                                        Some(l)
                                    }
                                    _ => None,
                                };
                                payload.push((label, self.type_ref()?));
                                if !self.eat(&Tok::Comma) {
                                    break;
                                }
                            }
                            self.expect(&Tok::RParen, "to end associated values")?;
                        }
                        let raw = if self.eat(&Tok::Assign) { Some(self.unary()?) } else { None };
                        cases.push(EnumCaseDecl { name: cname, span, payload, raw });
                        if !self.eat(&Tok::Comma) {
                            break;
                        }
                    }
                    self.end_of_stmt()?;
                }
                Tok::Func => {
                    methods.push(self.func(false)?);
                    self.end_of_stmt()?;
                }
                Tok::Mutating => {
                    self.bump();
                    if *self.peek() != Tok::Func {
                        return Err(Diagnostic::error(self.span(), "expected 'func' after 'mutating'"));
                    }
                    methods.push(self.func(true)?);
                    self.end_of_stmt()?;
                }
                Tok::Let | Tok::Var => {
                    return Err(Diagnostic::error(self.span(), "enums must not contain stored properties"));
                }
                Tok::Eof => return Err(Diagnostic::error(self.span(), "expected '}' at end of enum")),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected a 'case' or method declaration in enum, found {}", other.describe()),
                    ));
                }
            }
        }
        Ok(EnumDecl { name, name_span, raw_type, cases, methods })
    }

    fn switch_stmt(&mut self) -> Result<Stmt> {
        let start = self.expect(&Tok::Switch, "")?;
        let subject = self.expr()?;
        self.expect(&Tok::LBrace, "after 'switch' subject")?;
        let mut cases = Vec::new();
        self.switch_depth += 1;
        while *self.peek() != Tok::RBrace {
            let cstart = self.span();
            let mut patterns = Vec::new();
            let mut guard = None;
            match self.peek() {
                Tok::Default => {
                    self.bump();
                }
                Tok::Case => {
                    self.bump();
                    loop {
                        patterns.push(self.pattern(None)?);
                        if !self.eat(&Tok::Comma) {
                            break;
                        }
                    }
                    if self.eat(&Tok::Where) {
                        guard = Some(self.expr()?);
                    }
                }
                Tok::Eof => return Err(Diagnostic::error(self.span(), "expected '}' at end of 'switch'")),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!(
                            "all statements inside a switch must be covered by a 'case' or 'default', found {}",
                            other.describe()
                        ),
                    ));
                }
            }
            let colon = self.expect(&Tok::Colon, "after case pattern")?;
            let mut stmts = Vec::new();
            while !matches!(self.peek(), Tok::Case | Tok::Default | Tok::RBrace | Tok::Eof) {
                if self.eat(&Tok::Semi) {
                    continue;
                }
                stmts.push(self.stmt()?);
            }
            if stmts.is_empty() {
                let label = if patterns.is_empty() { "default" } else { "case" };
                return Err(Diagnostic::error(
                    cstart.to(colon),
                    format!("'{label}' label in a 'switch' must have at least one executable statement"),
                )
                .with_note("add 'break' to do nothing"));
            }
            cases.push(SwitchCase { patterns, guard, body: Block { stmts }, span: cstart.to(colon) });
        }
        self.switch_depth -= 1;
        self.bump();
        if cases.is_empty() {
            return Err(Diagnostic::error(
                start,
                "'switch' statement body must have at least one 'case' or 'default' block",
            ));
        }
        Ok(Stmt { kind: StmtKind::Switch { subject, cases }, span: start.to(self.prev_span()) })
    }

    /// Parses a pattern. `bind` is `Some(mutable)` inside `let`/`var`,
    /// where bare identifiers introduce new variables.
    fn pattern(&mut self, bind: Option<bool>) -> Result<Pattern> {
        let start = self.span();
        let kind = match self.peek().clone() {
            Tok::Underscore => {
                self.bump();
                PatternKind::Wildcard
            }
            Tok::Let | Tok::Var if bind.is_none() => {
                let mutable = self.bump().tok == Tok::Var;
                return self.pattern(Some(mutable));
            }
            Tok::Dot => {
                self.bump();
                let (case, _) = self.ident("enum case name")?;
                let subpatterns = self.subpatterns(bind)?;
                PatternKind::EnumCase { type_name: None, case, subpatterns, resolved: None }
            }
            Tok::Ident(n)
                if n.starts_with(|c: char| c.is_ascii_uppercase())
                    && *self.peek_at(1) == Tok::Dot
                    && matches!(self.peek_at(2), Tok::Ident(_)) =>
            {
                self.bump();
                self.bump();
                let (case, _) = self.ident("enum case name")?;
                let subpatterns = self.subpatterns(bind)?;
                PatternKind::EnumCase { type_name: Some(n), case, subpatterns, resolved: None }
            }
            Tok::Ident(n) if bind.is_some() => {
                self.bump();
                PatternKind::Bind { name: n, mutable: bind.unwrap(), ty: Type::Unknown }
            }
            _ => {
                let lo = self.binary(PREC_RANGE + 1)?;
                match self.peek() {
                    Tok::HalfOpen | Tok::Closed => {
                        let inclusive = self.bump().tok == Tok::Closed;
                        let hi = self.binary(PREC_RANGE + 1)?;
                        PatternKind::Range { lo, hi, inclusive }
                    }
                    _ => PatternKind::Expr(lo),
                }
            }
        };
        Ok(Pattern { kind, span: start.to(self.prev_span()) })
    }

    fn subpatterns(&mut self, bind: Option<bool>) -> Result<Vec<(Option<String>, Pattern)>> {
        let mut subs = Vec::new();
        if *self.peek() != Tok::LParen || self.tok().newline_before {
            return Ok(subs);
        }
        self.bump();
        while *self.peek() != Tok::RParen {
            let label = match (self.peek().clone(), self.peek_at(1)) {
                (Tok::Ident(l), Tok::Colon) => {
                    self.bump();
                    self.bump();
                    Some(l)
                }
                _ => None,
            };
            subs.push((label, self.pattern(bind)?));
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::RParen, "to end pattern")?;
        Ok(subs)
    }

    fn struct_decl(&mut self) -> Result<StructDecl> {
        self.expect(&Tok::Struct, "")?;
        let (name, name_span) = self.ident("struct name")?;
        if *self.peek() == Tok::Colon {
            return Err(Diagnostic::error(self.span(), "protocol conformances are not supported yet"));
        }
        self.expect(&Tok::LBrace, "to start struct body")?;
        let mut fields = Vec::new();
        let mut methods = Vec::new();
        loop {
            match self.peek().clone() {
                Tok::RBrace => {
                    self.bump();
                    break;
                }
                Tok::Semi => {
                    self.bump();
                }
                Tok::Let | Tok::Var => {
                    let start = self.span();
                    let mutable = self.bump().tok == Tok::Var;
                    let (fname, fspan) = self.ident("property name")?;
                    let ty = if self.eat(&Tok::Colon) { Some(self.type_ref()?) } else { None };
                    let default = if self.eat(&Tok::Assign) { Some(self.expr()?) } else { None };
                    if ty.is_none() && default.is_none() {
                        return Err(Diagnostic::error(fspan, "type annotation missing in pattern"));
                    }
                    if *self.peek() == Tok::LBrace {
                        return Err(Diagnostic::error(self.span(), "computed properties are not supported yet"));
                    }
                    fields.push(FieldDecl { mutable, name: fname, ty, default, span: start.to(self.prev_span()) });
                    self.end_of_stmt()?;
                }
                Tok::Func => {
                    methods.push(self.func(false)?);
                    self.end_of_stmt()?;
                }
                Tok::Mutating => {
                    self.bump();
                    if *self.peek() != Tok::Func {
                        return Err(Diagnostic::error(self.span(), "expected 'func' after 'mutating'"));
                    }
                    methods.push(self.func(true)?);
                    self.end_of_stmt()?;
                }
                Tok::Init => {
                    return Err(Diagnostic::error(
                        self.span(),
                        "custom initializers are not supported yet; the memberwise initializer is generated automatically",
                    ));
                }
                Tok::Eof => return Err(Diagnostic::error(self.span(), "expected '}' at end of struct")),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected a property or method declaration in struct, found {}", other.describe()),
                    ));
                }
            }
        }
        Ok(StructDecl { name, name_span, fields, methods })
    }

    fn func(&mut self, mutating: bool) -> Result<FuncDecl> {
        let start = self.expect(&Tok::Func, "")?;
        let (name, name_span) = self.ident("function name")?;
        self.expect(&Tok::LParen, "to start parameter list")?;
        let mut params = Vec::new();
        while *self.peek() != Tok::RParen {
            let pstart = self.span();
            // `label name: T`, `_ name: T`, or `name: T`
            let first = match self.peek().clone() {
                Tok::Underscore => {
                    self.bump();
                    None
                }
                Tok::Ident(n) => {
                    self.bump();
                    Some(n)
                }
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected parameter name, found {}", other.describe()),
                    ));
                }
            };
            let (label, name) = if let Tok::Ident(n) = self.peek().clone() {
                self.bump();
                (first, n)
            } else {
                match first {
                    Some(n) => (Some(n.clone()), n),
                    None => {
                        return Err(Diagnostic::error(self.span(), "expected parameter name after '_'"));
                    }
                }
            };
            self.expect(&Tok::Colon, "after parameter name")?;
            let ty = self.type_ref()?;
            params.push(Param { label, name, span: pstart.to(ty.span), ty });
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        self.expect(&Tok::RParen, "to end parameter list")?;
        let ret = if self.eat(&Tok::Arrow) { Some(self.type_ref()?) } else { None };
        let saved = (self.loop_depth, self.switch_depth);
        self.loop_depth = 0;
        self.switch_depth = 0;
        let body = self.block()?;
        (self.loop_depth, self.switch_depth) = saved;
        Ok(FuncDecl {
            mutating,
            symbol: String::new(),
            name,
            name_span,
            params,
            ret,
            body,
            span: start.to(self.prev_span()),
        })
    }

    fn block(&mut self) -> Result<Block> {
        self.expect(&Tok::LBrace, "to start block")?;
        let mut stmts = Vec::new();
        loop {
            match self.peek() {
                Tok::RBrace => {
                    self.bump();
                    return Ok(Block { stmts });
                }
                Tok::Eof => {
                    return Err(Diagnostic::error(self.span(), "expected '}' at end of block"));
                }
                Tok::Semi => {
                    self.bump();
                }
                Tok::Func => {
                    return Err(Diagnostic::error(self.span(), "nested functions are not supported yet"));
                }
                _ => stmts.push(self.stmt()?),
            }
        }
    }

    fn stmt(&mut self) -> Result<Stmt> {
        let start = self.span();
        let kind = match self.peek().clone() {
            Tok::Let | Tok::Var if *self.peek_at(1) == Tok::LParen => {
                let mutable = self.bump().tok == Tok::Var;
                self.bump();
                let mut names = Vec::new();
                while *self.peek() != Tok::RParen {
                    names.push(match self.peek().clone() {
                        Tok::Underscore => {
                            self.bump();
                            None
                        }
                        Tok::Ident(n) => Some((n, self.bump().span)),
                        other => {
                            return Err(Diagnostic::error(
                                self.span(),
                                format!("expected a name in tuple pattern, found {}", other.describe()),
                            ));
                        }
                    });
                    if !self.eat(&Tok::Comma) {
                        break;
                    }
                }
                self.expect(&Tok::RParen, "to end tuple pattern")?;
                self.expect(&Tok::Assign, "after tuple pattern")?;
                let init = self.expr()?;
                StmtKind::TupleDecl { mutable, names, init, types: Vec::new() }
            }
            Tok::Let | Tok::Var => {
                let mutable = self.bump().tok == Tok::Var;
                let (name, name_span) = self.ident("variable name")?;
                let ty = if self.eat(&Tok::Colon) { Some(self.type_ref()?) } else { None };
                let init = if self.eat(&Tok::Assign) { Some(self.expr()?) } else { None };
                if ty.is_none() && init.is_none() {
                    return Err(Diagnostic::error(name_span, "type annotation missing in pattern"));
                }
                StmtKind::VarDecl { mutable, name, name_span, ty, init, resolved: Type::Unknown }
            }
            Tok::If => return self.if_stmt(),
            Tok::Switch => return self.switch_stmt(),
            Tok::Guard => {
                self.bump();
                let conds = self.conds()?;
                self.expect(&Tok::Else, "after 'guard' condition")?;
                let els = self.block()?;
                StmtKind::Guard { conds, els }
            }
            Tok::Repeat => {
                self.bump();
                self.loop_depth += 1;
                let body = self.block()?;
                self.loop_depth -= 1;
                self.expect(&Tok::While, "after 'repeat' body")?;
                let cond = self.expr()?;
                StmtKind::RepeatWhile { body, cond }
            }
            Tok::While => {
                self.bump();
                let conds = self.conds()?;
                self.loop_depth += 1;
                let body = self.block()?;
                self.loop_depth -= 1;
                return Ok(Stmt { kind: StmtKind::While { conds, body }, span: start.to(self.prev_span()) });
            }
            Tok::For => {
                self.bump();
                let (var, var_span) = match self.peek().clone() {
                    Tok::Underscore => (None, self.bump().span),
                    Tok::Ident(n) => (Some(n), self.bump().span),
                    other => {
                        return Err(Diagnostic::error(
                            self.span(),
                            format!("expected loop variable, found {}", other.describe()),
                        ));
                    }
                };
                self.expect(&Tok::In, "after for-in pattern")?;
                let lo = self.binary(PREC_RANGE + 1)?;
                let inclusive = match self.peek() {
                    Tok::HalfOpen => false,
                    Tok::Closed => true,
                    _ => {
                        return Err(Diagnostic::error(
                            self.span(),
                            "only integer ranges ('a..<b' or 'a...b') can be iterated for now",
                        ));
                    }
                };
                self.bump();
                let hi = self.binary(PREC_RANGE + 1)?;
                self.loop_depth += 1;
                let body = self.block()?;
                self.loop_depth -= 1;
                return Ok(Stmt {
                    kind: StmtKind::ForRange { var, var_span, lo, hi, inclusive, body },
                    span: start.to(self.prev_span()),
                });
            }
            Tok::Return => {
                self.bump();
                let t = self.tok();
                let value = if t.newline_before || matches!(t.tok, Tok::RBrace | Tok::Semi | Tok::Eof) {
                    None
                } else {
                    Some(self.expr()?)
                };
                StmtKind::Return(value)
            }
            Tok::Break | Tok::Continue => {
                let t = self.bump();
                if self.loop_depth == 0 && (t.tok == Tok::Continue || self.switch_depth == 0) {
                    return Err(Diagnostic::error(
                        t.span,
                        format!("'{}' is only allowed inside a loop", t.tok.spelling()),
                    ));
                }
                if t.tok == Tok::Break { StmtKind::Break } else { StmtKind::Continue }
            }
            Tok::LBrace => {
                return Err(Diagnostic::error(
                    self.span(),
                    "closure expression is unused; use 'do { ... }' for a nested scope",
                ));
            }
            Tok::Ident(ref n) if n == "do" && *self.peek_at(1) == Tok::LBrace => {
                self.bump();
                let b = self.block()?;
                return Ok(Stmt { kind: StmtKind::Block(b), span: start.to(self.prev_span()) });
            }
            Tok::Underscore if *self.peek_at(1) == Tok::Assign => {
                self.bump();
                self.bump();
                StmtKind::Expr(self.expr()?)
            }
            _ => {
                let e = self.expr()?;
                let op = match self.peek() {
                    Tok::Assign => Some(AssignOp::Assign),
                    Tok::PlusEq => Some(AssignOp::Compound(BinOp::Add)),
                    Tok::MinusEq => Some(AssignOp::Compound(BinOp::Sub)),
                    Tok::StarEq => Some(AssignOp::Compound(BinOp::Mul)),
                    Tok::SlashEq => Some(AssignOp::Compound(BinOp::Div)),
                    Tok::PercentEq => Some(AssignOp::Compound(BinOp::Rem)),
                    _ => None,
                };
                match op {
                    Some(op) => {
                        self.bump();
                        let value = self.expr()?;
                        StmtKind::Assign { target: e, op, value }
                    }
                    None => StmtKind::Expr(e),
                }
            }
        };
        let span = start.to(self.prev_span());
        self.end_of_stmt()?;
        Ok(Stmt { kind, span })
    }

    fn if_stmt(&mut self) -> Result<Stmt> {
        let start = self.expect(&Tok::If, "")?;
        let conds = self.conds()?;
        let then = self.block()?;
        let els = if self.eat(&Tok::Else) {
            if *self.peek() == Tok::If {
                let nested = self.if_stmt()?;
                Some(Block { stmts: vec![nested] })
            } else {
                Some(self.block()?)
            }
        } else {
            None
        };
        Ok(Stmt { kind: StmtKind::If { conds, then, els }, span: start.to(self.prev_span()) })
    }

    pub fn expr(&mut self) -> Result<Expr> {
        let cond = self.binary(PREC_OR)?;
        // Ternary `c ? a : b` (a `?` with space before; `x?` is optional binding).
        if *self.peek() == Tok::Question && self.tok().space_before {
            self.bump();
            let a = self.expr()?;
            self.expect(&Tok::Colon, "in ternary expression")?;
            let b = self.expr()?;
            let span = cond.span.to(b.span);
            return Ok(Expr::new(ExprKind::Ternary(Box::new(cond), Box::new(a), Box::new(b)), span));
        }
        Ok(cond)
    }

    fn binop_info(t: &Tok) -> Option<(BinOp, u8)> {
        Some(match t {
            Tok::OrOr => (BinOp::Or, PREC_OR),
            Tok::AndAnd => (BinOp::And, PREC_AND),
            Tok::EqEq => (BinOp::Eq, PREC_CMP),
            Tok::NotEq => (BinOp::Ne, PREC_CMP),
            Tok::Lt => (BinOp::Lt, PREC_CMP),
            Tok::Le => (BinOp::Le, PREC_CMP),
            Tok::Gt => (BinOp::Gt, PREC_CMP),
            Tok::Ge => (BinOp::Ge, PREC_CMP),
            Tok::Plus => (BinOp::Add, PREC_ADD),
            Tok::Minus => (BinOp::Sub, PREC_ADD),
            Tok::Star => (BinOp::Mul, PREC_MUL),
            Tok::Slash => (BinOp::Div, PREC_MUL),
            Tok::Percent => (BinOp::Rem, PREC_MUL),
            _ => return None,
        })
    }

    /// Precedence climbing. All Swift standard operators used here are
    /// left-associative except comparisons, which are non-associative.
    fn binary(&mut self, min_prec: u8) -> Result<Expr> {
        let mut lhs = self.unary()?;
        loop {
            // `??` is right-associative.
            if *self.peek() == Tok::QuestionQuestion && PREC_COALESCE >= min_prec {
                self.bump();
                let rhs = self.binary(PREC_COALESCE)?;
                let span = lhs.span.to(rhs.span);
                lhs = Expr::new(ExprKind::Coalesce(Box::new(lhs), Box::new(rhs)), span);
                continue;
            }
            let Some((op, prec)) = Self::binop_info(self.peek()) else { break };
            if prec < min_prec {
                break;
            }
            self.bump();
            let rhs = self.binary(prec + 1)?;
            if prec == PREC_CMP
                && let Some((_, p2)) = Self::binop_info(self.peek())
                && p2 == PREC_CMP
            {
                return Err(Diagnostic::error(
                    self.span(),
                    "adjacent operators are in non-associative precedence group 'ComparisonPrecedence'",
                )
                .with_note(format!("add parentheses around the '{}' comparison", op.symbol())));
            }
            let span = lhs.span.to(rhs.span);
            lhs = Expr::new(ExprKind::Binary(op, Box::new(lhs), Box::new(rhs)), span);
        }
        Ok(lhs)
    }

    fn unary(&mut self) -> Result<Expr> {
        let start = self.span();
        let op = match self.peek() {
            Tok::Minus => UnOp::Neg,
            Tok::Bang => UnOp::Not,
            Tok::Plus => {
                self.bump();
                return self.unary();
            }
            _ => return self.postfix(),
        };
        self.bump();
        let operand = self.unary()?;
        // Fold negative literals so `-9223372036854775808` style edge cases stay sane.
        if op == UnOp::Neg {
            match operand.kind {
                ExprKind::Int(v) => {
                    return Ok(Expr::new(ExprKind::Int(-v), start.to(operand.span)));
                }
                ExprKind::Float(v) => {
                    return Ok(Expr::new(ExprKind::Float(-v), start.to(operand.span)));
                }
                _ => {}
            }
        }
        let span = start.to(operand.span);
        Ok(Expr::new(ExprKind::Unary(op, Box::new(operand)), span))
    }

    fn postfix(&mut self) -> Result<Expr> {
        let mut e = self.primary()?;
        let mut chained = false;
        loop {
            // Postfix `!` and `?` must directly follow their operand.
            let tight = !self.tok().space_before;
            match self.peek() {
                Tok::Bang if tight => {
                    let end = self.bump().span;
                    let span = e.span.to(end);
                    e = Expr::new(ExprKind::ForceUnwrap(Box::new(e)), span);
                    continue;
                }
                Tok::Question if tight => {
                    let end = self.bump().span;
                    let span = e.span.to(end);
                    e = Expr::new(ExprKind::BindOptional(Box::new(e)), span);
                    chained = true;
                    if *self.peek() != Tok::Dot {
                        return Err(Diagnostic::error(self.span(), "expected '.' after '?' in optional chain"));
                    }
                    continue;
                }
                Tok::Dot => {}
                _ => break,
            }
            self.bump();
            let (name, name_span) = match self.peek().clone() {
                Tok::Int(i) => {
                    let sp = self.bump().span;
                    let span = e.span.to(sp);
                    e = Expr::new(ExprKind::TupleField(Box::new(e), i as usize), span);
                    continue;
                }
                Tok::Ident(n) => (n, self.bump().span),
                Tok::Init => (String::from("init"), self.bump().span),
                other => {
                    return Err(Diagnostic::error(
                        self.span(),
                        format!("expected member name following '.', found {}", other.describe()),
                    ));
                }
            };
            if *self.peek() == Tok::LParen && !self.tok().newline_before {
                self.bump();
                let args = self.call_args()?;
                let end = self.expect(&Tok::RParen, "to end argument list")?;
                let span = e.span.to(end);
                e = Expr::new(
                    ExprKind::Call {
                        callee: Callee::Method(Box::new(e), name, name_span),
                        args,
                        target: CallTarget::Unresolved,
                    },
                    span,
                );
            } else {
                let span = e.span.to(name_span);
                e = Expr::new(ExprKind::Member(Box::new(e), name, name_span), span);
            }
        }
        if chained {
            let span = e.span;
            e = Expr::new(ExprKind::OptionalEval(Box::new(e)), span);
        }
        Ok(e)
    }

    fn primary(&mut self) -> Result<Expr> {
        let t = self.bump();
        let kind = match t.tok {
            Tok::Int(v) => ExprKind::Int(v),
            Tok::Float(v) => ExprKind::Float(v),
            Tok::True => ExprKind::Bool(true),
            Tok::SelfKw => ExprKind::SelfRef,
            Tok::Dot => {
                let (name, nspan) = match self.peek().clone() {
                    Tok::Ident(n) => (n, self.bump().span),
                    other => {
                        return Err(Diagnostic::error(
                            self.span(),
                            format!("expected member name following '.', found {}", other.describe()),
                        ));
                    }
                };
                if *self.peek() == Tok::LParen && !self.tok().newline_before {
                    self.bump();
                    let args = self.call_args()?;
                    let end = self.expect(&Tok::RParen, "to end argument list")?;
                    return Ok(Expr::new(
                        ExprKind::Call {
                            callee: Callee::ImplicitMember(name, nspan),
                            args,
                            target: CallTarget::Unresolved,
                        },
                        t.span.to(end),
                    ));
                }
                return Ok(Expr::new(ExprKind::ImplicitMember(name, nspan), t.span.to(nspan)));
            }
            Tok::False => ExprKind::Bool(false),
            Tok::Str(parts) => {
                let mut out = Vec::new();
                for p in parts {
                    match p {
                        StrPart::Lit(s) => out.push(InterpPart::Lit(s)),
                        StrPart::Interp(toks) => {
                            let mut sub = Parser { toks, pos: 0, loop_depth: 0, switch_depth: 0 };
                            if *sub.peek() == Tok::Eof {
                                return Err(Diagnostic::error(sub.span(), "expected expression in interpolation"));
                            }
                            let e = sub.expr()?;
                            if *sub.peek() != Tok::Eof {
                                return Err(Diagnostic::error(
                                    sub.span(),
                                    format!("expected ')' in interpolation, found {}", sub.peek().describe()),
                                ));
                            }
                            out.push(InterpPart::Expr(e));
                        }
                    }
                }
                ExprKind::Str(out)
            }
            Tok::Nil => ExprKind::Nil,
            Tok::LParen => {
                let mut elems = Vec::new();
                loop {
                    let label = match (self.peek().clone(), self.peek_at(1)) {
                        (Tok::Ident(l), Tok::Colon) => {
                            self.bump();
                            self.bump();
                            Some(l)
                        }
                        _ => None,
                    };
                    elems.push((label, self.expr()?));
                    if !self.eat(&Tok::Comma) {
                        break;
                    }
                }
                let end = self.expect(&Tok::RParen, "to match '('")?;
                if elems.len() == 1 && elems[0].0.is_none() {
                    let inner = elems.pop().unwrap().1;
                    return Ok(Expr::new(ExprKind::Paren(Box::new(inner)), t.span.to(end)));
                }
                if elems.len() == 1 {
                    return Err(Diagnostic::error(
                        t.span.to(end),
                        "cannot create a single-element tuple with an element label",
                    ));
                }
                return Ok(Expr::new(ExprKind::Tuple(elems), t.span.to(end)));
            }
            Tok::Ident(name) => {
                if *self.peek() == Tok::LParen && !self.tok().newline_before {
                    self.bump();
                    let args = self.call_args()?;
                    let end = self.expect(&Tok::RParen, "to end argument list")?;
                    return Ok(Expr::new(
                        ExprKind::Call { callee: Callee::Name(name, t.span), args, target: CallTarget::Unresolved },
                        t.span.to(end),
                    ));
                }
                ExprKind::Name(name)
            }
            other => {
                return Err(Diagnostic::error(t.span, format!("expected expression, found {}", other.describe())));
            }
        };
        Ok(Expr::new(kind, t.span))
    }

    fn call_args(&mut self) -> Result<Vec<Arg>> {
        let mut args = Vec::new();
        while *self.peek() != Tok::RParen {
            let label = match (self.peek().clone(), self.peek_at(1)) {
                (Tok::Ident(n), Tok::Colon) => {
                    self.bump();
                    self.bump();
                    Some(n)
                }
                _ => None,
            };
            let value = self.expr()?;
            args.push(Arg { label, value });
            if !self.eat(&Tok::Comma) {
                break;
            }
        }
        Ok(args)
    }
}

const PREC_OR: u8 = 1;
const PREC_AND: u8 = 2;
const PREC_CMP: u8 = 3;
const PREC_COALESCE: u8 = 4;
const PREC_RANGE: u8 = 5;
const PREC_ADD: u8 = 6;
const PREC_MUL: u8 = 7;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::lexer::lex;

    fn parse_src(s: &str) -> Result<Program> {
        parse(lex(s)?)
    }

    #[test]
    fn precedence() {
        let p = parse_src("let x = 1 + 2 * 3").unwrap();
        let Item::Stmt(Stmt { kind: StmtKind::VarDecl { init: Some(e), .. }, .. }) = &p.items[0] else { panic!() };
        assert!(
            matches!(&e.kind, ExprKind::Binary(BinOp::Add, _, r) if matches!(r.kind, ExprKind::Binary(BinOp::Mul, ..)))
        );
    }

    #[test]
    fn statements_need_separators() {
        assert!(parse_src("let x = 1 let y = 2").is_err());
        assert!(parse_src("let x = 1; let y = 2").is_ok());
    }

    #[test]
    fn non_associative_comparison() {
        assert!(parse_src("let b = 1 < 2 < 3").is_err());
    }
}
