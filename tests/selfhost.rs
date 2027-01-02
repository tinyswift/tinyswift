//! Self-hosting study. Step 1: `selfhost/lexer.swift` (the lexer ported to
//! tinyswift) must lex every test program and example exactly like the
//! compiler's own lexer (`src/lexer.rs`). Step 2: `selfhost/parser.swift`
//! must parse every expression in them like `src/parser.rs`.

use std::collections::BTreeSet;
use std::fmt::Write;
use std::path::{Path, PathBuf};
use std::process::Command;

#[path = "common/library.rs"]
mod library;
#[path = "common/registry.rs"]
mod registry;
use tinyswift::ast::{
    AssignOp, AssocReq, Block, Callee, CastKind, Cond, Expr, ExprKind, FuncDecl, FuncKind, InterpPart, Item, Ownership,
    ParamConvention, Pattern, PatternKind, Stmt, StmtKind, TryKind, TypeRef, TypeRefKind, UnOp,
};
use tinyswift::diag::SourceFile;
use tinyswift::lexer::{StrPart, Tok, Token, lex};

/// The ported lexer's output format: flags, kind and text per token.
fn dump(src: &str, tokens: &[Token], indent: &str, out: &mut String) {
    for t in tokens {
        let flags = format!("{}{}", if t.newline_before { "n" } else { "-" }, if t.space_before { "s" } else { "-" });
        let text = &src[t.span.start..t.span.end];
        match &t.tok {
            Tok::Ident(n) => writeln!(out, "{indent}{flags} ident {n}"),
            Tok::Int(_) => writeln!(out, "{indent}{flags} int {text}"),
            Tok::Float(_) => writeln!(out, "{indent}{flags} float {text}"),
            Tok::Eof => writeln!(out, "{indent}{flags} eof"),
            Tok::Str(parts) => {
                writeln!(out, "{indent}{flags} str").unwrap();
                for p in parts {
                    match p {
                        StrPart::Lit(s) => {
                            let e =
                                s.replace('\n', "\\n").replace('\t', "\\t").replace('\r', "\\r").replace('\0', "\\0");
                            writeln!(out, "{indent}  lit {e}").unwrap();
                        }
                        StrPart::Interp(inner) => {
                            writeln!(out, "{indent}  interp").unwrap();
                            dump(src, inner, &format!("{indent}    "), out);
                        }
                    }
                }
                Ok(())
            }
            Tok::Regex(pattern, lines) => {
                let e = pattern.replace('\n', "\\n").replace('\t', "\\t").replace('\r', "\\r").replace('\0', "\\0");
                writeln!(out, "{indent}{flags} regex {}{e}", if *lines { "lines " } else { "" })
            }
            Tok::Custom(fix, op) => writeln!(out, "{indent}{flags} operator {}", fix.function(op)),
            other => writeln!(out, "{indent}{flags} punct {}", other.spelling()),
        }
        .unwrap();
    }
}

fn swift_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(dir).unwrap() {
        let p = e.unwrap().path();
        if p.extension().is_some_and(|e| e == "swift") {
            out.push(p);
        }
    }
}

/// Builds a selfhost tool from `selfhost/<files>` into `dir/<name>`, with
/// the C backend.
fn build(dir: &Path, name: &str, files: &[&str]) -> PathBuf {
    build_with(dir, name, files, "c")
}

fn build_with(dir: &Path, name: &str, files: &[&str], backend: &str) -> PathBuf {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let exe = dir.join(name);
    let out = Command::new(env!("CARGO_BIN_EXE_tinyswift"))
        .arg("build")
        .arg(format!("--backend={backend}"))
        .args(files.iter().map(|f| root.join("selfhost").join(f)))
        .arg("-o")
        .arg(&exe)
        .output()
        .unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    exe
}

/// The Swift files the ported front end is checked on.
fn corpus() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let mut files = Vec::new();
    for d in [
        "tests/run",
        "tests/errors",
        "tests/tasks",
        "examples",
        "selfhost",
        "selfhost/lexdump",
        "selfhost/parsedump",
        "selfhost/checkdump",
        "selfhost/driver",
    ] {
        swift_files(&root.join(d), &mut files);
    }
    // Wasm imports are not ported.
    files.retain(|f| !std::fs::read_to_string(f).unwrap().contains("@_extern(wasm"));
    files.sort();
    files
}

fn work_dir(name: &str) -> PathBuf {
    let dir = std::env::temp_dir().join(format!("tinyswift-selfhost-{name}-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

#[test]
fn ported_lexer_agrees() {
    let dir = work_dir("lexer");
    let exe = build(&dir, "lexer", &["lexer.swift", "lexdump/main.swift"]);
    let files = corpus();
    let mut checked = 0;
    for f in files {
        let src = std::fs::read_to_string(&f).unwrap();
        let Ok(tokens) = lex(&src) else { continue };
        let mut want = String::new();
        dump(&src, &tokens, "", &mut want);
        let got = Command::new(&exe).arg(&f).output().unwrap();
        let got = String::from_utf8_lossy(&got.stdout);
        if got != want {
            let line = got.lines().zip(want.lines()).position(|(a, b)| a != b).unwrap_or(0);
            panic!(
                "{}: the ported lexer differs at token line {}:\n  port: {:?}\n  rust: {:?}",
                f.display(),
                line + 1,
                got.lines().nth(line),
                want.lines().nth(line)
            );
        }
        checked += 1;
    }
    assert!(checked > 50, "only {checked} files checked");
    let _ = std::fs::remove_dir_all(&dir);
}

/// The ported parser's output format (see `sexpr` in selfhost/parser.swift),
/// or `None` for syntax the port gives up on.
fn sexpr(e: &Expr) -> Option<String> {
    let all = |es: &[&Expr]| -> Option<String> {
        let mut s = String::new();
        for e in es {
            s.push(' ');
            s += &sexpr(e)?;
        }
        Some(s)
    };
    let label = |l: &Option<String>| l.clone().unwrap_or_else(|| "_".into());
    Some(match &e.kind {
        ExprKind::Int(v) => format!("(int {v})"),
        ExprKind::Float(_) => "(float)".into(),
        ExprKind::Bool(b) => format!("(bool {b})"),
        ExprKind::Str(parts) => {
            let mut s = String::from("(str");
            for p in parts {
                match p {
                    InterpPart::Lit(l) => {
                        let l = l.replace('\n', "\\n").replace('\t', "\\t").replace('\r', "\\r").replace('\0', "\\0");
                        write!(s, " (lit {l})").unwrap();
                    }
                    InterpPart::Expr(x) => s += &all(&[x])?,
                }
            }
            s + ")"
        }
        ExprKind::Nil => "(nil)".into(),
        ExprKind::SelfRef => "(self)".into(),
        ExprKind::Name(n) => format!("(name {n})"),
        ExprKind::Call { callee, args, .. } => {
            let mut s = match callee {
                Callee::Name(n, _) => format!("(call (name {n})"),
                Callee::Method(recv, m, _) => format!("(call (method {} {m})", sexpr(recv)?),
                Callee::Value(f) => format!("(call (value {})", sexpr(f)?),
                Callee::ImplicitMember(m, _) => format!("(call (implicit {m})"),
                Callee::Type(ty) => format!("(call (type {})", type_sexpr(ty)),
            };
            for a in args {
                write!(s, " ({} {})", label(&a.label), sexpr(&a.value)?).unwrap();
            }
            s + ")"
        }
        ExprKind::Member(b, m, _) => format!("(member {} {m})", sexpr(b)?),
        ExprKind::TupleField(b, i) => format!("(field {} {i})", sexpr(b)?),
        ExprKind::ImplicitMember(m, _) => format!("(implicit {m})"),
        ExprKind::Unary(op, x) => {
            let op = match op {
                UnOp::Neg => "-",
                UnOp::Not => "!",
                UnOp::BitNot => "~",
            };
            format!("({op} {})", sexpr(x)?)
        }
        ExprKind::InOut(x) => format!("(& {})", sexpr(x)?),
        ExprKind::Binary(op, a, b) => format!("({}{})", op.symbol(), all(&[a, b])?),
        ExprKind::Coalesce(a, b) => format!("(??{})", all(&[a, b])?),
        ExprKind::Ternary(c, a, b) => format!("(?:{})", all(&[c, a, b])?),
        ExprKind::Try(k, x) => {
            let k = match k {
                TryKind::Plain => "plain",
                TryKind::Optional => "optional",
                TryKind::Forced => "forced",
            };
            format!("(try {k} {})", sexpr(x)?)
        }
        ExprKind::Await(x) => format!("(await {})", sexpr(x)?),
        ExprKind::Consume(x) => format!("(consume {})", sexpr(x)?),
        ExprKind::ForceUnwrap(x) => format!("(force {})", sexpr(x)?),
        ExprKind::BindOptional(x) => format!("(bind {})", sexpr(x)?),
        ExprKind::OptionalEval(x) => format!("(chain {})", sexpr(x)?),
        ExprKind::Subscript(b, i) => format!("(sub{})", all(&[b, i])?),
        ExprKind::DictDefault(b, i, d) => format!("(sub{} (default {}))", all(&[b, i])?, sexpr(d)?),
        ExprKind::ArrayLit(es) => format!("(array{})", all(&es.iter().collect::<Vec<_>>())?),
        ExprKind::DictLit(kvs) => {
            let mut s = String::from("(dict");
            for (k, v) in kvs {
                write!(s, " ({}{})", sexpr(k)?, all(&[v])?).unwrap();
            }
            s + ")"
        }
        ExprKind::Paren(x) => format!("(paren {})", sexpr(x)?),
        ExprKind::Tuple(es) => {
            let mut s = String::from("(tuple");
            for (l, x) in es {
                write!(s, " ({} {})", label(l), sexpr(x)?).unwrap();
            }
            s + ")"
        }
        ExprKind::Cast { value, kind, ty, .. } => {
            let kind = match kind {
                CastKind::Is => "is",
                CastKind::As => "as",
                CastKind::AsOptional => "as?",
                CastKind::AsForced => "as!",
            };
            format!("({kind} {} {})", sexpr(value)?, type_sexpr(ty))
        }
        ExprKind::TypeExpr(ty) => format!("(type {})", type_sexpr(ty)),
        ExprKind::Closure(c) => {
            let mut s = String::from("(closure (params");
            for (n, ty, _) in &c.params {
                write!(s, " ({n} {})", opt_type(ty)).unwrap();
            }
            let implicit = if c.implicit_params { " implicit" } else { "" };
            format!("{s}){implicit} {} {})", opt_type(&c.ret), block_sexpr(&c.body)?)
        }
        _ => return None,
    })
}

fn type_sexpr(t: &TypeRef) -> String {
    let list = |ts: &[TypeRef]| ts.iter().map(|t| format!(" {}", type_sexpr(t))).collect::<String>();
    let names = |ps: &[(String, tinyswift::diag::Span)]| ps.iter().map(|p| p.0.as_str()).collect::<Vec<_>>().join(" ");
    match &t.kind {
        TypeRefKind::Name(n) => n.clone(),
        TypeRefKind::Optional(x, forced) => format!("({} {})", if *forced { "iuo" } else { "opt" }, type_sexpr(x)),
        TypeRefKind::Tuple(es) => {
            let es: String =
                es.iter().map(|(l, t)| format!(" ({} {})", l.as_deref().unwrap_or("_"), type_sexpr(t))).collect();
            format!("(tuple{es})")
        }
        TypeRefKind::Array(x) => format!("(array {})", type_sexpr(x)),
        TypeRefKind::Dict(k, v) => format!("(dict {} {})", type_sexpr(k), type_sexpr(v)),
        TypeRefKind::Func(ps, r, throws, is_async, error) => {
            let is_async = if *is_async { " async" } else { "" };
            let result = match error {
                Some(e) => format!("(generic throws {} {})", type_sexpr(e), type_sexpr(r)),
                None => type_sexpr(r),
            };
            format!("(func{is_async}{}{} -> {result})", if *throws { " throws" } else { "" }, list(ps))
        }
        TypeRefKind::Generic(n, args) => format!("(generic {n}{})", list(args)),
        TypeRefKind::Member(t, m) => format!("(member {} {m})", type_sexpr(t)),
        TypeRefKind::Opaque(ps, _) => format!("(some {})", names(ps)),
        TypeRefKind::Existential(ps, _) => format!("(any {})", names(ps)),
    }
}

/// Collects the statement-level expressions of a file: initializers,
/// assigned values, conditions, returned values and expression statements.
#[derive(Default)]
struct Roots<'a>(Vec<&'a Expr>);

impl<'a> Roots<'a> {
    fn func(&mut self, f: &'a FuncDecl) {
        for p in &f.params {
            self.0.extend(&p.default);
        }
        self.block(&f.body);
    }

    fn block(&mut self, b: &'a Block) {
        for s in &b.stmts {
            self.stmt(s);
        }
    }

    fn conds(&mut self, cs: &'a [Cond]) {
        for c in cs {
            match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.0.push(e),
            }
        }
    }

    fn stmt(&mut self, s: &'a Stmt) {
        match &s.kind {
            StmtKind::VarDecl { init, .. } => self.0.extend(init),
            StmtKind::Assign { target, value, .. } => self.0.extend([target, value]),
            StmtKind::Expr(e) | StmtKind::Throw(e) | StmtKind::TupleDecl { init: e, .. } => self.0.push(e),
            StmtKind::Return(e) => self.0.extend(e),
            StmtKind::If { conds, then, els } => {
                self.conds(conds);
                self.block(then);
                if let Some(b) = els {
                    self.block(b);
                }
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds);
                self.block(els);
            }
            StmtKind::While { conds, body } => {
                self.conds(conds);
                self.block(body);
            }
            StmtKind::Switch { subject, cases } => {
                self.0.push(subject);
                for c in cases {
                    self.0.extend(&c.guard);
                    self.block(&c.body);
                }
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.block(body);
                self.0.push(cond);
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.0.extend([lo, hi]);
                self.block(body);
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.0.push(seq);
                self.block(body);
            }
            StmtKind::Block(b) | StmtKind::Defer(b) => self.block(b),
            StmtKind::DoCatch { body, catches, .. } => {
                self.block(body);
                for c in catches {
                    self.0.extend(&c.guard);
                    self.block(&c.body);
                }
            }
            StmtKind::LocalFunc(f) => self.func(f),
            StmtKind::Labeled { body, .. } => self.stmt(body),
            StmtKind::Break(_) | StmtKind::Continue(_) => {}
        }
    }
}

/// `text`, parsed by the compiler's parser as the text of a program, where
/// views of strings stand for those of the library.
fn parse_text(text: &str) -> Option<tinyswift::ast::Program> {
    let mut tokens = lex(text).ok()?;
    tinyswift::string_views::expand(&mut tokens);
    tinyswift::parser::parse(tokens).ok()
}

/// The expression in `text`, parsed by the compiler's parser.
/// (With a type, so that a closure keeps its parameters as written.)
fn parse_expr(text: &str) -> Option<Expr> {
    let program = parse_text(&format!("let __e: Int = {text}\n"))?;
    match <[Item; 1]>::try_from(program.items).ok()? {
        [Item::Stmt(Stmt { kind: StmtKind::VarDecl { init: Some(e), .. }, .. })] => Some(e),
        _ => None,
    }
}

#[test]
fn ported_parser_agrees() {
    // The source text of every statement-level expression in the corpus.
    let mut snippets = BTreeSet::new();
    for f in corpus() {
        let src = std::fs::read_to_string(&f).unwrap();
        let Ok(program) = lex(&src).and_then(tinyswift::parser::parse) else { continue };
        let mut roots = Roots::default();
        for item in &program.items {
            match item {
                Item::Func(f) => roots.func(f),
                Item::Struct(s) => {
                    s.methods.iter().for_each(|m| roots.func(m));
                    roots.0.extend(s.fields.iter().filter_map(|f| f.default.as_ref()));
                    roots.0.extend(s.statics.iter().map(|s| &s.init));
                }
                Item::Enum(e) => {
                    e.methods.iter().for_each(|m| roots.func(m));
                    roots.0.extend(e.statics.iter().map(|s| &s.init));
                }
                Item::Extension(e) => e.methods.iter().for_each(|m| roots.func(m)),
                Item::Stmt(s) => roots.stmt(s),
                Item::Protocol(_) | Item::TypeAlias { .. } => {}
            }
        }
        for e in roots.0 {
            if let Some(text) = src.get(e.span.start..e.span.end)
                && !text.lines().any(|l| l == "@@@@")
            {
                snippets.insert(text.to_string());
            }
        }
    }
    // The compiler's reading of each, where it parses on its own.
    let mut want = Vec::new();
    for s in snippets {
        if let Some(e) = parse_expr(&s) {
            want.push((s, sexpr(&e)));
        }
    }
    let texts: Vec<String> = want.iter().map(|w| w.0.clone()).collect();
    let got = run_port("exprs", None, &texts);
    let compared = compare(&want, &got);
    assert!(compared > 2000, "only {compared} expressions compared");
}

fn opt_type(t: &Option<TypeRef>) -> String {
    t.as_ref().map_or_else(|| "_".into(), type_sexpr)
}

fn opt_expr(prefix: &str, e: &Option<Expr>) -> Option<String> {
    Some(match e {
        Some(e) => format!("{prefix}{}", sexpr(e)?),
        None => String::new(),
    })
}

fn block_sexpr(b: &Block) -> Option<String> {
    let mut s = String::from("(block");
    for st in &b.stmts {
        s.push(' ');
        s += &stmt_sexpr(st)?;
    }
    Some(s + ")")
}

fn conds_sexpr(cs: &[Cond]) -> Option<String> {
    let mut s = String::from("(conds");
    for c in cs {
        match c {
            Cond::Expr(e) => write!(s, " {}", sexpr(e)?),
            Cond::Let { mutable, name, value, .. } => {
                write!(s, " ({} {name} {})", if *mutable { "var" } else { "let" }, sexpr(value)?)
            }
            Cond::Case { pattern, value } => write!(s, " (case {} {})", pattern_sexpr(pattern)?, sexpr(value)?),
        }
        .unwrap();
    }
    Some(s + ")")
}

fn pattern_sexpr(p: &Pattern) -> Option<String> {
    Some(match &p.kind {
        PatternKind::Wildcard => "_".into(),
        PatternKind::Bind { name, mutable, .. } => format!("(bind {} {name})", if *mutable { "var" } else { "let" }),
        PatternKind::Expr(e) => format!("(expr {})", sexpr(e)?),
        PatternKind::Range { lo, hi, inclusive } => {
            format!("(range {} {} {})", sexpr(lo)?, sexpr(hi)?, if *inclusive { "closed" } else { "open" })
        }
        PatternKind::EnumCase { type_name, case, subpatterns, .. } => {
            let mut s = format!("(case {} {case}", type_name.as_deref().unwrap_or("_"));
            for (l, sub) in subpatterns {
                write!(s, " ({} {})", l.as_deref().unwrap_or("_"), pattern_sexpr(sub)?).unwrap();
            }
            s + ")"
        }
        PatternKind::OptionalSome(sub) => format!("(some {})", pattern_sexpr(sub)?),
        PatternKind::Cast(sub, ty, _) => format!("(as {} {})", pattern_sexpr(sub)?, type_sexpr(ty)),
        PatternKind::OptionalNone => "none".into(),
        PatternKind::Tuple(elems) => {
            let mut s = "(tuple".to_string();
            for e in elems {
                write!(s, " {}", pattern_sexpr(e)?).unwrap();
            }
            s + ")"
        }
    })
}

/// The ported parser's output format for a statement.
fn stmt_sexpr(st: &Stmt) -> Option<String> {
    let kw = |m: bool| if m { "var" } else { "let" };
    Some(match &st.kind {
        StmtKind::VarDecl { mutable, name, ty, init, .. } => {
            let init = match init {
                Some(e) => sexpr(e)?,
                None => "_".into(),
            };
            format!("({} {name} {} {init})", kw(*mutable), opt_type(ty))
        }
        StmtKind::TupleDecl { mutable, names, init, .. } => {
            let names: Vec<&str> = names.iter().map(|n| n.as_ref().map_or("_", |n| n.0.as_str())).collect();
            format!("({} ({}) {})", kw(*mutable), names.join(" "), sexpr(init)?)
        }
        StmtKind::Assign { target, op, value } => {
            let op = match op {
                AssignOp::Assign => "=".to_string(),
                AssignOp::Compound(op) => format!("{}=", op.symbol()),
            };
            format!("({op} {} {})", sexpr(target)?, sexpr(value)?)
        }
        StmtKind::Expr(e) => format!("(expr {})", sexpr(e)?),
        StmtKind::If { conds, then, els } => {
            let els = match els {
                Some(b) => format!(" {}", block_sexpr(b)?),
                None => String::new(),
            };
            format!("(if {} {}{els})", conds_sexpr(conds)?, block_sexpr(then)?)
        }
        StmtKind::Guard { conds, els } => format!("(guard {} {})", conds_sexpr(conds)?, block_sexpr(els)?),
        StmtKind::Switch { subject, cases } => {
            let mut s = format!("(switch {}", sexpr(subject)?);
            for c in cases {
                let pats = c.patterns.iter().map(pattern_sexpr).collect::<Option<Vec<_>>>()?;
                write!(s, " (case ({}){} {})", pats.join(" "), opt_expr(" (where) ", &c.guard)?, block_sexpr(&c.body)?)
                    .unwrap();
            }
            s + ")"
        }
        StmtKind::RepeatWhile { body, cond } => format!("(repeat {} {})", block_sexpr(body)?, sexpr(cond)?),
        StmtKind::While { conds, body } => format!("(while {} {})", conds_sexpr(conds)?, block_sexpr(body)?),
        StmtKind::ForRange { var, lo, hi, inclusive, body, .. } => format!(
            "(for-range {} {} {} {} {})",
            var.as_deref().unwrap_or("_"),
            sexpr(lo)?,
            sexpr(hi)?,
            if *inclusive { "closed" } else { "open" },
            block_sexpr(body)?
        ),
        StmtKind::ForEach { vars, tuple, seq, body, .. } => {
            let names: Vec<&str> = vars.iter().map(|n| n.as_ref().map_or("_", |n| n.0.as_str())).collect();
            let names = if *tuple { format!("({})", names.join(" ")) } else { names.join(" ") };
            format!("(for {names} {} {})", sexpr(seq)?, block_sexpr(body)?)
        }
        StmtKind::Return(e) => format!("(return{})", opt_expr(" ", e)?),
        StmtKind::Break(l) => l.as_ref().map_or("(break)".into(), |l| format!("(break {l})")),
        StmtKind::Continue(l) => l.as_ref().map_or("(continue)".into(), |l| format!("(continue {l})")),
        StmtKind::Block(b) => format!("(do {})", block_sexpr(b)?),
        StmtKind::Defer(b) => format!("(defer {})", block_sexpr(b)?),
        StmtKind::Throw(e) => format!("(throw {})", sexpr(e)?),
        StmtKind::DoCatch { body, catches, .. } => {
            let mut s = format!("(do {}", block_sexpr(body)?);
            for c in catches {
                let pat = match &c.pattern {
                    Some(p) => pattern_sexpr(p)?,
                    None => "_".into(),
                };
                write!(
                    s,
                    " (catch {} {pat}{} {})",
                    opt_type(&c.ty),
                    opt_expr(" (where) ", &c.guard)?,
                    block_sexpr(&c.body)?
                )
                .unwrap();
            }
            s + ")"
        }
        StmtKind::Labeled { label, body } => format!("(label {label} {})", stmt_sexpr(body)?),
        StmtKind::LocalFunc(f) => func_sexpr(f)?,
    })
}

fn func_sexpr(f: &FuncDecl) -> Option<String> {
    let mut s = format!("(func {} (generics", f.name);
    for g in &f.generics {
        write!(s, " ({}", g.name).unwrap();
        for c in &g.constraints {
            write!(s, " {}", c.0).unwrap();
        }
        for r in &g.assoc_reqs {
            match r {
                AssocReq::Conforms(m, _, ps) => {
                    let ps: Vec<&str> = ps.iter().map(|p| p.0.as_str()).collect();
                    write!(s, " (conforms {m} {})", ps.join(" "))
                }
                AssocReq::Same(m, _, t) => write!(s, " (same {m} {})", type_sexpr(t)),
                AssocReq::Inherits(m, _, t) => write!(s, " (inherits {m} {})", type_sexpr(t)),
            }
            .unwrap();
        }
        s.push(')');
    }
    s += ") (params";
    for p in &f.params {
        let conv = match p.convention {
            ParamConvention::Default => "",
            ParamConvention::Borrowing => " borrowing",
            ParamConvention::Consuming => " consuming",
        };
        write!(
            s,
            " ({} {}{}{conv} {}{})",
            p.label.as_deref().unwrap_or("_"),
            p.name,
            if p.inout { " inout" } else { "" },
            type_sexpr(&p.ty),
            opt_expr(" ", &p.default)?
        )
        .unwrap();
    }
    s.push(')');
    if f.is_async {
        s += " async";
    }
    if let Some(t) = &f.throws {
        write!(s, " (throws {})", opt_type(t)).unwrap();
    }
    write!(s, " {} {})", opt_type(&f.ret), block_sexpr(&f.body)?).unwrap();
    Some(s)
}

fn names(label: &str, ns: &[(String, tinyswift::diag::Span)]) -> String {
    let mut s = format!("({label}");
    for n in ns {
        write!(s, " {}", n.0).unwrap();
    }
    s + ")"
}

fn method_sexpr(f: &FuncDecl) -> Option<String> {
    let kind = match f.kind {
        FuncKind::Normal => "normal",
        FuncKind::Static => "static",
        FuncKind::Init => "init",
        FuncKind::Getter => "getter",
        FuncKind::StaticGetter => "staticGetter",
        FuncKind::Setter => "setter",
        FuncKind::Deinit => "deinit",
    };
    let mut flags = String::new();
    if f.mutating {
        flags += " mutating";
    }
    if f.is_override {
        flags += " override";
    }
    if f.consuming {
        flags += " consuming";
    }
    Some(format!("(method {kind}{flags} {})", func_sexpr(f)?))
}

fn generics_sexpr(gs: &[tinyswift::ast::GenericParam]) -> String {
    let mut s = String::from("(generics");
    for g in gs {
        write!(s, " ({}", g.name).unwrap();
        for c in &g.constraints {
            write!(s, " {}", c.0).unwrap();
        }
        s.push(')');
    }
    s + ")"
}

fn body_sexpr(
    fields: &[tinyswift::ast::FieldDecl],
    statics: &[tinyswift::ast::StaticDecl],
    cases: &[tinyswift::ast::EnumCaseDecl],
    methods: &[FuncDecl],
) -> Option<String> {
    let kw = |m: bool| if m { "var" } else { "let" };
    let mut s = String::from("(fields");
    for f in fields {
        let own = match f.ownership {
            Ownership::Strong => "",
            Ownership::Weak => " weak",
            Ownership::Unowned => " unowned",
        };
        let value = match &f.default {
            Some(e) => sexpr(e)?,
            None => "_".into(),
        };
        write!(s, " ({} {}{own} {} {value})", kw(f.mutable), f.name, opt_type(&f.ty)).unwrap();
    }
    s += ") (statics";
    for st in statics {
        write!(s, " ({} {} {} {})", kw(st.mutable), st.name, opt_type(&st.ty), sexpr(&st.init)?).unwrap();
    }
    s += ") (cases";
    for c in cases {
        write!(s, " ({}{}", c.name, if c.indirect { " indirect" } else { "" }).unwrap();
        for (l, ty) in &c.payload {
            write!(s, " ({} {})", l.as_deref().unwrap_or("_"), type_sexpr(ty)).unwrap();
        }
        s += &opt_expr(" = ", &c.raw)?;
        s.push(')');
    }
    s += ") (methods";
    for m in methods {
        write!(s, " {}", method_sexpr(m)?).unwrap();
    }
    Some(s + ")")
}

fn item_sexpr(item: &Item) -> Option<String> {
    Some(match item {
        Item::Func(f) => match &f.extern_c {
            Some(c) => format!("(extern {c} {})", func_sexpr(f)?),
            None => func_sexpr(f)?,
        },
        Item::TypeAlias { name, ty, .. } => format!("(typealias {name} {})", type_sexpr(ty)),
        Item::Stmt(st) => stmt_sexpr(st)?,
        Item::Struct(d) => {
            let kind = if d.is_actor {
                "actor"
            } else if d.is_class {
                "class"
            } else {
                "struct"
            };
            format!(
                "({kind} {} {} {} {}{} {})",
                d.name,
                generics_sexpr(&d.generics),
                d.superclass.as_ref().map_or("_", |s| s.0.as_str()),
                names("conforms", &d.conforms),
                if d.noncopyable { " noncopyable" } else { "" },
                body_sexpr(&d.fields, &d.statics, &[], &d.methods)?
            )
        }
        Item::Extension(e) => format!(
            "(extension {} (generics) _ {} {})",
            e.target,
            names("conforms", &e.conforms),
            body_sexpr(&e.fields, &e.statics, &[], &e.methods)?
        ),
        Item::Enum(e) => format!(
            "(enum {} {} {} {} {})",
            e.name,
            generics_sexpr(&e.generics),
            opt_type(&e.raw_type),
            names("conforms", &e.conforms),
            body_sexpr(&[], &e.statics, &e.cases, &e.methods)?
        ),
        Item::Protocol(p) => {
            let mut s = format!("(protocol {} {} (assoc", p.name, names("parents", &p.parents));
            for a in &p.assoc {
                write!(s, " {}", names(&a.name, &a.constraints)).unwrap();
                if let Some(t) = &a.default {
                    write!(s, " (default {})", type_sexpr(t)).unwrap();
                }
            }
            s += ") (primary";
            for (n, _) in &p.primary {
                write!(s, " {n}").unwrap();
            }
            s += ") (where";
            for r in &p.wheres {
                write!(s, " ({}", r.path()).unwrap();
                match &r.kind {
                    tinyswift::ast::RequirementKind::Conforms(ps) => {
                        ps.iter().for_each(|p| write!(s, " {}", p.0).unwrap())
                    }
                    tinyswift::ast::RequirementKind::Same(t) => write!(s, " == {}", type_sexpr(t)).unwrap(),
                    tinyswift::ast::RequirementKind::Inherits(t) => write!(s, " inherits {}", type_sexpr(t)).unwrap(),
                }
                s.push(')');
            }
            s += ") (props";
            for r in &p.props {
                write!(
                    s,
                    " ({} {}{}{})",
                    r.name,
                    type_sexpr(&r.ty),
                    if r.settable { " set" } else { "" },
                    if r.is_static { " static" } else { "" }
                )
                .unwrap();
            }
            s += ") (funcs";
            for f in &p.funcs {
                write!(s, " {}", method_sexpr(f)?).unwrap();
            }
            s + "))"
        }
    })
}

/// The ported parser's `--items` output for a whole file.
fn file_sexpr(p: &tinyswift::ast::Program) -> Option<String> {
    let mut s = String::from("(file (imports");
    for i in &p.imports {
        write!(s, " {i}").unwrap();
    }
    s += ") (tests";
    for t in &p.tests {
        write!(s, " ({}{})", t.func, if t.waits { " async" } else { "" }).unwrap();
    }
    s.push(')');
    for item in &p.items {
        write!(s, " {}", item_sexpr(item)?).unwrap();
    }
    Some(s + ")")
}

#[test]
fn ported_parser_agrees_on_files() {
    let mut want = Vec::new();
    for f in corpus() {
        let src = std::fs::read_to_string(&f).unwrap();
        if src.lines().any(|l| l == "@@@@") {
            continue;
        }
        let Some(program) = parse_text(&src) else { continue };
        want.push((src, file_sexpr(&program)));
    }
    let texts: Vec<String> = want.iter().map(|w| w.0.clone()).collect();
    let got = run_port("files", Some("--items"), &texts);
    let compared = compare(&want, &got);
    assert!(compared > 250, "only {compared} files compared");
}

/// The ported checker's sources.
const CHECKER: [&str; 90] = [
    "lexer.swift",
    "localtypes.swift",
    "valuegenerics.swift",
    "nestedprotocols.swift",
    "classbounds.swift",
    "captured.swift",
    "forwarding.swift",
    "modulenames.swift",
    "nserrors.swift",
    "closuretypes.swift",
    "fallthrough.swift",
    "observers.swift",
    "yields.swift",
    "wrappers.swift",
    "testing.swift",
    "rawvalues.swift",
    "regex.swift",
    "extras.swift",
    "regextypes.swift",
    "protocolstatics.swift",
    "functionvalues.swift",
    "collectionvalues.swift",
    "anycollections.swift",
    "slots.swift",
    "pointerarguments.swift",
    "genericdefaults.swift",
    "anypatterns.swift",
    "places.swift",
    "builders.swift",
    "unavailable.swift",
    "packs.swift",
    "anyvalues.swift",
    "opaque.swift",
    "opening.swift",
    "genericmembers.swift",
    "metatypes.swift",
    "memorylayout.swift",
    "substring.swift",
    "accumulators.swift",
    "superclasses.swift",
    "ordering.swift",
    "unneeded.swift",
    "superbounds.swift",
    "unbound.swift",
    "staticchoice.swift",
    "dynamicself.swift",
    "magic.swift",
    "literals.swift",
    "hashing.swift",
    "debugging.swift",
    "effects.swift",
    "callable.swift",
    "genericbases.swift",
    "keypaths.swift",
    "dynamicmembers.swift",
    "witnesses.swift",
    "methodvalues.swift",
    "patternoperators.swift",
    "mirrors.swift",
    "subscripts.swift",
    "diagnostics.swift",
    "conditional.swift",
    "stringviews.swift",
    "tokenrules.swift",
    "operators.swift",
    "operatorcalls.swift",
    "overloads.swift",
    "parser.swift",
    "modules.swift",
    "accesslevels.swift",
    "members.swift",
    "checker.swift",
    "throwingguards.swift",
    "safety.swift",
    "builtinextensions.swift",
    "initializers.swift",
    "constraints.swift",
    "sametypes.swift",
    "knowntypes.swift",
    "redeclared.swift",
    "standins.swift",
    "implicitunwrap.swift",
    "nested.swift",
    "genericrules.swift",
    "escaping.swift",
    "library.swift",
    "exports.swift",
    "codable.swift",
    "more.swift",
    "checkdump/main.swift",
];

/// The ported checker's verdict ("ok", or the first error as JSON, with its
/// place, notes and fixes) is the compiler's on every file of the corpus it covers, and on the small
/// programs of `tests/selfhost_probes.txt` (separated by `@@@@` lines) and
/// `tests/redeclarations.txt` and `tests/rejected.txt`.
#[test]
fn ported_checker_agrees() {
    let mut texts = Vec::new();
    let mut want = Vec::new();
    let mut sources: Vec<String> = corpus().iter().map(|f| std::fs::read_to_string(f).unwrap()).collect();
    sources.retain(|src| !src.lines().any(|l| l == "@@@@"));
    sources.extend(include_str!("selfhost_probes.txt").split("\n@@@@\n").map(String::from));
    sources.extend(include_str!("redeclarations.txt").split("\n// ").map(|p| format!("// {p}\n")));
    sources.extend(include_str!("rejected.txt").split("\n// ").map(|p| format!("// {p}\n")));
    let verdict = |src: &str| match tinyswift::check(src) {
        Ok(_) => "ok".to_string(),
        Err(d) => SourceFile::new("", src).render_json(&d),
    };
    // Test threads have 2 MB of stack, which nested closures use up in a
    // debug build; the compiler runs on the main thread, with 8 MB.
    let verdicts: Vec<String> = std::thread::scope(|scope| {
        let check = || sources.iter().map(|src| verdict(src)).collect();
        std::thread::Builder::new().stack_size(8 << 20).spawn_scoped(scope, check).unwrap().join().unwrap()
    });
    for (src, verdict) in sources.into_iter().zip(verdicts) {
        texts.push(src);
        want.push(verdict);
    }
    let dir = work_dir("checker");
    // Cranelift builds this big program 8 times faster than C compilers.
    let exe = build_with(&dir, "checker", &CHECKER, "cranelift");
    let library = dir.join("library.txt");
    std::fs::write(&library, tinyswift::sema::library_source()).unwrap();
    // Several processes share the files, each the next of every few.
    let parts = std::thread::available_parallelism().map_or(1, |n| n.get()).min(4);
    let outputs: Vec<Vec<String>> = std::thread::scope(|scope| {
        let part = |k: usize| {
            let input = dir.join(format!("files{k}.txt"));
            let some: String = texts.iter().skip(k).step_by(parts).map(|t| format!("{t}\n@@@@\n")).collect();
            std::fs::write(&input, some).unwrap();
            let out = deep(&exe).args([&library, &input]).output().unwrap();
            assert!(out.status.success(), "the ported checker failed: {}", String::from_utf8_lossy(&out.stderr));
            String::from_utf8_lossy(&out.stdout).lines().map(String::from).collect()
        };
        let running: Vec<_> = (0..parts).map(|k| scope.spawn(move || part(k))).collect();
        running.into_iter().map(|t| t.join().unwrap()).collect()
    });
    self_check(&exe, &library, &dir);
    access_check(&exe, &library, &dir);
    let _ = std::fs::remove_dir_all(&dir);
    let printed: usize = outputs.iter().map(Vec::len).sum();
    let got: Vec<String> = (0..printed).filter_map(|i| outputs[i % parts].get(i / parts).cloned()).collect();
    assert_eq!(got.len(), want.len(), "the ported checker printed {} verdicts for {} files", got.len(), want.len());
    let (mut compared, mut errors) = (0, 0);
    for ((src, want), got) in texts.iter().zip(&want).zip(&got) {
        if got.starts_with("skip") {
            continue;
        }
        assert_eq!(got, want, "the ported checker differs on:\n{src}");
        compared += 1;
        errors += usize::from(want != "ok");
    }
    assert!(compared >= 1550 && errors >= 890, "only {compared} files compared ({errors} with errors)");
}

/// The ported checker, with room for nested statements: the Rust compiler
/// passes its large structs by their parts, so a level takes half a megabyte.
/// The command line tool asks for that itself (`growStack`).
fn deep(exe: &Path) -> Command {
    let mut c = Command::new("sh");
    c.args(["-c", "ulimit -s 65520 && exec \"$0\" \"$@\""]).arg(exe);
    c
}

/// Bootstrap: the ported front end checks its own sources (as one module,
/// like the compiler builds them) and finds them correct. Mutated copies
/// get the compiler's verdict.
fn self_check(exe: &Path, library: &Path, dir: &Path) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("selfhost");
    let sources: Vec<String> = CHECKER.iter().map(|n| std::fs::read_to_string(root.join(n)).unwrap()).collect();
    let mutations = [
        ("", ""),
        ("return display(a) == display(b)", "return display(a) == 3"),
        ("    var live = true", "    var live = 1"),
        ("        return \"ok\"\n", "        return ok\n"),
        ("let args = CommandLine.arguments", "let args = CommandLine.arguments\nargs = []"),
    ];
    for (from, to) in mutations {
        let mut files = Vec::new();
        let mut paths = Vec::new();
        for (n, src) in CHECKER.iter().zip(&sources) {
            let text = if from.is_empty() { src.clone() } else { src.replacen(from, to, 1) };
            let path = dir.join(n.replace('/', "_"));
            let name = if n.ends_with("main.swift") { dir.join("main.swift") } else { path };
            std::fs::write(&name, &text).unwrap();
            files.push((name.display().to_string(), text));
            paths.push(name);
        }
        assert!(from.is_empty() || files.iter().any(|f| f.1.contains(to)), "mutation not applied: {from}");
        let module = SourceFile::concat(files);
        let want = match tinyswift::check_module(&module) {
            Ok(_) => "ok".to_string(),
            Err(d) => module.render_json(&d),
        };
        if from.is_empty() {
            assert_eq!(want, "ok");
        } else {
            assert_ne!(want, "ok", "mutation {from:?} -> {to:?} is still a correct program");
        }
        let out = deep(exe).arg(library).arg("--module").args(&paths).output().unwrap();
        let got = String::from_utf8_lossy(&out.stdout).trim().to_string();
        assert_eq!(got, want, "the ported checker's verdict on its own sources (mutation {from:?} -> {to:?})");
    }
}

/// The ported checker's verdict is the compiler's on the programs of
/// `tests/access`: a package that uses `Lib.swift`, and files of one module
/// with private declarations.
fn access_check(exe: &Path, library: &Path, dir: &Path) {
    let source = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/access");
    let read = |name: &str| std::fs::read_to_string(source.join(name)).unwrap();
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    };
    write("Lib/tinyswift.toml", "[package]\nname = \"Lib\"\n");
    write("Lib/Sources/lib.swift", &read("Lib.swift"));
    write("App/tinyswift.toml", "[package]\nname = \"App\"\n\n[dependencies]\nLib = { path = \"../Lib\" }\n");
    write("App/one/store.swift", &read("private/store.swift"));
    let mut programs = vec![("uses.swift", read("main.swift")), ("private_uses.swift", read("private/main.swift"))];
    for file in ["uses.swift", "private_uses.swift", "declarations.swift"] {
        let import = if file == "uses.swift" { "import Lib\n" } else { "" };
        programs.extend(read(file).split("// ---\n").skip(1).map(|p| (file, format!("{import}{p}"))));
    }
    assert!(programs.len() > 110, "only {} programs", programs.len());
    let app = dir.join("App");
    let output = |c: &mut Command| {
        let out = c.current_dir(&app).output().unwrap();
        let text = [out.stdout, out.stderr].concat();
        // The error, without the directory of its files.
        let line = String::from_utf8_lossy(&text).lines().next().unwrap_or("ok").to_string();
        let path = "\"file\":\"";
        let mut parts = line.split(path);
        let mut shown = parts.next().unwrap().to_string();
        for p in parts {
            let name = p.find('"').and_then(|end| p[..end].rfind('/')).map_or(0, |k| k + 1);
            shown += &format!("{path}{}", &p[name..]);
        }
        shown
    };
    for (file, program) in programs {
        let mut check = Command::new(env!("CARGO_BIN_EXE_tinyswift"));
        check.args(["check", "--diagnostics=json"]);
        let mut port = deep(exe);
        port.arg(library).arg("--module");
        if file == "uses.swift" {
            write("App/Sources/main.swift", &program);
            port.args(["Lib=../Lib/Sources/lib.swift", "App=Sources/main.swift"]);
        } else {
            write("App/one/main.swift", &program);
            // (Alone, a file is not named in the port's verdict.)
            write("App/one/none.swift", "");
            let other = if file == "private_uses.swift" { "one/store.swift" } else { "one/none.swift" };
            check.args([other, "one/main.swift"]);
            port.args([other, "one/main.swift"]);
        }
        assert_eq!(output(&mut port), output(&mut check), "the ported checker differs on ({file}):\n{program}");
    }
}

/// Packages with dependencies from paths and git, in the driver `exe`: the
/// output, the lock file and the first line of each error are those of the
/// Rust compiler.
fn builds_dependencies(exe: &Path, dir: &Path) {
    let packages = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/packages/namespaces");
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    };
    let mut files = Vec::new();
    all_files(&packages, &mut files);
    for f in files {
        write(f.strip_prefix(&packages).unwrap().to_str().unwrap(), &std::fs::read_to_string(&f).unwrap());
    }
    let git = |args: &[&str]| {
        let out = Command::new("git")
            .args(["-c", "user.name=t", "-c", "user.email=t@example.com", "-c", "init.defaultBranch=main"])
            .args(args)
            .current_dir(dir.join("Greeter"))
            .output()
            .unwrap();
        assert!(out.status.success(), "git {args:?}: {}", String::from_utf8_lossy(&out.stderr));
    };
    let greeter = |n: i32| {
        let source = format!("public func greet() -> String {{\n    return \"hello v{n}\"\n}}\n");
        write("Greeter/Sources/greet.swift", &source);
    };
    write("Greeter/tinyswift.toml", "[package]\nname = \"Greeter\"\n");
    greeter(1);
    git(&["init", "-q"]);
    git(&["add", "."]);
    git(&["commit", "-q", "-m", "v1"]);

    // Runs both compilers; without `expect`, they only have to agree.
    let same = |app: &str, args: &[&str], expect: Option<&str>| {
        let app = dir.join(app);
        let run = |mut c: Command| {
            let out = c.args(args).current_dir(&app).output().unwrap();
            let lock = std::fs::read_to_string(app.join("tinyswift.lock")).unwrap_or_default();
            let error = String::from_utf8_lossy(&out.stderr).lines().next().unwrap_or("").to_string();
            (out.status.code(), String::from_utf8_lossy(&out.stdout).into_owned(), error, lock)
        };
        let port = run(drive(exe, &app));
        assert_eq!(port, run(Command::new(env!("CARGO_BIN_EXE_tinyswift"))), "{}: {args:?}", app.display());
        if let Some(e) = expect {
            assert!(port.1.contains(e) || port.2.contains(e), "{args:?}: {port:?}");
        }
    };
    same("App", &["run"], Some("Entry(json: Json.Value.number(12), xml: Xml.Value(tag: \"a\"))"));
    same("App", &["run-ir"], None);
    let both = "import Json\nimport Xml\n";
    for (program, error) in [
        (format!("{both}let v: Value = Json.parse(\"x\")\n"), "'Value' is ambiguous"),
        (format!("{both}print(parse(\"x\"))\n"), "ambiguous use of 'parse'"),
        ("import Json\nprint(Json.helper(\"x\"))\n".into(), "'helper' is inaccessible"),
        ("import Json\nprint(Json.nope)\n".into(), "module 'Json' has no member named 'nope'"),
        ("import Nope\n".into(), "no such module 'Nope'"),
    ] {
        write("App/Sources/main.swift", &program);
        same("App", &["check"], Some(error));
    }

    // Two levels of dependencies, one from git, used by a program and its
    // tests.
    let url = dir.join("Greeter").display().to_string();
    write(
        "Middle/tinyswift.toml",
        &format!(
            "[package]\r\nname = \"Middle\"\r\nversion = \"1.2.0\"\n[dependencies]\nGreeter = {{ git = \"{url}\" }}\n"
        ),
    );
    write(
        "Middle/Sources/twice.swift",
        "import Greeter\n\npublic struct Twice {\n    public let text: String\n    public init() {\n        text = greet() + \", \" + greet()\n    }\n}\n",
    );
    let manifest = |version: &str| {
        let dep = format!("Middle = {{ path = \"../Middle\", version = \"{version}\" }}");
        write("Top/tinyswift.toml", &format!("[package]\nname = \"Top\"\n\n[dependencies]\n{dep}\n"));
    };
    manifest("1.1");
    write("Top/Sources/main.swift", "import Middle\n\nprint([Twice()])\n");
    write(
        "Top/Tests/twice.swift",
        "import Middle\nimport Testing\n\n@Test func twice() {\n    #expect(Twice().text == \"hello v1, hello v1\")\n}\n",
    );
    same("Top", &["run"], Some("[Middle.Twice(text: \"hello v1, hello v1\")]"));
    same("Top", &["test"], Some("Test run with 1 test passed"));
    // A new commit changes nothing until `update`.
    greeter(2);
    git(&["commit", "-q", "-am", "v2"]);
    same("Top", &["run"], Some("hello v1"));
    same("Top", &["update"], Some("Greeter git+"));
    same("Top", &["run"], Some("hello v2"));
    manifest("~1.1");
    same("Top", &["run"], Some("dependency 'Middle' must have version ~1.1"));
}

/// The driver `exe` writes the same registry as the Rust compiler.
fn publishes_the_same(exe: &Path, dir: &Path) {
    let write = |rel: &str, text: &str| {
        let p = dir.join(rel);
        std::fs::create_dir_all(p.parent().unwrap()).unwrap();
        std::fs::write(p, text).unwrap();
    };
    write("Base/tinyswift.toml", "[package]\nname = \"Base\"\nversion = \"1.0.0-beta.2\"\nlink = [\"m\"]\n");
    write("Base/Sources/b.swift", "public let base = \"ä\"\n");
    // A path that needs a tar header's prefix field, and a file of exactly
    // one block.
    let long = format!("Base/Sources/{}/{}.swift", "d".repeat(60), "f".repeat(60));
    write(&long, &format!("//{}\n", "x".repeat(509)));
    write("Base/LICENSE", "");
    write(
        "Top/tinyswift.toml",
        "[package]\nname = \"Top\"\nversion = \"2.0.0\"\n[dependencies]\nBase = { path = \"../Base\", version = \">=1.0.0-beta, <2\" }\n",
    );
    write("Top/Sources/t.swift", "import Base\n\npublic let top = base\n");
    let publish = |compiler: &dyn Fn() -> Command, registry: &str| {
        std::fs::create_dir(dir.join(registry)).unwrap();
        let to = format!("../{registry}");
        for args in [
            &["Base", "publish", "--registry", &to][..],
            &["Top", "publish", "--registry", &to],
            &["Top", "yank", "Base", "1.0.0-beta.2", "--registry", &to],
        ] {
            let out = compiler().args(&args[1..]).current_dir(dir.join(args[0])).output().unwrap();
            assert!(out.status.success(), "{args:?}: {}", String::from_utf8_lossy(&out.stderr));
        }
        let root = dir.join(registry);
        let mut files = Vec::new();
        all_files(&root, &mut files);
        files.sort();
        files.iter().map(|f| (f.strip_prefix(&root).unwrap().to_owned(), std::fs::read(f).unwrap())).collect::<Vec<_>>()
    };
    let port = publish(&|| drive(exe, dir), "port");
    let rust = publish(&|| Command::new(env!("CARGO_BIN_EXE_tinyswift")), "rust");
    assert_eq!(port.len(), 5);
    assert!(port == rust, "the driver's registry differs from the Rust compiler's");
}

fn all_files(dir: &Path, out: &mut Vec<PathBuf>) {
    for e in std::fs::read_dir(dir).unwrap() {
        let p = e.unwrap().path();
        if p.is_dir() {
            all_files(&p, out);
        } else {
            out.push(p);
        }
    }
}

/// The sources of the compiler driver: `selfhost/driver` and what it uses.
fn driver_sources() -> Vec<PathBuf> {
    let root = Path::new(env!("CARGO_MANIFEST_DIR")).join("selfhost");
    let mut files = Vec::new();
    for dir in [root.clone(), root.join("driver")] {
        swift_files(&dir, &mut files);
    }
    // The runtime of what it compiles.
    files.retain(|f| !f.ends_with("support.swift"));
    files.sort();
    files
}

/// Runs the driver `exe`, which may not leave anything but optimizing and
/// generating code to the Rust compiler.
fn drive(exe: &Path, dir: &Path) -> Command {
    let mut c = Command::new(exe);
    c.current_dir(dir)
        .env("TINYSWIFT_BACKEND", env!("CARGO_BIN_EXE_tinyswift"))
        .env("TINYSWIFT_ONLY_PORTED", "1")
        .env("TINYSWIFT_NO_CACHE", "1");
    c
}

/// The compiler flags in a test's `// flags: ...` line.
fn flags(src: &str) -> Vec<&str> {
    let line = src.lines().find_map(|l| l.trim().strip_prefix("// flags:"));
    line.map(|f| f.split_whitespace().collect()).unwrap_or_default()
}

/// Every error of the error tests is shown as by the Rust compiler, as text
/// and as JSON.
fn shows_errors(exe: &Path, dir: &Path) {
    let mut files = Vec::new();
    swift_files(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/errors"), &mut files);
    // Wasm imports are not ported.
    files.retain(|f| !std::fs::read_to_string(f).unwrap().contains("@_extern(wasm"));
    assert!(files.len() > 250, "only {} files", files.len());
    let next = std::sync::atomic::AtomicUsize::new(0);
    std::thread::scope(|scope| {
        for _ in 0..std::thread::available_parallelism().map_or(2, |n| n.get()) {
            scope.spawn(|| {
                while let Some(file) = files.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed)) {
                    let src = std::fs::read_to_string(file).unwrap();
                    for how in ["--diagnostics=json", "--diagnostics=text"] {
                        let show = |mut c: Command| {
                            let out = c.args(["check", how]).args(flags(&src)).arg(file).output().unwrap();
                            let text = [out.stdout, b"\n---\n".to_vec(), out.stderr].concat();
                            (out.status.code(), String::from_utf8_lossy(&text).into_owned())
                        };
                        let want = show(Command::new(env!("CARGO_BIN_EXE_tinyswift")));
                        assert_eq!(show(drive(exe, dir)), want, "{how} {}", file.display());
                    }
                }
            });
        }
    });
}

/// Programs without a heap have none in C either, and what would need one is
/// an error. Hardware registers are read and written as such.
fn runs_without_a_heap(exe: &Path, dir: &Path) {
    let root = Path::new(env!("CARGO_MANIFEST_DIR"));
    let compile = |command: &str, args: &[&str], file: &Path| {
        let out = drive(exe, dir).arg(command).args(args).arg(file).output().unwrap();
        (out.status.success(), String::from_utf8_lossy(&[out.stdout, out.stderr].concat()).into_owned())
    };
    for board in ["qemu-mps2", "rp2040", "stm32f4", "esp32c6"] {
        let (ok, c) =
            compile("emit-c", &["--no-alloc"], &root.join("examples/embedded").join(board).join("main.swift"));
        assert!(ok && c.contains("*(volatile uint32_t *)(uintptr_t)("), "{board}: {c}");
        for memory in ["ts_scratch[", "ts_constants ="] {
            assert!(!c.contains(memory), "{board} uses {memory}");
        }
    }
    let blink = root.join("examples/embedded/rp2040/main.swift");
    let (ok, text) = compile("build", &["--backend=cranelift"], &blink);
    assert!(!ok && text.contains("memory-mapped registers need the C back end"), "{text}");

    let file = dir.join("heap.swift");
    for (src, want) in [
        (
            "func f() -> Int {\n    var n = 1\n    func add() { n += 1 }\n    add()\n    return n\n}\nprint(f())\n",
            "heap.swift:3:10: error: a local function that captures variables allocates memory",
        ),
        // Found in the library, and shown where the program uses it.
        ("let r = 0.5..<1.5\nprint(r)\n", "heap.swift:2:1: error: string interpolation allocates memory"),
    ] {
        std::fs::write(&file, src).unwrap();
        for command in ["check", "run"] {
            let (ok, text) = compile(command, &["--no-alloc"], &file);
            assert!(!ok && text.contains(want), "{command}: {text}");
        }
    }
    std::fs::write(&file, "var n = 1\nfunc f(_ x: inout Int) { x += n }\nf(&n)\n").unwrap();
    for backend in ["--backend=cranelift", "--backend=c"] {
        let (ok, text) = compile("run", &["--no-alloc", backend], &file);
        assert!(!ok && text.contains("overlapping accesses to 'n'"), "{backend}: {text}");
    }
}

/// Runs the run tests with the driver: in the interpreter, and from the C
/// that the ported C back end makes.
fn runs_programs(exe: &Path, dir: &Path) {
    let mut files = Vec::new();
    swift_files(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/run"), &mut files);
    files.sort();
    let check = |file: &PathBuf, how: &[&str]| {
        let name = file.file_stem().unwrap().to_str().unwrap();
        // The programs may write files.
        let work = dir.join(how[0]).join(name);
        std::fs::create_dir_all(&work).unwrap();
        let src = std::fs::read_to_string(file).unwrap();
        let directive = |key: &str| src.lines().find_map(|l| l.trim().strip_prefix(key)).map(str::trim);
        let mut run = drive(exe, &work);
        run.args(how).args(flags(&src)).arg(file).arg("--");
        run.args(directive("// args:").unwrap_or_default().split_whitespace());
        run.stdin(match std::fs::File::open(file.with_extension("in")) {
            Ok(f) => f.into(),
            Err(_) => std::process::Stdio::null(),
        });
        let out = run.output().unwrap();
        let stderr = String::from_utf8_lossy(&out.stderr);
        let want = std::fs::read_to_string(file.with_extension("out")).unwrap();
        assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{name}, compiled by the port, {how:?}: {stderr}");
        match directive("// expect-trap:") {
            Some(message) => assert!(!out.status.success() && stderr.contains(message), "{name}, {how:?}: {stderr}"),
            None => assert!(out.status.success(), "{name}, {how:?}: {stderr}"),
        }
    };
    let next = std::sync::atomic::AtomicUsize::new(0);
    std::thread::scope(|scope| {
        for _ in 0..std::thread::available_parallelism().map_or(2, |n| n.get()) {
            scope.spawn(|| {
                while let Some(file) = files.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed)) {
                    // The interpreter calls no C libraries.
                    let src = std::fs::read_to_string(file).unwrap();
                    if !flags(&src).iter().any(|f| f.starts_with("-l")) {
                        check(file, &["run-ir"]);
                    }
                    check(file, &["run", "--backend=c", "-O1"]);
                }
            });
        }
    });
}

/// Tasks compiled by the port wait for each other: natively each has its
/// own stack, and in the interpreter (and so WebAssembly) it returns. The same programs use several threads as with the Rust front
/// end.
fn tasks_suspend(exe: &Path, dir: &Path) {
    let mut files = Vec::new();
    swift_files(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/tasks"), &mut files);
    let mut any = false;
    for file in files {
        let name = file.file_stem().unwrap().to_str().unwrap();
        let threads = |c: &mut Command| {
            let out = c.arg("emit-ir").arg(&file).output().unwrap();
            assert!(out.status.success(), "{name}: {}", String::from_utf8_lossy(&out.stderr));
            out.stdout.starts_with(b"parallel\n")
        };
        let several = threads(&mut Command::new(env!("CARGO_BIN_EXE_tinyswift")));
        assert_eq!(threads(&mut drive(exe, dir)), several, "{name}: whether tasks may move");
        any |= several;
        let want = std::fs::read_to_string(file.with_extension("out")).unwrap();
        for backend in ["--backend=cranelift", "--backend=c"] {
            let out = drive(exe, dir).args(["run", backend]).arg(&file).output().unwrap();
            let err = String::from_utf8_lossy(&out.stderr);
            assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{name}, {backend}: {err}");
        }
        // Too much work for the interpreter.
        if name != "large_blocks" {
            let out = drive(exe, dir).arg("run-ir").arg(&file).output().unwrap();
            let err = String::from_utf8_lossy(&out.stderr);
            assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{name}, interpreted: {err}");
        }
    }
    assert!(any, "no task test uses several threads");
}

/// C libraries work as those of the Rust compiler do, with the same headers.
fn builds_libraries(exe: &Path, dir: &Path) {
    std::fs::create_dir_all(dir).unwrap();
    let rust = || Command::new(env!("CARGO_BIN_EXE_tinyswift"));
    let want = library::c_libraries(&rust, &[], &dir.join("rust"));
    for backend in ["cranelift", "llvm", "c"] {
        if backend == "llvm" && Command::new("clang").arg("--version").output().is_err() {
            continue;
        }
        let flag = format!("--backend={backend}");
        assert_eq!(library::c_libraries(&|| drive(exe, dir), &[&flag], &dir.join(backend)), want, "{backend}");
    }

    // A package builds to `.build`, and mistakes are reported alike.
    let same = |mut c: Command, args: &[&str], at: &Path| {
        let out = c.args(args).current_dir(at).output().unwrap();
        (out.status.code(), [out.stdout, out.stderr].map(|b| String::from_utf8_lossy(&b).into_owned()))
    };
    let package = dir.join("package");
    std::fs::create_dir_all(package.join("Sources")).unwrap();
    std::fs::write(package.join("tinyswift.toml"), "[package]\nname = \"my-lib\"\n").unwrap();
    std::fs::write(package.join("Sources/a.swift"), "let base = [40]\n").unwrap();
    std::fs::write(package.join("Sources/b.swift"), "@_cdecl(\"answer\") func f() -> Int { base[0] + 2 }\n").unwrap();
    std::fs::write(dir.join("top.swift"), "var x = 1\n@_cdecl(\"f\") func f() {}\n").unwrap();
    std::fs::write(dir.join("none.swift"), "func f() {}\n").unwrap();
    let header = |c: Command| {
        let built = same(c, &["build", "--emit-library"], &package);
        assert_eq!(built.0, Some(0), "{built:?}");
        let header = package.join(".build/my-lib.h");
        let text = std::fs::read_to_string(&header).unwrap();
        std::fs::rename(&header, package.join("my-lib.h")).unwrap();
        text
    };
    assert_eq!(header(rust()), header(drive(exe, dir)));
    let app = "#include \"my-lib.h\"\nint main(void) { return (int)answer(); }\n";
    std::fs::write(package.join("app.c"), app).unwrap();
    let cc = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let args = ["app.c", ".build/libmy-lib.a", "-lm", "-lpthread", "-o", "app"];
    assert!(Command::new(cc).args(args).current_dir(&package).status().unwrap().success());
    assert_eq!(Command::new(package.join("app")).status().unwrap().code(), Some(42));
    for (file, how) in [("top.swift", "text"), ("top.swift", "json"), ("none.swift", "text")] {
        let how = format!("--diagnostics={how}");
        let args = ["build", "--emit-library", how.as_str(), file];
        assert_eq!(same(drive(exe, dir), &args, dir), same(rust(), &args, dir), "{args:?}");
    }
    let run = same(drive(exe, dir), &["run", "--emit-library", "none.swift"], dir);
    assert_eq!(run, (Some(2), [String::new(), "error: '--emit-library' works with 'build'\n".into()]));
}

/// The command line tool written in tinyswift builds itself: the copy that
/// it builds makes the same executable of its sources again, and compiles
/// the run tests.
#[test]
fn ported_compiler_builds_itself() {
    let dir = work_dir("driver");
    let first = dir.join("first");
    let sources = driver_sources();
    let build = |command: &mut Command, to: &Path| {
        let out = command.args(["build", "--backend=cranelift"]).args(&sources).arg("-o").arg(to).output().unwrap();
        assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
    };
    build(&mut Command::new(env!("CARGO_BIN_EXE_tinyswift")), &first);
    let (second, third) = (dir.join("second"), dir.join("third"));
    build(&mut drive(&first, &dir), &second);
    build(&mut drive(&second, &dir), &third);
    // Not `assert_eq`, which would print megabytes. Linkers on macOS sign
    // executables with their names, so there the code is compared.
    if cfg!(target_os = "linux") {
        let same = std::fs::read(&second).unwrap() == std::fs::read(&third).unwrap();
        assert!(same, "the port, built by itself, compiles itself differently");
    }
    runs_programs(&second, &dir);
    tasks_suspend(&second, &dir);
    runs_without_a_heap(&second, &dir);

    let leaks = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/selfhost_leaks.swift");
    let out = drive(&second, &dir).arg("run-ir").arg(leaks).env("TINYSWIFT_DEBUG_ARC", "1").output().unwrap();
    let stderr = String::from_utf8_lossy(&out.stderr);
    assert!(out.status.success() && stderr.contains(" 0 live objects"), "{stderr}");

    // Two files of a module, each with its own private declarations.
    let private = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/access/private");
    let files = [private.join("store.swift"), private.join("main.swift")];
    let out = drive(&second, &dir).arg("run-ir").args(files).output().unwrap();
    let want = std::fs::read_to_string(private.join("main.out")).unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), want, "{}", String::from_utf8_lossy(&out.stderr));

    shows_errors(&second, &dir);
    uses_the_driver(&second, &dir);
    formats_the_same(&second, &dir.join("format"));
    serves_editors_the_same(&second, &dir.join("editor"));
    serves_agents_the_same(&second, &dir.join("agent"));
    imports_headers_the_same(&second, &dir.join("headers"));
    builds_libraries(&second, &dir.join("library"));
    builds_dependencies(&second, &dir);
    registry::package_registry(&|| drive(&second, &dir), &dir.join("registry"));
    publishes_the_same(&second, &dir.join("publish"));
    let _ = std::fs::remove_dir_all(&dir);
}

/// `fmt` does what the Rust compiler's does: to the corpus with its
/// indentation, line ends and spaces changed, to files with mistakes, and
/// for each way to call it.
fn formats_the_same(exe: &Path, dir: &Path) {
    let messes: [fn(&str) -> String; 4] = [
        |src| src.lines().map(|l| format!("  {} \n", l.trim())).collect(),
        |src| src.replace('\n', "\r\n"),
        |src| src.replace(" {", "{").replace(" = ", "  =  ").replace(", ", ",").replace(": ", " :"),
        // Mostly programs that do not lex.
        |src| src.replacen(") ", "\"\\é", 1).trim_end().to_string(),
    ];
    let dirs = [dir.join("rust"), dir.join("port")];
    let mut names = Vec::new();
    for (i, file) in corpus().iter().enumerate() {
        let src = std::fs::read_to_string(file).unwrap();
        // The port's own sources are large: one mess for each.
        for (k, mess) in messes.iter().enumerate().filter(|(k, _)| src.len() < 20_000 || i % messes.len() == *k) {
            let name = format!("{k}/{i}.swift");
            for d in &dirs {
                let to = d.join("Sources").join(&name);
                std::fs::create_dir_all(to.parent().unwrap()).unwrap();
                std::fs::write(to, mess(&src)).unwrap();
            }
            names.push(name);
        }
    }
    for d in &dirs {
        std::fs::write(d.join("tinyswift.toml"), "[package]\nname = \"f\"\n").unwrap();
    }
    let same = |args: &[&str], input: &str| {
        let (rust, port) = (Command::new(env!("CARGO_BIN_EXE_tinyswift")), drive(exe, dir));
        let [rust, port] = [(rust, &dirs[0]), (port, &dirs[1])].map(|(mut command, d)| {
            std::fs::write(d.join("input"), input).unwrap();
            let input = std::fs::File::open(d.join("input")).unwrap();
            command.arg("fmt").args(args).current_dir(d).stdin(input).output().unwrap()
        });
        let text = |b: &[u8]| String::from_utf8_lossy(b).into_owned();
        assert_eq!(text(&port.stdout), text(&rust.stdout), "fmt {args:?}");
        assert_eq!(text(&port.stderr), text(&rust.stderr), "fmt {args:?}");
        assert_eq!(port.status.code(), rust.status.code(), "fmt {args:?}");
        port.status.code().unwrap()
    };
    assert_eq!(same(&["-"], "func f(x:Int)->Int{\nreturn x*2 // double\n}\n"), 0);
    assert_eq!(same(&["-"], "let s = \"abc"), 1);
    assert_eq!(same(&["--check", "."], ""), 1);
    assert_eq!(same(&["--frobnicate"], ""), 2);
    assert_eq!(same(&["missing.swift"], ""), 2);
    for d in &dirs {
        std::fs::write(d.join("latin1.swift"), b"let a = \"\xe9\"\n").unwrap();
    }
    assert_eq!(same(&["latin1.swift"], ""), 2);
    // The files that do not lex.
    assert_eq!(same(&[], ""), 1);
    let mut formatted = 0;
    for name in &names {
        let [rust, port] = [&dirs[0], &dirs[1]].map(|d| std::fs::read(d.join("Sources").join(name)).unwrap());
        assert!(rust == port, "{name} is formatted differently");
        formatted += usize::from(!name.starts_with('3'));
    }
    assert!(formatted > 1000, "only {formatted} files formatted");
}

/// The messages of an editor to a language server.
struct Editor {
    messages: Vec<String>,
}

impl Editor {
    fn send(&mut self, method: &str, params: String) {
        let id = self.messages.len();
        self.messages.push(format!(r#"{{"jsonrpc":"2.0","id":{id},"method":"{method}","params":{params}}}"#));
    }

    /// A request about `line` and `column` of `uri`.
    fn ask(&mut self, method: &str, uri: &str, line: usize, column: usize) {
        let more = if method == "rename" { r#","newName":"renamed""# } else { "" };
        self.send(
            &format!("textDocument/{method}"),
            format!(r#"{{"textDocument":{{"uri":"{uri}"}},"position":{{"line":{line},"character":{column}}}{more}}}"#),
        );
    }

    /// Opens `text` as `uri` and asks about up to `count` of its words; then
    /// cuts a word off in the middle, and with `rest` false all that follows.
    fn edit(&mut self, uri: &str, text: &str, count: usize, rest: bool) {
        let string = |s: &str| tinyswift::json::Json::str(s).to_string();
        self.send(
            "textDocument/didOpen",
            format!(r#"{{"textDocument":{{"uri":"{uri}","version":1,"text":{}}}}}"#, string(text)),
        );
        for method in ["documentSymbol", "formatting", "codeAction"] {
            self.ask(method, uri, 0, 0);
        }
        let mut words = Vec::new();
        for (line, l) in text.lines().enumerate() {
            let (mut column, mut before) = (0, ' ');
            for c in l.chars() {
                if (c.is_alphanumeric() || c == '_') && !(before.is_alphanumeric() || before == '_') {
                    words.push((line, column));
                }
                before = c;
                column += c.len_utf16();
            }
        }
        for (i, &(line, column)) in words.iter().step_by((words.len() / count).max(1)).enumerate() {
            self.ask("hover", uri, line, column);
            self.ask(["definition", "references", "rename"][i % 3], uri, line, column);
            self.ask("completion", uri, line, column + i % 2);
        }
        let mut end = text.len() * 2 / 3;
        while !text.is_char_boundary(end) || !text[..end].ends_with(char::is_alphanumeric) && end > 0 {
            end -= 1;
        }
        let half = &text[..end];
        let after = if rest { text[end..].trim_start_matches(|c: char| c.is_alphanumeric()) } else { "" };
        let edited = string(&format!("{half}{after}"));
        self.send(
            "textDocument/didChange",
            format!(r#"{{"textDocument":{{"uri":"{uri}","version":2}},"contentChanges":[{{"text":{edited}}}]}}"#),
        );
        let last = half.rsplit('\n').next().unwrap_or("");
        let column = last.chars().map(char::len_utf16).sum();
        self.ask("completion", uri, half.matches('\n').count(), column);
        self.ask("codeAction", uri, 0, 0);
        self.ask("didClose", uri, 0, 0);
    }
}

/// `lsp` answers an editor as the Rust compiler does: about each file of the
/// corpus, a package with a dependency and tests, and messages with mistakes.
fn serves_editors_the_same(exe: &Path, dir: &Path) {
    std::fs::create_dir_all(dir).unwrap();
    let same = |name: &str, input: &[u8]| {
        let path = dir.join(name);
        std::fs::write(&path, input).unwrap();
        let serve = |mut command: Command| {
            let out = command.arg("lsp").stdin(std::fs::File::open(&path).unwrap()).output().unwrap();
            let text = |b: &[u8]| String::from_utf8_lossy(b).into_owned();
            (text(&out.stdout), text(&out.stderr), out.status.code())
        };
        let want = serve(Command::new(env!("CARGO_BIN_EXE_tinyswift")));
        let got = serve(drive(exe, dir));
        // Message by message, which are long.
        let split = |s: &str| s.split("Content-Length: ").map(String::from).collect::<Vec<_>>();
        for (a, b) in split(&got.0).iter().zip(split(&want.0)) {
            assert_eq!(*a, b, "{name}");
        }
        assert_eq!((got.1, got.2), (want.1, want.2), "{name}");
        assert_eq!(got.0.len(), want.0.len(), "{name}");
        want.0.matches("Content-Length: ").count()
    };
    let session = |name: &str, editor: Editor| {
        let sent = editor.messages.len();
        let text: String = editor.messages.iter().map(|m| format!("Content-Length: {}\r\n\r\n{m}", m.len())).collect();
        assert!(same(name, text.as_bytes()) >= sent, "{name}: messages without a reply");
        sent
    };

    let mut files: Vec<(PathBuf, String)> =
        corpus().into_iter().map(|f| (f.clone(), std::fs::read_to_string(f).unwrap())).collect();
    files.retain(|(_, text)| text.len() < 60_000);
    assert!(files.len() > 500, "only {} files", files.len());
    let sent = std::sync::atomic::AtomicUsize::new(0);
    std::thread::scope(|scope| {
        for (i, part) in files.chunks(files.len() / 8 + 1).enumerate() {
            let (session, sent) = (&session, &sent);
            scope.spawn(move || {
                let mut editor = Editor { messages: Vec::new() };
                editor.send("initialize", r#"{"capabilities":{}}"#.into());
                for (f, text) in part {
                    editor.edit(&format!("file:///nowhere/{}", f.file_name().unwrap().display()), text, 12, false);
                }
                sent.fetch_add(session(&format!("corpus{i}"), editor), std::sync::atomic::Ordering::Relaxed);
            });
        }
    });
    let sent = sent.into_inner();
    assert!(sent > 15_000, "only {sent} messages");

    // Packages: the same name in two modules, private names, unsaved text
    // and test files.
    let sources = [
        ("shapes/tinyswift.toml", "[package]\nname = \"shapes\"\n"),
        (
            "shapes/Sources/a.swift",
            "public struct Point {\n    public var x: Int\n    public init(x: Int) { self.x = x }\n}\n\
             public func area(_ p: Point) -> Int { return p.x * helper() }\nfunc helper() -> Int { return 2 }\n",
        ),
        ("app/tinyswift.toml", "[package]\nname = \"my-app\"\n[dependencies]\nshapes = { path = \"../shapes\" }\n"),
        (
            "app/Sources/main.swift",
            "import shapes\nlet p = shapes.Point(x: 1)\nlet q = Point(name: \"é😀\", age: 3)\n\
             print(area(p), q.name, p.x, limit)\nlet w = q; print(w.older.name)\n",
        ),
        (
            "app/Sources/point.swift",
            "struct Point {\n    let name: String\n    var age: Int\n    static let zero = Point(name: \"\", age: 0)\n    \
             var older: Point {\n        get { return Point(name: name, age: age + 1) }\n        set { age = newValue.age; }\n    \
             }\n    typealias Id = Int\n    enum Kind { case a(Int), b }\n}\n\
             private func helper() -> Int { return 1 }\nlet limit = helper()\n\
             final class Cache {\n    lazy var value: Int = 7 * 6\n    deinit { print(\"bye\") }\n}\n\
             extension Point: Equatable {\n    static func == (a: Point, b: Point) -> Bool { return a.age == b.age }\n}\n",
        ),
        (
            "app/Tests/a b.swift",
            "import Testing\n@testable import my_app\n@Test func ages() {\n    let p = Point(name: \"a\", age: 1)\n    \
             #expect(p.older.age == 2)\n    #expect(limit == 1)\n}\n",
        ),
        ("app/Tests/b.swift", "import Testing\n@Test(\"more\") func more() throws { #expect([1, 2].count == 2) }\n"),
    ];
    for (name, text) in sources {
        let path = dir.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    let root = dir.canonicalize().unwrap();
    let mut editor = Editor { messages: Vec::new() };
    let files: Vec<(String, &str)> = sources
        .iter()
        .filter(|(name, _)| name.ends_with(".swift"))
        .map(|(name, text)| (format!("file://{}/{}", root.display(), name.replace(' ', "%20")), *text))
        .collect();
    // The rest of a file stays: the Rust compiler reads on in the next file
    // where a `}` is missing.
    for (uri, text) in &files {
        editor.edit(uri, text, 1000, true);
    }
    // An error in one open document while another is edited.
    let open = |editor: &mut Editor, uri: &str, text: &str| {
        let text = tinyswift::json::Json::str(text);
        editor.send("textDocument/didOpen", format!(r#"{{"textDocument":{{"uri":"{uri}","text":{text}}}}}"#));
        editor.ask("codeAction", uri, 0, 0);
    };
    open(&mut editor, &files[2].0, &files[2].1.replace("limit = helper", "limit: String = helper"));
    open(&mut editor, &files[1].0, files[1].1);
    open(&mut editor, &files[1].0, "let n = 1\nn = 2\n");
    open(&mut editor, &files[2].0, files[2].1);
    editor.ask("didSave", &files[1].0, 0, 0);
    session("package", editor);

    let message = |m: &str| format!("Content-Length: {}\r\n\r\n{m}", m.len());
    let odd = [
        "\r\nContent-Type: x\r\nContent-Length:   35 \r\n\r\n{\"id\": 1.5e1, \"method\": \"shutdown\"}".to_string(),
        message("{\"id\":"),
        message("[1, 2]"),
        message(r#"{"id":"\u00e9\ud83d\ude00\r\u0001\/","method":"nothing"}"#),
        message(r#"{"id":null,"method":"$/cancelRequest"}"#),
        message(r#"{"id":[true,{"a":-0.5}],"method":"x","params":{"textDocument":{}}}"#),
        message(r#"{"id":2,"method":"textDocument/hover","params":{"textDocument":{"uri":"file:///nowhere.swift"}}}"#),
        message(r#"{"method":"exit"}"#),
        message(r#"{"id":3,"method":"shutdown"}"#),
    ];
    assert_eq!(same("odd", odd.concat().as_bytes()), 5);
    same("empty", b"");
    same("cut", b"Content-Length: 40\r\n\r\n{\"id\":1");
}

/// `mcp` answers an agent as the Rust compiler does: each tool on each
/// program of the corpus and on packages, and messages with mistakes.
fn serves_agents_the_same(exe: &Path, dir: &Path) {
    use tinyswift::json::Json;
    std::fs::create_dir_all(dir).unwrap();
    // The replies, once for both.
    let same = |name: &str, input: &[u8]| -> Vec<String> {
        let path = dir.join(name);
        std::fs::write(&path, input).unwrap();
        let serve = |mut command: Command| {
            let input = std::fs::File::open(&path).unwrap();
            let out = command.current_dir(dir).arg("mcp").stdin(input).output().unwrap();
            let text = |b: &[u8]| String::from_utf8_lossy(b).into_owned();
            (text(&out.stdout), text(&out.stderr), out.status.code())
        };
        let want = serve(Command::new(env!("CARGO_BIN_EXE_tinyswift")));
        let got = serve(drive(exe, dir));
        for (a, b) in got.0.lines().zip(want.0.lines()) {
            assert_eq!(a, b, "{name}");
        }
        assert_eq!((got.1, got.2), (want.1, want.2), "{name}");
        assert_eq!(got.0.len(), want.0.len(), "{name}");
        want.0.lines().map(String::from).collect()
    };
    let call = |tool: &str, arguments: Vec<(&str, Json)>| {
        let params = Json::obj(vec![("name", Json::str(tool)), ("arguments", Json::obj(arguments))]);
        let method = Json::str("tools/call");
        format!("{}\n", Json::obj(vec![("id", Json::num(1)), ("method", method), ("params", params)]))
    };

    let programs = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/run");
    let mut messages = Vec::new();
    for f in corpus() {
        let text = std::fs::read_to_string(&f).unwrap();
        if text.len() > 60_000 {
            continue;
        }
        let path = || vec![("path", Json::str(f.display().to_string()))];
        messages.push(call("format", vec![("source", Json::str(text.as_str()))]) + &call("check", path()));
        if f.starts_with(&programs) {
            messages.push(call("run", path()));
        }
    }
    assert!(messages.len() > 650, "only {} files and programs", messages.len());
    std::thread::scope(|scope| {
        for i in 0..8 {
            let part: String = messages.iter().skip(i).step_by(8).map(String::as_str).collect();
            let same = &same;
            scope.spawn(move || same(&format!("corpus{i}"), part.as_bytes()));
        }
    });

    // A package with a dependency, tests that pass and one that fails.
    let files = [
        ("shapes/tinyswift.toml", "[package]\nname = \"shapes\"\n"),
        ("shapes/Sources/a.swift", "public func area(_ w: Int, _ h: Int) -> Int { return w * h }\n"),
        ("app/tinyswift.toml", "[package]\nname = \"my-app\"\n[dependencies]\nshapes = { path = \"../shapes\" }\n"),
        ("app/Sources/main.swift", "import shapes\nprint(area(2, 3), twice(4))\n"),
        ("app/Sources/twice.swift", "func twice(_ x: Int) -> Int { return x * 2 }\n"),
        (
            "app/Tests/a.swift",
            "import Testing\n@testable import my_app\n@Test func doubles() { #expect(twice(2) == 4) }\n",
        ),
        ("failing/tinyswift.toml", "[package]\nname = \"failing\"\n"),
        ("failing/Sources/a.swift", "let limit = 3\n"),
        ("failing/Tests/a.swift", "import Testing\n@Test func small() { #expect(limit < 3) }\n"),
        ("wrong/tinyswift.toml", "[package]\nname = \"wrong\"\n"),
        ("wrong/Sources/a.swift", "let limit: String = 3\n"),
        ("wrong/Tests/a.swift", "import Testing\n@Test func small( { }\n"),
        ("manifest/tinyswift.toml", "[package]\nnme = \"x\"\n"),
        ("bare/tinyswift.toml", "[package]\nname = \"bare\"\n"),
    ];
    for (name, text) in files {
        let path = dir.join(name);
        std::fs::create_dir_all(path.parent().unwrap()).unwrap();
        std::fs::write(path, text).unwrap();
    }
    std::fs::write(dir.join("bytes.swift"), b"let x = \"\xff\"\n").unwrap();
    let mut messages = String::new();
    for tool in ["check", "run", "test", "format"] {
        for path in ["app", "./app/", "failing", "wrong", "manifest", "bare", ".", "", "nowhere", "bytes.swift"] {
            messages += &call(tool, vec![("path", Json::str(path))]);
        }
        messages += &call(tool, vec![("path", Json::str("./app/Sources/twice.swift"))]);
        messages += &call(tool, vec![]);
        messages += &call(tool, vec![("source", Json::str("let x=1 +2\nprint(x)\nfatalError(\"a\\nb\")"))]);
        messages += &call(tool, vec![("source", Json::Null), ("path", Json::num(3))]);
    }
    // The program's own limits: no files, no input and no arguments.
    let program = "import Foundation\nprint(CommandLine.arguments, readLine() ?? \"none\")\n\
                   print(FileManager.default.fileExists(atPath: \"app/tinyswift.toml\"), terminator: \"\")\n";
    messages += &call("run", vec![("source", Json::str(program))]);
    // (A limit that is no whole number is ignored.)
    for (steps, source) in
        [(-5.0, "while true {}"), (100_000.0, "print(1)\nwhile true {}"), (1e30, "print(1)"), (0.5, "print(1)")]
    {
        messages += &call("run", vec![("source", Json::str(source)), ("max_steps", Json::num(steps))]);
    }
    let replies = same("packages", messages.as_bytes());
    assert_eq!(replies.len(), messages.lines().count());
    let holds = |text: &str| replies.iter().any(|r| r.contains(text));
    assert!(holds("6 8\\n[exit status 0]") && holds("with 1 test passed.") && holds("failed with 1 issue"));
    assert!(holds("[\\\"main\\\"] none\\nfalse\\n[exit status 0]") && holds("(step limit reached)"), "{replies:#?}");

    let odd = [
        r#"{"jsonrpc":"2.0","id":0,"method":"initialize","params":{"protocolVersion":"2024-11-05"}}"#,
        r#"{"id":1234567890123456,"method":"initialize","params":{"protocolVersion":"1999-01-01"}}"#,
        r#"{"id":"\u00e9\ud83d\ude00\r\u0001\/","method":"tools/list"}"#,
        r#"{"method":"notifications/initialized"}"#,
        "",
        " \t ",
        r#" {"id":[null,{"a":-0.5}],"method":"ping"} "#,
        "[1, 2]",
        r#"{"id":1,"method":"tools/call","params":{"name":"nope"}}"#,
        r#"{"id":1,"method":"tools/call"}"#,
        r#"{"id":1,"method":"nope"}"#,
        r#"{"id":1"#,
        r#"{"id" 1}"#,
        r#"{"id":1]"#,
        "{1:2}",
        "[1 2]",
        "[1,",
        "nul",
        "1.2.3",
        "x",
        "{} {}",
        r#""\u12g4""#,
        r#""\u12"#,
        r#""a"#,
        r#""a\"#,
    ];
    assert_eq!(same("odd", odd.join("\r\n").as_bytes()).len(), 21);
    same("empty", b"");
    assert_eq!(same("bytes", b"{\"id\":1,\"method\":\"ping\"}\n\"\xff\"\n{\"id\":2}\n").len(), 1);

    // The Rust compiler answers for programs that are not ported.
    let input = dir.join("wasm");
    let program = "@_extern(wasm, module: \"m\", name: \"f\") func f() -> Int32\nprint(1)\n";
    let check = call("check", vec![("source", Json::str(program))]);
    std::fs::write(&input, format!("{check}{check}")).unwrap();
    let serve = |mut command: Command| {
        let out = command.arg("mcp").stdin(std::fs::File::open(&input).unwrap()).output().unwrap();
        String::from_utf8(out.stdout).unwrap()
    };
    let want = serve(Command::new(env!("CARGO_BIN_EXE_tinyswift")));
    assert_eq!(serve(drive(exe, dir)).matches("not ported yet").count(), 2);
    let mut command = drive(exe, dir);
    command.env_remove("TINYSWIFT_ONLY_PORTED");
    assert_eq!(serve(command), want);
    assert_eq!(want.matches("No errors.").count(), 2, "{want}");
}

/// `import-c` does what the Rust compiler's does: to the headers of
/// `tests/cheader` and of the system, and to headers with mistakes.
fn imports_headers_the_same(exe: &Path, dir: &Path) {
    std::fs::create_dir_all(dir).unwrap();
    let mut headers = Vec::new();
    all_files(&Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/cheader"), &mut headers);
    headers.retain(|f| f.extension().is_some_and(|e| e == "h"));
    headers.sort();
    assert!(headers.len() >= 6, "only {} headers", headers.len());
    let mut calls: Vec<Vec<String>> = Vec::new();
    // Each header, as it is and with a token removed, doubled or replaced.
    let broken = ["(", ")", "{", "}", ";", "*", "struct", "\"", "/*", "é", "\n#define Z 07\n"];
    for (i, h) in headers.iter().enumerate() {
        let src = std::fs::read_to_string(h).unwrap();
        let path = h.to_str().unwrap().to_string();
        calls.push(vec![path.clone()]);
        calls.push(vec!["--no-cpp".into(), path]);
        let words: Vec<&str> = src.split_inclusive([' ', '(', ')', ';', ',', '\n']).collect();
        for k in 0..12 {
            let mut words = words.clone();
            let at = (k * 7919 + i * 31) % words.len();
            match k % 3 {
                0 => drop(words.remove(at)),
                1 => words.insert(at, words[at]),
                _ => words[at] = broken[(k + i) % broken.len()],
            }
            let name = format!("{i}-{k}.h");
            std::fs::write(dir.join(&name), words.concat()).unwrap();
            calls.push(if k % 2 == 0 { vec![name] } else { vec!["--no-cpp".into(), name] });
        }
    }
    for system in ["math.h", "stdlib.h", "string.h", "time.h"] {
        let path = format!("/usr/include/{system}");
        if Path::new(&path).exists() {
            calls.push(vec![path]);
        }
    }
    // Ways to call it.
    let values = Path::new(env!("CARGO_MANIFEST_DIR")).join("tests/cheader/values/values.h");
    let values = values.to_str().unwrap().to_string();
    calls.push(vec!["-DWIDE=1".into(), "-I.".into(), values.clone()]);
    std::fs::write(dir.join("latin1.h"), b"int f(void); // \xe9\n").unwrap();
    for wrong in [&["latin1.h"][..], &["missing.h"], &[], &["-o"], &["--frobnicate", "a.h"], &["a.h", "b.h"]] {
        calls.push(wrong.iter().map(|a| a.to_string()).collect());
    }
    calls.push(vec![values.clone(), "-o".into(), "no/such/place.swift".into()]);
    let next = std::sync::atomic::AtomicUsize::new(0);
    std::thread::scope(|scope| {
        for _ in 0..std::thread::available_parallelism().map_or(2, |n| n.get()) {
            scope.spawn(|| {
                while let Some(args) = calls.get(next.fetch_add(1, std::sync::atomic::Ordering::Relaxed)) {
                    let show = |mut c: Command| {
                        let out = c.arg("import-c").args(args).current_dir(dir).output().unwrap();
                        let text = [out.stdout, b"\n---\n".to_vec(), out.stderr].concat();
                        (out.status.code(), String::from_utf8_lossy(&text).into_owned())
                    };
                    let want = show(Command::new(env!("CARGO_BIN_EXE_tinyswift")));
                    assert!(matches!(want.0, Some(0..=2)), "{args:?}: {}", want.1);
                    assert_eq!(show(drive(exe, dir)), want, "{args:?}");
                }
            });
        }
    });
    // To a file, which compiles.
    let out = drive(exe, dir).args(["import-c", &values, "-o", "values.swift"]).output().unwrap();
    assert!(out.status.success() && out.stdout.is_empty(), "{}", String::from_utf8_lossy(&out.stderr));
    let out = drive(exe, dir).args(["check", "values.swift"]).output().unwrap();
    assert!(out.status.success(), "{}", String::from_utf8_lossy(&out.stderr));
}

/// Packages, options and mistakes, as someone at a terminal uses them.
fn uses_the_driver(exe: &Path, dir: &Path) {
    let run = |dir: &Path, args: &[&str]| {
        let out = drive(exe, dir).args(args).output().unwrap();
        let text = |b: &[u8]| String::from_utf8_lossy(b).into_owned();
        (out.status.code().unwrap_or(-1), text(&out.stdout), text(&out.stderr))
    };
    let (code, _, err) = run(dir, &["new", "my-app"]);
    assert!(code == 0 && err == "Created package 'my-app' in my-app\n", "{err}");
    let app = dir.join("my-app");
    assert_eq!(run(&app, &["run"]), (0, "Hello, world!\n".into(), String::new()));
    assert_eq!(run(&app, &["build"]).0, 0);
    let out = Command::new(app.join(".build/my-app")).output().unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), "Hello, world!\n");
    assert!(run(dir, &["new", "my-app"]).2.contains("'my-app' already exists and is not empty"));

    // Test runs report as those of the Rust compiler do.
    let same = |args: &[&str]| {
        let out = Command::new(env!("CARGO_BIN_EXE_tinyswift")).args(args).current_dir(&app).output().unwrap();
        let (code, text, err) = run(&app, args);
        assert_eq!(text, String::from_utf8_lossy(&out.stdout), "{args:?}: {err}");
        assert_eq!(Some(code), out.status.code(), "{args:?}: {err}");
        assert_eq!(err, String::from_utf8_lossy(&out.stderr), "{args:?}");
        code
    };
    assert_eq!(same(&["test"]), 0);
    assert_eq!(same(&["test", "--backend=c"]), 0);
    let more = "import Testing\n\nstruct Oops: Error {}\n@Test(\"adds \\\"up\\\"\") func adds() { #expect(1 + 1 == 3 ) }\n\
                @Test func fails() throws { throw Oops() }\n";
    std::fs::write(app.join("Tests/more.swift"), more).unwrap();
    assert_eq!(same(&["test"]), 1);
    assert_eq!(same(&["test", "--backend=c"]), 1);

    for name in ["checks", "suites", "waiting", "classes"] {
        let file = Path::new(env!("CARGO_MANIFEST_DIR")).join(format!("tests/testing/{name}.swift"));
        assert_eq!(same(&["test", file.to_str().unwrap()]), 1);
    }

    // The C of a program is one file that any C compiler for the machine takes.
    assert_eq!(run(&app, &["emit-c", "-o", "app.c"]), (0, String::new(), String::new()));
    let c = std::fs::read_to_string(app.join("app.c")).unwrap();
    assert_eq!(run(&app, &["emit-c"]), (0, c, String::new()));
    let cc = std::env::var("CC").unwrap_or_else(|_| "cc".into());
    let built = Command::new(cc).args(["-w", "app.c", "-lm", "-o", "from-c"]).current_dir(&app).status().unwrap();
    assert!(built.success());
    let out = Command::new(app.join("from-c")).output().unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), "Hello, world!\n");
    assert_eq!(run(&app, &["emit-c", "-o", "no/such/place.c"]).0, 1);

    // Lines may end as on Windows.
    std::fs::write(app.join("Sources/greeting.swift"), "func greeting(for n: String) -> String {\r\n    nme\r\n}\r\n")
        .unwrap();
    assert_eq!(same(&["check"]), 1);

    // What is left open in one file is an error at its end.
    for open in
        ["struct A {\n    func f() {\n    }\n", "struct A {\n    func f() {", "let x = [1,\n", "let x = 1 /* one\n", ""]
    {
        std::fs::write(app.join("Sources/greeting.swift"), open).unwrap();
        for how in ["--diagnostics=text", "--diagnostics=json"] {
            assert_eq!(same(&["check", how]), 1, "{open:?}");
        }
    }

    // Mistakes in a program, in the manifest and on the command line.
    std::fs::write(app.join("Sources/greeting.swift"), "func greeting(for n: String) -> String {\n    nme\n}\n")
        .unwrap();
    assert_eq!(same(&["check"]), 1);
    // As JSON, on the standard output.
    assert_eq!(same(&["check", "--diagnostics=json"]), 1);
    assert_eq!(same(&["run", "--diagnostics=json"]), 1);
    assert_eq!(same(&["test", "--diagnostics=json"]), 1);
    assert_eq!(same(&["check", "--diagnostics=json", "--diagnostics=text"]), 1);
    let (_, json, err) = run(&app, &["check", "--diagnostics=json"]);
    assert!(
        json.starts_with('{') && json.contains("\"line\":2,\"column\":5,\"endLine\":2,\"endColumn\":8"),
        "{json}{err}"
    );
    assert_eq!(same(&["run", "--frobnicate"]), 2);
    assert_eq!(same(&["build", "--backend=x"]), 2);
    std::fs::write(app.join("tinyswift.toml"), "[package]\nname = \"a b\"\n").unwrap();
    assert_eq!(same(&["check"]), 2);

    let task = dir.join("task.swift");
    std::fs::write(&task, "let t = Task { 41 + 1 }\nprint(await t.value)\n").unwrap();
    assert_eq!(run(dir, &["run", "task.swift"]), (0, "42\n".into(), String::new()));

    // Tasks that wait for sockets (in a copy, for the package's `.build`).
    let net = dir.join("Net");
    let from = Path::new(env!("CARGO_MANIFEST_DIR")).join("packages/Net");
    for part in ["Sources", "Tests"] {
        std::fs::create_dir_all(net.join(part)).unwrap();
        for f in std::fs::read_dir(from.join(part)).unwrap() {
            let f = f.unwrap();
            std::fs::copy(f.path(), net.join(part).join(f.file_name())).unwrap();
        }
    }
    std::fs::copy(from.join("tinyswift.toml"), net.join("tinyswift.toml")).unwrap();
    for backend in ["--backend=cranelift", "--backend=c"] {
        let (code, out, err) = run(&net, &["test", backend]);
        assert!(code == 0 && out.contains(" passed."), "{backend}: {out}{err}");
    }

    // Without TINYSWIFT_ONLY_PORTED, the Rust compiler does the rest.
    std::fs::write(dir.join("plain.tir"), "func @main() -> () {\nb0:\n    print \"42\\n\"\n    return\n}\n").unwrap();
    let args = ["run", "--backend=cranelift", "plain.tir"];
    assert!(run(dir, &args).2.contains("not ported yet: tinyIR files"));
    let out = drive(exe, dir).env_remove("TINYSWIFT_ONLY_PORTED").args(args).output().unwrap();
    assert_eq!(String::from_utf8_lossy(&out.stdout), "42\n", "{}", String::from_utf8_lossy(&out.stderr));
}

#[test]
fn ported_parser_agrees_on_functions() {
    // The source text of every function and method in the corpus.
    let mut snippets = BTreeSet::new();
    for f in corpus() {
        let src = std::fs::read_to_string(&f).unwrap();
        let Ok(program) = lex(&src).and_then(tinyswift::parser::parse) else { continue };
        let mut funcs: Vec<&FuncDecl> = Vec::new();
        for item in &program.items {
            match item {
                Item::Func(f) => funcs.push(f),
                Item::Struct(s) => funcs.extend(&s.methods),
                Item::Enum(e) => funcs.extend(&e.methods),
                Item::Extension(e) => funcs.extend(&e.methods),
                _ => {}
            }
        }
        // Methods too: ordinary and static ones parse the same at the top level.
        for f in funcs.into_iter().filter(|f| matches!(f.kind, FuncKind::Normal | FuncKind::Static)) {
            if let Some(text) = src.get(f.span.start..f.span.end)
                && text.starts_with("func")
                && !text.lines().any(|l| l == "@@@@")
            {
                snippets.insert(text.to_string());
            }
        }
    }
    let want: Vec<(String, Option<String>)> = snippets
        .into_iter()
        .filter_map(|s| {
            let program = parse_text(&s)?;
            let items = file_sexpr(&program);
            Some((s, items))
        })
        .collect();
    let texts: Vec<String> = want.iter().map(|w| w.0.clone()).collect();
    let got = run_port("items", Some("--items"), &texts);
    let compared = compare(&want, &got);
    assert!(compared > 400, "only {compared} functions compared");
}

/// The statements in `text`, parsed by the compiler's parser as a
/// function body.
fn parse_stmts(text: &str) -> Option<Block> {
    let program = parse_text(&format!("func __f() {{\n{text}\n}}\n"))?;
    match <[Item; 1]>::try_from(program.items).ok()? {
        [Item::Func(f)] => Some(f.body),
        _ => None,
    }
}

/// Runs the ported parser on `snippets`, in the given mode.
fn run_port(name: &str, mode: Option<&str>, snippets: &[String]) -> Vec<String> {
    let dir = work_dir(name);
    let exe = build(
        &dir,
        "parser",
        &[
            "lexer.swift",
            "conditional.swift",
            "stringviews.swift",
            "tokenrules.swift",
            "localtypes.swift",
            "valuegenerics.swift",
            "nestedprotocols.swift",
            "classbounds.swift",
            "captured.swift",
            "modulenames.swift",
            "nserrors.swift",
            "closuretypes.swift",
            "fallthrough.swift",
            "observers.swift",
            "yields.swift",
            "wrappers.swift",
            "testing.swift",
            "rawvalues.swift",
            "regex.swift",
            "extras.swift",
            "anypatterns.swift",
            "places.swift",
            "builders.swift",
            "unavailable.swift",
            "packs.swift",
            "operators.swift",
            "parser.swift",
            "parsedump/main.swift",
        ],
    );
    let input = dir.join("snippets.txt");
    let mut text = String::new();
    for s in snippets {
        text += s;
        text += "\n@@@@\n";
    }
    std::fs::write(&input, text).unwrap();
    let mut cmd = Command::new(&exe);
    cmd.args(mode);
    let out = cmd.arg(&input).output().unwrap();
    let _ = std::fs::remove_dir_all(&dir);
    String::from_utf8_lossy(&out.stdout).lines().map(String::from).collect()
}

/// `text` without the positions in the names that the parsers make up
/// (`$element12`): a snippet is read as a part of different texts.
fn without_places(text: &str) -> String {
    let mut parts = text.split("$element");
    let mut out = parts.next().unwrap_or_default().to_string();
    for p in parts {
        out.push_str("$element");
        out.push_str(p.trim_start_matches(|c: char| c.is_ascii_digit()));
    }
    out
}

/// Compares the port's output with the compiler's reading of each
/// snippet, returning how many were compared (not skipped).
fn compare(want: &[(String, Option<String>)], got: &[String]) -> usize {
    assert_eq!(got.len(), want.len(), "the ported parser printed {} results for {} inputs", got.len(), want.len());
    let mut compared = 0;
    for ((s, want), got) in want.iter().zip(got) {
        let want = want.as_deref().unwrap_or("skip");
        assert_eq!(without_places(got), without_places(want), "the ported parser differs on:\n{s}");
        compared += usize::from(want != "skip");
    }
    compared
}

#[test]
fn ported_parser_agrees_on_statements() {
    // The source text of every statement at the top of a function body
    // or file in the corpus.
    let mut snippets = BTreeSet::new();
    for f in corpus() {
        let src = std::fs::read_to_string(&f).unwrap();
        let Ok(program) = lex(&src).and_then(tinyswift::parser::parse) else { continue };
        let mut stmts: Vec<&Stmt> = Vec::new();
        let mut funcs: Vec<&FuncDecl> = Vec::new();
        for item in &program.items {
            match item {
                Item::Func(f) => funcs.push(f),
                Item::Struct(s) => funcs.extend(&s.methods),
                Item::Enum(e) => funcs.extend(&e.methods),
                Item::Extension(e) => funcs.extend(&e.methods),
                Item::Stmt(s) => stmts.push(s),
                Item::Protocol(_) | Item::TypeAlias { .. } => {}
            }
        }
        stmts.extend(funcs.iter().flat_map(|f| &f.body.stmts));
        for s in stmts {
            if let Some(text) = src.get(s.span.start..s.span.end)
                && !text.lines().any(|l| l == "@@@@")
            {
                snippets.insert(text.to_string());
            }
        }
    }
    let want: Vec<(String, Option<String>)> =
        snippets.into_iter().filter_map(|s| parse_stmts(&s).map(|b| (s, block_sexpr(&b)))).collect();
    let texts: Vec<String> = want.iter().map(|w| w.0.clone()).collect();
    let got = run_port("stmts", Some("--stmts"), &texts);
    let compared = compare(&want, &got);
    assert!(compared > 1500, "only {compared} statements compared");
}
