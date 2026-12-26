//! Spans: views of an array's elements (`Span`) that may also change them
//! (`MutableSpan`).
//!
//! A span keeps the elements alive, so using one is always safe. As in
//! Swift, it may not outlive what it views: functions do not return spans,
//! types do not store them (`check_types`) and escaping closures do not
//! capture them. And while a span is still going to be used, the array must
//! not change (or, for a `MutableSpan`, not be used at all; `check`).

use super::exclusivity::{Path, Scan, Use, overlap, path, uses};
use super::parallel::{Part, functions, stmt_parts};
use super::*;

const MUTABLE: &str = "MutableSpan";
/// The library function behind `xs.mutableSpan`.
pub(super) const MUTABLE_SPAN: &str = "__tsMutableSpan";

/// Spans are not `Escapable`: they may not outlive the value they view, so
/// functions do not return them and types do not store them.
pub(super) fn check_types(program: &Program) -> Result<()> {
    let is_span = |t: &Option<TypeRef>| matches!(t, Some(TypeRef { kind: TypeRefKind::Generic(n, _), .. }) if n == "Span" || n == MUTABLE);
    let func = |f: &FuncDecl| -> Result<()> {
        if is_span(&f.ret) && !stdlib::is_library(f.name_span) {
            return Err(Diagnostic::error(
                f.ret.as_ref().unwrap().span,
                format!(
                    "a function cannot return a '{}': a span may not outlive the value it views",
                    type_ref_text(f.ret.as_ref().unwrap()).split('<').next().unwrap_or_default()
                ),
            ));
        }
        Ok(())
    };
    for item in &program.items {
        match item {
            Item::Func(f) => func(f)?,
            Item::Struct(d) if !stdlib::is_library(d.name_span) => {
                for f in &d.fields {
                    if is_span(&f.ty) {
                        let kind = if d.is_class { "class" } else { "struct" };
                        return Err(Diagnostic::error(
                            f.ty.as_ref().unwrap().span,
                            format!(
                                "stored property '{}' of 'Escapable'-conforming {kind} '{}' has non-Escapable type '{}'",
                                f.name,
                                d.name,
                                type_ref_text(f.ty.as_ref().unwrap())
                            ),
                        ));
                    }
                }
                for m in &d.methods {
                    func(m)?;
                }
            }
            _ => {}
        }
    }
    Ok(())
}

/// How `t` is written: `Span<Int>`.
fn type_ref_text(t: &TypeRef) -> String {
    match &t.kind {
        TypeRefKind::Name(n) => n.clone(),
        TypeRefKind::Generic(n, args) => {
            format!("{n}<{}>", args.iter().map(type_ref_text).collect::<Vec<_>>().join(", "))
        }
        TypeRefKind::Array(e) => format!("[{}]", type_ref_text(e)),
        TypeRefKind::Optional(e) => format!("{}?", type_ref_text(e)),
        _ => "Span".into(),
    }
}

impl Checker {
    /// Whether `t` is a span, and one that changes the elements.
    pub(super) fn span_type(&self, t: Type) -> Option<bool> {
        let (Type::Struct(id) | Type::Class(id)) = t else { return None };
        let name = &self.struct_info(id).name;
        if name.starts_with("Span<") { Some(false) } else { name.starts_with("MutableSpan<").then_some(true) }
    }
}

/// What a variable that holds a span views.
#[derive(Clone)]
struct View {
    of: Path,
    mutable: bool,
}

/// The spans whose array was used since, and where.
type Ended = HashMap<String, Span>;

struct Walk<'a> {
    scan: &'a Scan<'a>,
    views: HashMap<String, View>,
    /// Spans a closure captures. As in Swift, they then last until the end of
    /// their scope.
    held: HashSet<String>,
}

/// Rejects the use of a span after its array was changed (or, for a
/// `MutableSpan`, used).
pub(super) fn check(program: &mut Program, scan: &Scan) -> Result<()> {
    let ids = 0..scan.cx.structs.len();
    if !ids.into_iter().any(|i| scan.cx.span_type(scan.cx.nominal_type(StructId(i as u32))).is_some()) {
        return Ok(());
    }
    let mut walk = Walk { scan, views: HashMap::new(), held: HashSet::new() };
    let mut top = Some(Ended::new());
    for item in &mut program.items {
        if let Item::Stmt(s) = item {
            walk.stmt(s, &mut top)?;
        }
        for f in functions(item).iter_mut().filter(|f| !stdlib::is_library(f.name_span)) {
            walk.body(&mut f.body)?;
        }
    }
    Ok(())
}

fn join(a: Option<Ended>, b: Option<Ended>) -> Option<Ended> {
    match (a, b) {
        (Some(mut a), Some(b)) => {
            for (k, v) in b {
                a.entry(k).or_insert(v);
            }
            Some(a)
        }
        (a, b) => a.or(b),
    }
}

impl Walk<'_> {
    /// Code that runs apart from what is around it.
    fn body(&mut self, b: &mut Block) -> Result<()> {
        self.block(b, &mut Some(Ended::new()))
    }

    fn block(&mut self, b: &mut Block, st: &mut Option<Ended>) -> Result<()> {
        let mut deferred = Vec::new();
        for s in &mut b.stmts {
            if matches!(s.kind, StmtKind::Defer(_)) {
                deferred.push(s);
            } else {
                self.stmt(s, st)?;
            }
        }
        for s in deferred.into_iter().rev() {
            self.stmt(s, st)?;
        }
        for s in &b.stmts {
            if let StmtKind::VarDecl { name, .. } = &s.kind {
                self.held.remove(name);
            }
        }
        Ok(())
    }

    fn branch(&mut self, b: &mut Block, st: &Option<Ended>) -> Result<Option<Ended>> {
        let mut st = st.clone();
        self.block(b, &mut st)?;
        Ok(st)
    }

    /// A loop body, which may run again after itself.
    fn repeated(&mut self, b: &mut Block, st: &mut Option<Ended>) -> Result<()> {
        for _ in 0..2 {
            let end = self.branch(b, st)?;
            *st = join(st.take(), end);
        }
        Ok(())
    }

    fn stmt(&mut self, s: &mut Stmt, st: &mut Option<Ended>) -> Result<()> {
        match &mut s.kind {
            StmtKind::VarDecl { name, init: Some(e), .. } => {
                self.expr(e, false, st)?;
                self.bind(name, e, st);
            }
            StmtKind::Assign { target, value, .. } => {
                self.expr(value, false, st)?;
                match &target.kind {
                    ExprKind::Name(n) if self.scan.cx.span_type(target.ty).is_some() => self.bind(n, value, st),
                    _ => self.expr(target, true, st)?,
                }
            }
            StmtKind::If { conds, then, els } => {
                self.conds(conds, st)?;
                let a = self.branch(then, st)?;
                let b = match els {
                    Some(b) => self.branch(b, st)?,
                    None => st.take(),
                };
                *st = join(a, b);
            }
            StmtKind::Guard { conds, els } => {
                self.conds(conds, st)?;
                self.branch(els, st)?;
            }
            StmtKind::While { conds, body } => {
                self.conds(conds, st)?;
                self.repeated(body, st)?;
                self.conds(conds, st)?;
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.repeated(body, st)?;
                self.expr(cond, false, st)?;
            }
            StmtKind::ForRange { lo, hi, body, .. } => {
                self.expr(lo, false, st)?;
                self.expr(hi, false, st)?;
                self.repeated(body, st)?;
            }
            StmtKind::ForEach { seq, body, .. } => {
                self.expr(seq, false, st)?;
                self.repeated(body, st)?;
            }
            StmtKind::Switch { subject, cases } => {
                self.expr(subject, false, st)?;
                let mut end = None;
                for c in cases {
                    let mut inner = st.clone();
                    if let Some(g) = &mut c.guard {
                        self.expr(g, false, &mut inner)?;
                    }
                    end = join(end, self.branch(&mut c.body, &inner)?);
                }
                *st = end;
            }
            StmtKind::DoCatch { body, catches, .. } => {
                let start = st.clone();
                self.block(body, st)?;
                let thrown = join(start, st.clone());
                for c in catches {
                    let end = self.branch(&mut c.body, &thrown)?;
                    *st = join(st.take(), end);
                }
            }
            StmtKind::Block(b) | StmtKind::Defer(b) => self.block(b, st)?,
            StmtKind::Labeled { body, .. } => self.stmt(body, st)?,
            StmtKind::LocalFunc(f) => self.body(&mut f.body)?,
            StmtKind::Break(_) | StmtKind::Continue(_) => *st = None,
            _ => {
                let mut res = Ok(());
                stmt_parts(s, &mut |part| {
                    if let (Ok(()), Part::Value(e) | Part::Target(e)) = (&res, part) {
                        res = self.expr(e, false, st);
                    }
                });
                res?;
                if stmt_returns(s) {
                    *st = None;
                }
            }
        }
        Ok(())
    }

    fn conds(&mut self, conds: &mut [Cond], st: &mut Option<Ended>) -> Result<()> {
        for c in conds {
            match c {
                Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => self.expr(e, false, st)?,
            }
        }
        Ok(())
    }

    /// The variable `name` now holds the value of `e`.
    fn bind(&mut self, name: &str, e: &Expr, st: &mut Option<Ended>) {
        self.views.remove(name);
        self.held.remove(name);
        if let Some(st) = st {
            st.remove(name);
        }
        if let Some(mutable) = self.scan.cx.span_type(e.ty)
            && let Some(view) = self.view(e, mutable)
        {
            self.views.insert(name.to_string(), view);
        }
    }

    /// What the span `e` views, if that is (part of) a variable.
    fn view(&self, e: &Expr, mutable: bool) -> Option<View> {
        let of = |x: &Expr| path(self.scan.cx, x).map(|(of, _)| View { of, mutable });
        match &e.kind {
            ExprKind::Name(n) => self.views.get(n).cloned(),
            ExprKind::Paren(x) | ExprKind::Consume(x) => self.view(x, mutable),
            // `xs.span` and `xs.mutableSpan` of an array ...
            ExprKind::Call { callee: Callee::Name(..), args, .. } => match args.as_slice() {
                [Arg { value: Expr { kind: ExprKind::InOut(x), .. }, .. }] => of(x),
                [a] => of(&a.value),
                _ => None,
            },
            // ... and of the library's own types.
            ExprKind::Call { callee: Callee::Method(recv, ..), .. } => of(recv),
            _ => None,
        }
    }

    fn expr(&mut self, e: &mut Expr, write: bool, st: &mut Option<Ended>) -> Result<()> {
        self.closures(e)?;
        let Some(ended) = st else { return Ok(()) };
        if self.views.is_empty() {
            return Ok(());
        }
        let mut used = Vec::new();
        uses(self.scan, e, write, &mut used);
        for Use { path, write, span } in used {
            let mut name = &path[0];
            while let Some(v) = self.views.get(name) {
                if let Some(at) = ended.get(name) {
                    let (array, view) = (source_name(&v.of[0]), source_name(name));
                    let what = if v.mutable { "used" } else { "changed" };
                    return Err(Diagnostic::error(*at, format!("overlapping accesses to '{array}'")).with_note(
                        format!("'{view}' is a span of '{array}' and is used after '{array}' is {what} here"),
                    ));
                }
                name = &v.of[0];
            }
            for (name, v) in &self.views {
                if (v.mutable || write) && overlap(&v.of, &path) {
                    if self.held.contains(name) {
                        let (array, view) = (source_name(&v.of[0]), source_name(name));
                        return Err(Diagnostic::error(span, format!("overlapping accesses to '{array}'")).with_note(
                            format!("'{view}' is a span of '{array}' that a closure captures, so it lasts until the end of its scope"),
                        ));
                    }
                    ended.entry(name.clone()).or_insert(span);
                }
            }
        }
        Ok(())
    }

    /// The bodies of the closures in `e`.
    fn closures(&mut self, e: &mut Expr) -> Result<()> {
        if let ExprKind::Closure(c) = &mut e.kind {
            for cap in c.captures.iter().filter(|cap| self.views.contains_key(&cap.name)) {
                self.held.insert(cap.name.clone());
            }
            return self.body(&mut c.body);
        }
        let mut res = Ok(());
        moves::for_each_child(e, &mut |x| {
            if res.is_ok() {
                res = self.closures(x);
            }
        });
        res
    }
}
