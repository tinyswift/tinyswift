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

/// The place whose elements `e` views, if `e` is `place.mutableSpan`.
pub(super) fn mutable_span_of<'e>(cx: &Checker, e: &'e Expr) -> Option<&'e Expr> {
    match &e.kind {
        ExprKind::Paren(x) => mutable_span_of(cx, x),
        ExprKind::Call { target: CallTarget::Func(f), args, .. } => match args.as_slice() {
            [Arg { value: Expr { kind: ExprKind::InOut(place), .. }, .. }] => {
                cx.all_sigs.get(f).is_some_and(|s| s.name == MUTABLE_SPAN).then_some(place)
            }
            _ => None,
        },
        _ => None,
    }
}

const MUTABLE: &str = "MutableSpan";
/// Spans of the bytes of an array's elements.
const RAW: &str = "RawSpan";
const MUTABLE_RAW: &str = "MutableRawSpan";
/// The library function behind `xs.mutableSpan`.
pub(super) const MUTABLE_SPAN: &str = "__tsMutableSpan";

/// Spans are not `Escapable`: they may not outlive the value they view, so
/// functions do not return them and types do not store them.
pub(super) fn check_types(program: &Program) -> Result<()> {
    let own = stdlib::own_names(program);
    let is_span = |t: &Option<TypeRef>| match t.as_ref().map(|t| &t.kind) {
        Some(TypeRefKind::Generic(n, _)) => (n == "Span" || n == MUTABLE) && !own.contains(n),
        Some(TypeRefKind::Name(n)) => (n == RAW || n == MUTABLE_RAW) && !own.contains(n),
        _ => false,
    };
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
        TypeRefKind::Member(e, m) => format!("{}.{m}", type_ref_text(e)),
        TypeRefKind::Optional(e, _) => format!("{}?", type_ref_text(e)),
        _ => "Span".into(),
    }
}

impl Checker {
    /// Whether `t` is a span, and one that changes the elements.
    pub(super) fn span_type(&self, t: Type) -> Option<bool> {
        let (Type::Struct(id) | Type::Class(id)) = t else { return None };
        let name = &self.struct_info(id).name;
        if name.starts_with("Span<") || name == RAW {
            Some(false)
        } else {
            (name.starts_with("MutableSpan<") || name == MUTABLE_RAW).then_some(true)
        }
    }

    /// The type of the elements of span type `t` (not of a raw span).
    pub(super) fn span_element(&self, t: Type) -> Option<Type> {
        let (Type::Struct(id) | Type::Class(id)) = t else { return None };
        self.span_type(t)?;
        self.struct_info(id).type_args.as_ref().and_then(|(_, args)| args.first().copied())
    }

    /// Whether values of type `t` are nothing but bits (`BitwiseCopyable`):
    /// without references.
    pub(super) fn is_bitwise_copyable(&self, t: Type) -> bool {
        self.only_bits(t, &mut Vec::new())
    }

    /// The same, inside the types `outer` (one that contains itself is an
    /// error found later).
    fn only_bits(&self, t: Type, outer: &mut Vec<Type>) -> bool {
        if let Some(e) = t.optional_inner() {
            return self.only_bits(e, outer);
        }
        if let Some(elems) = t.tuple_elems() {
            return elems.iter().all(|(_, e)| self.only_bits(*e, outer));
        }
        if outer.contains(&t) {
            return true;
        }
        outer.push(t);
        let bits = self.own_bits(t, outer);
        outer.pop();
        bits
    }

    fn own_bits(&self, t: Type, outer: &mut Vec<Type>) -> bool {
        match t {
            Type::Struct(id) => {
                // The library's types only if Swift's are.
                if self.slots_of(t).is_some() || self.is_owned_slots(t) {
                    return true;
                }
                let info = self.struct_info(id);
                !info.noncopyable
                    && self.span_type(t).is_none()
                    && info.fields.iter().all(|f| self.only_bits(f.ty, outer))
            }
            Type::Enum(id) => {
                let info = self.struct_info(id);
                !info.noncopyable
                    && info
                        .cases
                        .iter()
                        .all(|c| c.boxed.is_none() && c.payload.iter().all(|p| self.only_bits(p.1, outer)))
            }
            _ => is_c_scalar(t) || t.pointer_info().is_some(),
        }
    }

    /// Whether destroying what a value of the type `id` holds does nothing.
    pub(super) fn contents_only_bits(&self, id: StructId) -> bool {
        let info = self.struct_info(id);
        info.fields.iter().all(|f| self.is_bitwise_copyable(f.ty))
            && info.cases.iter().all(|c| c.payload.iter().all(|p| self.is_bitwise_copyable(p.1)))
    }

    /// How a `t` is laid out in memory, if raw spans can tell: numbers,
    /// `Bool`s and structs of those.
    pub(super) fn raw_layout(&self, t: Type) -> Option<RawLayout> {
        self.layout_inside(t, &mut Vec::new())
    }

    /// The same, inside the types `outer`, which cannot be part of
    /// themselves.
    fn layout_inside(&self, t: Type, outer: &mut Vec<Type>) -> Option<RawLayout> {
        if is_c_scalar(t) {
            let size = match t {
                Type::Bool => 1,
                Type::Float => 4,
                Type::Double => 8,
                _ => u64::from(t.int_info()?.0) / 8,
            };
            return Some(RawLayout { size, stride: size, alignment: size, scalar: true });
        }
        let Type::Struct(id) = t else { return None };
        if outer.contains(&t) {
            return None;
        }
        outer.push(t);
        let info = self.struct_info(id);
        let (mut size, mut alignment) = (0, 1);
        for f in &info.fields {
            let l = self.layout_inside(f.ty, outer)?;
            // Swift puts what follows a struct right after its last
            // property, C after its padding.
            if l.size != l.stride {
                return None;
            }
            size = u64::next_multiple_of(size, l.alignment) + l.size;
            alignment = alignment.max(l.alignment);
        }
        outer.pop();
        let stride = u64::next_multiple_of(size, alignment);
        (size > 0).then_some(RawLayout { size, stride, alignment, scalar: false })
    }

    fn no_raw_layout(&self, t: Type, span: Span) -> Diagnostic {
        Diagnostic::error(span, format!("raw spans of '{t}' values are not supported yet"))
            .with_note("they can hold integers, floating point, Bool and structs of those")
    }

    /// Turns `span.bytes` and `span.mutableBytes` into a call of the
    /// library's function. `base` is unchecked and `elem` its elements' type.
    pub(super) fn span_bytes(&mut self, e: &mut Expr, base: Expr, elem: Type, field: &str, fspan: Span) -> Result<()> {
        if !self.is_bitwise_copyable(elem) {
            return Err(Diagnostic::error(
                fspan,
                format!("property '{field}' requires that '{elem}' conform to 'BitwiseCopyable'"),
            ));
        }
        let span = e.span;
        let mut checked = base.clone();
        let bt = self.expr(&mut checked, None)?;
        let mutable = self.span_type(bt) == Some(true);
        let change = field == "mutableBytes";
        if change && !mutable {
            return Err(Diagnostic::error(fspan, format!("value of type '{bt}' has no member '{field}'")));
        }
        let layout = self.raw_layout(elem).filter(|l| l.scalar || !change);
        let Some(layout) = layout else { return Err(self.no_raw_layout(elem, fspan)) };
        let (f, value) = if change {
            self.check_assignable(&checked, "use mutating getter on")?;
            ("__tsMutableBytes", base)
        } else {
            let f = if layout.scalar { "__tsSpanBytes" } else { "__tsStructSpanBytes" };
            (f, if mutable { Expr::new(ExprKind::Member(Box::new(base), "span".into(), fspan), span) } else { base })
        };
        let stride = Expr::new(ExprKind::Int(layout.stride.into()), span);
        e.kind = ExprKind::Call {
            callee: Callee::Name(f.into(), span),
            args: vec![Arg { label: None, value }, Arg { label: None, value: stride }],
            target: CallTarget::Unresolved,
        };
        Ok(())
    }

    /// Turns a call of a raw span's method that takes a type into one of
    /// the library's generic methods: `r.unsafeLoad(fromByteOffset: i,
    /// as: T.self)` into `r.__load(i, <size>, <alignment>)`. Gives the
    /// type that a load then returns.
    pub(super) fn raw_span_call(
        &mut self,
        rt: Type,
        name: &mut String,
        nspan: Span,
        args: &mut Vec<Arg>,
    ) -> Result<Option<Type>> {
        let (Type::Struct(id) | Type::Class(id)) = rt else { return Ok(None) };
        let owner = self.struct_info(id).name.clone();
        let (store, aligned) = match (owner.as_str(), name.as_str()) {
            (RAW | MUTABLE_RAW, "unsafeLoad") => (false, true),
            (RAW | MUTABLE_RAW, "unsafeLoadUnaligned") => (false, false),
            (MUTABLE_RAW, "storeBytes") => (true, false),
            _ => return Ok(None),
        };
        let offset_label = if store { "toByteOffset" } else { "fromByteOffset" };
        let at = usize::from(store);
        if args.get(at).is_some_and(|a| a.label.as_deref() == Some("as")) {
            let zero = Expr::new(ExprKind::Int(0), nspan);
            args.insert(at, Arg { label: Some(offset_label.into()), value: zero });
        }
        let want: &[Option<&str>] =
            if store { &[Some("of"), Some(offset_label), Some("as")] } else { &[Some(offset_label), Some("as")] };
        expect_args(name, args, want, nspan)?;
        let of = args.pop().expect("checked arguments").value;
        let tr = type_refs::type_in_self(&of);
        let Some(tr) = tr else {
            return Err(Diagnostic::error(of.span, "expected a type, as in 'UInt8.self'"));
        };
        let t = self.resolve_type(&tr)?;
        let Some(layout) = self.raw_layout(t) else { return Err(self.no_raw_layout(t, of.span)) };
        let number = |n: u64| Arg { label: None, value: Expr::new(ExprKind::Int(n.into()), nspan) };
        args.iter_mut().for_each(|a| a.label = None);
        args.push(number(layout.size));
        if store {
            let value = std::mem::replace(&mut args[0].value, Expr::new(ExprKind::Nil, nspan));
            let span = value.span;
            let cast = ExprKind::Cast { value: Box::new(value), kind: CastKind::As, ty: tr, target: t };
            args[0].value = Expr::new(cast, span);
        } else {
            args.push(number(if aligned { layout.alignment } else { 1 }));
        }
        let method = match (store, layout.scalar) {
            (true, true) => "__store",
            (true, false) => "__storeStruct",
            (false, true) => "__load",
            (false, false) => "__loadStruct",
        };
        *name = method.into();
        Ok((!store).then_some(t))
    }
}

/// How the values of a type are laid out in memory, in bytes. `stride` is
/// from one element of an array to the next.
pub(super) struct RawLayout {
    pub(super) size: u64,
    stride: u64,
    pub(super) alignment: u64,
    scalar: bool,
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
        // A span made from span `x`: a part of a `Span`, which is a copy,
        // views what that does, and that of a `MutableSpan` borrows it.
        let from = |x: &Expr| match self.scan.cx.span_type(x.ty) {
            Some(false) => self.view(x, mutable),
            _ => of(x).or_else(|| self.view(x, mutable)),
        };
        match &e.kind {
            ExprKind::Name(n) => self.views.get(n).cloned(),
            ExprKind::Paren(x) | ExprKind::Consume(x) => self.view(x, mutable),
            // `xs.span` and `xs.mutableSpan` of an array, the bytes of a
            // span ...
            ExprKind::Call { callee: Callee::Name(..), args, .. } => match args.as_slice() {
                [Arg { value: Expr { kind: ExprKind::InOut(x), .. }, .. }] => of(x),
                [a, ..] => from(&a.value),
                _ => None,
            },
            // ... and the library's own types and methods.
            ExprKind::Call { callee: Callee::Method(recv, ..), .. } => from(recv),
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
