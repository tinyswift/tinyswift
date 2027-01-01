//! Arguments for parameters that are C's pointers: `read(fd, &buffer, 8)`,
//! `sum([1, 2], 2)` and `puts("text")`. The pointer is good for the call
//! only, so the call moves into a closure that gets it:
//! `__tsWithText("text") { puts(UnsafePointer($0)) }`.

use super::*;

/// What a parameter takes.
#[derive(Clone, Copy, PartialEq)]
enum Takes {
    /// `UnsafeMutablePointer<T>` or `UnsafePointer<T>`, and whether the `T` is
    /// `UInt8`, and whether it is an array.
    Typed {
        mutable: bool,
        bytes: bool,
        array: bool,
    },
    /// `UnsafeMutableRawPointer` or `UnsafeRawPointer`.
    Raw {
        mutable: bool,
    },
    InOut,
    Other,
}

impl Takes {
    /// What a mutable pointer is converted to for it, if at all.
    fn pointer(self) -> Option<&'static str> {
        match self {
            Takes::Typed { mutable: true, .. } => None,
            Takes::Typed { .. } => Some("UnsafePointer"),
            Takes::Raw { mutable: true } => Some("UnsafeMutableRawPointer"),
            _ => Some("UnsafeRawPointer"),
        }
    }
}

/// How an argument becomes a pointer.
enum Passed {
    /// By this function of the library.
    Through(&'static str),
    /// It is one, but not a raw one.
    Raw { optional: bool },
}

struct Parameter {
    label: Option<String>,
    optional: bool,
    takes: Takes,
    /// The number that an `UnsafePointer<T>` is to, if `T` is one.
    of: Option<String>,
}

/// The parameters of the functions that have pointers among them, and of
/// others with the same names, by name (for an initializer, its type's).
#[derive(Default)]
pub(super) struct PointerFunctions(HashMap<String, Vec<Vec<Parameter>>>);

/// The library's, apart from those of `c_library.swift`.
const LIBRARY: [(&str, &[(&str, Takes)]); 4] = [
    ("String", &[("cString", Takes::Typed { mutable: false, bytes: true, array: false })]),
    ("Data", &[("bytes", Takes::Raw { mutable: false }), ("count", Takes::Other)]),
    ("copyMemory", &[("from", Takes::Raw { mutable: false }), ("byteCount", Takes::Other)]),
    ("append", &[("", Takes::Typed { mutable: false, bytes: true, array: false }), ("count", Takes::Other)]),
];

fn takes(t: &TypeRef) -> Takes {
    match &t.kind {
        TypeRefKind::Optional(inner, _) => takes(inner),
        TypeRefKind::Generic(n, of) if matches!(n.as_str(), "UnsafeMutablePointer" | "UnsafePointer") => {
            let [of] = of.as_slice() else { return Takes::Other };
            Takes::Typed {
                mutable: n == "UnsafeMutablePointer",
                bytes: matches!(&of.kind, TypeRefKind::Name(n) if n == "UInt8"),
                array: matches!(of.kind, TypeRefKind::Array(_)),
            }
        }
        TypeRefKind::Name(n) if n == "UnsafeMutableRawPointer" => Takes::Raw { mutable: true },
        TypeRefKind::Name(n) if n == "UnsafeRawPointer" => Takes::Raw { mutable: false },
        _ => Takes::Other,
    }
}

/// `Int32` in `UnsafePointer<Int32>`
fn number(t: &TypeRef) -> Option<String> {
    match &t.kind {
        TypeRefKind::Optional(inner, _) => number(inner),
        TypeRefKind::Generic(_, of) => match &of.first()?.kind {
            TypeRefKind::Name(n) => {
                (Type::numeric_by_name(n).is_some() || C_NUMBERS.contains(&n.as_str())).then(|| n.clone())
            }
            _ => None,
        },
        _ => None,
    }
}

const C_NUMBERS: [&str; 9] =
    ["CChar", "CUnsignedChar", "CShort", "CInt", "CUnsignedInt", "CLong", "CUnsignedLong", "CFloat", "CDouble"];

impl PointerFunctions {
    pub(super) fn of(items: &[Item]) -> Self {
        let mut all: HashMap<String, Vec<Vec<Parameter>>> = HashMap::new();
        let mut add = |name: &str, f: &FuncDecl| {
            let parameter = |p: &Param| Parameter {
                label: p.label.clone(),
                optional: p.default.is_some(),
                takes: if p.inout { Takes::InOut } else { takes(&p.ty) },
                of: number(&p.ty),
            };
            all.entry(name.into()).or_default().push(f.params.iter().map(parameter).collect());
        };
        for item in items {
            let (owner, methods) = match item {
                Item::Func(f) => {
                    add(&f.name, f);
                    continue;
                }
                Item::Struct(s) => (&s.name, &s.methods),
                Item::Enum(s) => (&s.name, &s.methods),
                Item::Extension(s) => (&s.target, &s.methods),
                Item::Protocol(s) => (&s.name, &s.funcs),
                _ => continue,
            };
            if methods.first().is_some_and(|m| stdlib::is_library(m.name_span)) {
                continue;
            }
            for m in methods {
                match m.kind {
                    FuncKind::Normal | FuncKind::Static => add(&m.name, m),
                    FuncKind::Init => add(owner, m),
                    _ => {}
                }
            }
        }
        for (name, parameters) in LIBRARY {
            let parameter = |&(label, takes): &(&str, Takes)| Parameter {
                label: Some(label.to_string()).filter(|l| !l.is_empty()),
                optional: false,
                takes,
                of: None,
            };
            all.entry(name.into()).or_default().push(parameters.iter().map(parameter).collect());
        }
        let pointers = |f: &Vec<Parameter>| f.iter().any(|p| !matches!(p.takes, Takes::Other | Takes::InOut));
        all.retain(|_, fs| fs.iter().any(pointers));
        PointerFunctions(all)
    }

    /// What `args` are passed to in the functions called `name` that can have
    /// them.
    fn taking(&self, name: &str, args: &[Arg]) -> Vec<Vec<(Takes, Option<String>)>> {
        let fit = |f: &Vec<Parameter>| -> Option<Vec<(Takes, Option<String>)>> {
            let mut rest = f.iter();
            let passed = |a: &Arg| rest.find(|p| p.label == a.label || !p.optional).filter(|p| p.label == a.label);
            let found = args.iter().map(passed).map(|p| p.map(|p| (p.takes, p.of.clone()))).collect::<Option<_>>()?;
            rest.all(|p| p.optional).then_some(found)
        };
        self.0.get(name).into_iter().flatten().filter_map(fit).collect()
    }

    /// Whether `e` is a call with several `&x`, all but one of which move
    /// into a closure, and `uses` holds for something in them.
    pub(super) fn moves(&self, e: &Expr, uses: &dyn Fn(&Expr) -> bool) -> bool {
        fn within(e: &Expr, uses: &dyn Fn(&Expr) -> bool) -> bool {
            uses(e) || definite::children(e).into_iter().any(|x| within(x, uses))
        }
        let ExprKind::Call { callee: Callee::Name(name, _) | Callee::Method(_, name, _), args, .. } = &e.kind else {
            return false;
        };
        let inout = || args.iter().filter(|a| matches!(a.value.kind, ExprKind::InOut(_)));
        inout().count() > 1 && self.0.contains_key(name) && inout().any(|a| within(&a.value, uses))
    }
}

impl Checker {
    /// Moves the call `e` into such a closure if one of its arguments is
    /// passed as a pointer. (Another one is then found in the closure.)
    pub(super) fn pointer_arguments(&mut self, e: &mut Expr) {
        let ExprKind::Call { callee: Callee::Name(name, _) | Callee::Method(_, name, _), args, .. } = &e.kind else {
            return;
        };
        if !self.pointer_functions.0.contains_key(name) || stdlib::is_library(e.span) {
            return;
        }
        let all = self.pointer_functions.taking(name, args);
        let text = name == "String";
        // (Those of `&x` first: they then need not be in a closure.)
        let is_inout = |i: &usize| matches!(args[*i].value.kind, ExprKind::InOut(_));
        let (first, rest): (Vec<usize>, Vec<usize>) = (0..args.len()).partition(is_inout);
        for i in first.into_iter().chain(rest) {
            let ExprKind::Call { args, .. } = &mut e.kind else { unreachable!("checked above") };
            let found = all.iter().map(|f| &f[i]).find(|t| !matches!(t.0, Takes::Other | Takes::InOut));
            let Some(&(takes, ref of)) = found else { continue };
            let value = &mut args[i].value;
            let inout = matches!(value.kind, ExprKind::InOut(_));
            let other = if inout { Takes::InOut } else { Takes::Other };
            if all.iter().any(|f| f[i].0 == other) {
                continue;
            }
            // `[1, 2]` for an `UnsafePointer<Int32>`
            if let (ExprKind::ArrayLit(_), Some(of)) = (&value.kind, of) {
                let span = value.span;
                let element = TypeRef { kind: TypeRefKind::Name(of.clone()), span };
                let to = TypeRef { kind: TypeRefKind::Array(Box::new(element)), span };
                let list = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
                *value = list.converted(to);
            }
            match self.passed_as(value, takes) {
                // (`String(cString: bytes)` looks for the zero itself.)
                Some(Passed::Through("__tsWithArray")) if text => {}
                Some(Passed::Through(helper)) => return self.with_pointer(e, i, helper, takes, inout),
                Some(Passed::Raw { optional }) => as_raw(&mut args[i].value, takes, optional),
                None => {}
            }
        }
    }

    /// The library's function that makes a pointer of `value`.
    fn passed_as(&mut self, value: &Expr, takes: Takes) -> Option<Passed> {
        let typed = |array: bool| matches!(takes, Takes::Typed { array: a, .. } if a == array);
        if let ExprKind::InOut(place) = &value.kind {
            let t = self.expr(&mut (**place).clone(), None).ok()?;
            let array = t.array_elem().is_some() && !typed(true);
            return Some(Passed::Through(if array { "__tsWithInoutArray" } else { "__tsWithInout" }));
        }
        let mutable = matches!(takes, Takes::Typed { mutable: true, .. } | Takes::Raw { mutable: true });
        let raw = matches!(takes, Takes::Raw { .. });
        if mutable && !raw || matches!(value.kind, ExprKind::Nil | ExprKind::Closure(_)) {
            return None;
        }
        let saved_boxed = self.boxed.clone();
        let t = self.expr(&mut value.clone(), None);
        self.boxed = saved_boxed;
        let t = t.ok()?;
        if let Some((of, changes)) = t.without_optionals().pointer_info() {
            let fits = raw && of != Type::Void && (changes || !mutable);
            return fits.then_some(Passed::Raw { optional: t.optional_inner().is_some() });
        }
        if mutable {
            return None;
        }
        if t == Type::String {
            let bytes = raw || matches!(takes, Takes::Typed { bytes: true, .. });
            return Some(Passed::Through(if bytes { "__tsWithBytes" } else { "__tsWithText" }));
        }
        t.array_elem().is_some().then_some(Passed::Through("__tsWithArray"))
    }

    /// Whether a generic function can be given `e`.
    fn can_be_kept(&mut self, e: &Expr) -> bool {
        let saved_boxed = self.boxed.clone();
        let t = self.expr(&mut e.clone(), None);
        self.boxed = saved_boxed;
        t.is_ok_and(|t| t.without_optionals().func_parts().is_none())
    }

    fn with_pointer(&mut self, e: &mut Expr, i: usize, helper: &str, takes: Takes, inout: bool) {
        let span = e.span;
        let mut call = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        let ExprKind::Call { args, .. } = &mut call.kind else { unreachable!("checked by the caller") };
        let name = |n: String| Expr::new(ExprKind::Name(n), span);
        let (pointer, values) = (format!("$pointer{i}"), format!("$values{i}"));
        let kind = match takes {
            Takes::Typed { mutable: true, .. } => None,
            Takes::Typed { .. } => Some("UnsafePointer"),
            Takes::Raw { mutable: true } => Some("UnsafeMutableRawPointer"),
            _ => Some("UnsafeRawPointer"),
        };
        let mut given = name(pointer.clone());
        if let Some(kind) = kind {
            given = Expr::new(
                library_members::library_call(kind.into(), vec![Arg { label: None, value: given }], span),
                span,
            );
        }
        let passed = std::mem::replace(&mut args[i].value, given);
        let mut all = vec![Arg { label: None, value: passed }];
        let mut params = vec![(pointer, None, span)];
        if inout {
            // (What the other arguments read is read before the call.)
            let mut early = Vec::new();
            for (k, a) in args.iter_mut().enumerate() {
                if k != i && reads(&a.value) && self.can_be_kept(&a.value) {
                    early.push((a, early.len()));
                }
            }
            let several = early.len() > 1;
            let mut read = Vec::new();
            for (a, k) in early {
                let held = name(values.clone());
                let held = if several { Expr::new(ExprKind::TupleField(Box::new(held), k), span) } else { held };
                read.push((None, std::mem::replace(&mut a.value, held)));
            }
            let value = match read.len() {
                0 => Expr::new(ExprKind::Int(0), span),
                1 => read.remove(0).1,
                _ => Expr::new(ExprKind::Tuple(read), span),
            };
            all.push(Arg { label: None, value });
            params.push((values, None, span));
        }
        if self.try_depth > 0 {
            call = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(call)), span);
        }
        let mut body = Closure::of(call);
        body.implicit_params = false;
        body.params = params;
        all.push(Arg { label: None, value: Expr::new(ExprKind::Closure(Box::new(body)), span) });
        *e = Expr::new(library_members::library_call(helper.into(), all, span), span);
    }
}

/// `kind(value)`
fn converted(kind: &str, value: Expr) -> Expr {
    let span = value.span;
    Expr::new(library_members::library_call(kind.into(), vec![Arg { label: None, value }], span), span)
}

/// Makes a raw pointer of the pointer `e`: `e.map { UnsafeRawPointer($0) }`
/// if it may be `nil`.
fn as_raw(e: &mut Expr, takes: Takes, optional: bool) {
    let span = e.span;
    let kind = takes.pointer().expect("a raw pointer is another type");
    let value = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
    *e = if optional {
        let given = Expr::new(ExprKind::Name("$0".into()), span);
        let body = Closure { used_params: 1, ..Closure::of(converted(kind, given)) };
        let call = ExprKind::Call {
            callee: Callee::Method(Box::new(value), "map".into(), span),
            args: vec![Arg { label: None, value: Expr::new(ExprKind::Closure(Box::new(body)), span) }],
            target: CallTarget::Unresolved,
        };
        Expr::new(call, span)
    } else {
        converted(kind, value)
    };
}

/// Whether `e` reads something that the call could change through a pointer.
fn reads(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::InOut(_) | ExprKind::TypeExpr(_) => false,
        ExprKind::Member(_, n, _) if n == "self" => false,
        ExprKind::Name(_) | ExprKind::SelfRef | ExprKind::Call { .. } => true,
        _ => definite::children(e).into_iter().any(reads),
    }
}
