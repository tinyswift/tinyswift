//! Which of several functions with the same name and labels a call is one
//! of: by the types of the arguments, by the result that is wanted, and,
//! among generic ones, by which is the most specialized.

use super::constraints::text;
use super::*;

/// A generic function, or a generic method of a type.
#[derive(Clone)]
pub(super) struct Candidate {
    pub decl: FuncDecl,
    pub owner: Option<(StructId, bool)>,
    /// The type's own generic parameters.
    pub outer: HashMap<String, Type>,
}

/// Names for the generic parameters of `f` that say only which they are.
fn positions(f: &FuncDecl) -> Vec<(String, TypeRef)> {
    let to = |i: usize| TypeRef { kind: TypeRefKind::Name(format!("${i}")), span: f.name_span };
    f.generics.iter().enumerate().map(|(i, g)| (g.name.clone(), to(i))).collect()
}

/// `t`, without the names of the generic parameters of `f`.
fn plain(f: &FuncDecl, t: &TypeRef) -> String {
    text(&standins::replaced(t, &positions(f)))
}

/// The signature of a generic function, without the names of its generic
/// parameters and what it requires of its type's.
fn shape(f: &FuncDecl) -> String {
    let plain = |t: &TypeRef| plain(f, t);
    let mut out: Vec<String> = f.params.iter().map(|p| format!("{}{}{}", p.inout, p.variadic, plain(&p.ty))).collect();
    out.push(f.is_async.to_string());
    let mut rules: Vec<String> = Vec::new();
    for (i, g) in f.generics.iter().enumerate() {
        rules.extend(g.constraints.iter().map(|(p, _)| format!("${i}: {p}")));
        for r in &g.assoc_reqs {
            match r {
                AssocReq::Conforms(m, _, ps) => rules.extend(ps.iter().map(|(p, _)| format!("${i}.{m}: {p}"))),
                AssocReq::Same(m, _, t) => rules.push(format!("${i}.{m} == {}", plain(t))),
                AssocReq::Inherits(m, _, t) => rules.push(format!("${i}.{m}: {}", plain(t))),
            }
        }
    }
    rules.sort();
    rules.dedup();
    format!("{} {} {}", f.generics.len(), out.join(","), rules.join(","))
}

/// Whether a literal has a fraction: `1.5` and `-1.5`.
pub(super) fn has_fraction(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Float(_) => true,
        ExprKind::Paren(x) | ExprKind::Unary(_, x) => has_fraction(x),
        ExprKind::Binary(_, a, b) => has_fraction(a) || has_fraction(b),
        _ => false,
    }
}

/// Whether two generic functions with the same name and labels exclude each
/// other.
pub(super) fn repeats(a: &FuncDecl, b: &FuncDecl) -> bool {
    let result = |f: &FuncDecl| f.ret.as_ref().map_or("Void".to_string(), |t| plain(f, t));
    alike(a, b) && result(a) == result(b)
}

/// The same but for their results.
pub(super) fn alike(a: &FuncDecl, b: &FuncDecl) -> bool {
    shape(a) == shape(b)
}

impl Checker {
    /// Whether two members with the same name and labels, one of them given
    /// by a protocol's extension, cannot be the same, whatever the
    /// protocol's associated types are.
    pub(super) fn distinct(&self, a: &FuncDecl, b: &FuncDecl) -> bool {
        let constraints = |f: &FuncDecl| -> Vec<(usize, String)> {
            let of = f.generics.iter().enumerate();
            let mut all: Vec<_> =
                of.flat_map(|(i, g)| g.constraints.iter().map(move |(p, _)| (i, p.clone()))).collect();
            all.sort();
            all
        };
        let given = |f: &FuncDecl| self.default_of.get(&f.name_span.start);
        if given(a).is_some() && given(a) == given(b) {
            return !alike(a, b);
        }
        if a.generics.len() != b.generics.len() || constraints(a) != constraints(b) {
            return true;
        }
        let (p, q) = (positions(a), positions(b));
        let types = a.params.iter().zip(&b.params);
        types.into_iter().any(|(x, y)| self.apart(&standins::replaced(&x.ty, &p), &standins::replaced(&y.ty, &q)))
    }

    /// Whether two types as written are different ones for sure.
    fn apart(&self, a: &TypeRef, b: &TypeRef) -> bool {
        let known = |n: &str| n.starts_with('$') || is_builtin_type(n) || self.user_types.contains(n);
        match (&a.kind, &b.kind) {
            (TypeRefKind::Name(m), TypeRefKind::Name(n)) => m != n && known(m) && known(n),
            (TypeRefKind::Name(n), other) | (other, TypeRefKind::Name(n)) => {
                known(n) && !matches!(other, TypeRefKind::Member(..) | TypeRefKind::Generic(..))
            }
            (TypeRefKind::Array(a), TypeRefKind::Array(b))
            | (TypeRefKind::Optional(a, _), TypeRefKind::Optional(b, _)) => self.apart(a, b),
            (TypeRefKind::Array(_) | TypeRefKind::Dict(..), TypeRefKind::Optional(..) | TypeRefKind::Func(..))
            | (TypeRefKind::Optional(..) | TypeRefKind::Func(..), TypeRefKind::Array(_) | TypeRefKind::Dict(..))
            | (TypeRefKind::Array(_), TypeRefKind::Dict(..))
            | (TypeRefKind::Dict(..), TypeRefKind::Array(_)) => true,
            _ => false,
        }
    }

    /// The generic methods of all types; those that share a key with an
    /// earlier one, too.
    pub(super) fn all_generic_methods(&self) -> impl Iterator<Item = (&MethodKey, &(FuncDecl, HashMap<String, Type>))> {
        let more = self.generic_overloads.iter().flat_map(|(k, all)| all.iter().map(move |m| (k, m)));
        self.generic_methods.iter().chain(more)
    }

    /// Whether only what is wanted can say which function `name` is.
    pub(super) fn differ_in_results(&self, name: &str, args: &[Arg]) -> bool {
        let labels = || args.iter().map(|a| a.label.as_deref());
        let mut all = self.funcs_named(name).filter(|s| s.labels.iter().map(Option::as_deref).eq(labels()));
        let Some(first) = all.next() else { return false };
        let mut more = all.peekable();
        more.peek().is_some() && more.all(|s| s.params == first.params)
    }

    /// The types that the arguments have by themselves.
    pub(super) fn natural_types(&mut self, args: &[Arg]) -> Vec<Option<Type>> {
        args.iter()
            .map(|a| match a.value.kind {
                ExprKind::Closure(_) | ExprKind::InOut(_) => None,
                _ => self.expr(&mut a.value.clone(), None).ok(),
            })
            .collect()
    }

    /// The number type that a literal has as the argument for `p`, a generic
    /// parameter: that of another argument for the same one, or what the
    /// wanted result says.
    pub(super) fn literal_hint(
        &mut self,
        decl: &FuncDecl,
        args: &[Arg],
        literal: &Expr,
        p: &Param,
        expected: Option<Type>,
        bound: &HashMap<String, Type>,
    ) -> Option<Type> {
        let TypeRefKind::Name(name) = &p.ty.kind else { return None };
        for (a, q) in args.iter().zip(&decl.params) {
            let names_it = |t: &TypeRef| matches!(&t.kind, TypeRefKind::Name(n) if n == name);
            // `as: UInt16.self` for an `as type: T.Type`.
            let meta =
                matches!(&q.ty.kind, TypeRefKind::Generic(n, of) if n == metatypes::METATYPE && names_it(&of[0]));
            if !(meta || names_it(&q.ty)) || matches!(a.value.kind, ExprKind::Closure(_) | ExprKind::InOut(_)) {
                continue;
            }
            // (`1` says less than `1.5`.)
            if is_literal_expr(&a.value) && !has_fraction(&a.value) || matches!(a.value.kind, ExprKind::Str(_)) {
                continue;
            }
            if let Ok(t) = self.expr(&mut a.value.clone(), None)
                && let Some(t) = if meta { self.metatype_of(t) } else { Some(t) }
                && self.takes_literal(literal, t)
            {
                return Some(t);
            }
        }
        let (result, want) = (decl.ret.as_ref()?, expected?);
        let names: Vec<String> = decl.generics.iter().map(|g| g.name.clone()).collect();
        let mut told = bound.clone();
        let fits = |want: Type, told: &mut HashMap<String, Type>, cx: &Self| {
            unify(result, want, &names, told, p.span, &cx.instance_args).is_ok()
        };
        if !fits(want, &mut told, self) {
            return None;
        }
        told.get(name).map(|t| t.optional_inner().unwrap_or(*t)).filter(|t| self.takes_literal(literal, *t))
    }

    /// For `reduce(0, +)` and an `(R, Element) -> R`: `Element`, if `p` is an
    /// `R`. The operands of an operator have the same type.
    pub(super) fn combined_type(
        &mut self,
        decl: &FuncDecl,
        args: &[Arg],
        p: &Param,
        names: &[String],
        bound: &HashMap<String, Type>,
    ) -> Option<Type> {
        let TypeRefKind::Name(name) = &p.ty.kind else { return None };
        for (a, q) in args.iter().zip(&decl.params) {
            if combines(&a.value)
                && let TypeRefKind::Func(ps, r, ..) = &q.ty.kind
                && let [first, second] = ps.as_slice()
                && [first, &**r].iter().all(|t| matches!(&t.kind, TypeRefKind::Name(n) if n == name))
            {
                return self.partial_type(second, names, bound).filter(|t| !has_unknown(*t));
            }
        }
        None
    }

    /// Whether `e`, a number or a text, can be a `t` that it is not by itself.
    pub(super) fn takes_literal(&self, e: &Expr, t: Type) -> bool {
        let fits = match &e.kind {
            ExprKind::Str(_) if self.is_substring(t) => true,
            ExprKind::Str(parts) if t == Type::Character => {
                matches!(parts.as_slice(), [InterpPart::Lit(s)] if crate::unicode::graphemes(s).len() == 1)
            }
            ExprKind::Str(_) => false,
            _ => t.is_numeric(),
        };
        fits || self.literal_label(e, t).is_some()
    }

    /// How many arguments need no conversion.
    fn fitting(&self, natural: &[Option<Type>], sig: &FuncSig) -> usize {
        let same =
            |a: Type, b: Type| a == b || matches!((a, b), (Type::Class(x), Type::Class(y)) if self.is_subclass(x, y));
        natural.iter().zip(&sig.params).filter(|(n, p)| n.is_some_and(|n| same(n, **p))).count()
    }

    /// Those of `sigs` whose results are what is `expected`, if there are
    /// any: of just that type rather than of one that can be converted.
    pub(super) fn giving(&mut self, sigs: &mut Vec<(usize, FuncSig)>, expected: Option<Type>) {
        let Some(want) = expected.filter(|t| !has_unknown(*t)) else { return };
        if sigs.iter().any(|(_, s)| self.convertible(s.ret, want)) {
            sigs.retain(|(_, s)| self.convertible(s.ret, want));
        }
    }

    /// The symbol of the instance of the one of `all` that is called.
    pub(super) fn generic_call(
        &mut self,
        all: &[Candidate],
        args: &[Arg],
        expected: Option<Type>,
        span: Span,
    ) -> Result<String> {
        if let [one] = all {
            return self.instantiate_in(&one.decl, one.owner, &one.outer, args, expected, span);
        }
        let mut fits: Vec<(usize, FuncSig)> = Vec::new();
        for (i, c) in all.iter().enumerate() {
            let made = self.instantiate_in(&c.decl, c.owner, &c.outer, args, expected, span);
            let Ok(symbol) = made else { continue };
            let sig = self.all_sigs[&symbol].clone();
            if self.check_args(&mut args.to_vec(), &sig).is_ok() {
                fits.push((i, sig));
            }
        }
        self.giving(&mut fits, expected);
        if fits.len() > 1 {
            let natural = self.natural_types(args);
            let most = fits.iter().map(|(_, s)| self.fitting(&natural, s)).max().unwrap();
            fits.retain(|(_, s)| self.fitting(&natural, s) == most);
        }
        if fits.len() > 1 {
            let best = |i: usize| {
                fits.iter().all(|&(j, _)| i == j || self.at_least(&all[i], &all[j]) && !self.at_least(&all[j], &all[i]))
            };
            if let Some(k) = fits.iter().position(|(i, _)| best(*i)) {
                fits.swap(0, k);
                fits.truncate(1);
            }
        }
        if let [(_, sig)] = fits.as_slice() {
            return Ok(sig.symbol.clone());
        }
        let decl = &all[0].decl;
        let name = match decl.kind {
            FuncKind::Init => format!("init({})", labels_str(&param_labels(decl))),
            _ => decl.name.clone(),
        };
        Err(Diagnostic::error(
            span,
            match fits.len() {
                0 => format!("no exact matches in call to '{name}'"),
                _ => format!("ambiguous use of '{name}'"),
            },
        ))
    }

    /// Whether a call that `sig` takes, too, is of a generic function rather
    /// than of that one: it needs fewer conversions, or gives what is
    /// wanted.
    pub(super) fn prefers_generic(
        &mut self,
        sig: &FuncSig,
        all: &[Candidate],
        args: &[Arg],
        expected: Option<Type>,
        span: Span,
    ) -> bool {
        let natural = self.natural_types(args);
        let gives = |cx: &mut Self, s: &FuncSig| expected.is_none_or(|t| has_unknown(t) || cx.convertible(s.ret, t));
        let (own, own_gives) = (self.fitting(&natural, sig), gives(self, sig));
        if own == args.len() && own_gives {
            return false;
        }
        let Ok(symbol) = self.generic_call(all, args, expected, span) else { return false };
        let other = self.all_sigs[&symbol].clone();
        if self.check_args(&mut args.to_vec(), &other).is_err() {
            return false;
        }
        (gives(self, &other), self.fitting(&natural, &other)) > (own_gives, own)
    }

    /// Whether `b` takes whatever `a` does, for all that is known about the
    /// generic parameters of `a`.
    fn at_least(&self, a: &Candidate, b: &Candidate) -> bool {
        let mut bound: HashMap<&str, &TypeRef> = HashMap::new();
        for (p, q) in a.decl.params.iter().zip(&b.decl.params) {
            if p.variadic && !q.variadic || !self.takes(&p.ty, &q.ty, a, b, &mut bound) {
                return false;
            }
        }
        b.decl.generics.iter().all(|g| {
            let Some(t) = bound.get(g.name.as_str()) else { return true };
            // (What is not a parameter of `a` conforms, since `b` takes this
            // call.)
            let TypeRefKind::Name(n) = &t.kind else { return true };
            let (first, member) = n.split_once('.').map_or((n.as_str(), ""), |(f, m)| (f, m));
            let Some(h) = a.decl.generics.iter().find(|h| h.name == first) else { return true };
            let conforms = |member: &str, p: &String| {
                let mut known: Vec<String> = Vec::new();
                if member.is_empty() {
                    known.extend(h.constraints.iter().map(|c| c.0.clone()));
                }
                for r in &h.assoc_reqs {
                    match r {
                        AssocReq::Conforms(m, _, ps) if m == member => known.extend(ps.iter().map(|c| c.0.clone())),
                        AssocReq::Same(m, ..) if m == member => return true,
                        _ => {}
                    }
                }
                let of: Vec<String> = self.protocol_closure(h.constraints.iter().map(|c| c.0.clone()));
                for d in of.iter().filter_map(|p| self.protocols.get(p)) {
                    let of_member = d.assoc.iter().filter(|x| x.name == member);
                    known.extend(of_member.flat_map(|x| x.constraints.iter().map(|c| c.0.clone())));
                }
                self.protocol_closure(known.iter().cloned()).contains(p) || self.class_within(&known, p)
            };
            let inner = |m: &str| match (member, m) {
                ("", m) | (m, "") => m.to_string(),
                (a, b) => format!("{a}.{b}"),
            };
            g.constraints.iter().all(|(p, _)| conforms(member, p))
                && g.assoc_reqs.iter().all(|r| match r {
                    AssocReq::Conforms(m, _, ps) => ps.iter().all(|(p, _)| conforms(&inner(m), p)),
                    AssocReq::Same(m, ..) => {
                        let m = inner(m);
                        h.assoc_reqs.iter().any(|r| matches!(r, AssocReq::Same(n, ..) if *n == m))
                    }
                    AssocReq::Inherits(m, ..) => {
                        let m = inner(m);
                        h.assoc_reqs
                            .iter()
                            .any(|r| matches!(r, AssocReq::Same(n, ..) | AssocReq::Inherits(n, ..) if *n == m))
                    }
                })
        })
    }

    /// Whether one of `known` is the class `class` or inherits from it.
    fn class_within(&self, known: &[String], class: &str) -> bool {
        let id = |n: &str| self.struct_ids.get(n).copied();
        id(class).is_some_and(|c| known.iter().filter_map(|n| id(n)).any(|k| self.is_subclass(k, c)))
    }

    /// Whether a parameter of the type `q` of `b` takes a value of the type
    /// `p` of `a`.
    fn takes<'a>(
        &self,
        p: &'a TypeRef,
        q: &'a TypeRef,
        a: &'a Candidate,
        b: &'a Candidate,
        bound: &mut HashMap<&'a str, &'a TypeRef>,
    ) -> bool {
        let mut all = |ps: &[&'a TypeRef], qs: &[&'a TypeRef]| {
            ps.len() == qs.len() && ps.iter().zip(qs).all(|(p, q)| self.takes(p, q, a, b, bound))
        };
        match (&p.kind, &q.kind) {
            (_, TypeRefKind::Name(n)) if b.decl.generics.iter().any(|g| g.name == *n) => match bound.get(n.as_str()) {
                Some(t) => text(t) == text(p),
                None => {
                    bound.insert(n, p);
                    true
                }
            },
            (TypeRefKind::Name(m), TypeRefKind::Name(n)) => {
                let of = |c: &Candidate, n: &str| {
                    let first = n.split('.').next().unwrap();
                    c.decl.generics.iter().any(|g| g.name == first)
                };
                // `T.Item` for `T.Item`.
                match (of(a, m), of(b, n)) {
                    (_, true) => m.contains('.'),
                    (true, false) => a.decl.generics.iter().find(|g| g.name == *m).is_some_and(|g| {
                        let known: Vec<String> = g.constraints.iter().map(|c| c.0.clone()).collect();
                        self.class_within(&known, n)
                    }),
                    (false, false) => m == n || self.class_within(std::slice::from_ref(m), n),
                }
            }
            (TypeRefKind::Name(m), TypeRefKind::Existential(ps, _)) => {
                let Some(g) = a.decl.generics.iter().find(|g| g.name == *m) else {
                    return !self.protocols.contains_key(m);
                };
                let known = self.protocol_closure(g.constraints.iter().map(|c| c.0.clone()));
                ps.iter().all(|(p, _)| known.contains(p))
            }
            (TypeRefKind::Existential(..), TypeRefKind::Existential(..)) => text(p) == text(q),
            (TypeRefKind::Optional(x, _), TypeRefKind::Optional(y, _)) => all(&[&**x], &[&**y]),
            // (`U?` is more specialized than `T`.)
            (_, TypeRefKind::Optional(y, _)) => {
                let open = matches!(&y.kind, TypeRefKind::Name(n) if b.decl.generics.iter().any(|g| g.name == *n));
                !open && all(&[p], &[&**y])
            }
            (TypeRefKind::Array(x), TypeRefKind::Array(y)) => all(&[&**x], &[&**y]),
            (TypeRefKind::Dict(k, v), TypeRefKind::Dict(l, w)) => all(&[&**k, &**v], &[&**l, &**w]),
            (TypeRefKind::Tuple(xs), TypeRefKind::Tuple(ys)) => {
                all(&xs.iter().map(|x| &x.1).collect::<Vec<_>>(), &ys.iter().map(|y| &y.1).collect::<Vec<_>>())
            }
            (TypeRefKind::Generic(m, xs), TypeRefKind::Generic(n, ys)) => {
                m == n && all(&xs.iter().collect::<Vec<_>>(), &ys.iter().collect::<Vec<_>>())
            }
            (TypeRefKind::Func(xs, r, ..), TypeRefKind::Func(ys, s, ..)) => {
                let list = |ps: &'a [TypeRef], r: &'a TypeRef| ps.iter().chain([r]).collect::<Vec<&'a TypeRef>>();
                all(&list(xs, r), &list(ys, s))
            }
            _ => text(p) == text(q),
        }
    }
}
