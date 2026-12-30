//! Implicitly unwrapped optionals: a variable, property or result declared
//! `T!` has the type `T?`, and is unwrapped by force where only a `T` will do.

use super::*;

/// The declarations with a type `T!`.
#[derive(Default)]
pub(super) struct Implicit {
    /// Whether any type `T!` has been read.
    pub(super) any: bool,
    vars: HashSet<String>,
    fields: HashSet<(StructId, String)>,
    /// Functions (also getters) by symbol.
    results: HashSet<String>,
    /// Requirements of `any P` types, by their place among them.
    requirements: HashSet<(Type, usize)>,
}

pub(super) fn is_forced(t: Option<&TypeRef>) -> bool {
    matches!(t, Some(TypeRef { kind: TypeRefKind::Optional(_, true), .. }))
}

impl Checker {
    pub(super) fn implicit_var(&mut self, unique: &str, t: Option<&TypeRef>) {
        if is_forced(t) {
            self.implicit.vars.insert(unique.to_string());
        }
    }

    pub(super) fn implicit_field(&mut self, id: StructId, name: &str, t: Option<&TypeRef>) {
        if is_forced(t) {
            self.implicit.fields.insert((id, name.to_string()));
        }
    }

    pub(super) fn implicit_result(&mut self, symbol: &str, t: Option<&TypeRef>) {
        if is_forced(t) {
            self.implicit.results.insert(symbol.to_string());
        }
    }

    pub(super) fn implicit_requirement(&mut self, t: Type, slot: usize) {
        self.implicit.requirements.insert((t, slot));
    }

    /// Whether `id`, or a superclass, declares the stored property `T!`.
    fn is_implicit_field(&self, id: StructId, name: &str) -> bool {
        let mut at = Some(id);
        while let Some(id) = at {
            if self.implicit.fields.contains(&(id, name.to_string())) {
                return true;
            }
            at = self.struct_info(id).superclass;
        }
        false
    }

    /// Whether the function `symbol` is declared `-> T!`, or `init!`.
    pub(super) fn is_implicit_result(&self, symbol: &str) -> bool {
        self.implicit.results.contains(symbol)
    }

    /// Whether `e`, checked already, reads something declared `T!`.
    fn is_implicit(&self, e: &Expr) -> bool {
        match &e.kind {
            ExprKind::Name(unique) => self.implicit.vars.contains(unique),
            ExprKind::Member(base, name, _) => match base.ty {
                Type::Struct(id) | Type::Class(id) => self.is_implicit_field(id, name),
                _ => false,
            },
            ExprKind::Call { callee: Callee::Method(base, ..), target: CallTarget::Witness(slot), .. } => {
                self.implicit.requirements.contains(&(base.ty, *slot))
            }
            ExprKind::Call { target: CallTarget::Func(symbol) | CallTarget::Method { symbol, .. }, .. } => {
                self.implicit.results.contains(symbol)
            }
            ExprKind::Paren(inner) | ExprKind::Try(_, inner) | ExprKind::Await(inner) => self.is_implicit(inner),
            _ => false,
        }
    }

    /// Unwraps `e`, checked already, if it reads something declared `T!`;
    /// gives its type then.
    pub(super) fn unwrap_implicit(&mut self, e: &mut Expr) -> Option<Type> {
        let inner = e.ty.optional_inner().filter(|_| self.is_implicit(e))?;
        let span = e.span;
        let read = std::mem::replace(e, Expr::new(ExprKind::Nil, span));
        *e = Expr::new(ExprKind::ForceUnwrap(Box::new(read)), span);
        e.ty = inner;
        Some(inner)
    }

    /// Whether a variable (or a stored property of `owner`) of type `t`
    /// holds a function, implicitly unwrapped.
    pub(super) fn implicit_function(&self, t: Type, owner: Option<StructId>, name: &str) -> bool {
        t.optional_inner().is_some_and(|f| f.func_parts().is_some())
            && match owner {
                Some(id) => self.is_implicit_field(id, name),
                None => self.implicit.vars.contains(name),
            }
    }

    /// Checks an operand of `op`: optionals can only be compared.
    pub(super) fn operand_of(&mut self, op: BinOp, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        match op {
            BinOp::Eq | BinOp::Ne | BinOp::Identical | BinOp::NotIdentical => self.value(e, expected),
            _ => self.unwrapped(e, expected),
        }
    }

    /// Checks `e` where an optional is of no use.
    pub(super) fn unwrapped(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<Type> {
        let t = self.expr(e, expected)?;
        Ok(self.unwrap_implicit(e).unwrap_or(t))
    }
}
