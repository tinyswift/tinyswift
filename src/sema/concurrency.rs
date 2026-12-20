//! `async`/`await`, `Task` and actors.
//!
//! Tasks run eagerly: `Task { ... }` runs its body to completion right
//! away, and an `async` call runs before the caller continues. With no
//! suspension points in the language yet (no sleeping, I/O or
//! continuations), every such program behaves as one of the schedules
//! Swift allows. What the type checker enforces is Swift's: async calls
//! and actor-isolated accesses from outside the actor are marked with
//! `await` and only made where concurrency is supported (async functions,
//! task bodies and top-level code), and an actor's mutable state is only
//! changed by its own methods.

use super::*;

/// `Task` as a generic struct, the function `Task { ... }` becomes, and
/// `Never` (for `Task<T, Never>`).
pub(super) const PRELUDE: &str = "\
enum Never {}
struct Task<Success> {
    let value: Success
    func cancel() {}
}
func __tsTask<Success>(_ operation: () -> Success) -> Task<Success> {
    return Task<Success>(value: operation())
}
";

impl Checker {
    /// Something that must be awaited (an async call, an actor-isolated
    /// access, a task's value).
    fn async_op(&self, span: Span, what: &str) -> Result<()> {
        if !self.async_ctx.last().copied().unwrap_or(true) {
            return Err(Diagnostic::error(
                span,
                format!("'async' {what} in a function that does not support concurrency"),
            )
            .with_note("mark the enclosing function 'async'"));
        }
        if self.await_depth == 0 {
            return Err(Diagnostic::error(span, "expression is 'async' but is not marked with 'await'")
                .with_note(format!("{what} is 'async'")));
        }
        Ok(())
    }

    /// The actor `t` is, if we are outside it.
    fn foreign_actor(&self, t: Type) -> Option<StructId> {
        let Type::Class(id) = t else { return None };
        (self.structs[id.0 as usize].is_actor && self.self_ctx.map(|c| c.0) != Some(id)).then_some(id)
    }

    /// After checking `e`: async calls and accesses must be awaited.
    pub(super) fn check_async(&self, e: &Expr) -> Result<()> {
        match &e.kind {
            ExprKind::Call {
                target: CallTarget::Func(s) | CallTarget::Method { symbol: s, .. } | CallTarget::Super(s),
                callee,
                ..
            } => {
                let Some(sig) = self.all_sigs.get(s) else { return Ok(()) };
                if sig.is_async {
                    return self.async_op(e.span, "call");
                }
                if let Callee::Method(recv, _, _) = callee
                    && sig.kind == FuncKind::Normal
                    && self.foreign_actor(recv.ty).is_some()
                {
                    return self.async_op(e.span, "call to an actor-isolated method");
                }
                Ok(())
            }
            ExprKind::Member(base, name, span) => {
                if let Some(id) = self.foreign_actor(base.ty)
                    && let Some((_, f)) = self.structs[id.0 as usize].field(name)
                {
                    if self.assign_target {
                        return Err(Diagnostic::error(
                            *span,
                            format!("actor-isolated property '{name}' can not be mutated from outside the actor"),
                        )
                        .with_note("add a method to the actor that changes it"));
                    }
                    if f.mutable {
                        return self.async_op(e.span, "actor-isolated property access");
                    }
                }
                if name == "value"
                    && let Type::Struct(id) = base.ty
                    && self.structs[id.0 as usize].type_args.as_ref().is_some_and(|(n, _)| n == "Task")
                {
                    return self.async_op(e.span, "a task's value");
                }
                Ok(())
            }
            _ => Ok(()),
        }
    }

    /// `await x`.
    pub(super) fn await_expr(&mut self, inner: &mut Expr, expected: Option<Type>) -> Result<Type> {
        self.await_depth += 1;
        let r = self.expr(inner, expected);
        self.await_depth -= 1;
        r
    }

    /// `Task { ... }` (and `Task(priority: p) { ... }`) is a call of
    /// `__tsTask`, whose closure is an async context.
    pub(super) fn rewrite_task(&mut self, e: &mut Expr) {
        let ExprKind::Call { callee: Callee::Name(name, _), args, .. } = &mut e.kind else { return };
        if name != "Task" || self.user_task {
            return;
        }
        args.retain(|a| a.label.as_deref() != Some("priority"));
        if let [a] = args.as_mut_slice()
            && matches!(a.value.kind, ExprKind::Closure(_))
            && a.label.as_deref().is_none_or(|l| l == "operation")
        {
            a.label = None;
            *name = "__tsTask".into();
            self.task_closures.insert((a.value.span.start, a.value.span.end));
        }
    }
}
