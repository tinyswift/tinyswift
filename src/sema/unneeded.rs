//! Members of generic types, in instances that only the code of other
//! instances makes: `func chunked() -> [[Element]]` in an extension of arrays
//! works with arrays of arrays, whose `chunked()` works with arrays of those,
//! and so on. Such a member is checked once something uses it, or there would
//! be no end.

use super::*;

/// What the back ends call on their own.
const ALWAYS: [&str; 5] = ["==", "<", "hash", "description", "debugDescription"];

/// What `Checker` knows about them.
#[derive(Default)]
pub(super) struct Unneeded {
    /// The instances.
    instances: HashSet<StructId>,
    /// Their members that nothing uses so far, by symbol.
    waiting: HashMap<String, PendingBody>,
    /// What the code checked so far uses.
    used: HashSet<String>,
    /// How many of the local functions were looked at.
    hoisted: usize,
}

impl Unneeded {
    /// Notes what `b`, which is checked, calls.
    pub(super) fn look_at(&mut self, b: &mut Block) {
        static_choice::each_expr(b, &mut |e| note(&mut self.used, e));
    }

    /// Notes what `item`, which is checked, calls.
    pub(super) fn look_at_item(&mut self, item: &mut Item) {
        let (fields, methods) = match item {
            Item::Func(f) => return self.look_at(&mut f.body),
            Item::Struct(s) => {
                let fields = s.fields.iter_mut().filter_map(|f| f.default.as_mut()).collect();
                (fields, &mut s.methods)
            }
            Item::Enum(e) => (Vec::new(), &mut e.methods),
            Item::Stmt(s) => {
                return parallel::stmt_exprs(s, &mut |e| static_choice::each_in(e, &mut |e| note(&mut self.used, e)));
            }
            _ => return,
        };
        for e in fields {
            static_choice::each_in(e, &mut |e| note(&mut self.used, e));
        }
        methods.iter_mut().for_each(|f| self.look_at(&mut f.body));
    }
}

fn note(used: &mut HashSet<String>, e: &mut Expr) {
    match &mut e.kind {
        ExprKind::Call {
            target: CallTarget::Func(s) | CallTarget::Method { symbol: s, .. } | CallTarget::Super(s),
            ..
        }
        | ExprKind::FuncRef(s) => {
            if !used.contains(s) {
                used.insert(s.clone());
            }
        }
        ExprKind::Closure(c) => {
            c.capture_list.iter_mut().for_each(|(_, x)| static_choice::each_in(x, &mut |x| note(used, x)));
        }
        _ => {}
    }
}

impl Checker {
    /// Notes it if `id`, a new instance, is made by the code of another.
    pub(super) fn note_derived(&mut self, id: StructId) {
        let owner = self.self_ctx.map(|c| c.0).or(self.static_ctx);
        let derived = owner.is_some_and(|o| self.instance_args.of.contains_key(&o)) || !self.around.is_empty();
        if derived && !self.struct_info(id).is_class {
            self.unneeded.instances.insert(id);
        }
    }

    /// Takes the member `f` of `id` if it is to wait until it is used.
    pub(super) fn waits(&mut self, id: StructId, f: &FuncDecl, params: &HashMap<String, Type>) -> bool {
        let waits = self.unneeded.instances.contains(&id)
            && matches!(f.kind, FuncKind::Normal | FuncKind::Getter)
            && !ALWAYS.contains(&f.name.as_str())
            && !self.unneeded.used.contains(&f.symbol);
        if waits {
            let body = (f.clone(), params.clone(), Some((id, f.mutating)));
            self.unneeded.waiting.insert(f.symbol.clone(), body);
        }
        waits
    }

    /// Queues the members that something uses by now. Whether there were any.
    pub(super) fn queue_used(&mut self) -> bool {
        if self.unneeded.waiting.is_empty() {
            return false;
        }
        let from = self.unneeded.hoisted.min(self.boxed.hoisted.len());
        for f in &mut self.boxed.hoisted[from..] {
            self.unneeded.look_at(&mut Rc::make_mut(f).body);
        }
        self.unneeded.hoisted = self.boxed.hoisted.len();
        // (What the properties of generic types start with.)
        for i in &mut self.instance_items {
            self.unneeded.look_at_item(&mut i.item);
        }
        for w in self.witnesses.values().flatten() {
            if let existentials::Witness::Method(s) = w {
                self.unneeded.used.insert(s.clone());
            }
        }
        let Unneeded { waiting, used, .. } = &mut self.unneeded;
        let mut now: Vec<String> = waiting.keys().filter(|s| used.contains(*s)).cloned().collect();
        now.sort();
        self.pending.extend(now.iter().filter_map(|s| waiting.remove(s)));
        !now.is_empty()
    }
}
