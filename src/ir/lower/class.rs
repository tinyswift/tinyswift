//! Class inheritance: dynamic dispatch of overridden members, `super`
//! calls, `is`/`as?`/`as!` casts and printing by dynamic type.
//!
//! A subclass instance starts with its superclass's stored properties, so
//! a reference to it is also a valid reference to every superclass. The
//! object's kind word (offset 8) is its class id. An overridden member is
//! called through `$dispatch:{symbol}`, which compares the kind against the
//! subclasses whose implementation differs. A class with subclasses also
//! gets `{init}$body` for each initializer: the initializer's body run on
//! an existing object, which is what `super.init(...)` calls.

use super::*;

/// The function that calls the implementation of overridden member `sym`
/// for the receiver's class.
pub(super) fn dispatch_name(sym: &str) -> String {
    format!("$dispatch:{sym}")
}

/// The initializer body of `sym` that works on an existing object.
pub(super) fn init_body_name(sym: &str) -> String {
    format!("{sym}$body")
}

impl<'a> Ctx<'a> {
    /// Whether some class inherits from `id`.
    pub(super) fn has_subclasses(&self, id: StructId) -> bool {
        self.checked.structs.iter().any(|s| s.superclass == Some(id))
    }

    /// `id` and all of its subclasses, direct or not.
    pub(super) fn class_family(&self, id: StructId) -> Vec<StructId> {
        (0..self.checked.structs.len() as u32)
            .map(StructId)
            .filter(|&c| {
                let mut at = Some(c);
                while let Some(x) = at {
                    if x == id {
                        return true;
                    }
                    at = self.info(x).superclass;
                }
                false
            })
            .collect()
    }

    /// The name to call for class member `sym`: its dispatcher if a
    /// subclass overrides it.
    pub(super) fn callee_name(&self, sym: &str) -> String {
        if self.checked.overrides.contains_key(sym) { dispatch_name(sym) } else { sym.to_string() }
    }

    /// Fills in the stored property defaults of subclasses: the inherited
    /// ones first, like the fields.
    pub(super) fn inherit_defaults(&mut self) {
        let classes: Vec<StructId> = (0..self.checked.structs.len() as u32).map(StructId).collect();
        let mut done: HashSet<StructId> = HashSet::new();
        // Parents before children: repeat until every class is done.
        while done.len() < classes.len() {
            for &c in &classes {
                if done.contains(&c) {
                    continue;
                }
                match self.info(c).superclass {
                    None => {
                        done.insert(c);
                    }
                    Some(p) if done.contains(&p) => {
                        let mut all = self.defaults.get(&p).cloned().unwrap_or_default();
                        all.resize(self.info(p).fields.len(), None);
                        all.extend(self.defaults.get(&c).cloned().unwrap_or_default());
                        self.defaults.insert(c, all);
                        done.insert(c);
                    }
                    Some(_) => {}
                }
            }
        }
    }
}

/// The dispatchers of overridden class members.
pub(super) fn dispatchers<'a>(cx: &'a Ctx<'a>) -> Result<Vec<Function>> {
    let mut syms: Vec<&String> = cx.checked.overrides.keys().collect();
    syms.sort();
    let mut out = Vec::new();
    for sym in syms {
        let sig = &cx.checked.funcs[sym];
        let (params, rets) = cx.shape(sig, Span::default())?;
        let mut b = FnBuilder::new(cx, dispatch_name(sym), params, rets.clone());
        let args: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
        let kind = b.emit(Type::Int, Op::Load(args[0], 8));
        for (cid, imp) in &cx.checked.overrides[sym] {
            let k = b.int(cx.type_number(*cid) as i128);
            let is = b.emit(Type::Bool, Op::Binary(BinOp::Eq, kind, k));
            let (yes, no) = (b.new_block(), b.new_block());
            b.branch(is, yes, no);
            b.enter(yes);
            let r = b.emit_call(imp, args.clone(), &rets);
            b.terminate(Terminator::Return(r));
            b.enter(no);
        }
        let r = b.emit_call(sym, args, &rets);
        b.terminate(Terminator::Return(r));
        out.push(b.finish());
    }
    Ok(out)
}

impl<'a> FnBuilder<'a> {
    /// Whether the object `p` (when `has`) is an instance of `to` or of one
    /// of its subclasses.
    pub(super) fn is_instance(&mut self, has: Value, p: Value, to: StructId) -> Value {
        let kind = self.emit(Type::Int, Op::Load(p, 8));
        let mut ok = self.boolean(false);
        for c in self.cx.class_family(to) {
            let k = self.int(self.cx.type_number(c) as i128);
            let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, kind, k));
            ok = self.emit(Type::Bool, Op::Binary(BinOp::Or, ok, is));
        }
        self.emit(Type::Bool, Op::Binary(BinOp::And, has, ok))
    }

    /// `x is C`, `x as? C`, `x as! C` and `x as C` on class references.
    pub(super) fn class_cast(
        &mut self,
        e: &'a Expr,
        value: &'a Expr,
        kind: CastKind,
        target: Type,
    ) -> Result<Vec<Value>> {
        let v = self.expr(value)?;
        let optional = value.ty.optional_inner().is_some();
        let Type::Class(to) = target else {
            return Err(unsupported(e.span, &format!("casts to '{target}'")));
        };
        let from = value.ty.optional_inner().unwrap_or(value.ty);
        let Type::Class(from) = from else {
            return Err(unsupported(e.span, &format!("casts from '{}'", value.ty)));
        };
        let (has, p) = if optional {
            let (has, payload) = self.opt_parts(value.ty, &v);
            (has, payload[0])
        } else {
            (self.boolean(true), v[0])
        };
        let ok = self.is_instance(has, p, to);
        match kind {
            CastKind::Is => {
                self.release(&[p]);
                Ok(vec![ok])
            }
            CastKind::AsOptional => {
                let zero = self.constant(Type::Class(to), Const::Int(0));
                let kept = self.select(ok, p, zero, Type::Class(to));
                let dropped = self.select(ok, zero, p, Type::Class(to));
                self.release(&[dropped]);
                Ok(if super::nullable(e.ty) { vec![kept] } else { vec![ok, kept] })
            }
            CastKind::As | CastKind::AsForced => {
                let (fail, go) = (self.new_block(), self.new_block());
                self.branch(ok, go, fail);
                self.enter(fail);
                if optional {
                    let (nil, some) = (self.new_block(), self.new_block());
                    self.branch(has, some, nil);
                    self.enter(nil);
                    self.terminate(Terminator::Trap(
                        "Fatal error: Unexpectedly found nil while unwrapping an Optional value".into(),
                    ));
                    self.enter(some);
                }
                // The message names the object's dynamic class.
                let kind = self.emit(Type::Int, Op::Load(p, 8));
                let to_name = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, target);
                for c in self.cx.class_family(from) {
                    let k = self.int(self.cx.type_number(c) as i128);
                    let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, kind, k));
                    let (yes, no) = (self.new_block(), self.new_block());
                    self.branch(is, yes, no);
                    self.enter(yes);
                    let name = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, Type::Class(c));
                    self.terminate(Terminator::Trap(format!(
                        "Fatal error: Could not cast value of type '{name}' to '{to_name}'"
                    )));
                    self.enter(no);
                }
                self.terminate(Terminator::Unreachable);
                self.enter(go);
                Ok(vec![p])
            }
        }
    }

    /// `super.method(...)` and `super.init(...)`: a direct call of the
    /// superclass's implementation with `self`.
    pub(super) fn super_call(
        &mut self,
        e: &'a Expr,
        sym: &str,
        callee: &'a Callee,
        args: &'a [Arg],
    ) -> Result<Vec<Value>> {
        let Callee::Method(recv, _, _) = callee else { unreachable!() };
        let sig = &self.cx.checked.funcs[sym];
        let mut call = CallArgs::default();
        let v = self.expr(recv)?;
        call.vals.extend(&v);
        call.temps.extend(v);
        self.user_args(sym, args, &mut call)?;
        if sig.kind == FuncKind::Init {
            let noted = self.begin_accesses();
            self.emit_call(&init_body_name(sym), call.vals, &[]);
            self.end_accesses(noted);
            for p in &call.places {
                self.end_place(p);
            }
            self.release(&call.temps);
            if sig.throws.is_some() {
                self.check_error()?;
            }
            return Ok(vec![]);
        }
        self.call_user_as(sym, sym, call, e.span)
    }

    /// Prints the module-qualified name of the dynamic class of `p`.
    pub(super) fn print_class_name(&mut self, id: StructId, p: Value) {
        let family = self.cx.class_family(id);
        if family.len() == 1 {
            let q = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, Type::Class(id));
            self.text(&q);
            return;
        }
        let kind = self.emit(Type::Int, Op::Load(p, 8));
        let join = self.new_block();
        for c in family {
            let k = self.int(self.cx.type_number(c) as i128);
            let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, kind, k));
            let (yes, no) = (self.new_block(), self.new_block());
            self.branch(is, yes, no);
            self.enter(yes);
            let q = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, Type::Class(c));
            self.text(&q);
            self.jump(join);
            self.enter(no);
        }
        self.jump(join);
        self.enter(join);
    }
}

// ---- weak and unowned references --------------------------------------------
//
// A class instance's header is [rc][kind][weak box]. The weak box,
// allocated when the first weak reference to the object is made, is an
// object [rc][WBOX_KIND][target] shared by all weak references to it; the
// object holds one reference to it and clears `target` when it is
// destroyed. A `weak` stored property (a nullable reference, like any
// optional class reference) holds the box instead. An `unowned` one holds the object without
// counting a reference.

/// The kind word of weak boxes.
pub(super) const WBOX_KIND: u32 = 0x7000_0000;
/// Where a class instance keeps its weak box.
pub(super) const WBOX_SLOT: u32 = 16;

impl<'a> Ctx<'a> {
    /// Whether any class has a `weak` stored property.
    pub(super) fn uses_weak(&self) -> bool {
        self.checked.structs.iter().any(|s| s.is_class && s.fields.iter().any(|f| f.ownership == Ownership::Weak))
    }

    /// The ownership of stored property `name` when `base` is a class.
    pub(super) fn field_ownership(&self, base: Type, name: &str) -> Ownership {
        match base {
            Type::Class(id) => self.info(id).field(name).map_or(Ownership::Strong, |(_, f)| f.ownership),
            _ => Ownership::Strong,
        }
    }
}

/// The destructor of weak boxes.
pub(super) fn weak_box_destructor<'a>(cx: &'a Ctx<'a>) -> Vec<Function> {
    if !cx.uses_weak() {
        return Vec::new();
    }
    let mut b = FnBuilder::destructor(cx, WBOX_KIND, Type::Object);
    let p = b.f.blocks[0].params[0].0;
    let size = b.int(24);
    b.emit_call(FREE, vec![p, size], &[]);
    b.terminate(Terminator::Return(vec![]));
    vec![b.finish()]
}

impl<'a> FnBuilder<'a> {
    /// Takes or gives up the lock on every weak reference box, in programs
    /// with several threads.
    fn weak_lock(&mut self, on: bool) {
        if self.cx.checked.parallel {
            self.emit_call(if on { "c:ts_par_weak_lock" } else { "c:ts_par_weak_unlock" }, vec![], &[]);
        }
    }

    /// Clears the weak references to object `p`, which is being destroyed.
    pub(super) fn clear_weak(&mut self, p: Value) {
        let bx = self.emit(Type::Object, Op::Load(p, WBOX_SLOT));
        let zero = self.int(0);
        let has = self.emit(Type::Bool, Op::Binary(BinOp::Ne, bx, zero));
        let (yes, join) = (self.new_block(), self.new_block());
        self.branch(has, yes, join);
        self.enter(yes);
        self.weak_lock(true);
        self.emit_void(Op::Store(bx, zero, OBJ_HEADER));
        self.emit_void(Op::Store(p, zero, WBOX_SLOT));
        self.weak_lock(false);
        self.release(&[bx]);
        self.jump(join);
        self.enter(join);
    }

    /// Reads `base.name`, a `weak` stored property: the object, retained,
    /// unless it is gone.
    pub(super) fn weak_read(&mut self, base: &'a Expr, name: &str, t: Type) -> Result<Vec<Value>> {
        let Type::Class(id) = base.ty else { unreachable!() };
        let (idx, _) = self.cx.info(id).field(name).expect("checked field");
        let off = self.cx.field_offset(id, idx);
        let inner = t.optional_inner().expect("weak properties are optional");
        let obj = self.one(base)?;
        let bx = self.emit(Type::Object, Op::Load(obj, CLASS_HEADER + 8 * off as u32));
        self.release(&[obj]);
        let zero = self.int(0);
        let (join, ps) = self.join_block(&[inner]);
        let (some, none, live) = (self.new_block(), self.new_block(), self.new_block());
        let has_box = self.emit(Type::Bool, Op::Binary(BinOp::Ne, bx, zero));
        self.branch(has_box, some, none);
        self.enter(some);
        self.weak_lock(true);
        let target = self.emit(inner, Op::Load(bx, OBJ_HEADER));
        let alive = self.emit(Type::Bool, Op::Binary(BinOp::Ne, target, zero));
        if self.cx.checked.parallel {
            // The target may be giving up its last reference right now: it
            // is alive only if it still had one when this one was added.
            let (try_it, gone, dead) = (self.new_block(), self.new_block(), self.new_block());
            self.branch(alive, try_it, gone);
            self.enter(try_it);
            let one = self.int(1);
            let before = self.emit(Type::Int, Op::AtomicAdd(target, one));
            let limit = self.int(super::ENDING / 2);
            let low = self.emit(Type::Bool, Op::Binary(BinOp::Gt, before, zero));
            let high = self.emit(Type::Bool, Op::Binary(BinOp::Lt, before, limit));
            let ok = self.emit(Type::Bool, Op::Binary(BinOp::And, low, high));
            self.branch(ok, live, dead);
            self.enter(dead);
            let minus = self.int(-1);
            self.emit(Type::Int, Op::AtomicAdd(target, minus));
            self.jump(gone);
            self.enter(gone);
            self.weak_lock(false);
            self.jump(none);
            self.enter(live);
            self.weak_lock(false);
        } else {
            // The target may be waiting to be destroyed, or being so.
            let check = self.new_block();
            self.branch(alive, check, none);
            self.enter(check);
            let count = self.emit(Type::Int, Op::Load(target, 0));
            let limit = self.int(super::ENDING / 2);
            let alive = self.emit(Type::Bool, Op::Binary(BinOp::Lt, count, limit));
            self.branch(alive, live, none);
            self.enter(live);
            self.retain(&[target]);
        }
        self.jump_with(join, vec![target]);
        self.enter(none);
        let null = self.constant(inner, Const::Int(0));
        self.jump_with(join, vec![null]);
        self.enter(join);
        Ok(ps)
    }

    /// Stores the owned optional `v` into the `weak` property at `p`.
    pub(super) fn weak_assign(&mut self, p: &Place, v: Vec<Value>) {
        let Root::Mem { addr, .. } = p.root else { unreachable!("weak properties live in objects") };
        let at = CLASS_HEADER + 8 * p.offset as u32;
        let obj = v[0];
        let zero = self.int(0);
        let has = self.emit(Type::Bool, Op::Binary(BinOp::Ne, obj, zero));
        let (join, ps) = self.join_block(&[Type::Object]);
        let (some, none) = (self.new_block(), self.new_block());
        self.branch(has, some, none);
        self.enter(some);
        // The object's box, made on first use.
        self.weak_lock(true);
        let bx = self.emit(Type::Object, Op::Load(obj, WBOX_SLOT));
        let missing = self.emit(Type::Bool, Op::Binary(BinOp::Eq, bx, zero));
        let (make, have) = (self.new_block(), self.new_block());
        let (got, gps) = self.join_block(&[Type::Object]);
        self.branch(missing, make, have);
        self.enter(make);
        let size = self.int(24);
        let nb = self.emit_call(ALLOC, vec![size], &[Type::Object])[0];
        let one = self.int(1);
        self.emit_void(Op::Store(nb, one, 0));
        let kind = self.int(WBOX_KIND as i128);
        self.emit_void(Op::Store(nb, kind, 8));
        self.emit_void(Op::Store(nb, obj, OBJ_HEADER));
        self.emit_void(Op::Store(obj, nb, WBOX_SLOT));
        self.jump_with(got, vec![nb]);
        self.enter(have);
        self.jump_with(got, vec![bx]);
        self.enter(got);
        self.weak_lock(false);
        self.retain(&[gps[0]]);
        self.jump_with(join, vec![gps[0]]);
        self.enter(none);
        let null = self.constant(Type::Object, Const::Int(0));
        self.jump_with(join, vec![null]);
        self.enter(join);
        let old = self.emit(Type::Object, Op::Load(addr, at));
        self.emit_void(Op::Store(addr, ps[0], at));
        self.release(&[old]);
        self.release(&[obj]);
    }

    /// Stores the owned `v` into the `unowned` property at `p`, without
    /// keeping a reference.
    pub(super) fn unowned_assign(&mut self, p: &Place, v: Vec<Value>) {
        self.write_place(p, v.clone());
        self.release(&v);
    }
}
