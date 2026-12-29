//! `any P` values. An existential is two leaves: a counted box and the
//! concrete type's id. A class instance is its own box; a struct or enum
//! value sits in an immutable box `[rc][kind][leaves]` of kind
//! `EBOX_KINDS + type id`. Requirements are called through
//! `$witness:{existential}:{slot}`, which switches on the type id.

use super::*;

/// The first kind word of value boxes (plus the boxed type's id).
pub(super) const EBOX_KINDS: u32 = 0x3000_0000;

fn witness_name(tid: TyId, slot: usize) -> String {
    format!("$witness:{}:{slot}", Type::Existential(tid))
}

impl<'a> Ctx<'a> {
    /// The concrete types erased to existential `tid`, in id order.
    fn conformers(&self, tid: TyId) -> Vec<StructId> {
        let mut v: Vec<StructId> = self.checked.witnesses.keys().filter(|(_, t)| *t == tid).map(|(s, _)| *s).collect();
        v.sort_by_key(|s| s.0);
        v
    }

    /// The kinds of the value boxes in use.
    pub(super) fn ebox_kinds(&self) -> Vec<u32> {
        let mut v: Vec<u32> = self.eboxes.borrow().iter().map(|s| EBOX_KINDS + self.type_number(*s)).collect();
        v.sort();
        v
    }
}

/// The witness dispatchers and the destructors of value boxes.
pub(super) fn functions<'a>(cx: &'a Ctx<'a>) -> Result<Vec<Function>> {
    let mut out = Vec::new();
    let mut calls: Vec<(TyId, usize)> = cx.witness_calls.borrow().iter().copied().collect();
    calls.sort_by_key(|(t, s)| (t.0, *s));
    for (tid, slot) in calls {
        let req = &cx.checked.existentials[&tid][slot];
        let mut params = vec![Type::Object, Type::Int];
        for p in &req.params {
            params.extend(cx.leaves_at(*p, Span::default())?);
        }
        let rets = cx.leaves_at(req.ret, Span::default())?;
        let mut b = FnBuilder::new(cx, witness_name(tid, slot), params, rets.clone());
        let args: Vec<Value> = b.f.blocks[0].params.iter().map(|p| p.0).collect();
        let (bx, id) = (args[0], args[1]);
        for c in cx.conformers(tid) {
            let k = b.int(cx.type_number(c) as i128);
            let is = b.emit(Type::Bool, Op::Binary(BinOp::Eq, id, k));
            let (yes, no) = (b.new_block(), b.new_block());
            b.branch(is, yes, no);
            b.enter(yes);
            let me = b.unbox(bx, c);
            let r = match &cx.checked.witnesses[&(c, tid)][slot] {
                crate::sema::Witness::Method(sym) => {
                    let mut vals = me.clone();
                    vals.extend(&args[2..]);
                    let name = cx.callee_name(sym);
                    b.emit_call(&name, vals, &rets)
                }
                crate::sema::Witness::Field(name) => {
                    let (idx, _) = cx.info(c).field(name).expect("witness field");
                    let off = cx.field_offset(c, idx);
                    let r = if cx.info(c).is_class {
                        rets.iter()
                            .enumerate()
                            .map(|(i, t)| b.emit(*t, Op::Load(bx, CLASS_HEADER + 8 * (off + i) as u32)))
                            .collect()
                    } else {
                        me[off..off + rets.len()].to_vec()
                    };
                    b.retain(&r);
                    r
                }
            };
            b.terminate(Terminator::Return(r));
            b.enter(no);
        }
        b.terminate(Terminator::Unreachable);
        out.push(b.finish());
    }
    let mut boxes: Vec<StructId> = cx.eboxes.borrow().iter().copied().collect();
    boxes.sort_by_key(|s| s.0);
    for id in boxes {
        let t = cx.self_type(id);
        let tys = cx.leaves_at(t, Span::default())?;
        let mut b = FnBuilder::destructor(cx, EBOX_KINDS + cx.type_number(id), Type::Object);
        let p = b.f.blocks[0].params[0].0;
        let vals: Vec<Value> =
            tys.iter().enumerate().map(|(i, t)| b.emit(*t, Op::Load(p, OBJ_HEADER + 8 * i as u32))).collect();
        b.release(&vals);
        let size = b.int(OBJ_HEADER as i128 + 8 * tys.len() as i128);
        b.emit_call(FREE, vec![p, size], &[]);
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }
    Ok(out)
}

impl<'a> FnBuilder<'a> {
    /// The value of concrete type `id` in box `bx`, not retained.
    fn unbox(&mut self, bx: Value, id: StructId) -> Vec<Value> {
        let t = self.cx.self_type(id);
        if self.cx.info(id).is_class {
            return vec![bx];
        }
        let tys = self.cx.leaves(t).unwrap_or_default();
        tys.iter().enumerate().map(|(i, t)| self.emit(*t, Op::Load(bx, OBJ_HEADER + 8 * i as u32))).collect()
    }

    /// `any P` from a concrete value.
    pub(super) fn erase(&mut self, e: &'a Expr, inner: &'a Expr) -> Result<Vec<Value>> {
        if matches!(inner.ty, Type::Existential(_)) {
            // (The type's id stays the same.)
            return self.expr(inner);
        }
        let Some(id) = self.cx.checked.member_owner(inner.ty) else {
            return Err(unsupported(e.span, &format!("'{}' as an existential", inner.ty)));
        };
        let v = self.expr(inner)?;
        let k = self.int(self.cx.type_number(id) as i128);
        if self.cx.info(id).is_class {
            return Ok(vec![v[0], k]);
        }
        self.cx.eboxes.borrow_mut().insert(id);
        let size = self.int(OBJ_HEADER as i128 + 8 * v.len() as i128);
        let bx = self.emit_call(ALLOC, vec![size], &[Type::Object])[0];
        let one = self.int(1);
        self.emit_void(Op::Store(bx, one, 0));
        let kind = self.int((EBOX_KINDS + self.cx.type_number(id)) as i128);
        self.emit_void(Op::Store(bx, kind, 8));
        for (i, x) in v.iter().enumerate() {
            self.emit_void(Op::Store(bx, *x, OBJ_HEADER + 8 * i as u32));
        }
        Ok(vec![bx, k])
    }

    /// A requirement called on an `any P` value.
    pub(super) fn witness_call(
        &mut self,
        e: &'a Expr,
        slot: usize,
        callee: &'a Callee,
        args: &'a [Arg],
    ) -> Result<Vec<Value>> {
        let Callee::Method(recv, _, _) = callee else { unreachable!() };
        let Type::Existential(tid) = recv.ty else { unreachable!() };
        let req = &self.cx.checked.existentials[&tid][slot];
        if req.mutating {
            return Err(unsupported(e.span, "mutating requirements on 'any' values"));
        }
        self.cx.witness_calls.borrow_mut().insert((tid, slot));
        let mut call = CallArgs::default();
        let v = self.expr(recv)?;
        call.vals.extend(&v);
        call.temps.extend(v);
        self.user_args("", args, &mut call)?;
        let rets = self.cx.leaves_at(req.ret, e.span)?;
        let noted = self.begin_accesses();
        let r = self.emit_call(&witness_name(tid, slot), call.vals, &rets);
        self.end_accesses(noted);
        for p in &call.places {
            self.end_place(p);
        }
        self.release(&call.temps);
        if req.throws.is_some() {
            self.check_error()?;
        }
        Ok(r)
    }

    /// Whether the `any P` value `v` holds a `to`.
    fn holds(&mut self, v: &[Value], to: StructId) -> Value {
        if self.cx.info(to).is_class {
            // Any subclass instance: its box is the object itself, while a
            // value box's kind never matches a class id.
            let t = self.boolean(true);
            return self.is_instance(t, v[0], to);
        }
        let k = self.int(self.cx.type_number(to) as i128);
        self.emit(Type::Bool, Op::Binary(BinOp::Eq, v[1], k))
    }

    /// Whether `vals`, of type `from`, are a `to`.
    pub(super) fn cast_test(&mut self, vals: &[Value], from: Type, to: Type, span: Span) -> Result<Value> {
        let Some(id) = self.cx.checked.member_owner(to) else {
            return Err(unsupported(span, &format!("casts to '{to}'")));
        };
        if matches!(from, Type::Existential(_)) {
            return Ok(self.holds(vals, id));
        }
        let t = self.boolean(true);
        Ok(self.is_instance(t, vals[0], id))
    }

    /// `vals`, of type `from`, as the `to` they are; not retained.
    pub(super) fn cast_value(&mut self, vals: &[Value], from: Type, to: Type) -> Vec<Value> {
        match self.cx.checked.member_owner(to) {
            Some(id) if matches!(from, Type::Existential(_)) => self.unbox(vals[0], id),
            _ => vals.to_vec(),
        }
    }

    /// `x is T`, `x as? T`, `x as! T` on an `any P` value.
    pub(super) fn existential_cast(
        &mut self,
        e: &'a Expr,
        value: &'a Expr,
        kind: CastKind,
        target: Type,
    ) -> Result<Vec<Value>> {
        let Some(to) = self.cx.checked.member_owner(target) else {
            return Err(unsupported(e.span, &format!("casts to '{target}'")));
        };
        let v = self.expr(value)?;
        let (bx, id) = (v[0], v[1]);
        let tys = self.cx.leaves_at(target, e.span)?;
        let ok = self.holds(&v, to);
        if kind == CastKind::Is {
            self.release(&[bx]);
            return Ok(vec![ok]);
        }
        let (join, ps) = self.join_block(&tys);
        let (yes, no) = (self.new_block(), self.new_block());
        self.branch(ok, yes, no);
        self.enter(yes);
        let inner = self.unbox(bx, to);
        self.retain(&inner);
        self.release(&[bx]);
        self.jump_with(join, inner);
        self.enter(no);
        if kind == CastKind::AsOptional {
            self.release(&[bx]);
            let z = self.zeros(&tys);
            self.jump_with(join, z);
            self.enter(join);
            if super::nullable(e.ty) {
                return Ok(ps);
            }
            let mut out = vec![ok];
            out.extend(ps);
            return Ok(out);
        }
        // The message names the value's dynamic type.
        let to_name = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, target);
        let Type::Existential(tid) = value.ty else { unreachable!() };
        for c in self.cx.conformers(tid) {
            let k = self.int(self.cx.type_number(c) as i128);
            let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, id, k));
            let (y, n) = (self.new_block(), self.new_block());
            self.branch(is, y, n);
            self.enter(y);
            let ct = self.cx.self_type(c);
            let name = crate::codegen_c::qualified_name(self.cx.checked, &self.cx.module, ct);
            self.terminate(Terminator::Trap(format!(
                "Fatal error: Could not cast value of type '{name}' to '{to_name}'"
            )));
            self.enter(n);
        }
        self.terminate(Terminator::Unreachable);
        self.enter(join);
        Ok(ps)
    }

    /// Prints an `any P` value as its concrete value.
    pub(super) fn print_existential(&mut self, t: Type, v: &[Value], nested: bool, span: Span) -> Result<()> {
        let Type::Existential(tid) = t else { unreachable!() };
        let (bx, id) = (v[0], v[1]);
        let join = self.new_block();
        for c in self.cx.conformers(tid) {
            let k = self.int(self.cx.type_number(c) as i128);
            let is = self.emit(Type::Bool, Op::Binary(BinOp::Eq, id, k));
            let (y, n) = (self.new_block(), self.new_block());
            self.branch(is, y, n);
            self.enter(y);
            let inner = self.unbox(bx, c);
            self.print_leaves(self.cx.self_type(c), &inner, nested, span)?;
            self.jump(join);
            self.enter(n);
        }
        self.jump(join);
        self.enter(join);
        Ok(())
    }
}
