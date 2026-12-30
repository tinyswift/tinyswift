//! Closures and function values.
//!
//! A function value is two leaves: the code's address (`Int`, a
//! `FuncAddr`) and its environment (`Object`, or null): a counted object
//! holding the captured values, `[rc][kind][captures in 8-byte slots]`.
//! Every closure function takes the environment as its first parameter;
//! a named function used as a value goes through a thunk that ignores it.
//!
//! A `var` that a closure captures lives in a box, `[rc][kind][value]`,
//! shared by the function that declares it and every closure that
//! captures it, so all of them see its changes.

use super::*;

/// Object kinds of boxes (plus the index of the boxed type) and of
/// closure environments (plus the index of the closure).
pub(super) const BOX_KINDS: u32 = 0x4000_0000;
pub(super) const ENV_KINDS: u32 = 0x5000_0000;

pub(super) fn box_var(var: &str) -> String {
    format!("{var}$box")
}

pub(super) fn thunk_name(symbol: &str) -> String {
    format!("$thunk:{symbol}")
}

impl<'a> Ctx<'a> {
    /// The object kind of boxes holding a `t`.
    fn box_kind(&self, t: Type) -> u32 {
        let mut all = self.boxes.borrow_mut();
        let i = all.iter().position(|b| *b == t).unwrap_or_else(|| {
            all.push(t);
            all.len() - 1
        });
        self.numbers.get(BOX_KINDS, i as u32, || t.to_string())
    }

    /// The object kind of the environments of closure `c` (registering
    /// the closure, whose function is lowered later).
    fn env_kind(&self, c: &'a Closure) -> u32 {
        let mut all = self.closures.borrow_mut();
        let i = all.iter().position(|x| x.symbol == c.symbol).unwrap_or_else(|| {
            all.push(c);
            all.len() - 1
        });
        self.numbers.get(ENV_KINDS, i as u32, || c.symbol.clone())
    }

    /// The leaf types that hold `captures`.
    pub(super) fn capture_slots(&self, captures: &[Capture]) -> Vec<Type> {
        let mut out = Vec::new();
        for cap in captures {
            if cap.boxed {
                out.push(Type::Object);
            } else {
                out.extend(self.leaves(cap.ty).unwrap_or_default());
            }
        }
        out
    }
}

/// The functions closures need: each closure's code, each thunk, and the
/// destructors of boxes and environments. Lowering a closure can register
/// more closures, so this runs until there are no new ones.
/// The function C calls for the closure `c` (one without the environment
/// parameter).
pub(super) fn c_callback_name(c: &Closure) -> String {
    format!("{}$c", c.symbol)
}

pub(super) fn functions<'a>(cx: &'a Ctx<'a>) -> Result<Vec<Function>> {
    let mut out = Vec::new();
    let mut done = 0;
    loop {
        let next = cx.closures.borrow().get(done).copied();
        let Some(c) = next else { break };
        out.push(lower_closure(cx, c)?);
        done += 1;
    }
    let callbacks = cx.c_callbacks.borrow().clone();
    for c in callbacks {
        let mut params = Vec::new();
        for t in &c.param_types {
            params.extend(cx.leaves_at(*t, Span::default())?);
        }
        let rets = cx.leaves_at(c.ret_type, Span::default())?;
        let mut b = FnBuilder::new(cx, c_callback_name(c), params, rets.clone());
        let mut args = vec![b.constant(Type::Object, Const::Int(0))];
        args.extend(b.f.blocks[0].params.iter().map(|p| p.0));
        let r = b.emit_call(&c.symbol, args, &rets);
        b.terminate(Terminator::Return(r));
        out.push(b.finish());
    }
    let thunks = cx.thunks.borrow().clone();
    for sym in thunks {
        let sig = &cx.checked.funcs[&sym];
        let (params, rets) = cx.shape(sig, Span::default())?;
        let mut all = vec![Type::Object];
        all.extend(params);
        let mut b = FnBuilder::new(cx, thunk_name(&sym), all, rets.clone());
        let args: Vec<Value> = b.f.blocks[0].params[1..].iter().map(|p| p.0).collect();
        let r = b.emit_call(&cx.call_name(&sym), args, &rets);
        b.terminate(Terminator::Return(r));
        out.push(b.finish());
    }
    Ok(out)
}

/// The destructors of boxes and closure environments: they release the
/// references they hold and free the object.
pub(super) fn destructors<'a>(cx: &'a Ctx<'a>) -> Vec<Function> {
    let mut out = Vec::new();
    let boxes = cx.boxes.borrow().clone();
    let mut kinds: Vec<(u32, Vec<Type>)> =
        boxes.iter().map(|t| (cx.box_kind(*t), cx.leaves(*t).unwrap_or_default())).collect();
    let closures = cx.closures.borrow().clone();
    for c in closures {
        kinds.push((cx.env_kind(c), cx.capture_slots(&c.captures)));
    }
    for (kind, slots) in kinds {
        let mut b = FnBuilder::destructor(cx, kind, Type::Object);
        let p = b.f.blocks[0].params[0].0;
        for (i, t) in slots.iter().enumerate() {
            if is_ref(*t) {
                let v = b.emit(*t, Op::Load(p, OBJ_HEADER + 8 * i as u32));
                b.release(&[v]);
            }
        }
        let size = b.int(OBJ_HEADER as i128 + 8 * slots.len() as i128);
        b.emit_call(FREE, vec![p, size], &[]);
        b.terminate(Terminator::Return(vec![]));
        out.push(b.finish());
    }
    out
}

/// The object kinds `$release` must dispatch on for closures.
pub(super) fn kinds(cx: &Ctx) -> Vec<u32> {
    let boxes = cx.boxes.borrow().clone();
    let envs = cx.closures.borrow().clone();
    boxes.into_iter().map(|t| cx.box_kind(t)).chain(envs.into_iter().map(|c| cx.env_kind(c))).collect()
}

/// A closure's function: the environment, then the parameters' leaves.
fn lower_closure<'a>(cx: &'a Ctx<'a>, c: &'a Closure) -> Result<Function> {
    let mut params = vec![Type::Object];
    for t in &c.param_types {
        params.extend(cx.leaves_at(*t, Span::default())?);
    }
    let rets = cx.closure_rets(c.ret_type, &c.param_types, Span::default())?;
    let mut b = FnBuilder::new(cx, c.symbol.clone(), params, rets);
    if c.throws {
        b.throws = Some(cx.leaves_at(c.ret_type, Span::default())?);
    }
    let env = b.f.blocks[0].params[0].0;
    // The captured values, borrowed from the environment.
    let mut slot = 0u32;
    for cap in &c.captures {
        if cap.boxed {
            let bx = b.emit(Type::Object, Op::Load(env, OBJ_HEADER + 8 * slot));
            b.declare_ty(&box_var(&cap.name), Type::Object);
            b.write_var(&box_var(&cap.name), vec![bx]);
            b.declare_ty(&cap.name, cap.ty);
            slot += 1;
        } else {
            let tys = cx.leaves_at(cap.ty, Span::default())?;
            let vals: Vec<Value> = tys
                .iter()
                .enumerate()
                .map(|(i, t)| b.emit(*t, Op::Load(env, OBJ_HEADER + 8 * (slot + i as u32))))
                .collect();
            slot += tys.len() as u32;
            b.declare_ty(&cap.name, cap.ty);
            b.write_var(&cap.name, vals);
        }
    }
    let mut next = 1;
    for ((name, _, _), t) in c.params.iter().zip(&c.param_types) {
        let n = cx.count(*t);
        let vals: Vec<Value> = b.f.blocks[0].params[next..next + n].iter().map(|p| p.0).collect();
        next += n;
        let Some(t) = t.inout_type() else {
            b.declare_ty(name, *t);
            b.write_var(name, vals);
            continue;
        };
        // Handed over, and returned after the result.
        let vals = b.hand_over(vals);
        b.declare_ty(name, t);
        b.write_var(name, vals);
        b.inouts.push(name.clone());
    }
    b.push_scope();
    b.stmts(&c.body.stmts)?;
    b.pop_scope()?;
    if c.ret_type == Type::Void {
        let vals = b.epilogue(vec![]);
        b.terminate(Terminator::Return(vals));
    } else {
        b.terminate(Terminator::Unreachable);
    }
    Ok(b.finish())
}

impl Ctx<'_> {
    /// What a closure with these parameters returns: the result, then the
    /// final value of each `inout` one.
    fn closure_rets(&self, ret: Type, params: &[Type], span: Span) -> Result<Vec<Type>> {
        let mut rets = self.leaves_at(ret, span)?;
        for t in params.iter().filter_map(|t| t.inout_type()) {
            rets.extend(self.leaves_at(t, span)?);
        }
        Ok(rets)
    }
}

impl<'a> FnBuilder<'a> {
    /// Whether local variable `var` lives in a box (a captured `var`).
    pub(super) fn is_boxed(&self, var: &str) -> bool {
        self.var_types.contains_key(var) && self.cx.checked.boxed.contains(var)
    }

    /// Gives a newly declared boxed variable its (zeroed) box.
    pub(super) fn new_box(&mut self, var: &str, t: Type) {
        let kind = self.cx.box_kind(t);
        let size = self.int(OBJ_HEADER as i128 + 8 * self.cx.count(t) as i128);
        let p = self.emit_call(ALLOC, vec![size], &[Type::Object])[0];
        let one = self.int(1);
        self.emit_void(Op::Store(p, one, 0));
        let k = self.int(kind as i128);
        self.emit_void(Op::Store(p, k, 8));
        self.declare_ty(&box_var(var), Type::Object);
        self.write_var(&box_var(var), vec![p]);
    }

    /// `{ ... }`: a function value with a new environment holding the
    /// captured values (retained) and boxes.
    pub(super) fn closure_value(&mut self, c: &'a Closure) -> Result<Vec<Value>> {
        let kind = self.cx.env_kind(c);
        let code = self.emit(Type::Int, Op::FuncAddr(c.symbol.clone()));
        if c.captures.is_empty() {
            let null = self.constant(Type::Object, Const::Int(0));
            return Ok(vec![code, null]);
        }
        let slots = self.cx.capture_slots(&c.captures);
        let size = self.int(OBJ_HEADER as i128 + 8 * slots.len() as i128);
        let env = self.emit_call(ALLOC, vec![size], &[Type::Object])[0];
        let one = self.int(1);
        self.emit_void(Op::Store(env, one, 0));
        let k = self.int(kind as i128);
        self.emit_void(Op::Store(env, k, 8));
        let mut at = 0u32;
        for cap in &c.captures {
            let vals = if cap.boxed {
                let bx = self.read_var(&box_var(&cap.name));
                self.retain(&bx);
                bx
            } else {
                self.load_var(&cap.name)
            };
            for v in vals {
                self.emit_void(Op::Store(env, v, OBJ_HEADER + 8 * at));
                at += 1;
            }
        }
        Ok(vec![code, env])
    }

    /// A named function used as a value.
    pub(super) fn func_ref(&mut self, symbol: &str) -> Vec<Value> {
        {
            let mut all = self.cx.thunks.borrow_mut();
            if !all.iter().any(|s| s == symbol) {
                all.push(symbol.to_string());
            }
        }
        let code = self.emit(Type::Int, Op::FuncAddr(thunk_name(symbol)));
        let null = self.constant(Type::Object, Const::Int(0));
        vec![code, null]
    }

    /// Calls the function value `f` (code and environment, borrowed) with
    /// argument leaves `args`; returns the result leaves.
    pub(super) fn call_fn(&mut self, f: &[Value], args: Vec<Value>, rets: &[Type]) -> Vec<Value> {
        let mut vals = vec![f[1]];
        vals.extend(args);
        let results: Vec<(Value, Type)> = rets.iter().map(|t| (self.new_value(*t), *t)).collect();
        let out = results.iter().map(|r| r.0).collect();
        self.f.blocks[self.cur.0 as usize].insts.push(Inst { results, op: Op::CallIndirect(f[0], vals) });
        out
    }

    /// Calls a function value.
    pub(super) fn call_value(&mut self, e: &'a Expr, f: &'a Expr, args: &'a [Arg]) -> Result<Vec<Value>> {
        let fv = self.expr(f)?;
        let mut call = CallArgs::default();
        self.user_args("", args, &mut call)?;
        let (params, _) = f.ty.func_parts().unwrap();
        let rets = self.cx.closure_rets(e.ty, &params, e.span)?;
        let noted = self.begin_accesses();
        let mut out = self.call_fn(&fv, call.vals, &rets);
        let mut at = self.cx.count(e.ty);
        for p in &call.places {
            self.write_place(p, out[at..at + p.len()].to_vec());
            at += p.len();
            self.end_place(p);
        }
        out.truncate(self.cx.count(e.ty));
        self.end_accesses(noted);
        self.release(&call.temps);
        self.release(&fv);
        if f.ty.func_throws() {
            self.check_error()?;
        }
        Ok(out)
    }
}
