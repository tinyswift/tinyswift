//! C backend: lowers the checked AST to portable C11.
//!
//! The generated C is self-contained (one translation unit, a small inline
//! runtime) so any C compiler — gcc, clang, or a cross toolchain for a
//! microcontroller — can turn it into a native binary.

use crate::ast::*;
use crate::sema::{Checked, FuncSig};
use std::collections::HashSet;
use std::fmt::Write;

/// Generates C for a checked program. `module` is the Swift module name,
/// which Swift shows when printing nested values (`main.Point(x: 1)`).
pub fn generate(checked: &Checked, module: &str) -> String {
    let mut g = Gen {
        out: String::new(),
        indent: 0,
        tmp: 0,
        checked,
        in_mutating: false,
        in_init: false,
        statics: HashSet::new(),
        scopes: Vec::new(),
        lits: std::collections::HashMap::new(),
        lit_defs: String::new(),
        breaks: Vec::new(),
        labels: Vec::new(),
        pending_continue: None,
        opt_labels: Vec::new(),
        top_level: false,
        emitted: HashSet::new(),
        module: module.to_string(),
    };
    g.out.push_str(RUNTIME);
    g.out.push_str("/*TS_LITERALS*/\n");

    // Type definitions, innermost first, each with a print function.
    for id in &checked.struct_order {
        let t = if checked.structs[id.0 as usize].is_enum { Type::Enum(*id) } else { Type::Struct(*id) };
        g.ensure_type(t);
    }
    for (id, c) in composites() {
        g.ensure_type(match c {
            Composite::Optional(_) => Type::Optional(id),
            Composite::Tuple(_) => Type::Tuple(id),
        });
    }
    // `Enum(rawValue:)` initializers, once their optional types exist.
    for (i, info) in checked.structs.iter().enumerate() {
        if let Some(rt) = info.raw_type {
            let id = StructId(i as u32);
            let opt = Type::optional(Type::Enum(id));
            if !g.emitted.contains(&opt) {
                continue;
            }
            let name = struct_c_name(id);
            let o = c_type(opt);
            let n = info.cases.len();
            let cmp = binary_c(BinOp::Eq, rt, rt, "ts_raw_X(c)", "raw").replace("ts_raw_X", &format!("ts_raw_{name}"));
            writeln!(
                g.out,
                "static {o} ts_rawinit_{name}({} raw) {{\n    for (int64_t i = 0; i < {n}; i++) {{\n        {name} c = {{ .tag = i }};\n        if ({cmp}) return ({o}){{ .has = true, .val = c }};\n    }}\n    return ({o}){{ 0 }};\n}}\n",
                c_type(rt)
            )
            .unwrap();
        }
    }

    g.emit_globals();

    let funcs: Vec<&FuncDecl> = checked
        .program
        .items
        .iter()
        .flat_map(|item| match item {
            Item::Func(f) => vec![f],
            Item::Struct(s) => s.methods.iter().collect(),
            Item::Enum(e) => e.methods.iter().collect(),
            Item::Stmt(_) | Item::TypeAlias { .. } => vec![],
        })
        .collect();
    // Local functions become ordinary C functions.
    let mut funcs = funcs;
    let mut local = Vec::new();
    for f in &funcs {
        collect_local_funcs(&f.body, &mut local);
    }
    for item in &checked.program.items {
        if let Item::Stmt(s) = item {
            collect_local_funcs(&Block { stmts: vec![s.clone()] }, &mut local);
        }
    }
    let local: Vec<FuncDecl> = local;
    let local_refs: Vec<&FuncDecl> = local.iter().collect();
    funcs.extend(local_refs);

    let statics: Vec<&StaticDecl> = checked
        .program
        .items
        .iter()
        .flat_map(|item| match item {
            Item::Struct(s) => s.statics.iter().collect(),
            Item::Enum(e) => e.statics.iter().collect(),
            _ => vec![],
        })
        .collect();
    for f in &funcs {
        let proto = g.proto(f, &checked.funcs[&f.symbol]);
        writeln!(g.out, "{proto};").unwrap();
    }
    for st in &statics {
        g.statics.insert(st.unique.clone());
        writeln!(g.out, "static {} *{}(void);", c_type(st.resolved), static_accessor(&st.unique)).unwrap();
    }
    g.out.push('\n');

    // Static stored properties are initialized lazily, on first use, like Swift's.
    for st in &statics {
        let t = c_type(st.resolved);
        writeln!(g.out, "static {t} *{}(void) {{", static_accessor(&st.unique)).unwrap();
        g.indent = 1;
        g.line("static bool done = false;");
        g.line("if (!done) {");
        g.indent = 2;
        g.line("done = true;");
        g.push_scope(ScopeKind::Function);
        let v = g.expr(&st.init);
        let v = g.retain_e(st.resolved, &v);
        g.line(&format!("{} = {v};", var(&st.unique)));
        g.cleanup_from(0);
        g.scopes.clear();
        g.indent = 1;
        g.line("}");
        g.line(&format!("return &{};", var(&st.unique)));
        g.indent = 0;
        g.out.push_str("}\n\n");
    }

    for f in &funcs {
        let sig = &checked.funcs[&f.symbol];
        let proto = g.proto(f, sig);
        writeln!(g.out, "{proto} {{").unwrap();
        g.indent = 1;
        g.in_mutating = sig.owner.is_some_and(|(_, m)| m);
        g.in_init = f.kind == FuncKind::Init;
        g.push_scope(ScopeKind::Function);
        if g.in_init {
            // `self` starts with the stored property defaults (or zeroes).
            let t = sig.ret;
            let init = match t {
                Type::Struct(id) => {
                    let defaults = g.struct_defaults(id);
                    let fields = checked.structs[id.0 as usize].fields.clone();
                    let mut parts = Vec::new();
                    for (fi, d) in fields.iter().zip(defaults) {
                        if let Some(d) = d {
                            let v = g.expr(d);
                            parts.push(format!(".{} = {}", field(&fi.name), g.retain_e(fi.ty, &v)));
                        }
                    }
                    if parts.is_empty() { "{ 0 }".to_string() } else { format!("{{ {} }}", parts.join(", ")) }
                }
                _ => "{ 0 }".to_string(),
            };
            g.line(&format!("{} self_storage = {init};", c_type(t)));
            g.line(&format!("{} *v_self = &self_storage;", c_type(t)));
        }
        g.stmts(&f.body.stmts);
        if sig.ret == Type::Void || g.in_init {
            g.cleanup_from(0);
        }
        g.scopes.clear();
        if g.in_init {
            g.line("return self_storage;");
            g.in_init = false;
        } else if sig.ret != Type::Void {
            g.line("__builtin_unreachable();");
        }
        g.in_mutating = false;
        g.indent = 0;
        g.out.push_str("}\n\n");
    }

    g.out.push_str("int main(void) {\n");
    g.indent = 1;
    g.push_scope(ScopeKind::Function);
    let main_mark = g.scopes[0].mark.clone();
    for item in &checked.program.items {
        if let Item::Stmt(s) = item {
            let start = g.out.len();
            g.stmt_top(s);
            if g.out[start..].contains("ts_autorelease") {
                g.line(&format!("ts_drain({main_mark});"));
            }
        }
    }
    g.line("return 0;");
    g.out.push_str("}\n");
    g.out.replace("/*TS_LITERALS*/\n", &g.lit_defs)
}

/// Collects every function declared inside `b`, including nested ones.
fn collect_local_funcs(b: &Block, out: &mut Vec<FuncDecl>) {
    for s in &b.stmts {
        collect_local_funcs_stmt(s, out);
    }
}

fn collect_local_funcs_stmt(s: &Stmt, out: &mut Vec<FuncDecl>) {
    match &s.kind {
        StmtKind::LocalFunc(f) => {
            out.push((**f).clone());
            collect_local_funcs(&f.body, out);
        }
        StmtKind::If { then, els, .. } => {
            collect_local_funcs(then, out);
            if let Some(e) = els {
                collect_local_funcs(e, out);
            }
        }
        StmtKind::Guard { els: b, .. }
        | StmtKind::While { body: b, .. }
        | StmtKind::RepeatWhile { body: b, .. }
        | StmtKind::ForRange { body: b, .. }
        | StmtKind::Block(b) => collect_local_funcs(b, out),
        StmtKind::Switch { cases, .. } => {
            for c in cases {
                collect_local_funcs(&c.body, out);
            }
        }
        StmtKind::Labeled { body, .. } => collect_local_funcs_stmt(body, out),
        _ => {}
    }
}

fn struct_c_name(id: StructId) -> String {
    STRUCT_NAMES.with(|n| mangle("S_", &n.borrow()[id.0 as usize]))
}

fn c_type(t: Type) -> String {
    match t {
        Type::Int | Type::Int64 => "int64_t".into(),
        Type::Int8 => "int8_t".into(),
        Type::Int16 => "int16_t".into(),
        Type::Int32 => "int32_t".into(),
        Type::UInt | Type::UInt64 => "uint64_t".into(),
        Type::UInt8 => "uint8_t".into(),
        Type::UInt16 => "uint16_t".into(),
        Type::UInt32 => "uint32_t".into(),
        Type::Float => "float".into(),
        Type::Double => "double".into(),
        Type::Bool => "bool".into(),
        Type::String => "ts_str".into(),
        Type::Void => "void".into(),
        Type::Struct(id) | Type::Enum(id) => struct_c_name(id),
        Type::Optional(id) => format!("TO_{}", id.0),
        Type::Tuple(id) => format!("TT_{}", id.0),
        Type::Nil | Type::Unknown => unreachable!("unchecked type reached the backend"),
    }
}

/// A C call that prints `v` of type `t`. Values nested inside other values
/// print like Swift's `debugDescription`: strings quoted, and user types
/// qualified with the module name.
fn print_call(t: Type, nested: bool, v: &str) -> String {
    match t {
        Type::Int | Type::Int8 | Type::Int16 | Type::Int32 | Type::Int64 => format!("ts_print_int({v})"),
        Type::UInt | Type::UInt8 | Type::UInt16 | Type::UInt32 | Type::UInt64 => format!("ts_print_uint({v})"),
        Type::Float => format!("ts_print_float({v})"),
        Type::Double => format!("ts_print_double({v})"),
        Type::Bool => format!("ts_print_bool({v})"),
        Type::String if nested => format!("ts_print_quoted({v})"),
        Type::String => format!("ts_print_str({v})"),
        Type::Struct(_) | Type::Enum(_) | Type::Optional(_) | Type::Tuple(_) => {
            format!("ts_print_{}({v}, {nested})", c_type(t))
        }
        Type::Void | Type::Nil | Type::Unknown => unreachable!(),
    }
}

/// Mangles a (possibly Unicode) identifier into a valid C identifier.
fn mangle(prefix: &str, name: &str) -> String {
    let mut s = String::from(prefix);
    for c in name.chars() {
        if c.is_ascii_alphanumeric() || c == '_' {
            s.push(c);
        } else {
            write!(s, "_u{:X}_", c as u32).unwrap();
        }
    }
    s
}

fn var(name: &str) -> String {
    mangle("v_", name)
}

fn static_accessor(unique: &str) -> String {
    mangle("ts_static_", unique)
}

fn field(name: &str) -> String {
    mangle("m_", name)
}

fn case_field(name: &str) -> String {
    mangle("c_", name)
}

fn func(symbol: &str) -> String {
    mangle("f_", symbol)
}

fn c_string(s: &str) -> String {
    let mut out = String::from("\"");
    for b in s.bytes() {
        match b {
            b'"' => out.push_str("\\\""),
            b'\\' => out.push_str("\\\\"),
            b'\n' => out.push_str("\\n"),
            b'\t' => out.push_str("\\t"),
            b'\r' => out.push_str("\\r"),
            b'?' => out.push_str("\\?"), // avoid trigraphs
            0x20..=0x7e => out.push(b as char),
            _ => write!(out, "\\{:03o}", b).unwrap(),
        }
    }
    out.push('"');
    out
}

fn c_double(v: f64) -> String {
    if v.is_infinite() {
        return if v > 0.0 { "(1.0/0.0)".into() } else { "(-1.0/0.0)".into() };
    }
    let s = format!("{v:?}");
    if s.contains('.') || s.contains('e') { s } else { format!("{s}.0") }
}

#[derive(Clone, Debug)]
enum ScopeKind {
    Function,
    Block,
    Loop,
    Switch,
    Label(String),
}

/// A C block that owns references: its managed locals, released when control
/// leaves it, and the autorelease-pool mark to drain back to.
struct Scope {
    kind: ScopeKind,
    mark: String,
    locals: Vec<(String, Type)>,
}

struct Gen<'a> {
    out: String,
    indent: usize,
    tmp: usize,
    checked: &'a Checked,
    /// Inside a `mutating` method, `self` is a pointer.
    in_mutating: bool,
    /// Inside an `init`, which returns `self`.
    in_init: bool,
    /// Unique names of static stored properties, read through accessors.
    statics: HashSet<String>,
    /// Ownership scopes of the function being generated, outermost first.
    scopes: Vec<Scope>,
    /// String literal objects, by contents.
    lits: std::collections::HashMap<String, String>,
    lit_defs: String,
    /// Innermost-last: `None` for a loop, `Some(label)` for a switch.
    breaks: Vec<Option<String>>,
    /// Statement labels in scope: (Swift label, C break label, C continue label).
    labels: Vec<(String, String, String)>,
    /// The continue label for the loop about to be emitted, if it is labeled.
    pending_continue: Option<String>,
    /// Exit labels of the enclosing optional chains.
    opt_labels: Vec<String>,
    /// Generating top-level code, where `let`s are globals.
    top_level: bool,
    /// Types whose C definitions have been emitted.
    emitted: HashSet<Type>,
    module: String,
}

impl<'a> Gen<'a> {
    fn line(&mut self, s: &str) {
        for _ in 0..self.indent {
            self.out.push_str("    ");
        }
        self.out.push_str(s);
        self.out.push('\n');
    }

    fn fresh(&mut self) -> String {
        self.tmp += 1;
        format!("t_{}", self.tmp)
    }

    /// Runs `f` and returns the statements it emitted instead of keeping them.
    fn capture(&mut self, f: impl FnOnce(&mut Self) -> String) -> (String, String) {
        let saved = std::mem::take(&mut self.out);
        let indent = self.indent;
        self.indent = 0;
        let v = f(self);
        self.indent = indent;
        let emitted = std::mem::replace(&mut self.out, saved);
        (emitted, v)
    }

    fn proto(&self, f: &FuncDecl, sig: &FuncSig) -> String {
        let mut ps: Vec<String> = Vec::new();
        if let Some((id, mutating)) = sig.owner
            && matches!(f.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter)
        {
            let star = if mutating { " *" } else { " " };
            ps.push(format!("{}{star}v_self", struct_c_name(id)));
        }
        for (p, t) in f.params.iter().zip(&sig.params) {
            ps.push(format!("{} {}", c_type(*t), var(&p.name)));
        }
        let ps = if ps.is_empty() { "void".to_string() } else { ps.join(", ") };
        format!("static {} {}({})", c_type(sig.ret), func(&sig.symbol), ps)
    }

    /// Top-level statements: global variable declarations become assignments.
    fn stmt_top(&mut self, s: &Stmt) {
        if let StmtKind::VarDecl { name, init: Some(init), resolved, .. } = &s.kind {
            let v = self.expr(init);
            let v = self.retain_e(*resolved, &v);
            self.line(&format!("{} = {v};", var(name)));
        } else {
            self.top_level = true;
            self.stmt(s);
            self.top_level = false;
        }
    }

    // ---- ownership -------------------------------------------------------

    /// True if values of `t` hold references that need counting.
    fn managed(&self, t: Type) -> bool {
        match t {
            Type::String => true,
            Type::Struct(id) => self.checked.structs[id.0 as usize].fields.iter().any(|f| self.managed(f.ty)),
            Type::Enum(id) => {
                self.checked.structs[id.0 as usize].cases.iter().any(|c| c.payload.iter().any(|p| self.managed(p.1)))
            }
            Type::Optional(_) => self.managed(t.optional_inner().unwrap()),
            Type::Tuple(_) => t.tuple_elems().unwrap().iter().any(|e| self.managed(e.1)),
            _ => false,
        }
    }

    /// `v` with one more reference (for storing a borrowed value).
    fn retain_e(&self, t: Type, v: &str) -> String {
        match t {
            Type::String => format!("((ts_str)ts_retain({v}))"),
            _ if self.managed(t) => format!("ts_retain_{}({v})", c_type(t)),
            _ => v.to_string(),
        }
    }

    /// Hands an owned value to the autorelease pool, making it borrowed.
    fn autorelease_e(&self, t: Type, v: &str) -> String {
        match t {
            Type::String => format!("((ts_str)ts_autorelease({v}))"),
            _ if self.managed(t) => format!("ts_autorelease_{}({v})", c_type(t)),
            _ => v.to_string(),
        }
    }

    fn release_s(&self, t: Type, v: &str) -> Option<String> {
        match t {
            Type::String => Some(format!("ts_release({v});")),
            _ if self.managed(t) => Some(format!("ts_release_{}({v});", c_type(t))),
            _ => None,
        }
    }

    /// Stores `v` (borrowed) into the place `place`, releasing the old value.
    fn store(&mut self, t: Type, place: &str, v: &str) {
        if self.managed(t) {
            let n = self.fresh();
            let r = self.retain_e(t, v);
            let rel = self.release_s(t, place).unwrap();
            self.line(&format!("{{ {} {n} = {r}; {rel} {place} = {n}; }}", c_type(t)));
        } else {
            self.line(&format!("{place} = {v};"));
        }
    }

    fn push_scope(&mut self, kind: ScopeKind) {
        self.tmp += 1;
        let mark = format!("arp_{}", self.tmp);
        self.line(&format!("size_t {mark} = ts_arp_len;"));
        self.scopes.push(Scope { kind, mark, locals: Vec::new() });
    }

    /// Releases the locals of scopes `idx..` (innermost first) and drains
    /// the temporaries created since scope `idx` began.
    fn cleanup_from(&mut self, idx: usize) {
        let mut lines = Vec::new();
        for sc in self.scopes[idx..].iter().rev() {
            for (n, t) in sc.locals.iter().rev() {
                lines.extend(self.release_s(*t, n));
            }
        }
        lines.push(format!("ts_drain({});", self.scopes[idx].mark));
        for l in lines {
            self.line(&l);
        }
    }

    fn pop_scope(&mut self, emit_cleanup: bool) {
        if emit_cleanup {
            self.cleanup_from(self.scopes.len() - 1);
        }
        self.scopes.pop();
    }

    fn register_local(&mut self, c_name: String, t: Type) {
        if self.managed(t)
            && let Some(sc) = self.scopes.last_mut()
        {
            sc.locals.push((c_name, t));
        }
    }

    fn scope_index(&self, pred: impl Fn(&ScopeKind) -> bool) -> usize {
        self.scopes.iter().rposition(|s| pred(&s.kind)).expect("enclosing scope")
    }

    /// Emits statements, draining temporaries after each one that made any.
    fn stmts(&mut self, stmts: &[Stmt]) {
        for s in stmts {
            let start = self.out.len();
            self.stmt(s);
            if self.out[start..].contains("ts_autorelease")
                && let Some(sc) = self.scopes.last()
            {
                let mark = sc.mark.clone();
                self.line(&format!("ts_drain({mark});"));
            }
        }
    }

    /// One loop iteration: optional `while` conditions, then the body, then
    /// cleanup. Must be called inside the C loop's braces.
    fn loop_iteration(&mut self, conds: Option<&[Cond]>, body: &Block) {
        let cont = self.pending_continue.take();
        let top = std::mem::replace(&mut self.top_level, false);
        self.indent += 1;
        self.push_scope(ScopeKind::Loop);
        if let Some(conds) = conds {
            self.conds(conds, "break;");
        }
        self.breaks.push(None);
        self.stmts(&body.stmts);
        self.breaks.pop();
        self.pop_scope(true);
        if let Some(cont) = cont {
            // `continue label` jumps here (after cleaning up), then the loop advances.
            self.line(&format!("{cont}: ;"));
        }
        self.indent -= 1;
        self.top_level = top;
    }

    /// Declares a local, or assigns the global of that name at top level.
    /// The variable keeps its own reference to `value`.
    fn bind(&mut self, ty: Type, name: &str, mutable: bool, value: &str) {
        let v = self.retain_e(ty, value);
        if self.top_level {
            self.line(&format!("{} = {v};", var(name)));
        } else {
            let konst = if mutable { "" } else { "const " };
            self.line(&format!("{konst}{} {} = {v};", c_type(ty), var(name)));
            self.register_local(var(name), ty);
        }
    }

    /// Emits a condition list. Each failing condition releases the bindings
    /// made so far and runs `fail` (a C statement such as `goto x;` or
    /// `break;`); bindings are declared in the current C block.
    fn conds(&mut self, conds: &[Cond], fail: &str) {
        let mut bound: Vec<(String, Type)> = Vec::new();
        for c in conds {
            let undo: String = bound.iter().filter_map(|(n, t)| self.release_s(*t, n)).map(|s| s + " ").collect();
            match c {
                Cond::Expr(e) => {
                    let v = self.expr(e);
                    self.line(&format!("if (!({v})) {{ {undo}{fail} }}"));
                }
                Cond::Let { mutable, name, value, ty, .. } => {
                    let v = self.expr(value);
                    let t = self.hoist(value.ty, v);
                    self.line(&format!("if (!{t}.has) {{ {undo}{fail} }}"));
                    self.bind(*ty, name, *mutable, &format!("{t}.val"));
                    if !self.top_level && self.managed(*ty) {
                        bound.push((var(name), *ty));
                    }
                }
            }
        }
    }

    fn block(&mut self, b: &Block) {
        let top = std::mem::replace(&mut self.top_level, false);
        self.indent += 1;
        self.push_scope(ScopeKind::Block);
        self.stmts(&b.stmts);
        self.pop_scope(true);
        self.indent -= 1;
        self.top_level = top;
    }

    fn stmt(&mut self, s: &Stmt) {
        match &s.kind {
            StmtKind::VarDecl { name, init, resolved, mutable, .. } => {
                let v = self.expr(init.as_ref().unwrap());
                self.bind(*resolved, name, *mutable, &v);
            }
            StmtKind::Assign { target, op, value } => {
                let v = self.expr(value);
                let t = self.expr(target);
                match op {
                    AssignOp::Assign => self.store(target.ty, &t, &v),
                    AssignOp::Compound(bop) => {
                        let rhs = binary_c(*bop, target.ty, value.ty, &t, &v);
                        self.store(target.ty, &t, &rhs);
                    }
                }
            }
            StmtKind::Expr(e) => {
                if let ExprKind::Call { target: CallTarget::Builtin(b), args, .. } = &e.kind
                    && b == "print"
                {
                    self.print(args);
                    return;
                }
                let v = self.expr(e);
                self.line(&format!("(void)({v});"));
            }
            StmtKind::If { conds, then, els } => match conds.as_slice() {
                [Cond::Expr(cond)] => {
                    let c = self.expr(cond);
                    self.line(&format!("if ({c}) {{"));
                    self.block(then);
                    if let Some(els) = els {
                        self.line("} else {");
                        self.block(els);
                    }
                    self.line("}");
                }
                _ => {
                    // if let a = x, cond { ... } else { ... }
                    let label = format!("{}_else", self.fresh());
                    let top = std::mem::replace(&mut self.top_level, false);
                    self.line("{");
                    self.indent += 1;
                    self.push_scope(ScopeKind::Block);
                    self.conds(conds, &format!("goto {label};"));
                    self.line("{");
                    self.block(then);
                    self.line("}");
                    self.pop_scope(true);
                    let done = format!("{label}_done");
                    self.line(&format!("goto {done};"));
                    self.indent -= 1;
                    self.top_level = top;
                    self.line("}");
                    self.line(&format!("{label}:;"));
                    if let Some(els) = els {
                        self.line("{");
                        self.block(els);
                        self.line("}");
                    }
                    self.line(&format!("{done}:;"));
                }
            },
            StmtKind::Guard { conds, els } => {
                let label = format!("{}_guard", self.fresh());
                let before = self.scopes.last().map_or(0, |sc| sc.locals.len());
                self.conds(conds, &format!("goto {label};"));
                // The bindings exist only after the guard, not in its else block.
                let bound = self.scopes.last_mut().map(|sc| sc.locals.split_off(before)).unwrap_or_default();
                self.line(&format!("goto {label}_ok;"));
                self.line(&format!("{label}: {{"));
                self.block(els);
                self.line("}");
                self.line(&format!("{label}_ok:;"));
                if let Some(sc) = self.scopes.last_mut() {
                    sc.locals.extend(bound);
                }
            }
            StmtKind::TupleDecl { mutable, names, init, types } => {
                let v = self.expr(init);
                let t = self.hoist(init.ty, v);
                for (i, n) in names.iter().enumerate() {
                    if let Some((name, _)) = n {
                        self.bind(types[i], name, *mutable, &format!("{t}.p{i}"));
                    }
                }
            }
            StmtKind::While { conds, body } if matches!(conds.as_slice(), [Cond::Expr(c)] if !contains_call(c)) => {
                let [Cond::Expr(cond)] = conds.as_slice() else { unreachable!() };
                let c = self.expr(cond);
                self.line(&format!("while ({c}) {{"));
                self.loop_iteration(None, body);
                self.line("}");
            }
            StmtKind::While { conds, body } => {
                // Conditions may need hoisted temporaries or bindings, so
                // evaluate them at the top of every iteration.
                self.line("for (;;) {");
                self.loop_iteration(Some(conds), body);
                self.line("}");
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.line("do {");
                self.loop_iteration(None, body);
                let (pre, c) = self.capture(|g| g.expr(cond));
                if pre.is_empty() && !c.contains("ts_autorelease") {
                    self.line(&format!("}} while ({c});"));
                } else {
                    // A GNU statement expression keeps `continue` semantics.
                    let pre = pre.lines().map(str::trim).collect::<Vec<_>>().join(" ");
                    self.line(&format!(
                        "}} while (({{ size_t m = ts_arp_len; {pre} bool c = ({c}); ts_drain(m); c; }}));"
                    ));
                }
            }
            StmtKind::ForRange { var: v, lo, hi, inclusive, body, .. } => {
                let (l, h, i) = (self.fresh(), self.fresh(), self.fresh());
                let ct = c_type(lo.ty);
                let lv = self.expr(lo);
                let lv = if contains_call(hi) { self.hoist(lo.ty, lv) } else { lv };
                let hv = self.expr(hi);
                self.line("{");
                self.indent += 1;
                self.line(&format!("const {ct} {l} = {lv}, {h} = {hv};"));
                self.line(&format!("if ({l} > {h}) ts_fatal(\"Range requires lowerBound <= upperBound\");"));
                if *inclusive {
                    // Written so that `hi == Int.max` cannot overflow, and so
                    // that `continue` still advances the loop.
                    let d = self.fresh();
                    self.line(&format!("for ({ct} {i} = {l}, {d} = 0; !{d}; {d} = ({i} == {h}), {i} += !{d}) {{"));
                } else {
                    self.line(&format!("for ({ct} {i} = {l}; {i} < {h}; {i}++) {{"));
                }
                if let Some(v) = v {
                    self.indent += 1;
                    self.line(&format!("const {ct} {} = {i};", var(v)));
                    self.indent -= 1;
                }
                self.loop_iteration(None, body);
                self.line("}");
                self.indent -= 1;
                self.line("}");
            }
            StmtKind::Return(v) => {
                let fidx = self.scope_index(|k| matches!(k, ScopeKind::Function));
                match v {
                    Some(e) => {
                        let v = self.expr(e);
                        // Keep the result alive (and computed) across cleanup.
                        let r = self.fresh();
                        let rv = self.retain_e(e.ty, &v);
                        self.line(&format!("{} {r} = {rv};", c_type(e.ty)));
                        self.cleanup_from(fidx);
                        self.line(&format!("return {r};"));
                    }
                    None => {
                        self.cleanup_from(fidx);
                        if self.in_init {
                            self.line("return self_storage;");
                        } else {
                            self.line("return;");
                        }
                    }
                }
            }
            StmtKind::Break(Some(l)) => {
                let idx = self.scope_index(|k| matches!(k, ScopeKind::Label(x) if x == l));
                self.cleanup_from(idx);
                let target = self.labels.iter().rev().find(|x| x.0 == *l).expect("checked label").1.clone();
                self.line(&format!("goto {target};"));
            }
            StmtKind::Continue(Some(l)) => {
                // The labeled loop's iteration scope comes right after its label.
                let idx = self.scope_index(|k| matches!(k, ScopeKind::Label(x) if x == l)) + 1;
                self.cleanup_from(idx);
                let target = self.labels.iter().rev().find(|x| x.0 == *l).expect("checked label").2.clone();
                self.line(&format!("goto {target};"));
            }
            StmtKind::LocalFunc(_) => {}
            StmtKind::Labeled { label, body } => {
                let n = self.fresh();
                let (brk, cont) = (format!("{n}_break"), format!("{n}_continue"));
                self.labels.push((label.clone(), brk.clone(), cont.clone()));
                if matches!(
                    body.kind,
                    StmtKind::While { .. } | StmtKind::RepeatWhile { .. } | StmtKind::ForRange { .. }
                ) {
                    self.pending_continue = Some(cont);
                }
                self.line("{");
                self.indent += 1;
                self.push_scope(ScopeKind::Label(label.clone()));
                self.stmt(body);
                self.pending_continue = None;
                self.labels.pop();
                self.pop_scope(false);
                self.indent -= 1;
                self.line("}");
                self.line(&format!("{brk}: ;"));
            }
            StmtKind::Break(None) => match self.breaks.last().cloned().flatten() {
                Some(label) => {
                    let idx = self.scope_index(|k| matches!(k, ScopeKind::Switch));
                    self.cleanup_from(idx);
                    self.line(&format!("goto {label};"));
                }
                None => {
                    let idx = self.scope_index(|k| matches!(k, ScopeKind::Loop));
                    self.cleanup_from(idx);
                    self.line("break;");
                }
            },
            StmtKind::Switch { subject, cases } => self.switch(subject, cases),
            StmtKind::Continue(None) => {
                let idx = self.scope_index(|k| matches!(k, ScopeKind::Loop));
                self.cleanup_from(idx);
                self.line("continue;");
            }
            StmtKind::Block(b) => {
                self.line("{");
                self.block(b);
                self.line("}");
            }
        }
    }

    fn print(&mut self, args: &[Arg]) {
        let mut sep = "ts_print_cstr(\" \")".to_string();
        let mut term = "ts_print_cstr(\"\\n\")".to_string();
        let mut values = Vec::new();
        for a in args {
            match a.label.as_deref() {
                Some("separator") => {
                    let v = self.expr(&a.value);
                    sep = format!("ts_print_str({})", self.hoist(Type::String, v));
                }
                Some("terminator") => {
                    let v = self.expr(&a.value);
                    term = format!("ts_print_str({})", self.hoist(Type::String, v));
                }
                _ => values.push(&a.value),
            }
        }
        for (i, v) in values.iter().enumerate() {
            if i > 0 {
                self.line(&format!("{sep};"));
            }
            self.print_value(v);
        }
        self.line(&format!("{term};"));
    }

    fn print_value(&mut self, e: &Expr) {
        if let ExprKind::Str(parts) = &e.kind {
            for p in parts {
                match p {
                    InterpPart::Lit(s) => {
                        let l = self.str_lit(s);
                        self.line(&format!("ts_print_str({l});"));
                    }
                    InterpPart::Expr(x) => self.print_value(x),
                }
            }
            return;
        }
        if let ExprKind::Paren(inner) = &e.kind {
            return self.print_value(inner);
        }
        let v = self.expr(e);
        let call = print_call(e.ty, false, &v);
        self.line(&format!("{call};"));
    }

    /// Returns a C expression. Calls are hoisted into temporaries where
    /// needed so that evaluation order matches Swift's left-to-right order.
    fn expr(&mut self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Int(v) => {
                let lit = if e.ty.is_float() {
                    c_double(*v as f64)
                } else if *v == i64::MIN as i128 {
                    "INT64_MIN".into()
                } else if *v > i64::MAX as i128 {
                    format!("UINT64_C({v})")
                } else {
                    format!("INT64_C({v})")
                };
                match e.ty {
                    Type::Int | Type::Int64 | Type::Double => lit,
                    t => format!("(({}){lit})", c_type(t)),
                }
            }
            ExprKind::Float(v) if e.ty == Type::Float => format!("((float){})", c_double(*v)),
            ExprKind::Float(v) => c_double(*v),
            ExprKind::Bool(b) => b.to_string(),
            ExprKind::Str(parts) => {
                if parts.is_empty() {
                    return self.str_lit("");
                }
                if let [InterpPart::Lit(s)] = parts.as_slice() {
                    return self.str_lit(s);
                }
                // Interpolation: evaluate the parts, then print them into a buffer.
                let mut vals = Vec::new();
                for p in parts {
                    if let InterpPart::Expr(x) = p {
                        let v = self.expr(x);
                        vals.push(self.hoist(x.ty, v));
                    }
                }
                let b = self.fresh();
                self.line(&format!("ts_sb {b} = {{ 0 }};"));
                self.line(&format!("{{ ts_sb *saved = ts_capture; ts_capture = &{b};"));
                let mut it = vals.into_iter();
                for p in parts {
                    match p {
                        InterpPart::Lit(s) => {
                            let l = self.str_lit(s);
                            self.line(&format!("    ts_print_str({l});"));
                        }
                        InterpPart::Expr(x) => {
                            let v = it.next().unwrap();
                            let call = print_call(x.ty, false, &v);
                            self.line(&format!("    {call};"));
                        }
                    }
                }
                self.line("ts_capture = saved; }");
                let r = self.autorelease_e(Type::String, &format!("ts_sb_finish(&{b})"));
                self.hoist(Type::String, r)
            }
            ExprKind::Name(n) if self.statics.contains(n) => format!("(*{}())", static_accessor(n)),
            ExprKind::Name(n) => var(n),
            ExprKind::SelfRef => {
                if self.in_mutating {
                    "(*v_self)".into()
                } else {
                    "v_self".into()
                }
            }
            ExprKind::ImplicitMember(..) => unreachable!("implicit member reached the backend"),
            ExprKind::Nil => format!("(({}){{ 0 }})", c_type(e.ty)),
            ExprKind::InjectOptional(x) => {
                let v = self.expr(x);
                format!("(({}){{ .has = true, .val = {v} }})", c_type(e.ty))
            }
            ExprKind::ForceUnwrap(x) => {
                let v = self.expr(x);
                let t = self.hoist(x.ty, v);
                self.line(&format!(
                    "if (!{t}.has) ts_fatal(\"Unexpectedly found nil while unwrapping an Optional value\");"
                ));
                format!("{t}.val")
            }
            ExprKind::BindOptional(x) => {
                let v = self.expr(x);
                let t = self.hoist(x.ty, v);
                let label = self.opt_labels.last().expect("optional chain label").clone();
                self.line(&format!("if (!{t}.has) goto {label};"));
                format!("{t}.val")
            }
            ExprKind::OptionalEval(inner) => {
                let res = self.fresh();
                let label = format!("{res}_nil");
                if e.ty != Type::Void {
                    self.line(&format!("{} {res} = {{ 0 }};", c_type(e.ty)));
                }
                self.line("{");
                self.indent += 1;
                self.opt_labels.push(label.clone());
                let v = self.expr(inner);
                self.opt_labels.pop();
                if e.ty == Type::Void {
                    self.line(&format!("(void)({v});"));
                } else if inner.ty == e.ty {
                    self.line(&format!("{res} = {v};"));
                } else {
                    self.line(&format!("{res} = ({}){{ .has = true, .val = {v} }};", c_type(e.ty)));
                }
                self.indent -= 1;
                self.line("}");
                self.line(&format!("{label}:;"));
                if e.ty == Type::Void { "(void)0".into() } else { res }
            }
            ExprKind::Coalesce(l, r) => {
                let lv = self.expr(l);
                let t = self.hoist(l.ty, lv);
                let res = self.fresh();
                self.line(&format!("{} {res};", c_type(e.ty)));
                let take = if e.ty == l.ty { t.clone() } else { format!("{t}.val") };
                self.line(&format!("if ({t}.has) {{ {res} = {take}; }} else {{"));
                self.indent += 1;
                let rv = self.expr(r);
                self.line(&format!("{res} = {rv};"));
                self.indent -= 1;
                self.line("}");
                res
            }
            ExprKind::Ternary(c, a, b) => {
                let cv = self.expr(c);
                if !contains_call(a) && !contains_call(b) {
                    let av = self.expr(a);
                    let bv = self.expr(b);
                    return format!("({cv} ? {av} : {bv})");
                }
                let res = self.fresh();
                self.line(&format!("{} {res};", c_type(e.ty)));
                self.line(&format!("if ({cv}) {{"));
                self.indent += 1;
                let av = self.expr(a);
                self.line(&format!("{res} = {av};"));
                self.indent -= 1;
                self.line("} else {");
                self.indent += 1;
                let bv = self.expr(b);
                self.line(&format!("{res} = {bv};"));
                self.indent -= 1;
                self.line("}");
                res
            }
            ExprKind::Tuple(elems) => {
                let any_call = elems.iter().any(|(_, x)| contains_call(x));
                let mut vals = Vec::new();
                for (_, x) in elems {
                    let v = self.expr(x);
                    vals.push(if any_call { self.hoist(x.ty, v) } else { v });
                }
                format!("(({}){{ {} }})", c_type(e.ty), vals.join(", "))
            }
            ExprKind::TupleField(base, i) => {
                let b = self.expr(base);
                format!("{b}.p{i}")
            }
            ExprKind::EnumLit(id, idx) => format!("(({}){{ .tag = {idx} }})", struct_c_name(*id)),
            ExprKind::RawValue(base) => {
                let Type::Enum(id) = base.ty else { unreachable!() };
                let b = self.expr(base);
                format!("ts_raw_{}({b})", struct_c_name(id))
            }
            ExprKind::Member(base, name, _) if base.ty == Type::String => {
                let b = self.expr(base);
                match name.as_str() {
                    "count" => format!("ts_str_count({b})"),
                    _ => format!("({b}->len == 0)"),
                }
            }
            ExprKind::Member(base, name, _) => {
                let b = self.expr(base);
                format!("{b}.{}", field(name))
            }
            ExprKind::Paren(i) => self.expr(i),
            ExprKind::Unary(op, i) => {
                let v = self.expr(i);
                match op {
                    UnOp::Neg if i.ty.is_integer() => format!("ts_neg_{}({v})", int_suffix(i.ty)),
                    UnOp::Neg => format!("(-{v})"),
                    UnOp::Not => format!("(!{v})"),
                    UnOp::BitNot => format!("(({})~{v})", c_type(i.ty)),
                }
            }
            ExprKind::Binary(op, l, r) => {
                if matches!(op, BinOp::And | BinOp::Or) && contains_call(r) {
                    // Keep short-circuiting even when the rhs needed hoisting.
                    let t = self.fresh();
                    let lv = self.expr(l);
                    self.line(&format!("bool {t} = {lv};"));
                    let guard = if *op == BinOp::And { t.clone() } else { format!("!{t}") };
                    self.line(&format!("if ({guard}) {{"));
                    self.indent += 1;
                    let rv = self.expr(r);
                    self.line(&format!("{t} = {rv};"));
                    self.indent -= 1;
                    self.line("}");
                    return t;
                }
                let lv = self.expr(l);
                let lv = if contains_call(r) { self.hoist(l.ty, lv) } else { lv };
                let rv = self.expr(r);
                binary_c(*op, l.ty, r.ty, &lv, &rv)
            }
            ExprKind::Call { callee, args, target } => self.call(e, callee, args, target),
        }
    }

    /// A string literal object (immortal, so never counted).
    fn str_lit(&mut self, s: &str) -> String {
        if let Some(n) = self.lits.get(s) {
            return format!("(&{n})");
        }
        let n = format!("ts_lit_{}", self.lits.len());
        writeln!(self.lit_defs, "static ts_string {n} = {{ {{ -1, NULL }}, {}, {} }};", s.len(), c_string(s)).unwrap();
        self.lits.insert(s.to_string(), n.clone());
        format!("(&{n})")
    }

    /// Emits `ts_retain_T`, `ts_release_T` and `ts_autorelease_T` for a
    /// managed composite type.
    fn arc_helpers(&mut self, t: Type) {
        if !self.managed(t) {
            return;
        }
        let name = c_type(t);
        let component = |g: &Self, op: &str, ty: Type, acc: String| -> Option<String> {
            match ty {
                Type::String => Some(format!("ts_{op}({acc});")),
                _ if g.managed(ty) => Some(format!("ts_{op}_{}({acc});", c_type(ty))),
                _ => None,
            }
        };
        let mut out = String::new();
        for op in ["retain", "release", "autorelease"] {
            let mut body = String::new();
            match t {
                Type::Struct(id) => {
                    for f in &self.checked.structs[id.0 as usize].fields {
                        if let Some(s) = component(self, op, f.ty, format!("v.{}", field(&f.name))) {
                            writeln!(body, "    {s}").unwrap();
                        }
                    }
                }
                Type::Tuple(_) => {
                    for (i, (_, et)) in t.tuple_elems().unwrap().iter().enumerate() {
                        if let Some(s) = component(self, op, *et, format!("v.p{i}")) {
                            writeln!(body, "    {s}").unwrap();
                        }
                    }
                }
                Type::Optional(_) => {
                    let s = component(self, op, t.optional_inner().unwrap(), "v.val".into()).unwrap();
                    writeln!(body, "    if (v.has) {s}").unwrap();
                }
                Type::Enum(id) => {
                    body.push_str("    switch (v.tag) {\n");
                    for (i, c) in self.checked.structs[id.0 as usize].cases.iter().enumerate() {
                        let parts: Vec<String> = c
                            .payload
                            .iter()
                            .enumerate()
                            .filter_map(|(k, p)| component(self, op, p.1, format!("v.u.{}.p{k}", case_field(&c.name))))
                            .collect();
                        if !parts.is_empty() {
                            writeln!(body, "    case {i}: {} break;", parts.join(" ")).unwrap();
                        }
                    }
                    body.push_str("    }\n");
                }
                _ => unreachable!(),
            }
            if op == "release" {
                writeln!(out, "static void ts_release_{name}({name} v) {{\n{body}}}\n").unwrap();
            } else {
                writeln!(out, "static {name} ts_{op}_{name}({name} v) {{\n{body}    return v;\n}}\n").unwrap();
            }
        }
        self.out.push_str(&out);
    }

    fn hoist(&mut self, ty: Type, v: String) -> String {
        let t = self.fresh();
        let ct = c_type(ty);
        let q = if ct.starts_with("const ") { "" } else { "const " };
        self.line(&format!("{q}{ct} {t} = {v};"));
        t
    }

    /// Evaluates arguments left to right, hoisting where order matters.
    fn args(&mut self, args: &[Arg]) -> Vec<String> {
        let mut vals = Vec::new();
        for a in args {
            let mut v = self.expr(&a.value);
            // A borrowed argument could be released by the callee (through a
            // global or `self`), so keep it alive until the statement ends.
            if self.managed(a.value.ty) && !v.contains("ts_autorelease") && !v.starts_with("(&ts_lit") {
                let t = a.value.ty;
                v = self.autorelease_e(t, &self.retain_e(t, &v));
            }
            vals.push(if args.len() > 1 && contains_call_any(args) { self.hoist(a.value.ty, v) } else { v });
        }
        vals
    }

    fn call(&mut self, e: &Expr, callee: &Callee, args: &[Arg], target: &CallTarget) -> String {
        let s = match target {
            CallTarget::Unresolved => unreachable!("unresolved call reached the backend"),
            CallTarget::Builtin(name) if name.starts_with("String.") => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                let r = self.expr(recv);
                let r = self.hoist(Type::String, r);
                let vals = self.args(args);
                return match name.as_str() {
                    "String.hasPrefix" => format!("ts_str_has_prefix({r}, {})", vals[0]),
                    "String.hasSuffix" => format!("ts_str_has_suffix({r}, {})", vals[0]),
                    "String.uppercased" => {
                        let v = self.autorelease_e(Type::String, &format!("ts_str_map_case({r}, true)"));
                        self.hoist(Type::String, v)
                    }
                    _ => {
                        let v = self.autorelease_e(Type::String, &format!("ts_str_map_case({r}, false)"));
                        self.hoist(Type::String, v)
                    }
                };
            }
            CallTarget::Builtin(name) => return self.builtin(e, name, args),
            CallTarget::Func(symbol) => {
                let vals = self.args(args);
                format!("{}({})", func(symbol), vals.join(", "))
            }
            CallTarget::Init(id, mapping) => {
                let vals = self.args(args);
                let info = &self.checked.structs[id.0 as usize];
                let defaults = self.struct_defaults(*id);
                let mut inits = Vec::new();
                for (i, f) in info.fields.iter().enumerate() {
                    let v = match mapping[i] {
                        Some(a) => vals[a].clone(),
                        None => self.expr(defaults[i].expect("field default")),
                    };
                    inits.push(format!(".{} = {v}", field(&f.name)));
                }
                let body = if inits.is_empty() { "0".to_string() } else { inits.join(", ") };
                format!("(({}){{ {body} }})", struct_c_name(*id))
            }
            CallTarget::RawInit(id) => {
                let vals = self.args(args);
                format!("ts_rawinit_{}({})", struct_c_name(*id), vals[0])
            }
            CallTarget::EnumCase(id, idx) => {
                let vals = self.args(args);
                let case = &self.checked.structs[id.0 as usize].cases[*idx];
                format!(
                    "(({}){{ .tag = {idx}, .u.{} = {{ {} }} }})",
                    struct_c_name(*id),
                    case_field(&case.name),
                    vals.join(", ")
                )
            }
            CallTarget::Method { symbol, mutating } => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                let r = self.expr(recv);
                let r = if *mutating {
                    format!("&{r}")
                } else if contains_call(recv) && contains_call_any(args) {
                    self.hoist(recv.ty, r)
                } else {
                    r
                };
                let mut vals = vec![r];
                vals.extend(self.args(args));
                format!("{}({})", func(symbol), vals.join(", "))
            }
        };
        if e.ty == Type::Void {
            s
        } else if matches!(target, CallTarget::Func(_) | CallTarget::Method { .. }) {
            // Functions return owned (+1) values; the pool takes them over.
            let s = self.autorelease_e(e.ty, &s);
            self.hoist(e.ty, s)
        } else {
            // Constructions just assemble borrowed parts.
            self.hoist(e.ty, s)
        }
    }

    /// Emits the C definition of `t` (and everything it contains) once.
    fn ensure_type(&mut self, t: Type) {
        if !matches!(t, Type::Struct(_) | Type::Enum(_) | Type::Optional(_) | Type::Tuple(_)) || !self.emitted.insert(t)
        {
            return;
        }
        let deps: Vec<Type> = match t {
            Type::Struct(id) => self.checked.structs[id.0 as usize].fields.iter().map(|f| f.ty).collect(),
            Type::Enum(id) => {
                self.checked.structs[id.0 as usize].cases.iter().flat_map(|c| c.payload.iter().map(|p| p.1)).collect()
            }
            Type::Optional(_) => vec![t.optional_inner().unwrap()],
            Type::Tuple(_) => t.tuple_elems().unwrap().into_iter().map(|e| e.1).collect(),
            _ => unreachable!(),
        };
        for d in deps {
            self.ensure_type(d);
        }
        let module = self.module.clone();
        match t {
            Type::Struct(id) => self.struct_def(id, &module),
            Type::Enum(id) => self.enum_def(id, &module),
            Type::Optional(_) => self.optional_def(t),
            Type::Tuple(_) => self.tuple_def(t),
            _ => unreachable!(),
        }
        self.arc_helpers(t);
    }

    fn emit_globals(&mut self) {
        for (name, ty) in &self.checked.globals {
            writeln!(self.out, "static {} {};", c_type(*ty), var(name)).unwrap();
        }
        self.out.push('\n');
    }

    fn struct_def(&mut self, id: StructId, module: &str) {
        let info = &self.checked.structs[id.0 as usize];
        let name = struct_c_name(id);
        let mut out = String::new();
        writeln!(out, "typedef struct {name} {{").unwrap();
        for f in &info.fields {
            writeln!(out, "    {} {};", c_type(f.ty), field(&f.name)).unwrap();
        }
        if info.fields.is_empty() {
            out.push_str("    char _empty;\n");
        }
        writeln!(out, "}} {name};\n").unwrap();
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        writeln!(out, "    if (qualified) ts_print_cstr({});", c_string(&format!("{module}."))).unwrap();
        writeln!(out, "    ts_print_cstr({});", c_string(&format!("{}(", info.name))).unwrap();
        for (i, f) in info.fields.iter().enumerate() {
            let sep = if i == 0 { "" } else { ", " };
            writeln!(out, "    ts_print_cstr({});", c_string(&format!("{sep}{}: ", f.name))).unwrap();
            writeln!(out, "    {};", print_call(f.ty, true, &format!("v.{}", field(&f.name)))).unwrap();
        }
        out.push_str("    ts_print_cstr(\")\");\n}\n\n");
        self.out.push_str(&out);
    }

    fn optional_def(&mut self, t: Type) {
        let inner = t.optional_inner().unwrap();
        let name = c_type(t);
        let mut out = String::new();
        writeln!(out, "typedef struct {name} {{ bool has; {} val; }} {name};\n", c_type(inner)).unwrap();
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        out.push_str("    (void)qualified;\n");
        out.push_str("    if (!v.has) { ts_print_cstr(\"nil\"); return; }\n");
        out.push_str("    ts_print_cstr(\"Optional(\");\n");
        writeln!(out, "    {};", print_call(inner, true, "v.val")).unwrap();
        out.push_str("    ts_print_cstr(\")\");\n}\n\n");
        if is_equatable(self.checked, inner) {
            let eq = binary_c(BinOp::Eq, inner, inner, "a.val", "b.val");
            writeln!(
                out,
                "static inline bool ts_eq_{name}({name} a, {name} b) {{\n    return a.has == b.has && (!a.has || {eq});\n}}\n"
            )
            .unwrap();
        }
        self.out.push_str(&out);
    }

    fn tuple_def(&mut self, t: Type) {
        let elems = t.tuple_elems().unwrap();
        let name = c_type(t);
        let mut out = String::new();
        write!(out, "typedef struct {name} {{").unwrap();
        for (i, (_, et)) in elems.iter().enumerate() {
            write!(out, " {} p{i};", c_type(*et)).unwrap();
        }
        writeln!(out, " }} {name};\n").unwrap();
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        out.push_str("    (void)qualified;\n    ts_print_cstr(\"(\");\n");
        for (i, (label, et)) in elems.iter().enumerate() {
            let mut prefix = if i == 0 { String::new() } else { ", ".into() };
            if let Some(l) = label {
                prefix.push_str(&format!("{l}: "));
            }
            if !prefix.is_empty() {
                writeln!(out, "    ts_print_cstr({});", c_string(&prefix)).unwrap();
            }
            writeln!(out, "    {};", print_call(*et, true, &format!("v.p{i}"))).unwrap();
        }
        out.push_str("    ts_print_cstr(\")\");\n}\n\n");
        self.out.push_str(&out);
    }

    fn enum_def(&mut self, id: StructId, module: &str) {
        let checked: &'a Checked = self.checked;
        let info = &checked.structs[id.0 as usize];
        let name = struct_c_name(id);
        let mut out = String::new();
        writeln!(out, "typedef struct {name} {{\n    int64_t tag;").unwrap();
        if info.cases.iter().any(|c| !c.payload.is_empty()) {
            out.push_str("    union {\n");
            for c in info.cases.iter().filter(|c| !c.payload.is_empty()) {
                out.push_str("        struct {");
                for (i, (_, t)) in c.payload.iter().enumerate() {
                    write!(out, " {} p{i};", c_type(*t)).unwrap();
                }
                writeln!(out, " }} {};", case_field(&c.name)).unwrap();
            }
            out.push_str("    } u;\n");
        }
        writeln!(out, "}} {name};\n").unwrap();
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        writeln!(out, "    if (qualified) ts_print_cstr({});", c_string(&format!("{module}.{}.", info.name))).unwrap();
        out.push_str("    switch (v.tag) {\n");
        for (i, c) in info.cases.iter().enumerate() {
            writeln!(out, "    case {i}:").unwrap();
            writeln!(out, "        ts_print_cstr({});", c_string(&c.name)).unwrap();
            if !c.payload.is_empty() {
                out.push_str("        ts_print_cstr(\"(\");\n");
                for (k, (label, t)) in c.payload.iter().enumerate() {
                    let mut prefix = if k == 0 { String::new() } else { ", ".into() };
                    if let Some(l) = label {
                        prefix.push_str(&format!("{l}: "));
                    }
                    if !prefix.is_empty() {
                        writeln!(out, "        ts_print_cstr({});", c_string(&prefix)).unwrap();
                    }
                    let access = format!("v.u.{}.p{k}", case_field(&c.name));
                    writeln!(out, "        {};", print_call(*t, true, &access)).unwrap();
                }
                out.push_str("        ts_print_cstr(\")\");\n");
            }
            out.push_str("        break;\n");
        }
        out.push_str("    }\n}\n\n");
        if let Some(rt) = info.raw_type {
            let vals: Vec<String> = info
                .cases
                .iter()
                .map(|c| match c.raw.as_ref().unwrap() {
                    crate::sema::RawValue::Int(v) => format!("INT64_C({v})"),
                    crate::sema::RawValue::Str(s) => self.str_lit(s),
                })
                .collect();
            writeln!(
                out,
                "static inline {} ts_raw_{name}({name} v) {{\n    static const {} table[] = {{ {} }};\n    return table[v.tag];\n}}\n",
                c_type(rt),
                c_type(rt),
                vals.join(", ")
            )
            .unwrap();
        }
        self.out.push_str(&out);
    }

    fn switch(&mut self, subject: &Expr, cases: &[SwitchCase]) {
        let sw = self.fresh();
        let end = format!("{sw}_end");
        let top = std::mem::replace(&mut self.top_level, false);
        self.line("{");
        self.indent += 1;
        self.push_scope(ScopeKind::Switch);
        let sv = self.expr(subject);
        self.line(&format!("const {} {sw} = {sv};", c_type(subject.ty)));
        let mut has_default = false;
        for case in cases {
            if case.patterns.is_empty() {
                has_default = true;
                self.line("{");
            } else {
                let conds: Vec<String> = case.patterns.iter().map(|p| self.pattern_cond(p, &sw, subject.ty)).collect();
                self.line(&format!("if ({}) {{", conds.join(" || ")));
            }
            self.indent += 1;
            self.push_scope(ScopeKind::Block);
            let case_scope = self.scopes.len() - 1;
            if let [p] = case.patterns.as_slice() {
                let mut binds = Vec::new();
                pattern_binds(p, &sw, self.checked, &mut binds);
                for (name, ty, mutable, access) in binds {
                    self.bind(ty, &name, mutable, &access);
                }
            }
            let guarded = if let Some(g) = &case.guard {
                let c = self.expr(g);
                self.line(&format!("if ({c}) {{"));
                self.indent += 1;
                true
            } else {
                false
            };
            self.breaks.push(Some(end.clone()));
            self.stmts(&case.body.stmts);
            self.breaks.pop();
            self.cleanup_from(case_scope);
            self.line(&format!("goto {end};"));
            if guarded {
                self.indent -= 1;
                self.line("}");
                // The guard failed: undo the bindings and try the next case.
                self.cleanup_from(case_scope);
            }
            self.pop_scope(false);
            self.indent -= 1;
            self.line("}");
        }
        if !has_default {
            self.line("ts_fatal(\"unreachable: switch is exhaustive\");");
        }
        self.line(&format!("{end}:;"));
        self.pop_scope(true);
        self.indent -= 1;
        self.line("}");
        self.top_level = top;
    }

    /// A C condition testing whether `acc` (of type `ty`) matches `p`.
    fn pattern_cond(&mut self, p: &Pattern, acc: &str, ty: Type) -> String {
        match &p.kind {
            PatternKind::Wildcard | PatternKind::Bind { .. } => "1".into(),
            PatternKind::Expr(e) => {
                let (pre, v) = self.capture(|g| g.expr(e));
                let v = if pre.is_empty() {
                    v
                } else {
                    format!("({{ {} {v}; }})", pre.lines().map(str::trim).collect::<Vec<_>>().join(" "))
                };
                binary_c(BinOp::Eq, ty, ty, acc, &v)
            }
            PatternKind::Range { lo, hi, inclusive } => {
                let l = self.expr(lo);
                let h = self.expr(hi);
                let op = if *inclusive { "<=" } else { "<" };
                format!("({acc} >= {l} && {acc} {op} {h})")
            }
            PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
                let case = &self.checked.structs[id.0 as usize].cases[*idx];
                let mut conds = vec![format!("{acc}.tag == {idx}")];
                let cf = case_field(&case.name);
                let payload = case.payload.clone();
                for (k, (_, sp)) in subpatterns.iter().enumerate() {
                    let c = self.pattern_cond(sp, &format!("{acc}.u.{cf}.p{k}"), payload[k].1);
                    if c != "1" {
                        conds.push(c);
                    }
                }
                format!("({})", conds.join(" && "))
            }
            PatternKind::EnumCase { resolved: None, .. } => unreachable!(),
        }
    }

    fn struct_defaults(&self, id: StructId) -> Vec<Option<&'a Expr>> {
        let checked: &'a Checked = self.checked;
        let name = &checked.structs[id.0 as usize].name;
        for item in &checked.program.items {
            if let Item::Struct(s) = item
                && &s.name == name
            {
                return s.fields.iter().map(|f| f.default.as_ref()).collect();
            }
        }
        unreachable!()
    }

    fn builtin(&mut self, e: &Expr, name: &str, args: &[Arg]) -> String {
        let vals = self.args(args);
        match name {
            "print" => unreachable!("print is a statement-level builtin"),
            _ if Type::numeric_by_name(name).is_some() => {
                let (src, dst, v) = (args[0].value.ty, e.ty, &vals[0]);
                let ct = c_type(dst);
                if dst.is_float() || args[0].label.is_some() || src == dst {
                    return format!("(({ct})({v}))");
                }
                let sfx = int_suffix(dst);
                if src.is_float() {
                    return format!("ts_from_double_{sfx}((double)({v}), \"{src}\", \"{dst}\")");
                }
                let (slo, shi) = src.int_range().unwrap();
                let (dlo, dhi) = dst.int_range().unwrap();
                if slo >= dlo && shi <= dhi {
                    format!("(({ct})({v}))")
                } else if slo < 0 {
                    format!("ts_from_i64_{sfx}((int64_t)({v}))")
                } else {
                    format!("ts_from_u64_{sfx}((uint64_t)({v}))")
                }
            }
            "abs" if e.ty.is_integer() => format!("ts_abs_{}({})", int_suffix(e.ty), vals[0]),
            "abs" if e.ty == Type::Float => format!("fabsf({})", vals[0]),
            "abs" => format!("fabs({})", vals[0]),
            "min" | "max" => {
                let a = self.hoist(e.ty, vals[0].clone());
                let b = self.hoist(e.ty, vals[1].clone());
                let cmp = if name == "min" { "<" } else { ">" };
                format!("({b} {cmp} {a} ? {b} : {a})")
            }
            "precondition" => {
                let msg = vals.get(1).cloned().unwrap_or_else(|| "NULL".into());
                format!("ts_precondition({}, {msg})", vals[0])
            }
            "fatalError" => {
                let msg = vals.first().cloned().unwrap_or_else(|| "NULL".into());
                format!("ts_fatal_str({msg})")
            }
            "String" if args.len() == 2 => {
                let v = self.autorelease_e(Type::String, &format!("ts_str_repeat({}, {})", vals[0], vals[1]));
                self.hoist(Type::String, v)
            }
            "String" if args[0].value.ty == Type::String => vals[0].clone(),
            "String" => {
                let v = self.hoist(args[0].value.ty, vals[0].clone());
                let b = self.fresh();
                let call = print_call(args[0].value.ty, false, &v);
                self.line(&format!(
                    "ts_sb {b} = {{ 0 }}; {{ ts_sb *saved = ts_capture; ts_capture = &{b}; {call}; ts_capture = saved; }}"
                ));
                let r = self.autorelease_e(Type::String, &format!("ts_sb_finish(&{b})"));
                self.hoist(Type::String, r)
            }
            other => unreachable!("unknown builtin {other}"),
        }
    }
}

/// Collects `(name, type, mutable, access path)` for each variable a pattern binds.
fn pattern_binds(p: &Pattern, acc: &str, checked: &Checked, out: &mut Vec<(String, Type, bool, String)>) {
    match &p.kind {
        PatternKind::Bind { name, mutable, ty } => out.push((name.clone(), *ty, *mutable, acc.to_string())),
        PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
            let case = &checked.structs[id.0 as usize].cases[*idx];
            for (k, (_, sp)) in subpatterns.iter().enumerate() {
                pattern_binds(sp, &format!("{acc}.u.{}.p{k}", case_field(&case.name)), checked, out);
            }
        }
        _ => {}
    }
}

fn is_equatable(checked: &Checked, t: Type) -> bool {
    match t {
        Type::Bool | Type::String => true,
        t if t.is_numeric() => true,
        Type::Enum(id) => checked.structs[id.0 as usize].is_simple_enum(),
        Type::Optional(_) => is_equatable(checked, t.optional_inner().unwrap()),
        _ => false,
    }
}

fn contains_call_any(args: &[Arg]) -> bool {
    args.iter().any(|a| contains_call(&a.value))
}

fn contains_call(e: &Expr) -> bool {
    match &e.kind {
        // These lower to statements, so they count as calls for ordering.
        ExprKind::Call { .. }
        | ExprKind::ForceUnwrap(_)
        | ExprKind::OptionalEval(_)
        | ExprKind::BindOptional(_)
        | ExprKind::Coalesce(..) => true,
        ExprKind::Ternary(c, a, b) => contains_call(c) || contains_call(a) || contains_call(b),
        ExprKind::Tuple(elems) => elems.iter().any(|(_, x)| contains_call(x)),
        ExprKind::TupleField(i, _) | ExprKind::InjectOptional(i) | ExprKind::RawValue(i) => contains_call(i),
        ExprKind::Paren(i) | ExprKind::Unary(_, i) | ExprKind::Member(i, _, _) => contains_call(i),
        ExprKind::Binary(op, l, r) => {
            (*op == BinOp::Add && l.ty == Type::String) || contains_call(l) || contains_call(r)
        }
        ExprKind::Str(parts) => parts.iter().any(|p| matches!(p, InterpPart::Expr(_))),
        _ => false,
    }
}

/// Runtime function suffix for an integer type.
fn int_suffix(t: Type) -> &'static str {
    match t.int_info().expect("integer type") {
        (8, true) => "i8",
        (16, true) => "i16",
        (32, true) => "i32",
        (64, true) => "i64",
        (8, false) => "u8",
        (16, false) => "u16",
        (32, false) => "u32",
        _ => "u64",
    }
}

/// A shift amount of integer type `t` as an `int64_t`.
fn shift_amount(t: Type, v: &str) -> String {
    if t.int_info() == Some((64, false)) { format!("ts_clamp_u64({v})") } else { format!("((int64_t)({v}))") }
}

/// `operand_ty` is the type of the left operand; `rhs_ty` matters only for shifts.
fn binary_c(op: BinOp, operand_ty: Type, rhs_ty: Type, l: &str, r: &str) -> String {
    if operand_ty.is_integer() {
        let sfx = int_suffix(operand_ty);
        let f = match op {
            BinOp::Add => "add",
            BinOp::Sub => "sub",
            BinOp::Mul => "mul",
            BinOp::Div => "div",
            BinOp::Rem => "rem",
            BinOp::WAdd => "wadd",
            BinOp::WSub => "wsub",
            BinOp::WMul => "wmul",
            BinOp::Shl => return format!("ts_shl_{sfx}({l}, {})", shift_amount(rhs_ty, r)),
            BinOp::Shr => return format!("ts_shr_{sfx}({l}, {})", shift_amount(rhs_ty, r)),
            BinOp::MShl => return format!("ts_mshl_{sfx}({l}, ((int64_t)({r})))"),
            BinOp::MShr => return format!("ts_mshr_{sfx}({l}, ((int64_t)({r})))"),
            BinOp::BitAnd | BinOp::BitOr | BinOp::BitXor => {
                return format!("(({})({l} {} {r}))", c_type(operand_ty), op.symbol());
            }
            _ => "",
        };
        if !f.is_empty() {
            return format!("ts_{f}_{sfx}({l}, {r})");
        }
    }
    match (op, operand_ty) {
        (BinOp::Eq, Type::Optional(_)) => format!("ts_eq_{}({l}, {r})", c_type(operand_ty)),
        (BinOp::Ne, Type::Optional(_)) => format!("(!ts_eq_{}({l}, {r}))", c_type(operand_ty)),
        (BinOp::Eq, Type::Enum(_)) => format!("(({l}).tag == ({r}).tag)"),
        (BinOp::Ne, Type::Enum(_)) => format!("(({l}).tag != ({r}).tag)"),
        (BinOp::Eq, Type::String) => format!("ts_str_eq({l}, {r})"),
        (BinOp::Ne, Type::String) => format!("(!ts_str_eq({l}, {r}))"),
        (BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge, Type::String) => {
            format!("(ts_str_cmp({l}, {r}) {} 0)", op.symbol())
        }
        (BinOp::Add, Type::String) => format!("((ts_str)ts_autorelease(ts_str_concat({l}, {r})))"),
        _ => format!("({l} {} {r})", op.symbol()),
    }
}

const RUNTIME: &str = r#"/* Generated by tinyswift. Do not edit. */
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>

/* ---- tinyswift runtime ------------------------------------------------ */

__attribute__((noreturn, cold)) static void ts_fatal(const char *msg) {
    fflush(stdout);
    fprintf(stderr, "Fatal error: %s\n", msg);
    abort();
}

__attribute__((noreturn, cold)) static void ts_fatal_conv(const char *src, const char *dst, const char *why) {
    fflush(stdout);
    fprintf(stderr, "Fatal error: %s value cannot be converted to %s because %s\n", src, dst, why);
    abort();
}

static inline int64_t ts_clamp_u64(uint64_t n) { return n > INT64_MAX ? INT64_MAX : (int64_t)n; }

/* Checked, wrapping and shift operations for every integer type. */
#define TS_INT_OPS(S, T, BITS, SIGNED, MIN, MAX) \
static inline T ts_add_##S(T a, T b) { T r; if (__builtin_add_overflow(a, b, &r)) ts_fatal("Arithmetic overflow"); return r; } \
static inline T ts_sub_##S(T a, T b) { T r; if (__builtin_sub_overflow(a, b, &r)) ts_fatal("Arithmetic overflow"); return r; } \
static inline T ts_mul_##S(T a, T b) { T r; if (__builtin_mul_overflow(a, b, &r)) ts_fatal("Arithmetic overflow"); return r; } \
static inline T ts_div_##S(T a, T b) { \
    if (b == 0) ts_fatal("Division by zero"); \
    if (SIGNED && a == MIN && b == (T)-1) ts_fatal("Division results in an overflow"); \
    return a / b; \
} \
static inline T ts_rem_##S(T a, T b) { \
    if (b == 0) ts_fatal("Division by zero in remainder operation"); \
    if (SIGNED && b == (T)-1) { \
        if (a == MIN) ts_fatal("Division results in an overflow in remainder operation"); \
        return 0; \
    } \
    return a % b; \
} \
static inline T ts_neg_##S(T a) { return ts_sub_##S(0, a); } \
static inline T ts_abs_##S(T a) { return a < 0 ? ts_neg_##S(a) : a; } \
static inline T ts_wadd_##S(T a, T b) { return (T)((uint64_t)a + (uint64_t)b); } \
static inline T ts_wsub_##S(T a, T b) { return (T)((uint64_t)a - (uint64_t)b); } \
static inline T ts_wmul_##S(T a, T b) { return (T)((uint64_t)a * (uint64_t)b); } \
static inline T ts_shr_##S(T a, int64_t n); \
static inline T ts_shl_##S(T a, int64_t n) { \
    if (n < 0) return ts_shr_##S(a, n == INT64_MIN ? INT64_MAX : -n); \
    if (n >= BITS) return 0; \
    return (T)((uint64_t)a << n); \
} \
static inline T ts_shr_##S(T a, int64_t n) { \
    if (n < 0) return ts_shl_##S(a, n == INT64_MIN ? INT64_MAX : -n); \
    if (n >= BITS) return (SIGNED && a < 0) ? (T)-1 : 0; \
    return (T)(a >> n); \
} \
static inline T ts_mshl_##S(T a, int64_t n) { return (T)((uint64_t)a << (n & (BITS - 1))); } \
static inline T ts_mshr_##S(T a, int64_t n) { return (T)(a >> (n & (BITS - 1))); } \
static inline T ts_from_i64_##S(int64_t v) { \
    if (!SIGNED && v < 0) ts_fatal("Negative value is not representable"); \
    if (SIGNED ? (v < (int64_t)MIN || v > (int64_t)MAX) : ((uint64_t)v > (uint64_t)MAX)) \
        ts_fatal("Not enough bits to represent the passed value"); \
    return (T)v; \
} \
static inline T ts_from_u64_##S(uint64_t v) { \
    if (v > (uint64_t)MAX) ts_fatal("Not enough bits to represent the passed value"); \
    return (T)v; \
} \
static inline T ts_from_double_##S(double d, const char *src, const char *dst) { \
    if (isnan(d) || isinf(d)) ts_fatal_conv(src, dst, "it is either infinite or NaN"); \
    double t = trunc(d); \
    if (SIGNED ? t < -ldexp(1.0, BITS - 1) : t < 0) ts_fatal_conv(src, dst, "the result would be less than the minimum"); \
    if (t >= ldexp(1.0, SIGNED ? BITS - 1 : BITS)) ts_fatal_conv(src, dst, "the result would be greater than the maximum"); \
    return (T)t; \
}

TS_INT_OPS(i8, int8_t, 8, 1, INT8_MIN, INT8_MAX)
TS_INT_OPS(i16, int16_t, 16, 1, INT16_MIN, INT16_MAX)
TS_INT_OPS(i32, int32_t, 32, 1, INT32_MIN, INT32_MAX)
TS_INT_OPS(i64, int64_t, 64, 1, INT64_MIN, INT64_MAX)
TS_INT_OPS(u8, uint8_t, 8, 0, 0, UINT8_MAX)
TS_INT_OPS(u16, uint16_t, 16, 0, 0, UINT16_MAX)
TS_INT_OPS(u32, uint32_t, 32, 0, 0, UINT32_MAX)
TS_INT_OPS(u64, uint64_t, 64, 0, 0, UINT64_MAX)

/* ---- reference counting --------------------------------------------- */

/* Every heap object starts with this header. A negative count marks an
   immortal object, such as a string literal. */
typedef struct ts_obj {
    int64_t rc;
    void (*destroy)(struct ts_obj *);
} ts_obj;

static inline void *ts_retain(void *p) {
    ts_obj *o = p;
    if (o && o->rc >= 0) o->rc++;
    return p;
}

/* Build with -DTS_DEBUG_ARC to report objects still alive at exit. */
#ifdef TS_DEBUG_ARC
static int64_t ts_live;
static void ts_report_live(void) { fprintf(stderr, "tinyswift: %lld live objects at exit\n", (long long)ts_live); }
#define TS_LIVE(d) (ts_live += (d))
#else
#define TS_LIVE(d) ((void)0)
#endif

static inline void ts_release(void *p) {
    ts_obj *o = p;
    if (o && o->rc > 0 && --o->rc == 0) {
        if (o->destroy) o->destroy(o);
        TS_LIVE(-1);
        free(o);
    }
}

static void *ts_alloc(size_t size, void (*destroy)(ts_obj *)) {
#ifdef TS_DEBUG_ARC
    static bool registered;
    if (!registered) { registered = true; atexit(ts_report_live); }
#endif
    TS_LIVE(1);
    ts_obj *o = malloc(size);
    if (!o) ts_fatal("out of memory");
    o->rc = 1;
    o->destroy = destroy;
    return o;
}

/* Temporaries are owned by an autorelease pool that the generated code
   drains after every statement. */
static void **ts_arp;
static size_t ts_arp_len, ts_arp_cap;

static void *ts_autorelease(void *p) {
    if (!p || ((ts_obj *)p)->rc < 0) return p;
    if (ts_arp_len == ts_arp_cap) {
        ts_arp_cap = ts_arp_cap ? ts_arp_cap * 2 : 64;
        ts_arp = realloc(ts_arp, ts_arp_cap * sizeof *ts_arp);
        if (!ts_arp) ts_fatal("out of memory");
    }
    ts_arp[ts_arp_len++] = p;
    return p;
}

static inline void ts_drain(size_t mark) {
    while (ts_arp_len > mark) ts_release(ts_arp[--ts_arp_len]);
}

/* ---- strings ---------------------------------------------------------- */

typedef struct ts_string {
    ts_obj h;
    int64_t len;
    const char *data; /* NUL-terminated; may also contain NULs */
} ts_string;
typedef ts_string *ts_str;

static ts_str ts_str_new(const char *data, int64_t len) {
    ts_string *s = ts_alloc(sizeof(ts_string) + (size_t)len + 1, NULL);
    char *buf = (char *)(s + 1);
    if (len) memcpy(buf, data, (size_t)len);
    buf[len] = 0;
    s->len = len;
    s->data = buf;
    return s;
}

static ts_str ts_str_concat(ts_str a, ts_str b) {
    if (a->len == 0) return ts_retain(b);
    if (b->len == 0) return ts_retain(a);
    ts_string *s = ts_alloc(sizeof(ts_string) + (size_t)(a->len + b->len) + 1, NULL);
    char *buf = (char *)(s + 1);
    memcpy(buf, a->data, (size_t)a->len);
    memcpy(buf + a->len, b->data, (size_t)b->len);
    buf[a->len + b->len] = 0;
    s->len = a->len + b->len;
    s->data = buf;
    return s;
}

static inline bool ts_str_eq(ts_str a, ts_str b) {
    return a == b || (a->len == b->len && memcmp(a->data, b->data, (size_t)a->len) == 0);
}

static inline int ts_str_cmp(ts_str a, ts_str b) {
    int64_t n = a->len < b->len ? a->len : b->len;
    int c = memcmp(a->data, b->data, (size_t)n);
    if (c) return c;
    return a->len < b->len ? -1 : a->len > b->len;
}

/* Number of Unicode scalars. (Swift counts grapheme clusters; the two agree
   for text without combining sequences.) */
static int64_t ts_str_count(ts_str s) {
    int64_t n = 0;
    for (int64_t i = 0; i < s->len; i++) n += ((unsigned char)s->data[i] & 0xC0) != 0x80;
    return n;
}

static inline bool ts_str_has_prefix(ts_str s, ts_str p) {
    return p->len <= s->len && memcmp(s->data, p->data, (size_t)p->len) == 0;
}

static inline bool ts_str_has_suffix(ts_str s, ts_str p) {
    return p->len <= s->len && memcmp(s->data + s->len - p->len, p->data, (size_t)p->len) == 0;
}

static ts_str ts_str_map_case(ts_str s, bool upper) {
    ts_str r = ts_str_new(s->data, s->len);
    char *d = (char *)r->data;
    for (int64_t i = 0; i < r->len; i++) {
        if (upper && d[i] >= 'a' && d[i] <= 'z') d[i] -= 32;
        if (!upper && d[i] >= 'A' && d[i] <= 'Z') d[i] += 32;
    }
    return r;
}

static ts_str ts_str_repeat(ts_str s, int64_t n) {
    if (n < 0) ts_fatal("Negative count not allowed");
    int64_t len;
    if (__builtin_mul_overflow(s->len, n, &len)) ts_fatal("out of memory");
    ts_string *r = ts_alloc(sizeof(ts_string) + (size_t)len + 1, NULL);
    char *buf = (char *)(r + 1);
    for (int64_t i = 0; i < n; i++) memcpy(buf + i * s->len, s->data, (size_t)s->len);
    buf[len] = 0;
    r->len = len;
    r->data = buf;
    return r;
}

/* A growable buffer for building strings. */
typedef struct ts_sb {
    char *buf;
    int64_t len, cap;
} ts_sb;

static void ts_sb_put(ts_sb *b, const char *p, size_t n) {
    if (b->len + (int64_t)n + 1 > b->cap) {
        int64_t cap = b->cap ? b->cap * 2 : 64;
        while (cap < b->len + (int64_t)n + 1) cap *= 2;
        b->buf = realloc(b->buf, (size_t)cap);
        if (!b->buf) ts_fatal("out of memory");
        b->cap = cap;
    }
    memcpy(b->buf + b->len, p, n);
    b->len += (int64_t)n;
}

static ts_str ts_sb_finish(ts_sb *b) {
    ts_str s = ts_str_new(b->buf ? b->buf : "", b->len);
    free(b->buf);
    b->buf = NULL;
    b->len = b->cap = 0;
    return s;
}

/* ---- output ----------------------------------------------------------- */

/* While non-NULL, print routines append here instead of writing to stdout;
   string interpolation reuses them this way. */
static ts_sb *ts_capture;

static inline void ts_write(const char *p, size_t n) {
    if (ts_capture) ts_sb_put(ts_capture, p, n);
    else fwrite(p, 1, n, stdout);
}
static inline void ts_putc(char c) { ts_write(&c, 1); }
static inline void ts_print_cstr(const char *s) { ts_write(s, strlen(s)); }
static inline void ts_print_str(ts_str s) { ts_write(s->data, (size_t)s->len); }
/* Strings nested inside other values print quoted, as in Swift. */
static void ts_print_quoted(ts_str s) {
    ts_putc('"');
    for (int64_t i = 0; i < s->len; i++) {
        char c = s->data[i];
        switch (c) {
        case '"': ts_print_cstr("\\\""); break;
        case '\\': ts_print_cstr("\\\\"); break;
        case '\n': ts_print_cstr("\\n"); break;
        case '\t': ts_print_cstr("\\t"); break;
        case '\r': ts_print_cstr("\\r"); break;
        case 0: ts_print_cstr("\\0"); break;
        default: ts_putc(c);
        }
    }
    ts_putc('"');
}
static inline void ts_print_int(int64_t v) {
    char buf[24];
    int n = snprintf(buf, sizeof buf, "%lld", (long long)v);
    ts_write(buf, (size_t)n);
}
static inline void ts_print_uint(uint64_t v) {
    char buf[24];
    int n = snprintf(buf, sizeof buf, "%llu", (unsigned long long)v);
    ts_write(buf, (size_t)n);
}
static inline void ts_print_bool(bool b) { ts_print_cstr(b ? "true" : "false"); }

static void ts_fatal_str(ts_str msg) {
    fflush(stdout);
    fprintf(stderr, "Fatal error: %.*s\n", msg ? (int)msg->len : 0, msg ? msg->data : "");
    abort();
}

static inline void ts_precondition(bool cond, ts_str msg) {
    if (__builtin_expect(!cond, 0)) {
        fflush(stdout);
        bool has = msg && msg->len;
        fprintf(stderr, "Precondition failed%s%.*s\n", has ? ": " : "", has ? (int)msg->len : 0, has ? msg->data : "");
        abort();
    }
}

/* Shortest round-trip formatting, matching Swift's Double/Float description:
   exponential notation below 1e-4 and above 2^53 (2^24 for Float). */
static void ts_print_fp(double v, bool is_float) {
    if (isnan(v)) { ts_print_cstr("nan"); return; }
    if (isinf(v)) { ts_print_cstr(v < 0 ? "-inf" : "inf"); return; }
    if (v == 0) { ts_print_cstr(signbit(v) ? "-0.0" : "0.0"); return; }
    char buf[64];
    int prec;
    for (prec = 1; prec <= 17; prec++) {
        snprintf(buf, sizeof buf, "%.*e", prec - 1, v);
        if (is_float ? (float)strtod(buf, NULL) == (float)v : strtod(buf, NULL) == v) break;
    }
    /* buf is "[-]d.ddde[+-]XX": split digits and exponent. */
    char digits[32];
    int n = 0;
    const char *p = buf;
    bool neg = false;
    if (*p == '-') { neg = true; p++; }
    for (; *p && *p != 'e'; p++) if (*p != '.') digits[n++] = *p;
    digits[n] = 0;
    int exp10 = atoi(p + 1);
    if (neg) ts_putc('-');
    if (exp10 < -4 || fabs(v) > (is_float ? 0x1.0p24 : 0x1.0p53)) {
        ts_putc(digits[0]);
        if (n > 1) { ts_putc('.'); ts_print_cstr(digits + 1); }
        char e[8];
        int en = snprintf(e, sizeof e, "e%c%02d", exp10 < 0 ? '-' : '+', exp10 < 0 ? -exp10 : exp10);
        ts_write(e, (size_t)en);
    } else if (exp10 < 0) {
        ts_print_cstr("0.");
        for (int i = -1; i > exp10; i--) ts_putc('0');
        ts_print_cstr(digits);
    } else {
        for (int i = 0; i <= exp10; i++) ts_putc(i < n ? digits[i] : '0');
        ts_putc('.');
        if (n > exp10 + 1) ts_print_cstr(digits + exp10 + 1); else ts_putc('0');
    }
}
static inline void ts_print_double(double v) { ts_print_fp(v, false); }
static inline void ts_print_float(float v) { ts_print_fp(v, true); }

/* ---- program ---------------------------------------------------------- */

"#;
