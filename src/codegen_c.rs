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
        breaks: Vec::new(),
        labels: Vec::new(),
        pending_continue: None,
        opt_labels: Vec::new(),
        top_level: false,
        emitted: HashSet::new(),
        module: module.to_string(),
    };
    g.out.push_str(RUNTIME);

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
        let v = g.expr(&st.init);
        g.line(&format!("{} = {v};", var(&st.unique)));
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
                            parts.push(format!(".{} = {v}", field(&fi.name)));
                        }
                    }
                    if parts.is_empty() { "{ 0 }".to_string() } else { format!("{{ {} }}", parts.join(", ")) }
                }
                _ => "{ 0 }".to_string(),
            };
            g.line(&format!("{} self_storage = {init};", c_type(t)));
            g.line(&format!("{} *v_self = &self_storage;", c_type(t)));
        }
        for s in &f.body.stmts {
            g.stmt(s);
        }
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
    for item in &checked.program.items {
        if let Item::Stmt(s) = item {
            g.stmt_top(s);
        }
    }
    g.line("return 0;");
    g.out.push_str("}\n");
    g.out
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
        Type::String => "const char *".into(),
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
        if let StmtKind::VarDecl { name, init: Some(init), .. } = &s.kind {
            let v = self.expr(init);
            self.line(&format!("{} = {};", var(name), v));
        } else {
            self.top_level = true;
            self.stmt(s);
            self.top_level = false;
        }
    }

    fn loop_body(&mut self, b: &Block) {
        let cont = self.pending_continue.take();
        self.breaks.push(None);
        self.block(b);
        if let Some(cont) = cont {
            // `continue label` jumps here, then the loop advances as usual.
            self.indent += 1;
            self.line(&format!("{cont}: ;"));
            self.indent -= 1;
        }
        self.breaks.pop();
    }

    /// Declares a local, or assigns the global of that name at top level.
    fn bind(&mut self, ty: Type, name: &str, mutable: bool, value: &str) {
        if self.top_level {
            self.line(&format!("{} = {value};", var(name)));
        } else {
            let konst = if mutable { "" } else { "const " };
            self.line(&format!("{konst}{} {} = {value};", c_type(ty), var(name)));
        }
    }

    /// Emits a condition list. Each failing condition runs `fail` (a C
    /// statement such as `goto x;` or `break;`); bindings are declared in
    /// the current C block.
    fn conds(&mut self, conds: &[Cond], fail: &str) {
        for c in conds {
            match c {
                Cond::Expr(e) => {
                    let v = self.expr(e);
                    self.line(&format!("if (!({v})) {fail}"));
                }
                Cond::Let { mutable, name, value, ty, .. } => {
                    let v = self.expr(value);
                    let t = self.hoist(value.ty, v);
                    self.line(&format!("if (!{t}.has) {fail}"));
                    self.bind(*ty, name, *mutable, &format!("{t}.val"));
                }
            }
        }
    }

    fn block(&mut self, b: &Block) {
        let top = std::mem::replace(&mut self.top_level, false);
        self.indent += 1;
        for s in &b.stmts {
            self.stmt(s);
        }
        self.indent -= 1;
        self.top_level = top;
    }

    fn stmt(&mut self, s: &Stmt) {
        match &s.kind {
            StmtKind::VarDecl { name, init, resolved, mutable, .. } => {
                let v = self.expr(init.as_ref().unwrap());
                let konst = if *mutable { "" } else { "const " };
                self.line(&format!("{konst}{} {} = {};", c_type(*resolved), var(name), v));
            }
            StmtKind::Assign { target, op, value } => {
                let v = self.expr(value);
                let t = self.expr(target);
                match op {
                    AssignOp::Assign => self.line(&format!("{t} = {v};")),
                    AssignOp::Compound(bop) => {
                        let rhs = binary_c(*bop, target.ty, value.ty, &t, &v);
                        self.line(&format!("{t} = {rhs};"));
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
                    self.conds(conds, &format!("goto {label};"));
                    self.top_level = top;
                    self.line("{");
                    self.block(then);
                    self.line("}");
                    let done = format!("{label}_done");
                    self.line(&format!("goto {done};"));
                    self.indent -= 1;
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
                self.conds(conds, &format!("goto {label};"));
                self.line(&format!("goto {label}_ok;"));
                self.line(&format!("{label}: {{"));
                self.block(els);
                self.line("}");
                self.line(&format!("{label}_ok:;"));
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
                self.loop_body(body);
                self.line("}");
            }
            StmtKind::While { conds, body } => {
                // Conditions may need hoisted temporaries or bindings, so
                // evaluate them at the top of every iteration.
                self.line("for (;;) {");
                self.indent += 1;
                let top = std::mem::replace(&mut self.top_level, false);
                self.conds(conds, "break;");
                self.top_level = top;
                self.indent -= 1;
                self.loop_body(body);
                self.line("}");
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.line("do {");
                self.loop_body(body);
                let (pre, c) = self.capture(|g| g.expr(cond));
                if pre.is_empty() {
                    self.line(&format!("}} while ({c});"));
                } else {
                    // GNU statement expression keeps `continue` semantics.
                    let pre = pre.lines().map(str::trim).collect::<Vec<_>>().join(" ");
                    self.line(&format!("}} while (({{ {pre} {c}; }}));"));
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
                self.loop_body(body);
                self.line("}");
                self.indent -= 1;
                self.line("}");
            }
            StmtKind::Return(v) => match v {
                Some(e) => {
                    let v = self.expr(e);
                    self.line(&format!("return {v};"));
                }
                None if self.in_init => self.line("return self_storage;"),
                None => self.line("return;"),
            },
            StmtKind::Break(Some(l)) => {
                let target = self.labels.iter().rev().find(|x| x.0 == *l).expect("checked label").1.clone();
                self.line(&format!("goto {target};"));
            }
            StmtKind::Continue(Some(l)) => {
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
                self.stmt(body);
                self.pending_continue = None;
                self.labels.pop();
                self.line(&format!("{brk}: ;"));
            }
            StmtKind::Break(None) => match self.breaks.last().cloned().flatten() {
                Some(label) => self.line(&format!("goto {label};")),
                None => self.line("break;"),
            },
            StmtKind::Switch { subject, cases } => self.switch(subject, cases),
            StmtKind::Continue(None) => self.line("continue;"),
            StmtKind::Block(b) => {
                self.line("{");
                self.block(b);
                self.line("}");
            }
        }
    }

    fn print(&mut self, args: &[Arg]) {
        let mut sep = "\" \"".to_string();
        let mut term = "\"\\n\"".to_string();
        let mut values = Vec::new();
        for a in args {
            match a.label.as_deref() {
                Some("separator") => sep = self.expr(&a.value),
                Some("terminator") => term = self.expr(&a.value),
                _ => values.push(&a.value),
            }
        }
        for (i, v) in values.iter().enumerate() {
            if i > 0 {
                self.line(&format!("ts_print_str({sep});"));
            }
            self.print_value(v);
        }
        self.line(&format!("ts_print_str({term});"));
    }

    fn print_value(&mut self, e: &Expr) {
        if let ExprKind::Str(parts) = &e.kind {
            for p in parts {
                match p {
                    InterpPart::Lit(s) => self.line(&format!("ts_print_str({});", c_string(s))),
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
                let s: String = parts
                    .iter()
                    .map(|p| match p {
                        InterpPart::Lit(s) => s.as_str(),
                        InterpPart::Expr(_) => unreachable!("interpolation outside print"),
                    })
                    .collect();
                c_string(&s)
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
            let v = self.expr(&a.value);
            vals.push(if args.len() > 1 && contains_call_any(args) { self.hoist(a.value.ty, v) } else { v });
        }
        vals
    }

    fn call(&mut self, e: &Expr, callee: &Callee, args: &[Arg], target: &CallTarget) -> String {
        let s = match target {
            CallTarget::Unresolved => unreachable!("unresolved call reached the backend"),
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
        if e.ty == Type::Void { s } else { self.hoist(e.ty, s) }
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
        writeln!(out, "    if (qualified) ts_print_str({});", c_string(&format!("{module}."))).unwrap();
        writeln!(out, "    ts_print_str({});", c_string(&format!("{}(", info.name))).unwrap();
        for (i, f) in info.fields.iter().enumerate() {
            let sep = if i == 0 { "" } else { ", " };
            writeln!(out, "    ts_print_str({});", c_string(&format!("{sep}{}: ", f.name))).unwrap();
            writeln!(out, "    {};", print_call(f.ty, true, &format!("v.{}", field(&f.name)))).unwrap();
        }
        out.push_str("    ts_print_str(\")\");\n}\n\n");
        self.out.push_str(&out);
    }

    fn optional_def(&mut self, t: Type) {
        let inner = t.optional_inner().unwrap();
        let name = c_type(t);
        let mut out = String::new();
        writeln!(out, "typedef struct {name} {{ bool has; {} val; }} {name};\n", c_type(inner)).unwrap();
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        out.push_str("    (void)qualified;\n");
        out.push_str("    if (!v.has) { ts_print_str(\"nil\"); return; }\n");
        out.push_str("    ts_print_str(\"Optional(\");\n");
        writeln!(out, "    {};", print_call(inner, true, "v.val")).unwrap();
        out.push_str("    ts_print_str(\")\");\n}\n\n");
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
        out.push_str("    (void)qualified;\n    ts_print_str(\"(\");\n");
        for (i, (label, et)) in elems.iter().enumerate() {
            let mut prefix = if i == 0 { String::new() } else { ", ".into() };
            if let Some(l) = label {
                prefix.push_str(&format!("{l}: "));
            }
            if !prefix.is_empty() {
                writeln!(out, "    ts_print_str({});", c_string(&prefix)).unwrap();
            }
            writeln!(out, "    {};", print_call(*et, true, &format!("v.p{i}"))).unwrap();
        }
        out.push_str("    ts_print_str(\")\");\n}\n\n");
        self.out.push_str(&out);
    }

    fn enum_def(&mut self, id: StructId, module: &str) {
        let info = &self.checked.structs[id.0 as usize];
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
        writeln!(out, "    if (qualified) ts_print_str({});", c_string(&format!("{module}.{}.", info.name))).unwrap();
        out.push_str("    switch (v.tag) {\n");
        for (i, c) in info.cases.iter().enumerate() {
            writeln!(out, "    case {i}:").unwrap();
            writeln!(out, "        ts_print_str({});", c_string(&c.name)).unwrap();
            if !c.payload.is_empty() {
                out.push_str("        ts_print_str(\"(\");\n");
                for (k, (label, t)) in c.payload.iter().enumerate() {
                    let mut prefix = if k == 0 { String::new() } else { ", ".into() };
                    if let Some(l) = label {
                        prefix.push_str(&format!("{l}: "));
                    }
                    if !prefix.is_empty() {
                        writeln!(out, "        ts_print_str({});", c_string(&prefix)).unwrap();
                    }
                    let access = format!("v.u.{}.p{k}", case_field(&c.name));
                    writeln!(out, "        {};", print_call(*t, true, &access)).unwrap();
                }
                out.push_str("        ts_print_str(\")\");\n");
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
                    crate::sema::RawValue::Str(s) => c_string(s),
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
        let sv = self.expr(subject);
        let sw = self.fresh();
        let end = format!("{sw}_end");
        self.line("{");
        self.indent += 1;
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
            if let [p] = case.patterns.as_slice() {
                let mut binds = Vec::new();
                pattern_binds(p, &sw, self.checked, &mut binds);
                for (name, ty, mutable, access) in binds {
                    let konst = if mutable { "" } else { "const " };
                    self.line(&format!("{konst}{} {} = {access};", c_type(ty), var(&name)));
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
            for s in &case.body.stmts {
                self.stmt(s);
            }
            self.breaks.pop();
            self.line(&format!("goto {end};"));
            if guarded {
                self.indent -= 1;
                self.line("}");
            }
            self.indent -= 1;
            self.line("}");
        }
        if !has_default {
            self.line("ts_fatal(\"unreachable: switch is exhaustive\");");
        }
        self.indent -= 1;
        self.line(&format!("{end}:;"));
        self.line("}");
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
                let msg = vals.get(1).cloned().unwrap_or_else(|| "\"\"".into());
                format!("ts_precondition({}, {msg})", vals[0])
            }
            "fatalError" => {
                let msg = vals.first().cloned().unwrap_or_else(|| "\"\"".into());
                format!("ts_fatal({msg})")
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
        ExprKind::Binary(_, l, r) => contains_call(l) || contains_call(r),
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
        (BinOp::Eq, Type::String) => format!("(strcmp({l}, {r}) == 0)"),
        (BinOp::Ne, Type::String) => format!("(strcmp({l}, {r}) != 0)"),
        (BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge, Type::String) => {
            format!("(strcmp({l}, {r}) {} 0)", op.symbol())
        }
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

static inline void ts_precondition(bool cond, const char *msg) {
    if (__builtin_expect(!cond, 0)) {
        fflush(stdout);
        fprintf(stderr, "Precondition failed%s%s\n", *msg ? ": " : "", msg);
        abort();
    }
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

static inline void ts_print_str(const char *s) { fputs(s, stdout); }
/* Strings nested inside other values print quoted, as in Swift. */
static inline void ts_print_quoted(const char *s) {
    putchar('"');
    for (; *s; s++) {
        switch (*s) {
        case '"': fputs("\\\"", stdout); break;
        case '\\': fputs("\\\\", stdout); break;
        case '\n': fputs("\\n", stdout); break;
        case '\t': fputs("\\t", stdout); break;
        case '\r': fputs("\\r", stdout); break;
        default: putchar(*s);
        }
    }
    putchar('"');
}
static inline void ts_print_int(int64_t v) { printf("%lld", (long long)v); }
static inline void ts_print_uint(uint64_t v) { printf("%llu", (unsigned long long)v); }
static inline void ts_print_bool(bool b) { fputs(b ? "true" : "false", stdout); }
/* Shortest round-trip formatting, matching Swift's Double/Float description:
   exponential notation below 1e-4 and above 2^53 (2^24 for Float). */
static void ts_print_fp(double v, bool is_float) {
    if (isnan(v)) { fputs("nan", stdout); return; }
    if (isinf(v)) { fputs(v < 0 ? "-inf" : "inf", stdout); return; }
    if (v == 0) { fputs(signbit(v) ? "-0.0" : "0.0", stdout); return; }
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
    if (neg) putchar('-');
    if (exp10 < -4 || fabs(v) > (is_float ? 0x1.0p24 : 0x1.0p53)) {
        putchar(digits[0]);
        if (n > 1) printf(".%s", digits + 1);
        printf("e%c%02d", exp10 < 0 ? '-' : '+', exp10 < 0 ? -exp10 : exp10);
    } else if (exp10 < 0) {
        fputs("0.", stdout);
        for (int i = -1; i > exp10; i--) putchar('0');
        fputs(digits, stdout);
    } else {
        for (int i = 0; i <= exp10; i++) putchar(i < n ? digits[i] : '0');
        putchar('.');
        if (n > exp10 + 1) fputs(digits + exp10 + 1, stdout); else putchar('0');
    }
}
static inline void ts_print_double(double v) { ts_print_fp(v, false); }
static inline void ts_print_float(float v) { ts_print_fp(v, true); }

/* ---- program ---------------------------------------------------------- */

"#;
