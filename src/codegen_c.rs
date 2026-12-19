//! C backend: lowers the checked AST to portable C11.
//!
//! The generated C is self-contained (one translation unit, a small inline
//! runtime) so any C compiler — gcc, clang, or a cross toolchain for a
//! microcontroller — can turn it into a native binary.

use crate::ast::*;
use crate::sema::{Checked, FuncSig};
use std::fmt::Write;

pub fn generate(checked: &Checked) -> String {
    let mut g = Gen { out: String::new(), indent: 0, tmp: 0, checked, in_mutating: false };
    g.out.push_str(RUNTIME);

    // Struct definitions, innermost first, each with a print function.
    for id in &checked.struct_order {
        let info = &checked.structs[id.0 as usize];
        let name = struct_c_name(*id);
        writeln!(g.out, "typedef struct {name} {{").unwrap();
        for f in &info.fields {
            writeln!(g.out, "    {} {};", c_type(f.ty), field(&f.name)).unwrap();
        }
        if info.fields.is_empty() {
            g.out.push_str("    char _empty;\n");
        }
        writeln!(g.out, "}} {name};\n").unwrap();
        writeln!(g.out, "static void ts_print_{name}({name} v) {{").unwrap();
        writeln!(g.out, "    ts_print_str({});", c_string(&format!("{}(", info.name))).unwrap();
        for (i, f) in info.fields.iter().enumerate() {
            let sep = if i == 0 { "" } else { ", " };
            writeln!(g.out, "    ts_print_str({});", c_string(&format!("{sep}{}: ", f.name))).unwrap();
            writeln!(g.out, "    {}(v.{});", print_fn(f.ty, true), field(&f.name)).unwrap();
        }
        g.out.push_str("    ts_print_str(\")\");\n}\n\n");
    }

    for (name, ty) in &checked.globals {
        writeln!(g.out, "static {} {};", c_type(*ty), var(name)).unwrap();
    }
    if !checked.globals.is_empty() {
        g.out.push('\n');
    }

    let funcs: Vec<&FuncDecl> = checked
        .program
        .items
        .iter()
        .flat_map(|item| match item {
            Item::Func(f) => vec![f],
            Item::Struct(s) => s.methods.iter().collect(),
            Item::Stmt(_) => vec![],
        })
        .collect();

    for f in &funcs {
        let proto = g.proto(f, &checked.funcs[&f.symbol]);
        writeln!(g.out, "{proto};").unwrap();
    }
    g.out.push('\n');

    for f in &funcs {
        let sig = &checked.funcs[&f.symbol];
        let proto = g.proto(f, sig);
        writeln!(g.out, "{proto} {{").unwrap();
        g.indent = 1;
        g.in_mutating = sig.owner.is_some_and(|(_, m)| m);
        for s in &f.body.stmts {
            g.stmt(s);
        }
        if sig.ret != Type::Void {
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

fn struct_c_name(id: StructId) -> String {
    STRUCT_NAMES.with(|n| mangle("S_", &n.borrow()[id.0 as usize]))
}

fn c_type(t: Type) -> String {
    match t {
        Type::Int => "int64_t".into(),
        Type::Double => "double".into(),
        Type::Bool => "bool".into(),
        Type::String => "const char *".into(),
        Type::Void => "void".into(),
        Type::Struct(id) => struct_c_name(id),
        Type::Unknown => unreachable!("unchecked type reached the backend"),
    }
}

/// The runtime function that prints a value of type `t`. Strings nested in
/// other values are printed quoted, like Swift's `debugDescription`.
fn print_fn(t: Type, nested: bool) -> String {
    match t {
        Type::Int => "ts_print_int".into(),
        Type::Double => "ts_print_double".into(),
        Type::Bool => "ts_print_bool".into(),
        Type::String if nested => "ts_print_quoted".into(),
        Type::String => "ts_print_str".into(),
        Type::Struct(id) => format!("ts_print_{}", struct_c_name(id)),
        Type::Void | Type::Unknown => unreachable!(),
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

fn field(name: &str) -> String {
    mangle("m_", name)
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
        if let Some((id, mutating)) = sig.owner {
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
            self.stmt(s);
        }
    }

    fn block(&mut self, b: &Block) {
        self.indent += 1;
        for s in &b.stmts {
            self.stmt(s);
        }
        self.indent -= 1;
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
                        let rhs = binary_c(*bop, value.ty, &t, &v);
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
            StmtKind::If { cond, then, els } => {
                let c = self.expr(cond);
                self.line(&format!("if ({c}) {{"));
                self.block(then);
                if let Some(els) = els {
                    self.line("} else {");
                    self.block(els);
                }
                self.line("}");
            }
            StmtKind::Guard { cond, els } => {
                let c = self.expr(cond);
                self.line(&format!("if (!({c})) {{"));
                self.block(els);
                self.line("}");
            }
            StmtKind::While { cond, body } if contains_call(cond) => {
                // The condition may need hoisted temporaries, so re-evaluate
                // it at the top of every iteration.
                self.line("for (;;) {");
                self.indent += 1;
                let c = self.expr(cond);
                self.line(&format!("if (!({c})) break;"));
                self.indent -= 1;
                self.block(body);
                self.line("}");
            }
            StmtKind::While { cond, body } => {
                let c = self.expr(cond);
                self.line(&format!("while ({c}) {{"));
                self.block(body);
                self.line("}");
            }
            StmtKind::RepeatWhile { body, cond } => {
                self.line("do {");
                self.block(body);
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
                let lv = self.expr(lo);
                let lv = if contains_call(hi) { self.hoist(Type::Int, lv) } else { lv };
                let hv = self.expr(hi);
                self.line("{");
                self.indent += 1;
                self.line(&format!("const int64_t {l} = {lv}, {h} = {hv};"));
                self.line(&format!("if ({l} > {h}) ts_fatal(\"Range requires lowerBound <= upperBound\");"));
                if *inclusive {
                    // Written so that `hi == Int.max` cannot overflow, and so
                    // that `continue` still advances the loop.
                    let d = self.fresh();
                    self.line(&format!("for (int64_t {i} = {l}, {d} = 0; !{d}; {d} = ({i} == {h}), {i} += !{d}) {{"));
                } else {
                    self.line(&format!("for (int64_t {i} = {l}; {i} < {h}; {i}++) {{"));
                }
                if let Some(v) = v {
                    self.indent += 1;
                    self.line(&format!("const int64_t {} = {i};", var(v)));
                    self.indent -= 1;
                }
                self.block(body);
                self.line("}");
                self.indent -= 1;
                self.line("}");
            }
            StmtKind::Return(v) => match v {
                Some(e) => {
                    let v = self.expr(e);
                    self.line(&format!("return {v};"));
                }
                None => self.line("return;"),
            },
            StmtKind::Break => self.line("break;"),
            StmtKind::Continue => self.line("continue;"),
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
        let f = print_fn(e.ty, false);
        self.line(&format!("{f}({v});"));
    }

    /// Returns a C expression. Calls are hoisted into temporaries where
    /// needed so that evaluation order matches Swift's left-to-right order.
    fn expr(&mut self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Int(v) => {
                if e.ty == Type::Double {
                    c_double(*v as f64)
                } else if *v == i64::MIN {
                    "INT64_MIN".into()
                } else {
                    format!("INT64_C({v})")
                }
            }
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
            ExprKind::Name(n) => var(n),
            ExprKind::SelfRef => {
                if self.in_mutating {
                    "(*v_self)".into()
                } else {
                    "v_self".into()
                }
            }
            ExprKind::Member(base, name, _) => {
                let b = self.expr(base);
                format!("{b}.{}", field(name))
            }
            ExprKind::Paren(i) => self.expr(i),
            ExprKind::Unary(op, i) => {
                let v = self.expr(i);
                match (op, i.ty) {
                    (UnOp::Neg, Type::Int) => format!("ts_neg({v})"),
                    (UnOp::Neg, _) => format!("(-{v})"),
                    (UnOp::Not, _) => format!("(!{v})"),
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
                binary_c(*op, l.ty, &lv, &rv)
            }
            ExprKind::Call { callee, args, target } => self.call(e, callee, args, target),
        }
    }

    fn hoist(&mut self, ty: Type, v: String) -> String {
        let t = self.fresh();
        self.line(&format!("const {} {t} = {v};", c_type(ty)));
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
            "Int" => match args[0].value.ty {
                Type::Double => format!("ts_double_to_int({})", vals[0]),
                _ => vals[0].clone(),
            },
            "Double" => format!("((double)({}))", vals[0]),
            "abs" if e.ty == Type::Int => format!("ts_abs({})", vals[0]),
            "abs" => format!("fabs({})", vals[0]),
            "min" | "max" if e.ty == Type::Int => format!("ts_{name}_int({}, {})", vals[0], vals[1]),
            "min" | "max" => format!("ts_{name}_double({}, {})", vals[0], vals[1]),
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

fn contains_call_any(args: &[Arg]) -> bool {
    args.iter().any(|a| contains_call(&a.value))
}

fn contains_call(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Call { .. } => true,
        ExprKind::Paren(i) | ExprKind::Unary(_, i) | ExprKind::Member(i, _, _) => contains_call(i),
        ExprKind::Binary(_, l, r) => contains_call(l) || contains_call(r),
        _ => false,
    }
}

fn binary_c(op: BinOp, operand_ty: Type, l: &str, r: &str) -> String {
    match (op, operand_ty) {
        (BinOp::Add, Type::Int) => format!("ts_add({l}, {r})"),
        (BinOp::Sub, Type::Int) => format!("ts_sub({l}, {r})"),
        (BinOp::Mul, Type::Int) => format!("ts_mul({l}, {r})"),
        (BinOp::Div, Type::Int) => format!("ts_div({l}, {r})"),
        (BinOp::Rem, Type::Int) => format!("ts_rem({l}, {r})"),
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

static inline int64_t ts_add(int64_t a, int64_t b) {
    int64_t r;
    if (__builtin_add_overflow(a, b, &r)) ts_fatal("Arithmetic overflow");
    return r;
}
static inline int64_t ts_sub(int64_t a, int64_t b) {
    int64_t r;
    if (__builtin_sub_overflow(a, b, &r)) ts_fatal("Arithmetic overflow");
    return r;
}
static inline int64_t ts_mul(int64_t a, int64_t b) {
    int64_t r;
    if (__builtin_mul_overflow(a, b, &r)) ts_fatal("Arithmetic overflow");
    return r;
}
static inline int64_t ts_div(int64_t a, int64_t b) {
    if (b == 0) ts_fatal("Division by zero");
    if (a == INT64_MIN && b == -1) ts_fatal("Division results in an overflow");
    return a / b;
}
static inline int64_t ts_rem(int64_t a, int64_t b) {
    if (b == 0) ts_fatal("Division by zero in remainder operation");
    if (b == -1) return 0;
    return a % b;
}
static inline int64_t ts_neg(int64_t a) { return ts_sub(0, a); }
static inline int64_t ts_abs(int64_t a) { return a < 0 ? ts_neg(a) : a; }
static inline int64_t ts_min_int(int64_t a, int64_t b) { return b < a ? b : a; }
static inline int64_t ts_max_int(int64_t a, int64_t b) { return b > a ? b : a; }
static inline double ts_min_double(double a, double b) { return b < a ? b : a; }
static inline double ts_max_double(double a, double b) { return b > a ? b : a; }
static inline int64_t ts_double_to_int(double d) {
    if (isnan(d) || isinf(d)) ts_fatal("Double value cannot be converted to Int because it is either infinite or NaN");
    if (d <= -9223372036854775809.0 || d >= 9223372036854775808.0)
        ts_fatal("Double value cannot be converted to Int because the result would be greater than Int.max");
    return (int64_t)d;
}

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
static inline void ts_print_bool(bool b) { fputs(b ? "true" : "false", stdout); }
/* Shortest round-trip formatting, matching Swift's Double.description. */
static inline void ts_print_double(double v) {
    if (isnan(v)) { fputs("nan", stdout); return; }
    if (isinf(v)) { fputs(v < 0 ? "-inf" : "inf", stdout); return; }
    if (v == 0) { fputs(signbit(v) ? "-0.0" : "0.0", stdout); return; }
    char buf[64];
    int prec;
    for (prec = 1; prec <= 17; prec++) {
        snprintf(buf, sizeof buf, "%.*e", prec - 1, v);
        if (strtod(buf, NULL) == v) break;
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
    if (exp10 < -4 || exp10 >= 16) {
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

/* ---- program ---------------------------------------------------------- */

"#;
