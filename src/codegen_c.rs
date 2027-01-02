//! C backend: lowers the checked AST to portable C11.
//!
//! The generated C is self-contained (one translation unit, a small inline
//! runtime) so any C compiler — gcc, clang, or a cross toolchain for a
//! microcontroller — can turn it into a native binary.

mod order;

use crate::ast::*;
use crate::sema::{
    Checked, Description, FuncSig, Nested, OperatorSymbols, Witness, bound_before_arguments, escaped_deinit,
    is_mutating_array_op, is_nil_lit,
};
use std::collections::{HashMap, HashSet};
use std::fmt::Write;

thread_local! {
    /// `==` and `<` function symbols of user types (from `Checked::operators`).
    static OPERATORS: std::cell::RefCell<HashMap<StructId, OperatorSymbols>> =
        std::cell::RefCell::new(HashMap::new());
}

fn user_eq(t: Type) -> bool {
    let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else { return false };
    OPERATORS.with(|o| o.borrow().get(&id).is_some_and(|x| x.0.is_some()))
}

fn user_lt(t: Type) -> bool {
    let (Type::Struct(id) | Type::Enum(id) | Type::Class(id)) = t else { return false };
    OPERATORS.with(|o| o.borrow().get(&id).is_some_and(|x| x.1.is_some()))
}

thread_local! {
    /// The number of each type with a hasher (`Checked::hashers`).
    static HASHERS: std::cell::RefCell<HashMap<Type, usize>> = std::cell::RefCell::new(HashMap::new());
}

/// Declares the hasher of type `t`, if it has one, before a use of `hash_c`.
fn hash_decl(t: Type) -> String {
    match HASHERS.with(|h| h.borrow().get(&t).copied()) {
        Some(n) => format!("static int64_t ts_hasher_{n}({} v);\n", c_type(t)),
        None => String::new(),
    }
}

/// A hash of the value `v` (a C expression) of hashable type `t`.
fn hash_c(t: Type, v: &str) -> String {
    if let Some(n) = HASHERS.with(|h| h.borrow().get(&t).copied()) {
        return format!("(uint64_t)ts_hasher_{n}({v})");
    }
    match t {
        Type::String | Type::Character => format!("ts_hash_bytes(({v})->data, ({v})->len)"),
        Type::Enum(_) => format!("ts_mix((uint64_t)({v}).tag)"),
        Type::Struct(_) => format!("ts_hashv_{}({v})", c_type(t)),
        Type::Float | Type::Double => format!("ts_hash_f64((double)({v}))"),
        _ => format!("ts_mix((uint64_t)({v}))"),
    }
}

/// Generates C for a checked program. `module` is the Swift module name,
/// which Swift shows when printing nested values (`main.Point(x: 1)`).
pub fn generate(checked: &Checked, module: &str) -> String {
    OPERATORS.with(|o| *o.borrow_mut() = checked.operators.clone());
    HASHERS.with(|h| *h.borrow_mut() = checked.hashers.iter().enumerate().map(|(i, (t, _))| (*t, i)).collect());
    let mut g = Gen {
        out: String::new(),
        indent: 0,
        tmp: 0,
        checked,
        in_mutating: false,
        in_init: false,
        held: HashSet::new(),
        statics: HashSet::new(),
        scopes: Vec::new(),
        lits: std::collections::HashMap::new(),
        lit_defs: String::new(),
        breaks: Vec::new(),
        labels: Vec::new(),
        pending_continue: None,
        opt_labels: Vec::new(),
        top_level: false,
        init_ret: String::new(),
        emitted: HashSet::new(),
        ensuring: 0,
        deferred: Vec::new(),
        late: String::new(),
        module: module.to_string(),
        closure_decls: String::new(),
        widened: Default::default(),
        closure_defs: String::new(),
        boxes: HashMap::new(),
        done_helpers: HashSet::new(),
        need_unicode: false,
        need_coro: false,
        need_access: checked.tracks_access,
        accesses: Vec::new(),
        accesses_begun: 0,
        need_props: false,
        handlers: Vec::new(),
        throws_ret: None,
    };
    g.out.push_str(RUNTIME);
    g.out.push_str("/*TS_UNICODE*/\n");
    g.out.push_str("/*TS_LITERALS*/\n");

    // Class instances are pointers to heap objects, declared up front.
    for (i, _) in checked.structs.iter().enumerate().filter(|(_, s)| s.is_class) {
        let n = struct_c_name(StructId(i as u32));
        writeln!(
            g.out,
            "typedef struct {n}_obj *{n};\nstatic void ts_print_{n}({n} v, bool qualified);\nstatic void ts_destroy_{n}(ts_obj *o);"
        )
        .unwrap();
        // A class's own properties may compare instances (through `T?`).
        let t = Type::Class(StructId(i as u32));
        if user_eq(t) {
            writeln!(g.out, "static bool ts_opeq_{n}({n} a, {n} b);").unwrap();
        }
        if user_lt(t) {
            writeln!(g.out, "static bool ts_oplt_{n}({n} a, {n} b);").unwrap();
        }
    }

    // Class names and superclasses, indexed by an object's `cid`.
    if checked.structs.iter().any(|s| s.is_class) {
        let names: Vec<String> = (0..checked.structs.len())
            .map(|i| c_string(&qualified_name(checked, module, Type::Class(StructId(i as u32)))))
            .collect();
        let parents: Vec<String> =
            checked.structs.iter().map(|s| s.superclass.map_or("-1".to_string(), |p| p.0.to_string())).collect();
        writeln!(
            g.out,
            "static const char *const ts_class_names[] = {{ {} }};\nstatic const int64_t ts_class_parent[] = {{ {} }};",
            names.join(", "),
            parents.join(", ")
        )
        .unwrap();
        g.out.push_str(CLASS_RUNTIME);
    }

    // Arrays are pointers to runtime buffers, so they can be declared up
    // front; their helper functions come after all other types.
    let arrays: Vec<Type> = concrete_composites()
        .into_iter()
        .filter_map(|(id, c)| matches!(c, Composite::Array(_)).then_some(Type::Array(id)))
        .collect();
    for t in &arrays {
        let ta = c_type(*t);
        let et = t.array_elem().unwrap();
        writeln!(g.out, "typedef ts_arr *{ta};\nstatic void ts_print_{ta}({ta} v, bool qualified);").unwrap();
        if is_equatable(checked, et) {
            writeln!(g.out, "static bool ts_elemeq_{ta}(const void *a, const void *b);").unwrap();
        }
        if is_comparable(et) {
            writeln!(g.out, "static int ts_cmp_{ta}(const void *a, const void *b);").unwrap();
        }
    }
    for (id, c) in concrete_composites() {
        if let Composite::Dict(_, v) = c {
            let tm = c_type(Type::Dict(id));
            writeln!(g.out, "typedef ts_dict *{tm};\nstatic void ts_print_{tm}({tm} v, bool qualified);").unwrap();
            if is_equatable(checked, v) {
                writeln!(g.out, "static bool ts_veq_{tm}(const void *a, const void *b);").unwrap();
            }
        }
    }
    g.out.push('\n');

    // Pointers, before the structs that hold them: pointers to structs by
    // the struct's tag, pointers to pointers after their pointee's.
    let mut pointers: Vec<(u32, Type)> = concrete_composites()
        .into_iter()
        .filter_map(|(id, c)| match c {
            Composite::Pointer(t, _) => Some((id.0, t)),
            _ => None,
        })
        .collect();
    let depth = |mut t: Type| {
        let mut d = 0;
        while let Some((p, _)) = t.pointer_info() {
            d += 1;
            t = p;
        }
        d
    };
    pointers.sort_by_key(|(id, t)| (depth(*t), *id));
    for (id, t) in pointers {
        let pointee = match t {
            Type::Struct(s) => format!("struct {}", struct_c_name(s)),
            _ => c_type(t),
        };
        writeln!(g.out, "typedef {pointee} *TP_{id};").unwrap();
    }

    // Type definitions, innermost first, each with a print function.
    for id in &checked.struct_order {
        let info = &checked.structs[id.0 as usize];
        if let Some(t) = info.builtin {
            g.ensure_type(t);
            writeln!(g.out, "typedef {} {};", c_type(t), struct_c_name(*id)).unwrap();
            continue;
        }
        g.ensure_type(info.self_type(*id));
    }
    for (id, c) in concrete_composites() {
        if let Composite::Pointer(..) | Composite::InOut(_) = c {
            continue;
        }
        g.ensure_type(match c {
            Composite::Optional(_) => Type::Optional(id),
            Composite::Tuple(_) => Type::Tuple(id),
            Composite::Array(_) => Type::Array(id),
            Composite::Dict(..) => Type::Dict(id),
            Composite::Func(..) => Type::Func(id),
            Composite::Existential(_) => Type::Existential(id),
            Composite::Pointer(..) | Composite::InOut(_) => unreachable!(),
        });
    }
    let late = std::mem::take(&mut g.late);
    g.out.push_str(&late);
    for t in &arrays {
        g.array_helpers(*t);
    }
    for (id, c) in concrete_composites() {
        if matches!(c, Composite::Dict(..)) {
            g.dict_helpers(Type::Dict(id));
        }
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
            Item::Stmt(_) | Item::TypeAlias { .. } | Item::Protocol(_) | Item::Extension(_) => vec![],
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
        let sig = &checked.funcs[&f.symbol];
        let proto = g.proto(f, sig);
        writeln!(g.out, "{proto};").unwrap();
        if let Some(p) = g.class_init_proto(f, sig) {
            writeln!(g.out, "{p};").unwrap();
        }
    }
    g.dispatchers();
    let plain = checked.descriptions.iter().map(|(id, d)| (id, d, "description"));
    for (id, d, name) in plain.chain(checked.debug_descriptions.iter().map(|(id, d)| (id, d, "debugDescription"))) {
        let n = struct_c_name(*id);
        let info = &checked.structs[id.0 as usize];
        let body = match d {
            Description::Field => {
                let acc = if info.is_class { "->" } else { "." };
                format!("ts_str s = v{acc}{}; ts_retain(s); return s;", field(name))
            }
            Description::Getter(sym) => {
                let owner = checked.funcs[sym].owner.map(|o| o.0).unwrap_or(*id);
                let f = if checked.overrides.contains_key(sym) { format!("d_{}", func(sym)) } else { func(sym) };
                let cast =
                    if owner != *id && info.is_class { format!("({})", struct_c_name(owner)) } else { String::new() };
                format!("return {f}({cast}v);")
            }
        };
        writeln!(g.out, "static ts_str ts_{name}_{n}({n} v) {{ {body} }}").unwrap();
    }
    for (id, (eq, lt)) in &checked.operators {
        let ct = struct_c_name(*id);
        for (name, sym) in [("eq", eq), ("lt", lt)] {
            if let Some(sym) = sym {
                // (One that a class inherits takes the superclass.)
                let arg = |i: usize| match checked.funcs[sym].params[i] {
                    p @ Type::Class(c) if c != *id => format!("({})", c_type(p)),
                    _ => String::new(),
                };
                let call = format!("{}({}a, {}b)", func(sym), arg(0), arg(1));
                writeln!(g.out, "static bool ts_op{name}_{ct}({ct} a, {ct} b) {{ return {call}; }}").unwrap();
            }
        }
    }
    for (i, (t, sym)) in checked.hashers.iter().enumerate() {
        let (ct, f) = (c_type(*t), func(sym));
        writeln!(g.out, "static int64_t ts_hasher_{i}({ct} v) {{ return {f}(v); }}").unwrap();
    }
    for st in &statics {
        g.statics.insert(st.unique.clone());
        writeln!(g.out, "static {} *{}(void);", c_type(st.resolved), static_accessor(&st.unique)).unwrap();
    }
    g.out.push_str("/*TS_CLOSURES*/\n");
    g.out.push('\n');

    // Destroying a class instance runs its `deinit`, then releases its properties.
    for (i, info) in checked.structs.iter().enumerate().filter(|(_, s)| s.is_class) {
        let n = struct_c_name(StructId(i as u32));
        writeln!(g.out, "static void ts_destroy_{n}(ts_obj *o) {{").unwrap();
        writeln!(g.out, "    {n} v_self = ({n})o;").unwrap();
        g.out.push_str("    o->rc = INT64_MIN / 2; /* a dead object isn't counted */\n");
        g.out.push_str("    ts_weak_clear((ts_cls *)o);\n");
        // Each `deinit` runs, from the class up to its root superclass. What
        // they retain they must release again.
        let deinits = checked.deinits(StructId(i as u32));
        if !deinits.is_empty() {
            g.out.push_str("    o->rc = TS_ENDING;\n");
            for d in deinits {
                writeln!(g.out, "    {}(({})v_self);", func(&d.symbol), struct_c_name(d.owner.unwrap().0)).unwrap();
            }
            // Those that they made: nobody can use one after this.
            g.out.push_str("    ts_weak_clear((ts_cls *)o);\n");
            let text = escaped_deinit(&info.name);
            writeln!(g.out, "    if (TS_RC_LOAD(o) != TS_ENDING) ts_fatal({});", c_string(&text)).unwrap();
            g.out.push_str("    o->rc = INT64_MIN / 2;\n");
        }
        for f in &info.fields {
            let acc = format!("v_self->{}", field(&f.name));
            match f.ownership {
                Ownership::Weak => writeln!(g.out, "    ts_release({acc});").unwrap(),
                Ownership::Unowned => {}
                Ownership::Strong => {
                    if let Some(r) = g.release_s(f.ty, &acc) {
                        writeln!(g.out, "    {r}").unwrap();
                    }
                }
            }
        }
        g.out.push_str(
            "}

",
        );
    }

    // Static stored properties are initialized lazily, on first use, like Swift's.
    for (i, st) in statics.iter().enumerate() {
        let t = c_type(st.resolved);
        writeln!(g.out, "static {t} *{}(void) {{", static_accessor(&st.unique)).unwrap();
        g.indent = 1;
        if checked.parallel {
            g.line(&format!("if (ts_par_once({i})) {{"));
            g.indent = 2;
        } else {
            g.line("static bool done = false;");
            g.line("if (!done) {");
            g.indent = 2;
            g.line("done = true;");
        }
        g.push_scope(ScopeKind::Function);
        let v = g.expr(&st.init);
        let v = g.retain_e(st.resolved, &v);
        g.line(&format!("{} = {v};", var(&st.unique)));
        g.cleanup_from(0);
        g.scopes.clear();
        if checked.parallel {
            g.line(&format!("ts_par_once_done({i});"));
        }
        g.indent = 1;
        g.line("}");
        g.line(&format!("return &{};", var(&st.unique)));
        g.indent = 0;
        g.out.push_str("}\n\n");
    }

    // The program and the library may declare a C function differently.
    let mut declared: HashMap<String, Vec<String>> = HashMap::new();
    for f in &funcs {
        let sig = &checked.funcs[&f.symbol];
        if let Some(cname) = &sig.extern_c {
            // The task runtime's own functions (`ts_co_wait_fd`).
            if cname.starts_with("ts_co_") {
                g.need_coro = true;
            }
            // The C function, declared under a private name bound to its
            // symbol, so that it cannot clash with a header's declaration.
            let ps: Vec<String> = sig
                .params
                .iter()
                .map(|t| if t.func_parts().is_some() { "void *".into() } else { c_type(*t) })
                .collect();
            let ps = if ps.is_empty() { "void".to_string() } else { ps.join(", ") };
            let args: Vec<String> = f.params.iter().map(|p| var(&p.name)).collect();
            let ret = if sig.ret == Type::Void { "" } else { "return " };
            let kinds = declared.entry(cname.clone()).or_default();
            let kind = format!("{}({ps})", c_type(sig.ret));
            let nth = kinds.iter().position(|k| *k == kind).unwrap_or_else(|| {
                kinds.push(kind);
                kinds.len() - 1
            });
            let own = if nth == 0 { format!("ts_c_{cname}") } else { format!("ts_c_{cname}__{nth}") };
            writeln!(
                g.out,
                "extern {} {own}({ps}) __asm__(TS_SYM(\"{cname}\"));\n{} {{ {ret}{own}({}); }}\n",
                c_type(sig.ret),
                g.proto(f, sig),
                args.join(", ")
            )
            .unwrap();
            continue;
        }
        let mut proto = g.proto(f, sig);
        if let Some(body_proto) = g.class_init_proto(f, sig) {
            // `T(args)` allocates the object, then runs the initializer body,
            // which `super.init` reuses for a subclass object.
            let Type::Class(id) = sig.ret else { unreachable!() };
            let n = struct_c_name(id);
            let args: Vec<String> = f.params.iter().map(|p| var(&p.name)).collect();
            // A failing initializer frees the new object.
            let run = if sig.throws.is_some() {
                "(void){}_u2E_new({});\n    if (ts_error.box) {{ ts_release(v_self); return NULL; }}\n    return v_self;"
            } else {
                "return {}_u2E_new({});"
            };
            let run = run
                .replacen("{}", &func(&sig.symbol), 1)
                .replacen("{}", &std::iter::once("v_self".to_string()).chain(args).collect::<Vec<_>>().join(", "), 1)
                .replace("{{", "{")
                .replace("}}", "}");
            writeln!(
                g.out,
                "{proto} {{\n    {n} v_self = ts_alloc(sizeof(struct {n}_obj), ts_destroy_{n});\n    memset((char *)v_self + sizeof(ts_obj), 0, sizeof(*v_self) - sizeof(ts_obj));\n    v_self->cid = {};\n    {run}\n}}\n",
                id.0,
            )
            .unwrap();
            proto = body_proto;
        }
        writeln!(g.out, "{proto} {{").unwrap();
        g.indent = 1;
        g.in_mutating = sig.owner.is_some_and(|(_, m)| m);
        g.in_init = f.kind == FuncKind::Init;
        g.throws_ret = sig.throws.map(|_| sig.ret);
        if f.kind == FuncKind::Deinit {
            // An error may be on its way while an object ends.
            g.line("ts_any around_ __attribute__((cleanup(ts_error_restore))) = ts_error;");
            g.line("ts_error = (ts_any){ 0 };");
        }
        g.push_scope(ScopeKind::Function);
        for cap in sig.captures.iter().filter(|c| c.boxed) {
            g.open_box(cap);
        }
        // An `inout` parameter that closures use is in the "box" that the
        // caller's variable is.
        for (p, &t) in f.params.iter().zip(&sig.params).filter(|(p, _)| p.inout && checked.boxed.contains(&p.name)) {
            g.line(&format!("ts_obj *{} = (ts_obj *){};", mangle("bx_", &p.name), var(&p.name)));
            g.line(&format!("{} *{} = {};", c_type(t), mangle("p_", &p.name), var(&p.name)));
        }
        // Parameters the callee owns are released when it returns. A
        // `consuming` one of a copyable type is a copy, as the caller keeps
        // its value.
        for ((p, &o), &t) in f.params.iter().zip(&sig.owned).zip(&sig.params) {
            if !o && p.convention != ParamConvention::Consuming {
                continue;
            }
            let name = var(&p.name);
            let v = if o { name.clone() } else { g.retain_e(t, &name) };
            if checked.boxed.contains(&p.name) {
                g.new_box(t, &p.name, &v);
            } else {
                if v != name {
                    g.line(&format!("{name} = {v};"));
                }
                g.register_local(name, t);
            }
        }
        if sig.consuming_self
            && let Some((id, _)) = sig.owner
        {
            let t = if checked.structs[id.0 as usize].is_enum { Type::Enum(id) } else { Type::Class(id) };
            g.register_local("v_self".into(), t);
        }
        if g.in_init
            && let Type::Class(id) = sig.ret
        {
            // The class's own stored property defaults; the superclass
            // initializer sets the inherited ones.
            let defaults = if sig.delegates { Vec::new() } else { g.struct_defaults(id) };
            let info = &checked.structs[id.0 as usize];
            let fields = info.fields[info.own_start..].to_vec();
            for (fi, d) in fields.iter().zip(defaults) {
                if let Some(d) = d.filter(|d| !f.takes_default(d)) {
                    let v = g.expr(d);
                    let place = format!("v_self->{}", field(&fi.name));
                    g.assign_field(fi, &place, &v, true);
                }
            }
            g.init_ret = "v_self".into();
        } else if g.in_init {
            g.init_ret = "self_storage".into();
            // `self` starts with the stored property defaults (or zeroes).
            let t = sig.ret;
            let init = match t {
                Type::Struct(id) => {
                    let defaults = if sig.delegates { Vec::new() } else { g.struct_defaults(id) };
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
            g.line(&format!("return {};", g.init_ret));
            g.in_init = false;
        } else if sig.ret != Type::Void {
            g.line("__builtin_unreachable();");
        }
        g.in_mutating = false;
        g.throws_ret = None;
        g.indent = 0;
        g.out.push_str("}\n\n");
    }

    // `@_cdecl` functions, under their C names.
    if !checked.c_exports.is_empty() {
        g.out.push_str(LIBRARY_LOCK);
    }
    for (cname, sym) in &checked.c_exports {
        let sig = &checked.funcs[sym];
        let ps: Vec<String> = sig.params.iter().enumerate().map(|(i, t)| format!("{} a{i}", c_type(*t))).collect();
        let args: Vec<String> = (0..sig.params.len()).map(|i| format!("a{i}")).collect();
        let ps = if ps.is_empty() { "void".to_string() } else { ps.join(", ") };
        let ret = c_type(sig.ret);
        let (result, back) =
            if sig.ret == Type::Void { (String::new(), "") } else { (format!("{ret} r = "), " return r;") };
        writeln!(
            g.out,
            "{ret} {cname}({ps}) {{ TS_LIB_ENTER(); {result}{}({}); TS_LIB_LEAVE();{back} }}\n",
            func(sym),
            args.join(", ")
        )
        .unwrap();
    }
    // A library (built with TS_NO_MAIN) has no `main`.
    g.out.push_str("#ifndef TS_NO_MAIN\n");
    g.out.push_str("int main(int argc, char **argv) {\n    ts_argc = argc;\n    ts_argv = argv;\n");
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
    // Top-level `defer`s run when the script's code finishes, and what
    // `guard` declared goes away.
    g.pop_scope(true);
    g.line("return 0;");
    g.out.push_str("}\n#endif\n");
    let existentials = g.existential_tables();
    let closures = format!("{}\n{existentials}\n{}", g.closure_decls, g.closure_defs);
    let mut unicode = String::new();
    // Whether strings are compared.
    const COMPARING: [&str; 4] = ["ts_str_eq(", "ts_str_cmp(", "ts_hash_bytes(", "ts_find_char("];
    let program = &g.out[g.out.find("/*TS_UNICODE*/").unwrap()..];
    let compares = |s: &str| COMPARING.iter().any(|f| s.contains(f));
    let normal = g.need_unicode || g.need_props || compares(program) || compares(&closures);
    if normal {
        unicode.push_str(&crate::unicode::c_scalar_runtime());
        unicode.push_str(&crate::unicode::c_normal_runtime());
    }
    unicode.push_str(COMPARING_STRINGS);
    if g.need_unicode || g.need_props {
        unicode.push_str(&crate::unicode::c_grapheme_runtime());
        unicode.push_str(UNICODE_STRINGS);
    }
    if g.need_props {
        unicode.push_str(&crate::unicode::c_props_runtime());
    }
    if g.need_access {
        unicode.push_str(ACCESS_C);
    }
    if g.need_coro {
        unicode.push_str("#define TS_CO_ARP 1\n");
        unicode.push_str(crate::coro::CORO_C);
    }
    if checked.parallel {
        unicode.push_str(crate::parallel::ONCE_C);
    }
    if checked.parallel {
        let weak = checked.structs.iter().any(|s| s.fields.iter().any(|f| f.ownership == Ownership::Weak));
        let defines = format!("#define TS_PARALLEL 1\n{}", if weak { "#define TS_WEAK 1\n" } else { "" });
        g.out.insert_str(0, &defines);
    }
    g.out = g.out.replacen("/*TS_UNICODE*/\n", &unicode, 1);
    g.out.replace("/*TS_LITERALS*/\n", &g.lit_defs).replacen("/*TS_CLOSURES*/\n", &closures, 1)
}

/// The witness table of concrete type `t` for the existential `tid`.
fn witness_table_name(tid: TyId, t: Type) -> String {
    // Several built-in types are the same in C.
    let name = match t {
        Type::Func(id) => format!("fn_{}", id.0),
        _ if t.is_numeric() || t == Type::Character => format!("swift_{t}"),
        _ => c_type(t),
    };
    format!("ts_wt_{}_{name}", tid.0)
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
        | StmtKind::ForEach { body: b, .. }
        | StmtKind::Block(b)
        | StmtKind::Defer(b) => collect_local_funcs(b, out),
        StmtKind::Switch { cases, .. } => {
            for c in cases {
                collect_local_funcs(&c.body, out);
            }
        }
        StmtKind::Labeled { body, .. } => collect_local_funcs_stmt(body, out),
        StmtKind::DoCatch { body, catches, .. } => {
            collect_local_funcs(body, out);
            for c in catches {
                collect_local_funcs(&c.body, out);
            }
        }
        _ => {}
    }
}

fn struct_c_name(id: StructId) -> String {
    STRUCT_NAMES.with(|n| mangle("S_", &n.borrow()[id.0 as usize]))
}

/// The interned composite types, minus those the type checker built only
/// while inferring (which still contain unresolved parts).
fn concrete_composites() -> Vec<(TyId, Composite)> {
    composites()
        .into_iter()
        .filter(|(id, c)| {
            let t = match c {
                Composite::Optional(_) => Type::Optional(*id),
                Composite::Tuple(_) => Type::Tuple(*id),
                Composite::Array(_) => Type::Array(*id),
                Composite::Dict(..) => Type::Dict(*id),
                Composite::Func(..) => Type::Func(*id),
                Composite::Existential(_) => Type::Existential(*id),
                Composite::Pointer(..) | Composite::InOut(_) => Type::Pointer(*id),
            };
            !t.mentions(Type::Unknown) && !t.mentions(Type::Nil) && !holds_void(t)
        })
        .collect()
}

/// Whether `t` holds a `Void` itself, where values have the type `()`: one
/// that the checker only tried.
fn holds_void(t: Type) -> bool {
    let held = match t.optional_inner().or(t.array_elem()) {
        Some(x) => vec![x],
        None => match (t.dict_types(), t.tuple_elems()) {
            (Some((k, v)), _) => vec![k, v],
            (_, Some(es)) => es.into_iter().map(|e| e.1).collect(),
            _ => Vec::new(),
        },
    };
    held.into_iter().any(|x| x == Type::Void || holds_void(x))
}

/// Whether an optional is one nullable pointer (a class reference or a
/// pointer): its C struct holds only `val`, which is NULL for `nil`.
/// Other optionals hold a `has` flag too.
fn nullable(t: Type) -> bool {
    matches!(t.optional_inner(), Some(Type::Class(_) | Type::Pointer(_)))
}

/// Whether the optional (of type `t`) `x` has a value.
fn opt_has(t: Type, x: &str) -> String {
    if nullable(t) { format!("({x}.val != NULL)") } else { format!("{x}.has") }
}

/// An optional of type `t` holding `v`.
fn opt_some(t: Type, v: &str) -> String {
    if nullable(t) {
        format!("(({}){{ .val = {v} }})", c_type(t))
    } else {
        format!("(({}){{ .has = true, .val = {v} }})", c_type(t))
    }
}

/// An optional of type `t` from a flag and a value (NULL when the flag
/// is false, for nullable ones).
fn opt_make(t: Type, has: &str, v: &str) -> String {
    if nullable(t) {
        format!("(({}){{ .val = {v} }})", c_type(t))
    } else {
        format!("(({}){{ .has = {has}, .val = {v} }})", c_type(t))
    }
}

/// The statement that marks the optional `r` as holding a value, before
/// its `val` is set.
fn opt_set_has(t: Type, r: &str) -> String {
    if nullable(t) { String::new() } else { format!("{r}.has = true;") }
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
        Type::String | Type::Character => "ts_str".into(),
        Type::Void => "void".into(),
        Type::Struct(id) | Type::Enum(id) | Type::Class(id) => struct_c_name(id),
        Type::Optional(id) => format!("TO_{}", id.0),
        Type::Tuple(id) => format!("TT_{}", id.0),
        Type::Array(id) => format!("TA_{}", id.0),
        Type::Dict(id) => format!("TM_{}", id.0),
        Type::Func(_) => "ts_fn".into(),
        Type::Existential(_) => "ts_any".into(),
        Type::Pointer(id) => match t.inout_type() {
            Some(t) => format!("{} *", c_type(t)),
            None => format!("TP_{}", id.0),
        },
        Type::Nil | Type::Unknown | Type::Object => unreachable!("unchecked type reached the backend"),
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
        Type::String | Type::Character if nested => format!("ts_print_quoted({v})"),
        Type::String | Type::Character => format!("ts_print_str({v})"),
        Type::Func(_) => format!("((void)({v}), ts_print_cstr(\"(Function)\"))"),
        Type::Existential(_) => format!("ts_any_print({v}, {nested})"),
        Type::Pointer(_) => format!("ts_print_ptr((const void *)({v}))"),
        Type::Struct(_)
        | Type::Enum(_)
        | Type::Class(_)
        | Type::Optional(_)
        | Type::Tuple(_)
        | Type::Array(_)
        | Type::Dict(_) => {
            format!("ts_print_{}({v}, {nested})", c_type(t))
        }
        Type::Void | Type::Nil | Type::Unknown | Type::Object => unreachable!(),
    }
}

/// A type's name as Swift writes it with module qualifiers, such as
/// `main.Pair<Swift.Int, Swift.String>`.
/// A type's name without the types it is nested in, as Swift prints
/// values: `Inner` for `Outer.Inner`.
pub(crate) fn unqualified(name: &str) -> std::borrow::Cow<'_, str> {
    // (Not a dot in the arguments of a generic type.)
    let (mut depth, mut start, mut last) = (0, 0, ' ');
    for (i, c) in name.char_indices() {
        match c {
            '<' => depth += 1,
            '>' if last != '-' => depth -= 1,
            '.' if depth == 0 => start = i + 1,
            _ => {}
        }
        last = c;
    }
    crate::modules::plain(&name[start..])
}

pub(crate) fn qualified_name(checked: &Checked, module: &str, t: Type) -> String {
    let q = |t: Type| qualified_name(checked, module, t);
    match t {
        Type::Struct(id) | Type::Enum(id) | Type::Class(id) => {
            let info = &checked.structs[id.0 as usize];
            let first = &info.name[..info.name.find(['.', '<']).unwrap_or(info.name.len())];
            let of_library = checked.library_types.contains(first);
            let module = match first {
                "JSONEncoder" | "JSONDecoder" | "Data" if of_library => "Foundation",
                _ if of_library => "Swift",
                _ => checked.module_of(&info.name).unwrap_or(module),
            };
            match &info.type_args {
                Some((base, args)) => {
                    let args: Vec<String> = args.iter().map(|a| q(*a)).collect();
                    // `List<Swift.Int>.Node`
                    let outer = info.name.split('<').next().unwrap();
                    let (outer, inner) = base.strip_prefix(outer).map_or((base.as_str(), ""), |rest| (outer, rest));
                    format!("{module}.{}<{}>{inner}", crate::modules::plain(outer), args.join(", "))
                }
                None => format!("{module}.{}", crate::modules::plain(&info.name)),
            }
        }
        Type::Array(_) => format!("Swift.Array<{}>", q(t.array_elem().unwrap())),
        Type::Optional(_) => format!("Swift.Optional<{}>", q(t.optional_inner().unwrap())),
        Type::Dict(_) => {
            let (k, v) = t.dict_types().unwrap();
            format!("Swift.Dictionary<{}, {}>", q(k), q(v))
        }
        Type::Tuple(_) => {
            let es: Vec<String> = t.tuple_elems().unwrap().into_iter().map(|(_, e)| q(e)).collect();
            format!("({})", es.join(", "))
        }
        _ => format!("Swift.{t}"),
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

/// The runtime descriptor of an array type's elements.
fn arr_desc(t: Type) -> String {
    let Type::Array(id) = t else { unreachable!() };
    format!("TD_{}", id.0)
}

/// The runtime descriptor of a dictionary type.
fn dict_desc(t: Type) -> String {
    let Type::Dict(id) = t else { unreachable!() };
    format!("TDM_{}", id.0)
}

/// True for counted references to heap objects.
fn is_ref(t: Type) -> bool {
    matches!(t, Type::String | Type::Character | Type::Array(_) | Type::Dict(_) | Type::Class(_))
}

/// Element types that `sorted()`, `min()` and friends can compare.
fn is_comparable(t: Type) -> bool {
    t.is_numeric() || matches!(t, Type::String | Type::Character | Type::Pointer(_)) || user_lt(t)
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

/// The C expression for payload `k` of `case` in the enum value `acc`:
/// an `indirect` case's payload is the element of its one-element array.
fn payload_access(case: &crate::sema::CaseInfo, acc: &str, k: usize) -> String {
    let stored = format!("{acc}.u.{}.p", case_field(&case.name));
    match case.box_elem() {
        None => format!("{stored}{k}"),
        Some(elem) => {
            let item = format!("(*({} *)ts_arr_at({stored}0, 0))", c_type(elem));
            if case.payload.len() == 1 { item } else { format!("{item}.p{k}") }
        }
    }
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
    if v.is_nan() {
        return "__builtin_nan(\"\")".into();
    }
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
    /// `defer` bodies registered so far, run in reverse on exit.
    defers: Vec<Block>,
}

struct Gen<'a> {
    out: String,
    indent: usize,
    tmp: usize,
    checked: &'a Checked,
    /// The operands to copy at once (see `order`).
    held: HashSet<*const Expr>,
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
    /// What an `init` returns: its `self`.
    init_ret: String,
    /// Types whose C definitions have been emitted.
    emitted: HashSet<Type>,
    /// How deep `ensure_type` is, and the element types of collections it
    /// met on the way, defined once the outermost type is (collections are
    /// pointers, so recursive types through them, such as `enum Tok {
    /// case str([Part]) }` and `enum Part { case interp([Tok]) }`, need no
    /// order between them).
    ensuring: u32,
    deferred: Vec<Type>,
    /// Print functions of enums with `indirect` cases, which reach into
    /// their boxes' element types: emitted once every type is defined.
    late: String,
    module: String,
    /// Closure environments, boxes and prototypes; then closure bodies.
    /// Both go after the function prototypes.
    closure_decls: String,
    /// Which `any P & Q` (by their numbers) become which `any P`.
    widened: std::collections::BTreeSet<(u32, u32)>,
    closure_defs: String,
    /// The C struct of the heap box for captured variables of each type.
    boxes: HashMap<Type, String>,
    /// Thunks and other helpers emitted on demand, by name.
    done_helpers: HashSet<String>,
    /// The program uses grapheme clusters / `Character` properties, so the
    /// Unicode tables are emitted.
    need_unicode: bool,
    /// Whether the program starts tasks on their own stacks (`crate::coro`).
    need_coro: bool,
    /// Whether the program checks accesses for overlaps while it runs.
    need_access: bool,
    /// The accesses that start with the call being generated: what
    /// identifies the storage, whether they change it, and its name.
    accesses: Vec<(String, bool, String)>,
    /// How many it has started.
    accesses_begun: usize,
    need_props: bool,
    /// Enclosing `do` handlers, innermost last: (C label, scope index).
    handlers: Vec<(String, usize)>,
    /// In a throwing function: its return type.
    throws_ret: Option<Type>,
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
            && matches!(f.kind, FuncKind::Normal | FuncKind::Getter | FuncKind::Setter | FuncKind::Deinit)
        {
            let star = if mutating { " *" } else { " " };
            ps.push(format!("{}{star}v_self", struct_c_name(id)));
        }
        for cap in &sig.captures {
            ps.push(match cap {
                Capture { name, .. } if name == "self" => format!("{} v_self", c_type(cap.ty)),
                Capture { name, boxed: true, .. } => format!("ts_obj *{}", mangle("bx_", name)),
                Capture { name, .. } => format!("const {} {}", c_type(cap.ty), var(name)),
            });
        }
        for (p, t) in f.params.iter().zip(&sig.params) {
            let star = if p.inout { " *" } else { " " };
            // A C function's function pointer parameter.
            let ct = if sig.extern_c.is_some() && t.func_parts().is_some() { "void".into() } else { c_type(*t) };
            let star = if ct == "void" { " *" } else { star };
            ps.push(format!("{ct}{star}{}", var(&p.name)));
        }
        let ps = if ps.is_empty() { "void".to_string() } else { ps.join(", ") };
        format!("static {} {}({})", c_type(sig.ret), func(&sig.symbol), ps)
    }

    /// The C struct of a heap box holding a variable of type `t`.
    fn box_type(&mut self, t: Type) -> String {
        if let Some(n) = self.boxes.get(&t) {
            return n.clone();
        }
        let n = format!("TB_{}", self.boxes.len());
        let ct = c_type(t);
        let rel = self.release_s(t, "b->v").unwrap_or_default();
        writeln!(
            self.closure_decls,
            "typedef struct {{ ts_obj h; {ct} v; }} {n};\nstatic void ts_boxdestroy_{n}(ts_obj *o) {{\n    {n} *b = ({n} *)o;\n    (void)b;\n    {rel}\n}}\n"
        )
        .unwrap();
        self.boxes.insert(t, n.clone());
        n
    }

    /// Witness table layouts for every `any P` type, then each concrete
    /// type's table: thunks that unbox the value and call its members.
    fn existential_tables(&mut self) -> String {
        let mut out = String::new();
        let mut tids: Vec<&TyId> = self.checked.existentials.keys().collect();
        tids.sort_by_key(|t| t.0);
        for tid in tids {
            let mut fields = String::new();
            for (i, r) in self.checked.existentials[tid].iter().enumerate() {
                let mut ps = vec!["ts_obj *".to_string()];
                ps.extend(r.params.iter().map(|p| c_type(*p)));
                writeln!(fields, "    {} (*m{i})({});", c_type(r.ret), ps.join(", ")).unwrap();
            }
            writeln!(out, "typedef struct TW_{} {{\n    ts_wt_head h;\n{fields}}} TW_{};", tid.0, tid.0).unwrap();
        }
        let mut tables: Vec<(&(StructId, TyId), &Vec<Witness>)> = self.checked.witnesses.iter().collect();
        tables.sort_by_key(|((id, tid), _)| (tid.0, id.0));
        for ((id, tid), witnesses) in tables {
            let info = &self.checked.structs[id.0 as usize];
            let t = info.self_type(*id);
            let name = witness_table_name(*tid, t);
            // The concrete value inside the box.
            let val =
                if info.is_class { format!("(({})b)", c_type(t)) } else { format!("(({} *)b)->v", self.box_type(t)) };
            let mut entries = vec![format!("{{ {}, {}, {name}_print }}", id.0, info.is_class)];
            writeln!(
                out,
                "static void {name}_print(ts_obj *b, bool nested) {{ if (nested) {}; else {}; }}",
                print_call(t, true, &val),
                print_call(t, false, &val)
            )
            .unwrap();
            for (i, (w, r)) in witnesses.iter().zip(&self.checked.existentials[tid]).enumerate() {
                let mut ps = vec!["ts_obj *b".to_string()];
                let mut args = Vec::new();
                for (k, p) in r.params.iter().enumerate() {
                    ps.push(format!("{} a{k}", c_type(*p)));
                    args.push(format!("a{k}"));
                }
                let call = match w {
                    Witness::Field(f) => {
                        let acc = if info.is_class { "->" } else { "." };
                        self.retain_e(r.ret, &format!("{val}{acc}{}", field(f)))
                    }
                    Witness::Method(sym) => {
                        let owner = self.checked.funcs[sym].owner.map(|o| o.0).unwrap_or(*id);
                        let (fname, recv) = if info.is_class {
                            let f = if self.checked.overrides.contains_key(sym) {
                                format!("d_{}", func(sym))
                            } else {
                                func(sym)
                            };
                            (f, format!("({})b", struct_c_name(owner)))
                        } else {
                            (func(sym), val.clone())
                        };
                        let mut all = vec![recv];
                        all.extend(args);
                        format!("{fname}({})", all.join(", "))
                    }
                };
                let body = if r.ret == Type::Void { format!("{call};") } else { format!("return {call};") };
                writeln!(out, "static {} {name}_m{i}({}) {{ {body} }}", c_type(r.ret), ps.join(", ")).unwrap();
                entries.push(format!("{name}_m{i}"));
            }
            writeln!(out, "static const TW_{} {name} = {{ {} }};\n", tid.0, entries.join(", ")).unwrap();
        }
        // An `any P & Q` as an `any P`: the same box, and the other table.
        for (from, to) in &self.widened {
            let mut ids: Vec<StructId> =
                self.checked.witnesses.keys().filter(|(_, t)| t.0 == *from).map(|k| k.0).collect();
            ids.sort_by_key(|i| i.0);
            writeln!(out, "static ts_any ts_widen_{from}_{to}(ts_any a) {{").unwrap();
            writeln!(out, "    switch (((const ts_wt_head *)a.wt)->tid) {{").unwrap();
            for id in ids {
                let t = self.checked.structs[id.0 as usize].self_type(id);
                writeln!(out, "    case {}: a.wt = &{}; break;", id.0, witness_table_name(TyId(*to), t)).unwrap();
            }
            writeln!(out, "    }}\n    return a;\n}}").unwrap();
        }
        out
    }

    /// A function with a closure's calling convention that calls `symbol`.
    fn thunk(&mut self, symbol: &str) -> String {
        let name = mangle("t_", symbol);
        if self.done_helpers.insert(name.clone()) {
            let sig = &self.checked.funcs[symbol];
            let mut ps = vec!["void *env".to_string()];
            let mut args = Vec::new();
            for (i, t) in sig.params.iter().enumerate() {
                let star = if sig.inouts[i] { "*" } else { "" };
                ps.push(format!("{} {star}a{i}", c_type(*t)));
                args.push(format!("a{i}"));
            }
            let ret = if sig.ret == Type::Void { "" } else { "return " };
            writeln!(
                self.closure_decls,
                "static {} {name}({}) {{\n    (void)env;\n    {ret}{}({});\n}}\n",
                c_type(sig.ret),
                ps.join(", "),
                func(symbol),
                args.join(", ")
            )
            .unwrap();
        }
        name
    }

    /// Emits a closure's function and environment; returns the closure value.
    fn closure(&mut self, c: &Closure) -> String {
        let name = mangle("c_", &c.symbol);
        let env = mangle("TE_", &c.symbol);
        // (`a[\.x] += 1` has its index twice.)
        if self.done_helpers.insert(name.clone()) {
            self.closure_code(c, &name, &env);
        }
        // The value: the code pointer plus a new environment.
        if c.captures.is_empty() {
            return format!("((ts_fn){{ (void *){name}, NULL }})");
        }
        let e = self.fresh();
        self.line(&format!("{env} *{e} = ts_alloc(sizeof({env}), ts_envdestroy_{env});"));
        for (i, cap) in c.captures.iter().enumerate() {
            let v = if cap.name == "self" {
                let s = if self.in_mutating { "(*v_self)" } else { "v_self" };
                self.retain_e(cap.ty, s)
            } else if self.is_borrowed(cap) {
                mangle("bx_", &cap.name)
            } else if cap.boxed {
                format!("ts_retain({})", mangle("bx_", &cap.name))
            } else {
                self.retain_e(cap.ty, &var(&cap.name))
            };
            self.line(&format!("{e}->c{i} = {v};"));
        }
        self.owned(Type::func(c.param_types.clone(), c.ret_type), &format!("((ts_fn){{ (void *){name}, {e} }})"))
    }

    /// Emits a closure's function and the type of its environment.
    fn closure_code(&mut self, c: &Closure, name: &str, env: &str) {
        let field_ty = |cap: &Capture| if cap.boxed { "ts_obj *".to_string() } else { c_type(cap.ty) + " " };
        // The environment: one field per captured variable.
        if !c.captures.is_empty() {
            let mut decl = "typedef struct {\n    ts_obj h;\n".to_string();
            let mut destroy = String::new();
            for (i, cap) in c.captures.iter().enumerate() {
                writeln!(decl, "    {}c{i};", field_ty(cap)).unwrap();
                let rel = if self.is_borrowed(cap) {
                    None
                } else if cap.boxed {
                    Some(format!("ts_release(e->c{i});"))
                } else {
                    self.release_s(cap.ty, &format!("e->c{i}"))
                };
                if let Some(r) = rel {
                    writeln!(destroy, "    {r}").unwrap();
                }
            }
            writeln!(
                decl,
                "}} {env};\nstatic void ts_envdestroy_{env}(ts_obj *o) {{\n    {env} *e = ({env} *)o;\n    (void)e;\n{destroy}}}\n"
            )
            .unwrap();
            self.closure_decls.push_str(&decl);
        }
        let mut ps = vec!["void *env_".to_string()];
        for ((p, _, _), t) in c.params.iter().zip(&c.param_types) {
            ps.push(format!("{} {}", c_type(*t), var(p)));
        }
        let proto = format!("static {} {name}({})", c_type(c.ret_type), ps.join(", "));
        writeln!(self.closure_decls, "{proto};").unwrap();

        // The body, generated in a fresh function context.
        let saved_out = std::mem::take(&mut self.out);
        let saved = (
            self.indent,
            std::mem::take(&mut self.scopes),
            std::mem::take(&mut self.breaks),
            std::mem::take(&mut self.labels),
            self.pending_continue.take(),
            std::mem::take(&mut self.opt_labels),
            self.top_level,
            self.in_init,
            self.in_mutating,
            std::mem::take(&mut self.handlers),
            self.throws_ret.take(),
            std::mem::take(&mut self.accesses),
        );
        (self.indent, self.top_level, self.in_init, self.in_mutating) = (1, false, false, false);
        if c.throws {
            self.throws_ret = Some(c.ret_type);
        }
        self.out.push_str(&format!("{proto} {{\n"));
        self.line("(void)env_;");
        if !c.captures.is_empty() {
            self.line(&format!("{env} *env = env_;"));
        }
        for (i, cap) in c.captures.iter().enumerate() {
            if cap.name == "self" {
                self.line(&format!("{} v_self = env->c{i};", c_type(cap.ty)));
            } else if cap.boxed {
                self.line(&format!("ts_obj *{} = env->c{i};", mangle("bx_", &cap.name)));
                self.open_box(cap);
            } else {
                self.line(&format!("const {} {} = env->c{i};", c_type(cap.ty), var(&cap.name)));
            }
        }
        self.push_scope(ScopeKind::Function);
        self.stmts(&c.body.stmts);
        if c.ret_type == Type::Void {
            self.cleanup_from(0);
        } else {
            self.line("__builtin_unreachable();");
        }
        self.out.push_str("}\n\n");
        let body = std::mem::replace(&mut self.out, saved_out);
        self.closure_defs.push_str(&body);
        (
            self.indent,
            self.scopes,
            self.breaks,
            self.labels,
            self.pending_continue,
            self.opt_labels,
            self.top_level,
            self.in_init,
            self.in_mutating,
            self.handlers,
            self.throws_ret,
            self.accesses,
        ) = saved;
    }

    /// Whether `cap` is an `inout` parameter: closures that do not outlive
    /// the call have a pointer to the caller's variable in place of a box.
    fn is_borrowed(&self, cap: &Capture) -> bool {
        cap.boxed && self.checked.inout_vars.contains(&cap.name)
    }

    /// Declares the pointer to the variable in the box of `cap`.
    fn open_box(&mut self, cap: &Capture) {
        let (bx, p) = (mangle("bx_", &cap.name), mangle("p_", &cap.name));
        if self.is_borrowed(cap) {
            self.line(&format!("{ct} *{p} = ({ct} *){bx};", ct = c_type(cap.ty)));
            return;
        }
        let tb = self.box_type(cap.ty);
        self.line(&format!("{} *{p} = &(({tb} *){bx})->v;", c_type(cap.ty)));
    }

    /// For a class initializer: the prototype of its body, which takes the
    /// (already allocated) object.
    fn class_init_proto(&self, f: &FuncDecl, sig: &FuncSig) -> Option<String> {
        let Type::Class(id) = sig.ret else { return None };
        if f.kind != FuncKind::Init {
            return None;
        }
        let n = struct_c_name(id);
        let mut ps = vec![format!("{n} v_self")];
        for (p, t) in f.params.iter().zip(&sig.params) {
            ps.push(format!("{} {}", c_type(*t), var(&p.name)));
        }
        Some(format!("static {n} {}_u2E_new({})", func(&sig.symbol), ps.join(", ")))
    }

    /// One function per overridden method that calls the implementation
    /// for the object's class.
    fn dispatchers(&mut self) {
        let mut syms: Vec<&String> = self.checked.overrides.keys().collect();
        syms.sort();
        for sym in syms {
            let sig = &self.checked.funcs[sym];
            let (owner, mutating) = sig.owner.unwrap();
            let n = struct_c_name(owner);
            let star = if mutating { " *" } else { " " };
            let mut ps = vec![format!("{n}{star}v_self")];
            let mut args = Vec::new();
            for (i, t) in sig.params.iter().enumerate() {
                let star = if sig.inouts[i] { " *" } else { " " };
                ps.push(format!("{}{star}a{i}", c_type(*t)));
                args.push(format!("a{i}"));
            }
            let obj = if mutating { "*v_self" } else { "v_self" };
            let ret = if sig.ret == Type::Void { "" } else { "return " };
            writeln!(self.out, "static {} d_{}({}) {{", c_type(sig.ret), func(sym), ps.join(", ")).unwrap();
            writeln!(self.out, "    switch (((ts_cls *){obj})->cid) {{").unwrap();
            for (cid, imp) in &self.checked.overrides[sym] {
                let isig = &self.checked.funcs[imp];
                let ic = struct_c_name(isig.owner.unwrap().0);
                let mut all = vec![format!("({ic}{star})v_self")];
                all.extend(args.iter().cloned());
                // (An override may return a subclass.)
                let cast = if isig.ret == sig.ret { String::new() } else { format!("({})", c_type(sig.ret)) };
                let call = format!("{cast}{}({})", func(imp), all.join(", "));
                let tail = if sig.ret == Type::Void { format!("{call}; return;") } else { format!("return {call};") };
                writeln!(self.out, "    case {}: {tail}", cid.0).unwrap();
            }
            let mut all = vec!["v_self".to_string()];
            all.extend(args);
            writeln!(self.out, "    default: {ret}{}({});\n    }}\n}}\n", func(sym), all.join(", ")).unwrap();
        }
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
            Type::String
            | Type::Character
            | Type::Array(_)
            | Type::Dict(_)
            | Type::Class(_)
            | Type::Func(_)
            | Type::Existential(_) => true,
            Type::Struct(id) => self.checked.structs[id.0 as usize].fields.iter().any(|f| self.managed(f.ty)),
            Type::Enum(id) => {
                self.checked.structs[id.0 as usize].cases.iter().any(|c| c.stored().iter().any(|p| self.managed(*p)))
            }
            Type::Optional(_) => self.managed(t.optional_inner().unwrap()),
            Type::Tuple(_) => t.tuple_elems().unwrap().iter().any(|e| self.managed(e.1)),
            _ => false,
        }
    }

    /// `v` with one more reference (for storing a borrowed value).
    fn retain_e(&self, t: Type, v: &str) -> String {
        match t {
            _ if is_ref(t) => format!("(({})ts_retain({v}))", c_type(t)),
            _ if self.managed(t) => format!("ts_retain_{}({v})", c_type(t)),
            _ => v.to_string(),
        }
    }

    /// Hands an owned value to the autorelease pool, making it borrowed.
    fn autorelease_e(&self, t: Type, v: &str) -> String {
        match t {
            _ if is_ref(t) => format!("(({})ts_autorelease({v}))", c_type(t)),
            _ if self.managed(t) => format!("ts_autorelease_{}({v})", c_type(t)),
            _ => v.to_string(),
        }
    }

    fn release_s(&self, t: Type, v: &str) -> Option<String> {
        match t {
            _ if is_ref(t) => Some(format!("ts_release({v});")),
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
        self.scopes.push(Scope { kind, mark, locals: Vec::new(), defers: Vec::new() });
    }

    /// Releases the locals of scopes `idx..` (innermost first) and drains
    /// the temporaries created since scope `idx` began.
    /// Pending `defer` bodies of those scopes run first, before each scope's
    /// locals are released.
    fn cleanup_from(&mut self, idx: usize) {
        for k in (idx..self.scopes.len()).rev() {
            let defers = self.scopes[k].defers.clone();
            for b in defers.iter().rev() {
                self.line("{");
                self.block(b);
                self.line("}");
            }
            let mut lines = Vec::new();
            for (n, t) in self.scopes[k].locals.iter().rev() {
                lines.extend(self.release_s(*t, n));
            }
            for l in lines {
                self.line(&l);
            }
        }
        let mark = self.scopes[idx].mark.clone();
        self.line(&format!("ts_drain({mark});"));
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
        } else if self.checked.boxed.contains(name) {
            self.new_box(ty, name, &v);
        } else {
            let konst = if mutable || self.checked.moved.contains(name) { "" } else { "const " };
            self.line(&format!("{konst}{} {} = {v};", c_type(ty), var(name)));
            self.register_local(var(name), ty);
        }
    }

    /// Declares a variable that a closure captures, which lives in a shared
    /// heap box. The box takes over the reference `value`.
    fn new_box(&mut self, ty: Type, name: &str, value: &str) {
        let tb = self.box_type(ty);
        let (bx, p) = (mangle("bx_", name), mangle("p_", name));
        self.line(&format!("{tb} *{bx} = ts_alloc(sizeof({tb}), ts_boxdestroy_{tb});"));
        self.line(&format!("{} *{p} = &{bx}->v;", c_type(ty)));
        self.line(&format!("*{p} = {value};"));
        // Released like any counted reference when the scope ends.
        if let Some(sc) = self.scopes.last_mut() {
            sc.locals.push((bx, Type::String));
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
                    self.line(&format!("if (!{}) {{ {undo}{fail} }}", opt_has(value.ty, &t)));
                    self.bind(*ty, name, *mutable, &format!("{t}.val"));
                    if self.top_level {
                        // A global that `guard` declares lives until the top-level code
                        // ends (other globals are never destroyed), as in Swift.
                        self.register_local(var(name), *ty);
                    } else if self.managed(*ty) {
                        bound.push((var(name), *ty));
                    }
                }
                Cond::Case { pattern, value } => {
                    let v = self.expr(value);
                    let t = self.hoist(value.ty, v);
                    let c = self.pattern_cond(pattern, &t, value.ty);
                    self.line(&format!("if (!({c})) {{ {undo}{fail} }}"));
                    let mut binds = Vec::new();
                    pattern_binds(pattern, &t, self.checked, &self.boxes, &mut binds);
                    for (name, ty, mutable, access) in binds {
                        self.bind(ty, &name, mutable, &access);
                        if self.top_level {
                            self.register_local(var(&name), ty);
                        } else if self.managed(ty) {
                            bound.push((var(&name), ty));
                        }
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
        self.note_held(s);
        match &s.kind {
            StmtKind::VarDecl { name, init: None, resolved, .. } => {
                // Zero (and so releasable) until assigned. Globals start zeroed.
                if !self.top_level {
                    let zero = format!("(({}){{ 0 }})", c_type(*resolved));
                    self.bind(*resolved, name, true, &zero);
                }
            }
            StmtKind::VarDecl { name, init, resolved, mutable, .. } => {
                let v = self.expr(init.as_ref().unwrap());
                self.bind(*resolved, name, *mutable, &v);
            }
            StmtKind::Assign { target, op, value } => {
                let v = self.expr(value);
                if let ExprKind::Subscript(base, index) = &target.kind
                    && base.ty.dict_types().is_some()
                {
                    // `d[k] = v` stores, `d[k] = nil` removes.
                    let v = self.hoist(target.ty, v);
                    let kv = self.expr(index);
                    let k = self.hoist(index.ty, kv);
                    let b = self.place(base);
                    let td = dict_desc(base.ty);
                    self.line(&format!(
                        "if ({}) ts_dict_set(&{b}, &{td}, &{k}, &{v}.val); else ts_dict_remove(&{b}, &{td}, &{k}, NULL);",
                        opt_has(target.ty, &v)
                    ));
                    return;
                }
                if let ExprKind::Member(base, name, _) = &target.kind
                    && let Type::Class(id) = base.ty
                    && *op == AssignOp::Assign
                {
                    let f = self.checked.structs[id.0 as usize].field(name).unwrap().1.clone();
                    let t = self.place(target);
                    self.assign_field(&f, &t, &v, false);
                    return;
                }
                if *op == AssignOp::Compound(BinOp::Add) && target.ty.array_elem().is_some() {
                    // `a += b` appends in place.
                    let t = self.place(target);
                    self.line(&format!("ts_arr_append_all(&{t}, &{}, {v});", arr_desc(target.ty)));
                    return;
                }
                if *op == AssignOp::Compound(BinOp::Add) && target.ty == Type::String {
                    let t = self.place(target);
                    self.line(&format!("ts_str_append(&{t}, {v});"));
                    return;
                }
                let t = self.place(target);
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
            StmtKind::While { conds, body } => {
                // (What a condition stores in temporaries, such as `s.last`,
                // is stored anew each time.)
                if let [Cond::Expr(cond)] = conds.as_slice()
                    && !contains_call(cond)
                    && let (pre, c) = self.capture(|g| g.expr(cond))
                    && pre.is_empty()
                {
                    self.line(&format!("while ({c}) {{"));
                    self.loop_iteration(None, body);
                    self.line("}");
                    return;
                }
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
            StmtKind::ForEach { vars, tuple, seq, body, elem } => {
                // `for (i, x) in a.enumerated()` walks `a` without building pairs.
                let (src, enumerated) = match &seq.kind {
                    ExprKind::Call { callee: Callee::Method(recv, ..), target: CallTarget::Builtin(b), .. }
                        if b == "Array.enumerated" =>
                    {
                        (&**recv, true)
                    }
                    _ => (seq, false),
                };
                let top = std::mem::replace(&mut self.top_level, false);
                self.line("{");
                self.indent += 1;
                self.push_scope(ScopeKind::Block);
                // The loop holds its own reference, so changes to the original
                // variable copy the buffer instead of disturbing the iteration.
                let v = self.expr(src);
                let a = self.fresh();
                // A string's characters are made one at a time.
                let text = src.ty == Type::String;
                let src_ty = src.ty;
                let held = self.retain_e(src_ty, &v);
                self.line(&format!("{} {a} = {held};", c_type(src_ty)));
                self.register_local(a.clone(), src_ty);
                let (n, i) = (self.fresh(), self.fresh());
                if text {
                    self.need_unicode = true;
                    self.line(&format!("ts_str {n} = NULL;"));
                    self.register_local(n.clone(), Type::Character);
                    let (at, end) = (self.fresh(), self.fresh());
                    self.line(&format!("int64_t {i} = 0;"));
                    self.line(&format!("for (int64_t {at} = 0, {end}; {at} < {a}->len; {at} = {end}, {i}++) {{"));
                    self.indent += 1;
                    self.line(&format!("{end} = ts_grapheme_end({a}->data, {a}->len, {at});"));
                    self.line(&format!("ts_release({n});"));
                    self.line(&format!("{n} = ts_char_new({a}->data + {at}, {end} - {at});"));
                } else {
                    let is_dict = src_ty.dict_types().is_some();
                    let count = if is_dict { format!("({a} ? {a}->used : 0)") } else { format!("ts_arr_count({a})") };
                    self.line(&format!("const int64_t {n} = {count};"));
                    self.line(&format!("for (int64_t {i} = 0; {i} < {n}; {i}++) {{"));
                    self.indent += 1;
                }
                let mut item = if let Type::Dict(id) = src.ty {
                    let ent = self.fresh();
                    self.line(&format!("const TE_{} *{ent} = (const TE_{} *)TS_DENT({a}, {i});", id.0, id.0));
                    self.line(&format!("if (!{ent}->d.live) continue;"));
                    format!("(({}){{ {ent}->k, {ent}->v }})", c_type(*elem))
                } else if text {
                    n
                } else {
                    format!("(({} *){a}->items)[{i}]", c_type(src_ty.array_elem().unwrap()))
                };
                if enumerated {
                    item = format!("(({}){{ {i}, {item} }})", c_type(*elem));
                }
                if *tuple {
                    let x = self.fresh();
                    self.line(&format!("const {} {x} = {item};", c_type(*elem)));
                    let elems = elem.tuple_elems().unwrap();
                    for (k, v) in vars.iter().enumerate() {
                        if let Some((name, _)) = v {
                            self.line(&format!("const {} {} = {x}.p{k};", c_type(elems[k].1), var(name)));
                        }
                    }
                } else if let Some((name, _)) = &vars[0] {
                    self.line(&format!("const {} {} = {item};", c_type(*elem), var(name)));
                }
                self.indent -= 1;
                self.loop_iteration(None, body);
                self.line("}");
                self.pop_scope(true);
                self.indent -= 1;
                self.line("}");
                self.top_level = top;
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
                            let r = format!("return {};", self.init_ret);
                            self.line(&r);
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
                // Leave the labeled loop's current iteration: its first loop scope.
                let lidx = self.scope_index(|k| matches!(k, ScopeKind::Label(x) if x == l));
                let idx = (lidx + 1..self.scopes.len())
                    .find(|&k| matches!(self.scopes[k].kind, ScopeKind::Loop))
                    .expect("labeled loop scope");
                self.cleanup_from(idx);
                let target = self.labels.iter().rev().find(|x| x.0 == *l).expect("checked label").2.clone();
                self.line(&format!("goto {target};"));
            }
            StmtKind::LocalFunc(_) => {}
            StmtKind::Throw(v) => {
                let x = self.expr(v);
                let x = self.retain_e(v.ty, &x);
                self.line(&format!("ts_error = {x};"));
                self.raise();
            }
            StmtKind::DoCatch { body, catches, error_var, .. } => self.do_catch(body, catches, error_var),
            StmtKind::Labeled { label, body } => {
                let n = self.fresh();
                let (brk, cont) = (format!("{n}_break"), format!("{n}_continue"));
                self.labels.push((label.clone(), brk.clone(), cont.clone()));
                if matches!(
                    body.kind,
                    StmtKind::While { .. }
                        | StmtKind::RepeatWhile { .. }
                        | StmtKind::ForRange { .. }
                        | StmtKind::ForEach { .. }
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
            StmtKind::Defer(b) => {
                if let Some(sc) = self.scopes.last_mut() {
                    sc.defers.push(b.clone());
                }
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
        // Swift evaluates every argument (and builds interpolated strings)
        // before printing anything.
        let mut parts: Vec<PrintPart> = Vec::new();
        for (i, v) in values.iter().enumerate() {
            if i > 0 {
                parts.push(PrintPart::Raw(format!("{sep};")));
            }
            flatten_print(v, &mut parts);
        }
        // A call (which may print) is evaluated before anything prints.
        // With several threads, nothing else may run between taking stdout
        // and giving it back.
        let parallel = self.checked.parallel;
        let hoist =
            (parts.len() > 1 || parallel) && parts.iter().any(|p| matches!(p, PrintPart::Value(e) if contains_call(e)));
        let mut lines = Vec::new();
        for p in parts {
            match p {
                PrintPart::Raw(l) => lines.push(l),
                PrintPart::Lit(s) => {
                    let l = self.str_lit(&s);
                    lines.push(format!("ts_print_str({l});"));
                }
                PrintPart::Value(e) => {
                    let v = self.expr(e);
                    let v = if hoist { self.hoist(e.ty, v) } else { v };
                    lines.push(format!("{};", print_call(e.ty, false, &v)));
                }
            }
            if !hoist && !parallel {
                for l in lines.drain(..) {
                    self.line(&l);
                }
            }
        }
        if parallel {
            self.line("TS_PRINT_LOCK();");
        }
        for l in lines {
            self.line(&l);
        }
        self.line(&format!("{term};"));
        if parallel {
            self.line("TS_PRINT_UNLOCK();");
        }
    }

    /// Returns a C expression. Calls are hoisted into temporaries where
    /// needed so that evaluation order matches Swift's left-to-right order.
    fn expr(&mut self, e: &Expr) -> String {
        let v = self.expr_inner(e);
        if self.held.is_empty() || !self.held.remove(&std::ptr::from_ref(e)) {
            return v;
        }
        let v = self.hoist(e.ty, v);
        if self.managed(e.ty) { self.owned(e.ty, &self.retain_e(e.ty, &v)) } else { v }
    }

    fn expr_inner(&mut self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Try(_, x) | ExprKind::Await(x) | ExprKind::Checked(x) => self.expr(x),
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
            ExprKind::Consume(x) => match self.take_owned(x) {
                // Released when the statement ends, unless the consumer
                // keeps it.
                Some(t) => self.autorelease_e(x.ty, &t),
                None => self.expr(x),
            },
            ExprKind::Name(n) if self.statics.contains(n) => format!("(*{}())", static_accessor(n)),
            ExprKind::Name(n) if self.checked.boxed.contains(n) => format!("(*{})", mangle("p_", n)),
            ExprKind::Name(n) if self.checked.inout_vars.contains(n) => format!("(*{})", var(n)),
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
                opt_some(e.ty, &v)
            }
            ExprKind::ForceUnwrap(x) => {
                let v = self.expr(x);
                let t = self.hoist(x.ty, v);
                self.line(&format!("if (!{}) ts_fatal(\"{NIL_MSG}\");", opt_has(x.ty, &t)));
                format!("{t}.val")
            }
            ExprKind::BindOptional(x) => {
                let v = self.expr(x);
                let t = self.hoist(x.ty, v);
                let label = self.opt_labels.last().expect("optional chain label").clone();
                self.line(&format!("if (!{}) goto {label};", opt_has(x.ty, &t)));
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
                if let Some(bound) = bound_before_arguments(inner) {
                    // (Its accesses are those of `inner`, which comes again.)
                    let noted = self.accesses.len();
                    self.expr(bound);
                    self.accesses.truncate(noted);
                }
                let v = self.expr(inner);
                self.opt_labels.pop();
                if e.ty == Type::Void {
                    self.line(&format!("(void)({v});"));
                } else if inner.ty == e.ty {
                    self.line(&format!("{res} = {v};"));
                } else {
                    self.line(&format!("{res} = {};", opt_some(e.ty, &v)));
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
                self.line(&format!("if ({}) {{ {res} = {take}; }} else {{", opt_has(l.ty, &t)));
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
            // The value `()` of a call.
            ExprKind::Tuple(elems) if e.ty == Type::unit() => {
                for (_, x) in elems {
                    let v = self.expr(x);
                    self.line(&format!("{v};"));
                }
                format!("(({}){{ 0 }})", c_type(e.ty))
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
            ExprKind::Member(base, _, _) | ExprKind::Subscript(base, _) if base.ty.pointer_info().is_some() => {
                format!("({})", self.place(e))
            }
            ExprKind::Binary(op, l, r) if l.ty.pointer_info().is_some() => {
                let lv = self.expr(l);
                let lv = if contains_call(r) { self.hoist(l.ty, lv) } else { lv };
                let rv = self.expr(r);
                format!("({lv} {} {rv})", op.symbol())
            }
            ExprKind::Member(base, name, _) if base.ty == Type::String => {
                let b = self.expr(base);
                match name.as_str() {
                    "count" => {
                        self.need_unicode = true;
                        format!("ts_str_count({b})")
                    }
                    "first" | "last" => {
                        self.need_unicode = true;
                        let c = self.fresh();
                        self.line(&format!("ts_str {c} = ts_autorelease(ts_str_{name}({b}));"));
                        opt_make(e.ty, &format!("{c} != NULL"), &c)
                    }
                    _ => format!("({b}->len == 0)"),
                }
            }
            ExprKind::Member(base, name, _) if base.ty == Type::Character => {
                let b = self.expr(base);
                let b = self.hoist(Type::Character, b);
                let first = format!("((unsigned char){b}->data[0])");
                let ascii = format!("({b}->len == 1)");
                match name.as_str() {
                    // A CR LF pair counts as ASCII, like its `asciiValue`.
                    "isASCII" => format!("(({ascii} && {first} < 0x80) || ({b}->len == 2 && {first} == 13))"),
                    "asciiValue" => {
                        let ascii_or_crlf =
                            format!("(({ascii} && {first} < 0x80) || ({b}->len == 2 && {first} == 13))");
                        let val = format!("({b}->len == 2 ? 10 : {first})");
                        format!("(({}){{ .has = {ascii_or_crlf}, .val = (uint8_t){val} }})", c_type(e.ty))
                    }
                    "wholeNumberValue" => format!(
                        "(({}){{ .has = {ascii} && {first} >= '0' && {first} <= '9', .val = {first} - '0' }})",
                        c_type(e.ty)
                    ),
                    "isNewline" => {
                        self.need_unicode = true;
                        let cp = self.fresh();
                        self.line(&format!(
                            "int64_t {cp}_i = 0; uint32_t {cp} = ts_utf8_next({b}->data, {b}->len, &{cp}_i);"
                        ));
                        format!("(({cp} >= 10 && {cp} <= 13) || {cp} == 0x85 || {cp} == 0x2028 || {cp} == 0x2029)")
                    }
                    "isWhitespace" => {
                        self.need_props = true;
                        format!("ts_char_is_whitespace({b})")
                    }
                    _ => {
                        self.need_props = true;
                        let bit = match name.as_str() {
                            "isLetter" => 1,
                            "isNumber" => 2,
                            "isUppercase" => 4,
                            "isLowercase" => 8,
                            _ => 16,
                        };
                        format!("((ts_cprops({b}) & {bit}) != 0)")
                    }
                }
            }
            ExprKind::Member(base, name, _) if base.ty.dict_types().is_some() => {
                let b = self.expr(base);
                let (kt, vt) = base.ty.dict_types().unwrap();
                match name.as_str() {
                    "count" => format!("ts_dict_count({b})"),
                    "isEmpty" => format!("(ts_dict_count({b}) == 0)"),
                    _ => {
                        let keys = name == "keys";
                        let at = Type::array(if keys { kt } else { vt });
                        self.owned(at, &format!("ts_dict_column({b}, &{}, {keys})", arr_desc(at)))
                    }
                }
            }
            ExprKind::Member(base, name, _) if base.ty.array_elem().is_some() => {
                let b = self.expr(base);
                match name.as_str() {
                    "count" => format!("ts_arr_count({b})"),
                    "__capacity" => format!("ts_arr_capacity({b})"),
                    "isEmpty" => format!("(ts_arr_count({b}) == 0)"),
                    _ => {
                        let b = self.hoist(base.ty, b);
                        let (ot, ct) = (c_type(e.ty), c_type(base.ty.array_elem().unwrap()));
                        let idx = if name == "first" { "0".to_string() } else { format!("ts_arr_count({b}) - 1") };
                        format!(
                            "(ts_arr_count({b}) ? {} : ({ot}){{ 0 }})",
                            opt_some(e.ty, &format!("*({ct} *)ts_arr_at({b}, {idx})"))
                        )
                    }
                }
            }
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Class(_)) => {
                let b = self.expr(base);
                let Type::Class(id) = base.ty else { unreachable!() };
                let f = self.checked.structs[id.0 as usize].field(name).unwrap().1;
                if f.ownership == Ownership::Weak {
                    let inner = f.ty.optional_inner().unwrap();
                    let t = self.fresh();
                    let read = if self.checked.parallel { "ts_autorelease(ts_weak_load" } else { "(ts_weak_get" };
                    self.line(&format!("{} {t} = {read}({b}->{}));", c_type(inner), field(name)));
                    return opt_make(e.ty, &format!("{t} != NULL"), &t);
                }
                format!("{b}->{}", field(name))
            }
            ExprKind::Member(base, name, _) => {
                let b = self.expr(base);
                format!("{b}.{}", field(name))
            }
            ExprKind::ArrayLit(elems) => {
                if elems.is_empty() {
                    return format!("(({})NULL)", c_type(e.ty));
                }
                let et = e.ty.array_elem().unwrap();
                let any_call = elems.iter().any(contains_call);
                let mut vals = Vec::new();
                for x in elems {
                    let v = self.expr(x);
                    vals.push(if any_call { self.hoist(et, v) } else { v });
                }
                let a = self.fresh();
                let n = elems.len();
                self.line(&format!("{} {a} = ts_autorelease(ts_arr_new(&{}, {n}));", c_type(e.ty), arr_desc(e.ty)));
                for (i, v) in vals.iter().enumerate() {
                    let v = self.retain_e(et, v);
                    self.line(&format!("(({} *){a}->items)[{i}] = {v};", c_type(et)));
                }
                self.line(&format!("{a}->count = {n};"));
                a
            }
            ExprKind::Subscript(base, index) if base.ty.dict_types().is_some() => {
                let (kt, vt) = base.ty.dict_types().unwrap();
                let b = self.expr(base);
                let b = self.hoist(base.ty, b);
                let kv = self.expr(index);
                let k = self.hoist(kt, kv);
                let q = self.fresh();
                self.line(&format!("const void *{q} = ts_dict_get({b}, &{k});"));
                let ot = c_type(e.ty);
                format!("({q} ? {} : ({ot}){{ 0 }})", opt_some(e.ty, &format!("*(const {} *){q}", c_type(vt))))
            }
            ExprKind::DictDefault(base, index, dflt) => {
                let kt = index.ty;
                let b = self.expr(base);
                let b = self.hoist(base.ty, b);
                let kv = self.expr(index);
                let k = self.hoist(kt, kv);
                let (q, r) = (self.fresh(), self.fresh());
                let vt = c_type(e.ty);
                self.line(&format!("const void *{q} = ts_dict_get({b}, &{k});"));
                self.line(&format!("{vt} {r};"));
                self.line(&format!("if ({q}) {{ {r} = *(const {vt} *){q}; }} else {{"));
                self.indent += 1;
                let d = self.expr(dflt);
                self.line(&format!("{r} = {d};"));
                self.indent -= 1;
                self.line("}");
                r
            }
            ExprKind::DictLit(pairs) => {
                let td = dict_desc(e.ty);
                if pairs.is_empty() {
                    return format!("(({})NULL)", c_type(e.ty));
                }
                let (kt, vt) = e.ty.dict_types().unwrap();
                let mut vals = Vec::new();
                for (kx, vx) in pairs {
                    let k = self.expr(kx);
                    let k = self.hoist(kt, k);
                    let v = self.expr(vx);
                    let v = self.hoist(vt, v);
                    vals.push((k, v));
                }
                let d = self.fresh();
                self.line(&format!("{} {d} = NULL;", c_type(e.ty)));
                for (k, v) in vals {
                    self.line(&format!("ts_dict_lit(&{d}, &{td}, &{k}, &{v});"));
                }
                self.line(&format!("ts_autorelease({d});"));
                d
            }
            ExprKind::Subscript(base, index) => {
                let b = self.expr(base);
                let b = if contains_call(index) { self.hoist(base.ty, b) } else { b };
                let i = self.expr(index);
                format!("(*({} *)ts_arr_at({b}, {i}))", c_type(e.ty))
            }
            ExprKind::Paren(i) => self.expr(i),
            ExprKind::Access(x, a) => self.access(x, a),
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
                // `x == nil` needs no `Equatable` value type.
                if matches!(op, BinOp::Eq | BinOp::Ne) && (is_nil_lit(l) || is_nil_lit(r)) {
                    let x = if is_nil_lit(l) { r } else { l };
                    let v = self.expr(x);
                    let not = if *op == BinOp::Eq { "!" } else { "" };
                    return format!("({not}{})", opt_has(x.ty, &format!("({v})")));
                }
                let lv = self.expr(l);
                let plain = |t: Type| matches!(t, Type::Class(_));
                if matches!(op, BinOp::Identical | BinOp::NotIdentical) && !(plain(l.ty) && plain(r.ty)) {
                    // Optional references: nil is the null pointer.
                    let lt = self.hoist(l.ty, lv);
                    let rv = self.expr(r);
                    let rt = self.hoist(r.ty, rv);
                    let eq = if *op == BinOp::Identical { "==" } else { "!=" };
                    let object = |t: Type, v: &str| {
                        let part = |t: Type| if matches!(t, Type::Existential(_)) { ".box" } else { "" };
                        match t.optional_inner() {
                            Some(i) => format!("({} ? (void *){v}.val{} : NULL)", opt_has(t, v), part(i)),
                            None => format!("(void *){v}{}", part(t)),
                        }
                    };
                    return format!("({} {eq} {})", object(l.ty, &lt), object(r.ty, &rt));
                }
                let lv = if contains_call(r) { self.hoist(l.ty, lv) } else { lv };
                let rv = self.expr(r);
                binary_c(*op, l.ty, r.ty, &lv, &rv)
            }
            ExprKind::Closure(c) => self.closure(c),
            ExprKind::TypeExpr(_) => unreachable!("type expression reached the backend"),
            ExprKind::FuncRef(symbol) => {
                let thunk = self.thunk(symbol);
                format!("((ts_fn){{ (void *){thunk}, NULL }})")
            }
            ExprKind::InOut(_) => unreachable!("'&' outside an argument list"),
            ExprKind::Erase(inner) => {
                let v = self.expr(inner);
                let Type::Existential(tid) = e.ty else { unreachable!() };
                if let Type::Existential(from) = inner.ty {
                    self.widened.insert((from.0, tid.0));
                    return format!("ts_widen_{}_{}({v})", from.0, tid.0);
                }
                let wt = format!("&{}", witness_table_name(tid, inner.ty));
                let bx = if matches!(inner.ty, Type::Class(_)) {
                    format!("(ts_obj *){}", self.retain_e(inner.ty, &v))
                } else {
                    let tb = self.box_type(inner.ty);
                    let bx = self.fresh();
                    let rv = self.retain_e(inner.ty, &v);
                    self.line(&format!("{tb} *{bx} = ts_alloc(sizeof({tb}), ts_boxdestroy_{tb});"));
                    self.line(&format!("{bx}->v = {rv};"));
                    format!("(ts_obj *){bx}")
                };
                self.owned(e.ty, &format!("((ts_any){{ {bx}, {wt} }})"))
            }
            ExprKind::Upcast(inner) => {
                let v = self.expr(inner);
                if let Some(elems) = e.ty.tuple_elems() {
                    let v = self.hoist(inner.ty, v);
                    let all: Vec<String> = (0..elems.len()).map(|i| format!("{v}.p{i}")).collect();
                    return format!("(({}){{ {} }})", c_type(e.ty), all.join(", "));
                }
                match e.ty.optional_inner() {
                    None => format!("(({}){v})", c_type(e.ty)),
                    Some(t) => {
                        let o = self.hoist(inner.ty, v);
                        opt_make(e.ty, &opt_has(inner.ty, &o), &format!("({}){o}.val", c_type(t)))
                    }
                }
            }
            ExprKind::Cast { value, kind, target, .. } if matches!(value.ty, Type::Existential(_)) => {
                let v = self.expr(value);
                let v = self.hoist(value.ty, v);
                let (test, val) = self.cast_parts(&v, *target);
                match kind {
                    CastKind::Is => test,
                    CastKind::AsOptional => {
                        let o = c_type(e.ty);
                        format!("({test} ? {} : ({o}){{ 0 }})", opt_some(e.ty, &val))
                    }
                    _ => {
                        let msg = c_string(&format!("Could not cast value of type '{}' to '{}'", value.ty, target));
                        self.line(&format!("if (!{test}) ts_fatal({msg});"));
                        val
                    }
                }
            }
            ExprKind::Cast { value, kind, target, .. } => {
                let Type::Class(to) = *target else { unreachable!() };
                let v = self.expr(value);
                let v = self.hoist(value.ty, v);
                let optional = value.ty.optional_inner().is_some();
                let (has, obj) =
                    if optional { (opt_has(value.ty, &v), format!("{v}.val")) } else { ("true".into(), v) };
                let tc = c_type(*target);
                match kind {
                    CastKind::Is => format!("({has} && ts_is_a({obj}, {}))", to.0),
                    CastKind::AsOptional => {
                        let o = c_type(e.ty);
                        format!(
                            "(({has} && ts_is_a({obj}, {})) ? {} : ({o}){{ 0 }})",
                            to.0,
                            opt_some(e.ty, &format!("({tc}){obj}"))
                        )
                    }
                    _ => {
                        if optional {
                            self.line(&format!(
                                "if (!{has}) ts_fatal(\"Unexpectedly found nil while unwrapping an Optional value\");"
                            ));
                        }
                        format!("(({tc})ts_cast({obj}, {}))", to.0)
                    }
                }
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
        if !self.managed(t) || is_ref(t) || matches!(t, Type::Func(_) | Type::Existential(_)) {
            return;
        }
        let name = c_type(t);
        let component = |g: &Self, op: &str, ty: Type, acc: String| -> Option<String> {
            match ty {
                _ if is_ref(ty) => Some(format!("ts_{op}({acc});")),
                _ if g.managed(ty) => Some(format!("ts_{op}_{}({acc});", c_type(ty))),
                _ => None,
            }
        };
        let mut out = String::new();
        for op in ["retain", "release", "autorelease", "take"] {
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
                    writeln!(body, "    if ({}) {s}", opt_has(t, "v")).unwrap();
                }
                Type::Enum(id) => {
                    body.push_str("    switch (v.tag) {\n");
                    for (i, c) in self.checked.structs[id.0 as usize].cases.iter().enumerate() {
                        let parts: Vec<String> = c
                            .stored()
                            .into_iter()
                            .enumerate()
                            .filter_map(|(k, p)| component(self, op, p, format!("v.u.{}.p{k}", case_field(&c.name))))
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
        self.args_owned(args, &[])
    }

    /// Like `args`; `owned` marks parameters the callee owns.
    fn args_owned(&mut self, args: &[Arg], owned: &[bool]) -> Vec<String> {
        let mut vals = Vec::new();
        for (i, a) in args.iter().enumerate() {
            if let ExprKind::InOut(inner) = &a.value.kind {
                // The access starts after the other arguments are evaluated:
                // they could still change what the storage is in.
                if args[i + 1..].iter().any(|b| !is_inout(b) && contains_call(&b.value)) {
                    vals.push(String::new());
                    continue;
                }
                let p = self.place(inner);
                vals.push(format!("&{p}"));
                continue;
            }
            if owned.get(i).copied().unwrap_or(false) {
                let v = self.owned_arg(&a.value);
                vals.push(if args.len() > 1 && contains_call_any(args) { self.hoist(a.value.ty, v) } else { v });
                continue;
            }
            let mut v = self.expr(&a.value);
            // A borrowed argument could be released by the callee (through a
            // global or `self`), so keep it alive until the statement ends.
            // A function cannot reach a local variable of its caller, though.
            let kept = !owned.is_empty() && local_root(&a.value).is_some_and(|n| !self.is_shared(n));
            if !kept && self.managed(a.value.ty) && !v.contains("ts_autorelease") && !v.starts_with("(&ts_lit") {
                let t = a.value.ty;
                v = self.autorelease_e(t, &self.retain_e(t, &v));
            }
            vals.push(if args.len() > 1 && contains_call_any(args) { self.hoist(a.value.ty, v) } else { v });
        }
        for (v, a) in vals.iter_mut().zip(args) {
            if let ExprKind::InOut(inner) = &a.value.kind
                && v.is_empty()
            {
                *v = format!("&{}", self.place(inner));
            }
        }
        vals
    }

    /// For `consume x` of storage this scope owns: moves the value into a
    /// temporary (an owned reference) and clears the storage.
    fn take_owned(&mut self, x: &Expr) -> Option<String> {
        // A stored property moved out of a noncopyable struct (partial
        // consumption): the instance no longer holds it.
        if let ExprKind::Member(base, _, _) = &x.kind
            && matches!(base.ty, Type::Class(id) if self.checked.structs[id.0 as usize].noncopyable)
        {
            if !self.managed(x.ty) {
                return None;
            }
            let c = self.expr(x);
            let t = self.fresh();
            self.line(&format!("{} {t} = {c}; memset(&{c}, 0, sizeof {c});", c_type(x.ty)));
            return Some(t);
        }
        let c = match &x.kind {
            ExprKind::Name(n) if self.checked.boxed.contains(n) => format!("(*{})", mangle("p_", n)),
            ExprKind::Name(n) if !self.checked.inout_vars.contains(n) => var(n),
            ExprKind::SelfRef if !self.in_mutating => "v_self".to_string(),
            _ => return None,
        };
        // The local that owns it: the box of a captured variable.
        let owner = match &x.kind {
            ExprKind::Name(n) if self.checked.boxed.contains(n) => mangle("bx_", n),
            _ => c.clone(),
        };
        if !self.managed(x.ty) || !self.scopes.iter().any(|s| s.locals.iter().any(|(l, _)| *l == owner)) {
            return None;
        }
        let t = self.fresh();
        self.line(&format!("{} {t} = {c}; memset(&{c}, 0, sizeof {c});", c_type(x.ty)));
        Some(t)
    }

    /// `self = value` in a noncopyable struct: swaps the stored properties
    /// of `self`'s object and the value's, then destroys the value, which
    /// now holds the old ones.
    fn swap_contents(&mut self, args: &[Arg]) -> String {
        let Type::Class(id) = args[0].value.ty else { unreachable!("noncopyable struct") };
        let obj = self.expr(&args[0].value);
        let obj = self.hoist(args[0].value.ty, obj);
        let v = self.owned_arg(&args[1].value);
        let v = self.hoist(args[1].value.ty, v);
        let checked: &'a Checked = self.checked;
        for f in &checked.structs[id.0 as usize].fields {
            let (n, t) = (field(&f.name), self.fresh());
            self.line(&format!("{{ {} {t} = {obj}->{n}; {obj}->{n} = {v}->{n}; {v}->{n} = {t}; }}", c_type(f.ty)));
        }
        self.line(&format!("ts_release({v});"));
        "0".into()
    }

    /// An owned (+1) reference to `e`, for a parameter the callee owns.
    fn owned_arg(&mut self, e: &Expr) -> String {
        if let ExprKind::Consume(x) = &e.kind
            && let Some(t) = self.take_owned(x)
        {
            return t;
        }
        let v = self.expr(e);
        if matches!(e.kind, ExprKind::Call { .. }) {
            // A temporary: take it back from the autorelease pool.
            return match e.ty {
                t if is_ref(t) => format!("(({})ts_take({v}))", c_type(t)),
                t if self.managed(t) => format!("ts_take_{}({v})", c_type(t)),
                _ => v,
            };
        }
        self.retain_e(e.ty, &v)
    }

    fn call(&mut self, e: &Expr, callee: &Callee, args: &[Arg], target: &CallTarget) -> String {
        let throws = match target {
            CallTarget::Func(sym) | CallTarget::Method { symbol: sym, .. } | CallTarget::Super(sym) => {
                self.checked.funcs.get(sym).is_some_and(|s| s.throws.is_some())
            }
            CallTarget::Closure => matches!(callee, Callee::Value(f) if f.ty.func_throws()),
            CallTarget::Witness(_) => crate::sema::witness_throws(&self.checked.existentials, e).is_some(),
            _ => false,
        };
        let outer = std::mem::take(&mut self.accesses);
        let mut s = self.call_inner(e, callee, args, target);
        self.accesses = outer;
        let begun = std::mem::take(&mut self.accesses_begun);
        if begun > 0 {
            if e.ty == Type::Void {
                self.line(&format!("{s};"));
                s = "((void)0)".to_string();
            }
            for _ in 0..begun {
                self.line("ts_access_end();");
            }
        }
        if !throws {
            return s;
        }
        let s = if e.ty == Type::Void {
            self.line(&format!("{s};"));
            "((void)0)".to_string()
        } else {
            s
        };
        self.line("if (ts_error.box) {");
        self.indent += 1;
        self.raise();
        self.indent -= 1;
        self.line("}");
        s
    }

    /// An access that the program checks for overlaps with others: at once,
    /// or, for one that lasts for a call, when `begin_accesses` starts it.
    /// Returns the storage or the object.
    fn access(&mut self, x: &Expr, a: &Access) -> String {
        let v = self.expr(x);
        let (v, id) = match a.field {
            Some(i) => {
                let v = if v.starts_with("v_") || v.starts_with("t_") { v } else { self.hoist(x.ty, v) };
                (v.clone(), format!("(int64_t)(intptr_t){v} + {i}"))
            }
            None => (v.clone(), format!("(int64_t)(intptr_t)&{v}")),
        };
        if let Some(hold) = &a.hold {
            let msg = c_string(&overlap_message(&a.name));
            self.line(&format!("if (!({} = ts_access_hold({id}, {}))) ts_fatal({msg});", var(hold), a.write));
        } else if a.long {
            self.accesses.push((id, a.write, a.name.clone()));
        } else {
            let msg = c_string(&overlap_message(&a.name));
            self.line(&format!("if (!ts_access_ok({id}, {})) ts_fatal({msg});", a.write));
        }
        v
    }

    /// Notes the accesses that last for the call about to be made; `call`
    /// ends them after it.
    fn begin_accesses(&mut self) {
        for (id, write, name) in std::mem::take(&mut self.accesses) {
            let (r, msg) = (self.fresh(), c_string(&overlap_message(&name)));
            self.line(&format!("ts_access {r}; if (!ts_access_begin(&{r}, {id}, {write})) ts_fatal({msg});"));
            self.accesses_begun += 1;
        }
    }

    /// Leaves for the innermost error handler: the enclosing `do`'s catch
    /// clauses, the caller (from a throwing function), or a trap.
    fn raise(&mut self) {
        if let Some((label, idx)) = self.handlers.last().cloned() {
            self.cleanup_error(idx);
            self.line(&format!("goto {label};"));
        } else if let Some(t) = self.throws_ret {
            let fidx = self.scope_index(|k| matches!(k, ScopeKind::Function));
            self.cleanup_error(fidx);
            // An initializer that fails lets go of the properties it has set.
            if self.in_init
                && self.init_ret == "self_storage"
                && let Some(r) = self.release_s(t, "self_storage")
            {
                self.line(&r);
            }
            if t == Type::Void {
                self.line("return;");
            } else {
                self.line(&format!("return ({}){{ 0 }};", c_type(t)));
            }
        } else {
            self.line("ts_fatal(\"Error raised at top level\");");
        }
    }

    /// `cleanup_from` with an error on its way. What `defer` blocks throw and
    /// catch meanwhile is theirs.
    fn cleanup_error(&mut self, idx: usize) {
        if self.scopes[idx..].iter().all(|s| s.defers.is_empty()) {
            return self.cleanup_from(idx);
        }
        let e = self.fresh();
        self.line(&format!("ts_any {e} = ts_error;"));
        self.line("ts_error = (ts_any){ 0 };");
        self.cleanup_from(idx);
        self.line(&format!("ts_error = {e};"));
    }

    fn do_catch(&mut self, body: &Block, catches: &[CatchClause], error_var: &str) {
        let n = self.fresh();
        let (handler, end) = (format!("{n}_catch"), format!("{n}_end"));
        let top = std::mem::replace(&mut self.top_level, false);
        self.line("{");
        self.indent += 1;
        self.push_scope(ScopeKind::Block);
        self.handlers.push((handler.clone(), self.scopes.len() - 1));
        self.stmts(&body.stmts);
        self.handlers.pop();
        self.pop_scope(true);
        self.indent -= 1;
        self.line("}");
        self.line(&format!("goto {end};"));
        self.line(&format!("{handler}: ;"));
        self.line("{");
        self.indent += 1;
        self.push_scope(ScopeKind::Block);
        let hidx = self.scopes.len() - 1;
        let ev = var(error_var);
        self.line(&format!("ts_any {ev} = ts_error;"));
        self.line("ts_error = (ts_any){ 0 };");
        if let Some(sc) = self.scopes.last_mut() {
            sc.locals.push((ev.clone(), Type::existential(vec!["Error".to_string()])));
        }
        for c in catches {
            let (acc, ty, mut cond) = match &c.cast {
                Some(cast) => {
                    let v = self.expr(cast);
                    let t = self.hoist(cast.ty, v);
                    (format!("{t}.val"), cast.ty.optional_inner().expect("optional cast"), opt_has(cast.ty, &t))
                }
                None => (ev.clone(), Type::existential(vec!["Error".to_string()]), "1".to_string()),
            };
            if let Some(p) = &c.pattern {
                let pc = self.pattern_cond(p, &acc, ty);
                if pc != "1" {
                    cond = format!("{cond} && {pc}");
                }
            }
            self.line(&format!("if ({cond}) {{"));
            self.indent += 1;
            self.push_scope(ScopeKind::Block);
            let case_scope = self.scopes.len() - 1;
            if let Some(p) = &c.pattern {
                let mut binds = Vec::new();
                pattern_binds(p, &acc, self.checked, &self.boxes, &mut binds);
                for (name, ty, mutable, access) in binds {
                    self.bind(ty, &name, mutable, &access);
                }
            }
            let guarded = if let Some(g) = &c.guard {
                let gv = self.expr(g);
                self.line(&format!("if ({gv}) {{"));
                self.indent += 1;
                self.push_scope(ScopeKind::Block);
                true
            } else {
                false
            };
            self.stmts(&c.body.stmts);
            self.cleanup_from(hidx);
            self.line(&format!("goto {end};"));
            if guarded {
                self.pop_scope(false);
                self.indent -= 1;
                self.line("}");
                self.cleanup_from(case_scope);
            }
            self.pop_scope(false);
            self.indent -= 1;
            self.line("}");
        }
        self.line("ts_fatal(\"unreachable: catch is exhaustive\");");
        self.scopes.pop();
        self.indent -= 1;
        self.line("}");
        self.line(&format!("{end}: ;"));
        self.top_level = top;
    }

    fn call_inner(&mut self, e: &Expr, callee: &Callee, args: &[Arg], target: &CallTarget) -> String {
        let s = match target {
            CallTarget::Unresolved => unreachable!("unresolved call reached the backend"),
            CallTarget::Builtin(name) if name == "String.append" => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                let vals = self.args(args);
                let v = self.hoist(Type::String, vals[0].clone());
                let p = self.place(recv);
                self.line(&format!("ts_str_append(&{p}, {v});"));
                return "((void)0)".into();
            }
            CallTarget::Builtin(name) if name.starts_with("String.") => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                let r = self.expr(recv);
                let r = self.hoist(Type::String, r);
                let vals = self.args(args);
                let chars = Type::array(Type::Character);
                return match name.as_str() {
                    "String.contains" => {
                        self.need_unicode = true;
                        format!("ts_str_contains({r}, {})", vals[0])
                    }
                    "String.reversed" => {
                        self.need_unicode = true;
                        self.owned(chars, &format!("ts_str_reversed({r}, &{})", arr_desc(chars)))
                    }
                    "String.split" => {
                        self.need_unicode = true;
                        let at = Type::array(Type::String);
                        self.owned(at, &format!("ts_str_split({r}, {}, &{})", vals[0], arr_desc(at)))
                    }
                    "String.hasPrefix" => {
                        self.need_unicode = true;
                        format!("ts_str_has_prefix({r}, {})", vals[0])
                    }
                    "String.hasSuffix" => {
                        self.need_unicode = true;
                        format!("ts_str_has_suffix({r}, {})", vals[0])
                    }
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
            CallTarget::Builtin(name) if name.starts_with("Ptr.") => return self.pointer_call(e, name, callee, args),
            CallTarget::Builtin(name) if name.starts_with("Dict.") => return self.dict_call(e, name, callee, args),
            CallTarget::Builtin(name) if name.starts_with("Array.") => return self.array_call(e, name, callee, args),
            CallTarget::Builtin(name) => return self.builtin(e, name, args),
            CallTarget::Func(symbol) => {
                let owned = self.checked.funcs[symbol].owned.clone();
                let mut vals = self.args_owned(args, &owned);
                if self.checked.funcs[symbol].extern_c.is_some() {
                    // C function pointers: the functions themselves, which
                    // take C's arguments as they are.
                    for (v, a) in vals.iter_mut().zip(args) {
                        let mut x = &a.value;
                        while let ExprKind::Paren(inner) = &x.kind {
                            x = inner;
                        }
                        if let ExprKind::FuncRef(f) = &x.kind {
                            *v = format!("(void *){}", func(f));
                        }
                        if let ExprKind::Closure(c) = &x.kind {
                            // A closure that captures nothing, through a
                            // function without the environment parameter.
                            let name = mangle("c_", &c.symbol);
                            let ps: Vec<String> =
                                c.param_types.iter().enumerate().map(|(i, t)| format!("{} a{i}", c_type(*t))).collect();
                            let args: Vec<String> = (0..ps.len()).map(|i| format!(", a{i}")).collect();
                            let ret = if c.ret_type == Type::Void { "" } else { "return " };
                            let wrapper = format!(
                                "static {} {name}_c({}) {{\n    {ret}{name}(NULL{});\n}}\n",
                                c_type(c.ret_type),
                                if ps.is_empty() { "void".to_string() } else { ps.join(", ") },
                                args.concat()
                            );
                            if !self.closure_decls.contains(&wrapper) {
                                self.closure_decls.push_str(&wrapper);
                            }
                            *v = format!("(void *){name}_c");
                        }
                    }
                }
                let captures = &self.checked.funcs[symbol].captures;
                let passed = captures.iter().map(|cap| match cap {
                    Capture { name, .. } if name == "self" && self.in_mutating => "(*v_self)".to_string(),
                    Capture { name, .. } if name == "self" => "v_self".to_string(),
                    Capture { name, boxed: true, .. } => format!("(ts_obj *){}", mangle("bx_", name)),
                    Capture { name, .. } => var(name),
                });
                let vals: Vec<String> = passed.chain(vals).collect();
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
                let mut vals = self.args(args);
                let case = &self.checked.structs[id.0 as usize].cases[*idx];
                if let (Some(boxed), Some(elem)) = (case.boxed, case.box_elem()) {
                    // An `indirect` case: the payload goes in a new box.
                    let item = if vals.len() == 1 {
                        vals[0].clone()
                    } else {
                        format!("(({}){{ {} }})", c_type(elem), vals.join(", "))
                    };
                    let item = self.hoist(elem, item);
                    let a = self.fresh();
                    self.line(&format!("{} {a} = ts_autorelease(ts_arr_new(&{}, 1));", c_type(boxed), arr_desc(boxed)));
                    let item = self.retain_e(elem, &item);
                    self.line(&format!("(({} *){a}->items)[0] = {item};", c_type(elem)));
                    self.line(&format!("{a}->count = 1;"));
                    vals = vec![a];
                }
                format!(
                    "(({}){{ .tag = {idx}, .u.{} = {{ {} }} }})",
                    struct_c_name(*id),
                    case_field(&case.name),
                    vals.join(", ")
                )
            }
            CallTarget::Witness(slot) => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                let Type::Existential(tid) = recv.ty else { unreachable!() };
                let r = self.expr(recv);
                let r = self.hoist(recv.ty, r);
                let mut vals = vec![format!("{r}.box")];
                vals.extend(self.args(args));
                format!("((const TW_{} *){r}.wt)->m{slot}({})", tid.0, vals.join(", "))
            }
            CallTarget::Closure => {
                let Callee::Value(f) = callee else { unreachable!() };
                let fv = self.expr(f);
                let fv = self.hoist(f.ty, fv);
                let vals = self.args(args);
                fn_call(f.ty, &fv, &vals)
            }
            CallTarget::Super(symbol) => {
                // A direct (not dynamically dispatched) call on `self`.
                let sig = &self.checked.funcs[symbol];
                let owner = struct_c_name(sig.owner.unwrap().0);
                let me = if self.in_mutating { "(*v_self)" } else { "v_self" };
                let mut all = vec![format!("({owner}){me}")];
                let owned = sig.owned.clone();
                all.extend(self.args_owned(args, &owned));
                if sig.kind == FuncKind::Init {
                    format!("(void){}_u2E_new({})", func(symbol), all.join(", "))
                } else {
                    format!("{}({})", func(symbol), all.join(", "))
                }
            }
            CallTarget::Method { symbol, mutating } => {
                let Callee::Method(recv, _, _) = callee else { unreachable!() };
                // A class method may be overridden: call its dispatcher, with
                // the receiver viewed as the class that declares the method.
                let (fname, cast) = match self.checked.funcs[symbol].owner {
                    Some((o, _)) if self.checked.structs[o.0 as usize].is_class => {
                        let name = if self.checked.overrides.contains_key(symbol) {
                            format!("d_{}", func(symbol))
                        } else {
                            func(symbol)
                        };
                        let cast =
                            if recv.ty == Type::Class(o) { String::new() } else { format!("({})", struct_c_name(o)) };
                        (name, cast)
                    }
                    _ => (func(symbol), String::new()),
                };
                if *mutating {
                    // Arguments first, then the in-place access to the receiver.
                    let vals = self.args(args);
                    let r = self.place(recv);
                    let cast = if cast.is_empty() { cast } else { format!("{}*)", &cast[..cast.len() - 1]) };
                    let mut all = vec![format!("{cast}&{r}")];
                    all.extend(vals);
                    let s = format!("{fname}({})", all.join(", "));
                    self.begin_accesses();
                    return if e.ty == Type::Void {
                        s
                    } else {
                        let s = self.autorelease_e(e.ty, &s);
                        self.hoist(e.ty, s)
                    };
                }
                let sig = &self.checked.funcs[symbol];
                let (consuming, owned) = (sig.consuming_self, sig.owned.clone());
                let r = if consuming { self.owned_arg(recv) } else { self.expr(recv) };
                let r = if contains_call(recv) && contains_call_any(args) { self.hoist(recv.ty, r) } else { r };
                let rest = self.args_owned(args, &owned);
                let mut vals = vec![format!("{cast}{r}")];
                vals.extend(rest);
                format!("{fname}({})", vals.join(", "))
            }
        };
        self.begin_accesses();
        if e.ty == Type::Void {
            s
        } else if matches!(
            target,
            CallTarget::Func(_)
                | CallTarget::Method { .. }
                | CallTarget::Super(_)
                | CallTarget::Closure
                | CallTarget::Witness(_)
        ) {
            // Functions return owned (+1) values; the pool takes them over.
            let s = self.autorelease_e(e.ty, &s);
            self.hoist(e.ty, s)
        } else {
            // Constructions just assemble borrowed parts.
            self.hoist(e.ty, s)
        }
    }

    /// An lvalue for `e`, for assignment or in-place mutation. Array elements
    /// are made unique first (copy-on-write).
    fn place(&mut self, e: &Expr) -> String {
        match &e.kind {
            ExprKind::Subscript(base, index) if base.ty.pointer_info().is_some() => {
                let b = self.expr(base);
                let b = if contains_call(index) { self.hoist(base.ty, b) } else { b };
                let i = self.expr(index);
                format!("{b}[{i}]")
            }
            ExprKind::Subscript(base, index) => {
                let i = self.expr(index);
                let i = if contains_call(base) { self.hoist(Type::Int, i) } else { i };
                let b = self.place(base);
                let p = self.fresh();
                self.line(&format!("{} *{p} = ts_arr_mut(&{b}, &{}, {i});", c_type(e.ty), arr_desc(base.ty)));
                format!("(*{p})")
            }
            ExprKind::DictDefault(base, index, dflt) => {
                let kv = self.expr(index);
                let k = self.hoist(index.ty, kv);
                let dv = self.expr(dflt);
                let d = self.hoist(e.ty, dv);
                let b = self.place(base);
                let p = self.fresh();
                self.line(&format!("{} *{p} = ts_dict_slot(&{b}, &{}, &{k}, &{d});", c_type(e.ty), dict_desc(base.ty)));
                format!("(*{p})")
            }
            ExprKind::Member(base, _, _) if base.ty.pointer_info().is_some() => {
                let b = self.expr(base);
                format!("(*{b})")
            }
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Struct(_)) => {
                format!("{}.{}", self.place(base), field(name))
            }
            ExprKind::Member(base, name, _) if matches!(base.ty, Type::Class(_)) => {
                let b = self.expr(base);
                let b = if b.starts_with("v_") || b.starts_with("t_") { b } else { self.hoist(base.ty, b) };
                format!("{b}->{}", field(name))
            }
            ExprKind::TupleField(base, i) => format!("{}.p{i}", self.place(base)),
            ExprKind::Paren(inner) => self.place(inner),
            ExprKind::Access(x, a) => self.access(x, a),
            ExprKind::ForceUnwrap(x) | ExprKind::BindOptional(x) => {
                let absent = match &e.kind {
                    ExprKind::ForceUnwrap(_) => format!("ts_fatal(\"{NIL_MSG}\")"),
                    _ => format!("goto {}", self.opt_labels.last().expect("optional chain label")),
                };
                if let ExprKind::Subscript(base, index) = &x.without_parens().kind
                    && base.ty.dict_types().is_some()
                {
                    let kv = self.expr(index);
                    let k = self.hoist(index.ty, kv);
                    let b = self.place(base);
                    self.line(&format!("if (!ts_dict_get({b}, &{k})) {absent};"));
                    let p = self.fresh();
                    self.line(&format!(
                        "{} *{p} = ts_dict_slot(&{b}, &{}, &{k}, NULL);",
                        c_type(e.ty),
                        dict_desc(base.ty)
                    ));
                    return format!("(*{p})");
                }
                let p = self.place(x);
                self.line(&format!("if (!{}) {absent};", opt_has(x.ty, &p)));
                format!("{p}.val")
            }
            _ => self.expr(e),
        }
    }

    /// Hands a newly created (+1) value to the pool and names it.
    fn owned(&mut self, t: Type, v: &str) -> String {
        let v = self.autorelease_e(t, v);
        self.hoist(t, v)
    }

    /// Pointer operations: `allocate`, conversions and the methods.
    fn pointer_call(&mut self, e: &Expr, name: &str, callee: &Callee, args: &[Arg]) -> String {
        let Callee::Method(recv, ..) = callee else {
            let vals = self.args(args);
            if name == "Ptr.bits" {
                return format!("(({})(uintptr_t)({}))", c_type(e.ty), vals[0]);
            }
            if name == "Ptr.fromBits" {
                return format!("((void *)(uintptr_t)({}))", vals[0]);
            }
            if name == "Ptr.toRaw" {
                return format!("((void *)({}))", vals[0]);
            }
            let pt = c_type(e.ty.pointer_info().unwrap().0);
            return match name {
                "Ptr.allocate" => {
                    let p = self.fresh();
                    self.line(&format!("{pt} *{p} = ts_ptr_alloc({}, sizeof({pt}));", vals[0]));
                    p
                }
                _ => format!("(({pt} *){})", vals[0]),
            };
        };
        if matches!(recv.kind, ExprKind::TypeExpr(_)) {
            // `UnsafeMutablePointer<T>.allocate(capacity:)`
            let vals = self.args(args);
            let pt = c_type(e.ty.pointer_info().unwrap().0);
            let p = self.fresh();
            self.line(&format!("{pt} *{p} = ts_ptr_alloc({}, sizeof({pt}));", vals[0]));
            return p;
        }
        let r = self.expr(recv);
        let r = self.hoist(recv.ty, r);
        let vals = self.args(args);
        match name {
            "Ptr.deallocate" => {
                self.line(&format!("free((void *){r});"));
                "((void)0)".into()
            }
            "Ptr.advanced" => format!("({r} + {})", vals[0]),
            "Ptr.fromRaw" => format!("(({} *){r})", c_type(e.ty.pointer_info().unwrap().0)),
            "Ptr.initializeTo" => {
                self.line(&format!("*{r} = {};", vals[0]));
                "((void)0)".into()
            }
            _ => {
                // initialize(repeating:count:)
                let (v, n) = (vals[0].clone(), vals[1].clone());
                self.line(&format!(
                    "{{ int64_t n_ = {n}; if (n_ < 0) ts_fatal(\"UnsafeMutablePointer.initialize(repeating:count:): negative count\"); for (int64_t i_ = 0; i_ < n_; i_++) {r}[i_] = {v}; }}"
                ));
                "((void)0)".into()
            }
        }
    }

    /// Built-in array initializers and methods.
    fn array_call(&mut self, e: &Expr, name: &str, callee: &Callee, args: &[Arg]) -> String {
        let Callee::Method(recv, ..) = callee else {
            let td = arr_desc(e.ty);
            return match name {
                "Array.empty" => format!("(({})NULL)", c_type(e.ty)),
                "Array.from" if args[0].value.ty == Type::String => {
                    self.need_unicode = true;
                    let vals = self.args(args);
                    self.owned(e.ty, &format!("ts_str_chars({}, &{td})", vals[0]))
                }
                "Array.from" => self.args(args)[0].clone(),
                _ => {
                    let et = e.ty.array_elem().unwrap();
                    let vals = self.args(args);
                    let x = self.hoist(et, vals[0].clone());
                    self.owned(e.ty, &format!("ts_arr_repeat(&{td}, &{x}, {})", vals[1]))
                }
            };
        };
        let at = recv.ty;
        let et = at.array_elem().unwrap();
        let (ta, td, ct) = (c_type(at), arr_desc(at), c_type(et));
        if is_mutating_array_op(name) {
            let vals = self.args(args);
            let p = self.place(recv);
            self.begin_accesses();
            let taken = |what: &str| format!("\"Can't remove {what} element from an empty collection\"");
            match name {
                "Array.append" | "Array.insert" => {
                    let x = self.fresh();
                    let call = match name {
                        "Array.append" => format!("ts_arr_append(&{p}, &{td}, &{x})"),
                        _ => format!("ts_arr_insert(&{p}, &{td}, &{x}, {})", vals[1]),
                    };
                    self.line(&format!("{{ {ct} {x} = {}; {call}; }}", vals[0]));
                }
                "Array.appendContentsOf" => self.line(&format!("ts_arr_append_all(&{p}, &{td}, {});", vals[0])),
                "Array.remove" | "Array.removeFirst" | "Array.removeLast" => {
                    let (idx, empty) = match name {
                        "Array.remove" => (vals[0].clone(), "NULL".to_string()),
                        "Array.removeFirst" => ("0".to_string(), taken("first")),
                        _ => (format!("ts_arr_count({p}) - 1"), taken("last")),
                    };
                    let r = self.fresh();
                    self.line(&format!("{ct} {r}; ts_arr_remove(&{p}, &{td}, {idx}, &{r}, {empty});"));
                    return self.owned(et, &r);
                }
                "Array.popLast" => {
                    let (r, ot) = (self.fresh(), c_type(e.ty));
                    self.line(&format!(
                        "{ot} {r} = {{ 0 }}; if (ts_arr_count({p})) {{ ts_arr_remove(&{p}, &{td}, ts_arr_count({p}) - 1, &{r}.val, NULL); {} }}",
                        opt_set_has(e.ty, &r)
                    ));
                    return self.owned(e.ty, &r);
                }
                "Array.removeAll" => self.line(&format!("ts_arr_clear(&{p});")),
                "Array.sort" => self.line(&format!("ts_arr_sort(&{p}, &{td}, ts_cmp_{ta});")),
                "Array.reserve" => self.line(&format!("ts_arr_reserve(&{p}, &{td}, {});", vals[0])),
                "Array.swapAt" => self.line(&format!("ts_arr_swap(&{p}, &{td}, {}, {});", vals[0], vals[1])),
                "Array.sortBy" => {
                    let f = self.hoist(args[0].value.ty, vals[0].clone());
                    let less = self.less_helper(at, args[0].value.ty);
                    self.line(&format!("ts_arr_sort_ctx(&{p}, &{td}, {less}, &{f});"));
                }
                "Array.removeAllWhere" => {
                    let ft = args[0].value.ty;
                    let f = self.hoist(ft, vals[0].clone());
                    let (old, keep, i) = (self.fresh(), self.fresh(), self.fresh());
                    self.line(&format!("{ta} {old} = ts_retain({p});"));
                    self.line(&format!("{ta} {keep} = NULL;"));
                    let x = format!("(({ct} *){old}->items)[{i}]");
                    let test = fn_call(ft, &f, std::slice::from_ref(&x));
                    self.line(&format!(
                        "for (int64_t {i} = 0; {i} < ts_arr_count({old}); {i}++) if (!{test}) ts_arr_append(&{keep}, &{td}, &{x});"
                    ));
                    let p = self.place(recv);
                    self.accesses.clear(); // the same access as before
                    self.line(&format!("ts_release({p}); {p} = {keep}; ts_release({old});"));
                }
                other => unreachable!("unknown array method {other}"),
            }
            return "((void)0)".into();
        }
        let r = self.expr(recv);
        let r = self.hoist(at, r);
        let vals = self.args(args);
        if let Some(f) = args.last().filter(|a| matches!(a.value.ty, Type::Func(_))) {
            let ft = f.value.ty;
            let fv = self.hoist(ft, vals.last().unwrap().clone());
            return self.array_closure_call(e, name, at, r, ft, &fv, &vals);
        }
        match name {
            "Array.contains" | "Array.firstIndex" => {
                let x = self.hoist(et, vals[0].clone());
                let k = self.fresh();
                self.line(&format!("const int64_t {k} = ts_arr_index_of({r}, &{x}, ts_elemeq_{ta});"));
                if name == "Array.contains" {
                    format!("({k} >= 0)")
                } else {
                    format!("(({}){{ .has = {k} >= 0, .val = {k} }})", c_type(e.ty))
                }
            }
            "Array.min" | "Array.max" => {
                let k = self.fresh();
                let sign = if name == "Array.min" { 1 } else { -1 };
                self.line(&format!("const int64_t {k} = ts_arr_extreme({r}, ts_cmp_{ta}, {sign});"));
                let ot = c_type(e.ty);
                format!("({k} >= 0 ? {} : ({ot}){{ 0 }})", opt_some(e.ty, &format!("*({ct} *)ts_arr_at({r}, {k})")))
            }
            "Array.reversed" => self.owned(at, &format!("ts_arr_reversed(&{td}, {r})")),
            "Array.sorted" => self.owned(at, &format!("ts_arr_sorted(&{td}, {r}, ts_cmp_{ta})")),
            "Array.joined" => {
                let sep = match vals.first() {
                    Some(v) => v.clone(),
                    None => self.str_lit(""),
                };
                self.owned(Type::String, &format!("ts_arr_join({r}, {sep})"))
            }
            "Array.enumerated" => {
                let rt = e.ty;
                let pt = rt.array_elem().unwrap();
                let (res, n, i) = (self.fresh(), self.fresh(), self.fresh());
                self.line(&format!("const int64_t {n} = ts_arr_count({r});"));
                self.line(&format!("{} {res} = ts_autorelease(ts_arr_new(&{}, {n}));", c_type(rt), arr_desc(rt)));
                let item = self.retain_e(et, &format!("(({ct} *){r}->items)[{i}]"));
                self.line(&format!(
                    "for (int64_t {i} = 0; {i} < {n}; {i}++) (({pt} *){res}->items)[{i}] = ({pt}){{ {i}, {item} }};",
                    pt = c_type(pt)
                ));
                self.line(&format!("{res}->count = {n};"));
                res
            }
            other => unreachable!("unknown array method {other}"),
        }
    }

    /// `map`, `filter`, `reduce` and the other array methods that call a
    /// closure `f` for each element of `r` (a borrowed array).
    #[allow(clippy::too_many_arguments)]
    fn array_closure_call(
        &mut self,
        e: &Expr,
        name: &str,
        at: Type,
        r: String,
        ft: Type,
        f: &str,
        vals: &[String],
    ) -> String {
        let (ta, td, ct) = (c_type(at), arr_desc(at), c_type(at.array_elem().unwrap()));
        if name == "Array.sortedBy" {
            let less = self.less_helper(at, ft);
            let res = self.fresh();
            self.line(&format!("{ta} {res} = ts_retain({r});"));
            self.line(&format!("ts_arr_sort_ctx(&{res}, &{td}, {less}, &{f});"));
            return self.owned(at, &res);
        }
        // The loop keeps the array alive even if the closure replaces it.
        let (a, i) = (self.fresh(), self.fresh());
        self.line(&format!("{ta} {a} = ts_retain({r});"));
        let x = format!("(({ct} *){a}->items)[{i}]");
        let head = format!("for (int64_t {i} = 0; {i} < ts_arr_count({a}); {i}++)");
        let call = fn_call(ft, f, std::slice::from_ref(&x));
        let rt = e.ty;
        let res = self.fresh();
        match name {
            "Array.map" | "Array.compactMap" => {
                let (_, fr) = ft.func_parts().unwrap();
                let y = self.fresh();
                self.line(&format!("{} {res} = NULL;", c_type(rt)));
                let rd = arr_desc(rt);
                let rel = self.release_s(fr, &y).unwrap_or_default();
                let add = if name == "Array.map" {
                    format!("ts_arr_append(&{res}, &{rd}, &{y});")
                } else {
                    format!("if ({}) ts_arr_append(&{res}, &{rd}, &{y}.val);", opt_has(fr, &y))
                };
                let get = match fr {
                    Type::Void => format!("{call}; {} {y} = {{ 0 }};", c_type(Type::unit())),
                    _ => format!("{} {y} = {call};", c_type(fr)),
                };
                self.line(&format!("{head} {{ {get} {add} {rel} }}"));
                self.line(&format!("ts_release({a});"));
                self.owned(rt, &res)
            }
            "Array.filter" => {
                self.line(&format!("{ta} {res} = NULL;"));
                self.line(&format!("{head} if ({call}) ts_arr_append(&{res}, &{td}, &{x});"));
                self.line(&format!("ts_release({a});"));
                self.owned(rt, &res)
            }
            "Array.forEach" => {
                self.line(&format!("{head} {call};"));
                self.line(&format!("ts_release({a});"));
                "((void)0)".into()
            }
            "Array.reduce" => {
                let acc = self.retain_e(rt, &vals[0]);
                self.line(&format!("{} {res} = {acc};", c_type(rt)));
                let call = fn_call(ft, f, &[res.clone(), x.clone()]);
                let n = self.fresh();
                let rel = self.release_s(rt, &res).unwrap_or_default();
                let step = match rt == Type::unit() {
                    true => format!("{call};"),
                    false => format!("{} {n} = {call}; {rel} {res} = {n};", c_type(rt)),
                };
                self.line(&format!("{head} {{ {step} }}"));
                self.line(&format!("ts_release({a});"));
                self.owned(rt, &res)
            }
            _ => {
                // Searches: stop at the first element where the predicate is
                // true (false for `allSatisfy`).
                let k = self.fresh();
                let test = if name == "Array.allSatisfy" { format!("!{call}") } else { call };
                self.line(&format!("int64_t {k} = -1;"));
                self.line(&format!("{head} if ({test}) {{ {k} = {i}; break; }}"));
                let v = match name {
                    "Array.allSatisfy" => format!("({k} < 0)"),
                    "Array.containsWhere" => format!("({k} >= 0)"),
                    "Array.firstIndexWhere" => format!("(({}){{ .has = {k} >= 0, .val = {k} }})", c_type(rt)),
                    _ => {
                        let o = c_type(rt);
                        let item = format!("(({ct} *){a}->items)[{k}]");
                        let item = self.retain_e(at.array_elem().unwrap(), &item);
                        let v = self.fresh();
                        self.line(&format!("{o} {v} = {k} >= 0 ? {} : ({o}){{ 0 }};", opt_some(rt, &item)));
                        self.line(&format!("ts_release({a});"));
                        return self.owned(rt, &v);
                    }
                };
                let out = self.hoist(rt, v);
                self.line(&format!("ts_release({a});"));
                out
            }
        }
    }

    /// A comparison function for sorting arrays of type `at` with the
    /// `areInIncreasingOrder` closure (of type `ft`) passed as context.
    fn less_helper(&mut self, at: Type, ft: Type) -> String {
        let name = format!("ts_less_{}", c_type(at));
        if self.done_helpers.insert(name.clone()) {
            let ct = c_type(at.array_elem().unwrap());
            let call = fn_call(ft, "(*f)", &[format!("*(const {ct} *)a"), format!("*(const {ct} *)b")]);
            writeln!(
                self.closure_decls,
                "static int {name}(void *ctx, const void *a, const void *b) {{\n    const ts_fn *f = ctx;\n    return {call} ? -1 : 0;\n}}\n"
            )
            .unwrap();
        }
        name
    }

    /// Built-in dictionary initializers and methods.
    fn dict_call(&mut self, e: &Expr, name: &str, callee: &Callee, args: &[Arg]) -> String {
        let Callee::Method(recv, ..) = callee else {
            return format!("(({})NULL)", c_type(e.ty));
        };
        let td = dict_desc(recv.ty);
        let vals = self.args(args);
        let p = self.place(recv);
        match name {
            "Dict.removeAll" => {
                self.line(&format!("ts_dict_clear(&{p});"));
                "((void)0)".into()
            }
            "Dict.removeValue" => {
                let k = self.hoist(args[0].value.ty, vals[0].clone());
                let r = self.fresh();
                self.line(&format!("{} {r} = {{ 0 }};", c_type(e.ty)));
                if nullable(e.ty) {
                    self.line(&format!("ts_dict_remove(&{p}, &{td}, &{k}, &{r}.val);"));
                } else {
                    self.line(&format!("{r}.has = ts_dict_remove(&{p}, &{td}, &{k}, &{r}.val);"));
                }
                self.owned(e.ty, &r)
            }
            _ => {
                let (_, vt) = recv.ty.dict_types().unwrap();
                let v = self.hoist(vt, vals[0].clone());
                let k = self.hoist(args[1].value.ty, vals[1].clone());
                let (r, q) = (self.fresh(), self.fresh());
                self.line(&format!("{} {r} = {{ 0 }};", c_type(e.ty)));
                self.line(&format!("const void *{q} = ts_dict_get({p}, &{k});"));
                let old = self.retain_e(vt, &format!("*(const {} *){q}", c_type(vt)));
                self.line(&format!("if ({q}) {{ {} {r}.val = {old}; }}", opt_set_has(e.ty, &r)));
                self.line(&format!("ts_dict_set(&{p}, &{td}, &{k}, &{v});"));
                self.owned(e.ty, &r)
            }
        }
    }

    /// Emits the entry layout, runtime descriptor and print and equality
    /// functions of a dictionary type.
    fn dict_helpers(&mut self, t: Type) {
        let (kt, vt) = t.dict_types().unwrap();
        let (tm, td) = (c_type(t), dict_desc(t));
        let Type::Dict(id) = t else { unreachable!() };
        let te = format!("TE_{}", id.0);
        let (kc, vc) = (c_type(kt), c_type(vt));
        let mut out = String::new();
        writeln!(out, "typedef struct {te} {{ ts_dent d; {kc} k; {vc} v; }} {te};\n").unwrap();
        let hash = hash_c(kt, &format!("(*(const {kc} *)p)"));
        out.push_str(&hash_decl(kt));
        writeln!(out, "static uint64_t ts_khash_{tm}(const void *p) {{\n    return {hash};\n}}\n").unwrap();
        let eq = binary_c(BinOp::Eq, kt, kt, &format!("(*(const {kc} *)a)"), &format!("(*(const {kc} *)b)"));
        writeln!(out, "static bool ts_keq_{tm}(const void *a, const void *b) {{\n    return {eq};\n}}\n").unwrap();
        let mut fns = Vec::new();
        for (which, ty, c) in [("k", kt, &kc), ("v", vt, &vc)] {
            if !self.managed(ty) {
                fns.extend(["NULL".to_string(), "NULL".to_string()]);
                continue;
            }
            for op in ["retain", "release"] {
                let each = if is_ref(ty) { format!("ts_{op}(*({c} *)p);") } else { format!("ts_{op}_{c}(*({c} *)p);") };
                writeln!(out, "static void ts_{which}{op}_{tm}(void *p) {{ {each} }}").unwrap();
                fns.push(format!("ts_{which}{op}_{tm}"));
            }
        }
        writeln!(
            out,
            "static const ts_dict_type {td} = {{ sizeof({te}), offsetof({te}, k), sizeof({kc}), offsetof({te}, v), sizeof({vc}), ts_khash_{tm}, ts_keq_{tm}, {} }};\n",
            fns.join(", ")
        )
        .unwrap();
        let (pk, pv) = (print_call(kt, true, "e->k"), print_call(vt, true, "e->v"));
        writeln!(
            out,
            "static void ts_print_{tm}({tm} v, bool qualified) {{\n    (void)qualified;\n    if (!ts_dict_count(v)) {{ ts_print_cstr(\"[:]\"); return; }}\n    ts_putc('[');\n    bool first = true;\n    for (int64_t i = 0; i < v->used; i++) {{\n        const {te} *e = (const {te} *)TS_DENT(v, i);\n        if (!e->d.live) continue;\n        if (!first) ts_print_cstr(\", \");\n        first = false;\n        {pk};\n        ts_print_cstr(\": \");\n        {pv};\n    }}\n    ts_putc(']');\n}}\n"
        )
        .unwrap();
        if is_equatable(self.checked, vt) {
            let eq = binary_c(BinOp::Eq, vt, vt, &format!("(*(const {vc} *)a)"), &format!("(*(const {vc} *)b)"));
            writeln!(out, "static bool ts_veq_{tm}(const void *a, const void *b) {{\n    return {eq};\n}}\n").unwrap();
        }
        self.out.push_str(&out);
    }

    /// Emits the runtime descriptor and the print, equality and ordering
    /// functions of an array type.
    fn array_helpers(&mut self, t: Type) {
        let et = t.array_elem().unwrap();
        let (ta, td, ct) = (c_type(t), arr_desc(t), c_type(et));
        let mut out = String::new();
        let (retain, release) = if self.managed(et) {
            for op in ["retain", "release"] {
                let each = match et {
                    _ if is_ref(et) => format!("ts_{op}(e[i]);"),
                    _ => format!("ts_{op}_{ct}(e[i]);"),
                };
                writeln!(
                    out,
                    "static void ts_items_{op}_{ta}(void *p, int64_t n) {{\n    {ct} *e = p;\n    for (int64_t i = 0; i < n; i++) {each}\n}}\n"
                )
                .unwrap();
            }
            (format!("ts_items_retain_{ta}"), format!("ts_items_release_{ta}"))
        } else {
            ("NULL".to_string(), "NULL".to_string())
        };
        writeln!(out, "static const ts_arr_type {td} = {{ sizeof({ct}), {retain}, {release} }};\n").unwrap();
        let each = print_call(et, true, &format!("(({ct} *)v->items)[i]"));
        writeln!(
            out,
            "static void ts_print_{ta}({ta} v, bool qualified) {{\n    (void)qualified;\n    ts_putc('[');\n    for (int64_t i = 0; i < ts_arr_count(v); i++) {{\n        if (i) ts_print_cstr(\", \");\n        {each};\n    }}\n    ts_putc(']');\n}}\n"
        )
        .unwrap();
        if is_equatable(self.checked, et) {
            let eq = binary_c(BinOp::Eq, et, et, &format!("(*(const {ct} *)a)"), &format!("(*(const {ct} *)b)"));
            writeln!(out, "static bool ts_elemeq_{ta}(const void *a, const void *b) {{\n    return {eq};\n}}\n")
                .unwrap();
        }
        if is_comparable(et) {
            let cmp = if matches!(et, Type::String | Type::Character) {
                "ts_str_cmp(x, y)".to_string()
            } else if user_lt(et) {
                format!("(ts_oplt_{ct}(x, y) ? -1 : ts_oplt_{ct}(y, x))")
            } else {
                "(x < y ? -1 : x > y)".to_string()
            };
            writeln!(
                out,
                "static int ts_cmp_{ta}(const void *a, const void *b) {{\n    {ct} x = *(const {ct} *)a, y = *(const {ct} *)b;\n    return {cmp};\n}}\n"
            )
            .unwrap();
        }
        self.out.push_str(&out);
    }

    /// The prototypes of the functions that return the description and the
    /// `debugDescription` of a value (+1).
    fn description_proto(&self, id: StructId) -> String {
        let n = struct_c_name(id);
        let mut out = String::new();
        for (from, name) in
            [(&self.checked.descriptions, "description"), (&self.checked.debug_descriptions, "debugDescription")]
        {
            if from.contains_key(&id) {
                out.push_str(&format!("static ts_str ts_{name}_{n}({n} v);\n"));
            }
        }
        out
    }

    /// The start of a print function that prints the description instead.
    fn description_print(&self, id: StructId, module: &str) -> String {
        let n = struct_c_name(id);
        let print = |nested: bool| {
            let (name, _, shown) = self.checked.shown(id, nested)?;
            let get = format!("ts_str d_ = ts_{name}_{n}(v);");
            let print = match shown {
                Nested::Plain => "ts_print_str(d_);".to_string(),
                Nested::Type(t) => format!("ts_print_cstr({});", c_string(&qualified_name(self.checked, module, t))),
                Nested::Quoted => "ts_print_quoted(d_);".to_string(),
                Nested::Named(name) => {
                    format!("ts_print_cstr(\"{name}(\"); ts_print_str(d_); ts_print_cstr(\")\");")
                }
            };
            Some(format!("{{ {get} {print} ts_release(d_); return; }}"))
        };
        match (print(false), print(true)) {
            (Some(a), Some(b)) if a == b => format!("    {a}\n"),
            (Some(a), Some(b)) => format!("    if (qualified) {b}\n    {a}\n"),
            _ => String::new(),
        }
    }

    /// Emits the C definition of `t` (and everything it contains) once.
    fn ensure_type(&mut self, t: Type) {
        if let Some(et) = t.array_elem() {
            // Declared up front; only the element type must be defined.
            return self.ensure_elem(et);
        }
        if let Some((k, v)) = t.dict_types() {
            self.ensure_elem(k);
            return self.ensure_elem(v);
        }
        if self.ensuring > 0 && matches!(t, Type::Class(_)) {
            // Only pointed to, and its object may hold the type being defined.
            self.deferred.push(t);
            return;
        }
        self.ensuring += 1;
        self.ensure_value_type(t);
        self.ensuring -= 1;
        if self.ensuring == 0 {
            while let Some(d) = self.deferred.pop() {
                self.ensure_type(d);
            }
        }
    }

    /// A collection's element type: defined now, or after the type being
    /// defined.
    fn ensure_elem(&mut self, t: Type) {
        if self.ensuring == 0 {
            self.ensure_type(t);
        } else {
            self.deferred.push(t);
        }
    }

    fn ensure_value_type(&mut self, t: Type) {
        if !matches!(t, Type::Struct(_) | Type::Enum(_) | Type::Class(_) | Type::Optional(_) | Type::Tuple(_))
            || !self.emitted.insert(t)
        {
            return;
        }
        let deps: Vec<Type> = match t {
            // Other classes are only pointed to.
            Type::Class(id) => self.checked.structs[id.0 as usize]
                .fields
                .iter()
                .filter(|f| f.ownership == Ownership::Strong)
                .map(|f| f.ty)
                .collect(),
            Type::Struct(id) => self.checked.structs[id.0 as usize].fields.iter().map(|f| f.ty).collect(),
            Type::Enum(id) => self.checked.structs[id.0 as usize].cases.iter().flat_map(|c| c.stored()).collect(),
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
            Type::Class(id) => self.class_def(id),
            Type::Enum(id) => self.enum_def(id, &module),
            Type::Optional(_) => self.optional_def(t),
            Type::Tuple(_) => self.tuple_def(t),
            _ => unreachable!(),
        }
        self.arc_helpers(t);
        if let Type::Struct(id) | Type::Enum(id) | Type::Class(id) = t {
            let ct = c_type(t);
            let is_class = matches!(t, Type::Class(_));
            if user_eq(t) && !is_class {
                writeln!(self.out, "static bool ts_opeq_{ct}({ct} a, {ct} b);").unwrap();
            }
            if user_lt(t) && !is_class {
                writeln!(self.out, "static bool ts_oplt_{ct}({ct} a, {ct} b);").unwrap();
            }
            if self.checked.hashable.contains(&id) && !self.checked.hashers.iter().any(|(h, _)| *h == t) {
                let info = &self.checked.structs[id.0 as usize];
                info.fields.iter().for_each(|f| self.out.push_str(&hash_decl(f.ty)));
                let mut body = String::from("    uint64_t h = 0x9e3779b97f4a7c15ull;\n");
                for f in info.fields.iter().filter(|f| !f.name.starts_with(crate::parser::LAZY)) {
                    let hv = hash_c(f.ty, &format!("v.{}", field(&f.name)));
                    writeln!(body, "    h = ts_mix(h ^ {hv});").unwrap();
                }
                writeln!(self.out, "static uint64_t ts_hashv_{ct}({ct} v) {{\n{body}    return h;\n}}\n").unwrap();
            }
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
        out.push_str(&self.description_proto(id));
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        out.push_str(&self.description_print(id, module));
        let qname = qualified_name(self.checked, module, Type::Struct(id));
        writeln!(
            out,
            "    ts_print_cstr(qualified ? {} : {});",
            c_string(&format!("{qname}(")),
            c_string(&format!("{}(", unqualified(&info.name)))
        )
        .unwrap();
        for (i, f) in info.fields.iter().enumerate() {
            let sep = if i == 0 { "" } else { ", " };
            writeln!(out, "    ts_print_cstr({});", c_string(&format!("{sep}{}: ", f.name))).unwrap();
            writeln!(out, "    {};", print_call(f.ty, true, &format!("v.{}", field(&f.name)))).unwrap();
        }
        out.push_str("    ts_print_cstr(\")\");\n}\n\n");
        self.out.push_str(&out);
    }

    fn class_def(&mut self, id: StructId) {
        let info = &self.checked.structs[id.0 as usize];
        let name = struct_c_name(id);
        let mut out = String::new();
        writeln!(out, "struct {name}_obj {{\n    ts_obj h;\n    ts_wbox *wbox;\n    int64_t cid;").unwrap();
        for f in &info.fields {
            let ct = if f.ownership == Ownership::Weak { "ts_wbox *".to_string() } else { c_type(f.ty) + " " };
            writeln!(out, "    {ct}{};", field(&f.name)).unwrap();
        }
        out.push_str("};\n\n");
        // Swift prints an object as the module-qualified name of its class.
        out.push_str(&self.description_proto(id));
        let desc = self.description_print(id, &self.module);
        writeln!(
            out,
            "static void ts_print_{name}({name} v, bool qualified) {{\n    (void)qualified;\n{desc}    ts_print_cstr(ts_class_names[v->cid]);\n}}\n"
        )
        .unwrap();
        self.out.push_str(&out);
    }

    /// Stores `v` (borrowed) into a stored property of a class, honoring
    /// `weak` and `unowned`. `fresh` means the place holds nothing yet.
    fn assign_field(&mut self, f: &crate::sema::FieldInfo, place: &str, v: &str, fresh: bool) {
        match f.ownership {
            Ownership::Weak => {
                let t = self.hoist(f.ty, v.to_string());
                self.line(&format!("ts_weak_assign(&{place}, {t}.val);"));
            }
            Ownership::Unowned => self.line(&format!("{place} = {v};")),
            Ownership::Strong if fresh => {
                let r = self.retain_e(f.ty, v);
                self.line(&format!("{place} = {r};"));
            }
            Ownership::Strong => self.store(f.ty, place, v),
        }
    }

    fn optional_def(&mut self, t: Type) {
        let inner = t.optional_inner().unwrap();
        let name = c_type(t);
        let mut out = String::new();
        if nullable(t) {
            // One nullable pointer: NULL is nil.
            writeln!(out, "typedef struct {name} {{ {} val; }} {name};\n", c_type(inner)).unwrap();
        } else {
            writeln!(out, "typedef struct {name} {{ bool has; {} val; }} {name};\n", c_type(inner)).unwrap();
        }
        writeln!(out, "static void ts_print_{name}({name} v, bool qualified) {{").unwrap();
        out.push_str("    (void)qualified;\n");
        writeln!(out, "    if (!{}) {{ ts_print_cstr(\"nil\"); return; }}", opt_has(t, "v")).unwrap();
        out.push_str("    ts_print_cstr(\"Optional(\");\n");
        writeln!(out, "    {};", print_call(inner, true, "v.val")).unwrap();
        out.push_str("    ts_print_cstr(\")\");\n}\n\n");
        if is_equatable(self.checked, inner) {
            let eq = binary_c(BinOp::Eq, inner, inner, "a.val", "b.val");
            writeln!(
                out,
                "static inline bool ts_eq_{name}({name} a, {name} b) {{\n    return {ah} == {bh} && (!{ah} || {eq});\n}}\n",
                ah = opt_has(t, "a"),
                bh = opt_has(t, "b")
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
        if elems.is_empty() {
            out.push_str(" char _empty;");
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
                for (i, t) in c.stored().iter().enumerate() {
                    write!(out, " {} p{i};", c_type(*t)).unwrap();
                }
                writeln!(out, " }} {};", case_field(&c.name)).unwrap();
            }
            out.push_str("    } u;\n");
        }
        writeln!(out, "}} {name};\n").unwrap();
        out.push_str(&self.description_proto(id));
        let late = info.cases.iter().any(|c| c.boxed.is_some());
        let header = format!("static void ts_print_{name}({name} v, bool qualified)");
        if late {
            writeln!(out, "{header};").unwrap();
        }
        let before = out.len();
        writeln!(out, "{header} {{").unwrap();
        out.push_str(&self.description_print(id, module));
        let qname = qualified_name(self.checked, module, Type::Enum(id));
        writeln!(out, "    if (qualified) ts_print_cstr({});", c_string(&format!("{qname}."))).unwrap();
        out.push_str("    switch (v.tag) {\n");
        for (i, c) in info.cases.iter().enumerate() {
            writeln!(out, "    case {i}:").unwrap();
            writeln!(out, "        ts_print_cstr({});", c_string(&c.name)).unwrap();
            if !c.payload.is_empty() {
                let around = if c.has_parens() { ["(", ")"] } else { ["", ""] };
                writeln!(out, "        ts_print_cstr({});", c_string(around[0])).unwrap();
                for (k, (label, t)) in c.payload.iter().enumerate() {
                    let mut prefix = if k == 0 { String::new() } else { ", ".into() };
                    if let Some(l) = label {
                        prefix.push_str(&format!("{l}: "));
                    }
                    if !prefix.is_empty() {
                        writeln!(out, "        ts_print_cstr({});", c_string(&prefix)).unwrap();
                    }
                    let access = payload_access(c, "v", k);
                    writeln!(out, "        {};", print_call(*t, true, &access)).unwrap();
                }
                writeln!(out, "        ts_print_cstr({});", c_string(around[1])).unwrap();
            }
            out.push_str("        break;\n");
        }
        out.push_str("    }\n}\n\n");
        if late {
            self.late.push_str(&out[before..]);
            out.truncate(before);
        }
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
                pattern_binds(p, &sw, self.checked, &self.boxes, &mut binds);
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
            if guarded {
                // The body's locals and defers live inside the guard's `if`.
                self.push_scope(ScopeKind::Block);
            }
            self.breaks.push(Some(end.clone()));
            self.stmts(&case.body.stmts);
            self.breaks.pop();
            self.cleanup_from(case_scope);
            self.line(&format!("goto {end};"));
            if guarded {
                self.pop_scope(false);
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

    /// Whether the `any P` value `v` holds a `to`, and that.
    fn cast_parts(&mut self, v: &str, to: Type) -> (String, String) {
        let id = self.checked.member_owner(to).expect("a type that can be wrapped").0;
        // A class instance is its own box; values sit in a box type.
        if matches!(to, Type::Class(_)) {
            let test = format!("(((const ts_wt_head *){v}.wt)->is_class && ts_is_a({v}.box, {id}))");
            return (test, format!("(({}){v}.box)", c_type(to)));
        }
        let b = self.box_type(to);
        (format!("(((const ts_wt_head *){v}.wt)->tid == {id})"), format!("(({b} *){v}.box)->v"))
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
                let op = if *inclusive { BinOp::Le } else { BinOp::Lt };
                let mut tests = Vec::new();
                for (b, op) in [(lo, BinOp::Ge), (hi, op)] {
                    if !b.is_no_bound() {
                        let v = self.expr(b);
                        tests.push(binary_c(op, ty, ty, acc, &v));
                    }
                }
                format!("({})", tests.join(" && "))
            }
            PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
                let case = &self.checked.structs[id.0 as usize].cases[*idx];
                let mut conds = vec![format!("{acc}.tag == {idx}")];
                let case = case.clone();
                for (k, (_, sp)) in subpatterns.iter().enumerate() {
                    let c = self.pattern_cond(sp, &payload_access(&case, acc, k), case.payload[k].1);
                    if c != "1" {
                        conds.push(c);
                    }
                }
                format!("({})", conds.join(" && "))
            }
            PatternKind::EnumCase { resolved: None, .. } => unreachable!(),
            PatternKind::OptionalSome(sub) => {
                let c = self.pattern_cond(sub, &format!("{acc}.val"), ty.optional_inner().unwrap());
                let has = opt_has(ty, acc);
                if c == "1" { has } else { format!("({has} && {c})") }
            }
            PatternKind::Cast(sub, _, [_, to]) => {
                let (test, val) = match (ty, to) {
                    (Type::Class(_), Type::Class(id)) => {
                        (format!("ts_is_a({acc}, {})", id.0), format!("(({}){acc})", c_type(*to)))
                    }
                    _ => self.cast_parts(acc, *to),
                };
                let c = self.pattern_cond(sub, &val, *to);
                if c == "1" { test } else { format!("({test} && {c})") }
            }
            PatternKind::OptionalNone => format!("!{}", opt_has(ty, acc)),
            PatternKind::Tuple(elems) => {
                let mut conds = Vec::new();
                for (k, (sp, (_, t))) in elems.iter().zip(ty.tuple_elems().unwrap()).enumerate() {
                    let c = self.pattern_cond(sp, &format!("{acc}.p{k}"), t);
                    if c != "1" {
                        conds.push(c);
                    }
                }
                if conds.is_empty() { "1".into() } else { format!("({})", conds.join(" && ")) }
            }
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
        if name == crate::sema::SWAP_CONTENTS {
            return self.swap_contents(args);
        }
        // The message is only computed if the condition is false.
        if name == "print" {
            self.print(args);
            return "((void)0)".into();
        }
        if let ("precondition", [cond, message]) = (name, args)
            && contains_call(&message.value)
        {
            let c = self.expr(&cond.value);
            let c = self.hoist(Type::Bool, c);
            self.line(&format!("if (!{c}) {{"));
            self.indent += 1;
            let m = self.expr(&message.value);
            self.line(&format!("ts_precondition(false, {m});"));
            self.indent -= 1;
            self.line("}");
            return "((void)0)".into();
        }
        let vals = if READERS.contains(&name) && !contains_call_any(args) {
            // (They run no code that could free what they are given.)
            args.iter().map(|a| self.expr(&a.value)).collect()
        } else {
            self.args(args)
        };
        match name {
            _ if Type::numeric_by_name(name).is_some() && args[0].value.ty == Type::String => {
                // Parsing a number: nil unless the whole string is one.
                let dst = Type::numeric_by_name(name).unwrap();
                let (o, r) = (c_type(e.ty), self.fresh());
                let v = &vals[0];
                self.line(&format!("{o} {r} = {{ 0 }};"));
                if dst.is_float() {
                    let d = self.fresh();
                    self.line(&format!(
                        "{{ double {d}; if (ts_parse_double({v}, &{d})) {{ {r}.has = true; {r}.val = ({}){d}; }} }}",
                        c_type(dst)
                    ));
                } else {
                    let (lo, hi) = dst.int_range().unwrap();
                    let x = self.fresh();
                    let parse = if lo < 0 {
                        format!("int64_t {x}; if (ts_parse_int({v}, INT64_C({lo}), INT64_C({hi}), &{x}))")
                    } else {
                        format!("uint64_t {x}; if (ts_parse_uint({v}, UINT64_C({hi}), &{x}))")
                    };
                    self.line(&format!("{{ {parse} {{ {r}.has = true; {r}.val = ({}){x}; }} }}", c_type(dst)));
                }
                r
            }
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
            "_tsStrCount" => format!("({}->len)", vals[0]),
            "_tsStrByteAt" => format!("((uint8_t)({})->data[{}])", vals[0], vals[1]),
            "_tsGraphemeEnd" | "_tsGraphemeStart" | "_tsScalarStart" | "_tsSubstring" | "_tsCharacterAt"
            | "_tsStrMoveEnd" | "_tsFindCharacter" => {
                self.need_unicode = true;
                let args = vals.join(", ");
                match name {
                    "_tsGraphemeEnd" => format!("ts_grapheme_end({0}->data, {0}->len, {1})", vals[0], vals[1]),
                    "_tsGraphemeStart" => format!("ts_grapheme_start({args})"),
                    "_tsStrMoveEnd" => format!("ts_str_move_end({args})"),
                    "_tsFindCharacter" => format!("ts_find_char({args})"),
                    "_tsScalarStart" => format!("ts_scalar_start({args})"),
                    "_tsSubstring" => format!("((ts_str)ts_autorelease(ts_substring({args})))"),
                    _ => format!("((ts_str)ts_autorelease(ts_char_at({args})))"),
                }
            }
            "_tsDoubleBits" => format!("ts_double_bits({})", vals[0]),
            "_tsDoubleFromBits" => format!("ts_double_from_bits({})", vals[0]),
            "abs" if e.ty.is_integer() => format!("ts_abs_{}({})", int_suffix(e.ty), vals[0]),
            "abs" if e.ty == Type::Float => format!("fabsf({})", vals[0]),
            "abs" => format!("fabs({})", vals[0]),
            "min" | "max" => {
                let a = self.hoist(e.ty, vals[0].clone());
                let b = self.hoist(e.ty, vals[1].clone());
                let cmp = if name == "min" { "<" } else { ">=" };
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
            "Character" if args[0].value.ty == Type::Character => vals[0].clone(),
            "Character" => {
                self.need_unicode = true;
                let v = self.hoist(Type::String, vals[0].clone());
                self.line(&format!(
                    "if ({v}->len == 0 || ts_grapheme_end({v}->data, {v}->len, 0) != {v}->len) ts_fatal(\"Can't form a Character from a String containing more than one extended grapheme cluster\");"
                ));
                v
            }
            "__tsArgCount" => "(int64_t)ts_argc".into(),
            "__tsCoSpawn" => {
                self.need_coro = true;
                let entry = func(self.checked.co_entry.as_deref().expect("checked spawn"));
                let busy = if self.need_access { "ts_accesses != 0" } else { "0" };
                format!("ts_co_spawn((int64_t)(intptr_t){entry}, (int64_t)(intptr_t){}, {}, {busy})", vals[0], vals[1])
            }
            "__tsCoYield" => {
                self.need_coro = true;
                "ts_co_yield()".into()
            }
            "__tsCoCurrent" => {
                self.need_coro = true;
                "ts_co_current()".into()
            }
            "__tsCoSelf" => {
                self.need_coro = true;
                let of = format!("(({})(intptr_t)ts_co_current())", c_type(e.ty));
                let kept = self.retain_e(e.ty, &of);
                self.owned(e.ty, &kept)
            }
            "__tsCoParkFor" => {
                self.need_coro = true;
                format!("ts_co_park_for((int64_t)(intptr_t){}, {})", vals[0], vals[1])
            }
            "__tsCoSleep" => {
                self.need_coro = true;
                format!("ts_co_sleep({})", vals[0])
            }
            "__tsCoLock" | "__tsCoUnlock" | "__tsCoPark" | "__tsCoWake" => {
                self.need_coro = true;
                let f = crate::coro::KEYED.iter().find(|k| k.0 == name).expect("listed").1;
                format!("{f}((int64_t)(intptr_t){})", vals[0])
            }
            crate::coro::ACTOR_ENTER => {
                self.need_coro = true;
                format!("ts_co_actor_enter(&{}->{})", vals[0], field(crate::coro::ACTOR_LOCK))
            }
            crate::coro::ACTOR_LEAVE => {
                format!("ts_co_actor_leave(&{}->{}, {})", vals[0], field(crate::coro::ACTOR_LOCK), vals[1])
            }
            "__tsUTF8" => self.owned(e.ty, &format!("ts_str_utf8({}, &{})", vals[0], arr_desc(e.ty))),
            "__tsStringFromUTF8" => self.owned(Type::String, &format!("ts_str_from_utf8({})", vals[0])),
            "__tsStringFromBytes" => self.owned(Type::String, &format!("ts_str_from_bytes({})", vals[0])),
            "__tsSetShared" => {
                let t = args[2].value.ty;
                let (at, old) = (self.fresh(), self.fresh());
                let ct = c_type(t);
                let v = self.retain_e(t, &vals[2]);
                self.line(&format!("{ct} *{at} = ({ct} *){}->items + {};", vals[0], vals[1]));
                self.line(&format!("{ct} {old} = *{at};"));
                self.line(&format!("*{at} = {v};"));
                match self.release_s(t, &old) {
                    Some(r) => self.line(&r),
                    None => self.line(&format!("(void){old};")),
                }
                "0".into()
            }
            "__tsGetShared" => {
                let t = self.fresh();
                let ct = c_type(e.ty);
                self.line(&format!("{ct} {t} = (({ct} *){}->items)[{}];", vals[0], vals[1]));
                t
            }
            crate::sema::holds::DROP => format!("ts_access_drop({})", vals[0]),
            "__tsHash" => format!("(int64_t)({})", hash_c(args[0].value.ty, &vals[0])),
            "__tsRawItems" => vals[0].clone(),
            "__tsRawLoad" => {
                let t = self.fresh();
                let ct = c_type(e.ty);
                self.line(&format!("{ct} {t}; memcpy(&{t}, {}->items + {}, sizeof {t});", vals[0], vals[2]));
                t
            }
            "__tsRawStore" => {
                let t = self.fresh();
                let ct = c_type(args[4].value.ty);
                self.line(&format!(
                    "{ct} {t} = {}; memcpy({}->items + {}, &{t}, sizeof {t});",
                    vals[4], vals[0], vals[2]
                ));
                "0".into()
            }
            // Memory-mapped hardware registers (`import _Volatile`).
            "__tsObjectBits" => format!("((int64_t)(intptr_t)({}))", vals[0]),
            "__tsKept" => format!("((int64_t)(intptr_t)ts_retain({}))", vals[0]),
            "__tsTaken" => self.owned(e.ty, &format!("(({})(intptr_t)({}))", c_type(e.ty), vals[0])),
            "__tsReferences" => format!("(((ts_obj *)(intptr_t)({}))->rc)", vals[0]),
            "__tsVolatileLoad" => {
                format!("(*(volatile {} *)(uintptr_t)({}))", c_type(e.ty), vals[0])
            }
            "__tsVolatileStore" => {
                let t = c_type(args[1].value.ty);
                self.line(&format!("*(volatile {t} *)(uintptr_t)({}) = {};", vals[0], vals[1]));
                "0".into()
            }
            "__tsMutexLock" | "__tsMutexUnlock" => {
                let c = crate::coro::MUTEX.iter().find(|m| m.0 == name).unwrap().1;
                if self.checked.co_entry.is_some() {
                    self.need_coro = true;
                    format!("{c}(&{}->{})", vals[0], field(crate::coro::MUTEX_LOCK))
                } else {
                    "0".into()
                }
            }
            "__tsRandomShared" => if self.checked.parallel { "ts_par_random()" } else { "0" }.into(),
            "__tsWallNanos" => "ts_now(CLOCK_REALTIME)".into(),
            "__tsMonotonicNanos" => "ts_now(CLOCK_MONOTONIC)".into(),
            "__tsArg" => {
                let v = self.autorelease_e(Type::String, &format!("ts_arg({})", vals[0]));
                self.hoist(Type::String, v)
            }
            "__tsReadFile" => {
                let (text, ok) = (self.fresh(), self.fresh());
                self.line(&format!("ts_str {text} = NULL;"));
                self.line(&format!("bool {ok} = ts_read_file({}, &{text});", vals[0]));
                let v = format!("(({}){{ .has = {ok}, .val = {text} }})", c_type(e.ty));
                let v = self.autorelease_e(e.ty, &v);
                self.hoist(e.ty, v)
            }
            "__tsWriteStream" => format!("ts_write_stream({}, {})", vals[0], vals[1]),
            "__tsWriteFile" => format!("ts_write_file({}, {})", vals[0], vals[1]),
            "__tsFileExists" => format!("ts_file_exists({})", vals[0]),
            "__tsRemoveFile" => format!("(remove({}->data) == 0)", vals[0]),
            "__tsReadLine" => {
                let (line, ok) = (self.fresh(), self.fresh());
                self.line(&format!("ts_str {line} = NULL;"));
                self.line(&format!("bool {ok} = ts_read_line({}, &{line});", vals[0]));
                let v = format!("(({}){{ .has = {ok}, .val = {line} }})", c_type(e.ty));
                let v = self.autorelease_e(e.ty, &v);
                self.hoist(e.ty, v)
            }
            "String" if args.len() == 2 => {
                let v = self.autorelease_e(Type::String, &format!("ts_str_repeat({}, {})", vals[0], vals[1]));
                self.hoist(Type::String, v)
            }
            "String" if matches!(args[0].value.ty, Type::String | Type::Character) => vals[0].clone(),
            "String" if args[0].label.is_none() && args[0].value.ty == Type::array(Type::Character) => {
                self.need_unicode = true;
                self.owned(Type::String, &format!("ts_str_from_chars({})", vals[0]))
            }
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

/// A piece of a `print` call's output.
enum PrintPart<'e> {
    /// A C statement printing a separator.
    Raw(String),
    Lit(String),
    Value(&'e Expr),
}

/// Splits a printed value into literal text and values, looking through
/// string interpolation.
fn flatten_print<'e>(e: &'e Expr, out: &mut Vec<PrintPart<'e>>) {
    match &e.kind {
        ExprKind::Str(parts) => {
            for p in parts {
                match p {
                    InterpPart::Lit(s) => out.push(PrintPart::Lit(s.clone())),
                    InterpPart::Expr(x) => flatten_print(x, out),
                }
            }
        }
        ExprKind::Paren(inner) => flatten_print(inner, out),
        _ => out.push(PrintPart::Value(e)),
    }
}

/// Collects `(name, type, mutable, access path)` for each variable a pattern binds.
fn pattern_binds(
    p: &Pattern,
    acc: &str,
    checked: &Checked,
    boxes: &HashMap<Type, String>,
    out: &mut Vec<(String, Type, bool, String)>,
) {
    match &p.kind {
        PatternKind::Bind { name, mutable, ty } => out.push((name.clone(), *ty, *mutable, acc.to_string())),
        PatternKind::EnumCase { subpatterns, resolved: Some((id, idx)), .. } => {
            let case = &checked.structs[id.0 as usize].cases[*idx];
            for (k, (_, sp)) in subpatterns.iter().enumerate() {
                pattern_binds(sp, &payload_access(case, acc, k), checked, boxes, out);
            }
        }
        PatternKind::OptionalSome(sub) => pattern_binds(sub, &format!("{acc}.val"), checked, boxes, out),
        // (Testing the pattern made the type of box.)
        PatternKind::Cast(sub, _, [from, to]) => {
            let val = match (from, to) {
                (Type::Class(_), _) => format!("(({}){acc})", c_type(*to)),
                (_, Type::Class(_)) => format!("(({}){acc}.box)", c_type(*to)),
                _ => format!("(({} *){acc}.box)->v", boxes[to]),
            };
            pattern_binds(sub, &val, checked, boxes, out)
        }
        PatternKind::Tuple(elems) => {
            for (k, sp) in elems.iter().enumerate() {
                pattern_binds(sp, &format!("{acc}.p{k}"), checked, boxes, out);
            }
        }
        _ => {}
    }
}

fn is_equatable(checked: &Checked, t: Type) -> bool {
    match t {
        Type::Bool | Type::String | Type::Character | Type::Pointer(_) => true,
        t if t.is_numeric() => true,
        Type::Enum(id) if checked.structs[id.0 as usize].is_simple_enum() => true,
        Type::Struct(_) | Type::Enum(_) | Type::Class(_) => user_eq(t),
        Type::Optional(_) => is_equatable(checked, t.optional_inner().unwrap()),
        Type::Array(_) => is_equatable(checked, t.array_elem().unwrap()),
        Type::Dict(_) => is_equatable(checked, t.dict_types().unwrap().1),
        _ => false,
    }
}

/// Functions of the runtime library that only read their strings.
const READERS: [&str; 7] = [
    "_tsStrCount",
    "_tsStrByteAt",
    "_tsScalarStart",
    "_tsGraphemeEnd",
    "_tsGraphemeStart",
    "_tsFindCharacter",
    "_tsSubstring",
];

/// The variable that `e` is, or is a stored part of, without an object in
/// between.
fn local_root(e: &Expr) -> Option<&str> {
    match &e.kind {
        ExprKind::Name(n) => Some(n),
        ExprKind::Paren(x) | ExprKind::TupleField(x, _) => local_root(x),
        ExprKind::Member(x, ..) if matches!(x.ty, Type::Struct(_)) => local_root(x),
        _ => None,
    }
}

fn contains_call_any(args: &[Arg]) -> bool {
    args.iter().any(|a| contains_call(&a.value))
}

const NIL_MSG: &str = "Unexpectedly found nil while unwrapping an Optional value";

/// Exclusive access (`sema::exclusivity`): the accesses in progress, a list
/// through the stack frames of the calls they last for.
const ACCESS_C: &str = r#"
#define TS_CO_ACCESS 1
typedef struct ts_access {
    struct ts_access *outer;
    int64_t id;
    bool write;
} ts_access;
static TS_THREAD ts_access *ts_accesses;
/* Whether no access in progress rules out this one. */
static inline bool ts_access_ok(int64_t id, bool write) {
    for (ts_access *a = ts_accesses; a; a = a->outer)
        if (a->id == id && (write || a->write)) return false;
    return true;
}
static inline bool ts_access_begin(ts_access *a, int64_t id, bool write) {
    if (!ts_access_ok(id, write)) return false;
    *a = (ts_access){ ts_accesses, id, write };
    ts_accesses = a;
    return true;
}
static inline void ts_access_end(void) { ts_accesses = ts_accesses->outer; }
/* One that lasts until ts_access_drop is given the result; 0 if ruled out. */
static inline int64_t ts_access_hold(int64_t id, bool write) {
    ts_access *a = malloc(sizeof *a);
    if (!a) ts_fatal("out of memory");
    return ts_access_begin(a, id, write) ? (int64_t)(intptr_t)a : 0;
}
/* Ends the access (0 for none), which others may have followed. */
static inline int64_t ts_access_drop(int64_t access) {
    if (access) {
        ts_access *a = (ts_access *)(intptr_t)access, **link = &ts_accesses;
        while (*link != a) link = &(*link)->outer;
        *link = a->outer;
        free(a);
    }
    return 0;
}
"#;

pub(crate) fn is_inout(a: &Arg) -> bool {
    matches!(a.value.kind, ExprKind::InOut(_))
}

/// What a program says when it stops at overlapping accesses to `name`.
pub(crate) fn overlap_message(name: &str) -> String {
    format!("overlapping accesses to '{name}', but modification requires exclusive access")
}

pub(crate) fn contains_call(e: &Expr) -> bool {
    match &e.kind {
        // These lower to statements, so they count as calls for ordering.
        ExprKind::Call { .. }
        | ExprKind::ForceUnwrap(_)
        | ExprKind::OptionalEval(_)
        | ExprKind::BindOptional(_)
        | ExprKind::Coalesce(..) => true,
        ExprKind::Ternary(c, a, b) => contains_call(c) || contains_call(a) || contains_call(b),
        ExprKind::Try(_, x) | ExprKind::Await(x) => contains_call(x),
        ExprKind::Tuple(elems) => elems.iter().any(|(_, x)| contains_call(x)),
        ExprKind::TupleField(i, _) | ExprKind::InjectOptional(i) | ExprKind::RawValue(i) => contains_call(i),
        ExprKind::Cast { .. } => true,
        // Creating a capturing closure allocates its environment first.
        ExprKind::Closure(c) => !c.captures.is_empty(),
        ExprKind::Upcast(i) => e.ty.optional_inner().is_some() || e.ty.tuple_elems().is_some() || contains_call(i),
        ExprKind::Erase(_) | ExprKind::Consume(_) | ExprKind::Access(..) => true,
        // `s.last` stores a temporary first.
        ExprKind::Member(i, _, _) => {
            e.ty.optional_inner().is_some() && !matches!(i.ty, Type::Struct(_) | Type::Class(_)) || contains_call(i)
        }
        ExprKind::Paren(i) | ExprKind::Checked(i) | ExprKind::Unary(_, i) => contains_call(i),
        ExprKind::Binary(op, l, r) => {
            (*op == BinOp::Add && (l.ty == Type::String || l.ty.array_elem().is_some()))
                || contains_call(l)
                || contains_call(r)
        }
        ExprKind::ArrayLit(_) | ExprKind::DictLit(_) | ExprKind::DictDefault(..) => true,
        ExprKind::Subscript(b, i) => b.ty.dict_types().is_some() || contains_call(b) || contains_call(i),
        ExprKind::Str(parts) => parts.iter().any(|p| matches!(p, InterpPart::Expr(_))),
        _ => false,
    }
}

/// A C call of the closure value `f` (of function type `ft`).
fn fn_call(ft: Type, f: &str, args: &[String]) -> String {
    let (ps, r) = ft.func_parts().unwrap();
    let mut pts = vec!["void *".to_string()];
    pts.extend(ps.iter().map(|p| c_type(*p)));
    let mut all = vec![format!("{f}.env")];
    all.extend(args.iter().cloned());
    format!("(({} (*)({})){f}.fn)({})", c_type(r), pts.join(", "), all.join(", "))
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
        (BinOp::Identical, _) => format!("((void *)({l}) == (void *)({r}))"),
        (BinOp::NotIdentical, _) => format!("((void *)({l}) != (void *)({r}))"),
        (BinOp::Eq, Type::Optional(_)) => format!("ts_eq_{}({l}, {r})", c_type(operand_ty)),
        (BinOp::Ne, Type::Optional(_)) => format!("(!ts_eq_{}({l}, {r}))", c_type(operand_ty)),
        (BinOp::Eq, Type::Struct(_) | Type::Enum(_) | Type::Class(_)) if user_eq(operand_ty) => {
            format!("ts_opeq_{}({l}, {r})", c_type(operand_ty))
        }
        (BinOp::Ne, Type::Struct(_) | Type::Enum(_) | Type::Class(_)) if user_eq(operand_ty) => {
            format!("(!ts_opeq_{}({l}, {r}))", c_type(operand_ty))
        }
        (BinOp::Eq, Type::Enum(_)) => format!("(({l}).tag == ({r}).tag)"),
        (BinOp::Ne, Type::Enum(_)) => format!("(({l}).tag != ({r}).tag)"),
        (BinOp::Eq, Type::Dict(_)) => format!("ts_dict_eq({l}, {r}, ts_veq_{})", c_type(operand_ty)),
        (BinOp::Ne, Type::Dict(_)) => format!("(!ts_dict_eq({l}, {r}, ts_veq_{}))", c_type(operand_ty)),
        (BinOp::Eq, Type::Array(_)) => format!("ts_arr_eq({l}, {r}, ts_elemeq_{})", c_type(operand_ty)),
        (BinOp::Ne, Type::Array(_)) => format!("(!ts_arr_eq({l}, {r}, ts_elemeq_{}))", c_type(operand_ty)),
        (BinOp::Add, Type::Array(_)) => {
            format!("(({})ts_autorelease(ts_arr_concat(&{}, {l}, {r})))", c_type(operand_ty), arr_desc(operand_ty))
        }
        (BinOp::Eq, Type::String | Type::Character) => format!("ts_str_eq({l}, {r})"),
        (BinOp::Ne, Type::String | Type::Character) => format!("(!ts_str_eq({l}, {r}))"),
        (BinOp::Lt | BinOp::Le | BinOp::Gt | BinOp::Ge, Type::String | Type::Character) => {
            format!("(ts_str_cmp({l}, {r}) {} 0)", op.symbol())
        }
        (BinOp::Add, Type::String) => format!("((ts_str)ts_autorelease(ts_str_concat({l}, {r})))"),
        _ => format!("({l} {} {r})", op.symbol()),
    }
}

/// String operations that work on grapheme clusters (emitted with the
/// Unicode tables).
const COMPARING_STRINGS: &str = r#"
/* Where a and b differ in their first n bytes, or n. */
static int64_t ts_first_difference(const char *a, const char *b, int64_t n) {
    int64_t i = 0;
    for (; i + 8 <= n; i += 8) {
        uint64_t x, y;
        memcpy(&x, a + i, 8);
        memcpy(&y, b + i, 8);
        if (x != y) break;
    }
    while (i < n && a[i] == b[i]) i++;
    return i;
}

/* Strings are equal, and in order, by their scalars in NFC. ASCII ends what
   is before it, and nothing before it changes it. */
static bool ts_same_text(const char *a, int64_t an, const char *b, int64_t bn) {
    int64_t i = ts_first_difference(a, b, an < bn ? an : bn);
    if (i == an && i == bn) return true;
#ifdef TS_NORMAL
    if ((i < an && (unsigned char)a[i] >= 0x80) || (i < bn && (unsigned char)b[i] >= 0x80))
        return ts_compare_texts(a, an, b, bn, i) == 0;
#endif
    return false;
}
static inline bool ts_str_eq(ts_str a, ts_str b) {
    return a == b || ts_same_text(a->data, a->len, b->data, b->len);
}

static int ts_str_cmp(ts_str a, ts_str b) {
    int64_t i = ts_first_difference(a->data, b->data, a->len < b->len ? a->len : b->len);
    int x = i < a->len ? (unsigned char)a->data[i] : -1, y = i < b->len ? (unsigned char)b->data[i] : -1;
#ifdef TS_NORMAL
    if (x >= 0x80 || y >= 0x80 || (i + 1 < a->len && (unsigned char)a->data[i + 1] >= 0xCC)
        || (i + 1 < b->len && (unsigned char)b->data[i + 1] >= 0xCC))
        return ts_compare_texts(a->data, a->len, b->data, b->len, i);
#endif
    return x < y ? -1 : x > y;
}

static uint64_t ts_hash_bytes(const char *p, int64_t n) {
    uint64_t h = 0xCBF29CE484222325u;
    unsigned char top = 0;
    for (int64_t i = 0; i < n; i++) {
        unsigned char c = (unsigned char)p[i];
        if (c > top) top = c;
        h = (h ^ c) * 0x100000001B3u;
    }
#ifdef TS_NORMAL
    if (top >= 0xCC && !ts_is_nfc(p, n)) {
        ts_nfc s = { p, n, 0, 0, 0, { 0 } };
        h = 0xCBF29CE484222325u;
        for (int64_t c; (c = ts_nfc_next(&s)) >= 0;) {
            int more = c < 0x80 ? 0 : c < 0x800 ? 1 : c < 0x10000 ? 2 : 3;
            uint64_t first = more ? (uint64_t)((0xF00 >> (more + 1)) & 0xFF) | (uint64_t)c >> (6 * more) : (uint64_t)c;
            h = (h ^ first) * 0x100000001B3u;
            while (more--) h = (h ^ (0x80 | (((uint64_t)c >> (6 * more)) & 0x3F))) * 0x100000001B3u;
        }
    }
#endif
    return ts_mix(h);
}
"#;

const UNICODE_STRINGS: &str = r#"
/* String(chars): the characters joined together. */
static ts_str ts_str_from_chars(const ts_arr *a) {
    ts_sb b = { 0 };
    for (int64_t i = 0; i < ts_arr_count(a); i++) {
        ts_str c = ((ts_str *)a->items)[i];
        ts_sb_put(&b, c->data, (size_t)c->len);
    }
    return ts_sb_finish(&b);
}

/* Whether a character of s ends at byte i, which may be amid one only where
   a scalar outside of ASCII is around. */
static bool ts_between_chars(ts_str s, int64_t i) {
    if (i == 0 || i >= s->len) return true;
    if ((unsigned char)s->data[i] < 0x80 && (unsigned char)s->data[i - 1] < 0x80) return true;
    return ts_grapheme_end(s->data, s->len, ts_grapheme_start(s, i)) == i;
}

static bool ts_str_contains(ts_str s, ts_str x) {
    if (x->len == 0) return true;
    for (int64_t i = 0; i + x->len <= s->len; i++) {
        if (memcmp(s->data + i, x->data, (size_t)x->len) == 0 && ts_between_chars(s, i) && ts_between_chars(s, i + x->len))
            return true;
    }
    if (ts_is_nfc(s->data, s->len) && ts_is_nfc(x->data, x->len)) return false;
    for (int64_t i = 0; i < s->len; i = ts_grapheme_end(s->data, s->len, i)) {
        int64_t j = i, k = 0;
        while (j < s->len && k < x->len) {
            int64_t jj = ts_grapheme_end(s->data, s->len, j), kk = ts_grapheme_end(x->data, x->len, k);
            if (!ts_same_text(s->data + j, jj - j, x->data + k, kk - k)) break;
            j = jj;
            k = kk;
        }
        if (k == x->len) return true;
    }
    return false;
}

static bool ts_str_has_prefix(ts_str s, ts_str x) {
    int64_t n = s->len < x->len ? s->len : x->len, i = ts_first_difference(s->data, x->data, n);
    if (i == x->len) return ts_between_chars(s, i);
    if ((i >= s->len || (unsigned char)s->data[i] < 0x80) && (unsigned char)x->data[i] < 0x80) return false;
    int64_t j = 0, k = 0;
    while (j < s->len && k < x->len) {
        int64_t jj = ts_grapheme_end(s->data, s->len, j), kk = ts_grapheme_end(x->data, x->len, k);
        if (!ts_same_text(s->data + j, jj - j, x->data + k, kk - k)) return false;
        j = jj;
        k = kk;
    }
    return k == x->len;
}

static bool ts_str_has_suffix(ts_str s, ts_str x) {
    int64_t j = s->len, k = x->len;
    while (j > 0 && k > 0 && s->data[j - 1] == x->data[k - 1]) {
        j--;
        k--;
    }
    if (k == 0) return ts_between_chars(s, j);
    if ((j == 0 || (unsigned char)s->data[j - 1] < 0x80) && (unsigned char)x->data[k - 1] < 0x80) return false;
    j = s->len;
    k = x->len;
    while (j > 0 && k > 0) {
        int64_t jj = ts_grapheme_start(s, j), kk = ts_grapheme_start(x, k);
        if (!ts_same_text(s->data + jj, j - jj, x->data + kk, k - kk)) return false;
        j = jj;
        k = kk;
    }
    return k == 0;
}

/* The characters of s, as an array of one-character strings. */
static ts_arr *ts_str_chars(ts_str s, const ts_arr_type *t) {
    ts_arr *a = NULL;
    for (int64_t i = 0; i < s->len;) {
        int64_t j = ts_grapheme_end(s->data, s->len, i);
        ts_str c = ts_char_new(s->data + i, j - i);
        ts_arr_append(&a, t, &c);
        ts_release(c);
        i = j;
    }
    return a;
}

/* s.first / s.last: a new one-character string, or NULL when s is empty. */
static ts_str ts_str_first(ts_str s) {
    return s->len ? ts_char_new(s->data, ts_grapheme_end(s->data, s->len, 0)) : NULL;
}

static ts_str ts_str_last(ts_str s) {
    if (!s->len) return NULL;
    int64_t i = ts_grapheme_last(s);
    return ts_char_new(s->data + i, s->len - i);
}

/* The characters of s, last first. */
static ts_arr *ts_str_reversed(ts_str s, const ts_arr_type *t) {
    ts_arr *a = ts_str_chars(s, t);
    int64_t n = ts_arr_count(a);
    for (int64_t i = 0; i < n / 2; i++) ts_arr_swap(&a, t, i, n - 1 - i);
    return a;
}

/* s.split(separator: c), dropping empty pieces like Swift. */
static ts_arr *ts_str_split(ts_str s, ts_str sep, const ts_arr_type *t) {
    ts_arr *a = NULL;
    int64_t start = 0;
    for (int64_t i = 0; i <= s->len;) {
        /* ASCII before ASCII ends a character, but for "\r\n". */
        bool ascii = i + 1 < s->len && (s->data[i] & 0x80) == 0 && (s->data[i + 1] & 0x80) == 0 && s->data[i] != '\r';
        int64_t j = ascii || i == s->len ? i + 1 : ts_grapheme_end(s->data, s->len, i);
        bool at_sep = i < s->len && ts_same_text(s->data + i, j - i, sep->data, sep->len);
        if (at_sep || i == s->len) {
            if (i > start) {
                ts_str piece = ts_str_new(s->data + start, i - start);
                ts_arr_append(&a, t, &piece);
                ts_release(piece);
            }
            start = j;
        }
        i = j;
    }
    return a;
}
"#;

const CLASS_RUNTIME: &str = r#"static bool ts_is_a(const void *o, int64_t cid) {
    for (int64_t c = ((const ts_cls *)o)->cid; c >= 0; c = ts_class_parent[c]) {
        if (c == cid) return true;
    }
    return false;
}

__attribute__((noreturn, cold)) static void ts_cast_fail(const void *o, int64_t cid) {
    fflush(stdout);
    fprintf(stderr, "Fatal error: Could not cast value of type '%s' to '%s'\n",
            ts_class_names[((const ts_cls *)o)->cid], ts_class_names[cid]);
    abort();
}

static inline void *ts_cast(void *o, int64_t cid) {
    if (!ts_is_a(o, cid)) ts_cast_fail(o, cid);
    return o;
}
"#;

const RUNTIME: &str = r#"/* Generated by tinyswift. Do not edit. */
#if defined(__linux__) && !defined(_POSIX_C_SOURCE)
#define _POSIX_C_SOURCE 200809L /* clock_gettime */
#endif
#include <stdbool.h>
#include <stdint.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <stddef.h>
#include <math.h>
#include <time.h>
#if !defined(__unix__) && !defined(__APPLE__) /* bare metal: no clocks */
#ifndef CLOCK_REALTIME
#define CLOCK_REALTIME 0
#endif
#ifndef CLOCK_MONOTONIC
#define CLOCK_MONOTONIC 1
#endif
#endif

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
static inline uint64_t ts_double_bits(double d) { uint64_t u; memcpy(&u, &d, 8); return u; }
static inline double ts_double_from_bits(uint64_t u) { double d; memcpy(&d, &u, 8); return d; }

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

/* With tasks on several threads (`Checked::parallel`), objects are counted
   atomically, and what belongs to the running code is kept per thread. */
#ifdef TS_PARALLEL
#include <pthread.h>
#define TS_THREAD _Thread_local
#define TS_RC_LOAD(o) __atomic_load_n(&(o)->rc, __ATOMIC_ACQUIRE)
#define TS_RC_ADD(o, n) __atomic_add_fetch(&(o)->rc, (n), __ATOMIC_ACQ_REL)
/* One lock for every weak reference box. */
static pthread_mutex_t ts_weak_mutex = PTHREAD_MUTEX_INITIALIZER;
#define TS_WEAK_LOCK() pthread_mutex_lock(&ts_weak_mutex)
#define TS_WEAK_UNLOCK() pthread_mutex_unlock(&ts_weak_mutex)
/* A `print` holds stdout, so that lines from different threads don't mix. */
#define TS_PRINT_LOCK() flockfile(stdout)
#define TS_PRINT_UNLOCK() funlockfile(stdout)
#else
#define TS_THREAD
#define TS_RC_LOAD(o) ((o)->rc)
#define TS_RC_ADD(o, n) ((o)->rc += (n))
#define TS_WEAK_LOCK() ((void)0)
#define TS_WEAK_UNLOCK() ((void)0)
#endif

/* The reference count of an object while its deinitializers run. */
#define TS_ENDING (INT64_MAX / 2)
static inline void *ts_retain(void *p) {
    ts_obj *o = p;
    if (o && TS_RC_LOAD(o) >= 0) TS_RC_ADD(o, 1);
    return p;
}

/* Build with -DTS_DEBUG_ARC to report objects still alive at exit. */
#ifdef TS_DEBUG_ARC
static int64_t ts_live;
static void ts_report_live(void) { fprintf(stderr, "tinyswift: %lld live objects at exit\n", (long long)ts_live); }
#ifdef TS_PARALLEL
#define TS_LIVE(d) __atomic_add_fetch(&ts_live, (d), __ATOMIC_RELAXED)
#else
#define TS_LIVE(d) (ts_live += (d))
#endif
#else
#define TS_LIVE(d) ((void)0)
#endif

/* Destroying an object releases what it holds, which may destroy more. So
   that a long list doesn't need a stack as deep as it is long, objects that
   would be destroyed at more than this depth wait on a list, linked through
   their (negative) reference counts, for the outermost one to finish. */
#define TS_MAX_DYING 500
static TS_THREAD int ts_dying;
static TS_THREAD ts_obj *ts_dying_next;
static void ts_destroy(ts_obj *o) {
    if (o->destroy) {
        if (ts_dying >= TS_MAX_DYING) {
            o->rc = INT64_MIN / 2 + (int64_t)(intptr_t)ts_dying_next;
            ts_dying_next = o;
            return;
        }
        ts_dying++;
        o->destroy(o);
        while (ts_dying == 1 && ts_dying_next) {
            TS_LIVE(-1);
            free(o);
            o = ts_dying_next;
            ts_dying_next = (ts_obj *)(intptr_t)(o->rc - INT64_MIN / 2);
            o->destroy(o);
        }
        ts_dying--;
    }
    TS_LIVE(-1);
    free(o);
}

static inline void ts_release(void *p) {
    ts_obj *o = p;
#if defined(TS_PARALLEL) && !defined(TS_WEAK)
    /* The last reference: no other thread has the object. (A weak one may
       be turned into a strong one at any time.) */
    int64_t rc = o ? TS_RC_LOAD(o) : 0;
    if (rc == 1 || (rc > 1 && TS_RC_ADD(o, -1) == 0)) {
#else
    if (o && TS_RC_LOAD(o) > 0 && TS_RC_ADD(o, -1) == 0) {
#endif
        ts_destroy(o);
    }
}

static void *ts_alloc(size_t size, void (*destroy)(ts_obj *)) {
#ifdef TS_DEBUG_ARC
    static bool registered; /* set by the main thread's first object */
    if (!registered) { registered = true; atexit(ts_report_live); }
#endif
#ifdef TS_NO_ALLOC
    ts_fatal("heap allocation in a --no-alloc program");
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
static TS_THREAD void **ts_arp;
static TS_THREAD size_t ts_arp_len, ts_arp_cap;

/* A closure: code plus a counted environment (NULL when it captures nothing). */
typedef struct ts_fn {
    void *fn;
    void *env;
} ts_fn;

static void *ts_autorelease(void *p);
static inline ts_fn ts_retain_ts_fn(ts_fn f) { ts_retain(f.env); return f; }
static inline void ts_release_ts_fn(ts_fn f) { ts_release(f.env); }
static inline ts_fn ts_autorelease_ts_fn(ts_fn f) { ts_autorelease(f.env); return f; }

/* An `any P` value: a counted box (or class instance) plus a witness
   table, which starts with the concrete type's id and print function. */
#define TS_STR2(x) #x
#define TS_STR(x) TS_STR2(x)
#define TS_SYM(n) TS_STR(__USER_LABEL_PREFIX__) n
typedef struct ts_any {
    ts_obj *box;
    const void *wt;
} ts_any;
static TS_THREAD ts_any ts_error;
static void ts_error_restore(ts_any *e) { ts_error = *e; }
static void *ts_ptr_alloc(int64_t n, size_t size) {
    if (n < 0) ts_fatal("UnsafeMutablePointer.allocate with negative capacity");
    void *p = malloc(n ? (size_t)n * size : 1);
    if (!p) ts_fatal("out of memory");
    return p;
}
static inline void ts_print_cstr(const char *s);
static void ts_print_ptr(const void *p) {
    char digits[24];
    snprintf(digits, sizeof digits, "0x%016llx", (unsigned long long)(uintptr_t)p);
    ts_print_cstr(digits);
}
typedef struct ts_wt_head {
    int64_t tid;
    bool is_class;
    void (*print)(ts_obj *, bool);
} ts_wt_head;
static inline ts_any ts_retain_ts_any(ts_any a) { ts_retain(a.box); return a; }
static inline void ts_release_ts_any(ts_any a) { ts_release(a.box); }
static inline ts_any ts_autorelease_ts_any(ts_any a) { ts_autorelease(a.box); return a; }
static void ts_any_print(ts_any a, bool nested) { ((const ts_wt_head *)a.wt)->print(a.box, nested); }

static void *ts_autorelease(void *p) {
    if (!p || TS_RC_LOAD((ts_obj *)p) < 0) return p;
    if (ts_arp_len == ts_arp_cap) {
        ts_arp_cap = ts_arp_cap ? ts_arp_cap * 2 : 64;
        ts_arp = realloc(ts_arp, ts_arp_cap * sizeof *ts_arp);
        if (!ts_arp) ts_fatal("out of memory");
    }
    ts_arp[ts_arp_len++] = p;
    return p;
}

/* Ownership of a value just returned (and autoreleased) by a call, for a
   callee that consumes it: its pool entry is taken back, so the object
   dies when the callee is done with it, not at the end of the statement. */
static void *ts_take(void *p) {
    if (!p) return p;
    /* Building the value may have retained and autoreleased it again
       (an enum case around a new object): take back every entry. */
    size_t found = 0;
    for (size_t i = ts_arp_len, n = 0; i > 0 && n < 8; i--, n++) {
        if (ts_arp[i - 1] == p) {
            ts_arp[i - 1] = NULL;
            found++;
        }
    }
    if (!found) return ts_retain(p);
    while (--found) ts_release(p);
    return p;
}
static inline ts_fn ts_take_ts_fn(ts_fn f) { ts_take(f.env); return f; }
static inline ts_any ts_take_ts_any(ts_any a) { ts_take(a.box); return a; }

static inline void ts_drain(size_t mark) {
    while (ts_arp_len > mark) ts_release(ts_arp[--ts_arp_len]);
}

/* ---- classes ---------------------------------------------------------- */

/* A weak reference points to a box shared by all weak references to one
   object; the object clears it when it is destroyed. */
typedef struct ts_wbox {
    ts_obj h;
    void *target;
} ts_wbox;

/* The header of every class instance. */
typedef struct ts_cls {
    ts_obj h;
    ts_wbox *wbox;
    int64_t cid; /* the object's dynamic class */
} ts_cls;

#ifdef TS_PARALLEL
/* The object, retained. It is alive only if it still had a reference when
   this one was added. */
static void *ts_weak_load(const ts_wbox *b) {
    if (!b) return NULL;
    TS_WEAK_LOCK();
    ts_obj *o = b->target;
    if (o && (TS_RC_LOAD(o) < 0 || TS_RC_LOAD(o) > TS_ENDING / 2)) {
        o = NULL;
    } else if (o && TS_RC_ADD(o, 1) <= 1) {
        TS_RC_ADD(o, -1);
        o = NULL;
    }
    TS_WEAK_UNLOCK();
    return o;
}
#else
/* The object, unless it is waiting to be destroyed, or being destroyed. */
static inline void *ts_weak_get(const ts_wbox *b) {
    ts_obj *o = b ? b->target : NULL;
    return o && o->rc > 0 && o->rc < TS_ENDING / 2 ? o : NULL;
}
#endif

static void ts_weak_assign(ts_wbox **slot, void *obj) {
    ts_wbox *nb = NULL;
    if (obj) {
        ts_cls *c = obj;
        TS_WEAK_LOCK();
        if (!c->wbox) {
            c->wbox = ts_alloc(sizeof(ts_wbox), NULL);
            c->wbox->target = obj;
        }
        TS_WEAK_UNLOCK();
        nb = ts_retain(c->wbox);
    }
    ts_release(*slot);
    *slot = nb;
}

static void ts_weak_clear(ts_cls *c) {
    if (c->wbox) {
        TS_WEAK_LOCK();
        c->wbox->target = NULL;
        TS_WEAK_UNLOCK();
        ts_release(c->wbox);
        c->wbox = NULL;
    }
}

/* ---- strings ---------------------------------------------------------- */

typedef struct ts_string {
    ts_obj h;
    int64_t len;
    const char *data; /* NUL-terminated; may also contain NULs */
    int64_t cap;      /* the bytes there is room for after the header; 0 in literals */
} ts_string;
typedef ts_string *ts_str;

/* A string that starts with a's bytes, then b's, with room for cap bytes. */
static ts_str ts_str_join(const char *a, int64_t an, const char *b, int64_t bn, int64_t cap) {
    ts_string *s = ts_alloc(sizeof(ts_string) + (size_t)cap + 1, NULL);
    char *buf = (char *)(s + 1);
    if (an) memcpy(buf, a, (size_t)an);
    if (bn) memcpy(buf + an, b, (size_t)bn);
    buf[an + bn] = 0;
    s->len = an + bn;
    s->data = buf;
    s->cap = cap;
    return s;
}

static ts_str ts_str_new(const char *data, int64_t len) { return ts_str_join(data, len, NULL, 0, len); }

static ts_str ts_str_concat(ts_str a, ts_str b) {
    if (a->len == 0) return ts_retain(b);
    if (b->len == 0) return ts_retain(a);
    return ts_str_join(a->data, a->len, b->data, b->len, a->len + b->len);
}

/* Appends b to the string at place p: in place when nothing else holds the
   string and it has room. One that is full grows to twice its size, so that
   appending again and again takes time in proportion to what is appended. */
static void ts_str_append(ts_str *p, ts_str b) {
    ts_str a = *p;
    int64_t len = a->len + b->len;
    if (b->len && a->len && TS_RC_LOAD(&a->h) == 1) {
        if (len <= a->cap) {
            char *buf = (char *)(a + 1);
            memcpy(buf + a->len, b->data, (size_t)b->len);
            buf[len] = 0;
            a->len = len;
            return;
        }
        *p = ts_str_join(a->data, a->len, b->data, b->len, 2 * len);
    } else {
        *p = ts_str_concat(a, b);
    }
    ts_release(a);
}

/* `Int("42")`: the whole string must be an integer in [lo, hi]. */
static bool ts_parse_int(ts_str s, int64_t lo, int64_t hi, int64_t *out) {
    const char *p = s->data, *end = s->data + s->len;
    bool neg = false;
    if (p < end && (*p == '+' || *p == '-')) neg = *p++ == '-';
    if (p == end) return false;
    uint64_t v = 0;
    for (; p < end; p++) {
        if (*p < '0' || *p > '9') return false;
        if (v >= UINT64_MAX / 10 && v > (UINT64_MAX - (uint64_t)(*p - '0')) / 10) return false;
        v = v * 10 + (uint64_t)(*p - '0');
    }
    if (neg) {
        if (v > (uint64_t)INT64_MAX + 1 || -(int64_t)(v - 1) - 1 < lo) return false;
        *out = -(int64_t)(v - 1) - 1;
    } else {
        if (v > (uint64_t)hi) return false;
        *out = (int64_t)v;
    }
    return true;
}

static bool ts_parse_uint(ts_str s, uint64_t hi, uint64_t *out) {
    const char *p = s->data, *end = s->data + s->len;
    if (p < end && *p == '+') p++;
    if (p == end) return false;
    uint64_t v = 0;
    for (; p < end; p++) {
        if (*p < '0' || *p > '9') return false;
        if (v >= UINT64_MAX / 10 && v > (UINT64_MAX - (uint64_t)(*p - '0')) / 10) return false;
        v = v * 10 + (uint64_t)(*p - '0');
    }
    if (v > hi) return false;
    *out = v;
    return true;
}

static bool ts_parse_double(ts_str s, double *out) {
    if (s->len == 0 || s->len > 400 || s->data[0] == ' ' || (s->data[0] >= 9 && s->data[0] <= 13)) return false;
    char buf[401];
    memcpy(buf, s->data, (size_t)s->len);
    buf[s->len] = 0;
    char *end;
    *out = strtod(buf, &end);
    return end == buf + s->len;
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
    r->cap = len;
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

/* ---- the process ------------------------------------------------------ */

static int ts_argc;
static char **ts_argv;

static ts_str ts_arg(int64_t i) { return ts_str_new(ts_argv[i], (int64_t)strlen(ts_argv[i])); }

/* Reading a character at a time is slow if each one takes the stream's lock. */
#if defined(__unix__) || defined(__APPLE__)
#define TS_LOCK_STDIN() flockfile(stdin)
#define TS_UNLOCK_STDIN() funlockfile(stdin)
#define TS_GETCHAR() getchar_unlocked()
#else
#define TS_LOCK_STDIN() ((void)0)
#define TS_UNLOCK_STDIN() ((void)0)
#define TS_GETCHAR() getchar()
#endif

/* The next line of standard input, without "\n" or "\r\n" when `strip`;
   false at the end of the input. */
static bool ts_read_line(bool strip, ts_str *out) {
    fflush(stdout);
    ts_sb b = { 0 };
    char part[256];
    size_t n = 0;
    int c;
    bool any = false;
    TS_LOCK_STDIN();
    while ((c = TS_GETCHAR()) != EOF) {
        any = true;
        if (c == '\n' && strip) break;
        part[n++] = (char)c;
        if (n == sizeof part) {
            ts_sb_put(&b, part, n);
            n = 0;
        }
        if (c == '\n') break;
    }
    TS_UNLOCK_STDIN();
    if (n) ts_sb_put(&b, part, n);
    if (!any) return false;
    if (strip && c == '\n' && b.len > 0 && b.buf[b.len - 1] == '\r') b.len--;
    if (b.len == 0) {
        /* The empty string is static, as in tinyIR. */
        static ts_string empty = { { -1, NULL }, 0, "" };
        free(b.buf);
        *out = &empty;
        return true;
    }
    *out = ts_sb_finish(&b);
    return true;
}

/* Files, for the part of Foundation tinyswift provides. */
static bool ts_read_file(ts_str path, ts_str *out) {
    FILE *f = fopen(path->data, "rb");
    if (!f) return false;
    ts_sb b = { 0 };
    char buf[4096];
    size_t n;
    while ((n = fread(buf, 1, sizeof buf, f)) > 0) ts_sb_put(&b, buf, n);
    bool ok = !ferror(f);
    fclose(f);
    if (!ok || b.len == 0) {
        /* The empty string is static, as in tinyIR. */
        static ts_string empty = { { -1, NULL }, 0, "" };
        free(b.buf);
        *out = &empty;
        return ok;
    }
    *out = ts_sb_finish(&b);
    return true;
}

static bool ts_write_stream(int64_t fd, ts_str s) {
    FILE *f = fd == 1 ? stdout : stderr;
    if (fd == 2) fflush(stdout);
    bool ok = fwrite(s->data, 1, (size_t)s->len, f) == (size_t)s->len;
    return fflush(f) == 0 && ok;
}

static bool ts_write_file(ts_str path, ts_str s) {
    FILE *f = fopen(path->data, "wb");
    if (!f) return false;
    bool ok = fwrite(s->data, 1, (size_t)s->len, f) == (size_t)s->len;
    return fclose(f) == 0 && ok;
}

#if defined(__unix__) || defined(__APPLE__)
static int64_t ts_now(clockid_t clock) {
    struct timespec t;
    clock_gettime(clock, &t);
    return (int64_t)t.tv_sec * 1000000000 + t.tv_nsec;
}
#else
/* Firmware has no system clock: time stands still at 0. */
static int64_t ts_now(int clock) {
    (void)clock;
    return 0;
}
#endif

static bool ts_file_exists(ts_str path) {
    FILE *f = fopen(path->data, "rb");
    if (f) fclose(f);
    return f != NULL;
}

/* ---- output ----------------------------------------------------------- */

/* While non-NULL, print routines append here instead of writing to stdout;
   string interpolation reuses them this way. */
static TS_THREAD ts_sb *ts_capture;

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
        case '\'': ts_print_cstr("\\'"); break;
        case '\\': ts_print_cstr("\\\\"); break;
        case '\n': ts_print_cstr("\\n"); break;
        case '\t': ts_print_cstr("\\t"); break;
        case '\r': ts_print_cstr("\\r"); break;
        case 0: ts_print_cstr("\\0"); break;
        default:
            if ((unsigned char)c >= 32 && c != 127) { ts_putc(c); break; }
            ts_print_cstr("\\u{");
            ts_putc((char)('0' + c / 16));
            ts_putc("0123456789ABCDEF"[c % 16]);
            ts_putc('}');
        }
    }
    ts_putc('"');
}
/* Digits by hand: small C libraries for microcontrollers (newlib-nano)
   cannot print 64-bit integers. */
static inline void ts_print_uint(uint64_t v) {
    char buf[24], *e = buf + sizeof buf, *p = e;
    do {
        *--p = (char)('0' + v % 10);
        v /= 10;
    } while (v);
    ts_write(p, (size_t)(e - p));
}
static inline void ts_print_int(int64_t v) {
    if (v < 0) ts_putc('-');
    ts_print_uint(v < 0 ? -(uint64_t)v : (uint64_t)v);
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

/* ---- arrays ----------------------------------------------------------- */

/* What the runtime needs to know about an element type. `retain` and
   `release` are NULL for plain data. */
typedef struct ts_arr_type {
    int64_t size;
    void (*retain)(void *items, int64_t n);
    void (*release)(void *items, int64_t n);
} ts_arr_type;

/* An array buffer. NULL is the empty array, so zeroed storage is valid. A
   buffer shared by several values is copied before it is changed. */
typedef struct ts_arr {
    ts_obj h;
    const ts_arr_type *t;
    int64_t count, cap;
    char *items;
} ts_arr;

static void ts_arr_destroy(ts_obj *o) {
    ts_arr *a = (ts_arr *)o;
    if (a->t->release) a->t->release(a->items, a->count);
    free(a->items);
}

static ts_arr *ts_arr_new(const ts_arr_type *t, int64_t cap) {
    ts_arr *a = ts_alloc(sizeof(ts_arr), ts_arr_destroy);
    a->t = t;
    a->count = 0;
    a->cap = cap;
    a->items = NULL;
    if (cap > 0) {
        a->items = malloc((size_t)(cap * t->size));
        if (!a->items) ts_fatal("out of memory");
    }
    return a;
}

static inline int64_t ts_arr_count(const ts_arr *a) { return a ? a->count : 0; }
static inline int64_t ts_arr_capacity(const ts_arr *a) { return a ? a->cap : 0; }

static inline void *ts_arr_at(const ts_arr *a, int64_t i) {
    if (i < 0 || i >= ts_arr_count(a)) ts_fatal("Index out of range");
    return a->items + i * a->t->size;
}

/* s.utf8: the bytes, as an array of UInt8. */
static ts_arr *ts_str_utf8(ts_str s, const ts_arr_type *t) {
    if (!s->len) return NULL;
    ts_arr *a = ts_arr_new(t, s->len);
    memcpy(a->items, s->data, (size_t)s->len);
    a->count = s->len;
    return a;
}

/* The length of the well-formed UTF-8 sequence at p (n bytes left), or
   minus the length of the maximal ill-formed subpart there (Unicode 3.9,
   which is what Swift replaces with one U+FFFD each). */
static int64_t ts_utf8_valid(const uint8_t *p, int64_t n) {
    uint8_t c = p[0], lo = 0x80, hi = 0xBF;
    int64_t len;
    if (c < 0x80) return 1;
    if (c >= 0xC2 && c <= 0xDF) len = 2;
    else if (c >= 0xE0 && c <= 0xEF) {
        len = 3;
        if (c == 0xE0) lo = 0xA0;
        if (c == 0xED) hi = 0x9F;
    } else if (c >= 0xF0 && c <= 0xF4) {
        len = 4;
        if (c == 0xF0) lo = 0x90;
        if (c == 0xF4) hi = 0x8F;
    } else return -1;
    for (int64_t i = 1; i < len; i++) {
        if (i >= n || p[i] < lo || p[i] > hi) return -i;
        lo = 0x80;
        hi = 0xBF;
    }
    return len;
}

/* String(decoding: bytes, as: UTF8.self). */
static ts_str ts_str_from_bytes(const ts_arr *a) {
    int64_t n = ts_arr_count(a);
    ts_sb b = { 0 };
    if (n) ts_sb_put(&b, (const char *)a->items, (size_t)n);
    return ts_sb_finish(&b);
}

static ts_str ts_str_from_utf8(const ts_arr *a) {
    int64_t n = ts_arr_count(a);
    const uint8_t *p = n ? (const uint8_t *)a->items : NULL;
    ts_sb b = { 0 };
    for (int64_t i = 0; i < n;) {
        int64_t k = ts_utf8_valid(p + i, n - i);
        if (k > 0) {
            ts_sb_put(&b, (const char *)p + i, (size_t)k);
            i += k;
        } else {
            ts_sb_put(&b, "\xEF\xBF\xBD", 3);
            i -= k;
        }
    }
    return ts_sb_finish(&b);
}

/* Makes `*p` uniquely referenced, with room for `need` elements. */
static void ts_arr_reserve(ts_arr **p, const ts_arr_type *t, int64_t need) {
    ts_arr *a = *p;
    if (a && TS_RC_LOAD(&a->h) == 1) {
        if (a->cap < need) {
            int64_t cap = a->cap ? a->cap * 2 : 4;
            while (cap < need) cap *= 2;
            a->items = realloc(a->items, (size_t)(cap * t->size));
            if (!a->items) ts_fatal("out of memory");
            a->cap = cap;
        }
        return;
    }
    int64_t n = ts_arr_count(a);
    ts_arr *b = ts_arr_new(t, need > n ? need : n);
    if (n) {
        memcpy(b->items, a->items, (size_t)(n * t->size));
        if (t->retain) t->retain(b->items, n);
    }
    b->count = n;
    ts_release(a);
    *p = b;
}

/* The address of element `i`, for changing it in place. */
static void *ts_arr_mut(ts_arr **p, const ts_arr_type *t, int64_t i) {
    if (i < 0 || i >= ts_arr_count(*p)) ts_fatal("Index out of range");
    ts_arr_reserve(p, t, 0);
    return (*p)->items + i * t->size;
}

static void ts_arr_insert(ts_arr **p, const ts_arr_type *t, const void *elem, int64_t i) {
    int64_t n = ts_arr_count(*p);
    if (i < 0 || i > n) ts_fatal("Array index is out of range");
    ts_arr_reserve(p, t, n + 1);
    char *at = (*p)->items + i * t->size;
    memmove(at + t->size, at, (size_t)((n - i) * t->size));
    memcpy(at, elem, (size_t)t->size);
    if (t->retain) t->retain(at, 1);
    (*p)->count = n + 1;
}

static inline void ts_arr_append(ts_arr **p, const ts_arr_type *t, const void *elem) {
    int64_t n = ts_arr_count(*p);
    ts_arr_reserve(p, t, n + 1);
    char *at = (*p)->items + n * t->size;
    memcpy(at, elem, (size_t)t->size);
    if (t->retain) t->retain(at, 1);
    (*p)->count = n + 1;
}

static void ts_arr_append_all(ts_arr **p, const ts_arr_type *t, ts_arr *b) {
    int64_t m = ts_arr_count(b);
    if (!m) return;
    ts_retain(b); /* `b` may be `*p` */
    int64_t n = ts_arr_count(*p);
    ts_arr_reserve(p, t, n + m);
    memcpy((*p)->items + n * t->size, b->items, (size_t)(m * t->size));
    if (t->retain) t->retain((*p)->items + n * t->size, m);
    (*p)->count = n + m;
    ts_release(b);
}

/* Moves element `i` out into `out` (which takes over its reference). */
static void ts_arr_remove(ts_arr **p, const ts_arr_type *t, int64_t i, void *out, const char *empty) {
    int64_t n = ts_arr_count(*p);
    if (n == 0 && empty) ts_fatal(empty);
    if (i < 0 || i >= n) ts_fatal("Index out of range");
    ts_arr_reserve(p, t, 0);
    char *at = (*p)->items + i * t->size;
    memcpy(out, at, (size_t)t->size);
    memmove(at, at + t->size, (size_t)((n - i - 1) * t->size));
    (*p)->count = n - 1;
}

static inline void ts_arr_clear(ts_arr **p) {
    ts_release(*p);
    *p = NULL;
}

static void ts_arr_swap(ts_arr **p, const ts_arr_type *t, int64_t i, int64_t j) {
    int64_t n = ts_arr_count(*p);
    if (i < 0 || i >= n || j < 0 || j >= n) ts_fatal("Index out of range");
    if (i == j) return;
    ts_arr_reserve(p, t, 0);
    char tmp[64], *a = (*p)->items + i * t->size, *b = (*p)->items + j * t->size;
    for (int64_t k = 0; k < t->size; k += (int64_t)sizeof tmp) {
        size_t m = (size_t)(t->size - k) < sizeof tmp ? (size_t)(t->size - k) : sizeof tmp;
        memcpy(tmp, a + k, m);
        memcpy(a + k, b + k, m);
        memcpy(b + k, tmp, m);
    }
}

/* A new array (+1) holding `n` copies of `elem`. */
static ts_arr *ts_arr_repeat(const ts_arr_type *t, const void *elem, int64_t n) {
    if (n < 0) ts_fatal("Can't construct Array with count < 0");
    if (n == 0) return NULL;
    ts_arr *a = ts_arr_new(t, n);
    for (int64_t i = 0; i < n; i++) memcpy(a->items + i * t->size, elem, (size_t)t->size);
    if (t->retain) t->retain(a->items, n);
    a->count = n;
    return a;
}

/* A new array (+1) with the elements of `a` and then `b`. */
static ts_arr *ts_arr_concat(const ts_arr_type *t, const ts_arr *a, const ts_arr *b) {
    int64_t n = ts_arr_count(a), m = ts_arr_count(b);
    if (n + m == 0) return NULL;
    ts_arr *r = ts_arr_new(t, n + m);
    if (n) memcpy(r->items, a->items, (size_t)(n * t->size));
    if (m) memcpy(r->items + n * t->size, b->items, (size_t)(m * t->size));
    if (t->retain) t->retain(r->items, n + m);
    r->count = n + m;
    return r;
}

static ts_arr *ts_arr_reversed(const ts_arr_type *t, const ts_arr *a) {
    int64_t n = ts_arr_count(a);
    if (!n) return NULL;
    ts_arr *r = ts_arr_new(t, n);
    for (int64_t i = 0; i < n; i++) memcpy(r->items + i * t->size, a->items + (n - 1 - i) * t->size, (size_t)t->size);
    if (t->retain) t->retain(r->items, n);
    r->count = n;
    return r;
}

typedef bool (*ts_eq_fn)(const void *, const void *);
typedef int (*ts_cmp_fn)(const void *, const void *);

static int64_t ts_arr_index_of(const ts_arr *a, const void *x, ts_eq_fn eq) {
    for (int64_t i = 0; i < ts_arr_count(a); i++) {
        if (eq(a->items + i * a->t->size, x)) return i;
    }
    return -1;
}

static bool ts_arr_eq(const ts_arr *a, const ts_arr *b, ts_eq_fn eq) {
    int64_t n = ts_arr_count(a);
    if (n != ts_arr_count(b)) return false;
    if (a == b) return true;
    for (int64_t i = 0; i < n; i++) {
        if (!eq(a->items + i * a->t->size, b->items + i * b->t->size)) return false;
    }
    return true;
}

/* Index of the smallest (`sign` 1) or largest (`sign` -1) element, or -1. */
static int64_t ts_arr_extreme(const ts_arr *a, ts_cmp_fn cmp, int sign) {
    int64_t best = -1;
    for (int64_t i = 0; i < ts_arr_count(a); i++) {
        if (best < 0 || sign * cmp(a->items + i * a->t->size, a->items + best * a->t->size) < 0) best = i;
    }
    return best;
}

/* A stable merge sort, like Swift's: an element moves ahead of another only
   when it compares lower. The functions are inlined into each program's sorts,
   where the size of an element and the comparison are known. */
#if defined(__GNUC__)
#define TS_SORT static inline __attribute__((always_inline))
#else
#define TS_SORT static inline
#endif
#define TS_SORT_RUN 8
#define TS_SORT_ONE 64

typedef int (*ts_cmp_ctx_fn)(void *ctx, const void *a, const void *b);

/* Merges the sorted items lo..<mid and mid..<hi; `tmp` has room for the first of them. */
TS_SORT void ts_sort_merge(char *items, int64_t lo, int64_t mid, int64_t hi, char *tmp, int64_t size, ts_cmp_ctx_fn cmp, void *ctx) {
    char *right = items + mid * size, *end = items + hi * size;
    if (cmp(ctx, right, right - size) >= 0) return; /* in order already */
    char *left = tmp, *left_end = tmp + (mid - lo) * size, *out = items + lo * size;
    memcpy(tmp, out, (size_t)(left_end - left));
    while (left < left_end && right < end) {
        bool less = cmp(ctx, right, left) < 0;
        memcpy(out, less ? right : left, (size_t)size);
        right += less ? size : 0;
        left += less ? 0 : size;
        out += size;
    }
    memcpy(out, left, (size_t)(left_end - left));
}

TS_SORT void ts_sort_items(char *items, int64_t n, int64_t size, ts_cmp_ctx_fn cmp, void *ctx) {
    /* Short runs by insertion. */
    char one[TS_SORT_ONE];
    char *item = size <= TS_SORT_ONE ? one : malloc((size_t)size);
    int64_t half = TS_SORT_RUN; /* the longest first half of a merge */
    while (half * 2 < n) half *= 2;
    char *tmp = n > TS_SORT_RUN ? malloc((size_t)(half * size)) : NULL;
    if (!item || (n > TS_SORT_RUN && !tmp)) ts_fatal("out of memory");
    for (int64_t lo = 0; lo < n; lo += TS_SORT_RUN) {
        int64_t hi = n - lo > TS_SORT_RUN ? lo + TS_SORT_RUN : n;
        for (int64_t i = lo + 1; i < hi; i++) {
            char *at = items + i * size, *first = items + lo * size;
            if (cmp(ctx, at, at - size) >= 0) continue;
            memcpy(item, at, (size_t)size);
            do {
                memcpy(at, at - size, (size_t)size);
                at -= size;
            } while (at > first && cmp(ctx, item, at - size) < 0);
            memcpy(at, item, (size_t)size);
        }
    }
    for (int64_t w = TS_SORT_RUN; w < n; w *= 2) {
        for (int64_t lo = 0; lo < n - w; lo += 2 * w) {
            ts_sort_merge(items, lo, lo + w, n - lo > 2 * w ? lo + 2 * w : n, tmp, size, cmp, ctx);
        }
    }
    free(tmp);
    if (item != one) free(item);
}

TS_SORT void ts_arr_sort_ctx(ts_arr **p, const ts_arr_type *t, ts_cmp_ctx_fn cmp, void *ctx) {
    if (ts_arr_count(*p) < 2) return;
    ts_arr_reserve(p, t, 0);
    ts_sort_items((*p)->items, (*p)->count, t->size, cmp, ctx);
}

TS_SORT int ts_cmp_plain(void *ctx, const void *a, const void *b) { return (*(ts_cmp_fn *)ctx)(a, b); }

TS_SORT void ts_arr_sort(ts_arr **p, const ts_arr_type *t, ts_cmp_fn cmp) {
    ts_arr_sort_ctx(p, t, ts_cmp_plain, &cmp);
}

TS_SORT ts_arr *ts_arr_sorted(const ts_arr_type *t, ts_arr *a, ts_cmp_fn cmp) {
    ts_arr *r = ts_retain(a);
    ts_arr_sort(&r, t, cmp);
    return r;
}

static ts_str ts_arr_join(const ts_arr *a, ts_str sep) {
    ts_sb b = { 0 };
    for (int64_t i = 0; i < ts_arr_count(a); i++) {
        ts_str s = ((ts_str *)a->items)[i];
        if (i) ts_sb_put(&b, sep->data, (size_t)sep->len);
        ts_sb_put(&b, s->data, (size_t)s->len);
    }
    return ts_sb_finish(&b);
}

/* ---- dictionaries ----------------------------------------------------- */

/* Every entry starts with this header; key and value follow at the offsets
   in the type descriptor. A removed entry stays as a tombstone (`live` 0)
   until the table is rebuilt. */
typedef struct ts_dent {
    uint64_t hash;
    int64_t live;
} ts_dent;

typedef struct ts_dict_type {
    int64_t esize, koff, ksize, voff, vsize;
    uint64_t (*hash)(const void *key);
    bool (*eq)(const void *a, const void *b);
    /* Reference counting of one key or value; NULL for plain data. */
    void (*kretain)(void *key);
    void (*krelease)(void *key);
    void (*vretain)(void *val);
    void (*vrelease)(void *val);
} ts_dict_type;

static void ts_dent_retain(const ts_dict_type *t, ts_dent *e) {
    if (t->kretain) t->kretain((char *)e + t->koff);
    if (t->vretain) t->vretain((char *)e + t->voff);
}

/* Entries are kept in insertion order; `slots` is an open-addressing index
   into them (-1 for an empty slot). NULL is the empty dictionary. */
typedef struct ts_dict {
    ts_obj h;
    const ts_dict_type *t;
    int64_t count, used, cap, nslots;
    char *entries;
    int64_t *slots;
} ts_dict;

#define TS_DENT(d, i) ((ts_dent *)((d)->entries + (i) * (d)->t->esize))

static void ts_dict_destroy(ts_obj *o) {
    ts_dict *d = (ts_dict *)o;
    for (int64_t i = 0; i < d->used; i++) {
        char *e = (char *)TS_DENT(d, i);
        if (!((ts_dent *)e)->live) continue;
        if (d->t->krelease) d->t->krelease(e + d->t->koff);
        if (d->t->vrelease) d->t->vrelease(e + d->t->voff);
    }
    free(d->entries);
    free(d->slots);
}

static inline int64_t ts_dict_count(const ts_dict *d) { return d ? d->count : 0; }

static inline uint64_t ts_mix(uint64_t x);
static uint64_t ts_hash_f64(double d) {
    if (d == 0) d = 0; /* -0.0 hashes like 0.0 */
    uint64_t u;
    memcpy(&u, &d, sizeof u);
    return ts_mix(u);
}
static inline uint64_t ts_mix(uint64_t x) {
    x += 0x9E3779B97F4A7C15u;
    x = (x ^ (x >> 30)) * 0xBF58476D1CE4E5B9u;
    x = (x ^ (x >> 27)) * 0x94D049BB133111EBu;
    return x ^ (x >> 31);
}

/* A table with room for `cap` entries, holding the live entries of `src`
   (whose references it takes over unless `share`, which retains them). */
static ts_dict *ts_dict_build(const ts_dict_type *t, int64_t cap, const ts_dict *src, bool share) {
    ts_dict *d = ts_alloc(sizeof(ts_dict), ts_dict_destroy);
    if (cap < 4) cap = 4;
    int64_t nslots = 8;
    while (nslots < cap * 2) nslots *= 2;
    d->t = t;
    d->count = d->used = 0;
    d->cap = cap;
    d->nslots = nslots;
    d->entries = malloc((size_t)(cap * t->esize));
    d->slots = malloc((size_t)nslots * sizeof(int64_t));
    if (!d->entries || !d->slots) ts_fatal("out of memory");
    for (int64_t i = 0; i < nslots; i++) d->slots[i] = -1;
    for (int64_t i = 0; src && i < src->used; i++) {
        ts_dent *e = TS_DENT(src, i);
        if (!e->live) continue;
        int64_t k = d->used++;
        memcpy(TS_DENT(d, k), e, (size_t)t->esize);
        if (share) ts_dent_retain(t, TS_DENT(d, k));
        uint64_t s = e->hash & (uint64_t)(nslots - 1);
        while (d->slots[s] >= 0) s = (s + 1) & (uint64_t)(nslots - 1);
        d->slots[s] = k;
    }
    d->count = d->used;
    return d;
}

/* Index of the live entry for `key`, or -1. */
static int64_t ts_dict_find(const ts_dict *d, const void *key, uint64_t h) {
    if (!d || !d->count) return -1;
    uint64_t mask = (uint64_t)(d->nslots - 1);
    for (uint64_t s = h & mask;; s = (s + 1) & mask) {
        int64_t k = d->slots[s];
        if (k < 0) return -1;
        ts_dent *e = TS_DENT(d, k);
        if (e->live && e->hash == h && d->t->eq((char *)e + d->t->koff, key)) return k;
    }
}

/* Makes `*p` uniquely referenced with room to add one entry. */
static void ts_dict_unique(ts_dict **p, const ts_dict_type *t, bool adding) {
    ts_dict *d = *p;
    if (d && TS_RC_LOAD(&d->h) == 1) {
        if (!adding || d->used < d->cap) return;
        /* Full: rebuild without tombstones, growing if mostly live. */
        ts_dict *n = ts_dict_build(t, d->count * 2 > d->cap ? d->cap * 2 : d->cap, d, false);
        d->used = 0; /* the entries moved */
        ts_release(d);
        *p = n;
        return;
    }
    int64_t n = ts_dict_count(d);
    ts_dict *c = ts_dict_build(t, adding ? n + 1 : n, d, true);
    ts_release(d);
    *p = c;
}

static void ts_dict_add(ts_dict *d, const void *key, const void *val, uint64_t h) {
    const ts_dict_type *t = d->t;
    int64_t k = d->used++;
    ts_dent *e = TS_DENT(d, k);
    e->hash = h;
    e->live = 1;
    memcpy((char *)e + t->koff, key, (size_t)t->ksize);
    memcpy((char *)e + t->voff, val, (size_t)t->vsize);
    ts_dent_retain(t, e);
    uint64_t mask = (uint64_t)(d->nslots - 1), s = h & mask;
    while (d->slots[s] >= 0) s = (s + 1) & mask;
    d->slots[s] = k;
    d->count++;
}

/* `d[key] = val`. */
static void ts_dict_set(ts_dict **p, const ts_dict_type *t, const void *key, const void *val) {
    uint64_t h = t->hash(key);
    ts_dict_unique(p, t, true);
    int64_t k = ts_dict_find(*p, key, h);
    if (k < 0) {
        ts_dict_add(*p, key, val, h);
        return;
    }
    char *v = (char *)TS_DENT(*p, k) + t->voff;
    if (t->vretain) t->vretain((void *)val);
    if (t->vrelease) t->vrelease(v);
    memcpy(v, val, (size_t)t->vsize);
}

/* Adds a literal's entry, trapping on a repeated key. */
static void ts_dict_lit(ts_dict **p, const ts_dict_type *t, const void *key, const void *val) {
    if (ts_dict_find(*p, key, t->hash(key)) >= 0) ts_fatal("Dictionary literal contains duplicate keys");
    ts_dict_set(p, t, key, val);
}

/* Removes `key`, moving its value into `out` (which takes over the
   reference). Returns whether it was present. */
static bool ts_dict_remove(ts_dict **p, const ts_dict_type *t, const void *key, void *out) {
    uint64_t h = t->hash(key);
    if (ts_dict_find(*p, key, h) < 0) return false;
    ts_dict_unique(p, t, false);
    int64_t k = ts_dict_find(*p, key, h);
    char *e = (char *)TS_DENT(*p, k);
    if (out) memcpy(out, e + t->voff, (size_t)t->vsize);
    else if (t->vrelease) t->vrelease(e + t->voff);
    if (t->krelease) t->krelease(e + t->koff);
    ((ts_dent *)e)->live = 0;
    (*p)->count--;
    return true;
}

/* The address of the value for `key`, inserting `dflt` first if missing. */
static void *ts_dict_slot(ts_dict **p, const ts_dict_type *t, const void *key, const void *dflt) {
    uint64_t h = t->hash(key);
    ts_dict_unique(p, t, true);
    int64_t k = ts_dict_find(*p, key, h);
    if (k < 0) {
        ts_dict_add(*p, key, dflt, h);
        k = (*p)->used - 1;
    }
    return (char *)TS_DENT(*p, k) + t->voff;
}

/* The value for `key` (borrowed), or NULL. */
static inline void *ts_dict_get(const ts_dict *d, const void *key) {
    if (!d) return NULL;
    int64_t k = ts_dict_find(d, key, d->t->hash(key));
    return k < 0 ? NULL : (char *)TS_DENT(d, k) + d->t->voff;
}

static inline void ts_dict_clear(ts_dict **p) {
    ts_release(*p);
    *p = NULL;
}

/* A new array (+1) of the keys (`off` = koff) or values (`off` = voff). */
static ts_arr *ts_dict_column(const ts_dict *d, const ts_arr_type *at, bool keys) {
    int64_t n = ts_dict_count(d);
    if (!n) return NULL;
    ts_arr *a = ts_arr_new(at, n);
    int64_t off = keys ? d->t->koff : d->t->voff;
    for (int64_t i = 0, j = 0; i < d->used; i++) {
        ts_dent *e = TS_DENT(d, i);
        if (e->live) memcpy(a->items + (j++) * at->size, (char *)e + off, (size_t)at->size);
    }
    if (at->retain) at->retain(a->items, n);
    a->count = n;
    return a;
}

static bool ts_dict_eq(const ts_dict *a, const ts_dict *b, ts_eq_fn veq) {
    if (ts_dict_count(a) != ts_dict_count(b)) return false;
    if (a == b || !ts_dict_count(a)) return true;
    for (int64_t i = 0; i < a->used; i++) {
        ts_dent *e = TS_DENT(a, i);
        if (!e->live) continue;
        void *v = ts_dict_get(b, (char *)e + a->t->koff);
        if (!v || !veq((char *)e + a->t->voff, v)) return false;
    }
    return true;
}

/* ---- program ---------------------------------------------------------- */

"#;

/// In a library, one thread at a time runs `@_cdecl` functions, because the
/// others would share the program's state. C code that they call may call
/// them again.
const LIBRARY_LOCK: &str = r#"#if defined(TS_NO_MAIN) && (defined(__linux__) || defined(__APPLE__))
#include <pthread.h>
static pthread_mutex_t ts_lib_lock = PTHREAD_MUTEX_INITIALIZER;
static _Thread_local int ts_lib_calls;
#define TS_LIB_ENTER() do { if (ts_lib_calls++ == 0) pthread_mutex_lock(&ts_lib_lock); } while (0)
#define TS_LIB_LEAVE() do { if (--ts_lib_calls == 0) pthread_mutex_unlock(&ts_lib_lock); } while (0)
#else
#define TS_LIB_ENTER() ((void)0)
#define TS_LIB_LEAVE() ((void)0)
#endif

"#;

/// The C type of `t` with the name `name` after it, as headers declare
/// parameters, results and fields.
fn c_declarator(checked: &Checked, t: Type, name: &str) -> String {
    let spaced = |t: String| if name.is_empty() { t } else { format!("{t} {name}") };
    if let Some(elems) = t.tuple_elems() {
        // A C array, or parts of several types.
        return if elems.iter().all(|(_, e)| *e == elems[0].1) {
            c_declarator(checked, elems[0].1, &format!("{name}[{}]", elems.len()))
        } else {
            let parts: Vec<String> =
                elems.iter().enumerate().map(|(i, (_, e))| c_declarator(checked, *e, &format!("_{i}"))).collect();
            spaced(format!("struct {{ {}; }}", parts.join("; ")))
        };
    }
    let pointer = t.optional_inner().unwrap_or(t);
    spaced(match (pointer.pointer_info(), t) {
        (Some((p, mutable)), _) => {
            format!("{}{} *", if mutable { "" } else { "const " }, c_declarator(checked, p, ""))
        }
        (_, Type::Struct(id)) => {
            // `Pair_Int32_Bool` for `Pair<Int32, Bool>`.
            let name = crate::modules::plain(&checked.structs[id.0 as usize].name);
            let words = name.split(|c: char| !c.is_alphanumeric() && c != '_').filter(|w| !w.is_empty());
            words.collect::<Vec<_>>().join("_")
        }
        _ => c_type(t),
    })
}

/// Puts the structs that `t` holds into `out`, each after those it holds,
/// and those it points to into `later`.
fn c_structs(checked: &Checked, t: Type, out: &mut Vec<Type>, later: &mut Vec<Type>) {
    if let Some((p, _)) = t.optional_inner().unwrap_or(t).pointer_info() {
        later.push(p);
    } else if let Some(elems) = t.tuple_elems() {
        elems.iter().for_each(|(_, e)| c_structs(checked, *e, out, later));
    } else if let Type::Struct(id) = t
        && !out.contains(&t)
    {
        checked.structs[id.0 as usize].fields.iter().for_each(|f| c_structs(checked, f.ty, out, later));
        out.push(t);
    }
}

/// The C header of a library built from `checked`: the structs its
/// `@_cdecl` functions take or return, and their prototypes.
pub fn c_header(checked: &Checked, name: &str) -> String {
    let guard: String =
        name.chars().map(|c| if c.is_ascii_alphanumeric() { c.to_ascii_uppercase() } else { '_' }).collect();
    let mut out = format!(
        "// Generated by tinyswift from the module's '@_cdecl' functions.\n#ifndef {guard}_H\n#define {guard}_H\n\n\
         #include <stdbool.h>\n#include <stdint.h>\n\n#ifdef __cplusplus\nextern \"C\" {{\n#endif\n\n"
    );
    let signature = |sym: &String| {
        let sig = &checked.funcs[sym];
        (&sig.params, sig.ret)
    };
    let (mut structs, mut later) = (Vec::new(), Vec::new());
    for (_, sym) in &checked.c_exports {
        let (params, ret) = signature(sym);
        for t in params.iter().chain([&ret]) {
            later.push(*t);
            while let Some(t) = later.pop() {
                c_structs(checked, t, &mut structs, &mut later);
            }
        }
    }
    // First the names, for pointers.
    for t in &structs {
        let n = c_declarator(checked, *t, "");
        out.push_str(&format!("typedef struct {n} {n};\n"));
    }
    for t in &structs {
        let Type::Struct(id) = t else { continue };
        out.push_str(&format!("\nstruct {} {{\n", c_declarator(checked, *t, "")));
        for f in &checked.structs[id.0 as usize].fields {
            out.push_str(&format!("    {};\n", c_declarator(checked, f.ty, &f.name)));
        }
        out.push_str("};\n");
    }
    if !structs.is_empty() {
        out.push('\n');
    }
    for (cname, sym) in &checked.c_exports {
        let (params, ret) = signature(sym);
        let ps: Vec<String> = params.iter().map(|t| c_declarator(checked, *t, "")).collect();
        let ps = if ps.is_empty() { "void".to_string() } else { ps.join(", ") };
        out.push_str(&format!("{};\n", c_declarator(checked, ret, &format!("{cname}({ps})"))));
    }
    out.push_str("\n#ifdef __cplusplus\n}\n#endif\n\n#endif\n");
    out
}
