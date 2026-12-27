// C libraries (`build --emit-library`): the functions that `@_cdecl("name")`
// exports, the header that declares them, and what C code calls.
//
// C calls a function of the generated C source, which passes numbers and
// pointers on to a tinyIR function named `$export:name`, and structs by
// address, so no back end needs C's rules for passing structs. That one
// makes the objects that the program's functions take (`lowerExport` in
// lowerpointers.swift).
//
// A library has memory of its own, as a program does, so the C function
// sets that up when it is called first. Only one thread at a time runs code
// of the library: the others wait for it to return.

struct CExport {
    // The C function's name.
    let name: String
    let sig: Sig
}

extension Checker {
    // The `@_cdecl` functions of `source`, checked to have a C signature.
    func checkCDecls(_ source: File) throws -> [CExport] {
        var out: [CExport] = []
        for e in source.cdecls {
            // Generic ones aren't functions yet.
            var decls: [FuncDecl] = []
            for item in source.items {
                if case .function(let f) = item, f.name == e.function, f.generics.isEmpty {
                    decls.append(f)
                }
            }
            if decls.count > 1 {
                throw CheckError(message: "'@_cdecl' cannot export overloaded function '\(e.function)'", at: e.at)
            }
            var found: Sig? = nil
            for s in funcs where s.name == e.function && s.decl == e.at {
                found = s
            }
            guard let sig = found, !decls.isEmpty, sig.throwsType == nil, !sig.isAsync,
                !sig.inouts.contains(true)
            else {
                throw CheckError(
                    message: "'@_cdecl' functions cannot be generic, throw, be async or take 'inout' parameters",
                    at: e.at)
            }
            for t in sig.params + [sig.ret] where !isCType(t) && !isCStruct(t) && !same(t, .void) {
                throw CheckError(message: "'@_cdecl' function type '\(display(t))' cannot be represented in C", at: e.at)
                    .noted("C functions take integers, floating-point numbers, Bool, pointers and structs of those")
            }
            if out.contains(where: { $0.name == e.name }) {
                throw CheckError(message: "two '@_cdecl' functions are named '\(e.name)'", at: e.at)
            }
            out.append(CExport(name: e.name, sig: sig))
        }
        return out
    }

    // ---- the header ------------------------------------------------------

    // The C type of `t` with the name `name` after it, as headers declare
    // parameters, results and fields.
    func cDeclarator(_ t: Ty, _ name: String) -> String {
        let after = name.isEmpty ? "" : " " + name
        switch optionalInner(t) ?? t {
        case .tuple(_, let ts):
            // A C array, or parts of several types.
            if ts.allSatisfy({ same($0, ts[0]) }) {
                return cDeclarator(ts[0], "\(name)[\(ts.count)]")
            }
            var parts = ""
            for i in 0..<ts.count {
                parts += " \(cDeclarator(ts[i], "_\(i)"));"
            }
            return "struct {\(parts) }" + after
        case .pointer(let to, let mutable):
            return (mutable ? "" : "const ") + cDeclarator(to, "") + " *" + after
        case .named(let n):
            // `Pair_Int32_Bool` for `Pair<Int32, Bool>`.
            var words = [""]
            for ch in plain(display(.named(n))) {
                if isNameCharacter(ch) {
                    words[words.count - 1].append(ch)
                } else if !words[words.count - 1].isEmpty {
                    words.append("")
                }
            }
            if words[words.count - 1].isEmpty {
                words.removeLast()
            }
            return words.joined(separator: "_") + after
        case .void:
            return "void" + after
        case .bool:
            return "bool" + after
        case .double:
            return "double" + after
        case .sized("Float"):
            return "float" + after
        default:
            let (bits, signed) = intInfo(t) ?? (64, true)
            return (signed ? "int" : "uint") + "\(bits)_t" + after
        }
    }

    // Puts the structs that `t` holds into `out`, each after those it holds,
    // and what it points to into `later`.
    func cStructs(_ t: Ty, _ out: inout [String], _ later: inout [Ty]) {
        switch optionalInner(t) ?? t {
        case .pointer(let to, _):
            later.append(to)
        case .tuple(_, let ts):
            for x in ts {
                cStructs(x, &out, &later)
            }
        case .named(let n):
            if out.contains(n) {
                return
            }
            for f in structs[n]!.fields {
                cStructs(f.ty!, &out, &later)
            }
            out.append(n)
        default:
            break
        }
    }

    // `Vec2 geo_add(Vec2, Vec2)`, or with the names `a0`, `a1`, ...
    func cPrototype(_ e: CExport, _ named: Bool) -> String {
        var params: [String] = []
        for k in 0..<e.sig.params.count {
            params.append(cDeclarator(e.sig.params[k], named ? "a\(k)" : ""))
        }
        let list = params.isEmpty ? "void" : params.joined(separator: ", ")
        return cDeclarator(e.sig.ret, "\(e.name)(\(list))")
    }

    // The header of the library `name`, as `c_header` in src/codegen_c.rs
    // writes it.
    func cHeader(_ name: String) -> String {
        var guardName = ""
        for u in name.unicodeScalars {
            let ch = Character(u)
            guardName += u.isASCII && isNameCharacter(ch) ? String(ch).uppercased() : "_"
        }
        var lines = [
            "// Generated by tinyswift from the module's '@_cdecl' functions.", "#ifndef \(guardName)_H",
            "#define \(guardName)_H", "", "#include <stdbool.h>", "#include <stdint.h>", "", "#ifdef __cplusplus",
            "extern \"C\" {", "#endif", "",
        ]
        var held: [String] = []
        var later: [Ty] = []
        for e in cExports {
            for t in e.sig.params + [e.sig.ret] {
                later.append(t)
                while let x = later.popLast() {
                    cStructs(x, &held, &later)
                }
            }
        }
        // First the names, for pointers.
        for n in held {
            let c = cDeclarator(.named(n), "")
            lines.append("typedef struct \(c) \(c);")
        }
        for n in held {
            lines += ["", "struct \(cDeclarator(.named(n), "")) {"]
            for f in structs[n]!.fields {
                lines.append("    \(cDeclarator(f.ty!, f.name));")
            }
            lines.append("};")
        }
        if !held.isEmpty {
            lines.append("")
        }
        for e in cExports {
            lines.append(cPrototype(e, false) + ";")
        }
        lines += ["", "#ifdef __cplusplus", "}", "#endif", "", "#endif", ""]
        return lines.joined(separator: "\n")
    }

    // ---- the C source ----------------------------------------------------

    // The C type in which the tinyIR function of an export takes or returns
    // a `t`.
    func cCarrier(_ t: Ty) -> String {
        switch t {
        case .double:
            return "double"
        case .sized("Float"):
            return "float"
        case .void:
            return "void"
        case .pointer:
            return "void *"
        default:
            return isCStruct(t) ? "void *" : "int64_t"
        }
    }

    // The definitions of the functions that `header` declares.
    func cSource(_ header: String) -> String {
        var lines = [
            header, "#include <pthread.h>", "#ifdef TS_PARALLEL", "#define TS_LIB_FLUSH ts_par_flush", "#else",
            "#define TS_LIB_FLUSH ts_rt_flush", "#endif", "void ts_lib_start(void);", "void TS_LIB_FLUSH(void);",
            "static pthread_mutex_t ts_lib_lock = PTHREAD_MUTEX_INITIALIZER;",
            "/* The calls that this thread is in: C code that the library calls may",
            "   call it again. */", "static _Thread_local int ts_lib_calls;", "static void ts_lib_enter(void) {",
            "    if (ts_lib_calls++) return;", "    pthread_mutex_lock(&ts_lib_lock);", "    ts_lib_start();", "}",
            "static void ts_lib_leave(void) {", "    TS_LIB_FLUSH();",
            "    if (--ts_lib_calls == 0) pthread_mutex_unlock(&ts_lib_lock);", "}", "",
        ]
        for e in cExports {
            var types: [String] = []
            var args: [String] = []
            for k in 0..<e.sig.params.count {
                types.append(cCarrier(e.sig.params[k]))
                args.append((isCStruct(e.sig.params[k]) ? "&a" : "a") + "\(k)")
            }
            var ret = cCarrier(e.sig.ret)
            var result = "r = "
            if same(e.sig.ret, .void) {
                result = ""
            } else if isCStruct(e.sig.ret) {
                types.append("void *")
                args.append("&r")
                ret = "void"
                result = ""
            }
            let hasResult = !same(e.sig.ret, .void)
            lines.append("\(ret) ts_lib_\(e.name)(\(types.isEmpty ? "void" : types.joined(separator: ", ")));")
            lines.append(cPrototype(e, true) + " {")
            if hasResult {
                lines.append("    \(cDeclarator(e.sig.ret, "r"));")
            }
            lines += [
                "    ts_lib_enter();", "    \(result)ts_lib_\(e.name)(\(args.joined(separator: ", ")));",
                "    ts_lib_leave();",
            ]
            if hasResult {
                lines.append("    return r;")
            }
            lines.append("}")
        }
        lines.append("")
        return lines.joined(separator: "\n")
    }
}
