// The C back end: compiles tinyIR, with the runtime library linked in
// (`emit-ir --linked` of the Rust compiler, see src/ir/text.rs), to one C
// file. It is for processors that Cranelift and LLVM don't have, and for
// people who want to read or change the C.
//
// The code has the memory model of the other tinyIR back ends: addresses are
// offsets into one linear memory, which `ts_base` points to. A tinyIR value
// becomes a C variable of the matching type, a block becomes a label, and a
// jump assigns the target's parameters. Constants are written where they are
// used. Checked arithmetic uses the overflow built-ins of GCC and clang.

// The tinyIR has something that the back end doesn't know.
struct CBackendError: Error {
    let message: String
}

// The C type of a tinyIR value of the type named `t`: anything but numbers
// and `Bool` is an address.
func cValueType(_ t: String) -> String {
    switch t {
    case "Bool":
        return "bool"
    case "Double":
        return "double"
    case "Float":
        return "float"
    case "Int8":
        return "int8_t"
    case "Int16":
        return "int16_t"
    case "Int32":
        return "int32_t"
    case "UInt8":
        return "uint8_t"
    case "UInt16":
        return "uint16_t"
    case "UInt32":
        return "uint32_t"
    case "UInt", "UInt64":
        return "uint64_t"
    default:
        return "int64_t"
    }
}

// The start of the name `n`, for a name in C: `_append` for
// `append(_:)([Int], Int)`.
func readable(_ n: String) -> String {
    var out: [UInt8] = [95]
    for b in n.hasPrefix("rt:_ts") ? Array(String(n.dropFirst(6)).utf8) : Array(n.utf8) {
        let isWord = b == 95 || (b >= 48 && b <= 57) || (b >= 65 && b <= 90) || (b >= 97 && b <= 122)
        if isWord && out.count < 40 {
            out.append(b)
        } else if out.count > 1 && b != 32 {
            break
        }
    }
    return out.count > 1 ? String(decoding: out, as: UTF8.self) : ""
}

func cBits(_ c: String) -> Int {
    switch c {
    case "int8_t", "uint8_t":
        return 8
    case "int16_t", "uint16_t":
        return 16
    case "int32_t", "uint32_t":
        return 32
    default:
        return 64
    }
}

func isSigned(_ c: String) -> Bool {
    return c.hasPrefix("i")
}

func isFloating(_ c: String) -> Bool {
    return c == "double" || c == "float"
}

// `INT8_MAX` for `int8_t` and "MAX".
func cLimit(_ c: String, _ which: String) -> String {
    return (isSigned(c) ? "INT" : "UINT") + "\(cBits(c))_" + which
}

// A C string literal of `bytes`.
func cLiteral(_ bytes: [UInt8]) -> String {
    var out: [UInt8] = [34]
    for b in bytes {
        switch b {
        case 10:
            out += [92, 110]
        case 34, 92, 63:
            // A question mark may start a trigraph.
            out += [92, b]
        case 32..<127:
            out.append(b)
        default:
            out += [92, 48 + (b >> 6), 48 + (b >> 3) & 7, 48 + b & 7]
        }
    }
    out.append(34)
    return String(decoding: out, as: UTF8.self)
}

// `items` separated by commas, in lines of about 100 columns.
func wrapped(_ items: [String], _ indent: String) -> String {
    var out = ""
    var column = indent.utf8.count
    for i in 0..<items.count {
        if i > 0 {
            if column + items[i].utf8.count > 98 {
                out += ",\n" + indent
                column = indent.utf8.count
            } else {
                out += ", "
            }
        }
        out += items[i]
        column += items[i].utf8.count + 2
    }
    return out
}

// What every program starts with, after the runtime's C source.
let cPrelude = [
    "#include <stdbool.h>",
    "#include <stdint.h>",
    "#include <string.h>",
    "",
    "#define TS_STR_(x) #x",
    "#define TS_STR(x) TS_STR_(x)",
    "#define TS_SYM(n) TS_STR(__USER_LABEL_PREFIX__) n",
    "/* Short functions that loops call all the time. */",
    "#if defined(__OPTIMIZE__) && !defined(__OPTIMIZE_SIZE__)",
    "#define TS_FAST inline __attribute__((always_inline))",
    "#else",
    "#define TS_FAST inline",
    "#endif",
    "#define TS_RARE(c) __builtin_expect(!!(c), 0)",
    "#define TS_TRAP(s) ts_rt_trap(s \"\\n\", (int64_t)sizeof(s))",
    "#define TS_OVERFLOW \"Fatal error: Arithmetic overflow\"",
    "#define TS_BITS \"Fatal error: Not enough bits to represent the passed value\"",
    "",
    "typedef uint8_t __attribute__((may_alias)) ts_at_bool;",
    "typedef int8_t __attribute__((may_alias)) ts_at_int8_t;",
    "typedef uint8_t __attribute__((may_alias)) ts_at_uint8_t;",
    "typedef int16_t __attribute__((may_alias, aligned(1))) ts_at_int16_t;",
    "typedef uint16_t __attribute__((may_alias, aligned(1))) ts_at_uint16_t;",
    "typedef int32_t __attribute__((may_alias, aligned(1))) ts_at_int32_t;",
    "typedef uint32_t __attribute__((may_alias, aligned(1))) ts_at_uint32_t;",
    "typedef int64_t __attribute__((may_alias, aligned(1))) ts_at_int64_t;",
    "typedef uint64_t __attribute__((may_alias, aligned(1))) ts_at_uint64_t;",
    "typedef float __attribute__((may_alias, aligned(1))) ts_at_float;",
    "typedef double __attribute__((may_alias, aligned(1))) ts_at_double;",
    "",
    "/* The real address for one in linear memory, and back. */",
    "#ifndef TS_NO_ALLOC",
    "#define TS_AT(T, a) (*(ts_at_##T *)(m + (a)))",
    "static inline void *ts_native(char *m, int64_t a) { return a ? m + a : 0; }",
    "static inline int64_t ts_linear(char *m, const void *p) {",
    "    return p ? (int64_t)((intptr_t)p - (intptr_t)m) : 0;",
    "}",
    "#else",
    "#define TS_AT(T, a) (*(ts_at_##T *)ts_place(a))",
    "static inline void *ts_native(const char *m, int64_t a) { return a ? ts_place(a) : 0; }",
    "static inline int64_t ts_linear(const char *m, const void *p) {",
    "    return p ? (int64_t)(uintptr_t)p + TS_REAL : 0;",
    "}",
    "#endif",
    "",
    "/* Swift's smart shifts of integers of `bits` bits: by a negative amount, the",
    "   other way. */",
    "static inline int64_t ts_shl_s(int64_t a, int64_t n, int bits) {",
    "    if (n >= bits) return 0;",
    "    if (n >= 0) return (int64_t)((uint64_t)a << n);",
    "    return a >> (n > -64 ? -n : 63);",
    "}",
    "static inline uint64_t ts_shl_u(uint64_t a, int64_t n, int bits) {",
    "    if (n >= bits) return 0;",
    "    if (n >= 0) return a << n;",
    "    return n > -64 ? a >> -n : 0;",
    "}",
    "static inline int64_t ts_shr_s(int64_t a, int64_t n, int bits) {",
    "    return ts_shl_s(a, n == INT64_MIN ? INT64_MAX : -n, bits);",
    "}",
    "static inline uint64_t ts_shr_u(uint64_t a, int64_t n, int bits) {",
    "    return ts_shl_u(a, n == INT64_MIN ? INT64_MAX : -n, bits);",
    "}",
    "",
    "static inline double ts_to_double(uint64_t b) { double x; memcpy(&x, &b, 8); return x; }",
    "static inline float ts_to_float(uint32_t b) { float x; memcpy(&x, &b, 4); return x; }",
    "static inline uint64_t ts_double_bits(double x) { uint64_t b; memcpy(&b, &x, 8); return b; }",
    "static inline uint32_t ts_float_bits(float x) { uint32_t b; memcpy(&b, &x, 4); return b; }",
    "",
    "/* The integer that `v`, of the Swift type `from`, is as a `to`: at least `low`",
    "   and less than `high`. */",
    "#define TS_FROM_FLOAT(r, v, from, to, low, high) do { \\",
    "    double x = (v); \\",
    "    if (TS_RARE(x - x != 0)) TS_TRAP(\"Fatal error: \" from \" value cannot be converted to \" to \\",
    "        \" because it is either infinite or NaN\"); \\",
    "    x = __builtin_trunc(x); \\",
    "    if (TS_RARE(x < (low))) TS_TRAP(\"Fatal error: \" from \" value cannot be converted to \" to \\",
    "        \" because the result would be less than the minimum\"); \\",
    "    if (TS_RARE(x >= (high))) TS_TRAP(\"Fatal error: \" from \" value cannot be converted to \" to \\",
    "        \" because the result would be greater than the maximum\"); \\",
    "    r = x; \\",
    "} while (0)",
    "",
    "#ifndef TS_NO_ALLOC",
    "static int64_t ts_grow(int64_t n) {",
    "    int64_t old = ts_pages;",
    "    if (n < 0 || n > TS_MAX_PAGES - old) return -1;",
    "    ts_pages = old + n;",
    "    return old;",
    "}",
    "#endif",
    "",
]

// Where string literals' objects go, and the heap when no table is in its
// way; where the allocator keeps the heap's top; and what marks a string
// (`STATIC_BASE`, `HEAP_START`, `HEAP_TOP` and `STRING_KIND` in
// src/ir/rt.rs).
let staticBase = 32768
let heapStart = 65536
let heapTop = 12288
let stringKind = 2147483647

let linearMemory = [
    "/* Linear memory: where it starts, and its size in pages of 64 KiB. */",
    "static char *ts_base;",
    "static int64_t ts_pages;",
    "",
]

// Where the runtime keeps what it works on, below the heap's own data (see
// the numbers in src/ir/runtime.swift).
let scratchStart = 8192
let scratchEnd = 12288

// Where string literals start without a heap, if no table is there.
let constantStart = 16384

struct CFunction {
    let name: String
    // Its name in C.
    let symbol: String
    let params: [String]
    let results: [String]
    // The function's first block in the text.
    let body: Int
}

final class CBackend {
    let text: [UInt8]
    var at = 0
    var parallel = false
    var isLibrary = false
    // Whether the program must not have a heap: then linear memory is only
    // the constant data, and `scratch` bytes if the program changes some.
    let noAlloc: Bool
    var stores = false
    var scratch = 0
    // The runtime's C source.
    var source = ""
    var globals: [String: String] = [:]
    var functions: [CFunction] = []
    var index: [String: Int] = [:]
    var exports: [(String, String)] = []
    var tables: [(Int, [String])] = []
    var types: [String: String] = [:]

    // The strings' addresses by their text in tinyIR, and what C needs to
    // put them there.
    var strings: [String: Int] = [:]
    var stringRows: [String] = []
    // Without a heap, their objects: the address, C text and size of each.
    var constants: [(Int, String, Int)] = []
    var low = staticBase
    var high = heapStart
    // The declarations of the program's C functions, and the structs that
    // functions with several results return.
    var externs: [String: String] = [:]
    var declarations: [String] = []
    var structs: [String: String] = [:]
    var structLines: [String] = []

    // The function being compiled: the Swift type and the C text of each
    // value, each block's parameters, and its code.
    var valueTypes: [String] = []
    var values: [String] = []
    var parameters: [[Int]] = []
    var code: [String] = []

    init(_ linked: String, noAlloc: Bool) {
        text = Array(linked.utf8)
        self.noAlloc = noAlloc
    }

    // ---- reading ---------------------------------------------------------

    func fail(_ what: String) -> CBackendError {
        var start = at
        while start > 0 && text[start - 1] != 10 {
            start -= 1
        }
        var end = at
        while end < text.count && text[end] != 10 {
            end += 1
        }
        return CBackendError(message: "\(what) in tinyIR: \(part(start, end))")
    }

    func part(_ start: Int, _ end: Int) -> String {
        return String(decoding: Array(text[start..<end]), as: UTF8.self)
    }

    func peek() -> UInt8 {
        return at < text.count ? text[at] : 0
    }

    func eat(_ c: UInt8) -> Bool {
        if peek() == c {
            at += 1
            return true
        }
        return false
    }

    func expect(_ c: UInt8) throws {
        if !eat(c) {
            throw fail("expected '\(String(decoding: [c], as: UTF8.self))'")
        }
    }

    func separator() throws {
        try expect(44)
        try expect(32)
    }

    func nextLine() {
        while at < text.count && text[at] != 10 {
            at += 1
        }
        at += 1
    }

    // Everything up to a space or the end of the line.
    func word() -> String {
        let start = at
        while at < text.count && text[at] != 32 && text[at] != 10 {
            at += 1
        }
        return part(start, at)
    }

    func number() throws -> Int {
        var n = 0
        let start = at
        while peek() >= 48 && peek() <= 57 {
            n = n * 10 + Int(text[at] - 48)
            at += 1
        }
        if at == start {
            throw fail("expected a number")
        }
        return n
    }

    // The text of a string in quotes, with its escapes.
    func quoted() throws -> [UInt8] {
        let start = at
        try expect(34)
        while peek() != 34 {
            at += peek() == 92 ? 2 : 1
            if at >= text.count {
                throw fail("a string has no end")
            }
        }
        at += 1
        return Array(text[start..<at])
    }

    // The bytes of a string in quotes.
    func unescaped(_ s: [UInt8]) throws -> [UInt8] {
        var out: [UInt8] = []
        var i = 1
        while i < s.count - 1 {
            if s[i] != 92 {
                out.append(s[i])
                i += 1
                continue
            }
            let e = s[i + 1]
            i += 2
            switch e {
            case 110:
                out.append(10)
            case 116:
                out.append(9)
            case 114:
                out.append(13)
            case 48:
                out.append(0)
            case 117:
                // `\u{1f600}`
                var digits: [UInt8] = []
                i += 1
                while s[i] != 125 {
                    digits.append(s[i])
                    i += 1
                }
                i += 1
                guard let code = Int(String(decoding: digits, as: UTF8.self), radix: 16),
                    let u = Unicode.Scalar(UInt32(code))
                else {
                    throw fail("unknown character")
                }
                out += Array(String(Character(u)).utf8)
            default:
                out.append(e)
            }
        }
        return out
    }

    func name() throws -> String {
        try expect(64)
        if peek() == 34 {
            return String(decoding: try unescaped(try quoted()), as: UTF8.self)
        }
        let start = at
        let ends: [UInt8] = [0, 10, 32, 40, 41, 44]
        while !ends.contains(peek()) {
            at += 1
        }
        // A name may have colons, as in `rt:_tsAlloc`, but doesn't end in one.
        while text[at - 1] == 58 {
            at -= 1
        }
        return part(start, at)
    }

    // A type: everything up to a comma, an equals sign or a closing
    // parenthesis outside its own brackets.
    func type() -> String {
        let start = at
        var depth = 0
        while at < text.count && text[at] != 10 {
            let c = text[at]
            if c == 45 && text[at + 1] == 62 {
                at += 1
            } else if c == 40 || c == 91 || c == 60 {
                depth += 1
            } else if depth == 0 && (c == 41 || c == 44 || (c == 32 && text[at + 1] == 61)) {
                break
            } else if c == 41 || c == 93 || c == 62 {
                depth -= 1
            }
            at += 1
        }
        return part(start, at)
    }

    // `(T, U)`, as C types.
    func typeList() throws -> [String] {
        var out: [String] = []
        try expect(40)
        while !eat(41) {
            if !out.isEmpty {
                try separator()
            }
            out.append(cValueType(type()))
        }
        return out
    }

    // `%1`
    func value() throws -> Int {
        try expect(37)
        return try number()
    }

    func nextValue() throws -> Int {
        try separator()
        return try value()
    }

    // `%1: T, %2: U`
    func typedValues() throws -> [Int] {
        var out: [Int] = []
        while true {
            let v = try value()
            try expect(58)
            try expect(32)
            let t = type()
            while valueTypes.count <= v {
                valueTypes.append("")
                values.append("v\(values.count)")
            }
            valueTypes[v] = t
            out.append(v)
            if !eat(44) {
                return out
            }
            at += 1
        }
    }

    // `(%1, %2)`, or nothing.
    func arguments() throws -> [Int] {
        var out: [Int] = []
        if eat(40) {
            while !eat(41) {
                if !out.isEmpty {
                    try separator()
                }
                out.append(try value())
            }
        }
        return out
    }

    // `[%1 + 8]`, as an address in linear memory.
    func address() throws -> String {
        try expect(91)
        var a = values[try value()]
        if eat(32) {
            at += 2
            let offset = try number()
            uses(offset)
            a += " + \(offset)"
        }
        try expect(93)
        return a
    }

    // ---- the module ------------------------------------------------------

    // Reads everything but the functions' code.
    func readModule() throws {
        while at < text.count {
            let start = at
            switch word() {
            case "parallel":
                parallel = true
            case "library":
                isLibrary = true
            case "global":
                at += 1
                let g = try name()
                at += 2
                globals[g] = cValueType(type())
            case "export":
                at += 1
                let f = try name()
                at += 1
                exports.append((f, word()))
            case "data":
                at += 1
                let to = try number()
                var words: [String] = []
                while eat(32) {
                    words.append(word())
                }
                tables.append((to, words))
                high = max(high, (to + 8 * words.count + 15) / 16 * 16)
            case "source":
                nextLine()
                source = part(at, text.count)
                at = text.count
            case "func":
                at += 1
                let f = try name()
                let params = try typeList()
                at += 4
                let results = try typeList()
                nextLine()
                index[f] = functions.count
                let symbol = "ts_f\(functions.count)" + readable(f)
                functions.append(CFunction(name: f, symbol: symbol, params: params, results: results, body: at))
                while at < text.count && text[at] != 125 {
                    nextLine()
                }
            case "":
                break
            default:
                at = start
                throw fail("unknown line")
            }
            nextLine()
        }
    }

    func resultType(_ results: [String]) -> String {
        if results.isEmpty {
            return "void"
        }
        if results.count == 1 {
            return results[0]
        }
        let key = results.joined(separator: " ")
        if let s = structs[key] {
            return s
        }
        let s = "ts_results\(structs.count)"
        structs[key] = s
        var fields = ""
        for i in 0..<results.count {
            fields += "\(results[i]) r\(i); "
        }
        structLines.append("typedef struct { \(fields)} \(s);")
        return s
    }

    // The functions of support.tir (and those lower.swift makes) that only
    // check something, unless there is work to do for another function.
    func isFast(_ name: String) -> Bool {
        return ["$count", "$references", "$at", "$unique", "$reserve"].contains(name) || name.hasPrefix("$own:")
    }

    func prototype(_ i: Int, _ names: Bool) -> String {
        let f = functions[i]
        var params: [String] = []
        for k in 0..<f.params.count {
            params.append(f.params[k] + (names ? " v\(parameters[0][k])" : ""))
        }
        let list = params.isEmpty ? "void" : params.joined(separator: ", ")
        let fast = isFast(f.name) ? "TS_FAST " : ""
        return "static \(fast)\(resultType(f.results)) \(f.symbol)(\(list))"
    }

    // The program in C.
    func generate() throws -> String {
        try readModule()
        if noAlloc {
            low = high > heapStart ? high : constantStart
            for (to, words) in tables where high <= heapStart {
                low = max(low, to + 8 * words.count)
            }
            high = low
        }
        guard let main = index["main"] else {
            throw CBackendError(message: "the program has no main function")
        }
        var bodies: [String] = []
        for i in 0..<functions.count {
            bodies.append(try function(i))
        }
        var lines = ["", "/* ---- the program ---- */", ""] + (noAlloc ? constantMemory() : linearMemory) + cPrelude
        lines += structLines + declarations
        for g in globalOrder() {
            lines.append("static \(globals[g]!) \(globalNames[g]!); /* \(comment(g)) */")
        }
        for i in 0..<functions.count {
            lines.append(prototype(i, false) + ";")
        }
        lines.append("")
        lines += bodies
        if !noAlloc {
            lines += start()
        }
        if isLibrary {
            lines += [
                "void ts_lib_start(void) {",
                noAlloc
                    ? "    static bool started;\n    if (started) return;\n    started = true;"
                    : "    if (ts_base) return;\n    ts_start(0, 0);",
                "    \(functions[main].symbol)();", "}",
            ]
            for (f, name) in exports {
                guard let i = index[f] else {
                    throw CBackendError(message: "the program exports the unknown function \(f)")
                }
                lines += exported(i, name)
            }
        } else {
            lines += [
                noAlloc ? "int main(void) {" : "int main(int argc, char **argv) {\n    ts_start(argc, argv);", "    \(functions[main].symbol)();",
                "    ts_rt_flush();", "    return 0;", "}",
            ]
        }
        lines.append("")
        return "/* Generated by tinyswift. */\n" + (noAlloc ? "#define TS_NO_ALLOC 1\n" : "") + source + lines.joined(separator: "\n")
    }

    // The function that C code in a library calls. The library's own source
    // declares it, with other names for the same types, so it has another
    // name in C.
    func exported(_ i: Int, _ name: String) -> [String] {
        let f = functions[i]
        var params: [String] = []
        var args: [String] = []
        for k in 0..<f.params.count {
            params.append("\(f.params[k]) a\(k)")
            args.append("a\(k)")
        }
        let list = params.isEmpty ? "void" : params.joined(separator: ", ")
        let head = "\(resultType(f.results)) ts_x\(i)(\(list))"
        let give = f.results.isEmpty ? "" : "return "
        return [
            "\(head) __asm__(TS_SYM(\"\(name)\"));",
            "\(head) { \(give)\(f.symbol)(\(args.joined(separator: ", "))); }",
        ]
    }

    // What there is of linear memory without a heap: the constant data, and
    // what the runtime needs to print a `Double` and the like. Other
    // addresses are real ones plus `TS_REAL`.
    func constantMemory() -> [String] {
        var parts: [(Int, String, String, Int)] = []
        for (to, words) in tables {
            parts.append((to, "uint64_t t\(to)[\(words.count)]", "{" + wrapped(words, "    ") + "}", 8 * words.count))
        }
        for (to, text, size) in constants {
            parts.append((to, "struct { int64_t head[4]; char bytes[\(size - 32)]; } s\(to)", text, size))
        }
        parts.sort { $0.0 < $1.0 }
        var fields: [String] = []
        var data: [String] = []
        var end = parts.first?.0 ?? 0
        for (to, field, text, size) in parts {
            if to > end {
                fields.append("    char gap\(to)[\(to - end)];")
                data.append("    {0},")
            }
            fields.append("    \(field);")
            data.append("    \(text),")
            end = to + size
        }
        var lines = ["/* Real addresses in linear memory, which has none of its own. */", "#define TS_REAL ((int64_t)1 << 40)"]
        if !parts.isEmpty {
            lines += ["static const struct {"] + fields + ["} ts_constants = {"] + data + ["};"]
        }
        let changed = stores && scratch > 0
        if changed {
            lines.append("static _Alignas(8) char ts_scratch[\(scratch)];")
        }
        lines.append("static inline char *ts_place(int64_t a) {")
        if changed {
            lines.append("    if (a < \(scratchEnd)) return ts_scratch + (a - \(scratchEnd - scratch));")
        }
        if !parts.isEmpty {
            lines.append("    if (a < TS_REAL) return (char *)&ts_constants + (a - \(parts[0].0));")
        }
        return lines + ["    return (char *)(uintptr_t)(a - TS_REAL);", "}", ""]
    }

    // The C address of what is at `a`.
    func memory(_ a: String) -> String {
        return noAlloc ? "ts_place(\(a))" : "m + \(a)"
    }

    // Notes that the program may use the memory from `a`.
    func uses(_ a: Int) {
        if noAlloc && a >= scratchStart && a < scratchEnd {
            scratch = max(scratch, scratchEnd - a / 8 * 8)
        }
    }

    // Sets linear memory up, with the constant data in it.
    func start() -> [String] {
        var lines: [String] = []
        for (to, words) in tables {
            lines.append("static const uint64_t ts_table\(to)[\(words.count)] = {")
            lines.append("    " + wrapped(words, "    "))
            lines.append("};")
        }
        if !stringRows.isEmpty {
            lines.append("static const struct { uint32_t at, size; const char *bytes; } ts_strings[] = {")
            lines += stringRows
            lines.append("};")
        }
        let pages = max((high + 65535) / 65536, 2)
        lines += [
            "_Static_assert(\(pages) <= TS_MAX_PAGES, \"TS_MEMORY must be at least \(pages) * 65536\");",
            "static void ts_start(int argc, char **argv) {", "    char *m = ts_base = ts_rt_start(argc, argv);",
            "    ts_pages = \(pages);",
        ]
        for (to, _) in tables {
            lines.append("    memcpy(m + \(to), ts_table\(to), sizeof ts_table\(to));")
        }
        if !stringRows.isEmpty {
            // A reference count that never reaches zero, the kind, the byte
            // count and the capacity.
            lines += [
                "    for (size_t i = 0; i < sizeof ts_strings / sizeof *ts_strings; i++) {",
                "        uint32_t at = ts_strings[i].at, size = ts_strings[i].size;",
                "        TS_AT(int64_t, at) = (int64_t)1 << 40;", "        TS_AT(int64_t, at + 8) = \(stringKind);",
                "        TS_AT(int64_t, at + 16) = size;", "        TS_AT(int64_t, at + 24) = size;",
                "        memcpy(m + at + 32, ts_strings[i].bytes, size);", "    }",
            ]
        }
        if high > heapStart {
            lines.append("    TS_AT(int64_t, \(heapTop)) = \((high + 15) / 16 * 16);")
        }
        lines += ["}", ""]
        return lines
    }

    // The address of the object of a string literal, in quotes as in tinyIR.
    func string(_ s: [UInt8]) throws -> Int {
        let key = String(decoding: s, as: UTF8.self)
        if let known = strings[key] {
            return known
        }
        let bytes = try unescaped(s)
        let size = (bytes.count + 39) / 8 * 8
        var to = low
        if noAlloc || low + size <= heapStart {
            low += size
        } else {
            to = high
            high += size
        }
        strings[key] = to
        if noAlloc {
            constants.append((to, "{ {(int64_t)1 << 40, \(stringKind), \(bytes.count), \(bytes.count)}, \(cLiteral(bytes)) }", size))
            return to
        }
        stringRows.append("    {\(to), \(bytes.count), \(cLiteral(bytes))},")
        return to
    }

    var globalNames: [String: String] = [:]

    func globalName(_ g: String) throws -> String {
        if let n = globalNames[g] {
            return n
        }
        if globals[g] == nil {
            throw fail("unknown global variable")
        }
        let n = "ts_g\(globalNames.count)" + readable(g)
        globalNames[g] = n
        return n
    }

    // The global variables that the program uses.
    func globalOrder() -> [String] {
        return globalNames.keys.sorted()
    }

    func comment(_ name: String) -> String {
        return name.replacing("*/", with: "* /").replacing("/*", with: "/ *")
    }

    // ---- functions -------------------------------------------------------

    func emit(_ line: String) {
        code.append("    " + line)
    }

    func function(_ i: Int) throws -> String {
        let f = functions[i]
        valueTypes = []
        values = []
        parameters = []
        code = []
        try readValues(f.body)
        at = f.body
        while peek() != 125 {
            if eat(98) {
                if peek() >= 48 && peek() <= 57 {
                    code.append("b\(try number()):")
                } else {
                    // `branch`
                    at -= 1
                    try instruction()
                }
            } else {
                while eat(32) {}
                try instruction()
            }
            nextLine()
        }
        var variables: [String: [String]] = [:]
        // The function's parameters are the first values.
        for v in parameters[0].count..<values.count where values[v].hasPrefix("v") && valueTypes[v] != "" {
            variables[cValueType(valueTypes[v]), default: []].append(values[v])
        }
        var out = "/* \(comment(f.name)) */\n\(prototype(i, true)) {\n    \(noAlloc ? "const char *const m = 0" : "char *const m = ts_base");\n"
        for t in variables.keys.sorted() {
            out += "    \(t) \(wrapped(variables[t]!, "        "));\n"
        }
        return out + code.joined(separator: "\n") + "\n}\n"
    }

    // Finds the types of the values of the function whose code starts at
    // `body`, and its constants.
    func readValues(_ body: Int) throws {
        at = body
        while peek() != 125 {
            if peek() == 98 {
                at += 1
                _ = try number()
                var params: [Int] = []
                if eat(40) {
                    params = try typedValues()
                }
                parameters.append(params)
            } else {
                while eat(32) {}
                if peek() == 37 {
                    let results = try typedValues()
                    at += 3
                    let op = word()
                    if op == "const" {
                        at += 1
                        let n = word()
                        uses(Int(n) ?? 0)
                        values[results[0]] = constant(n, cValueType(valueTypes[results[0]]))
                    } else if op == "string" {
                        at += 1
                        values[results[0]] = "\(try string(try quoted()))"
                    }
                }
            }
            nextLine()
        }
    }

    func constant(_ s: String, _ c: String) -> String {
        if c == "bool" {
            return s
        }
        if isFloating(c) {
            let end = c == "float" ? "f" : ""
            switch s {
            case "inf":
                return "__builtin_inf\(end)()"
            case "-inf":
                return "(-__builtin_inf\(end)())"
            case "NaN", "-NaN":
                return "__builtin_nan\(end)(\"\")"
            default:
                return s.hasPrefix("-") ? "(\(s)\(end))" : s + end
            }
        }
        if s == "-9223372036854775808" {
            return "INT64_MIN"
        }
        let end = s.utf8.count < 10 ? "" : isSigned(c) ? "LL" : "ULL"
        return s.hasPrefix("-") ? "(\(s)\(end))" : s + end
    }

    func ctype(_ v: Int) -> String {
        return cValueType(valueTypes[v])
    }

    // Assigns `args` to the parameters of block `b` and goes there, in one
    // line of statements.
    func jump(_ b: Int, _ args: [Int]) -> String {
        let params = parameters[b]
        var moves: [(String, String, String)] = []
        for k in 0..<params.count where values[params[k]] != values[args[k]] {
            moves.append((ctype(params[k]), values[params[k]], values[args[k]]))
        }
        // A parameter whose old value is still needed is set at the end.
        var late: [String] = []
        var out = ""
        for k in 0..<moves.count {
            let (t, to, from) = moves[k]
            if moves[(k + 1)...].contains(where: { $0.2 == to }) {
                out += "\(t) t\(k) = \(from); "
                late.append("\(to) = t\(k); ")
            } else {
                out += "\(to) = \(from); "
            }
        }
        return late.isEmpty ? out + "goto b\(b);" : "{ \(out)\(late.joined())goto b\(b); }"
    }

    // `b1(%2)`
    func target() throws -> String {
        try expect(98)
        let b = try number()
        return jump(b, try arguments())
    }

    func trap(_ message: [UInt8]) -> String {
        return "TS_TRAP(\(cLiteral(message)));"
    }

    func check(_ bad: String, _ message: String) {
        emit("if (TS_RARE(\(bad))) TS_TRAP(\(message));")
    }

    // One instruction or the end of a block.
    func instruction() throws {
        var results: [Int] = []
        if peek() == 37 {
            results = try typedValues()
            at += 3
        }
        let op = word()
        _ = eat(32)
        if results.count == 1 {
            let r = results[0]
            let c = ctype(r)
            if op == "const" || op == "string" {
                return
            }
            if let e = try expression(op, r, c) {
                // Checked arithmetic has set it already.
                if e != values[r] {
                    emit("\(values[r]) = \(e);")
                }
                return
            }
        }
        switch op {
        case "call":
            try call(results)
        case "call_indirect":
            let f = values[try value()]
            let args = try arguments()
            let types = args.map { ctype($0) }
            let ret = resultType(results.map { ctype($0) })
            let list = types.isEmpty ? "void" : types.joined(separator: ", ")
            finishCall(results, "((\(ret) (*)(\(list)))(intptr_t)\(f))(\(listed(args)))")
        case "store":
            if peek() == 64 {
                let g = try globalName(try name())
                emit("\(g) = \(values[try nextValue()]);")
            } else {
                let a = try address()
                let v = try nextValue()
                stores = true
                emit("TS_AT(\(ctype(v)), \(a)) = \(values[v]);")
            }
        case "check":
            let c = values[try value()]
            try separator()
            emit("if (TS_RARE(!\(c))) \(trap(try unescaped(try quoted())))")
        case "print":
            try printing()
        case "write":
            let a = try address()
            emit("ts_rt_out(\(memory(a)), \(values[try nextValue()]));")
        case "trap.write":
            let a = try address()
            emit("ts_rt_trap(\(memory(a)), \(values[try nextValue()]));")
        case "args.get":
            emit("ts_rt_args_get(m + \(try address()));")
        case "jump":
            emit(try target())
        case "branch":
            let c = values[try value()]
            try separator()
            let yes = try target()
            try separator()
            let no = try target()
            emit("if (\(c)) { \(yes) }")
            emit(no)
        case "return":
            try returning()
        case "trap":
            emit(trap(try unescaped(try quoted())))
        case "unreachable":
            emit("__builtin_trap();")
        default:
            throw fail("the C back end does not know '\(op)'")
        }
    }

    func returning() throws {
        if peek() == 10 {
            emit("return;")
            return
        }
        var vs = [try value()]
        while peek() == 44 {
            vs.append(try nextValue())
        }
        if vs.count == 1 {
            emit("return \(values[vs[0]]);")
        } else {
            emit("return (\(resultType(vs.map { ctype($0) }))){\(listed(vs))};")
        }
    }

    func listed(_ vs: [Int]) -> String {
        return vs.map { values[$0] }.joined(separator: ", ")
    }

    func printing() throws {
        if peek() == 34 {
            let s = try unescaped(try quoted())
            if !s.isEmpty {
                emit("ts_rt_out(\(cLiteral(s)), \(s.count));")
            }
            return
        }
        let v = try value()
        let c = ctype(v)
        var f = isSigned(c) ? "ts_rt_print_i64" : "ts_rt_print_u64"
        if c == "bool" {
            f = "ts_rt_print_bool"
        } else if isFloating(c) {
            guard let i = index[c == "float" ? "rt:_tsPrintFloat" : "rt:_tsPrintDouble"] else {
                throw fail("printing a number without the runtime")
            }
            f = functions[i].symbol
        }
        emit("\(f)(\(values[v]));")
    }

    // The C expression for the operation `op`, whose result `r` has the C
    // type `c`, or nil if it isn't one of those that compute a value. What
    // it must check first, it checks.
    func expression(_ op: String, _ r: Int, _ c: String) throws -> String? {
        switch op {
        case "add", "sub", "mul", "div", "rem", "eq", "ne", "lt", "le", "gt", "ge", "and", "or", "bitand", "bitor",
                "bitxor", "shl", "shr", "wadd", "wsub", "wmul", "mshl", "mshr", "identical", "notidentical":
            let a = try value()
            let b = try nextValue()
            return try binary(op, a, b, r, c)
        case "neg":
            let a = values[try value()]
            if isFloating(c) {
                return "-\(a)"
            }
            check("__builtin_sub_overflow((\(c))0, \(a), &\(values[r]))", "TS_OVERFLOW")
            return values[r]
        case "not":
            return "!\(values[try value()])"
        case "bitnot":
            return "(\(c))~\(values[try value()])"
        case "convert":
            return try convert(try value(), r, c)
        case "truncate":
            return "(\(c))\(values[try value()])"
        case "take":
            return values[try value()]
        case "bitcast":
            let a = try value()
            let from = ctype(a)
            if isFloating(from) {
                return "(\(c))ts_\(from)_bits(\(values[a]))"
            }
            return isFloating(c) ? "ts_to_\(c)(\(values[a]))" : "(\(c))\(values[a])"
        case "addr":
            let f = try name()
            guard let i = index[f] else {
                throw fail("unknown function")
            }
            return "(int64_t)(intptr_t)\(functions[i].symbol)"
        case "load":
            if peek() == 64 {
                return try globalName(try name())
            }
            return "TS_AT(\(c), \(try address()))"
        case "memory.size":
            return "ts_pages"
        case "memory.grow":
            if noAlloc {
                // The allocator, or something that has it built in.
                throw CBackendError(message: "this program needs a heap, which is not allowed with --no-alloc")
            }
            return "ts_grow(\(values[try value()]))"
        case "atomic.load":
            return "__atomic_load_n((int64_t *)(m + \(try address())), __ATOMIC_ACQUIRE)"
        case "atomic.add":
            let a = try address()
            return "__atomic_fetch_add((int64_t *)(m + \(a)), \(values[try nextValue()]), __ATOMIC_ACQ_REL)"
        case "thread.base":
            return "ts_thread_base"
        case "read":
            let a = try address()
            return "ts_rt_read(m + \(a), \(values[try nextValue()]))"
        case "args.sizes":
            return "ts_rt_args_sizes()"
        case "now":
            return "ts_rt_now(\(try number()))"
        case "file.open":
            let p = try address()
            _ = try nextValue()
            return "ts_rt_fopen(m + \(p), \(values[try nextValue()]))"
        case "file.read", "file.write":
            let h = values[try value()]
            try separator()
            let a = try address()
            let f = op == "file.read" ? "ts_rt_fread" : "ts_rt_fwrite"
            return "\(f)(\(h), m + \(a), \(values[try nextValue()]))"
        case "file.close":
            return "ts_rt_fclose(\(values[try value()]))"
        case "file.remove":
            return "ts_rt_remove(m + \(try address()))"
        default:
            return nil
        }
    }

    func binary(_ op: String, _ x: Int, _ y: Int, _ r: Int, _ c: String) throws -> String {
        let (a, b) = (values[x], values[y])
        let t = ctype(x)
        let comparisons = [
            "eq": "==", "ne": "!=", "lt": "<", "le": "<=", "gt": ">", "ge": ">=", "identical": "==",
            "notidentical": "!=",
        ]
        if let sign = comparisons[op] {
            return "\(a) \(sign) \(b)"
        }
        switch op {
        case "and", "bitand":
            return t == "bool" ? "\(a) & \(b)" : "(\(c))(\(a) & \(b))"
        case "or", "bitor":
            return t == "bool" ? "\(a) | \(b)" : "(\(c))(\(a) | \(b))"
        case "bitxor":
            return "(\(c))(\(a) ^ \(b))"
        default:
            break
        }
        let signs = ["add": "+", "sub": "-", "mul": "*", "div": "/", "wadd": "+", "wsub": "-", "wmul": "*"]
        if isFloating(t) {
            guard let sign = signs[op], !op.hasPrefix("w") else {
                throw fail("unknown operation on floating-point numbers")
            }
            return "\(a) \(sign) \(b)"
        }
        switch op {
        case "add", "sub", "mul":
            check("__builtin_\(op)_overflow(\(a), \(b), &\(values[r]))", "TS_OVERFLOW")
            return values[r]
        case "div", "rem":
            let rest = op == "rem" ? " in remainder operation" : ""
            // A constant divisor needs no check at run time.
            let isKnown = !b.hasPrefix("v")
            if !isKnown || b == "0" {
                check("\(b) == 0", "\"Fatal error: Division by zero\(rest)\"")
            }
            if isSigned(t) && (!isKnown || b == "(-1)") {
                let least = "\(a) == \(cLimit(t, "MIN")) && \(b) == -1"
                check(least, "\"Fatal error: Division results in an overflow\(rest)\"")
            }
            return "(\(c))(\(a) \(op == "rem" ? "%" : "/") \(b))"
        case "wadd", "wsub", "wmul":
            return "(\(c))((uint64_t)\(a) \(signs[op]!) (uint64_t)\(b))"
        case "shl", "shr":
            // An unsigned amount may be too large for the function.
            let u = ctype(y)
            let amount = u == "uint64_t" ? "(int64_t)(\(b) < 64 ? \(b) : 64)" : b
            return "(\(c))ts_\(op)_\(isSigned(t) ? "s" : "u")(\(a), \(amount), \(cBits(t)))"
        case "mshl":
            return "(\(c))((uint64_t)\(a) << (\(b) & \(cBits(t) - 1)))"
        case "mshr":
            return "(\(c))(\(a) >> (\(b) & \(cBits(t) - 1)))"
        default:
            throw fail("unknown operation")
        }
    }

    func convert(_ a: Int, _ r: Int, _ c: String) throws -> String {
        let from = ctype(a)
        let v = values[a]
        if isFloating(c) {
            return "(\(c))\(v)"
        }
        let (bits, signed) = (cBits(c), isSigned(c))
        if isFloating(from) {
            let powers = [
                7: "128.0", 8: "256.0", 15: "32768.0", 16: "65536.0", 31: "2147483648.0", 32: "4294967296.0",
                63: "9223372036854775808.0", 64: "18446744073709551616.0",
            ]
            let high = powers[signed ? bits - 1 : bits]!
            let names = "\"\(valueTypes[a])\", \"\(valueTypes[r])\""
            emit("TS_FROM_FLOAT(\(values[r]), \(v), \(names), \(signed ? "-" + high : "0.0"), \(high));")
            return values[r]
        }
        let old = cBits(from)
        let tooLarge = "\(v) > \(cLimit(c, "MAX"))"
        if isSigned(from) && !signed {
            check("\(v) < 0", "\"Fatal error: Negative value is not representable\"")
            if bits < old {
                check(tooLarge, "TS_BITS")
            }
        } else if isSigned(from) && bits < old {
            check("\(v) < \(cLimit(c, "MIN")) || \(tooLarge)", "TS_BITS")
        } else if !isSigned(from) && (bits < old || (signed && bits == old)) {
            check(tooLarge, "TS_BITS")
        }
        return "(\(c))\(v)"
    }

    // ---- calls -----------------------------------------------------------

    func finishCall(_ results: [Int], _ call: String) {
        if results.isEmpty {
            emit(call + ";")
        } else if results.count == 1 {
            emit("\(values[results[0]]) = \(call);")
        } else {
            var line = "{ \(resultType(results.map { ctype($0) })) r = \(call);"
            for i in 0..<results.count {
                line += " \(values[results[i]]) = r.r\(i);"
            }
            emit(line + " }")
        }
    }

    func call(_ results: [Int]) throws {
        let f = try name()
        let args = try arguments()
        if f.hasPrefix("c:") {
            cCall(String(f.dropFirst(2)), args, results)
            return
        }
        guard let i = index[f] else {
            throw fail("unknown function")
        }
        finishCall(results, "\(functions[i].symbol)(\(listed(args)))")
    }

    // Calls the C function `symbol`: its name and, after a `#`, a `p` for
    // each parameter that is a pointer, and one for the result. What the
    // program has printed is written out before and after calls of functions
    // that may print too.
    func cCall(_ symbol: String, _ args: [Int], _ results: [Int]) {
        let parts = symbol.split(separator: "#").map { String($0) }
        let f = parts[0]
        if f.hasPrefix("ts_volatile_") {
            let isLoad = f.hasPrefix("ts_volatile_load_")
            let t = cValueType(String(f.dropFirst(isLoad ? 17 : 18)))
            let register = "*(volatile \(t) *)(uintptr_t)(\(values[args[0]]))"
            emit(isLoad ? "\(values[results[0]]) = \(register);" : "\(register) = \(values[args[1]]);")
            return
        }
        if f == "ts_ptr_from_raw" {
            emit("\(values[results[0]]) = ts_linear(m, (void *)(intptr_t)\(values[args[0]]));")
            return
        }
        if f == "ts_ptr_to_raw" {
            emit("\(values[results[0]]) = (intptr_t)ts_native(m, \(values[args[0]]));")
            return
        }
        let mask: [UInt8] = parts.count > 1 ? Array(parts[1].utf8) : []
        func isPointer(_ k: Int) -> Bool {
            return k >= 0 && k < mask.count && mask[k] == 112
        }
        var types: [String] = []
        var list: [String] = []
        for k in 0..<args.count {
            let v = values[args[k]]
            types.append(isPointer(k) ? "void *" : ctype(args[k]))
            list.append(isPointer(k) ? "ts_native(m, \(v))" : v)
        }
        let givesPointer = !results.isEmpty && isPointer(mask.count - 1)
        let ret = results.isEmpty ? "void" : givesPointer ? "void *" : ctype(results[0])
        let isRuntime = f.hasPrefix("ts_co_") || f.hasPrefix("ts_par_")
        let waits = ["ts_co_park", "ts_co_yield", "ts_co_run", "ts_co_sleep", "ts_co_wait_fd"].contains(f)
        let isMath = cMath.contains(f)
        var callee = f
        if isMath {
            callee = "__builtin_" + f
        } else if !isRuntime {
            callee = declared(f, ret, types)
        }
        if waits || !(isRuntime || isMath) {
            emit("ts_rt_flush();")
        }
        let call = "\(callee)(\(list.joined(separator: ", ")))"
        finishCall(results, givesPointer ? "ts_linear(m, \(call))" : call)
        if !(isRuntime || isMath) {
            emit("fflush(0);")
        }
    }

    // The name in C of the C function `f`, declared under a name of its own
    // so that it can't clash with a header's declaration.
    func declared(_ f: String, _ ret: String, _ types: [String]) -> String {
        let list = types.isEmpty ? "void" : types.joined(separator: ", ")
        let key = "\(ret) \(f)(\(list))"
        if let known = externs[key] {
            return known
        }
        let n = "ts_c\(externs.count)"
        externs[key] = n
        declarations.append("extern \(ret) \(n)(\(list)) __asm__(TS_SYM(\"\(f)\"));")
        return n
    }
}

// C library functions that only compute, which C compilers know (`is_c_math`
// in src/ir.rs).
let cMath = [
    "abs", "labs", "llabs", "sqrt", "floor", "ceil", "trunc", "round", "rint", "fabs", "sin", "cos", "tan", "exp",
    "log", "log2", "log10", "pow", "atan2", "hypot", "fmod", "fmin", "fmax",
    "asin", "acos", "atan", "sinh", "cosh", "tanh", "asinh", "acosh", "atanh", "exp2", "expm1", "log1p", "cbrt",
]
