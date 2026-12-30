func check(_ ok: Bool, _ m: StaticString = "none", file: StaticString = #fileID, line: UInt = #line, function: StaticString = #function) {
    print(ok, m, file, line, function)
}
func f() {
    check(true)
    check(false, "é")
}
f()
let s: StaticString = "héllo"
debugPrint(s)
print(s, "\(s)", s.utf8CodeUnitCount, s.isASCII, [s])
let t: StaticString? = nil
print(t == nil, t ?? "x")

struct Key: ExpressibleByStringLiteral {
    let name: StaticString
    init(stringLiteral value: StaticString) {
        name = value
    }
}
let key: Key = "abc"
print(key.name)
