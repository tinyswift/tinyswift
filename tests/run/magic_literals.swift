// `#line` and the like, also as default values: those are about the call.
func h(_ m: String = #function, line: Int = #line, column: UInt = #column) {
    print(m, line, column, #function)
}
// (At the top level, `#function` is the module.)
struct S {
    let made = #function
    func a(x: Int, _ y: Int) { h(); { h() }() }
    init() { h() }
    init?(z: Int) { h(); return nil }
    var p: Int { h(); return 1 }
    var q: Int { get { h(); return 1 } set { h() } }
    subscript(i: Int, by j: Int) -> Int { h(); return 1 }
    static func z<T>(_ t: T) { h("given", line: #line)
        h(
            line: #line)
    }
    static func + (a: S, b: S) -> S { h(); return a }
}
S().a(x: 1, 2); _ = S().p; _ = S()[1, by: 2]; S.z(3); _ = S(z: 1)
var s = S(); s.q = s.q; _ = s + s
print(s.made)
func outer() {
    func inner(at line: UInt32 = #line) { print(line, #function, "at \(#line)") }
    inner()
    let f = { (x: Int) in print(#function, #line, x) }
    f(#line)
}
outer()
class C { deinit { h() } }
func scope() { let c = C(); _ = c }
scope()
func value(_ x: Int = #line) -> Int { x }
func nested(_ a: Int, _ b: Int = #line) { print(a, b) }
nested(value(
    ),
    value())
nested(
    value())
print(#fileID.hasSuffix(".swift"), #filePath.hasSuffix(#fileID.split(separator: "/").last!), #file == #fileID)
func then(column: UInt = #column, _ f: () -> Void) { print(column) }
then {}
then() {}
struct T {
    init(column: UInt = #column) { print(column) }
}
_ = T()
