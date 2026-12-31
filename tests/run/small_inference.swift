let n = [[1], [2, 3], []]; print(n.flatMap { $0 }); let m = [[], ["a"]]; print(m, [nil, 1], [["a": 1], [:]])
struct S { var n = 0; mutating func bump() -> Int { let r = { n += 1; return n * 2 }(); return r } }
var s = S(); print(s.bump(), s.n)
struct Stack<T>: ExpressibleByArrayLiteral { var xs: [T] = []; init(arrayLiteral e: T...) { xs = e }; mutating func push(_ x: T) { xs.append(x) } }
var st: Stack = [1, 2, 3]; st.push(4); print(st.xs)
let names: Stack = ["a"]; print(names.xs)
var t: ([Int], [String: Int]) = ([], [:]); t.0.append(1); t.1["a"] = 2; print(t.0, t.1)
func f() -> (names: [String], n: Int?) { ([], nil) }
print(f().names.count, f().n ?? 7)
let (a, b): ([Int], Set<String>) = ([], ["x"]); print(a, b)
var seen: (Set<Int>, [Int]) = ([], []); seen.0.insert(1); print(seen.0, seen.1)
let addOne = { (i: Int) -> Int in
    var i = i
    i += 1
    return i
}
print(addOne(1))
func run(_ m: @escaping (Int) -> () -> Int) -> Int { m(3)() }
print(run { (i: Int) -> () -> Int in
    var i = i
    return { () -> Int in i += 1; return i }
})
func tn<T>(_ t: T.Type) -> String { "\(t)" }
print(tn((Int, String).self), tn([Int].self), tn(Int?.self))
let r: Result<Int, Never> = .success(3)
print(r.get(), r.map { $0 + 1 }.get())
struct Box<F: Error> { let e: F?; func go() throws(F) -> Int { if let e { throw e }; return 5 } }
print(Box<Never>(e: nil).go())
