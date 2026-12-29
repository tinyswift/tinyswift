// `case let x as T` and `case is T`.
class Animal { var name: String; init(_ n: String) { name = n }; deinit { print("free", name) } }
class Dog: Animal { func bark() -> String { "woof" } }
class Cat: Animal {}
func sound(_ a: Animal) -> String {
    switch a {
    case let d as Dog: return d.bark()
    case is Cat: return "meow"
    default: return "?"
    }
}
let animals: [Animal] = [Dog("d"), Cat("c"), Animal("a")]
for a in animals {
    print(sound(a))
}
protocol Shape { var area: Double { get } }
protocol Tagged { func tag() -> String }
struct Sq: Shape, Tagged { var s: Double; var area: Double { s * s }; func tag() -> String { "sq" } }
struct Circle: Shape { var r: Double; var area: Double { 3.0 * r * r } }
func both(_ x: any Shape & Tagged) -> any Shape { return x }
let sh = both(Sq(s: 2))
print(sh.area, sh)
func area(_ s: any Shape) -> String {
    switch s {
    case let q as Sq where q.s > 5: return "big"
    case let q as Sq: return "sq \(q.s)"
    case let c as Circle: return "circle \(c.r)"
    default: return "other"
    }
}
print(area(Sq(s: 9)), area(sh), area(Circle(r: 1)))
struct Err: Error { var code: Int }
enum Net: Error { case down, http(Int) }
let results: [Result<Int, any Error>] = [.success(1), .failure(Err(code: 4)), .failure(Net.http(500))]
for r in results {
    switch r {
    case .success(let v): print("ok", v)
    case .failure(let e as Err): print("err", e.code)
    case .failure(is Net): print("net")
    case .failure: print("unknown")
    }
}
var bag: [String: Any] = [:]
bag["a"] = 1; bag["b"] = "two"; bag["c"] = Dog("rex")
for k in bag.keys.sorted() {
    if case let s as String = bag[k] { print(k, "string", s) }
    else if let d = bag[k] as? Dog { print(k, d.name) }
    else if bag[k] is Int { print(k, "int", bag[k] as! Int) }
}
bag["c"] = nil
print(bag.count)
struct Box<T> { var v: T; func any() -> Any { return v } }
print(Box(v: 1).any(), Box<Any>(v: "q").v, Box(v: "z").any() is String)
let f: (Any) -> Bool = { $0 is Int }
print(f(1), f("a"), [1, 2].map { $0 as Any }.count)
func pair(_ p: (Any, Int)) -> String {
    switch p {
    case (let s as String, 1): return "s1 " + s
    case (is Int, _): return "int"
    default: return "none"
    }
}
print(pair(("x", 1)), pair((3, 1)), pair((3.5, 2)))
let u: Any = UInt8(3)
print(u is Int, u is UInt8, u as? UInt8 ?? 0)
let ch: Any = Character("c")
print(ch, String(describing: ch))
do { throw Err(code: 9) } catch let e as Net { print("no", e) } catch let e as Err { print("caught", e.code) }
enum E { case a, b(Int) }
let all: [Any] = [1, "two", 3.5, true, E.b(2), [1, 2], ["k": 1], E.a]
for x in all {
    switch x {
    case let i as Int where i > 5: print("large", i)
    case let i as Int: print("Int", i)
    case let s as String: print("String", s)
    case is Double, is Bool: print("Double or Bool")
    case E.a as E: print("E.a")
    case let e as E: print("E", e)
    case var xs as [Int]:
        xs.append(3)
        print("array", xs)
    default: print("other", x)
    }
}
func optional(_ x: Any?) -> String {
    switch x {
    case nil: return "nil"
    case let i as Int: return "int \(i)"
    case let .some(y): return "some \(y)"
    }
}
print(optional(nil), optional(1), optional("s"))
func either(_ x: Int, _ y: Int, _ z: String) -> Int {
    switch (x, y, z) {
    case (let a, 0, _), (0, let a, _): return a
    default: return 7
    }
}
print(either(1, 0, ""), either(0, 4, ""), either(1, 1, ""))
