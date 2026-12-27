// Built-in types' extensions through properties, subscripts and casts.
protocol HasID { var id: Int { get }
    associatedtype K
    func key() -> K }
extension Int: HasID { var id: Int { return self }
    func key() -> String { return "k\(self)" } }
extension Bool: HasID { var id: Int { return self ? 1 : 0 }
    func key() -> Bool { return self } }
func ids<T: HasID>(_ x: T) -> T.K { print(x.id); return x.key() }
print(ids(4), ids(true))
extension Int { var ext: Int { get { return self + 1 } set { self = newValue - 1 } }
    subscript(bit b: Int) -> Bool { get { return (self >> b) & 1 == 1 } set { if newValue { self |= 1 << b } else { self &= ~(1 << b) } } } }
var q = 4
q.ext = 10; print(q); q.ext += 5; print(q)
q[bit: 0] = true; print(q, q[bit: 0], q[bit: 1])
struct P { var a = 1; var b = 2.0 }
var p = P(); p.a.ext = 7; p.a[bit: 5] = true; print(p.a)
extension Double { mutating func scale(_ x: Double) { self *= x }
    init(ratio a: Int, _ b: Int) { if b == 0 { self = 0; return }; self = Double(a) / Double(b) } }
p.b.scale(4); print(p.b, Double(ratio: 1, 4), Double(ratio: 1, 0))
extension Character { static let star: Character = "*"
    init(digit: Int) { self = Character(String(digit)) }
    mutating func up() { self = Character(self.uppercased()) } }
var c: Character = .star; print(c, Character(digit: 7)); c = "a"; c.up(); print(c)
extension Float { init(tenths: Int) { self = Float(tenths) / 10 } }
print(Float(tenths: 5))
extension Int32: HasID { var id: Int { return Int(self) }
    func key() -> Double { return 1.5 } }
print(ids(Int32(9)))
let f = { (n: Int) -> Int in return n.ext * 2 }
print(f(3))
extension Int { func desc() -> String { return description + "!" + String(bitWidth) } }
print(5.desc())
func gen<T: CustomStringConvertible>(_ x: T) -> String { return x.description }
print(gen(3), gen(UInt8(4)), gen(true), gen("s"), gen(2.5))
extension Int { static func random() -> Int { return 4 } }
print(Int.random())
protocol Named { func n() -> String }
extension Int: Named { func n() -> String { return "i\(self)" } }
extension Double: Named { func n() -> String { return "d\(self)" } }
extension Character: Named { func n() -> String { return "c\(self)" } }
extension String: Named { func n() -> String { return "s\(self)" } }
extension Bool: Named { func n() -> String { return "b\(self)" } }
class C: Named { func n() -> String { return "C" } }
enum E: Named { case a(String), b
    func n() -> String { return "E" } }
func t() {
    let ps: [any Named] = [1, 2.5, Character("é"), "str", true, C(), E.a("x")]
    for p in ps {
        print(p.n(), (p as? Int) ?? -1, (p as? Double) ?? -1.0, (p as? Character) ?? "-", (p as? String) ?? "none", (p as? Bool) ?? false, p is C)
        if let e = p as? E { if case .a(let s) = e { print(s) } }
    }
    print((ps[0] as! Int) + 1, (ps[2] as! Character), ps[3] as! String + "!")
    var q: any Named = 3
    q = "now"; print(q.n(), q); q = 4.5; print(q)
    var o: (any Named)? = nil
    print(o == nil); o = 5; print(o!.n())
    let d: [String: any Named] = ["a": 1, "b": "two"]
    print(d["a"]!.n(), d["b"]!.n())
}
t()
var flag = true
flag.toggle()
print(flag)
struct A { var on = false }
var a = A(); a.on.toggle(); print(a.on)
var bs = [true, false]; bs[1].toggle(); print(bs)
print(UInt8(3).description, true.description, "x".description, Float(1.5).description, 3.description, Character("q").description, 2.5.description)
