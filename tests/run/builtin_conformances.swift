// Built-in types that conform to a program's protocols.
protocol Shape { var area: Double { get }
    func name() -> String }
protocol Describable { var description: String { get } }
extension Shape { func show() -> String { return "\(name()): \(area)" } }
extension Int: Shape { var area: Double { return Double(self * self) }
    func name() -> String { return "Int" } }
extension Double: Shape { var area: Double { return self }
    func name() -> String { return "Double" } }
extension Bool: Shape { var area: Double { return self ? 1 : 0 }
    func name() -> String { return "Bool" } }
extension Character: Shape { var area: Double { return 0.5 }
    func name() -> String { return "Character" } }
extension UInt8: Shape { var area: Double { return 8 }
    func name() -> String { return "UInt8" } }
struct Sq: Shape { var area: Double
    func name() -> String { return "Sq" } }
let shapes: [any Shape] = [3, 2.5, true, UInt8(3), Sq(area: 4), Character("c")]
for s in shapes { print(s.show())
    if let i = s as? Int { print("int", i + 1) }
    if s is Bool { print("bool") }
    if let u = s as? UInt8 { print("u8", u) }
}
func total<T: Shape>(_ xs: [T]) -> Double { var t = 0.0; for x in xs { t += x.area }; return t }
print(total([1, 2, 3]), total([1.5, 2]))
func f(_ s: some Shape) -> String { return s.name() }
print(f(3), f(true), 3.show())
extension Int: Describable {}
extension Bool: Describable {}
extension Double: Describable {}
let ds: [any Describable] = [1, false, 2.5]
for d in ds { print(d.description) }
extension Int: Error {}
do { throw 7 } catch let e as Int { print("caught", e) } catch { print("other") }
protocol Zero { static var zero: Self { get }
    static func make(_ n: Int) -> Self
    init(z: Int)
    mutating func reset() }
extension Int: Zero { static var zero: Int { return 0 }
    static func make(_ n: Int) -> Int { return n }
    init(z: Int) { self = z }
    mutating func reset() { self = 0 } }
extension Double: Zero { static var zero: Double { return 0 }
    static func make(_ n: Int) -> Double { return Double(n) }
    init(z: Int) { self = Double(z) }
    mutating func reset() { self = 0 } }
func sum<T: Zero>(_ a: T) -> T { var x = a; x.reset(); return x }
print(sum(3), sum(4.5))
print(Int.zero, Double.make(3), Int(z: 4))
protocol Tagged { var tag: String { get } }
extension Int: Tagged { var tag: String { return "Int" } }
extension Int64: Tagged { var tag: String { return "Int64" } }
extension UInt: Tagged { var tag: String { return "UInt" } }
extension UInt64: Tagged { var tag: String { return "UInt64" } }
extension Int8: Tagged { var tag: String { return "Int8" } }
extension Float: Tagged { var tag: String { return "Float" } }
let xs: [any Tagged] = [1, Int64(2), UInt(3), UInt64(4), Int8(5), Float(6.5)]
for x in xs { print(x.tag, x, x is Int, x is Int64, (x as? UInt64) ?? 0, (x as? Float) ?? 0) }
extension Int { var k: Int { return 1 } }
extension Int64 { var k: Int { return 2 } }
print(3.k, Int64(3).k)
