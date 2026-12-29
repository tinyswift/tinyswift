// Generic initializers.
struct Text {
    var s: String
    init<T>(of x: T) { s = "<\(x)>" }
    init(of x: Int) { s = "int \(x)" }
    init<T: CustomStringConvertible, U>(_ x: T, and y: U) where U: CustomStringConvertible { self.init(of: x.description + y.description) }
}
print(Text(of: "a").s, Text(of: 1).s, Text(of: [1.5]).s)
struct P: CustomStringConvertible { var description: String { "P!" } }
print(Text(P(), and: P()))
enum Size { case small, large
    init<S: Sequence>(_ s: S) where S.Element == Int { var n = 0; for x in s { n += x }; self = n > 5 ? .large : .small }
}
print(Size([1, 2]), Size([1, 9]))
struct Even { var v: Int
    init?<T: BinaryInteger>(_ x: T) { let n = Int(x); if n % 2 == 1 { return nil }; v = n }
}
print(Even(UInt8(4))?.v ?? -1, Even(Int64(3))?.v ?? -1)
struct Box<T> { var v: T; var note: String
    init<U>(_ v: T, note: U) { self.v = v; self.note = "\(note)" }
}
let b = Box<Int>(1, note: 2.5)
print(b)
let c = Box("x", note: true)
print(c.v, c.note)
extension Text { init<T>(twice x: T) { self.init(of: "\(x)\(x)") } }
print(Text(twice: 3).s, Text.init(of: 2.5).s)
let t: Text = .init(of: 4.5)
print(t)
struct Fails { var n: Int; init<T>(_ f: () throws -> T) rethrows { _ = try f(); n = 1 } }
print(Fails { 3 }.n)
