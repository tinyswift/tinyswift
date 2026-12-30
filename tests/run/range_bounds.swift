// Ranges of any type whose values can be compared.
func width<T: Comparable>(_ r: Range<T>) -> String { return "\(r.lowerBound) to \(r.upperBound)" }
func holds<T: Comparable>(_ r: ClosedRange<T>, _ x: T) -> Bool { return r.contains(x) }
print(width(1..<3), width("a"..<"b"), holds(1...3, 2), holds(1.5...3, 0))
let r = Range(1...3)
let c = ClosedRange(1..<4)
print(r, c)
extension Range { func mid(_ x: Bound) -> Bool { return x != lowerBound && contains(x) } }
extension Range where Bound == Int { var middle: Int { return (lowerBound + upperBound) / 2 } }
extension ClosedRange { var ends: [Bound] { return [lowerBound, upperBound] } }
print((1..<9).mid(1), (1.0..<9).mid(2), (2..<8).middle, ("x"..."z").ends)
struct Version: Comparable { let n: Int; static func < (a: Version, b: Version) -> Bool { return a.n < b.n } }
let vs = Version(n: 1)..<Version(n: 5)
print(vs.contains(Version(n: 4)), vs.contains(Version(n: 5)), vs.isEmpty)
let s = "hello"
let i = s.startIndex..<s.index(s.startIndex, offsetBy: 3)
print(s[i], i.contains(s.startIndex))
let b: Range<UInt8> = 10..<20
print(b.map { $0 + 1 }, b.reduce(0, +), Array(b.reversed()), b.filter { $0 % 2 == 0 })
let set: Set<ClosedRange<Int>> = [1...2, 1...2, 2...3]
print(set.count, [1..<2, 3..<4], [0.5...1])
for x in Int8(126)...127 { print(x) }
for (k, x) in (3...5).enumerated() { print(k, x) }
var opt: ClosedRange<Double>? = nil
opt = 0...1
if let o = opt { print(o, o.upperBound) }
let d: [String: Range<Int>] = ["a": 1..<2]
print(d["a"]!, (1..<5).randomElement()! < 5, stride(from: 0, to: 4, by: 2).map { $0 })
func inRange(_ r: Range<Double>) { print(r) }
inRange(0..<1); inRange(-1..<1)
print(type(of: 1..<2), type(of: 0.5...1), Range<Int>.self)
debugPrint(1..<2, 0.5...1)
@propertyWrapper struct Clamped<V: Comparable> { var v: V; let limits: ClosedRange<V>; var wrappedValue: V { get { v } set { v = min(max(newValue, limits.lowerBound), limits.upperBound) } }; init(wrappedValue: V, _ limits: ClosedRange<V>) { self.limits = limits; v = min(max(wrappedValue, limits.lowerBound), limits.upperBound) } }
struct Audio { @Clamped(0...11) var volume = 5; @Clamped(0...1) var balance = 0.5 }
var au = Audio(); au.volume = 40; au.balance = -3
print(au.volume, au.balance)
let a: UInt8 = 3
let u = a...200
print(u, u.contains(7), u.count)
let v = 1..<a
print(v, 0.5...2, ("a"..."f").contains("c"))
let w: ClosedRange<UInt8> = 1...5
var t = 0
for x in w { t += Int(x) }
print(t, w.first!, w.overlaps(2...9), w.clamped(to: 3...4), w.min()!, w.max()!)
