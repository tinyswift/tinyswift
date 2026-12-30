// A mutating method that a class has from a protocol's extension, called on
// an object that a dictionary doesn't have yet.
protocol P { var value: Int { get set } }
extension P { mutating func bump() { value += 1 } }
class Box: P { var value: Int; init(_ v: Int) { value = v } }
var d: [Int: Box] = [:]
d[1, default: Box(0)].bump()
d[1, default: Box(0)].bump()
print(d.count, d[1]?.value ?? -1)
var a = [Box(1)]
a[0].bump()
print(a[0].value)
class Special: Box { override init(_ v: Int) { super.init(v * 10) } }
var e: [String: Special] = [:]
e["a", default: Special(1)].bump()
print(e["a"]!.value, e.count)
