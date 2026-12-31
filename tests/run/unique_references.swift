// Copy on write, and `Self` in classes with subclasses.
final class Storage { var items: [Int] = []; init(_ i: [Int]) { items = i } }
struct Stack {
    private var s = Storage([])
    var count: Int { s.items.count }
    mutating func push(_ x: Int) {
        if !isKnownUniquelyReferenced(&s) { print("copy"); s = Storage(s.items) }
        s.items.append(x)
    }
}
var a = Stack(); a.push(1); a.push(2)
var b = a
b.push(3); b.push(4); a.push(5)
print(a.count, b.count)
var o: Storage? = Storage([1])
print(isKnownUniquelyReferenced(&o))
let keep = o
print(isKnownUniquelyReferenced(&o), keep!.items)
o = nil
print(isKnownUniquelyReferenced(&o))
var k2 = keep!
print(isKnownUniquelyReferenced(&k2))
class B { init() { print("\(Self.self)", Self.self == C.self) }; class func new() -> String { "\(self)" }; static var title: String { "<\(Self.self)>" } }
class C: B {}
_ = B(); _ = C()
print(B.new(), C.new(), B.title, C.title)
