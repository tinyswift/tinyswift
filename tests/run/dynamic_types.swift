// `type(of:)` of objects and values whose type is not known, and what takes
// types as arguments.
protocol Animal: AnyObject { init(); static func make() -> Self; func speak() -> String }
class Dog: Animal { required init() {}; class func make() -> Self { return self.init() }; func speak() -> String { return "woof" } }
class Puppy: Dog { override func speak() -> String { return "yip" } }
final class Tiny: Puppy { override func speak() -> String { return "eek" } }
let pets: [any Animal] = [Dog(), Puppy(), Tiny()]
for p in pets { print(type(of: p), type(of: p).init().speak(), type(of: p).make().speak()) }
let o: AnyObject = Tiny()
print(type(of: o), type(of: o) == Tiny.self, type(of: o) == Puppy.self)
let x: Any = Puppy()
print(type(of: x), type(of: x) is Dog.Type)
protocol Counted { static var n: Int { get } }
struct A: Counted { static var n: Int { return 1 } }
struct B {}
func test<T>(_ t: T.Type) -> Int { if let p = t as? any Counted.Type { return p.n }; return 0 }
func tested<T>(_ t: T.Type) -> Int { if let p = T.self as? Counted.Type { return p.n }; return 0 }
print(test(A.self), test(B.self), tested(A.self), tested(Int.self))
func num<T: Counted>(_ t: T.Type) -> Int { return t.n }
let counted: any Counted.Type = A.self
print(num(counted))
var seen: [ObjectIdentifier: String] = [:]
seen[ObjectIdentifier(Int.self)] = "int"
seen[ObjectIdentifier(String.self)] = "string"
let text: Any = "x"
print(seen[ObjectIdentifier(type(of: text))]!, seen[ObjectIdentifier(Bool.self)] == nil)
print(ObjectIdentifier(Int.self) == ObjectIdentifier(Int.self))
