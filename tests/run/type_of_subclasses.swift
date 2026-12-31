// The class of an object whose type has subclasses.
protocol A {}
extension A { func name() -> String { "\(type(of: self))" } }
class B: A { func me() -> String { "\(type(of: self))" }; class func make() -> String { "\(self)" }; func mk() -> String { type(of: self).make() } }
class C: B { override class func make() -> String { "C!" } }
let b: B = C()
print(type(of: b))
print(b.me())
print(b.mk())
print(String(describing: type(of: b)))
print(type(of: b) == C.self, type(of: b) == B.self)
print(b.name())
func g<T>(_ x: T) -> String { "\(type(of: x)) \(T.self)" }
print(g(b))
