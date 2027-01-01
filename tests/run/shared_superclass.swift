// The class that two arguments of different subclasses share.
class V: Equatable { var n = 0; static func == (a: V, b: V) -> Bool { a.n == b.n } }
class B: V {}
func same<T: Equatable>(_ a: T, _ b: T) -> Bool { a == b }
func find<T: Equatable>(_ xs: [T], _ x: T) -> Bool { xs.contains(x) }
print(same(V(), B()), same(B(), V()), find([V()], B()))
let vs = [V(), B()]; print(vs.contains(B()), vs.firstIndex(of: B())!, vs.lastIndex(of: B())!)
let o: V? = nil; print(o ?? B())
