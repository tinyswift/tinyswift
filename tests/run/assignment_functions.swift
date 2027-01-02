// Assignment operators as functions, and sets where a `SetAlgebra` is asked for.
print([1, 2, 3].reduce(into: 0, +=))
var w = 1; let op: (inout Int, Int) -> Void = (+=); op(&w, 4); print(w)
func applyTo(_ x: inout Int, _ f: (inout Int, Int) -> Void) { f(&x, 3) }
applyTo(&w, *=); print(w)
func sa<T: SetAlgebra>(_ a: T, _ b: T) -> T { var x = a.union(b); x.formIntersection(a); return x }
func sb<T: SetAlgebra>(_ a: T, _ e: T.Element) -> Bool { var x = a; x.insert(e); return x.contains(e) && x.remove(e) != nil && T().isEmpty }
print(sa(Set([1]), Set([2])).count, sb(Set([1]), 2))
let o: Int? = 4; print(o.unsafelyUnwrapped)
