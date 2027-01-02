// Key paths that do not say what they lead to, compared, cast and joined.
struct E: Hashable { var name: String, n: Int }
let p: PartialKeyPath<E> = \.name
let e = E(name: "z", n: 3)
print(e[keyPath: p], p == \E.name, p == \E.n)
let all: [PartialKeyPath<E>] = [\.name, \.n]
for k in all { print(e[keyPath: k]) }
let a: AnyKeyPath = \E.n
print(a == all[1], e[keyPath: a] as Any)
if let n = all[1] as? KeyPath<E, Int> { print(e[keyPath: n] + 1) }
var names: [PartialKeyPath<E>: String] = [\.name: "Name", \.n: "Number"]
print(names[\.n]!)
if let w = p as? WritableKeyPath<E, String> { var c = e; c[keyPath: w] = "y"; print(c.name) }
// Casting, comparing and joining.
final class Box { var v = 1; let k = 2; var e = E(name: "b", n: 5) }
func kind<R, V>(_ p: KeyPath<R, V>) -> String {
    if p is ReferenceWritableKeyPath<R, V> { return "reference" }
    return p is WritableKeyPath<R, V> ? "writable" : "read"
}
print(kind(\Box.v), kind(\Box.k), kind(\E.name), kind(\String.count), kind(\Box.e.n))
let whole: KeyPath<Box, E> = \.e
print(Box()[keyPath: whole.appending(path: \.n)])
let deep = (\Box.e).appending(path: \E.name)
let box = Box()
box[keyPath: deep] = "changed"
print(box.e.name)
func update<T, V>(_ x: inout T, _ p: PartialKeyPath<T>, _ value: V) -> Bool {
    guard let w = p as? WritableKeyPath<T, V> else { return false }
    x[keyPath: w] = value
    return true
}
var e2 = e
print(update(&e2, \.name, "new"), update(&e2, \.n, "no"), update(&e2, \E.n, 9), e2.name, e2.n)
let fields: [(String, PartialKeyPath<E>)] = [("name", \.name), ("number", \E.n)]
for (label, path) in fields { print(label, e2[keyPath: path]) }
switch fields[1].1 {
case \E.name: print("the name")
case \E.n: print("the number")
default: print("none")
}
let i = 1, j = 2
print(\[Int].[i] == \[Int].[j], \[Int].[i] == \[Int].[1], Set([\E.name, \E.name]).count)
if let any = a as? PartialKeyPath<E> { print(any == \.n) }
print("x"[keyPath: a] == nil, a as? KeyPath<E, String> == nil, (a as! KeyPath<E, Int>) == \.n)
// Paths that read something else.
let number: KeyPath<E, Int> = \.n
print(number is WritableKeyPath<Int, Int>, number as? KeyPath<E, String> == nil, number is WritableKeyPath<E, Int>)
func swapped<R, V>(_ p: KeyPath<R, V>) -> Bool { p is KeyPath<V, R> }
print(swapped(\E.n), swapped(\Int.self), swapped(\Box.v))
