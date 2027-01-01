// Member types of built-in types.
struct W: Sequence { let d = [1: 2]; func makeIterator() -> [Int: Int].Iterator { d.makeIterator() } }
for (k, v) in W() { print(k, v) }
struct V: Sequence { let d: Set<Int> = [4]; func makeIterator() -> Set<Int>.Iterator { d.makeIterator() } }
print(V().map { $0 + 1 })
struct U<T>: Sequence { let d: [T]; func makeIterator() -> Array<T>.Iterator { d.makeIterator() } }
print(U(d: [1, 2]).map { $0 + 1 })
let i: Array<Int>.Index = 3; print(i)
let e: Array<Int>.Element = 3; print(e)
let a = [1, 2]; var it = a.makeIterator(); print(it.next()!)
let d = [1: 2]; var id = d.makeIterator(); print(id.next()!)
