// Sequences and iterators of any type, `sequence`, `repeatElement`, and what
// has an identity.
struct User: Identifiable { let id: Int; let name: String }
final class Session: Identifiable { var n = 0 }
struct Tag: Identifiable { var id: String { "tag" } }
func ids<T: Identifiable>(_ xs: [T]) -> [T.ID] { xs.map { $0.id } }
print(ids([User(id: 3, name: "a"), User(id: 1, name: "b")]), ids([Tag()]))
let a = Session(), b = Session()
print(a.id == a.id, a.id == b.id, a.id == ObjectIdentifier(a), Set([a.id, b.id, a.id]).count)
print((ObjectIdentifier(a) < ObjectIdentifier(b)) != (ObjectIdentifier(b) < ObjectIdentifier(a)))
func byID<T: Identifiable>(_ xs: [T], _ id: T.ID) -> T? { xs.first { $0.id == id } }
print(byID([User(id: 3, name: "a")], 3)?.name ?? "none")

func evens(below n: Int) -> AnySequence<Int> {
    AnySequence { () -> AnyIterator<Int> in
        var i = -2
        return AnyIterator {
            i += 2
            return i < n ? i : nil
        }
    }
}
let e = evens(below: 7)
for x in e { print(x, terminator: " ") }
print(Array(e), e.map { $0 * 2 }, e.contains(4), e.reduce(0, +))
let erased: [AnySequence<Int>] = [AnySequence([1, 2]), AnySequence(Set([5])), AnySequence(1...3)]
print(erased.map { Array($0) })
var it = AnyIterator([7, 8].makeIterator())
print(it.next() ?? 0, it.next() ?? 0, it.next() ?? 0)

for x in sequence(first: 1, next: { $0 < 50 ? $0 * 3 : nil }) { print(x, terminator: " ") }
print(Array(sequence(first: 3) { $0 > 0 ? $0 - 1 : nil }))
let fib = sequence(state: (0, 1)) { (s: inout (Int, Int)) -> Int? in
    let r = s.0
    s = (s.1, s.0 + s.1)
    return r > 30 ? nil : r
}
print(Array(fib), Array(fib.prefix(3)))
final class Node { let v: Int; let next: Node?; init(_ v: Int, _ next: Node?) { self.v = v; self.next = next } }
let list = Node(1, Node(2, Node(3, nil)))
print(sequence(first: list, next: { $0.next }).map { $0.v })

print(Array(repeatElement("ab", count: 3)), repeatElement(1, count: 4).count, repeatElement(1, count: 4).reduce(0, +))
var filled = [1]
filled += repeatElement(0, count: 2)
filled.append(contentsOf: repeatElement(9, count: 1))
print(filled)
let small: UInt8 = numericCast(200 as Int)
let wide: Int = numericCast(small)
print(small, wide + 1)
