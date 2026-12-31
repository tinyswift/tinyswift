// Optional objects that closures return, and those that they are asked about.
class V { let n: Int; init(_ n: Int) { self.n = n } }
final class B: V { let s: String; init(_ n: Int, _ s: String) { self.s = s; super.init(n) } }
let xs: [V] = [B(1, "a"), V(2), B(3, "b")]
let bs = xs.compactMap { $0 as? B }
print(bs.count, bs.map { $0.s }, bs[0].n)
let d = [1: xs[0], 2: xs[1]]
print(d.compactMapValues { $0 as? B }.mapValues { $0.s })
print(Set([1, 2, 3]).compactMap { k in xs.first { $0.n == k && k != 2 } }.map { $0.n }.sorted())
print(Array(xs.lazy.compactMap { $0 as? B }.map { $0.s }).joined())
let os: [B?] = [bs[0], nil, bs[1]]
print(os.compactMap { $0 }.count, os.compactMap { $0?.s }, os.firstIndex { $0 == nil } ?? -1, os.filter { $0 != nil }.count)
var kept: [V?] = xs.map { $0 as? B }
print(kept.count, kept[1] == nil, (kept.last ?? nil)?.n ?? 0)
kept.removeAll { $0 == nil }
print(kept.count)
var names: [String: B] = [:]
for b in bs { names[b.s] = b }
print(names["a"]?.n ?? 0, names["z"]?.n ?? 0, names.removeValue(forKey: "b")?.n ?? 0, names.count)
var it = bs.makeIterator()
while let b = it.next() { print(b.s) }
print(sequence(first: 3) { $0 > 0 ? $0 - 1 : nil }.compactMap { i in xs.first { $0.n == i } }.map { $0.n })
