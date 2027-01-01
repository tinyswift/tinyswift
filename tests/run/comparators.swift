// Sorting with comparators of key paths.
import Foundation
struct E { var name: String, n: Int }
let es = [E(name: "a", n: 1), E(name: "b", n: 2), E(name: "c", n: 1)]
print(es.sorted(using: KeyPathComparator(\.n)).map(\.name))
print(es.sorted(using: [KeyPathComparator(\.n), KeyPathComparator(\.name, order: .reverse)]).map(\.name))
print(es.sorted(using: KeyPathComparator(\E.name, order: .reverse)).map(\.name))
var sorted = es
sorted.sort(using: KeyPathComparator(\.n, order: .reverse))
print(sorted.map(\.name))
struct F { let a: Int?, s: String }
let fs = [F(a: 2, s: "x"), F(a: nil, s: "y"), F(a: 1, s: "z")]
print(fs.sorted(using: KeyPathComparator(\.a)).map(\.s), fs.sorted(using: [KeyPathComparator(\F.a, order: .reverse)]).map(\.s))
struct ByLength: SortComparator {
    var order: SortOrder = .forward
    func compare(_ a: String, _ b: String) -> ComparisonResult {
        let r: ComparisonResult = a.count < b.count ? .orderedAscending : a.count > b.count ? .orderedDescending : .orderedSame
        guard order == .reverse else { return r }
        return r == .orderedAscending ? .orderedDescending : r == .orderedDescending ? .orderedAscending : r
    }
}
print(["ccc", "a", "bb"].sorted(using: ByLength()), ["ccc", "a", "bb"].sorted(using: ByLength(order: .reverse)))
var c = KeyPathComparator(\E.name)
c.order = .reverse
print(c.order == .reverse, c == KeyPathComparator(\E.name), c == KeyPathComparator(\E.name, order: .reverse), c.keyPath == \E.name)
print([KeyPathComparator(\E.n)].compare(es[0], es[1]) == .orderedAscending)
