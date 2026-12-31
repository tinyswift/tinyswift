// Sets with any sequence, sets as keys and parts of hashable types, and
// arrays joined with a separator.
let few: Set = [1, 2, 3]
print(few.isSubset(of: 0...5), few.isSubset(of: [1, 2]), few.isSuperset(of: [3, 1]), few.isDisjoint(with: 4..<9))
print(few.symmetricDifference([3, 4]).sorted(), few.union(3...4).sorted())
var some = few
some.formIntersection([2, 3, 9])
some.formSymmetricDifference([3, 5])
print(some.sorted())
let groups: Set<Set<Int>> = [[1, 2], [2, 1], [3]]
print(groups.count, groups.contains([2, 1]), groups.contains([1]))
struct Item: Hashable {
    let name: String
    var tags: Set<String> = []
    var counts: [String: Int] = [:]
}
let a = Item(name: "a", tags: ["x", "y"], counts: ["k": 1])
let b = Item(name: "a", tags: ["y", "x"], counts: ["k": 1])
print(a == b, a.hashValue == b.hashValue, Set([a, b]).count, [a: 1][b] ?? 0)
print(Array([[1], [2, 3], []].joined(separator: [0])), Array([["a"], ["b"]].joined(separator: ["-", "-"])))
