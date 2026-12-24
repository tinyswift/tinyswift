// `Set`: unique elements, membership, set algebra and iteration. Results
// are sorted (or single elements) where Swift's order is unspecified.

struct Point: Hashable {
    let x: Int
    let y: Int
}

var visited = Set<Point>()
visited.insert(Point(x: 0, y: 0))
visited.insert(Point(x: 1, y: 0))
let again = visited.insert(Point(x: 0, y: 0))
print(again.inserted, visited.count, visited.contains(Point(x: 1, y: 0)), visited.contains(Point(x: 5, y: 5)))

let a: Set<String> = ["x", "y", "z"]
let b = Set(["y", "z", "w"])
print(a.union(b).sorted(), a.intersection(b).sorted())
print(a.subtracting(b).sorted(), a.symmetricDifference(b).sorted())
print(a.isSubset(of: a.union(b)), a.isSuperset(of: ["x"]), a.isDisjoint(with: b), a == Set(["z", "y", "x"]))

var numbers: Set = [3, 1, 4, 1, 5, 9, 2, 6]
print(numbers.count, numbers.sorted(), numbers.min()!, numbers.max()!)
var total = 0
for n in numbers {
    total += n
}
let big = numbers.filter { $0 > 5 }
print(total, numbers.map { $0 * 10 }.sorted(), big.sorted())
let removed = numbers.remove(9)
print(removed!, numbers.remove(100) == nil, numbers.count)
numbers.formUnion([10, 1])
numbers.subtract([1, 2, 3])
print(numbers.sorted())
print(Set(1...4).count, Set("hello").count, Set<Int>().isEmpty)

func unique(_ words: [String]) -> [String] {
    var seen = Set<String>()
    var out: [String] = []
    for w in words where seen.insert(w).inserted {
        out.append(w)
    }
    return out
}
print(unique(["b", "a", "b", "c", "a"]))
let one: Set = ["only"]
print(one, one.first!)
