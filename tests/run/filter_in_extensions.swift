// `filter` in an extension of `Sequence` gives an array for every type.
extension Sequence {
    func halves(_ test: (Element) -> Bool) -> ([Element], [Element]) { (filter { !test($0) }, filter(test)) }
    func kept(_ test: (Element) -> Bool) -> [Element] {
        let all = self.filter(test)
        return all
    }
}
extension Collection {
    var twice: [[Element]] {
        let all = filter { _ in true }
        return [all, all]
    }
}
print([1, 2, 3].halves { $0 > 1 }, (1...4).halves { $0 % 2 == 0 })
print("abc".kept { $0 != "b" }, "abcd".dropFirst().kept { $0 != "c" }, Set([3]).kept { _ in true })
print([1: "a"].kept { $0.value == "a" }.map(\.key), [1, 2, 3].lazy.map { $0 * 2 }.kept { $0 > 2 })
print("ab".twice, [5].twice)
print("abc".filter { $0 != "b" }, [1: 2, 3: 4].filter { $0.key > 1 })
print([1, 2].underestimatedCount, "abc".underestimatedCount)
var out = "start "
["x", "y"].joined(separator: "-").write(to: &out)
print(out)
