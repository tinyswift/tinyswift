// What ranges have in common with other collections.
let r = 0..<5
print(r.max(by: { $0 > $1 })!, r.min(by: { $0 > $1 })!, (1...3).max(by: <)!)
print(r.count(where: { $0 > 1 }), (1...3).count(where: { $0 > 1 }))
print(r.firstIndex(of: 2)!, r.firstIndex(of: 9) as Any, r.firstIndex(where: { $0 > 2 })!, r.lastIndex(where: { $0 < 2 })!)
print(r.sorted(by: >), (1...3).reversed().first!, r.starts(with: [0, 1]), r.split(separator: 2).count)
print(r.elementsEqual([0, 1, 2]), r.last(where: { $0 < 3 })!, r.randomElement() != nil, r.shuffled().count)
print(r.lexicographicallyPrecedes([1]), r.dropFirst(3).prefix(2).map { $0 })
print(zip(r, 1...).map { $0 + $1 }, r.enumerated().map { $0.offset }, r.reduce(into: [Int]()) { $0.append($1) })
let empty = 3..<3
print(empty.max(by: <) as Any, empty.count(where: { _ in true }))

// `Element(count)` and `squareRoot()` in extensions of collections.
extension Collection where Element: BinaryFloatingPoint {
    var mean: Element? { isEmpty ? nil : reduce(0, +) / Element(count) }
    var deviation: Element? {
        guard let m = mean, count > 1 else { return nil }
        return (map { ($0 - m) * ($0 - m) }.reduce(0, +) / Element(count - 1)).squareRoot()
    }
}
let xs = [2.0, 4, 4, 4, 5, 5, 7, 9]
print(xs.mean!, (xs.deviation! * 1000).rounded() / 1000, [Float]().mean as Any, ([1, 3] as [Float]).mean!)
print((xs.map { $0 * 2 }.reduce(0, +) / 4).rounded(), (xs.map { Int($0) }.reduce(0, +) + 1).isMultiple(of: 3))
