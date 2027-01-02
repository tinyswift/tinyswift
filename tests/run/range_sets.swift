// `RangeSet`, and the elements of collections at several ranges.

var s = RangeSet<Int>()
s.insert(contentsOf: 1..<5)
s.insert(contentsOf: 8..<10)
print(s, s.contains(4), s.contains(5), s.ranges.count, s.isEmpty)
s.insert(contentsOf: 5..<8)
print(s)
s.remove(contentsOf: 3..<4)
for r in s.ranges {
    print(r.lowerBound, r.upperBound)
}
let other = RangeSet([0..<2, 3..<5, 9..<12])
print(s.union(other), s.intersection(other))
print(s.subtracting(other), s.symmetricDifference(other))
print(RangeSet(4..<5).isSubset(of: s), s.isSuperset(of: other), s.isDisjoint(RangeSet(20..<30)))
print(s == other, Set([s, other, s]).count)

var numbers = [10, 25, 30, 7, 50, 25]
let big = numbers.indices(where: { $0 > 20 })
print(big, Array(numbers[big]), numbers[big].count)
print(numbers.indices(of: 25))
print(numbers.removingSubranges(big).map { $0 + 1 })
print(numbers.moveSubranges(big, to: 1), numbers)
numbers.removeSubranges(RangeSet(0..<2))
print(numbers)

let text = "a-b--c"
let dashes = text.indices(of: "-")
print(dashes.ranges.count, String(text[dashes]), String(text.removingSubranges(dashes)))
var odd = RangeSet([1, 3, 4], within: numbers)
print(odd, odd.insert(2, within: numbers), odd.insert(2, within: numbers))
odd.remove(3, within: numbers)
print(odd)
