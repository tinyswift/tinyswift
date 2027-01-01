import Foundation

var s: IndexSet = [5, 1, 2, 9, 3]
print(Array(s), s.count, s.contains(2), s.contains(4), s.first!, s.last!)
s.insert(4); s.insert(integersIn: 8...12); print(s.rangeView.map { "\($0)" }, s.map { $0 * 2 }.count)
s.remove(10); s.remove(integersIn: 2..<4); print(s.map { $0 }, s.reversed().first!)
let t = IndexSet(integersIn: 4..<9)
print(Array(s.union(t)), Array(s.intersection(t)), Array(s.subtracting(t)), Array(s.symmetricDifference(t)))
print(s.integerGreaterThan(5) ?? -1, s.integerLessThan(4) ?? -1, s == IndexSet([1, 4, 5, 8, 9, 11, 12]), IndexSet().isEmpty)
for i in s where i.isMultiple(of: 2) { print(i, terminator: " ") }
print(s.isSuperset(of: [4, 5]), s.min()!, s.filter { $0 > 8 })
