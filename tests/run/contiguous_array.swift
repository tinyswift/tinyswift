// `ContiguousArray`, and what collections that can change give.
var c: ContiguousArray<Int> = [3, 1, 2]
c.append(5); c[0] = 9
print(c, c.count, c == [9, 1, 2, 5], c.sorted(), c.last!, c.map { $0 * 2 }, c[1..<3])
c.remove(at: 0); c.insert(7, at: 1); c += [1]
c.sort()
print(c, ContiguousArray(repeating: "x", count: 2), Array(c.reversed()), c.contains(7), c.isEmpty)
var s = Set<ContiguousArray<Int>>(); s.insert(c); print(s.count)
c.removeAll(); print(c)
for x in ContiguousArray([1, 2]) { print(x) }
var w: ContiguousArray<Int> = [5, 2, 8, 1, 9, 4]
let p = w.partition { $0 > 4 }
print(p, w[..<p].allSatisfy { $0 <= 4 }, w[p...].allSatisfy { $0 > 4 })
w.sort { $0 > $1 }
w.reverse()
print(w, w.popLast() ?? 0, w.removeLast(), w)
w.removeAll { $0 % 2 == 0 }
w.removeFirst(1)
w.reserveCapacity(10)
w.swapAt(0, 0)
print(w, w.first ?? 0, w.isEmpty)
