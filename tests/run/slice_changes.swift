// Changing array slices, whose indices are the array's.
var s = [1, 2, 3][1...]
s.append(contentsOf: [9])
s = s + [4]
print(s, s.startIndex, s + [1], [1] + s)
s += [4]
print(s)
s.insert(0, at: s.startIndex)
s.insert(contentsOf: [5, 6], at: 2)
print(s, s.remove(at: 3), s)
s.removeSubrange(1...2)
print(s, s.indices)
s.removeAll { $0 == 8 }
print(s, s.isEmpty)
s.removeAll()
print(s, [1, 2, 3, 4].dropFirst() + [9])
