// Members of sequences that give arrays of arrays, and use those.

extension Sequence {
    func chunked(while same: (Element, Element) -> Bool) -> [[Element]] {
        var out: [[Element]] = []
        for x in self {
            if let last = out.last?.last, same(last, x) {
                out[out.count - 1].append(x)
            } else {
                out.append([x])
            }
        }
        return out
    }
}

extension Array {
    func pairs() -> [[Element]] {
        var out: [[Element]] = []
        for x in self {
            if out.isEmpty || out[out.count - 1].count == 2 {
                out.append([])
            }
            out[out.count - 1].append(x)
        }
        return out
    }
}

print([1, 2, 3, 7, 8, 1].chunked { $1 == $0 + 1 })
print("aabccc".chunked { $0 == $1 }.map(\.count))
print((1...5).chunked { $1 % 2 == 0 })
print([1, 2, 3, 4, 5].pairs(), [1, 2, 3, 4, 5].pairs().pairs())
