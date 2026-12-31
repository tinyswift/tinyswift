// What changes between two arrays.
let old = ["a", "b", "c", "d", "e"]
let new = ["b", "c", "x", "e", "f", "a"]
let d = new.difference(from: old)
print(d.count, d.insertions.count, d.removals.count)
for c in d {
    switch c {
    case .insert(let offset, let element, let from):
        print("insert", element, "at", offset, from ?? -1)
    case let .remove(offset, element, to):
        print("remove", element, "at", offset, to ?? -1)
    }
}
print(old.applying(d)!, new.applying(d.inverse())!)
var byHand = old
for c in d {
    switch c {
    case .insert(offset: let i, element: let e, associatedWith: _): byHand.insert(e, at: i)
    case .remove(offset: let i, element: _, associatedWith: _): byHand.remove(at: i)
    }
}
print(byHand == new)
for c in d.inferringMoves() {
    if case .insert(_, let e, let from?) = c {
        print(e, "moved from", from)
    }
}
print([1, 2].applying([9, 8, 7, 6].difference(from: [5, 4, 3, 2])) ?? [])
print([1, 2, 3].difference(from: [1, 2, 3]).isEmpty, [Int]().difference(from: [1]).count)

// With one's own comparison, and of texts.
let loose = [10, 21, 30].difference(from: [11, 25, 35]) { $0 / 10 == $1 / 10 }
print(loose.isEmpty)
let text = "kitten".difference(from: "sitting")
print(text.count, "sitting".applying(text) ?? "?")
let steps = (0..<30).map { $0 * 7 % 11 }
let other = (0..<30).map { $0 * 5 % 11 }
let long = other.difference(from: steps)
print(long.count, long.map { c in if case .insert(let o, let e, _) = c { "+\(o):\(e)" } else { "-" } })
print(steps.applying(long)! == other)

// Made by hand: offsets must be different and what is associated must agree.
let one = CollectionDifference<Int>([.insert(offset: 0, element: 1, associatedWith: nil)])
print(one == [1].difference(from: []), one!.first!)
print(
    CollectionDifference<Int>([
            .insert(offset: 0, element: 1, associatedWith: nil), .insert(offset: 0, element: 2, associatedWith: nil),
    ]) == nil, CollectionDifference<Int>([.insert(offset: 0, element: 1, associatedWith: 2)]) == nil)
