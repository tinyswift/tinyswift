// A dictionary as a collection: its indices, and generic code that takes
// any collection.

extension Collection {
    var second: Element? {
        let i = index(after: startIndex)
        return i == endIndex ? nil : self[i]
    }
    var shown: String {
        return "\(count) items"
    }
}

func total<C: Collection>(_ c: C) -> Int {
    var n = 0
    var i = c.startIndex
    while i != c.endIndex {
        n += 1
        i = c.index(after: i)
    }
    return n
}

func firstOf<C: Collection>(_ c: C) -> C.Element? {
    return c.isEmpty ? nil : c[c.startIndex]
}

let ages = ["Ann": 31, "Bo": 25, "Cy": 40]
print(total(ages), total(Set([1, 2])), total([Int: Int]()), ages.shown)

// Every pair, by index.
var names: [String] = []
var i = ages.startIndex
while i < ages.endIndex {
    names.append("\(ages[i].key) \(ages[i].value)")
    i = ages.index(after: i)
}
print(names.sorted(), ages.indices.count)

if let oldest = ages.firstIndex(where: { $0.value == 40 }) {
    print(ages[oldest])
}
if let bo = ages.index(forKey: "Bo") {
    print(ages[bo].value, bo == ages.endIndex)
}
print(ages.index(forKey: "Di") == nil)

var one = ["k": 5]
print(firstOf(one)!, one.second == nil, one.randomElement()!, Array(one))
let gone = one.remove(at: one.startIndex)
print(gone, one.isEmpty, one.randomElement() == nil)
print(ages.dropFirst().count, ages.prefix(2).count)

// The usual members are still the dictionary's own.
one["a", default: 1] += 1
one["b"] = 7
print(one["a"]!, one.count, one.removeValue(forKey: "b")!, one)

// `where` of a `catch` ends before the block.
enum Failure: Error {
    case code(Int)
}

func isBig(_ n: Int) -> Bool {
    return n > 2
}

func attempt(_ n: Int) {
    do {
        throw Failure.code(n)
    } catch Failure.code(let k) where isBig(k) {
        print("big", k)
    } catch let e as Failure where !isBig(1) {
        print("small", e)
    } catch {
        print("other")
    }
}
attempt(5)
attempt(1)
