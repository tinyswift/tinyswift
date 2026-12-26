// Files of one module can each have private declarations of one name.

private let limit = 10
private struct Entry {
    let value: Double
}

private func describe(_ e: Entry) -> String {
    return "[\(e.value)]"
}

private func size(_ n: Int) -> String {
    return "main size \(n)"
}

private enum Level: Int {
    case low = 1
    case high
}

private class Counter {
    private var n = 0
    func next() -> Int {
        n += 1
        return n
    }
}

var store = Store()
for key in ["a", "b", "c", "d"] {
    store.add(key)
}
print(store.summary(), store.misses, stored, store.first(), store.log.count)
var cursor = Store.Cursor()
while let e = cursor.next(store) {
    print(e)
}
print(cursor.left(store), secret(store), secret(Store.hushed()))
print(describe(Entry(value: 1.5)), size(limit), Entry(value: 2))
print(Level.high.rawValue, Level(rawValue: 1) == .low)
private let counter = Counter()
print(counter.next() + counter.next())
print(Token(name: "t", id: 9).shown(), shout(Token(name: "u", id: 1)))
print(Sealed.make(4).doubled, lines(3).width)
let cat = Cat(named: "Tom")
print(cat.speak(), cat.name, Animal().speak())
