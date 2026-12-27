// Files of one module can each have private declarations of one name.

import Foundation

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

extension Store {
    private func helper(_ n: Int = 5) -> String {
        return "main helper \(n)"
    }
    private var tag: String {
        return "main tag"
    }
    private static func make() -> String {
        return "main make"
    }
    private static var kind: String {
        return "main kind"
    }
    func fromMain() -> [String] {
        return [helper(), helper(3), tag, Store.make(), Store.kind]
    }
}

struct Square: Shape {
    let sides = 4
    private func note() -> String {
        return "square note"
    }
    func both() -> String {
        return note() + ", " + noted()
    }
}

class BigCache: SmallCache {
    private var hits = "big"
    private var log = 3.5
    private var watched = [1, 2]
    private static var made = "never"
    private func bump(_ n: Int) -> String {
        return "big bump \(n) \(hits) \(log) \(watched) \(BigCache.made)"
    }
    func step() -> String {
        return "big step"
    }
    func useBig() -> String {
        log += 1
        watched.append(3)
        return bump(7) + ", " + step()
    }
}

print(store.fromStore())
print(store.fromMain())
print(Square().both())
let cache = BigCache()
print(cache.use())
print(cache.useSmall(), cache.steps(), cache.step())
print(cache.useBig())

extension Token {
    private init(_ n: Int) {
        self.init(name: "main", id: n * 2)
    }
    private subscript(i: Int) -> Int {
        return i + 100
    }
    static func fromMain(_ n: Int) -> String {
        return Token(n).shown() + " \(Token(n)[n])"
    }
}

class Crate: Box {
    private var extra = [0, 0]
    let size: Int
    init(_ n: Int) {
        size = n
        super.init()
    }
    subscript(i: Int) -> String {
        get { return "crate \(extra[i])" }
        set { extra[i] = newValue.count }
    }
}

extension Pair {
    private init(both: T) {
        self.init(both, both)
        print("main pair")
    }
    static func mainPair(_ x: T) -> Pair<T> {
        return Pair(both: x)
    }
}

print(Token.fromStore(3), Token.fromMain(3))
print(Box.numbered(7).shown())
let crate = Crate(9)
crate[1] = "four"
print(crate[1], crate[0], crate.size, crate.shown())
print(Pair<Int>.storePair(1).b)
print(Pair<Int>.mainPair(2).b)

// What the compiler writes for a type uses its private members, and the
// library's initializers are everyone's.
struct Amount: Hashable {
    private let cents: Int
    init(_ n: Int) {
        cents = n
    }
}

print(Amount(3) == Amount(3), Amount(3) == Amount(4), Set([Amount(1), Amount(1)]).count)
print(Data("ab".utf8) == Data("ab".utf8))

// The functions that a name means as a value.
private func shownNumber(_ x: String) -> String {
    return "text " + x
}
func shownNumber(_ x: Int) -> String {
    return "number \(x)"
}
let showsText: (String) -> String = shownNumber
let showsNumber: (Int) -> String = shownNumber
print(showsText("a"), showsNumber(1))
