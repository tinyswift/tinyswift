// One file of the module in tests/access/private: main.swift uses what it
// can of it, and the programs in ../private_uses.swift what they cannot.

private let limit = 3
private(set) var stored = 0
private struct Entry {
    let key: String
    var hits = 0
    func shown() -> String {
        return "\(key):\(hits)"
    }
}

private func describe(_ e: Entry) -> String {
    return "<" + e.shown() + ">"
}

private func size(_ n: Int) -> String {
    return "store size \(n)"
}

struct Store {
    private var entries: [Entry] = []
    private(set) var misses = 0
    private(set) var log: [String] = []
    fileprivate var secret = 5
    private static let step = 2
    fileprivate enum State {
        case empty
        case full
    }
    private var state: State {
        return entries.count < limit ? .empty : .full
    }

    mutating func add(_ key: String) {
        guard state == .empty else {
            misses += Store.step
            return
        }
        entries.append(Entry(key: key))
        stored += 1
        log.append(key)
        touch(entries.count - 1)
    }
    private mutating func touch(_ i: Int) {
        entries[i].hits += 1
    }

    // A nested type sees the private members of the type around it.
    struct Cursor {
        private var at = 0
        mutating func next(_ s: Store) -> String? {
            guard at < s.entries.count else {
                return nil
            }
            at += 1
            return describe(s.entries[at - 1])
        }
    }
    private init(quiet: Bool) {
        secret = 1
    }
    init() {}
    static func hushed() -> Store {
        return Store(quiet: true)
    }
}

extension Store {
    // So do extensions in the same file, also of the nested type.
    func summary() -> String {
        return size(entries.count) + ", " + listed()
    }
    private func listed() -> String {
        return entries.map { $0.shown() }.joined(separator: " ")
    }
    private subscript(i: Int) -> Entry {
        return entries[i]
    }
    func first() -> String {
        return self[0].key
    }
}

extension Store.Cursor {
    func left(_ s: Store) -> Int {
        return s.entries.count
    }
}

func secret(_ s: Store) -> Int {
    return s.secret
}

struct Token {
    var name: String
    private var id = 7
    init(name: String, id: Int) {
        self.name = name
        self.id = id
    }
    func shown() -> String {
        return "\(name)#\(id)"
    }
}

struct Sealed {
    private var code: Int
    static func make(_ n: Int) -> Sealed {
        return Sealed(code: n)
    }
    var doubled: Int {
        return code * 2
    }
}

struct Lines {
    fileprivate var count: Int
    var width = 4
}

func lines(_ n: Int) -> Lines {
    return Lines(count: n)
}

private protocol Quiet {
    func whisper() -> String
}

extension Quiet {
    func loud() -> String {
        return whisper() + "!"
    }
}

extension Token: Quiet {
    fileprivate func whisper() -> String {
        return "psst " + name
    }
}

func shout(_ t: Token) -> String {
    return t.loud()
}

class Animal {
    private var fed = 0
    fileprivate(set) var name = "animal"
    fileprivate func noise() -> String {
        return "..."
    }
    func speak() -> String {
        fed += 1
        return "\(name) \(noise()) \(fed)"
    }
}

class Cat: Animal {
    override fileprivate func noise() -> String {
        return "meow"
    }
    init(named: String) {
        super.init()
        name = named
    }
}

// Members of one name that do not see each other: main.swift has the rest.

extension Store {
    private func helper(_ n: Int = 1) -> String {
        return "store helper \(n)"
    }
    private var tag: String {
        return "store tag"
    }
    private static func make() -> String {
        return "store make"
    }
    private static var kind: String {
        return "store kind"
    }
    func fromStore() -> [String] {
        let closure = { self.helper(2) + "/" + tag }
        return [helper(), closure(), self.tag, Store.make(), Self.kind]
    }
}

protocol Shape {
    var sides: Int { get }
}

extension Shape {
    private func note() -> String {
        return "shape note \(sides)"
    }
    func noted() -> String {
        return note() + self.note()
    }
}

class Cache {
    private var hits = 0
    private var log: [String] = []
    private var on: (Int) -> Int = { $0 + 1 }
    private lazy var watched: Int = hits + 1
    private func bump(_ n: Int) {
        hits += n
        self.log.append("cache bump \(n)")
        watched += 1
    }
    private static var made = 0
    init() {
        hits = 1
        Cache.made += 1
    }
    func use() -> String {
        bump(1)
        return "\(hits) \(log) \(on(1)) \(self.on(2)) \(Cache.made)"
    }
    fileprivate func step() -> Int {
        return 1
    }
    func steps() -> Int {
        return step()
    }
}

// In this file, `step` can be overridden.
class SmallCache: Cache {
    private var hits = 100
    override fileprivate func step() -> Int {
        return 2
    }
    private func bump(_ n: Int) {
        hits += n
    }
    func useSmall() -> Int {
        bump(5)
        self.bump(1)
        return hits + super.steps()
    }
}

// Initializers and subscripts, too.

extension Token {
    private init(_ n: Int) {
        self.init(name: "store", id: n)
    }
    private subscript(i: Int) -> String {
        return "store \(name) \(i)"
    }
    static func fromStore(_ n: Int) -> String {
        return Token(n).shown() + " " + Token(n)[n]
    }
}

class Box {
    private var kept: [Int] = [1, 2, 3]
    let label: String
    init() {
        label = "box"
    }
    private init(_ n: Int) {
        label = "box of \(n)"
    }
    private subscript(i: Int) -> Int {
        get { return kept[i] }
        set { kept[i] = newValue }
    }
    static func numbered(_ n: Int) -> Box {
        let b = Box(n)
        b[0] = n
        b[1] += n
        return b
    }
    func shown() -> String {
        return "\(label) \(self[0]) \(self[1])"
    }
}

struct Pair<T> {
    let a: T
    let b: T
    init(_ a: T, _ b: T) {
        self.a = a
        self.b = b
    }
}

extension Pair {
    private init(both: T) {
        self.init(both, both)
    }
    static func storePair(_ x: T) -> Pair<T> {
        return Pair(both: x)
    }
}
