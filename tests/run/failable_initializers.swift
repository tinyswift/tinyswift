// Initializers `init?`, which give `nil` instead of a value.

struct Even {
    let half: Int
    init?(_ n: Int) {
        if n % 2 != 0 { return nil }
        half = n / 2
    }
    init?(text: String) {
        guard let n = Int(text) else { return nil }
        self.init(n)
    }
    init(double n: Int) {
        self.init(n * 2)!
    }
}

func show(_ e: Even?) {
    if let e { print("half", e.half) } else { print("odd") }
}
show(Even(4))
show(Even(5))
show(Even(text: "12"))
show(Even(text: "13"))
show(Even(text: "abc"))
print(Even(double: 21).half, Even(8)!.half, Even(7)?.half ?? -1)
let mapped = [1, 2, 3, 4].compactMap { Even($0) }
print(mapped.count, mapped[1].half)

enum Level {
    case low, high
    init?(_ text: String) {
        switch text {
        case "low": self = .low
        case "high": self = .high
        default: return nil
        }
    }
}
for t in ["low", "high", "other"] {
    guard let l = Level(t) else {
        print("no level", t)
        continue
    }
    switch l {
    case .low: print("is low")
    case .high: print("is high")
    }
}

extension Int {
    init?(roman c: Character) {
        switch c {
        case "I": self = 1
        case "V": self = 5
        case "X": self = 10
        default: return nil
        }
    }
}
print(Int(roman: "V") ?? 0, Int(roman: "Q") ?? 0)

struct Pair<T> {
    var first: T
    var second: T
    init?(_ items: [T]) {
        guard items.count == 2 else { return nil }
        first = items[0]
        second = items[1]
    }
}
if let p = Pair([3, 4]) { print(p.first, p.second) }
print(Pair(["a"]) == nil)
print(Pair<String>(["a", "b"])!.second)

// A class frees the properties that already have a value.
class Token {
    let name: String
    init(_ name: String) { self.name = name }
    deinit { print("free", name) }
}

class Account {
    let token: Token
    var balance: Int
    init?(_ name: String, balance: Int = 10) {
        token = Token(name)
        if balance < 0 { return nil }
        self.balance = balance
    }
    deinit { print("close", token.name) }
}

class Savings: Account {
    var rate = 2
    init?(_ name: String, rate: Int) {
        if rate == 0 { return nil }
        self.rate = rate
        super.init(name, balance: rate - 5)
    }
}

class Plain: Account {
    var note = "plain"
}

func accounts() {
    if let a = Account("ada") { print(a.token.name, a.balance) }
    if Account("bob", balance: -1) == nil { print("no bob") }
    if let s = Savings("cleo", rate: 6) { print(s.token.name, s.balance, s.rate) }
    if Savings("dan", rate: 1) == nil { print("no dan") }
    if Savings("eve", rate: 0) == nil { print("no eve") }
    if let p = Plain("fay", balance: 3) { print(p.note, p.token.name, p.balance) }
}
accounts()

// It may throw errors, too.
enum Problem: Error {
    case empty
}

struct Name {
    let text: String
    init?(_ s: String) throws {
        if s.isEmpty { throw Problem.empty }
        if s == "-" { return nil }
        text = s
    }
}
for s in ["x", "-", ""] {
    do {
        if let n = try Name(s) { print("name", n.text) } else { print("nameless") }
    } catch {
        print("empty")
    }
}

protocol Parsed {
    init?(source: String)
    var value: Int { get }
}

struct Number: Parsed {
    let value: Int
    init?(source: String) {
        guard let n = Int(source) else { return nil }
        value = n
    }
}

struct Length: Parsed {
    let value: Int
    init?(source: String) {
        value = source.count
        if value > 3 { return nil }
    }
}

func parse<T: Parsed>(_ s: String, else other: T) -> Int {
    if let x = T(source: s) { return x.value }
    return -other.value
}
let one = Number(source: "1")!
let two = Length(source: "ab")!
print(parse("42", else: one), parse("abc", else: one), parse("abc", else: two), parse("abcd", else: two))
let implied: Even? = .init(10)
print(implied!.half)

// Overriding initializers, default values, and other places for calls.
class Base {
    let x: Int
    init?(_ x: Int) {
        if x < 0 { return nil }
        self.x = x
    }
    init?(up x: Int = 5) {
        if x > 9 { return nil }
        self.x = x + 1
    }
}

class Sure: Base {
    override init(_ x: Int) { super.init(x < 0 ? 0 : x)! }
}

class Unsure: Base {
    override init?(_ x: Int) { super.init(x) }
}
print(Sure(-3).x, Unsure(4)?.x ?? 0, Unsure(-4)?.x ?? 0)
print(Base()?.x ?? 0, Base(up: 10)?.x ?? 0)

var calls = 0
struct Lazy {
    init?(_ n: inout Int, _ more: @autoclosure () -> Int) {
        n += 1
        if n > 1 {
            n += more()
            return nil
        }
    }
}
print(Lazy(&calls, 3) != nil, Lazy(&calls, 5) != nil, calls)
let make = { (x: Int) in Base(x) }
print(make(-3) == nil, make(3) == nil)

// An initializer that always gives a value meets the requirement, too.
struct Always: Parsed {
    let value: Int
    init(source: String) { value = source.count * 2 }
}
print(Always(source: "ab").value, parse("abc", else: Always(source: "")))

struct Handle: ~Copyable {
    let fd: Int
    init?(_ fd: Int) {
        if fd < 0 { return nil }
        self.fd = fd
    }
    deinit { print("close", fd) }
}

func open(_ fd: Int) {
    if let h = Handle(fd) { print("open", h.fd) } else { print("none") }
}
open(3)
open(-3)
