// The `<` that an enum gets when it says that it is `Comparable`, a raw value
// that an initializer of an enum passes on, and names used again in a `case`.
enum Level: Comparable, CaseIterable {
    case low, middle, high
}

enum Version: Comparable {
    case beta(Int)
    case release(major: Int, minor: Int)
    case named(String, Level)
    case last
}

enum Sign: Int {
    case minus = -1, plus = 1
}

extension Sign: Comparable {
    static func < (a: Sign, b: Sign) -> Bool { a.rawValue < b.rawValue }
}

enum Box<T> {
    case empty, full(T)
}

extension Box: Equatable where T: Equatable {}
extension Box: Comparable where T: Comparable {}

print(Level.low < .high, Level.high <= .middle, Level.allCases.sorted(by: >))
print(max(Level.low, .middle), Level.allCases.min() ?? .high)
let versions: [Version] = [
        .last, .named("b", .low), .release(major: 1, minor: 2), .beta(2), .release(major: 1, minor: 0), .beta(1),
        .named("a", .high), .named("a", .low), .release(major: 0, minor: 9),
]
for v in versions.sorted() { print(v) }
print(Sign.minus < .plus, (Level.low ... .middle).contains(.high))
print(Box<Int>.empty < .full(1), Box.full(2) < .full(1), Box.full("a") < .full("b"))

enum Direction: String {
    case north, south

    init?(short: String) {
        switch short {
        case "n": self = .north
        default: self.init(rawValue: short.lowercased())
        }
    }

    init?(number: Int) {
        guard number >= 0 else { return nil }
        self.init(rawValue: number == 0 ? "north" : "other")
    }

    init(sure text: String) {
        self.init(rawValue: text)!
    }
}

for text in ["n", "SOUTH", "west"] {
    print(Direction(short: text).map { $0.rawValue } ?? "none")
}
print(Direction(number: 0) == .north, Direction(number: 1) == nil, Direction(number: -1) == nil)
print(Direction(sure: "south"))

struct Account {
    private(set) var (owner, balance) = ("ann", 10)
    mutating func add(_ n: Int) { balance += n }
}

var account = Account()
account.add(5)
print(account.owner, account.balance)

func describe(_ v: Version) -> String {
    switch v {
    case .beta(let n):
        let n = n + 1
        return "beta \(n)"
    case .release(let major, let minor):
        var major = major
        major *= 10
        return "release \(major).\(minor)"
    case .named(let text, _):
        guard let text = text.first else { return "no name" }
        return "named \(text)"
    case .last:
        return "last"
    }
}

print(versions.prefix(4).map(describe))

let lowest: Level = min(.high, .low)
print(max(Level.low, .high), min(.high, Level.middle), lowest)
