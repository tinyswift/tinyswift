// Initializers `init` and `init?` with the same labels in one type, and
// `switch` statements that cover every case only together.

struct Version: Equatable {
    var major: Int
    var minor = 0

    init(_ major: Int) { self.major = major }

    init?(_ text: String) {
        let parts = text.split(separator: ".").map { Int($0) }
        guard parts.count == 2, let major = parts[0], let minor = parts[1] else { return nil }
        self.major = major
        self.minor = minor
    }

    init<S: Sequence>(_ parts: S) where S.Element == Int {
        major = 0
        for p in parts { major += p }
    }
}
print(Version(3), Version("4.2")!, Version("x") == nil, Version([1, 2]))
print(["1.1", "b", "2.5"].compactMap { Version($0) }.count, [1, 2].map { Version($0).major })
let fromText: (String) -> Version? = Version.init
let fromNumber: (Int) -> Version = Version.init
print(fromText("7.1")?.minor ?? -1, fromText("7") == nil, fromNumber(8).major)

class Node {
    let name: String

    init(_ name: String) { self.name = name }

    init?(_ number: Int) {
        if number < 0 { return nil }
        name = "#\(number)"
    }

    convenience init() { self.init("empty") }

    convenience init?(twice number: Int) { self.init(number * 2) }
}
print(Node("a").name, Node(5)?.name ?? "none", Node(-5)?.name ?? "none", Node().name)
print(Node(twice: 4)?.name ?? "none", Node(twice: -4)?.name ?? "none")

enum Event {
    case key(Character?, count: Int)
    case move(Int?, Bool)
    case quit
}
func describe(_ e: Event) -> String {
    switch e {
    case .key(let c?, let count): return "key \(c) \(count)"
    case .key(nil, let count): return "no key \(count)"
    case .move(let x?, true): return "fast to \(x)"
    case .move(_?, false): return "slow"
    case .move(nil, _): return "nowhere"
    case .quit: return "quit"
    }
}
print(describe(.key("a", count: 2)), describe(.key(nil, count: 1)), describe(.move(3, true)))
print(describe(.move(3, false)), describe(.move(nil, true)), describe(.quit))

func compare(_ a: Int?, _ b: Int?) -> String {
    switch (a, b) {
    case (let x?, let y?): return "both \(x + y)"
    case (let x?, nil), (nil, let x?): return "one \(x)"
    case (nil, nil): return "none"
    }
}
print(compare(1, 2), compare(1, nil), compare(nil, 2), compare(nil, nil))

func level(_ e: Event?) -> Int {
    switch e {
    case .key(.some, count: _)?: return 1
    case .key(.none, _)?: return 2
    case .move?, .quit?: return 3
    case nil: return 4
    }
}
print(level(.key("x", count: 0)), level(.key(nil, count: 0)), level(.quit), level(nil))
