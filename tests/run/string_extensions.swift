// Extensions of `String`: methods, properties, subscripts, initializers,
// static members and conformances, next to what `String` has by itself.

extension String {
    static let ellipsis = "..."
    static var made = 0

    static func line(_ n: Int) -> String {
        made += 1
        return Self(repeating: "-", count: n)
    }

    static func * (s: String, n: Int) -> String {
        return String(repeating: s, count: n)
    }

    // `count`, `hasPrefix` and so on mean `self`'s.
    var isShout: Bool { !isEmpty && uppercased() == self }
    var initials: String {
        return split(separator: " ").compactMap { $0.first }.map { String($0) }.joined()
    }
    var second: Character? {
        return count > 1 ? dropFirst().first : nil
    }

    func shout(_ mark: String = "!", times: Int = 1) -> String {
        return uppercased() + mark * times
    }

    func padded(to width: Int, with pad: Character = " ") -> String {
        if count >= width { return self }
        return String(repeating: String(pad), count: width - count) + self
    }

    func truncated(_ n: Int) -> String {
        count > n ? prefix(n) + String.ellipsis : self
    }

    mutating func wrap(_ quote: String) {
        self = quote + self
        append(quote)
        self += ""
    }

    mutating func clear() -> Int {
        let old = count
        self = ""
        return old
    }

    func countOf(_ test: (Character) -> Bool) -> Int {
        return filter(test).count
    }

    func pairs<T>(with x: T) -> [(Character, T)] {
        return map { ($0, x) }
    }

    // Used where it fits better than the built-in one.
    func contains(_ n: Int) -> Bool {
        return contains(String(n))
    }

    subscript(i: Int) -> Character {
        return Array(self)[i]
    }

    subscript(r: Range<Int>) -> String {
        return String(Array(self)[r.lowerBound..<r.upperBound])
    }

    subscript(r: ClosedRange<Int>) -> String {
        return self[r.lowerBound..<r.upperBound + 1]
    }
}

extension String {
    init(stars n: Int) {
        self = String(repeating: "*", count: n)
    }

    init(boxed s: String, in edge: String = "|") {
        self.init(stars: 1)
        self += edge + s + edge
    }

    var trimmed: String {
        get {
            var chars = Array(self)
            while let c = chars.first, c.isWhitespace { chars.removeFirst() }
            while let c = chars.last, c.isWhitespace { chars.removeLast() }
            return String(chars)
        }
        set {
            self = " " + newValue + " "
        }
    }

    enum Style {
        case plain, loud
    }

    func styled(_ s: Style) -> String {
        switch s {
        case .plain: return self
        case .loud: return shout()
        }
    }
}

print("hey".shout(), "hey".shout("?"), "hey".shout("?", times: 3), "hey".shout(times: 2))
print("OK".isShout, "ok".isShout, "".isShout, "ada king lovelace".initials)
print("abc".second ?? "-", "a".second ?? "-")
print("7".padded(to: 3, with: "0"), "[" + "ab".padded(to: 4) + "]", "abcdef".truncated(3))

var s = "word"
s.wrap("'")
print(s, s.count)
print(s.clear(), s.isEmpty)
s.wrap("\"")
print(s)

print("a1b2".countOf { $0.isNumber })
for (c, n) in "xy".pairs(with: 5) { print(c, n) }
print("a42".contains(42), "a42".contains(7), "a42".contains("a4"), "a42".contains { $0 == "2" })
print("hello"[1], "hello"[1..<3], "hello"[1...3])
print(String(stars: 3), String(boxed: "x"), String(boxed: "x", in: "#"), String("ab"), String(12))
let lines: String = .line(2)
print(String.line(4), String.made, "ab" * 2, lines)
print("  a b ".trimmed + ".")
s = "q"
s.trimmed = "z"
print("[\(s)]", "\(s)!".trimmed.shout())
print("a".styled(.loud), "a".styled(.plain), "b".styled(String.Style.loud))

let maybe: String? = "opt"
print(maybe?.shout() ?? "none", maybe!.shout(), ["b", "a"].map { $0.shout() })
print("""
    multi
    line
    """.shout().split(separator: "\n").count)

// Conformances.
protocol Named {
    var name: String { get }
    var count: Int { get }
    func hasPrefix(_ s: String) -> Bool
    func greet() -> String
}

extension Named {
    func greet() -> String { return "hello, \(name) (\(count))" }
    func twice() -> String { return greet() + greet() }
}

struct Person: Named {
    let name: String
    let count = 1
    func hasPrefix(_ s: String) -> Bool { return name.hasPrefix(s) }
}

extension String: Named {
    var name: String { return self }
}

func describe<T: Named>(_ x: T) -> String {
    return x.greet() + (x.hasPrefix("a") ? " a" : "")
}

print(describe("ann"), describe(Person(name: "bob")), "cy".twice())
let all: [any Named] = ["dan", Person(name: "eve"), "abe"]
for x in all {
    print(x.greet(), x.count, x.hasPrefix("a"), x is String)
    if let text = x as? String { print("text", text.shout()) }
}

extension String: Error {}

func fail(_ n: Int) throws -> Int {
    if n > 1 { throw "too big: \(n)" }
    return n
}

do {
    print(try fail(1))
    print(try fail(2))
} catch let e as String {
    print("caught", e)
} catch {
    print("other")
}
