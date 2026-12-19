struct Point: Hashable {
    var x: Int
    var y: Int
}

enum Token: Equatable {
    case number(Int)
    case word(String)
    case end
}

struct Version: Comparable {
    var major: Int
    var minor: Int

    static func < (lhs: Version, rhs: Version) -> Bool {
        if lhs.major != rhs.major {
            return lhs.major < rhs.major
        }
        return lhs.minor < rhs.minor
    }
}

final class Account: Equatable {
    let id: Int

    init(id: Int) {
        self.id = id
    }

    static func == (lhs: Account, rhs: Account) -> Bool {
        return lhs.id == rhs.id
    }
}

struct Line: Equatable {
    var from: Point
    var to: Point
    var label: String?
}

let p = Point(x: 1, y: 2)
print(p == Point(x: 1, y: 2), p != Point(x: 2, y: 1))
var visits: [Point: Int] = [:]
visits[p, default: 0] += 1
visits[Point(x: 1, y: 2), default: 0] += 1
visits[Point(x: 5, y: 5)] = 7
print(visits[p] ?? 0, visits[Point(x: 5, y: 5)] ?? 0, visits.count)
print([p, Point(x: 0, y: 0)] == [Point(x: 1, y: 2), Point(x: 0, y: 0)], [p].contains(Point(x: 1, y: 2)))

print(Token.number(3) == .number(3), Token.number(3) == .number(4), Token.word("a") == .end, Token.end == .end)
let tokens: [Token] = [.word("x"), .number(1), .end]
print(tokens.firstIndex(of: .number(1)) ?? -1)

let versions = [Version(major: 1, minor: 4), Version(major: 0, minor: 9), Version(major: 1, minor: 0)]
let sortedVersions = versions.sorted()
print(sortedVersions.map { "\($0.major).\($0.minor)" })
let newest = versions.max()!
print(newest.major, newest.minor)
print(Version(major: 1, minor: 0) < Version(major: 1, minor: 2), Version(major: 2, minor: 0) >= Version(major: 1, minor: 9))
print(Version(major: 1, minor: 0) == Version(major: 1, minor: 0))

let a1 = Account(id: 7)
let a2 = Account(id: 7)
print(a1 == a2, a1 === a2)

let l1 = Line(from: p, to: Point(x: 3, y: 3), label: nil)
let l2 = Line(from: p, to: Point(x: 3, y: 3), label: "x")
print(l1 == l2, l1 == Line(from: p, to: Point(x: 3, y: 3), label: nil))

let maybe: Point? = Point(x: 1, y: 2)
print(maybe == p, maybe != nil)
