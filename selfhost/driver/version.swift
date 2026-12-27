// Semantic versions and version requirements: `1.4.0`, `2.0.0-beta.1`, and
// `"1.2"`, `"~1.2"`, `">=1.0, <1.5"`. Ported from src/semver.rs.

// An identifier of a prerelease tag. Numbers sort before words.
enum PrereleasePart {
    case number(Int)
    case word(String)
}

struct Version {
    var major: Int
    var minor = 0
    var patch = 0
    var pre: [PrereleasePart] = []

    var text: String {
        var out = "\(major).\(minor).\(patch)"
        for i in 0..<pre.count {
            out += i == 0 ? "-" : "."
            switch pre[i] {
            case .number(let n):
                out += String(n)
            case .word(let w):
                out += w
            }
        }
        return out
    }

    func isRelease(of other: Version) -> Bool {
        return major == other.major && minor == other.minor && patch == other.patch
    }
}

// Less than 0 if `a` comes before `b`, 0 if they are the same version.
func compareVersions(_ a: Version, _ b: Version) -> Int {
    for (x, y) in [(a.major, b.major), (a.minor, b.minor), (a.patch, b.patch)] where x != y {
        return x < y ? -1 : 1
    }
    if a.pre.isEmpty || b.pre.isEmpty {
        // A release comes after its prereleases.
        return a.pre.isEmpty ? (b.pre.isEmpty ? 0 : 1) : -1
    }
    for i in 0..<min(a.pre.count, b.pre.count) {
        let order = comparePrereleaseParts(a.pre[i], b.pre[i])
        if order != 0 {
            return order
        }
    }
    return a.pre.count - b.pre.count
}

func comparePrereleaseParts(_ a: PrereleasePart, _ b: PrereleasePart) -> Int {
    switch (a, b) {
    case (.number(let x), .number(let y)):
        return x == y ? 0 : x < y ? -1 : 1
    case (.word(let x), .word(let y)):
        return x == y ? 0 : x < y ? -1 : 1
    case (.number, .word):
        return -1
    case (.word, .number):
        return 1
    }
}

func isDigits(_ s: String) -> Bool {
    return s.allSatisfy { $0 >= "0" && $0 <= "9" }
}

// A number without a sign or leading zeros that fits in 32 bits.
func versionNumber(_ s: String) -> Int? {
    if s.isEmpty || !isDigits(s) || (s.count > 1 && s.hasPrefix("0")) {
        return nil
    }
    guard let n = Int(s), n <= 4_294_967_295 else {
        return nil
    }
    return n
}

// A version in a requirement, which may leave out its last parts.
struct PartialVersion {
    // One to three numbers.
    var numbers: [Int] = []
    var pre: [PrereleasePart] = []

    // The lowest version it stands for.
    var low: Version {
        return Version(
            major: numbers[0], minor: numbers.count > 1 ? numbers[1] : 0, patch: numbers.count > 2 ? numbers[2] : 0,
            pre: pre)
    }

    // The first release after every version it stands for, `1.3.0` for
    // `1.2`, or nil for a full version.
    var next: Version? {
        switch numbers.count {
        case 1:
            return Version(major: numbers[0] + 1)
        case 2:
            return Version(major: numbers[0], minor: numbers[1] + 1)
        default:
            return nil
        }
    }

    // The first release that may break users of this one: the leftmost
    // number that is not zero goes up.
    var breaking: Version {
        if numbers[0] > 0 || numbers.count == 1 {
            return Version(major: numbers[0] + 1)
        }
        if numbers[1] > 0 || numbers.count == 2 {
            return Version(major: 0, minor: numbers[1] + 1)
        }
        return Version(major: 0, minor: 0, patch: numbers[2] + 1)
    }
}

func parsePartialVersion(_ text: String) -> PartialVersion? {
    var p = PartialVersion()
    let halves = text.split(separator: "-", maxSplits: 1, omittingEmptySubsequences: false).map { String($0) }
    for part in halves[0].split(separator: ".", omittingEmptySubsequences: false) {
        guard let n = versionNumber(String(part)) else {
            return nil
        }
        p.numbers.append(n)
    }
    if halves.count > 1 {
        for part in halves[1].split(separator: ".", omittingEmptySubsequences: false) {
            let word = String(part)
            if isDigits(word) {
                guard let n = versionNumber(word) else {
                    return nil
                }
                p.pre.append(.number(n))
            } else if word.allSatisfy({ isASCIIWord($0) && $0 != "_" }) {
                p.pre.append(.word(word))
            } else {
                return nil
            }
        }
    }
    return p.numbers.count > 3 || (!p.pre.isEmpty && p.numbers.count < 3) ? nil : p
}

func parseVersion(_ text: String) -> Version? {
    guard let p = parsePartialVersion(text), p.numbers.count == 3 else {
        return nil
    }
    return p.low
}

struct VersionBound {
    let version: Version
    let inclusive: Bool
}

// One part of a requirement.
struct VersionRange {
    var low: VersionBound? = nil
    var high: VersionBound? = nil
    // The version whose release's prereleases it takes, if any.
    var prereleasesOf: Version? = nil
}

// A version requirement. `1.2.3` (or `^1.2.3`) takes compatible versions:
// up to the next change of the leftmost number that is not zero. `~1.2.3`
// takes patches only, `=1.2.3` that version, and `>`, `>=`, `<`, `<=`
// compare; parts separated by commas must all hold, and `*` takes any
// version. A prerelease is taken only when a part names a prerelease of the
// same release.
struct VersionRequirement {
    let text: String
    var ranges: [VersionRange] = []

    func matches(_ v: Version) -> Bool {
        var named = v.pre.isEmpty
        for r in ranges {
            if let low = r.low {
                let order = compareVersions(v, low.version)
                if order < 0 || (order == 0 && !low.inclusive) {
                    return false
                }
            }
            if let high = r.high {
                let order = compareVersions(v, high.version)
                if order > 0 || (order == 0 && !high.inclusive) {
                    return false
                }
            }
            if let p = r.prereleasesOf, p.isRelease(of: v) {
                named = true
            }
        }
        return named
    }
}

func parseRequirement(_ text: String) -> VersionRequirement? {
    var out = VersionRequirement(text: text.trimmingCharacters(in: .whitespaces))
    for part in text.split(separator: ",", omittingEmptySubsequences: false) {
        guard let r = parseVersionRange(part.trimmingCharacters(in: .whitespaces)) else {
            return nil
        }
        out.ranges.append(r)
    }
    return out
}

func parseVersionRange(_ part: String) -> VersionRange? {
    if part == "*" {
        return VersionRange()
    }
    let found = [">=", "<=", ">", "<", "=", "~", "^"].first { part.hasPrefix($0) }
    let rest = String(part.dropFirst(found == nil ? 0 : found!.count)).trimmingCharacters(in: .whitespaces)
    guard let p = parsePartialVersion(rest) else {
        return nil
    }
    let low = p.low
    var r = VersionRange()
    if !low.pre.isEmpty {
        r.prereleasesOf = low
    }
    switch found ?? "^" {
    case "~":
        r.low = VersionBound(version: low, inclusive: true)
        r.high = VersionBound(
            version: p.next ?? Version(major: low.major, minor: low.minor + 1), inclusive: false)
    case "=":
        r.low = VersionBound(version: low, inclusive: true)
        r.high = VersionBound(version: p.next ?? low, inclusive: p.next == nil)
    case ">=":
        r.low = VersionBound(version: low, inclusive: true)
    case ">":
        r.low = VersionBound(version: p.next ?? low, inclusive: p.next != nil)
    case "<":
        r.high = VersionBound(version: low, inclusive: false)
    case "<=":
        r.high = VersionBound(version: p.next ?? low, inclusive: p.next == nil)
    default:
        r.low = VersionBound(version: low, inclusive: true)
        r.high = VersionBound(version: p.breaking, inclusive: false)
    }
    return r
}
