// Getters that throw, wait or change the value they belong to.
struct Bad: Error {}

protocol Source {
    var v: Int { get throws }
    var w: Int { get async }
}

struct S: Source {
    var ok: Bool
    var v: Int {
        get throws {
            if !ok { throw Bad() }
            return 3
        }
    }
    var w: Int {
        get async {
            await Task.yield()
            return 4
        }
    }
    var both: Int { get async throws { try await v + w } }
    subscript(i: Int) -> Int { get throws { try v + i } }
    static var s: Int { get throws { 9 } }
}

// Plain properties meet such requirements.
struct Plain: Source {
    let v = 10
    var w: Int { 20 }
}

final class Lazy: Source {
    var v: Int { get throws(Bad) { throw Bad() } }
    let w = 1
}

struct Counter {
    var count = 0
    var next: Int {
        mutating get {
            count += 1
            return count
        }
    }
    subscript(step: Int) -> Int {
        mutating get {
            count += step
            return count
        }
    }
}

func sum<T: Source>(_ x: T) async throws -> Int { try await x.v + x.w }
func any(_ x: any Source) async -> Int { await ((try? x.v) ?? -1) + x.w }

let s = S(ok: true)
do {
    print(try s.v, await s.w, try await s.both, try s[2], try S.s)
    print(try await sum(s), try await sum(Plain()))
    _ = try S(ok: false).v
} catch {
    print("bad")
}
print(await any(s), await any(Plain()), await any(Lazy()))
var c = Counter()
print(c.next, c.next, c[10], c.next, c.count)

struct Steps {
    var n = 1
    var log = ["new"]
    subscript(i: Int) -> Int {
        mutating get {
            n += i
            log.append("get \(i)")
            return n
        }
        set {
            n = newValue
            log.append("set \(i)")
        }
    }
}
var steps = Steps()
steps[1] = 4
steps[2] += 1
print(steps[1], steps.log)
