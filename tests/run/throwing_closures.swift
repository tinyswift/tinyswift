// Throwing function types, throwing closures, `rethrows`, and the array
// methods with closures that throw.
struct Bad: Error {
    let n: Int
}

func check(_ x: Int) throws -> Int {
    if x < 0 { throw Bad(n: x) }
    return x * 10
}

let g = { (x: Int) throws -> Int in try check(x) }
do {
    print(try g(1))
    print(try g(-2))
} catch let e as Bad {
    print("caught", e.n)
} catch {}

func apply(_ h: (Int) throws -> Int, _ v: Int) rethrows -> Int {
    return try h(v) + 1
}
// A non-throwing argument: no `try` needed.
print(apply({ $0 * 3 }, 2))
do {
    print(try apply(check, 4))
    print(try apply({ try check($0) }, -5))
} catch let e as Bad {
    print("caught", e.n)
} catch {}

// A closure that throws without saying so.
let inferred = { (x: Int) -> Int in
    if x == 0 { throw Bad(n: 0) }
    return x
}
print((try? inferred(0)) == nil)
print(try! inferred(7))

// Stored throwing functions.
struct Validator {
    let rule: (String) throws -> Bool
    func run(_ s: String) -> String {
        do {
            return try rule(s) ? "ok" : "no"
        } catch {
            return "error"
        }
    }
}
let v = Validator(rule: { s in
    if s.isEmpty { throw Bad(n: 1) }
    return s.count > 2
})
print(v.run("abcd"), v.run("ab"), v.run(""))
let f: (Int) throws -> Int = check
print((try? f(-1)) ?? -1)

let xs = [1, 2, 3]
do {
    print(try xs.map { try check($0) })
    print(try xs.filter { try check($0) > 15 })
    print(try xs.reduce(0) { try $0 + check($1) })
    print(try xs.contains { try check($0) == 20 })
    print(try xs.first { try check($0) == 30 } ?? 0)
    try xs.forEach { print(try check($0)) }
    print(try xs.allSatisfy { try check($0) > 0 })
    print(
        try xs.compactMap { x -> Int? in
            if x == 2 { return nil }
            return try check(x)
    })
    print(try [1, -4, 5].map { try check($0) })
} catch let e as Bad {
    print("caught", e.n)
} catch {}
