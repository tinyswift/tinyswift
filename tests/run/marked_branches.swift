// `try` and `await` in front of an `if` or `switch` that is a value.
struct Failed: Error {}
func risky(_ n: Int) throws -> Int {
    if n < 0 { throw Failed() }
    return n * 2
}
func pick(_ n: Int) throws -> Int {
    return try if n > 2 { try risky(n) } else { 1 }
}
func last(_ n: Int) throws -> String {
    try switch n {
    case 0: "zero"
    default: "\(try risky(n))"
    }
}
print((try? pick(1)) ?? 0, (try? pick(4)) ?? 0)
print((try? last(0)) ?? "none", (try? last(5)) ?? "none", (try? last(-1)) ?? "none")
let x = try if true { try risky(8) } else { 0 }
print(x)
func waits(_ n: Int) async throws -> Int {
    let y = try await if n == 1 { try await other() } else { try risky(n) }
    return y
}
func other() async throws -> Int { return 7 }
print(try await waits(1), try await waits(3))
