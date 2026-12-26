// `async let`: each value is worked out by a task of its own, on another
// thread if it can be, while the function goes on.
func fib(_ n: Int) async -> Int {
    if n < 2 {
        return n
    }
    if n < 12 {
        return await fib(n - 1) + fib(n - 2)
    }
    async let a = fib(n - 1)
    async let b = fib(n - 2)
    return await a + b
}

struct Oops: Error {
    let code: Int
}

func risky(_ n: Int) async throws -> String {
    try await Task.sleep(nanoseconds: 1_000_000)
    if n < 0 {
        throw Oops(code: n)
    }
    return "ok \(n)"
}

func both(_ x: Int, _ y: Int) async throws -> String {
    async let first = try risky(x)
    async let second: String = try risky(y)
    return try await first + ", " + second
}

final class Log: Sendable {
    let name: String
    init(name: String) {
        self.name = name
    }
    deinit {
        print("log", name, "closed")
    }
    func note(_ s: String) async {
        try? await Task.sleep(nanoseconds: 2_000_000)
        print(name, s)
    }
}

// The scope waits for tasks whose values nobody asks for.
func unused() async {
    print("unused")
    let log = Log(name: "a")
    async let done: Void = log.note("written")
    async let n = 5
    if await n == 5 {
        return
    }
    await done
}

actor Tally {
    var total = 0
    func add(_ n: Int) -> Int {
        total += n
        return n
    }
    func addAll() async -> Int {
        async let a = add(1)
        async let b = add(2)
        async let c = add(3)
        return await a + b + c + total
    }
}

print(await fib(20))
do {
    print(try await both(1, 2))
    print(try await both(3, -4))
} catch let e as Oops {
    print("failed", e.code)
}
await unused()
let tally = Tally()
print(await tally.addAll(), await tally.total)

for i in 0..<3 {
    async let square = i * i
    async let words = ["n", "\(i)"]
    let twice = await square * 2
    print(twice, await words.count, await words[1])
}
async let last = fib(15)
print(await last)

// A finished task has let go of what it captured and of its result.
func scoped(_ i: Int) async {
    let log = Log(name: "scope \(i)")
    async let made = Log(name: "result \(i)")
    async let length = log.name.count
    print(await made.name, await length)
}
for i in 0..<3 {
    await scoped(i)
    print("after", i)
}
