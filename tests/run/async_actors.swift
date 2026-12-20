// async functions, await, Task, async let and actors (tasks run eagerly).
func fetch(_ id: Int) async -> Int {
    return id * 10
}

func total(_ ids: [Int]) async -> Int {
    var sum = 0
    for id in ids {
        sum += await fetch(id)
    }
    return sum
}

actor Counter {
    var count = 0
    let name: String
    init(name: String) {
        self.name = name
    }
    func increment(by n: Int) -> Int {
        count += n
        return count
    }
}

let task = Task {
    await total([1, 2, 3])
}
let counter = Counter(name: "hits")
let a = await counter.increment(by: 2)
let b = await counter.increment(by: 3)
print(counter.name, a, b, await counter.count)
print(await task.value)
async let x = fetch(7)
print(await x)
let t2: Task<String, Never> = Task(priority: .high) {
    "done"
}
t2.cancel()
print(await t2.value)

struct Oops: Error {}

func risky(_ ok: Bool) async throws -> Int {
    if !ok {
        throw Oops()
    }
    return 1
}

do {
    print(try await risky(true))
    let r = try await risky(false)
    print(r)
} catch {
    print("caught")
}
