actor Number {
    var value: Int
    var task: Task<Void, Never>?
    func increment() { value += 1 }
    func work(_ n: Int) -> Int { n < 2 ? n : work(n - 1) + work(n - 2) }
    init() async {
        value = 0
        task = Task.detached { await self.increment() }
        let made = work(27)
        print(made, value)
    }
    init(failing: Bool) async throws {
        value = 5
        if failing { throw CancellationError() }
        await Task.yield()
        increment()
    }
}
let n = await Number()
await n.task!.value
print(await n.value)
do { _ = try await Number(failing: true) } catch { print("failed") }
print(try await Number(failing: false).value)
