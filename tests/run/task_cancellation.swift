let t = Task { () -> Int in
    var n = 0
    while !Task.isCancelled {
        n += 1
        await Task.yield()
    }
    return n
}
await Task.yield()
t.cancel()
print(await t.value >= 0, t.isCancelled)
let s = Task {
    do {
        try await Task.sleep(for: .seconds(60))
        print("slept")
    } catch is CancellationError {
        print("cancelled")
    } catch {
        print("other")
    }
}
await Task.yield()
s.cancel()
await s.value
let g = await withTaskGroup(of: Int.self) { g in
    for i in 0..<3 {
        g.addTask {
            do { try await Task.sleep(for: .milliseconds(i == 1 ? 5 : 60_000)); return i } catch { return -1 }
        }
    }
    let first = await g.next()!
    g.cancelAll()
    print(g.isCancelled, g.addTaskUnlessCancelled { 7 })
    var rest = [first]
    for await x in g { rest.append(x) }
    return rest
}
print(g)
struct E: Error {}
do {
    try await withThrowingTaskGroup(of: Void.self) { g in
        g.addTask { try await Task.sleep(for: .seconds(60)) }
        g.addTask { throw E() }
        try await g.next()
        try await g.waitForAll()
    }
} catch { print("group", error) }
let h = Task {
    await withTaskCancellationHandler {
        while !Task.isCancelled { await Task.yield() }
        print("done")
    } onCancel: { print("handler") }
}
await Task.yield()
h.cancel()
await h.value
func work() async -> String {
    do { try await Task.sleep(for: .seconds(60)); return "worked" } catch { print("async let ended"); return "stopped" }
}
func f() async -> Int { async let x = work(); return 3 }
let o = Task { await f() }
print(await o.value)
let p = Task { try Task.checkCancellation(); await Task.yield(); try Task.checkCancellation(); return 1 }
p.cancel()
do { print(try await p.value) } catch { print(error) }
let c = Task { async let y = work(); return await y }
await Task.yield(); c.cancel(); print(await c.value)
