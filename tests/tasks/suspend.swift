// Tasks that wait: each runs on its own stack, so waiting lets the others
// run. (The order of output is tinyswift's: tasks start at once and run
// until they wait.)
final class Mailbox {
    var waiting: CheckedContinuation<Int, Never>? = nil
}

func depth(_ n: Int) async -> Int {
    if n == 0 {
        await Task.yield()
        return 0
    }
    return await depth(n - 1) + 1
}

let box = Mailbox()
let consumer = Task { () -> Int in
    print("consumer waits")
    let v = await withCheckedContinuation { (c: CheckedContinuation<Int, Never>) in
        box.waiting = c
    }
    print("consumer got", v)
    return v * 2
}
print("main resumes it")
box.waiting!.resume(returning: 21)
print("result", await consumer.value)

let a = Task {
    for i in 0..<3 {
        print("a", i)
        await Task.yield()
    }
}
let b = Task {
    for i in 0..<3 {
        print("b", i)
        await Task.yield()
    }
}
await a.value
await b.value

let sleeper = Task { () -> String in
    try? await Task.sleep(nanoseconds: 2_000_000)
    return "slept"
}
let deep = Task { await depth(1000) }
print(await deep.value, await sleeper.value)
