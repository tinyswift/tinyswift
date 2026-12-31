// Queues next to tasks: continuations that a job resumes, and what starts
// when.
import Dispatch

let queue = DispatchQueue(label: "jobs")
func answer(_ n: Int) async -> Int {
    return await withCheckedContinuation { c in
        queue.async { c.resume(returning: n * 2) }
    }
}
print(await answer(21))

let sum = await withTaskGroup(of: Int.self) { group in
    for i in 1...5 {
        group.addTask { await answer(i) }
    }
    var sum = 0
    for await n in group {
        sum += n
    }
    return sum
}
print(sum)

// The main queue's jobs run while the program waits for a task.
let done = await withCheckedContinuation { (c: CheckedContinuation<String, Never>) in
    DispatchQueue.main.async { c.resume(returning: "main") }
}
print(done)

// `sync` gives what its closure does, and errors pass through it.
enum Failure: Error { case broken }
func half(_ n: Int) throws -> Int {
    try queue.sync {
        if n % 2 != 0 { throw Failure.broken }
        return n / 2
    }
}
print(try half(8), (try? half(7)) as Any)

// A target queue, a priority, and work that is told to stop.
let other = DispatchQueue(label: "other", qos: .userInitiated, attributes: [.concurrent], target: queue)
let group = DispatchGroup()
let work = DispatchWorkItem(qos: .utility) { print("work") }
other.async(group: group, execute: work)
group.wait()
work.notify(queue: queue) { print("after work") }
queue.sync {}

let start = DispatchTime.now()
let end = start + .milliseconds(5)
print(start < end, end.uptimeNanoseconds - start.uptimeNanoseconds)
print(DispatchTimeInterval.seconds(1) == .milliseconds(1000), queue.label, other.label)
let limit = DispatchSemaphore(value: 2)
for _ in 0..<2 {
    limit.wait()
}
print(limit.wait(timeout: .now()) == .timedOut, limit.wait(timeout: end) == .timedOut)
limit.signal()
limit.wait()
print("end")
