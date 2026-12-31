// Queues, groups, semaphores, threads and locks.
import Foundation

// Order on a serial queue, results from `sync`.
let q = DispatchQueue(label: "work")
var log: [String] = []
q.async { log.append("one") }
q.async { log.append("two") }
let n = q.sync { log.count }
print(n, log)

let g = DispatchGroup()
var total = 0
for i in 1...10 {
    DispatchQueue.global().async(group: g) {
        q.sync { total += i }
    }
}
g.wait()
print(total)

g.enter()
DispatchQueue.global(qos: .background).asyncAfter(deadline: .now() + 0.05) {
    print("later")
    g.leave()
}
print(g.wait(timeout: .now() + .milliseconds(1)) == .timedOut)
print(g.wait(timeout: .now() + 5) == .success)

let s = DispatchSemaphore(value: 0)
g.notify(queue: q) {
    print("notified on", q.label)
    s.signal()
}
s.wait()

// Readers and writers.
final class Store {
    private let queue = DispatchQueue(label: "store", attributes: .concurrent)
    private var values: [String: Int] = [:]
    subscript(key: String) -> Int? {
        get { queue.sync { values[key] } }
        set { queue.async(flags: .barrier) { self.values[key] = newValue } }
    }
}
let store = Store()
store["a"] = 1
store["b"] = 2
print(store["a"]!, store["b"]!, store["c"] == nil)

let lock = NSLock()
var count = 0
let threads = (0..<4).map { _ in
    Thread {
        for _ in 0..<100 {
            lock.lock()
            count += 1
            lock.unlock()
        }
        s.signal()
    }
}
for t in threads { t.start() }
for _ in threads { s.wait() }
print(count, lock.withLock { count * 2 })

let item = DispatchWorkItem { print("item") }
q.async(execute: item)
item.wait()
let cancelled = DispatchWorkItem { print("never") }
cancelled.cancel()
q.sync(execute: cancelled)
print(cancelled.isCancelled, Thread.isMainThread)

DispatchQueue.concurrentPerform(iterations: 3) { i in
    lock.withLock { count += i }
}
print(count)

let operations = OperationQueue()
operations.maxConcurrentOperationCount = 1
for i in 0..<3 { operations.addOperation { print("operation", i) } }
operations.waitUntilAllOperationsAreFinished()
struct Oops: Error {}
do { try q.sync { throw Oops() } } catch { print(error) }

// The main queue's jobs do not run while the program waits here.
DispatchQueue.main.async { print("main") }
Thread.sleep(forTimeInterval: 0.005)
q.sync {}
print("end")
