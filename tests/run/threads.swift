// Threads, conditions, recursive locks and operation queues.
import Foundation
let c = NSCondition(); var ready = false
Thread.detachNewThread { c.lock(); ready = true; c.signal(); c.unlock() }
c.lock(); while !ready { c.wait() }; c.unlock(); print("ready")
let r = NSRecursiveLock(); r.lock(); r.lock(); r.unlock(); r.unlock(); print(r.try())
let l = NSLock(); print(l.try(), l.try()); l.unlock(); print(l.lock(before: Date().addingTimeInterval(0.01)), l.lock(before: Date().addingTimeInterval(0.01)))
final class Op: Operation { override func main() { print("op", isCancelled) } }
let a = Op(), b = BlockOperation { print("b") }; b.addDependency(a)
let oq = OperationQueue(); oq.addOperations([b, a], waitUntilFinished: true)
usleep(1000); print(b.isFinished)
RunLoop.main.run(until: Date().addingTimeInterval(0.01)); print("done")
var arr = [Int](repeating: 0, count: 4)
arr.withUnsafeMutableBufferPointer { p in let q = p; DispatchQueue.concurrentPerform(iterations: 4) { q[$0] = $0 * $0 } }
print(arr)
