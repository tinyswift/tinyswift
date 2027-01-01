// Foundation's threads, locks, run loops and operation queues (`THREADS` in
// stdlib.rs), on top of `dispatch.swift`: threads are tasks that take turns.
class Thread {
    let _block: () -> Void
    var _task: __Coroutine? = nil
    var _started = false
    var name: String? = nil
    var isFinished = false
    var isCancelled = false
    var stackSize = 0
    var qualityOfService = QualityOfService.default
    init(block: @escaping () -> Void) {
        _block = block
    }
    var isExecuting: Bool {
        return _started && !isFinished
    }
    func start() {
        precondition(!_started, "attempt to start the thread again")
        _started = true
        _ = __tsStartTask({
            self._task = __tsCurrentTask()
            __tsCoYield()
            self._block()
            self.isFinished = true
        })
    }
    func cancel() {
        isCancelled = true
    }
    static var isMainThread: Bool {
        return DispatchQueue.main._isCurrent
    }
    static func detachNewThread(_ block: @escaping () -> Void) {
        Thread(block: block).start()
    }
    static func sleep(forTimeInterval seconds: TimeInterval) {
        __tsDispatchSleep(__tsNanoseconds(seconds))
    }
    static func sleep(until date: Date) {
        sleep(forTimeInterval: date.timeIntervalSinceNow)
    }
}
enum QualityOfService: Sendable {
    case userInteractive
    case userInitiated
    case utility
    case background
    case `default`
}
@discardableResult
func sleep(_ seconds: UInt32) -> UInt32 {
    __tsDispatchSleep(Int(seconds) * 1_000_000_000)
    return 0
}
@discardableResult
func usleep(_ microseconds: UInt32) -> Int32 {
    __tsDispatchSleep(Int(microseconds) * 1_000)
    return 0
}
protocol NSLocking {
    func lock()
    func unlock()
}
extension NSLocking {
    func withLock<R>(_ body: () throws -> R) rethrows -> R {
        lock()
        defer {
            unlock()
        }
        return try body()
    }
}
extension NSLock: NSLocking {}
class NSRecursiveLock: NSLocking, @unchecked Sendable {
    var _depth = 0
    var _owner: __Coroutine? = nil
    var name: String? = nil
    init() {}
    func _isFree(_ me: __Coroutine?) -> Bool {
        return _depth == 0 || _owner === me
    }
    func lock() {
        let me = __tsCurrentTask()
        _ = __tsDispatchWait(self, { self._isFree(me) })
        _owner = me
        _depth += 1
    }
    func `try`() -> Bool {
        let me = __tsCurrentTask()
        if !_isFree(me) {
            return false
        }
        _owner = me
        _depth += 1
        return true
    }
    func unlock() {
        precondition(_depth > 0, "the lock is not held")
        _depth -= 1
        if _depth == 0 {
            _owner = nil
            __tsCoWake(self)
        }
    }
}
class NSCondition: NSLocking, @unchecked Sendable {
    let _lock = NSLock()
    let _signals = DispatchSemaphore(value: 0)
    var _waiting = 0
    var name: String? = nil
    init() {}
    func lock() {
        _lock.lock()
    }
    func unlock() {
        _lock.unlock()
    }
    func wait() {
        _waiting += 1
        _lock.unlock()
        _signals.wait()
        _lock.lock()
    }
    func wait(until limit: Date) -> Bool {
        _waiting += 1
        _lock.unlock()
        let ok = _signals.wait(timeout: DispatchTime.now()._later(__tsNanoseconds(limit.timeIntervalSinceNow))) == .success
        if !ok {
            _waiting -= 1
        }
        _lock.lock()
        return ok
    }
    func signal() {
        if _waiting > 0 {
            _waiting -= 1
            _signals.signal()
        }
    }
    func broadcast() {
        while _waiting > 0 {
            signal()
        }
    }
}
class RunLoop {
    static let main = RunLoop()
    static var current: RunLoop {
        return main
    }
    init() {}
    func run() {
        dispatchMain()
    }
    func run(until limit: Date) {
        __tsSpin(__tsNanoseconds(limit.timeIntervalSinceNow))
    }
}
class Operation: @unchecked Sendable {
    let _ended = DispatchGroup()
    var _before: [Operation] = []
    var completionBlock: (() -> Void)? = nil
    var name: String? = nil
    var isCancelled = false
    var isFinished = false
    var isExecuting = false
    init() {
        _ended.enter()
    }
    func main() {}
    func start() {
        for o in _before {
            o.waitUntilFinished()
        }
        isExecuting = true
        if !isCancelled {
            main()
        }
        isExecuting = false
        isFinished = true
        _ended.leave()
        completionBlock?()
    }
    func cancel() {
        isCancelled = true
    }
    func addDependency(_ other: Operation) {
        _before.append(other)
    }
    var dependencies: [Operation] {
        return _before
    }
    func waitUntilFinished() {
        _ended.wait()
    }
}
class BlockOperation: Operation, @unchecked Sendable {
    var _blocks: [() -> Void]
    init(block: @escaping () -> Void) {
        _blocks = [block]
        super.init()
    }
    func addExecutionBlock(_ block: @escaping () -> Void) {
        _blocks.append(block)
    }
    override func main() {
        for b in _blocks {
            b()
        }
    }
}
class OperationQueue: @unchecked Sendable {
    static let defaultMaxConcurrentOperationCount = -1
    static let main = OperationQueue()
    let _all = DispatchGroup()
    var _waiting: [Operation] = []
    var _running = 0
    var maxConcurrentOperationCount = -1
    var name: String? = nil
    var qualityOfService = QualityOfService.default
    init() {}
    func addOperation(_ operation: Operation) {
        _all.enter()
        _waiting.append(operation)
        _start()
    }
    func addOperation(_ block: @escaping () -> Void) {
        addOperation(BlockOperation(block: block))
    }
    func addOperations(_ operations: [Operation], waitUntilFinished wait: Bool) {
        for o in operations {
            addOperation(o)
        }
        if wait {
            for o in operations {
                o.waitUntilFinished()
            }
        }
    }
    func _start() {
        while maxConcurrentOperationCount < 0 || _running < maxConcurrentOperationCount {
            // The first that waits for no other.
            let ready = _waiting.firstIndex(where: { $0._before.allSatisfy({ $0.isFinished }) })
            guard let k = ready ?? (_running == 0 && !_waiting.isEmpty ? 0 : nil) else {
                return
            }
            let operation = _waiting.remove(at: k)
            _running += 1
            _ = __tsStartTask({
                __tsCoYield()
                operation.start()
                self._running -= 1
                self._start()
                self._all.leave()
            })
        }
    }
    func waitUntilAllOperationsAreFinished() {
        _all.wait()
    }
    func cancelAllOperations() {
        for o in _waiting {
            o.cancel()
        }
    }
}
