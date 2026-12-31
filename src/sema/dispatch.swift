// `import Dispatch`, and Foundation's threads and locks (`DISPATCH` in
// stdlib.rs). The jobs of queues are tasks that take turns on one thread:
// one runs until it waits, and the program's own code lets them run when it
// waits.
enum __Dispatching {
    // How many times the code outside any task waits for a job. Those of the
    // main queue do not run meanwhile.
    static var blocked = 0
    static var main = __MainGate()
    static var mainJobs = 0
}
final class __MainGate {
}
// Waits until `ready()`, which another job makes true by changing `object`,
// or the time `end`. Whether it is ready.
func __tsDispatchWait<O>(_ object: O, until end: DispatchTime = .distantFuture, _ ready: @escaping () -> Bool) -> Bool {
    if ready() {
        return true
    }
    let outside = __tsCurrentTask() == nil
    if outside {
        __Dispatching.blocked += 1
    }
    defer {
        if outside {
            __Dispatching.blocked -= 1
            __tsCoWake(__Dispatching.main)
        }
    }
    if end == .distantFuture {
        __tsWaitUntil(object, ready)
        return true
    }
    let left = end._left
    if left <= 0 {
        __tsCoYield()
        return ready()
    }
    let timer = __tsStartTask({
        try? __tsRest(left)
        __tsCoWake(object)
    })
    __tsWaitUntil(object, { ready() || end._left <= 0 })
    // The timer ends now, not when its time is up.
    timer.__cancel()
    __tsCoYield()
    return ready()
}
func __tsDispatchSleep(_ nanoseconds: Int) {
    let outside = __tsCurrentTask() == nil
    if outside {
        __Dispatching.blocked += 1
    }
    __tsSpin(nanoseconds)
    if outside {
        __Dispatching.blocked -= 1
        __tsCoWake(__Dispatching.main)
    }
}
struct DispatchQoS: Equatable, Sendable {
    enum QoSClass: Sendable {
        case background
        case utility
        case `default`
        case userInitiated
        case userInteractive
        case unspecified
    }
    let qosClass: DispatchQoS.QoSClass
    let relativePriority: Int
    init(qosClass: DispatchQoS.QoSClass, relativePriority: Int) {
        self.qosClass = qosClass
        self.relativePriority = relativePriority
    }
    static let background = DispatchQoS(qosClass: .background, relativePriority: 0)
    static let utility = DispatchQoS(qosClass: .utility, relativePriority: 0)
    static let `default` = DispatchQoS(qosClass: .default, relativePriority: 0)
    static let userInitiated = DispatchQoS(qosClass: .userInitiated, relativePriority: 0)
    static let userInteractive = DispatchQoS(qosClass: .userInteractive, relativePriority: 0)
    static let unspecified = DispatchQoS(qosClass: .unspecified, relativePriority: 0)
}
struct DispatchWorkItemFlags: OptionSet, Sendable {
    let rawValue: UInt
    init(rawValue: UInt) {
        self.rawValue = rawValue
    }
    static let barrier = DispatchWorkItemFlags(rawValue: 1)
    static let detached = DispatchWorkItemFlags(rawValue: 2)
    static let assignCurrentContext = DispatchWorkItemFlags(rawValue: 4)
    static let noQoS = DispatchWorkItemFlags(rawValue: 8)
    static let inheritQoS = DispatchWorkItemFlags(rawValue: 16)
    static let enforceQoS = DispatchWorkItemFlags(rawValue: 32)
}
enum DispatchTimeInterval: Equatable, Sendable {
    case seconds(Int)
    case milliseconds(Int)
    case microseconds(Int)
    case nanoseconds(Int)
    case never
    var _nanoseconds: Int {
        switch self {
        case .seconds(let n):
            return __tsClampedProduct(n, 1_000_000_000)
        case .milliseconds(let n):
            return __tsClampedProduct(n, 1_000_000)
        case .microseconds(let n):
            return __tsClampedProduct(n, 1_000)
        case .nanoseconds(let n):
            return n
        case .never:
            return Int.max
        }
    }
    static func == (a: DispatchTimeInterval, b: DispatchTimeInterval) -> Bool {
        return a._nanoseconds == b._nanoseconds
    }
}
func __tsClampedProduct(_ n: Int, _ m: Int) -> Int {
    return n > Int.max / m ? Int.max : n < Int.min / m ? Int.min : n * m
}
func __tsNanoseconds(_ seconds: Double) -> Int {
    let n = seconds * 1e9
    return n >= 9.2e18 ? Int.max : n <= -9.2e18 ? Int.min : Int(n)
}
// (The time that a clock which stops at the end of time shows.)
func __tsLater(_ time: UInt64, _ n: Int) -> UInt64 {
    if time == UInt64.max || n == Int.max {
        return UInt64.max
    }
    if n < 0 {
        let m = UInt64(n.magnitude)
        return time < m ? 0 : time - m
    }
    return time > UInt64.max - UInt64(n) ? UInt64.max : time + UInt64(n)
}
struct DispatchTime: Comparable, Sendable {
    let uptimeNanoseconds: UInt64
    init(uptimeNanoseconds: UInt64) {
        self.uptimeNanoseconds = uptimeNanoseconds
    }
    static let distantFuture = DispatchTime(uptimeNanoseconds: UInt64.max)
    static func now() -> DispatchTime {
        return DispatchTime(uptimeNanoseconds: UInt64(__tsMonotonicNanos()))
    }
    var _left: Int {
        let now = UInt64(__tsMonotonicNanos())
        return uptimeNanoseconds <= now ? 0 : Int(min(uptimeNanoseconds - now, UInt64(Int.max)))
    }
    func _later(_ n: Int) -> DispatchTime {
        return DispatchTime(uptimeNanoseconds: __tsLater(uptimeNanoseconds, n))
    }
    func distance(to other: DispatchTime) -> DispatchTimeInterval {
        let (a, b) = (uptimeNanoseconds, other.uptimeNanoseconds)
        return .nanoseconds(a > b ? -Int(min(a - b, UInt64(Int.max))) : Int(min(b - a, UInt64(Int.max))))
    }
    func advanced(by n: DispatchTimeInterval) -> DispatchTime {
        return _later(n._nanoseconds)
    }
    static func == (a: DispatchTime, b: DispatchTime) -> Bool {
        return a.uptimeNanoseconds == b.uptimeNanoseconds
    }
    static func < (a: DispatchTime, b: DispatchTime) -> Bool {
        return a.uptimeNanoseconds < b.uptimeNanoseconds
    }
    static func + (a: DispatchTime, n: DispatchTimeInterval) -> DispatchTime {
        return a._later(n._nanoseconds)
    }
    static func - (a: DispatchTime, n: DispatchTimeInterval) -> DispatchTime {
        return a._later(-max(n._nanoseconds, -Int.max))
    }
    static func + (a: DispatchTime, seconds: Double) -> DispatchTime {
        return a._later(__tsNanoseconds(seconds))
    }
    static func - (a: DispatchTime, seconds: Double) -> DispatchTime {
        return a._later(__tsNanoseconds(-seconds))
    }
}
struct DispatchWallTime: Comparable, Sendable {
    let _nanoseconds: UInt64
    static let distantFuture = DispatchWallTime(_nanoseconds: UInt64.max)
    static func now() -> DispatchWallTime {
        return DispatchWallTime(_nanoseconds: UInt64(__tsWallNanos()))
    }
    var _time: DispatchTime {
        let now = UInt64(__tsWallNanos())
        if self == .distantFuture {
            return .distantFuture
        }
        return DispatchTime.now()._later(_nanoseconds <= now ? 0 : Int(min(_nanoseconds - now, UInt64(Int.max))))
    }
    static func == (a: DispatchWallTime, b: DispatchWallTime) -> Bool {
        return a._nanoseconds == b._nanoseconds
    }
    static func < (a: DispatchWallTime, b: DispatchWallTime) -> Bool {
        return a._nanoseconds < b._nanoseconds
    }
    static func + (a: DispatchWallTime, n: DispatchTimeInterval) -> DispatchWallTime {
        return DispatchWallTime(_nanoseconds: __tsLater(a._nanoseconds, n._nanoseconds))
    }
    static func + (a: DispatchWallTime, seconds: Double) -> DispatchWallTime {
        return DispatchWallTime(_nanoseconds: __tsLater(a._nanoseconds, __tsNanoseconds(seconds)))
    }
}
enum DispatchTimeoutResult: Sendable {
    case success
    case timedOut
}
enum DispatchPredicate {
    case onQueue(DispatchQueue)
    case onQueueAsBarrier(DispatchQueue)
    case notOnQueue(DispatchQueue)
    var _holds: Bool {
        switch self {
        case .onQueue(let q):
            return q._isCurrent
        case .onQueueAsBarrier(let q):
            return q._isCurrent && q._exclusive
        case .notOnQueue(let q):
            return !q._isCurrent
        }
    }
}
func dispatchPrecondition(condition: @autoclosure () -> DispatchPredicate) {
    precondition(condition()._holds, "dispatchPrecondition failure")
}
final class DispatchSemaphore: @unchecked Sendable {
    var _value: Int
    init(value: Int) {
        precondition(value >= 0, "DispatchSemaphore: the value must not be negative")
        _value = value
    }
    func wait() {
        _ = wait(timeout: .distantFuture)
    }
    func wait(timeout: DispatchTime) -> DispatchTimeoutResult {
        if !__tsDispatchWait(self, until: timeout, { self._value > 0 }) {
            return .timedOut
        }
        _value -= 1
        return .success
    }
    func wait(wallTimeout: DispatchWallTime) -> DispatchTimeoutResult {
        return wait(timeout: wallTimeout._time)
    }
    @discardableResult
    func signal() -> Int {
        _value += 1
        __tsCoWake(self)
        return 0
    }
}
final class __DispatchNotice {
    let queue: DispatchQueue
    let work: () -> Void
    init(_ queue: DispatchQueue, _ work: @escaping () -> Void) {
        self.queue = queue
        self.work = work
    }
}
final class DispatchGroup: @unchecked Sendable {
    var _count = 0
    var _notices: [__DispatchNotice] = []
    init() {}
    func enter() {
        _count += 1
    }
    func leave() {
        precondition(_count > 0, "Unbalanced call to dispatch_group_leave()")
        _count -= 1
        if _count == 0 {
            let all = _notices
            _notices = []
            for n in all {
                n.queue._add(n.work, barrier: false)
            }
            __tsCoWake(self)
        }
    }
    func wait() {
        _ = wait(timeout: .distantFuture)
    }
    func wait(timeout: DispatchTime) -> DispatchTimeoutResult {
        return __tsDispatchWait(self, until: timeout, { self._count == 0 }) ? .success : .timedOut
    }
    func wait(wallTimeout: DispatchWallTime) -> DispatchTimeoutResult {
        return wait(timeout: wallTimeout._time)
    }
    func notify(
        qos: DispatchQoS = .unspecified, flags: DispatchWorkItemFlags = [], queue: DispatchQueue,
        execute work: @escaping () -> Void
    ) {
        if _count == 0 {
            queue._add(work, barrier: flags.contains(.barrier))
        } else {
            _notices.append(__DispatchNotice(queue, work))
        }
    }
    func notify(queue: DispatchQueue, work: DispatchWorkItem) {
        notify(queue: queue, execute: { work.perform() })
    }
}
final class DispatchWorkItem: @unchecked Sendable {
    let _block: () -> Void
    let _barrier: Bool
    let _ended = DispatchGroup()
    var _runs = 0
    var isCancelled = false
    init(qos: DispatchQoS = .unspecified, flags: DispatchWorkItemFlags = [], block: @escaping () -> Void) {
        _block = block
        _barrier = flags.contains(.barrier)
        _ended.enter()
    }
    func perform() {
        if !isCancelled {
            _block()
        }
        _runs += 1
        if _runs == 1 {
            _ended.leave()
        }
    }
    func cancel() {
        isCancelled = true
    }
    func wait() {
        _ended.wait()
    }
    func wait(timeout: DispatchTime) -> DispatchTimeoutResult {
        return _ended.wait(timeout: timeout)
    }
    func notify(
        qos: DispatchQoS = .unspecified, flags: DispatchWorkItemFlags = [], queue: DispatchQueue,
        execute work: @escaping () -> Void
    ) {
        _ended.notify(queue: queue, execute: work)
    }
    func notify(queue: DispatchQueue, execute work: DispatchWorkItem) {
        _ended.notify(queue: queue, work: work)
    }
}
final class __DispatchJob {
    let work: () -> Void
    let barrier: Bool
    init(_ work: @escaping () -> Void, _ barrier: Bool) {
        self.work = work
        self.barrier = barrier
    }
}
final class DispatchQueue: @unchecked Sendable, CustomStringConvertible {
    struct Attributes: OptionSet, Sendable {
        let rawValue: UInt64
        init(rawValue: UInt64) {
            self.rawValue = rawValue
        }
        static let concurrent = DispatchQueue.Attributes(rawValue: 2)
        static let initiallyInactive = DispatchQueue.Attributes(rawValue: 4)
    }
    enum AutoreleaseFrequency: Sendable {
        case inherit
        case workItem
        case never
    }
    enum GlobalQueuePriority: Sendable {
        case high
        case `default`
        case low
        case background
    }
    static let main = DispatchQueue(__label: "com.apple.main-thread", serial: true, main: true)
    static let _global = DispatchQueue(__label: "com.apple.root.default-qos", serial: false, main: false)
    let label: String
    let _serial: Bool
    let _isMain: Bool
    // Those that wait for their turn, the first at `_next`.
    var _jobs: [__DispatchJob?] = []
    var _next = 0
    var _running: [__Coroutine?] = []
    var _exclusive = false
    var _active = true
    init(__label: String, serial: Bool, main: Bool) {
        label = __label
        _serial = serial
        _isMain = main
    }
    init(
        label: String, qos: DispatchQoS = .unspecified, attributes: DispatchQueue.Attributes = [],
        autoreleaseFrequency: DispatchQueue.AutoreleaseFrequency = .inherit, target: DispatchQueue? = nil
    ) {
        self.label = label
        _serial = !attributes.contains(.concurrent)
        _isMain = false
        _active = !attributes.contains(.initiallyInactive)
    }
    static func global(qos: DispatchQoS.QoSClass = .default) -> DispatchQueue {
        return _global
    }
    var description: String {
        return "<DispatchQueue: \(label)>"
    }
    var _isCurrent: Bool {
        let task = __tsCurrentTask()
        if _isMain && task == nil {
            return true
        }
        return _running.contains { $0 === task }
    }
    func _add(_ work: @escaping () -> Void, barrier: Bool) {
        _jobs.append(__DispatchJob(work, barrier))
        _start()
    }
    // Whether a job can start now.
    func _hasRoom(_ barrier: Bool) -> Bool {
        return _active && !_exclusive && (_running.isEmpty || !(_serial || barrier))
    }
    // Starts the jobs whose turn it is.
    func _start() {
        while _next < _jobs.count, _hasRoom(_jobs[_next]!.barrier) {
            let job = _jobs[_next]!
            _jobs[_next] = nil
            _next += 1
            if _next == _jobs.count {
                _jobs.removeAll(keepingCapacity: true)
                _next = 0
            }
            _exclusive = _serial || job.barrier
            _ = __tsStartTask({
                self._running.append(__tsCurrentTask())
                __tsCoYield()
                if self._isMain {
                    __tsWaitUntil(__Dispatching.main, { __Dispatching.blocked == 0 })
                }
                job.work()
                self._end(__tsCurrentTask())
            })
        }
    }
    func _end(_ task: __Coroutine?) {
        if let k = _running.firstIndex(where: { $0 === task }) {
            _running.remove(at: k)
        }
        _exclusive = false
        _start()
        __tsCoWake(self)
    }
    func async(
        group: DispatchGroup? = nil, qos: DispatchQoS = .unspecified, flags: DispatchWorkItemFlags = [],
        execute work: @escaping () -> Void
    ) {
        guard let group = group else {
            _add(work, barrier: flags.contains(.barrier))
            return
        }
        group.enter()
        _add({
            work()
            group.leave()
            }, barrier: flags.contains(.barrier))
    }
    func async(execute work: DispatchWorkItem) {
        _add({ work.perform() }, barrier: work._barrier)
    }
    func async(group: DispatchGroup, execute work: DispatchWorkItem) {
        group.enter()
        _add({
            work.perform()
            group.leave()
            }, barrier: work._barrier)
    }
    func asyncAfter(
        deadline: DispatchTime, qos: DispatchQoS = .unspecified, flags: DispatchWorkItemFlags = [],
        execute work: @escaping () -> Void
    ) {
        _after(deadline, work, barrier: flags.contains(.barrier))
    }
    func asyncAfter(deadline: DispatchTime, execute work: DispatchWorkItem) {
        _after(deadline, { work.perform() }, barrier: work._barrier)
    }
    func asyncAfter(
        wallDeadline: DispatchWallTime, qos: DispatchQoS = .unspecified, flags: DispatchWorkItemFlags = [],
        execute work: @escaping () -> Void
    ) {
        _after(wallDeadline._time, work, barrier: flags.contains(.barrier))
    }
    func _after(_ time: DispatchTime, _ work: @escaping () -> Void, barrier: Bool) {
        _ = __tsStartTask({
            __tsSpin(time._left)
            self._add(work, barrier: barrier)
        })
    }
    func sync<T>(execute work: () throws -> T) rethrows -> T {
        return try sync(flags: [], execute: work)
    }
    func sync<T>(flags: DispatchWorkItemFlags, execute work: () throws -> T) rethrows -> T {
        let barrier = flags.contains(.barrier)
        precondition(
            !(_isCurrent && (_serial || barrier)), "dispatch_sync called on queue already owned by current thread")
        let me = __tsCurrentTask()
        if _next < _jobs.count || !_hasRoom(barrier) || _isMain {
            // Takes the place of a job that waits for this one's end.
            let turn = DispatchSemaphore(value: 0)
            let end = DispatchSemaphore(value: 0)
            _add({
                turn.signal()
                end.wait()
                }, barrier: barrier)
            turn.wait()
            defer {
                end.signal()
            }
            return try work()
        }
        _exclusive = _serial || barrier
        _running.append(me)
        defer {
            _end(me)
        }
        return try work()
    }
    func sync(execute work: DispatchWorkItem) {
        sync(flags: work._barrier ? .barrier : [], execute: { work.perform() })
    }
    func activate() {
        _active = true
        _start()
    }
    func suspend() {
        _active = false
    }
    func resume() {
        activate()
    }
    static func concurrentPerform(iterations: Int, execute work: (Int) -> Void) {
        for i in 0..<max(0, iterations) {
            work(i)
        }
    }
}
// The main queue's jobs run until the program ends.
func dispatchMain() -> Never {
    while true {
        __tsSpin(3_600_000_000_000)
    }
}
