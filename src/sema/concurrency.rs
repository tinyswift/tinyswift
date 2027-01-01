//! `async`/`await`, `Task` and actors.
//!
//! Each task (`Task { ... }`, a group's child task) is a coroutine that
//! stays on one thread (see `crate::coro`): it runs until it waits for something (a
//! task's value, a continuation, a group's next result, a stream element,
//! a socket, `Task.yield`) and then lets the other tasks run. A waiting task
//! is parked on the object that will change (`__tsWaitUntil`), and whoever
//! changes it, with the object locked, wakes it. A child task (of a group or `async let`) may
//! run on any thread if it shares nothing with others (`super::parallel`);
//! all other tasks run on the thread that started them. An `async`
//! call runs before the caller continues. In the interpreter and Wasm,
//! which can't switch stacks, tasks suspend by returning (`crate::ir::suspend`).
//!
//! `@MainActor` needs no `await`; a task that uses code marked with it
//! stays on the main thread. `nonisolated` actor members are used without
//! `await` and may not touch the actor's mutable state; `sending` is
//! accepted without region checks. What the type checker enforces is Swift's: async calls
//! and actor-isolated accesses from outside the actor are marked with
//! `await` and only made where concurrency is supported (async functions,
//! task bodies and top-level code), and an actor's mutable state is only
//! changed by its own methods.
//!
//! `async let x = f()` starts a task too; `x` is an object that holds its
//! result, and each use of `x` waits for it (`async_let`).
//!
//! Task groups are library classes: `addTask` starts the child task and
//! keeps its result, and `next()` hands the results out in the order the
//! tasks finish.
//! `withTaskGroup(of: T.self) { group in ... }` becomes a call of a generic
//! library function whose closure parameter has type `TaskGroup<T>`.

use super::*;

/// Before the name of an `async let` constant: its task, not its value.
pub(super) const TASK_OF: &str = "$task of ";

/// `Task` as a generic struct, the function `Task { ... }` becomes,
/// `Never` (for `Task<T, Never>`), task groups and the async sequence
/// protocols. Library code may call async functions without `await`.
/// The methods of `AsyncSequence` (`async_sequences.swift`).
pub(super) const PIPE_METHODS: [&str; 13] = [
    "map",
    "compactMap",
    "flatMap",
    "filter",
    "prefix",
    "dropFirst",
    "drop",
    "first",
    "contains",
    "allSatisfy",
    "reduce",
    "min",
    "max",
];

/// The names that give or make asynchronous sequences.
pub const ASYNC_SEQUENCES: [&str; 6] = [
    "AsyncStream",
    "AsyncThrowingStream",
    "AsyncSequence",
    "AsyncIteratorProtocol",
    "withTaskGroup",
    "withThrowingTaskGroup",
];

pub(super) const TASK_LOCALS: &str = include_str!("task_locals.swift");
pub(super) const PIPES: &str = include_str!("async_sequences.swift");

pub(super) const PRELUDE: &str = "\
enum Never: Error, Hashable {}
// Each task runs on its own stack (see `crate::coro`), started at once
// and running until it finishes or waits; waiting lets the other tasks
// run. A coroutine object keeps itself alive until its body returns.
final class __Coroutine {
    var __body: (() -> Void)?
    var __done = false
    var __self: __Coroutine? = nil
    var __cancelled = false
    var __children: __Children? = nil
    var __handlers: [__CancelHandler] = []
    var __locals: __TaskLocals? = nil
    init(_ body: @escaping () -> Void) {
        __body = body
    }
    func __isDone() -> Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __done
    }
    func __isCancelled() -> Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __cancelled
    }
    // Tells the task and its child tasks, and wakes it if it sleeps.
    func __cancel() {
        __tsCoLock(self)
        if __cancelled || __done {
            __tsCoUnlock(self)
            return
        }
        __cancelled = true
        let children = __children
        let handlers = __handlers
        __handlers = []
        __tsCoWake(self)
        __tsCoUnlock(self)
        for h in handlers.reversed() {
            h.__run()
        }
        children?.__cancel()
    }
    // `co`, which hasn't started, is a child task of this one, which runs.
    func __adopt(_ co: __Coroutine) {
        __tsCoLock(self)
        let children = __children ?? __Children(__cancelled)
        __children = children
        __tsCoUnlock(self)
        children.__add(co)
    }
    // Whether `h` waits to be run. (Not when the task is cancelled already.)
    func __watch(_ h: __CancelHandler) -> Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        if !__cancelled {
            __handlers.append(h)
        }
        return !__cancelled
    }
    func __unwatch() {
        __tsCoLock(self)
        if !__handlers.isEmpty {
            __handlers.removeLast()
        }
        __tsCoUnlock(self)
    }
}
final class __CancelHandler {
    let __run: () -> Void
    init(_ run: @escaping () -> Void) {
        __run = run
    }
}
// The child tasks of a task or of a group. Only one task adds to them, but
// any may cancel them. (Never two locks at once: they may be the same.)
final class __Children {
    var __tasks: [__Coroutine] = []
    var __room = 16
    var __cancelled: Bool
    init(_ cancelled: Bool) {
        __cancelled = cancelled
    }
    func __isCancelled() -> Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __cancelled
    }
    func __add(_ co: __Coroutine) {
        __tsCoLock(self)
        var old: [__Coroutine] = []
        if __tasks.count >= __room {
            old = __tasks
            __tasks = []
        }
        __tsCoUnlock(self)
        if !old.isEmpty {
            // Those that have finished go.
            old = old.filter { !$0.__isDone() }
            __room = max(16, 2 * old.count)
        }
        __tsCoLock(self)
        let late = __cancelled
        if !late {
            __tasks += old
            __tasks.append(co)
        }
        __tsCoUnlock(self)
        if late {
            co.__cancelled = true
            for c in old {
                c.__cancel()
            }
        }
    }
    func __cancel() {
        __tsCoLock(self)
        __cancelled = true
        let tasks = __tasks
        __tasks = []
        __tsCoUnlock(self)
        for t in tasks {
            t.__cancel()
        }
    }
}
// The values that `withValue` gave to task-local variables (see
// `task_locals.swift`), the latest first. New tasks start with those of the
// task that starts them.
final class __TaskLocals {
    let __key: Int
    let __before: __TaskLocals?
    let __give: () -> Void
    init(_ key: Int, _ before: __TaskLocals?, _ give: @escaping () -> Void) {
        __key = key
        __give = give
        __before = before
    }
}
enum __TopLocals {
    // Those outside any task.
    static var __values: __TaskLocals? = nil
    static var __keys = 0
}
func __tsLocals() -> __TaskLocals? {
    if let task = __tsCurrentTask() {
        return task.__locals
    }
    return __TopLocals.__values
}
func __tsSetLocals(_ locals: __TaskLocals?) {
    if let task = __tsCurrentTask() {
        task.__locals = locals
    } else {
        __TopLocals.__values = locals
    }
}
// Detached tasks start with none.
func __tsWithoutLocals<T>(_ start: () -> T) -> T {
    let locals = __tsLocals()
    __tsSetLocals(nil)
    defer {
        __tsSetLocals(locals)
    }
    return start()
}
struct CancellationError: Error {
    init() {}
}
// The task that runs, or nil at the top level of the program.
func __tsCurrentTask() -> __Coroutine? {
    return __tsCoCurrent() == 0 ? nil : __tsCoSelf()
}
// A finished task lets go of what its operation captured, and of its own
// reference to the result, before it wakes the tasks that wait for it: they
// may be on other threads, and the objects end when they expect.
func __tsCoEntry(_ co: __Coroutine) {
    __tsCoRun(co)
    __tsCoLock(co)
    co.__done = true
    __tsCoWake(co)
    __tsCoUnlock(co)
    co.__children = nil
    // Perhaps the last reference, so it goes after `co.__self` is cleared.
    let last = co.__self
    co.__self = nil
    __tsCoEnd(last)
}
func __tsCoEnd(_ co: __Coroutine?) {}
func __tsCoRun(_ co: __Coroutine) {
    let body = co.__body!
    co.__body = nil
    body()
}
// With `parallel`, any thread may run the task (see `parallel.rs`).
func __tsStartTask(_ body: @escaping () -> Void, parallel: Bool = false) -> __Coroutine {
    let co = __Coroutine(body)
    co.__self = co
    co.__locals = __tsLocals()
    __tsCoSpawn(co, parallel)
    return co
}
// A child of the running task, and of `group`.
func __tsStartChild(_ body: @escaping () -> Void, parallel: Bool, group: __Children?) -> __Coroutine {
    let co = __Coroutine(body)
    co.__self = co
    co.__locals = __tsLocals()
    __tsCurrentTask()?.__adopt(co)
    group?.__add(co)
    __tsCoSpawn(co, parallel)
    return co
}
// Waits, letting the other tasks run, until `ready()`, which another task
// makes true by changing `object`. Returns with `object` locked. Outside
// any task, with no task left to run, nothing can make it ready.
func __tsLockWhen<O>(_ object: O, _ ready: () -> Bool) {
    __tsCoLock(object)
    while !ready() {
        if __tsCoPark(object) == 0 {
            fatalError(\"all tasks are waiting (deadlock): nothing can resume the awaited continuation or task\")
        }
    }
}
func __tsWaitUntil<O>(_ object: O, _ ready: () -> Bool) {
    __tsLockWhen(object, ready)
    __tsCoUnlock(object)
}
final class __TaskBox<T> {
    var __operation: (() -> T)?
    var __result: T? = nil
    var __done = false
    init(_ operation: @escaping () -> T) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        __result = operation()
    }
    func __finish() {
        __tsCoLock(self)
        __done = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
}
struct Task<Success: Sendable> {
    let __box: __TaskBox<Success>
    let __co: __Coroutine
    var isCancelled: Bool {
        return __co.__isCancelled()
    }
    func cancel() {
        __co.__cancel()
    }
    func __value() async -> Success {
        let box = __box
        __tsWaitUntil(box, { box.__done })
        return box.__result!
    }
    func __outcome() async -> Result<Success, Never> {
        return .success(__value())
    }
}
func __tsTask<Success>(_ operation: @escaping () -> Success, parallel: Bool = false) -> Task<Success> {
    let box = __TaskBox<Success>(operation)
    let co = __tsStartTask({
        box.__run()
        box.__finish()
    }, parallel: parallel)
    return Task<Success>(__box: box, __co: co)
}
struct __VoidTask {
    let __co: __Coroutine
    var isCancelled: Bool {
        return __co.__isCancelled()
    }
    func cancel() {
        __co.__cancel()
    }
    func __value() async {
        let co = __co
        __tsWaitUntil(co, { co.__done })
    }
    func __outcome() async -> Result<(), Never> {
        __value()
        return .success(())
    }
}
func __tsVoidTask(_ operation: @escaping () -> Void, parallel: Bool = false) -> __VoidTask {
    return __VoidTask(__co: __tsStartTask(operation, parallel: parallel))
}
func __tsTaskIsCancelled() -> Bool {
    return __tsCurrentTask()?.__isCancelled() ?? false
}
func __tsTaskCheckCancellation() throws {
    if __tsTaskIsCancelled() {
        throw CancellationError()
    }
}
func withTaskCancellationHandler<T>(operation: () async throws -> T, onCancel handler: @escaping () -> Void) async rethrows -> T {
    guard let task = __tsCurrentTask() else {
        return try await operation()
    }
    if !task.__watch(__CancelHandler(handler)) {
        handler()
    }
    defer {
        task.__unwatch()
    }
    return try await operation()
}
func __tsTaskYield() async {
    __tsCoYield()
}
// Sleeping lets the other tasks run until the time has passed.
func __tsTaskSleep(nanoseconds duration: UInt64) async throws {
    try __tsRest(duration > 9_223_372_036_854_775_807 ? Int.max : Int(duration))
}
func __tsTaskSleepFor(_ duration: Duration) async throws {
    try __tsRest(duration._nanoseconds)
}
func __tsTaskSleepUntil(until deadline: ContinuousClock.Instant, tolerance: Duration? = nil, clock: ContinuousClock) async throws {
    try __tsRest(clock.now.duration(to: deadline)._nanoseconds)
}
func __tsTaskSuspendUntil(until deadline: SuspendingClock.Instant, tolerance: Duration? = nil, clock: SuspendingClock) async throws {
    try __tsRest(clock.now.duration(to: deadline)._nanoseconds)
}
func __tsMainActorRun<T>(body: () throws -> T) async rethrows -> T {
    return try body()
}
func __tsMainActorAssume<T>(_ operation: () throws -> T) rethrows -> T {
    return try operation()
}
extension ContinuousClock {
    func sleep(for duration: Duration, tolerance: Duration? = nil) async throws {
        try __tsRest(duration._nanoseconds)
    }
    func sleep(until deadline: ContinuousClock.Instant, tolerance: Duration? = nil) async throws {
        try __tsRest(now.duration(to: deadline)._nanoseconds)
    }
}
extension SuspendingClock {
    func sleep(for duration: Duration, tolerance: Duration? = nil) async throws {
        try __tsRest(duration._nanoseconds)
    }
    func sleep(until deadline: SuspendingClock.Instant, tolerance: Duration? = nil) async throws {
        try __tsRest(now.duration(to: deadline)._nanoseconds)
    }
}
// Tasks of all priorities take turns.
struct TaskPriority: RawRepresentable, Hashable, Comparable, CustomStringConvertible {
    var rawValue: UInt8
    init(rawValue: UInt8) {
        self.rawValue = rawValue
    }
    static let high = TaskPriority(rawValue: 0x19)
    static let userInitiated = TaskPriority(rawValue: 0x19)
    static let medium = TaskPriority(rawValue: 0x15)
    static let low = TaskPriority(rawValue: 0x11)
    static let utility = TaskPriority(rawValue: 0x11)
    static let background = TaskPriority(rawValue: 0x09)
    static func < (a: TaskPriority, b: TaskPriority) -> Bool {
        return a.rawValue < b.rawValue
    }
    var description: String {
        switch rawValue {
        case 0x19:
            return \"TaskPriority.high\"
        case 0x15:
            return \"TaskPriority.medium\"
        case 0x11:
            return \"TaskPriority.low\"
        case 0x09:
            return \"TaskPriority.background\"
        default:
            return \"TaskPriority(rawValue: \\(rawValue))\"
        }
    }
}
func __tsTaskPriority() -> TaskPriority {
    return .medium
}
func __tsRest(_ nanoseconds: Int) throws {
    guard let task = __tsCurrentTask(), nanoseconds > 0 else {
        __tsSpin(nanoseconds)
        return try __tsTaskCheckCancellation()
    }
    let start = __tsMonotonicNanos()
    var left = nanoseconds
    __tsCoLock(task)
    while left > 0 && !task.__cancelled {
        if __tsCoParkFor(task, left) == 0 {
            // (No other task can run meanwhile.)
            __tsSpin(left)
        }
        left = nanoseconds - (__tsMonotonicNanos() - start)
    }
    let cancelled = task.__cancelled
    __tsCoUnlock(task)
    if cancelled {
        throw CancellationError()
    }
}
func __tsSpin(_ nanoseconds: Int) {
    if __tsCoSleep(nanoseconds) != 0 {
        return
    }
    let clock = ContinuousClock()
    let end = clock.now.advanced(by: .nanoseconds(nanoseconds))
    while clock.now < end {}
}
final class __OutcomeBox<T> {
    var __operation: (() throws -> T)?
    var __outcome: __TaskOutcome<T>? = nil
    var __done = false
    init(_ operation: @escaping () throws -> T) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        do {
            __outcome = .value(try operation())
        } catch {
            __outcome = .failure(error)
        }
    }
    func __finish() {
        __tsCoLock(self)
        __done = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
}
struct __ThrowingTask<Success: Sendable> {
    let __box: __OutcomeBox<Success>
    let __co: __Coroutine
    var isCancelled: Bool {
        return __co.__isCancelled()
    }
    func cancel() {
        __co.__cancel()
    }
    func __value() async throws -> Success {
        let box = __box
        __tsWaitUntil(box, { box.__done })
        switch box.__outcome! {
        case .value(let v):
            return v
        case .failure(let e):
            throw e
        }
    }
    func __outcome() async -> Result<Success, any Error> {
        let box = __box
        __tsWaitUntil(box, { box.__done })
        switch box.__outcome! {
        case .value(let v):
            return .success(v)
        case .failure(let e):
            return .failure(e)
        }
    }
}
final class __ErrorBox {
    var __errors: [any Error] = []
    init() {}
}
struct __ThrowingVoidTask {
    let __co: __Coroutine
    let __box: __ErrorBox
    var isCancelled: Bool {
        return __co.__isCancelled()
    }
    func cancel() {
        __co.__cancel()
    }
    func __value() async throws {
        let co = __co
        __tsWaitUntil(co, { co.__done })
        if !__box.__errors.isEmpty {
            throw __box.__errors[0]
        }
    }
    func __outcome() async -> Result<(), any Error> {
        let co = __co
        __tsWaitUntil(co, { co.__done })
        if !__box.__errors.isEmpty {
            return .failure(__box.__errors[0])
        }
        return .success(())
    }
}
func __tsThrowingVoidTask(_ operation: @escaping () throws -> Void, parallel: Bool = false) -> __ThrowingVoidTask {
    let box = __ErrorBox()
    let co = __tsStartTask({
        do {
            try operation()
        } catch {
            box.__errors.append(error)
        }
    }, parallel: parallel)
    return __ThrowingVoidTask(__co: co, __box: box)
}
func __tsThrowingTask<Success>(_ operation: @escaping () throws -> Success, parallel: Bool = false) -> __ThrowingTask<Success> {
    let box = __OutcomeBox<Success>(operation)
    let co = __tsStartTask({
        box.__run()
        box.__finish()
    }, parallel: parallel)
    return __ThrowingTask<Success>(__box: box, __co: co)
}
// `Task.detached { ... }`, which belongs to no actor.
func __tsDetachedTask<Success>(__parallel: Bool = false, _ operation: @escaping () -> Success) -> Task<Success> {
    return __tsWithoutLocals({ __tsTask(operation, parallel: __parallel) })
}
func __tsDetachedVoidTask(__parallel: Bool = false, _ operation: @escaping () -> Void) -> __VoidTask {
    return __tsWithoutLocals({ __tsVoidTask(operation, parallel: __parallel) })
}
func __tsDetachedThrowingTask<Success>(__parallel: Bool = false, _ operation: @escaping () throws -> Success) -> __ThrowingTask<Success> {
    return __tsWithoutLocals({ __tsThrowingTask(operation, parallel: __parallel) })
}
func __tsDetachedThrowingVoidTask(__parallel: Bool = false, _ operation: @escaping () throws -> Void) -> __ThrowingVoidTask {
    return __tsWithoutLocals({ __tsThrowingVoidTask(operation, parallel: __parallel) })
}
// Continuations: waiting for one lets the other tasks run.
final class __Continuation<T> {
    var __value: T?
    init() {}
    func resume(returning value: T) {
        __tsCoLock(self)
        if __value != nil {
            fatalError(\"SWIFT TASK CONTINUATION MISUSE: tried to resume its continuation more than once\")
        }
        __value = value
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func resume(with result: Result<T, Never>) {
        if case .success(let value) = result {
            resume(returning: value)
        }
    }
}
final class __VoidContinuation {
    var __resumed = false
    init() {}
    func resume() {
        __tsCoLock(self)
        if __resumed {
            fatalError(\"SWIFT TASK CONTINUATION MISUSE: tried to resume its continuation more than once\")
        }
        __resumed = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func resume(with result: Result<Void, Never>) {
        resume()
    }
}
final class __ThrowingContinuation<T> {
    var __value: T?
    var __error: (any Error)?
    init() {}
    func __check() {
        if __value != nil || __error != nil {
            fatalError(\"SWIFT TASK CONTINUATION MISUSE: tried to resume its continuation more than once\")
        }
    }
    func resume(returning value: T) {
        __tsCoLock(self)
        __check()
        __value = value
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func resume(throwing error: any Error) {
        __tsCoLock(self)
        __check()
        __error = error
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func resume(with result: Result<T, any Error>) {
        switch result {
        case .success(let value): resume(returning: value)
        case .failure(let error): resume(throwing: error)
        }
    }
    func resume<E: Error>(with result: Result<T, E>) {
        switch result {
        case .success(let value): resume(returning: value)
        case .failure(let error): resume(throwing: error)
        }
    }
}
final class __VoidThrowingContinuation {
    var __resumed = false
    var __error: (any Error)?
    init() {}
    func __check() {
        if __resumed {
            fatalError(\"SWIFT TASK CONTINUATION MISUSE: tried to resume its continuation more than once\")
        }
        __resumed = true
    }
    func resume() {
        __tsCoLock(self)
        __check()
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func resume(throwing error: any Error) {
        __tsCoLock(self)
        __check()
        __error = error
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func resume(with result: Result<Void, any Error>) {
        switch result {
        case .success: resume()
        case .failure(let error): resume(throwing: error)
        }
    }
    func resume<E: Error>(with result: Result<Void, E>) {
        switch result {
        case .success: resume()
        case .failure(let error): resume(throwing: error)
        }
    }
}
func __tsWithContinuation<T>(_ seed: T?, _ body: (__Continuation<T>) -> Void) async -> T {
    let c = __Continuation<T>()
    body(c)
    __tsWaitUntil(c, { c.__value != nil })
    return c.__value!
}
func __tsWithVoidContinuation(_ body: (__VoidContinuation) -> Void) async {
    let c = __VoidContinuation()
    body(c)
    __tsWaitUntil(c, { c.__resumed })
}
func __tsWithThrowingContinuation<T>(_ seed: T?, _ body: (__ThrowingContinuation<T>) -> Void) async throws -> T {
    let c = __ThrowingContinuation<T>()
    body(c)
    __tsWaitUntil(c, { c.__value != nil || c.__error != nil })
    if let error = c.__error {
        throw error
    }
    return c.__value!
}
func __tsWithVoidThrowingContinuation(_ body: (__VoidThrowingContinuation) -> Void) async throws {
    let c = __VoidThrowingContinuation()
    body(c)
    __tsWaitUntil(c, { c.__resumed })
    if let error = c.__error {
        throw error
    }
}
protocol AsyncIteratorProtocol {
    associatedtype Element
    mutating func next() async throws -> Element?
}
protocol AsyncSequence {
    associatedtype Element
    associatedtype AsyncIterator: AsyncIteratorProtocol
    func makeAsyncIterator() -> AsyncIterator
}
enum __AsyncStreamTermination {
    case finished
    case cancelled
}
enum __StreamBuffering {
    case unbounded
    case bufferingOldest(Int)
    case bufferingNewest(Int)
}
enum __StreamYield<Element> {
    case enqueued(remaining: Int)
    case dropped(Element)
    case terminated
}
final class __AsyncStreamContinuation<Element> {
    typealias YieldResult = __StreamYield<Element>
    typealias Termination = __AsyncStreamTermination
    typealias BufferingPolicy = __StreamBuffering
    var __items: [Element] = []
    // How many of them were taken, and how many of the others went to a
    // task that waited for them, so that they don't count as buffered.
    var __taken = 0
    var __promised = 0
    var __waiting = false
    var __limit = __StreamBuffering.unbounded
    var __finished = false
    var onTermination: ((__AsyncStreamTermination) -> Void)? = nil
    init() {}
    func yield(_ value: Element) -> __StreamYield<Element> {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        if __finished {
            return .terminated
        }
        let buffered = __items.count - __taken - __promised
        var room = Int.max
        var newest = false
        switch __limit {
        case .unbounded:
            break
        case .bufferingOldest(let n):
            room = n
        case .bufferingNewest(let n):
            room = n
            newest = true
        }
        if __waiting && buffered == 0 {
            __waiting = false
            __promised += 1
        } else if buffered < room {
            room = room == Int.max ? room : room - buffered - 1
        } else if newest && buffered > 0 {
            let old = __items.remove(at: __taken + __promised)
            __items.append(value)
            return .dropped(old)
        } else {
            return .dropped(value)
        }
        __items.append(value)
        __tsCoWake(self)
        return .enqueued(remaining: room)
    }
    func yield(with result: Result<Element, Never>) -> __StreamYield<Element> {
        switch result {
        case .success(let value):
            return yield(value)
        case .failure:
            finish()
            return .terminated
        }
    }
    // Whether a task that asks for an element gets an answer.
    func __ready() -> Bool {
        if __taken < __items.count || __finished {
            return true
        }
        __waiting = true
        return false
    }
    func __isReady() -> Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __taken < __items.count || __finished
    }
    // The next element of a stream that is ready.
    func __take() -> Element? {
        if __taken == __items.count {
            return nil
        }
        let value = __items[__taken]
        __taken += 1
        __promised = max(0, __promised - 1)
        if __taken == __items.count {
            __items = []
            __taken = 0
        } else if __taken >= 64 && 2 * __taken >= __items.count {
            __items.removeFirst(__taken)
            __taken = 0
        }
        return value
    }
    func __end(_ how: __AsyncStreamTermination) {
        __tsCoLock(self)
        let first = !__finished
        __finished = true
        __tsCoWake(self)
        __tsCoUnlock(self)
        if first, let f = onTermination {
            onTermination = nil
            f(how)
        }
    }
    func finish() {
        __end(.finished)
    }
    // The task that waits for the next element was cancelled.
    func __cancel() {
        __end(.cancelled)
    }
}
// A stream buffers what its producer yields; its consumer waits for the
// next element or the end.
final class AsyncStream<Element>: AsyncSequence, AsyncIteratorProtocol {
    typealias Continuation = __AsyncStreamContinuation<Element>
    typealias AsyncIterator = AsyncStream<Element>
    typealias Iterator = AsyncStream<Element>
    let __continuation = __AsyncStreamContinuation<Element>()
    var __unfold: (() async -> Element?)? = nil
    var __onCancel: (() -> Void)? = nil
    init(bufferingPolicy limit: __StreamBuffering = __StreamBuffering.unbounded, _ build: (__AsyncStreamContinuation<Element>) -> Void) {
        __continuation.__limit = limit
        build(__continuation)
    }
    init(__empty limit: __StreamBuffering) {
        __continuation.__limit = limit
    }
    init(unfolding produce: @escaping () async -> Element?, onCancel: (() -> Void)? = nil) {
        __unfold = produce
        __onCancel = onCancel
    }
    // An element that `unfolding` makes.
    func __unfolded(_ produce: () async -> Element?) async -> Element? {
        if __tsTaskIsCancelled() {
            __unfold = nil
            __continuation.__finished = true
            __onCancel?()
            __onCancel = nil
            return nil
        }
        let made = await produce()
        if made == nil {
            __unfold = nil
            __continuation.__finished = true
            __onCancel = nil
        }
        return made
    }
    func next() async -> Element? {
        let c = __continuation
        if let produce = __unfold {
            return await __unfolded(produce)
        }
        let task = c.__isReady() ? nil : __tsCurrentTask()
        if let task, !task.__watch(__CancelHandler({ c.__cancel() })) {
            c.__cancel()
        }
        defer {
            task?.__unwatch()
        }
        __tsLockWhen(c, { c.__ready() })
        defer {
            __tsCoUnlock(c)
        }
        if let value = c.__take() {
            return value
        }
        return nil
    }
    func makeAsyncIterator() -> AsyncStream<Element> {
        return self
    }
}
func __tsMakeStream<Element>(_ stream: AsyncStream<Element>) -> (stream: AsyncStream<Element>, continuation: __AsyncStreamContinuation<Element>) {
    return (stream: stream, continuation: stream.__continuation)
}
enum __AsyncThrowingStreamTermination {
    case finished((any Error)?)
    case cancelled
}
func __tsMakeThrowingStream<Element, Failure>(_ stream: AsyncThrowingStream<Element, Failure>) -> (stream: AsyncThrowingStream<Element, Failure>, continuation: __AsyncThrowingStreamContinuation<Element>) {
    return (stream: stream, continuation: stream.__continuation)
}
final class __AsyncThrowingStreamContinuation<Element> {
    typealias YieldResult = __StreamYield<Element>
    typealias Termination = __AsyncThrowingStreamTermination
    typealias BufferingPolicy = __StreamBuffering
    var __items: [Element] = []
    // How many of them were taken, and how many of the others went to a
    // task that waited for them, so that they don't count as buffered.
    var __taken = 0
    var __promised = 0
    var __waiting = false
    var __limit = __StreamBuffering.unbounded
    var __finished = false
    var __error: (any Error)? = nil
    var onTermination: ((__AsyncThrowingStreamTermination) -> Void)? = nil
    init() {}
    func yield(_ value: Element) -> __StreamYield<Element> {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        if __finished {
            return .terminated
        }
        let buffered = __items.count - __taken - __promised
        var room = Int.max
        var newest = false
        switch __limit {
        case .unbounded:
            break
        case .bufferingOldest(let n):
            room = n
        case .bufferingNewest(let n):
            room = n
            newest = true
        }
        if __waiting && buffered == 0 {
            __waiting = false
            __promised += 1
        } else if buffered < room {
            room = room == Int.max ? room : room - buffered - 1
        } else if newest && buffered > 0 {
            let old = __items.remove(at: __taken + __promised)
            __items.append(value)
            return .dropped(old)
        } else {
            return .dropped(value)
        }
        __items.append(value)
        __tsCoWake(self)
        return .enqueued(remaining: room)
    }
    func yield(with result: Result<Element, any Error>) -> __StreamYield<Element> {
        switch result {
        case .success(let value):
            return yield(value)
        case .failure(let error):
            finish(throwing: error)
            return .terminated
        }
    }
    // Whether a task that asks for an element gets an answer.
    func __ready() -> Bool {
        if __taken < __items.count || __finished {
            return true
        }
        __waiting = true
        return false
    }
    func __isReady() -> Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __taken < __items.count || __finished
    }
    // The next element of a stream that is ready.
    func __take() -> Element? {
        if __taken == __items.count {
            return nil
        }
        let value = __items[__taken]
        __taken += 1
        __promised = max(0, __promised - 1)
        if __taken == __items.count {
            __items = []
            __taken = 0
        } else if __taken >= 64 && 2 * __taken >= __items.count {
            __items.removeFirst(__taken)
            __taken = 0
        }
        return value
    }
    // Whether this ended the stream.
    func __end(_ error: (any Error)?) -> Bool {
        __tsCoLock(self)
        let first = !__finished
        if first {
            __error = error
        }
        __finished = true
        __tsCoWake(self)
        __tsCoUnlock(self)
        return first
    }
    func __tell(_ how: __AsyncThrowingStreamTermination) {
        if let f = onTermination {
            onTermination = nil
            f(how)
        }
    }
    func finish() {
        if __end(nil) {
            __tell(.finished(nil))
        }
    }
    func finish(throwing error: any Error) {
        if __end(error) {
            __tell(.finished(error))
        }
    }
    // The task that waits for the next element was cancelled.
    func __cancel() {
        if __end(nil) {
            __tell(.cancelled)
        }
    }
}
final class AsyncThrowingStream<Element, Failure>: AsyncSequence, AsyncIteratorProtocol {
    typealias Continuation = __AsyncThrowingStreamContinuation<Element>
    typealias AsyncIterator = AsyncThrowingStream<Element, Failure>
    typealias Iterator = AsyncThrowingStream<Element, Failure>
    let __continuation = __AsyncThrowingStreamContinuation<Element>()
    var __unfold: (() async throws -> Element?)? = nil
    var __onCancel: (() -> Void)? = nil
    init(bufferingPolicy limit: __StreamBuffering = __StreamBuffering.unbounded, _ build: (__AsyncThrowingStreamContinuation<Element>) -> Void) {
        __continuation.__limit = limit
        build(__continuation)
    }
    init(__empty limit: __StreamBuffering) {
        __continuation.__limit = limit
    }
    init(unfolding produce: @escaping () async throws -> Element?) {
        __unfold = produce
    }
    // An element that `unfolding` makes.
    func __unfolded(_ produce: () async throws -> Element?) async throws -> Element? {
        if __tsTaskIsCancelled() {
            __unfold = nil
            __continuation.__finished = true
            __onCancel?()
            __onCancel = nil
            return nil
        }
        let made = try await produce()
        if made == nil {
            __unfold = nil
            __continuation.__finished = true
            __onCancel = nil
        }
        return made
    }
    func next() async throws -> Element? {
        let c = __continuation
        if let produce = __unfold {
            return try await __unfolded(produce)
        }
        let task = c.__isReady() ? nil : __tsCurrentTask()
        if let task, !task.__watch(__CancelHandler({ c.__cancel() })) {
            c.__cancel()
        }
        defer {
            task?.__unwatch()
        }
        __tsLockWhen(c, { c.__ready() })
        defer {
            __tsCoUnlock(c)
        }
        if let value = c.__take() {
            return value
        }
        if let e = c.__error {
            c.__error = nil
            throw e
        }
        return nil
    }
    func makeAsyncIterator() -> AsyncThrowingStream<Element, Failure> {
        return self
    }
}
// A group's child task: its operation, then its result, then nothing.
final class __Child<T> {
    var __operation: (() async -> T)?
    var __result: T? = nil
    init(_ operation: @escaping () async -> T) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        __result = operation()
    }
}
final class __ThrowingChild<T> {
    var __operation: (() async throws -> T)?
    var __outcome: __TaskOutcome<T>? = nil
    init(_ operation: @escaping () async throws -> T) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        do {
            __outcome = .value(try operation())
        } catch {
            __outcome = .failure(error)
        }
    }
}
final class __VoidChild {
    var __operation: (() async -> Void)?
    init(_ operation: @escaping () async -> Void) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        operation()
    }
}
final class __ThrowingVoidChild {
    var __operation: (() async throws -> Void)?
    var __outcome: __TaskOutcome<Bool>? = nil
    init(_ operation: @escaping () async throws -> Void) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        do {
            try operation()
            __outcome = .value(true)
        } catch {
            __outcome = .failure(error)
        }
    }
}
// A group's child tasks run as tasks; their results arrive in the order
// they finish.
final class TaskGroup<ChildTaskResult: Sendable>: AsyncSequence, AsyncIteratorProtocol {
    typealias Element = ChildTaskResult
    var __results: [ChildTaskResult] = []
    var __taken = 0
    var __running = 0
    let __members = __Children(false)
    init() {}
    func __starting() {
        __tsCoLock(self)
        __running += 1
        __tsCoUnlock(self)
    }
    func __finished(_ child: __Child<ChildTaskResult>) {
        __tsCoLock(self)
        __results.append(child.__result!)
        child.__result = nil
        __running -= 1
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __drain() {
        let g = self
        __tsWaitUntil(g, { g.__running == 0 })
    }
    func __end() {
        __drain()
        __results = []
    }
    var isEmpty: Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __taken == __results.count && __running == 0
    }
    var isCancelled: Bool {
        return __members.__isCancelled() || __tsTaskIsCancelled()
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async -> ChildTaskResult) {
        __starting()
        let g = self
        let child = __Child<ChildTaskResult>(operation)
        _ = __tsStartChild({
            child.__run()
            g.__finished(child)
        }, parallel: __parallel, group: __members)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async -> ChildTaskResult) -> Bool {
        if isCancelled {
            return false
        }
        addTask(__parallel: __parallel, operation: operation)
        return true
    }
    func next() async -> ChildTaskResult? {
        let g = self
        __tsLockWhen(g, { g.__taken < g.__results.count || g.__running == 0 })
        defer {
            __tsCoUnlock(g)
        }
        if __taken == __results.count {
            return nil
        }
        __taken += 1
        return __results[__taken - 1]
    }
    func waitForAll() async {
        __drain()
        __taken = __results.count
    }
    func cancelAll() {
        __members.__cancel()
    }
    func makeAsyncIterator() -> TaskGroup<ChildTaskResult> {
        return self
    }
}
enum __TaskOutcome<T> {
    case value(T)
    case failure(any Error)
}
// `async let x = f()`: `x` holds the task that works out the value. Uses
// of `x` wait for it, and so does the end of its scope, which also lets go
// of the value: the task may still hold this object for a moment.
final class __AsyncLet<T> {
    var __operation: (() async -> T)?
    var __result: T? = nil
    var __done = false
    var __co: __Coroutine? = nil
    init(_ operation: @escaping () async -> T) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        __result = operation()
    }
    func __finish() {
        __tsCoLock(self)
        __done = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __wait() {
        let t = self
        __tsWaitUntil(t, { t.__done })
    }
    func __end() {
        __co?.__cancel()
        __co = nil
        __wait()
        __result = nil
    }
    func __value() async -> T {
        __wait()
        return __result!
    }
}
func __tsAsyncLet<T>(__parallel: Bool = false, operation: @escaping () async -> T) -> __AsyncLet<T> {
    let t = __AsyncLet<T>(operation)
    t.__co = __tsStartChild({
        t.__run()
        t.__finish()
    }, parallel: __parallel, group: nil)
    return t
}
final class __VoidAsyncLet {
    var __operation: (() async -> Void)?
    var __done = false
    var __co: __Coroutine? = nil
    init(_ operation: @escaping () async -> Void) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        operation()
    }
    func __finish() {
        __tsCoLock(self)
        __done = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __wait() {
        let t = self
        __tsWaitUntil(t, { t.__done })
    }
    func __end() {
        __co?.__cancel()
        __co = nil
        __wait()
    }
    func __value() async {
        __wait()
    }
}
func __tsVoidAsyncLet(__parallel: Bool = false, operation: @escaping () async -> Void) -> __VoidAsyncLet {
    let t = __VoidAsyncLet(operation)
    t.__co = __tsStartChild({
        t.__run()
        t.__finish()
    }, parallel: __parallel, group: nil)
    return t
}
final class __ThrowingAsyncLet<T> {
    var __operation: (() async throws -> T)?
    var __outcome: __TaskOutcome<T>? = nil
    var __done = false
    var __co: __Coroutine? = nil
    init(_ operation: @escaping () async throws -> T) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        do {
            __outcome = .value(try operation())
        } catch {
            __outcome = .failure(error)
        }
    }
    func __finish() {
        __tsCoLock(self)
        __done = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __wait() {
        let t = self
        __tsWaitUntil(t, { t.__done })
    }
    func __end() {
        __co?.__cancel()
        __co = nil
        __wait()
        __outcome = nil
    }
    func __value() async throws -> T {
        __wait()
        switch __outcome! {
        case .value(let v):
            return v
        case .failure(let e):
            throw e
        }
    }
}
func __tsThrowingAsyncLet<T>(__parallel: Bool = false, operation: @escaping () async throws -> T) -> __ThrowingAsyncLet<T> {
    let t = __ThrowingAsyncLet<T>(operation)
    t.__co = __tsStartChild({
        t.__run()
        t.__finish()
    }, parallel: __parallel, group: nil)
    return t
}
final class __ThrowingVoidAsyncLet {
    var __operation: (() async throws -> Void)?
    var __outcome: __TaskOutcome<Bool>? = nil
    var __done = false
    var __co: __Coroutine? = nil
    init(_ operation: @escaping () async throws -> Void) {
        __operation = operation
    }
    func __run() {
        let operation = __operation!
        __operation = nil
        do {
            try operation()
            __outcome = .value(true)
        } catch {
            __outcome = .failure(error)
        }
    }
    func __finish() {
        __tsCoLock(self)
        __done = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __wait() {
        let t = self
        __tsWaitUntil(t, { t.__done })
    }
    func __end() {
        __co?.__cancel()
        __co = nil
        __wait()
        __outcome = nil
    }
    func __value() async throws {
        __wait()
        if case .failure(let e) = __outcome! {
            throw e
        }
    }
}
func __tsThrowingVoidAsyncLet(__parallel: Bool = false, operation: @escaping () async throws -> Void) -> __ThrowingVoidAsyncLet {
    let t = __ThrowingVoidAsyncLet(operation)
    t.__co = __tsStartChild({
        t.__run()
        t.__finish()
    }, parallel: __parallel, group: nil)
    return t
}
final class ThrowingTaskGroup<ChildTaskResult: Sendable>: AsyncSequence, AsyncIteratorProtocol {
    typealias Element = ChildTaskResult
    var __results: [__TaskOutcome<ChildTaskResult>] = []
    var __taken = 0
    var __running = 0
    let __members = __Children(false)
    init() {}
    func __starting() {
        __tsCoLock(self)
        __running += 1
        __tsCoUnlock(self)
    }
    func __finished(_ child: __ThrowingChild<ChildTaskResult>) {
        __tsCoLock(self)
        __results.append(child.__outcome!)
        child.__outcome = nil
        __running -= 1
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __drain() {
        let g = self
        __tsWaitUntil(g, { g.__running == 0 })
    }
    func __end() {
        __drain()
        __results = []
    }
    var isEmpty: Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __taken == __results.count && __running == 0
    }
    var isCancelled: Bool {
        return __members.__isCancelled() || __tsTaskIsCancelled()
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async throws -> ChildTaskResult) {
        __starting()
        let g = self
        let child = __ThrowingChild<ChildTaskResult>(operation)
        _ = __tsStartChild({
            child.__run()
            g.__finished(child)
        }, parallel: __parallel, group: __members)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async throws -> ChildTaskResult) -> Bool {
        if isCancelled {
            return false
        }
        addTask(__parallel: __parallel, operation: operation)
        return true
    }
    func next() async throws -> ChildTaskResult? {
        let g = self
        __tsLockWhen(g, { g.__taken < g.__results.count || g.__running == 0 })
        defer {
            __tsCoUnlock(g)
        }
        if __taken == __results.count {
            return nil
        }
        __taken += 1
        switch __results[__taken - 1] {
        case .value(let v):
            return v
        case .failure(let e):
            throw e
        }
    }
    func nextResult() async -> Result<ChildTaskResult, any Error>? {
        do {
            guard let v = try await next() else {
                return nil
            }
            return .success(v)
        } catch {
            return .failure(error)
        }
    }
    func waitForAll() async throws {
        __drain()
        while __taken < __results.count {
            _ = try await next()
        }
    }
    func cancelAll() {
        __members.__cancel()
    }
    func makeAsyncIterator() -> ThrowingTaskGroup<ChildTaskResult> {
        return self
    }
}
final class __VoidTaskGroup {
    var __count = 0
    var __taken = 0
    var __running = 0
    let __members = __Children(false)
    init() {}
    func __starting() {
        __tsCoLock(self)
        __running += 1
        __tsCoUnlock(self)
    }
    func __finished() {
        __tsCoLock(self)
        __count += 1
        __running -= 1
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __drain() {
        let g = self
        __tsWaitUntil(g, { g.__running == 0 })
    }
    var isEmpty: Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __taken == __count && __running == 0
    }
    var isCancelled: Bool {
        return __members.__isCancelled() || __tsTaskIsCancelled()
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async -> Void) {
        __starting()
        let g = self
        let child = __VoidChild(operation)
        _ = __tsStartChild({
            child.__run()
            g.__finished()
        }, parallel: __parallel, group: __members)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async -> Void) -> Bool {
        if isCancelled {
            return false
        }
        addTask(__parallel: __parallel, operation: operation)
        return true
    }
    func waitForAll() async {
        __drain()
        __taken = __count
    }
    func next() async -> Void? {
        let g = self
        __tsLockWhen(g, { g.__taken < g.__count || g.__running == 0 })
        defer {
            __tsCoUnlock(g)
        }
        if __taken == __count {
            return nil
        }
        __taken += 1
        let one: Void? = .some(())
        return one
    }
    func makeAsyncIterator() -> __VoidTaskGroup {
        return self
    }
    func cancelAll() {
        __members.__cancel()
    }
}
final class __VoidThrowingTaskGroup {
    var __results: [__TaskOutcome<Bool>] = []
    var __taken = 0
    var __running = 0
    let __members = __Children(false)
    init() {}
    func __starting() {
        __tsCoLock(self)
        __running += 1
        __tsCoUnlock(self)
    }
    func __finished(_ child: __ThrowingVoidChild) {
        __tsCoLock(self)
        __results.append(child.__outcome!)
        child.__outcome = nil
        __running -= 1
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func __drain() {
        let g = self
        __tsWaitUntil(g, { g.__running == 0 })
    }
    func __end() {
        __drain()
        __results = []
    }
    var isEmpty: Bool {
        __tsCoLock(self)
        defer {
            __tsCoUnlock(self)
        }
        return __taken == __results.count && __running == 0
    }
    var isCancelled: Bool {
        return __members.__isCancelled() || __tsTaskIsCancelled()
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async throws -> Void) {
        __starting()
        let g = self
        let child = __ThrowingVoidChild(operation)
        _ = __tsStartChild({
            child.__run()
            g.__finished(child)
        }, parallel: __parallel, group: __members)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async throws -> Void) -> Bool {
        if isCancelled {
            return false
        }
        addTask(__parallel: __parallel, operation: operation)
        return true
    }
    func waitForAll() async throws {
        __drain()
        while __taken < __results.count {
            __taken += 1
            if case .failure(let e) = __results[__taken - 1] {
                throw e
            }
        }
    }
    func next() async throws -> Void? {
        let g = self
        __tsLockWhen(g, { g.__taken < g.__results.count || g.__running == 0 })
        defer {
            __tsCoUnlock(g)
        }
        if __taken == __results.count {
            return nil
        }
        __taken += 1
        if case .failure(let e) = __results[__taken - 1] {
            throw e
        }
        let one: Void? = .some(())
        return one
    }
    func makeAsyncIterator() -> __VoidThrowingTaskGroup {
        return self
    }
    func cancelAll() {
        __members.__cancel()
    }
}
// A group's scope ends once its child tasks have finished, and the results
// nobody took end with it (a task may still hold the group for a moment).
func __tsWithVoidTaskGroup<R>(_ body: (__VoidTaskGroup) async -> R) async -> R {
    let g = __VoidTaskGroup()
    defer {
        g.__drain()
    }
    return await body(g)
}
func __tsWithVoidThrowingTaskGroup<R>(_ body: (__VoidThrowingTaskGroup) async throws -> R) async throws -> R {
    let g = __VoidThrowingTaskGroup()
    defer {
        g.__end()
    }
    do {
        return try await body(g)
    } catch {
        g.cancelAll()
        throw error
    }
}
// The first error of a child task ends the group.
func __tsWithDiscardingThrowingTaskGroup<R>(_ body: (__VoidThrowingTaskGroup) async throws -> R) async throws -> R {
    return try await __tsWithVoidThrowingTaskGroup({ g in
        let result = try await body(g)
        try await g.waitForAll()
        return result
    })
}
func __tsWithTaskGroup<T, R>(_ body: (TaskGroup<T>) async -> R) async -> R {
    let g = TaskGroup<T>()
    defer {
        g.__end()
    }
    return await body(g)
}
func __tsWithThrowingTaskGroup<T, R>(_ body: (ThrowingTaskGroup<T>) async throws -> R) async throws -> R {
    let g = ThrowingTaskGroup<T>()
    defer {
        g.__end()
    }
    do {
        return try await body(g)
    } catch {
        g.cancelAll()
        throw error
    }
}
";

/// Whether a closure body has an `await` outside nested closures.
pub(super) fn closure_awaits(b: &Block) -> bool {
    b.stmts.iter().any(stmt_awaits)
}

fn stmt_awaits(s: &Stmt) -> bool {
    let block = |b: &Block| b.stmts.iter().any(stmt_awaits);
    let conds = |cs: &[Cond]| {
        cs.iter().any(|c| match c {
            Cond::Expr(e) | Cond::Let { value: e, .. } | Cond::Case { value: e, .. } => expr_awaits(e),
        })
    };
    match &s.kind {
        StmtKind::DoCatch { body, catches, .. } => block(body) || catches.iter().any(|c| block(&c.body)),
        StmtKind::VarDecl { init, .. } => init.as_ref().is_some_and(expr_awaits),
        StmtKind::Assign { target, value, .. } => expr_awaits(target) || expr_awaits(value),
        StmtKind::Expr(e) | StmtKind::Return(Some(e)) | StmtKind::TupleDecl { init: e, .. } | StmtKind::Throw(e) => {
            expr_awaits(e)
        }
        StmtKind::If { conds: cs, then, els } => conds(cs) || block(then) || els.as_ref().is_some_and(block),
        StmtKind::Guard { conds: cs, els } => conds(cs) || block(els),
        StmtKind::While { conds: cs, body } => conds(cs) || block(body),
        StmtKind::Switch { subject, cases } => {
            expr_awaits(subject) || cases.iter().any(|c| c.guard.as_ref().is_some_and(expr_awaits) || block(&c.body))
        }
        StmtKind::RepeatWhile { body, cond } => block(body) || expr_awaits(cond),
        StmtKind::ForRange { lo, hi, body, .. } => expr_awaits(lo) || expr_awaits(hi) || block(body),
        StmtKind::ForEach { seq, body, .. } => expr_awaits(seq) || block(body),
        StmtKind::Block(b) | StmtKind::Defer(b) => block(b),
        StmtKind::Labeled { body, .. } => stmt_awaits(body),
        _ => false,
    }
}

fn expr_awaits(e: &Expr) -> bool {
    match &e.kind {
        ExprKind::Await(_) => true,
        ExprKind::Closure(_) => false,
        _ => definite::children(e).into_iter().any(expr_awaits),
    }
}

impl Checker {
    /// Something that must be awaited (an async call, an actor-isolated
    /// access, a task's value).
    fn async_op(&self, span: Span, what: &str) -> Result<()> {
        if stdlib::is_library(span) {
            return Ok(());
        }
        if !self.async_ctx.last().copied().unwrap_or(true) {
            return Err(Diagnostic::error(
                span,
                format!("'async' {what} in a function that does not support concurrency"),
            )
            .with_note("mark the enclosing function 'async'"));
        }
        if self.await_depth == 0 {
            return Err(Diagnostic::error(span, "expression is 'async' but is not marked with 'await'")
                .with_note(format!("{what} is 'async'")));
        }
        Ok(())
    }

    /// The actor `t` is, if we are outside it.
    fn foreign_actor(&self, t: Type) -> Option<StructId> {
        let Type::Class(id) = t else { return None };
        (self.structs[id.0 as usize].is_actor && (self.nonisolated_ctx || self.self_ctx.map(|c| c.0) != Some(id)))
            .then_some(id)
    }

    /// After checking `e`: async calls and accesses must be awaited.
    pub(super) fn check_async(&self, e: &Expr) -> Result<()> {
        match &e.kind {
            ExprKind::Call { target: CallTarget::Closure, callee: Callee::Value(f), .. } if f.ty.func_is_async() => {
                self.async_op(e.span, "call")
            }
            ExprKind::Call {
                target: CallTarget::Func(s) | CallTarget::Method { symbol: s, .. } | CallTarget::Super(s),
                callee,
                ..
            } => {
                let Some(sig) = self.all_sigs.get(s) else { return Ok(()) };
                if sig.is_async {
                    return self.async_op(e.span, "call");
                }
                if let Callee::Method(recv, _, _) = callee
                    && sig.kind == FuncKind::Normal
                    && !self.nonisolated.contains(s)
                    && self.foreign_actor(recv.ty).is_some()
                {
                    return self.async_op(e.span, "call to an actor-isolated method");
                }
                Ok(())
            }
            ExprKind::Member(base, name, span) => {
                if let Some(id) = self.foreign_actor(base.ty)
                    && let Some((_, f)) = self.structs[id.0 as usize].field(name)
                {
                    if self.assign_target {
                        return Err(Diagnostic::error(
                            *span,
                            format!("actor-isolated property '{name}' can not be mutated from outside the actor"),
                        )
                        .with_note("add a method to the actor that changes it"));
                    }
                    if f.mutable
                        && self.nonisolated_ctx
                        && self.self_ctx.map(|c| c.0) == Some(id)
                        && !self.async_ctx.last().copied().unwrap_or(true)
                    {
                        return Err(Diagnostic::error(
                            *span,
                            format!(
                                "actor-isolated property '{name}' can not be referenced from a nonisolated context"
                            ),
                        ));
                    }
                    if f.mutable {
                        return self.async_op(e.span, "actor-isolated property access");
                    }
                }
                if name == "value"
                    && let Type::Struct(id) = base.ty
                    && self.structs[id.0 as usize].type_args.as_ref().is_some_and(|(n, _)| n == "Task")
                {
                    return self.async_op(e.span, "a task's value");
                }
                Ok(())
            }
            _ => Ok(()),
        }
    }

    /// `task.value` is a call of the task's `__value()`, which waits, and
    /// `task.result` one of its `__outcome()`.
    pub(super) fn throwing_task_value(&mut self, e: &mut Expr) -> Result<()> {
        let ExprKind::Member(base, name, span) = &e.kind else { return Ok(()) };
        let method = match name.as_str() {
            "value" => "__value",
            "result" => "__outcome",
            _ => return Ok(()),
        };
        if self.user_task || self.type_name_expr(base).is_some() {
            return Ok(());
        }
        let t = self.expr(&mut (**base).clone(), None)?;
        let is_task = matches!(t, Type::Struct(id)
            if matches!(self.structs[id.0 as usize].name.as_str(), "__ThrowingVoidTask" | "__VoidTask")
                || self.structs[id.0 as usize].type_args.as_ref().is_some_and(|(n, _)| n == "__ThrowingTask" || n == "Task"));
        if is_task {
            let span = *span;
            let ExprKind::Member(base, _, _) = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
            e.kind = ExprKind::Call {
                callee: Callee::Method(base, method.into(), span),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            };
        }
        Ok(())
    }

    /// Whether iterating over an `id` may throw; `None` if that isn't an
    /// asynchronous sequence.
    pub(super) fn sequence_throws(&self, id: StructId) -> Option<bool> {
        let of = |id: StructId, name: &str| self.methods.get(&(id, name.to_string(), vec![]));
        match of(id, "makeAsyncIterator")?.ret {
            Type::Struct(it) | Type::Class(it) | Type::Enum(it) => Some(of(it, "next")?.throws.is_some()),
            _ => None,
        }
    }

    /// The library function that makes a pipe of a `t` before its method
    /// `name` is called with `args`, if `t` is an `AsyncSequence`: one that
    /// throws if the sequence or a closure does.
    pub(super) fn async_pipe(&mut self, t: Type, name: &str, args: &[Arg]) -> Option<&'static str> {
        let (Type::Struct(id) | Type::Class(id) | Type::Enum(id)) = t else { return None };
        if !PIPE_METHODS.contains(&name) || !self.generic_funcs.contains_key("__tsAsyncPipe") {
            return None;
        }
        let throws = self.sequence_throws(id)?;
        let is_pipe = self
            .struct_info(id)
            .type_args
            .as_ref()
            .is_some_and(|(n, _)| n.starts_with("__Async") && n.ends_with("Pipe"));
        if !is_pipe && self.names_method(id, name, false) || is_pipe && throws {
            return None;
        }
        let closure_throws = !throws
            && args.last().is_some_and(|a| match &a.value.kind {
                ExprKind::Closure(c) => c.throws || throwing::closure_throws(&c.body),
                _ => plain_expr(&a.value) && self.expr(&mut a.value.clone(), None).is_ok_and(Type::func_throws),
            });
        match throws || closure_throws {
            true => Some("__tsAsyncThrowingPipe"),
            false => (!is_pipe).then_some("__tsAsyncPipe"),
        }
    }

    /// The name of the method that `name` stands for when its closure waits:
    /// Swift has these twice.
    pub(super) fn waiting_method(&self, t: Type, name: &str, args: &[Arg]) -> Option<&'static str> {
        let (Type::Struct(id) | Type::Class(id)) = t else { return None };
        let new = match name {
            "withValue" => "__withValue",
            "measure" => "__measure",
            _ => return None,
        };
        let waits = args.last().is_some_and(|a| match &a.value.kind {
            ExprKind::Closure(c) => c.is_async || closure_awaits(&c.body),
            _ => false,
        });
        (waits && self.names_method(id, new, false)).then_some(new)
    }

    /// `await x`.
    pub(super) fn await_expr(&mut self, inner: &mut Expr, expected: Option<Type>) -> Result<Type> {
        self.await_depth += 1;
        let r = self.expr(inner, expected);
        self.await_depth -= 1;
        r
    }

    /// `Task { ... }` (and `Task(priority: p) { ... }`) is a call of
    /// `__tsTask`, whose closure is an async context.
    /// `withCheckedContinuation { c in ... }` (and the throwing and unsafe
    /// forms) becomes a library call whose closure parameter is a
    /// continuation of the expected result type (or of the type the
    /// closure parameter is annotated with).
    pub(super) fn rewrite_continuation(&mut self, e: &mut Expr, expected: Option<Type>) -> Result<()> {
        let span = e.span;
        let ExprKind::Call { callee: Callee::Name(name, nspan), args, .. } = &mut e.kind else { return Ok(()) };
        let throwing = match name.as_str() {
            "withCheckedContinuation" | "withUnsafeContinuation" => false,
            "withCheckedThrowingContinuation" | "withUnsafeThrowingContinuation" => true,
            _ => return Ok(()),
        };
        args.retain(|a| !matches!(a.label.as_deref(), Some("isolation" | "function")));
        let [a] = args.as_mut_slice() else { return Ok(()) };
        let ExprKind::Closure(c) = &a.value.kind else { return Ok(()) };
        a.label = None;
        // The result type: from the closure parameter's annotation
        // (`CheckedContinuation<Int, Never>`), else from the context.
        let annotated = match c.params.first().and_then(|p| p.1.as_ref()) {
            Some(TypeRef { kind: TypeRefKind::Generic(_, targs), .. }) if !targs.is_empty() => {
                Some(self.resolve_type(&targs[0])?)
            }
            _ => None,
        };
        let resumed = resumed_with(c).cloned();
        let t = annotated.or(expected.filter(|t| !has_unknown(*t)));
        // `{ c in c.resume(returning: 3) }` says it, too.
        let t = t.or_else(|| self.expr(&mut resumed?, None).ok());
        let t = t.or_else(|| self.resumed_inside(c)).filter(|t| *t != Type::unit()).unwrap_or(Type::Void);
        let nspan = *nspan;
        let f = match (throwing, t == Type::Void) {
            (false, true) => "__tsWithVoidContinuation",
            (false, false) => "__tsWithContinuation",
            (true, true) => "__tsWithVoidThrowingContinuation",
            (true, false) => "__tsWithThrowingContinuation",
        };
        let body = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, span));
        let mut new_args = Vec::new();
        if t != Type::Void {
            // A `nil` of type `T?` tells the generic function its `T`.
            let mut seed = Expr::new(ExprKind::Nil, span);
            seed.ty = Type::optional(t);
            new_args.push(Arg { label: None, value: Expr::new(ExprKind::Checked(Box::new(seed)), span) });
        }
        new_args.push(Arg { label: None, value: body });
        e.kind =
            ExprKind::Call { callee: Callee::Name(f.into(), nspan), args: new_args, target: CallTarget::Unresolved };
        Ok(())
    }

    /// The type of `x` in `{ c in read { c.resume(returning: x) } }`, where
    /// `read` says what its closure takes.
    fn resumed_inside(&mut self, c: &Closure) -> Option<Type> {
        let [Stmt { kind: StmtKind::Expr(e) | StmtKind::Return(Some(e)), .. }] = c.body.stmts.as_slice() else {
            return None;
        };
        let name = c.params.first().map_or("$0", |p| &p.0).to_string();
        let outer = self.resumed.replace((name, None));
        _ = self.expr(&mut e.clone(), None);
        std::mem::replace(&mut self.resumed, outer)?.1
    }

    /// Notes the type of `x` in `c.resume(returning: x)`, or of the value in
    /// the result `x` in `c.resume(with: x)`, for the continuation `c` whose
    /// type is being looked for.
    pub(super) fn note_resumed(&mut self, e: &Expr) -> Option<Type> {
        let (name, _) = self.resumed.as_ref()?;
        let ExprKind::Call { callee: Callee::Method(recv, resume, _), args, .. } = &e.kind else { return None };
        if resume != "resume" || !matches!(&recv.kind, ExprKind::Name(n) if n == name) {
            return None;
        }
        let [a] = args.as_slice() else { return None };
        // (Without `c`, in case the value has another one.)
        let name = self.resumed.take()?.0;
        let t = self.expr(&mut a.value.clone(), None).ok();
        let found = match a.label.as_deref() {
            Some("returning") => t,
            Some("with") => t.and_then(|t| match t {
                Type::Enum(id) => self.struct_info(id).type_args.as_ref()?.1.first().copied(),
                _ => None,
            }),
            _ => None,
        };
        self.resumed = Some((name, found.filter(|t| !has_unknown(*t))));
        Some(Type::Void)
    }

    /// Turns `async let x = f()` into
    /// `let x = __tsAsyncLet(operation: { await f() })`, whose uses become
    /// calls that wait for the value. Returns a statement for the end of
    /// the scope, which waits for the task.
    pub(super) fn async_let(&mut self, s: &mut Stmt) -> Result<Option<Stmt>> {
        let StmtKind::VarDecl { name, name_span, ty, init: Some(init), .. } = &mut s.kind else { return Ok(None) };
        if !self.async_let_spans.contains(&name_span.start) || self.user_task {
            return Ok(None);
        }
        if !self.async_ctx.last().copied().unwrap_or(true) {
            return Err(Diagnostic::error(*name_span, "'async let' in a function that does not support concurrency")
                .with_note("mark the enclosing function 'async'"));
        }
        let span = init.span;
        let mut throws = throwing::expr_throws(init);
        let value = std::mem::replace(init, Expr::new(ExprKind::Nil, span));
        // A closure whose result is `Void` doesn't say so.
        let ret = ty.take().filter(|t| match &t.kind {
            TypeRefKind::Name(n) => n != "Void",
            TypeRefKind::Tuple(es) => !es.is_empty(),
            _ => true,
        });
        let closure = Closure {
            params: Vec::new(),
            implicit_params: false,
            used_params: 0,
            ret,
            throws,
            is_async: true,
            trailing: false,
            delays: false,
            body: Block { stmts: vec![Stmt { kind: StmtKind::Expr(value), span }] },
            symbol: String::new(),
            capture_list: Vec::new(),
            captures: Vec::new(),
            param_types: Vec::new(),
            ret_type: Type::Void,
            error: None,
        };
        let mut operation = Expr::new(ExprKind::Closure(Box::new(closure)), span);
        let mut checked = self.expr(&mut operation.clone(), None);
        // `try` may be left out here: it is where the value is used that an
        // error is thrown.
        if checked.is_err() && !throws {
            let mut tried = operation.clone();
            let ExprKind::Closure(c) = &mut tried.kind else { unreachable!() };
            c.throws = true;
            let StmtKind::Expr(value) = &mut c.body.stmts[0].kind else { unreachable!() };
            let inner = std::mem::replace(value, Expr::new(ExprKind::Nil, span));
            *value = Expr::new(ExprKind::Try(TryKind::Plain, Box::new(inner)), span);
            if let Ok(t) = self.expr(&mut tried.clone(), None) {
                (checked, throws, operation) = (Ok(t), true, tried);
            }
        }
        let void = checked?.func_parts().is_some_and(|(_, r)| r == Type::Void);
        let start = match (throws, void) {
            (true, true) => "__tsThrowingVoidAsyncLet",
            (true, false) => "__tsThrowingAsyncLet",
            (false, true) => "__tsVoidAsyncLet",
            (false, false) => "__tsAsyncLet",
        };
        init.kind = ExprKind::Call {
            callee: Callee::Name(start.into(), span),
            args: vec![Arg { label: Some("operation".into()), value: operation }],
            target: CallTarget::Unresolved,
        };
        let task = Expr::new(ExprKind::Name(format!("{TASK_OF}{name}")), *name_span);
        let wait = ExprKind::Call {
            callee: Callee::Method(Box::new(task), "__end".into(), *name_span),
            args: Vec::new(),
            target: CallTarget::Unresolved,
        };
        Ok(Some(Stmt { kind: StmtKind::Expr(Expr::new(wait, *name_span)), span: s.span }))
    }

    /// Whether `t` is `Mutex<Value>` of `Synchronization`.
    pub(super) fn is_mutex(&self, t: Type) -> bool {
        let Type::Class(id) = t else { return false };
        self.struct_info(id).type_args.as_ref().is_some_and(|(n, _)| n == "Mutex")
            && matches!(self.generic_types.get("Mutex"), Some(Item::Struct(d)) if stdlib::is_library(d.name_span))
    }

    /// Turns `m.withLock { v in ... }`, whose receiver has been checked, into
    /// `__tsWithLock(m) { v in ... }`, if `args` are a closure.
    pub(super) fn with_lock(&mut self, recv: &mut Expr, args: &mut Vec<Arg>, at: Span) -> Option<ExprKind> {
        let [Arg { label: None, value: body }] = args.as_mut_slice() else { return None };
        let ExprKind::Closure(c) = &mut body.kind else { return None };
        if c.implicit_params {
            c.implicit_params = false;
            c.params = vec![("$0".into(), None, body.span)];
        }
        let [(_, ty, param)] = c.params.as_mut_slice() else { return None };
        *ty = None;
        self.lock_params.insert(param.start);
        let recv = std::mem::replace(recv, Expr::new(ExprKind::Nil, at));
        let mutex = Expr::new(ExprKind::Checked(Box::new(recv)), at);
        args.insert(0, Arg { label: None, value: mutex });
        let args = std::mem::take(args);
        Some(ExprKind::Call { callee: Callee::Name("__tsWithLock".into(), at), args, target: CallTarget::Unresolved })
    }

    /// Whether `t` is the type of an `async let`'s task.
    pub(super) fn is_async_let(&self, t: Type) -> bool {
        let Type::Class(id) = t else { return false };
        let info = self.struct_info(id);
        matches!(info.name.as_str(), "__VoidAsyncLet" | "__ThrowingVoidAsyncLet")
            || info.type_args.as_ref().is_some_and(|(n, _)| n == "__AsyncLet" || n == "__ThrowingAsyncLet")
    }

    fn is_instant(&self, t: Type) -> bool {
        matches!(t, Type::Struct(id) if matches!(self.struct_info(id).name.as_str(),
            "ContinuousClock.Instant" | "SuspendingClock.Instant"))
    }

    pub(super) fn is_clock_instant(&mut self, e: &Expr) -> bool {
        plain_expr(e) && self.expr(&mut e.clone(), None).is_ok_and(|t| self.is_instant(t))
    }

    /// Whether `t` is Foundation's `Date`.
    pub(super) fn is_date(&self, t: Type) -> bool {
        let Type::Struct(id) = t else { return false };
        self.struct_info(id).name == "Date" && self.type_places.get("Date").is_some_and(|p| stdlib::is_library(*p))
    }

    /// `deadline += .seconds(1)` and `total *= 2`, for times and durations,
    /// are calls of functions of the library.
    pub(super) fn change_moment(&mut self, target: &Expr, op: BinOp, value: &Expr) -> Option<Expr> {
        let name = match op {
            BinOp::Add => "__add",
            BinOp::Sub => "__subtract",
            BinOp::Mul => "__multiply",
            BinOp::Div => "__divide",
            _ => return None,
        };
        let plain = match &target.kind {
            ExprKind::DictDefault(base, key, _) => plain_expr(base) && plain_expr(key),
            _ => plain_expr(target),
        };
        if !plain {
            return None;
        }
        let t = self.expr(&mut target.clone(), None).ok()?;
        let Type::Struct(id) = t else { return None };
        let of = self.struct_info(id).name.clone();
        let duration = of == "Duration" && self.type_places.get("Duration").is_some_and(|p| stdlib::is_library(*p));
        if !duration && !(matches!(op, BinOp::Add | BinOp::Sub) && (self.is_instant(t) || self.is_date(t))) {
            return None;
        }
        // (Not the place of `target`, which `write_back` looks for.)
        let at = Span::new(target.span.start, target.span.start);
        let base = match of.split_once('.') {
            Some((clock, member)) => {
                let clock = Expr::new(ExprKind::Name(clock.into()), at);
                ExprKind::Member(Box::new(clock), member.into(), at)
            }
            None => ExprKind::Name(of),
        };
        let place = Expr::new(ExprKind::InOut(Box::new(target.clone())), target.span);
        let args = vec![Arg { label: None, value: place }, Arg { label: None, value: value.clone() }];
        let callee = Callee::Method(Box::new(Expr::new(base, at)), name.into(), at);
        let kind = ExprKind::Call { callee, args, target: CallTarget::Unresolved };
        Some(Expr::new(kind, at.to(value.span)))
    }

    /// `(1...9).contains(x)` for an `x` of another type than `Int`: the
    /// bounds are of that type.
    pub(super) fn literal_bounds(&mut self, recv: &mut Expr, name: &str, whole: &[Arg]) {
        // `[.left, .right].contains(side)`: the elements are what `side` is.
        if let (ExprKind::ArrayLit(all), [Arg { label, value }]) = (&recv.kind, whole)
            && matches!((name, label.as_deref()), ("contains", None) | ("firstIndex" | "lastIndex", Some("of")))
            && !all.is_empty()
            && all.iter().all(is_implicit_member)
            && !matches!(value.kind, ExprKind::Closure(_))
        {
            let boxed = self.boxed.clone();
            let t = self.expr(&mut value.clone(), None);
            self.boxed = boxed;
            if let Ok(t) = t
                && !has_unknown(t)
                && t != Type::Nil
            {
                let span = recv.span;
                let literal = Box::new(std::mem::replace(recv, Expr::new(ExprKind::Nil, span)));
                let ty = self.written(Type::array(t), span);
                let kind = ExprKind::Cast { value: literal, kind: CastKind::As, ty, target: Type::Unknown };
                *recv = Expr::new(kind, span);
            }
            return;
        }
        let [Arg { label: None, value }] = whole else { return };
        // `("0"..."9").contains(c)`, too.
        let text = is_text_range(recv);
        if name != "contains" || !text && !is_literal_range(recv) || !plain_expr(value) {
            return;
        }
        let Ok(t) = self.expr(&mut value.clone(), None) else { return };
        if if text { t != Type::Character && !self.is_scalar_type(t) } else { !t.is_numeric() || t == Type::Int } {
            return;
        }
        if let ExprKind::Paren(inner) = &mut recv.kind {
            return self.literal_bounds(inner, name, whole);
        }
        let ExprKind::Call { args, .. } = &mut recv.kind else { return };
        for a in args {
            let span = a.value.span;
            let bound = std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, span));
            let ty = TypeRef { kind: TypeRefKind::Name(t.to_string()), span };
            let kind = ExprKind::Cast { value: Box::new(bound), kind: CastKind::As, ty, target: Type::Unknown };
            a.value = Expr::new(kind, span);
        }
    }

    /// `.seconds(1)` in `clock.now + .seconds(1)` is a `Duration`.
    pub(super) fn clock_operand(&mut self, l: &mut Expr, r: &mut Expr, hint: Option<Type>) {
        let ExprKind::Call { callee, .. } = &mut r.kind else { return };
        let Callee::ImplicitMember(name, span) = &*callee else { return };
        let mut is_instant = self.is_clock_instant(l);
        // `.now + .seconds(1)`
        if let (ExprKind::ImplicitMember(m, at), Some(t @ Type::Struct(id))) = (&l.kind, hint)
            && self.is_instant(t)
        {
            is_instant = true;
            let (m, at) = (m.clone(), *at);
            let clock = self.struct_info(id).name.trim_end_matches(".Instant").to_string();
            let clock = Expr::new(ExprKind::Name(clock), at);
            let base = Expr::new(ExprKind::Member(Box::new(clock), "Instant".into(), at), at);
            *l = Expr::new(ExprKind::Member(Box::new(base), m, at), l.span);
        }
        if is_instant {
            let base = Expr::new(ExprKind::Name("Duration".into()), *span);
            *callee = Callee::Method(Box::new(base), name.clone(), *span);
        }
    }

    /// Whether `e` is a `SuspendingClock`.
    fn is_suspending(&mut self, e: &Expr) -> bool {
        matches!(self.expr(&mut e.clone(), None), Ok(Type::Struct(id)) if self.struct_info(id).name == "SuspendingClock")
    }

    /// `Task { 1 }` where a `Task<Int, any Error>` is expected is one.
    pub(super) fn expect_throwing_task(&self, e: &mut Expr, expected: Option<Type>) {
        let Some(Type::Struct(id)) = expected.map(Type::without_optionals) else { return };
        let info = self.struct_info(id);
        let of = info.type_args.as_ref().map_or(info.name.as_str(), |(n, _)| n);
        if !self.user_task
            && matches!(of, "__ThrowingTask" | "__ThrowingVoidTask")
            && let ExprKind::Call { callee: Callee::Name(n, _), args, .. } = &mut e.kind
            && n == "Task"
            && let Some(ExprKind::Closure(c)) = args.last_mut().map(|a| &mut a.value.kind)
        {
            c.throws = true;
        }
    }

    pub(super) fn rewrite_task(&mut self, e: &mut Expr) -> Result<()> {
        if self.user_task {
            return Ok(());
        }
        // `Task.sleep(for:)`, `Task.isCancelled`, ...: library functions.
        let task_static = |b: &Expr| matches!(&b.kind, ExprKind::Name(n) if n == "Task");
        // `Task.detached { .. }` starts like `Task { .. }`.
        let mut detached = false;
        if let ExprKind::Call { callee, .. } = &mut e.kind
            && let Callee::Method(b, name, span) = callee
            && task_static(b)
            && name == "detached"
        {
            detached = true;
            *callee = Callee::Name("Task".into(), *span);
        }
        // `Task<Int, any Error> { .. }` says what the closure gives.
        if let ExprKind::Call { callee, args, .. } = &mut e.kind
            && let Callee::Type(TypeRef { kind: TypeRefKind::Generic(n, of), span }) = callee
            && let ("Task", [success, failure]) = (n.as_str(), of.as_slice())
            && let Some(ExprKind::Closure(c)) = args.last_mut().map(|a| &mut a.value.kind)
        {
            c.ret.get_or_insert(success.clone());
            c.throws |= !matches!(&failure.kind, TypeRefKind::Name(n) if n == "Never");
            *callee = Callee::Name("Task".into(), *span);
        }
        match &mut e.kind {
            ExprKind::Member(b, name, span)
                if task_static(b) && matches!(name.as_str(), "isCancelled" | "currentPriority" | "basePriority") =>
            {
                let span = *span;
                let f = if name == "isCancelled" { "__tsTaskIsCancelled" } else { "__tsTaskPriority" };
                e.kind = ExprKind::Call {
                    callee: Callee::Name(f.into(), span),
                    args: Vec::new(),
                    target: CallTarget::Unresolved,
                };
                return Ok(());
            }
            // `MainActor.run { .. }`: such a program has no other threads
            // (see `main_actor_marks`).
            ExprKind::Call { callee, args, .. } if main_actor_call(callee).is_some() => {
                let Callee::Method(_, _, span) = &*callee else { unreachable!() };
                let span = *span;
                let f = main_actor_call(callee).unwrap();
                *callee = Callee::Name(f.into(), span);
                args.retain(|a| a.label.as_deref() != Some("resultType"));
                return Ok(());
            }
            ExprKind::Call { callee: Callee::Method(b, name, span), args, .. } if task_static(b) => {
                let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
                let f = match (name.as_str(), labels.as_slice()) {
                    ("sleep", [Some("nanoseconds")]) => "__tsTaskSleep",
                    ("sleep", [Some("for")] | [Some("for"), Some("tolerance")]) => "__tsTaskSleepFor",
                    ("sleep", [Some("for"), Some("clock")] | [Some("for"), Some("tolerance"), Some("clock")]) => {
                        "__tsTaskSleepFor"
                    }
                    ("sleep", [Some("until"), Some("clock")] | [Some("until"), Some("tolerance"), Some("clock")]) => {
                        "__tsTaskSleepUntil"
                    }
                    ("yield", []) => "__tsTaskYield",
                    ("checkCancellation", []) => "__tsTaskCheckCancellation",
                    _ => return Ok(()),
                };
                let span = *span;
                let f = match args.last().map(|a| &a.value).filter(|_| f == "__tsTaskSleepUntil") {
                    Some(Expr { kind: ExprKind::ImplicitMember(m, _), .. }) if m == "suspending" => {
                        "__tsTaskSuspendUntil"
                    }
                    Some(clock) if plain_expr(clock) && self.is_suspending(clock) => "__tsTaskSuspendUntil",
                    _ => f,
                };
                if f == "__tsTaskSleepFor" {
                    args.truncate(1);
                    args[0].label = None;
                }
                let ExprKind::Call { args, .. } = std::mem::replace(&mut e.kind, ExprKind::Nil) else { unreachable!() };
                e.kind = ExprKind::Call { callee: Callee::Name(f.into(), span), args, target: CallTarget::Unresolved };
                return Ok(());
            }
            _ => {}
        }
        if let Some(()) = rewrite_stream(e)? {
            return Ok(());
        }
        let ExprKind::Call { callee: Callee::Name(name, _), .. } = &mut e.kind else { return Ok(()) };
        if let Some(group) = match name.as_str() {
            "withTaskGroup" | "withDiscardingTaskGroup" => Some("TaskGroup"),
            "withThrowingTaskGroup" | "withThrowingDiscardingTaskGroup" => Some("ThrowingTaskGroup"),
            _ => None,
        } {
            return rewrite_task_group(e, group);
        }
        let ExprKind::Call { callee: Callee::Name(name, _), args, .. } = &mut e.kind else { unreachable!() };
        if name != "Task" {
            return Ok(());
        }
        args.retain(|a| a.label.as_deref() != Some("priority"));
        if let [a] = args.as_mut_slice()
            && matches!(a.value.kind, ExprKind::Closure(_))
            && a.label.as_deref().is_none_or(|l| l == "operation")
        {
            a.label = None;
            // A body that throws makes a throwing task, whose value is
            // read with `try await`.
            let throws = matches!(&a.value.kind, ExprKind::Closure(c) if c.throws || throwing::closure_throws(&c.body));
            self.task_closures.insert((a.value.span.start, a.value.span.end));
            // A `Void` result has nothing to keep (`Void` cannot be a
            // payload): such tasks have a type of their own.
            let void = self.expr(&mut a.value.clone(), None)?.func_parts().is_some_and(|(_, r)| r == Type::Void);
            *name = match (throws, void) {
                (true, true) => "ThrowingVoidTask",
                (true, false) => "ThrowingTask",
                (false, true) => "VoidTask",
                (false, false) => "Task",
            }
            .into();
            name.insert_str(0, if detached { "__tsDetached" } else { "__ts" });
        }
        Ok(())
    }
}

/// The library function for `MainActor.run` and `MainActor.assumeIsolated`.
fn main_actor_call(callee: &Callee) -> Option<&'static str> {
    let Callee::Method(b, name, _) = callee else { return None };
    match name.as_str() {
        _ if !matches!(&b.kind, ExprKind::Name(n) if n == "MainActor") => None,
        "run" => Some("__tsMainActorRun"),
        "assumeIsolated" => Some("__tsMainActorAssume"),
        _ => None,
    }
}

/// `x` in `{ c in c.resume(returning: x) }`.
fn resumed_with(c: &Closure) -> Option<&Expr> {
    let [Stmt { kind: StmtKind::Expr(e) | StmtKind::Return(Some(e)), .. }] = c.body.stmts.as_slice() else {
        return None;
    };
    let ExprKind::Call { callee: Callee::Method(recv, resume, _), args, .. } = &e.kind else { return None };
    let own = matches!(&recv.kind, ExprKind::Name(n) if c.params.first().map_or("$0", |p| &p.0) == n);
    match args.as_slice() {
        [a] if own && resume == "resume" && a.label.as_deref() == Some("returning") && plain_expr(&a.value) => {
            Some(&a.value)
        }
        _ => None,
    }
}

/// `T` in `T.self`.
fn type_named(x: &Expr) -> Option<TypeRef> {
    type_refs::type_in_self(x)
}

/// `AsyncStream.makeStream(of: Int.self)`, `AsyncStream<Int>.makeStream()`
/// and the same for `AsyncThrowingStream`.
pub(super) fn make_stream(e: &mut Expr) -> Result<()> {
    let span = e.span;
    let ExprKind::Call { callee, args, .. } = &mut e.kind else { return Ok(()) };
    let Callee::Method(b, m, mspan) = callee else { return Ok(()) };
    if m != "makeStream" {
        return Ok(());
    }
    let (n, mut targs) = match super::type_refs::type_ref_of(b).map(|t| t.kind) {
        Some(TypeRefKind::Name(n)) => (n, Vec::new()),
        Some(TypeRefKind::Generic(n, targs)) => (n, targs),
        _ => return Ok(()),
    };
    let make = match n.as_str() {
        "AsyncStream" => "__tsMakeStream",
        "AsyncThrowingStream" => "__tsMakeThrowingStream",
        _ => return Ok(()),
    };
    if targs.is_empty() {
        let of = |l: &str| args.iter().find(|a| a.label.as_deref() == Some(l)).and_then(|a| type_named(&a.value));
        let Some(t) = of("of") else {
            let message = "expected the element type, as in 'makeStream(of: Int.self)'";
            return Err(Diagnostic::error(span, message));
        };
        targs.push(t);
        if n == "AsyncThrowingStream" {
            let any = TypeRef { kind: TypeRefKind::Name("Error".into()), span: *mspan };
            targs.push(of("throwing").unwrap_or(any));
        }
    }
    let mspan = *mspan;
    let limit = match args.iter_mut().find(|a| a.label.as_deref() == Some("bufferingPolicy")) {
        Some(a) => std::mem::replace(&mut a.value, Expr::new(ExprKind::Nil, mspan)),
        None => Expr::new(ExprKind::ImplicitMember("unbounded".into(), mspan), mspan),
    };
    let stream = Expr::new(
        ExprKind::Call {
            callee: Callee::Type(TypeRef { kind: TypeRefKind::Generic(n, targs), span: mspan }),
            args: vec![Arg { label: Some("__empty".into()), value: limit }],
            target: CallTarget::Unresolved,
        },
        span,
    );
    *callee = Callee::Name(make.into(), mspan);
    *args = vec![Arg { label: None, value: stream }];
    Ok(())
}

/// `AsyncStream(Int.self) { .. }` becomes `AsyncStream<Int> { .. }`, and
/// `AsyncStream.makeStream(of: Int.self)` becomes
/// `__tsMakeStream(AsyncStream<Int>(__empty: .unbounded))`.
fn rewrite_stream(e: &mut Expr) -> Result<Option<()>> {
    let ExprKind::Call { callee, args, .. } = &mut e.kind else { return Ok(None) };
    match callee {
        Callee::Name(n, nspan) if matches!(n.as_str(), "AsyncStream" | "AsyncThrowingStream") => {
            let Some(t) = args.first().filter(|a| a.label.is_none()).and_then(|a| type_named(&a.value)) else {
                return Ok(None);
            };
            args.remove(0);
            if let Some(a) = args.iter_mut().find(|a| a.label.as_deref() == Some("throwing")) {
                return Err(Diagnostic::error(a.value.span, "typed stream failures are not supported yet"));
            }
            let mut targs = vec![t];
            if n == "AsyncThrowingStream" {
                targs.push(TypeRef { kind: TypeRefKind::Name("Error".into()), span: *nspan });
            }
            *callee = Callee::Type(TypeRef { kind: TypeRefKind::Generic(n.clone(), targs), span: *nspan });
            Ok(Some(()))
        }
        _ => Ok(None),
    }
}

/// `withTaskGroup(of: T.self, returning: R.self) { group in ... }` becomes
/// `__tsWithTaskGroup { (group: TaskGroup<T>) -> R in ... }` (and likewise
/// for throwing groups).
fn rewrite_task_group(e: &mut Expr, group: &str) -> Result<()> {
    let span = e.span;
    let ExprKind::Call { callee: Callee::Name(name, _), args, .. } = &mut e.kind else { unreachable!() };
    // Such a group's tasks have no results.
    let discarding = name.contains("Discarding");
    let mut child = discarding.then(|| TypeRef { kind: TypeRefKind::Name("Void".into()), span });
    let mut result = None;
    let mut body = None;
    for a in std::mem::take(args) {
        match a.label.as_deref() {
            Some(l @ ("of" | "returning")) => {
                let t = type_refs::type_in_self(&a.value);
                let Some(t) = t else {
                    return Err(Diagnostic::error(a.value.span, "expected a type, as in 'Int.self'"));
                };
                if l == "of" { child = Some(t) } else { result = Some(t) }
            }
            None | Some("body") if matches!(a.value.kind, ExprKind::Closure(_)) => body = Some(a.value),
            Some("isolation") => {}
            _ => {
                return Err(Diagnostic::error(a.value.span, format!("unexpected argument in call to '{name}'")));
            }
        }
    }
    let (Some(child), Some(mut body)) = (child, body) else {
        return Err(Diagnostic::error(
            span,
            format!(
                "'{name}' takes the child tasks' type and a closure, as in '{name}(of: Int.self) {{ group in ... }}'"
            ),
        ));
    };
    let ExprKind::Closure(c) = &mut body.kind else { unreachable!() };
    // Groups of `Void` tasks have no results to keep.
    let void = match &child.kind {
        TypeRefKind::Name(n) => n == "Void",
        TypeRefKind::Tuple(es) => es.is_empty(),
        _ => false,
    };
    let group = if void { format!("__Void{group}") } else { group.to_string() };
    let group_ty = if void {
        TypeRef { kind: TypeRefKind::Name(group.clone()), span }
    } else {
        TypeRef { kind: TypeRefKind::Generic(group.clone(), vec![child]), span }
    };
    if c.implicit_params {
        c.implicit_params = false;
        c.params = vec![("$0".into(), Some(group_ty), span)];
    } else if let [(_, ty @ None, _)] = c.params.as_mut_slice() {
        *ty = Some(group_ty);
    }
    if c.ret.is_none() {
        c.ret = result;
    }
    *name = match (discarding, group.as_str()) {
        (true, "__VoidThrowingTaskGroup") => "__tsWithDiscardingThrowingTaskGroup".into(),
        _ => format!("__tsWith{}", group.trim_start_matches("__")),
    };
    *args = vec![Arg { label: None, value: body }];
    Ok(())
}
