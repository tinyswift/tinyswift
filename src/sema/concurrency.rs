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
pub(super) const PRELUDE: &str = "\
enum Never: Error, Hashable {}
// Each task runs on its own stack (see `crate::coro`), started at once
// and running until it finishes or waits; waiting lets the other tasks
// run. A coroutine object keeps itself alive until its body returns.
final class __Coroutine {
    var __body: (() -> Void)?
    var __done = false
    var __self: __Coroutine? = nil
    init(_ body: @escaping () -> Void) {
        __body = body
    }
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
    func cancel() {}
    func __value() async -> Success {
        let box = __box
        __tsWaitUntil(box, { box.__done })
        return box.__result!
    }
}
func __tsTask<Success>(_ operation: @escaping () -> Success, parallel: Bool = false) -> Task<Success> {
    let box = __TaskBox<Success>(operation)
    __tsStartTask({
        box.__run()
        box.__finish()
    }, parallel: parallel)
    return Task<Success>(__box: box)
}
struct __VoidTask {
    let __co: __Coroutine
    func cancel() {}
    func __value() async {
        let co = __co
        __tsWaitUntil(co, { co.__done })
    }
}
func __tsVoidTask(_ operation: @escaping () -> Void, parallel: Bool = false) -> __VoidTask {
    return __VoidTask(__co: __tsStartTask(operation, parallel: parallel))
}
func __tsTaskIsCancelled() -> Bool {
    return false
}
func __tsTaskCheckCancellation() throws {}
func __tsTaskYield() async {
    __tsCoYield()
}
// Sleeping lets the other tasks run until the time has passed.
func __tsTaskSleep(nanoseconds duration: UInt64) async throws {
    __tsSpin(Int(duration))
}
func __tsTaskSleepFor(_ duration: Duration) async throws {
    __tsSpin(duration._nanoseconds)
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
    func cancel() {}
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
}
final class __ErrorBox {
    var __errors: [any Error] = []
    init() {}
}
struct __ThrowingVoidTask {
    let __co: __Coroutine
    let __box: __ErrorBox
    func cancel() {}
    func __value() async throws {
        let co = __co
        __tsWaitUntil(co, { co.__done })
        if !__box.__errors.isEmpty {
            throw __box.__errors[0]
        }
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
    __tsStartTask({
        box.__run()
        box.__finish()
    }, parallel: parallel)
    return __ThrowingTask<Success>(__box: box)
}
// `Task.detached { ... }`, which belongs to no actor.
func __tsDetachedTask<Success>(__parallel: Bool = false, _ operation: @escaping () -> Success) -> Task<Success> {
    return __tsTask(operation, parallel: __parallel)
}
func __tsDetachedVoidTask(__parallel: Bool = false, _ operation: @escaping () -> Void) -> __VoidTask {
    return __tsVoidTask(operation, parallel: __parallel)
}
func __tsDetachedThrowingTask<Success>(__parallel: Bool = false, _ operation: @escaping () throws -> Success) -> __ThrowingTask<Success> {
    return __tsThrowingTask(operation, parallel: __parallel)
}
func __tsDetachedThrowingVoidTask(__parallel: Bool = false, _ operation: @escaping () throws -> Void) -> __ThrowingVoidTask {
    return __tsThrowingVoidTask(operation, parallel: __parallel)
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
final class __AsyncStreamContinuation<Element> {
    var __items: [Element] = []
    var __finished = false
    var onTermination: ((__AsyncStreamTermination) -> Void)? = nil
    init() {}
    func yield(_ value: Element) {
        __tsCoLock(self)
        if !__finished {
            __items.append(value)
            __tsCoWake(self)
        }
        __tsCoUnlock(self)
    }
    func finish() {
        __tsCoLock(self)
        let first = !__finished
        __finished = true
        __tsCoWake(self)
        __tsCoUnlock(self)
        if first, let f = onTermination {
            onTermination = nil
            f(.finished)
        }
    }
}
// A stream buffers what its producer yields; its consumer waits for the
// next element or the end.
final class AsyncStream<Element> {
    let __continuation = __AsyncStreamContinuation<Element>()
    var __taken = 0
    init(_ build: (__AsyncStreamContinuation<Element>) -> Void) {
        build(__continuation)
    }
    init(__empty: Bool) {}
    func next() async -> Element? {
        let c = __continuation
        let s = self
        __tsLockWhen(c, { s.__taken < c.__items.count || c.__finished })
        defer {
            __tsCoUnlock(c)
        }
        if __taken == c.__items.count {
            return nil
        }
        __taken += 1
        return c.__items[__taken - 1]
    }
    func makeAsyncIterator() -> AsyncStream<Element> {
        return self
    }
}
func __tsMakeStream<Element>(_ stream: AsyncStream<Element>) -> (stream: AsyncStream<Element>, continuation: __AsyncStreamContinuation<Element>) {
    return (stream: stream, continuation: stream.__continuation)
}
final class __AsyncThrowingStreamContinuation<Element> {
    var __items: [Element] = []
    var __finished = false
    var __error: (any Error)? = nil
    init() {}
    func yield(_ value: Element) {
        __tsCoLock(self)
        if !__finished {
            __items.append(value)
            __tsCoWake(self)
        }
        __tsCoUnlock(self)
    }
    func finish() {
        __tsCoLock(self)
        __finished = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
    func finish(throwing error: any Error) {
        __tsCoLock(self)
        if !__finished {
            __error = error
        }
        __finished = true
        __tsCoWake(self)
        __tsCoUnlock(self)
    }
}
final class AsyncThrowingStream<Element, Failure> {
    let __continuation = __AsyncThrowingStreamContinuation<Element>()
    var __taken = 0
    init(_ build: (__AsyncThrowingStreamContinuation<Element>) -> Void) {
        build(__continuation)
    }
    func next() async throws -> Element? {
        let c = __continuation
        let s = self
        __tsLockWhen(c, { s.__taken < c.__items.count || c.__finished })
        defer {
            __tsCoUnlock(c)
        }
        if __taken == c.__items.count {
            if let e = c.__error {
                c.__error = nil
                throw e
            }
            return nil
        }
        __taken += 1
        return c.__items[__taken - 1]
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
final class TaskGroup<ChildTaskResult: Sendable> {
    var __results: [ChildTaskResult] = []
    var __taken = 0
    var __running = 0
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
        return false
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async -> ChildTaskResult) {
        __starting()
        let g = self
        let child = __Child<ChildTaskResult>(operation)
        __tsStartTask({
            child.__run()
            g.__finished(child)
        }, parallel: __parallel)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async -> ChildTaskResult) -> Bool {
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
    func cancelAll() {}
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
    __tsStartTask({
        t.__run()
        t.__finish()
    }, parallel: __parallel)
    return t
}
final class __VoidAsyncLet {
    var __operation: (() async -> Void)?
    var __done = false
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
        __wait()
    }
    func __value() async {
        __wait()
    }
}
func __tsVoidAsyncLet(__parallel: Bool = false, operation: @escaping () async -> Void) -> __VoidAsyncLet {
    let t = __VoidAsyncLet(operation)
    __tsStartTask({
        t.__run()
        t.__finish()
    }, parallel: __parallel)
    return t
}
final class __ThrowingAsyncLet<T> {
    var __operation: (() async throws -> T)?
    var __outcome: __TaskOutcome<T>? = nil
    var __done = false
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
    __tsStartTask({
        t.__run()
        t.__finish()
    }, parallel: __parallel)
    return t
}
final class __ThrowingVoidAsyncLet {
    var __operation: (() async throws -> Void)?
    var __outcome: __TaskOutcome<Bool>? = nil
    var __done = false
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
    __tsStartTask({
        t.__run()
        t.__finish()
    }, parallel: __parallel)
    return t
}
final class ThrowingTaskGroup<ChildTaskResult: Sendable> {
    var __results: [__TaskOutcome<ChildTaskResult>] = []
    var __taken = 0
    var __running = 0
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
        return false
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async throws -> ChildTaskResult) {
        __starting()
        let g = self
        let child = __ThrowingChild<ChildTaskResult>(operation)
        __tsStartTask({
            child.__run()
            g.__finished(child)
        }, parallel: __parallel)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async throws -> ChildTaskResult) -> Bool {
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
    func waitForAll() async throws {
        __drain()
        while __taken < __results.count {
            _ = try await next()
        }
    }
    func cancelAll() {}
    func makeAsyncIterator() -> ThrowingTaskGroup<ChildTaskResult> {
        return self
    }
}
final class __VoidTaskGroup {
    var __count = 0
    var __taken = 0
    var __running = 0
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
        return false
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async -> Void) {
        __starting()
        let g = self
        let child = __VoidChild(operation)
        __tsStartTask({
            child.__run()
            g.__finished()
        }, parallel: __parallel)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async -> Void) -> Bool {
        addTask(__parallel: __parallel, operation: operation)
        return true
    }
    func waitForAll() async {
        __drain()
        __taken = __count
    }
    func cancelAll() {}
}
final class __VoidThrowingTaskGroup {
    var __results: [__TaskOutcome<Bool>] = []
    var __taken = 0
    var __running = 0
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
        return false
    }
    func addTask(__parallel: Bool = false, operation: @escaping () async throws -> Void) {
        __starting()
        let g = self
        let child = __ThrowingVoidChild(operation)
        __tsStartTask({
            child.__run()
            g.__finished(child)
        }, parallel: __parallel)
    }
    func addTaskUnlessCancelled(__parallel: Bool = false, operation: @escaping () async throws -> Void) -> Bool {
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
    func cancelAll() {}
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
    return try await body(g)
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
    return try await body(g)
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

    /// `task.value` is a call of the task's `__value()`, which waits.
    pub(super) fn throwing_task_value(&mut self, e: &mut Expr) -> Result<()> {
        let ExprKind::Member(base, name, span) = &e.kind else { return Ok(()) };
        if name != "value" || self.user_task || self.type_name_expr(base).is_some() {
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
                callee: Callee::Method(base, "__value".into(), span),
                args: Vec::new(),
                target: CallTarget::Unresolved,
            };
        }
        Ok(())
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
        let t = annotated.or(expected.filter(|t| !has_unknown(*t))).unwrap_or(Type::Void);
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
            body: Block { stmts: vec![Stmt { kind: StmtKind::Expr(value), span }] },
            symbol: String::new(),
            capture_list: Vec::new(),
            captures: Vec::new(),
            param_types: Vec::new(),
            ret_type: Type::Void,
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
        match &mut e.kind {
            ExprKind::Member(b, name, span) if task_static(b) && name == "isCancelled" => {
                let span = *span;
                e.kind = ExprKind::Call {
                    callee: Callee::Name("__tsTaskIsCancelled".into(), span),
                    args: Vec::new(),
                    target: CallTarget::Unresolved,
                };
                return Ok(());
            }
            ExprKind::Call { callee: Callee::Method(b, name, span), args, .. } if task_static(b) => {
                let labels: Vec<Option<&str>> = args.iter().map(|a| a.label.as_deref()).collect();
                let f = match (name.as_str(), labels.as_slice()) {
                    ("sleep", [Some("nanoseconds")]) => "__tsTaskSleep",
                    ("sleep", [Some("for")]) => "__tsTaskSleepFor",
                    ("yield", []) => "__tsTaskYield",
                    ("checkCancellation", []) => "__tsTaskCheckCancellation",
                    _ => return Ok(()),
                };
                let span = *span;
                if f == "__tsTaskSleepFor" {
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
            "withTaskGroup" => Some("TaskGroup"),
            "withThrowingTaskGroup" => Some("ThrowingTaskGroup"),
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

/// `AsyncStream(Int.self) { .. }` becomes `AsyncStream<Int> { .. }`, and
/// `AsyncStream.makeStream(of: Int.self)` becomes
/// `__tsMakeStream(AsyncStream<Int>(__empty: true))`.
fn rewrite_stream(e: &mut Expr) -> Result<Option<()>> {
    let type_of = |x: &Expr| match &x.kind {
        ExprKind::Member(base, m, _) if m == "self" => type_refs::type_ref_of(base),
        _ => None,
    };
    let span = e.span;
    let ExprKind::Call { callee, args, .. } = &mut e.kind else { return Ok(None) };
    match callee {
        Callee::Name(n, nspan) if matches!(n.as_str(), "AsyncStream" | "AsyncThrowingStream") => {
            let Some(t) = args.first().filter(|a| a.label.is_none()).and_then(|a| type_of(&a.value)) else {
                return Ok(None);
            };
            args.remove(0);
            // `bufferingPolicy:` does not matter: nothing is dropped.
            args.retain(|a| a.label.as_deref() != Some("bufferingPolicy"));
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
        Callee::Method(b, m, mspan)
            if m == "makeStream" && matches!(&b.kind, ExprKind::Name(n) if n == "AsyncStream") =>
        {
            let Some(t) = args.iter().find(|a| a.label.as_deref() == Some("of")).and_then(|a| type_of(&a.value)) else {
                return Err(Diagnostic::error(span, "expected the element type, as in 'makeStream(of: Int.self)'"));
            };
            let mspan = *mspan;
            let stream = Expr::new(
                ExprKind::Call {
                    callee: Callee::Type(TypeRef {
                        kind: TypeRefKind::Generic("AsyncStream".into(), vec![t]),
                        span: mspan,
                    }),
                    args: vec![Arg { label: Some("__empty".into()), value: Expr::new(ExprKind::Bool(true), mspan) }],
                    target: CallTarget::Unresolved,
                },
                span,
            );
            *callee = Callee::Name("__tsMakeStream".into(), mspan);
            *args = vec![Arg { label: None, value: stream }];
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
    let mut child = None;
    let mut result = None;
    let mut body = None;
    for a in std::mem::take(args) {
        match a.label.as_deref() {
            Some(l @ ("of" | "returning")) => {
                let t = match &a.value.kind {
                    ExprKind::Member(base, m, _) if m == "self" => type_refs::type_ref_of(base),
                    _ => None,
                };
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
    *name = format!("__tsWith{}", group.trim_start_matches("__"));
    *args = vec![Arg { label: None, value: body }];
    Ok(())
}
