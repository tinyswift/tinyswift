import Foundation
// Actors, task groups, async sequences and cancellation in a small pipeline.
struct Job: Sendable, Identifiable { let id: Int; let cost: Int }
enum JobError: Error { case tooExpensive(Int) }
actor Ledger { private var done: [Int: Int] = [:]; private var waiting: [CheckedContinuation<Int, Never>] = []; let goal: Int; init(goal: Int) { self.goal = goal }
    func record(_ j: Job, _ r: Int) { done[j.id] = r; if done.count == goal { waiting.forEach { $0.resume(returning: done.values.reduce(0, +)) }; waiting = [] } }
    func total() async -> Int { if done.count >= goal { return done.values.reduce(0, +) }; return await withCheckedContinuation { waiting.append($0) } }
    nonisolated var name: String { "ledger/\(goal)" } }
func work(_ j: Job) async throws -> Int { try Task.checkCancellation(); guard j.cost < 50 else { throw JobError.tooExpensive(j.id) }; await Task.yield(); return j.cost * j.cost }
func stream(_ n: Int) -> AsyncStream<Job> { AsyncStream { c in for i in 1...n { c.yield(Job(id: i, cost: i * 7)) }; c.finish() } }
let ledger = Ledger(goal: 7); async let sum = ledger.total()
let failed = await withTaskGroup(of: (Int, Result<Int, any Error>).self, returning: [Int].self) { group in
    for await j in stream(8) { group.addTask { do { let r = try await work(j); await ledger.record(j, r); return (j.id, .success(r)) } catch { return (j.id, .failure(error)) } } }
    return await group.reduce(into: []) { if case (let id, .failure(JobError.tooExpensive)) = $1 { $0.append(id) } } }
print(failed.sorted(), await sum, ledger.name)
let t = Task { () -> String in do { try await Task.sleep(for: .seconds(30)); return "slept" } catch is CancellationError { return "cancelled" } }; t.cancel(); print(try await t.value)
var evens: [Int] = []; for await n in stream(6).map({ $0.cost }).filter({ $0 % 2 == 0 }) { evens.append(n) }; print(evens)
do { try await withThrowingTaskGroup(of: Int.self) { g in for c in [10, 99, 20] { g.addTask { try await work(Job(id: c, cost: c)) } }; for try await r in g where r > 1000 { print("never", r) } } } catch JobError.tooExpensive(let id) { print("too expensive", id) }
