// Numbers that several tasks count with.
import Synchronization

final class Stats: Sendable {
    let hits = Atomic<Int>(0)
    let most = Atomic(0)
    let ready = Atomic<Bool>(false)
}
let stats = Stats()
await withTaskGroup(of: Void.self) { group in
    for i in 1...8 {
        group.addTask {
            for _ in 0..<1000 {
                stats.hits.add(1, ordering: .relaxed)
            }
            stats.most.max(i * 10, ordering: .relaxed)
        }
    }
}
stats.ready.store(true, ordering: .releasing)
print(stats.hits.load(ordering: .relaxed), stats.most.load(ordering: .sequentiallyConsistent))
print(stats.ready.load(ordering: .acquiring), stats.ready.logicalXor(true, ordering: .relaxed))

let small = Atomic<UInt8>(250)
let r = small.wrappingAdd(10, ordering: .acquiringAndReleasing)
print(r.oldValue, r.newValue)
let (done, was) = small.compareExchange(expected: 4, desired: 9, ordering: .sequentiallyConsistent)
print(done, was, small.load(ordering: .relaxed))
let again = small.compareExchange(
    expected: 4, desired: 1, successOrdering: .acquiring, failureOrdering: .relaxed)
print(again.exchanged, again.original, small.exchange(0b1100, ordering: .relaxed))
small.bitwiseOr(0b0011, ordering: .relaxed)
small.bitwiseAnd(0b0110, ordering: .relaxed)
print(small.subtract(1, ordering: .relaxed).newValue, small.min(3, ordering: .relaxed).newValue)
