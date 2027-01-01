// Asynchronous sequences whose iterator says what the elements are.
struct Ticks: AsyncSequence {
    let n: Int
    struct AsyncIterator: AsyncIteratorProtocol {
        var i: Int
        mutating func next() async -> Int? {
            guard i > 0 else { return nil }
            await Task.yield()
            defer { i -= 1 }
            return i
        }
    }
    func makeAsyncIterator() -> AsyncIterator { AsyncIterator(i: n) }
}
struct Doubled<Base: AsyncSequence>: AsyncSequence where Base.Element == Int {
    let base: Base
    struct AsyncIterator: AsyncIteratorProtocol {
        var it: Base.AsyncIterator
        mutating func next() async throws -> String? { try await it.next().map { "\($0 * 2)" } }
    }
    func makeAsyncIterator() -> AsyncIterator { AsyncIterator(it: base.makeAsyncIterator()) }
}
var sum = 0
for await t in Ticks(n: 5).filter({ $0 % 2 == 1 }).map({ $0 * 10 }) { sum += t }
print(sum, await Ticks(n: 4).reduce(0, +), await Ticks(n: 4).contains(2))
for try await s in Doubled(base: Ticks(n: 3)) { print(s) }
