// swift-flags: -parse-as-library
// Actors, task groups and async sequences.
actor Bank { enum Failure: Error, Equatable { case short(by: Int) }; private var accounts: [String: Int]; private(set) var log: [String] = []
    init(_ a: [String: Int]) { accounts = a }
    func transfer(_ n: Int, from a: String, to b: String) throws { let has = accounts[a, default: 0]
        guard has >= n else { throw Failure.short(by: n - has) }
        accounts[a]! -= n; accounts[b, default: 0] += n; log.append("\(a)->\(b): \(n)") }
    subscript(name: String) -> Int { accounts[name] ?? 0 }
    nonisolated var kind: String { "bank" } }
@main struct App {
    static func main() async throws {
        let bank = Bank(["a": 10, "b": 0]); print(bank.kind)
        try await bank.transfer(4, from: "a", to: "b")
        do { try await bank.transfer(40, from: "a", to: "b") } catch let e as Bank.Failure where e == .short(by: 34) { print("short", e) }
        print(await bank["a"], await bank["b"], await bank.log)
        let squares = await withTaskGroup(of: (Int, Int).self, returning: [Int: Int].self) { g in for i in 1...4 { g.addTask { (i, i * i) } }; var r: [Int: Int] = [:]; for await (k, v) in g { r[k] = v }; return r }
        print(squares.sorted { $0.key < $1.key }.map { "\($0.key):\($0.value)" }.joined(separator: " "))
        let (stream, cont) = AsyncStream.makeStream(of: Int.self); let t = Task { for i in 0..<5 { cont.yield(i) }; cont.finish() }
        var total = 0; for await x in stream.filter({ $0 % 2 == 0 }).map({ $0 * 10 }) { total += x }; await t.value; print(total)
        let r = await Task { () throws -> Int in try await Task.sleep(for: .milliseconds(1)); throw CancellationError() }.result
        if case .failure(let e) = r { print(e is CancellationError) }
        async let a = bank["a"], b = bank["b"]; print(await a + b)
} }
