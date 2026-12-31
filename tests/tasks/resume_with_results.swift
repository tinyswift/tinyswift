// `resume(with:)` of continuations.
struct Refused: Error {}

func ask(_ n: Int, done: @escaping @Sendable (Result<Int, Refused>) -> Void) {
    Task { done(n > 0 ? .success(n * 2) : .failure(Refused())) }
}
func answer(_ n: Int) async throws -> Int {
    try await withCheckedThrowingContinuation { c in
        ask(n) { c.resume(with: $0) }
    }
}
func plain() async -> String {
    await withCheckedContinuation { c in c.resume(with: .success("plain")) }
}
func nothing(_ fails: Bool) async throws {
    try await withCheckedThrowingContinuation { (c: CheckedContinuation<Void, any Error>) in
        c.resume(with: fails ? .failure(Refused()) : .success(()))
    }
}
print(try await answer(4), await plain())
do {
    print(try await answer(0))
} catch {
    print("refused", error is Refused)
}
try await nothing(false)
print((try? await nothing(true)) == nil)
