// What a continuation gives, known only from what resumes it in the closure
// of another call.

struct Failed: Error {}

func read(_ done: @escaping (Int) -> Void) {
    done(6)
}

func load(_ fails: Bool, _ done: @escaping (Result<[Int], any Error>) -> Void) {
    done(fails ? .failure(Failed()) : .success([5, 7]))
}

print(await withCheckedContinuation { c in read { c.resume(returning: $0) } })
let text = await withCheckedContinuation { c in
    read { n in c.resume(returning: "got \(n)") }
}
print(text)
let list = try await withCheckedThrowingContinuation { c in load(false) { c.resume(with: $0) } }
print(list.count, list)
do {
    _ = try await withCheckedThrowingContinuation { c in load(true) { c.resume(with: $0) } }
} catch {
    print("failed")
}
await withCheckedContinuation { c in read { _ in c.resume() } }
let nothing: Void = await withCheckedContinuation { c in read { _ in c.resume() } }
print(nothing)
