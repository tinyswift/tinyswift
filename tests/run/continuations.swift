enum FetchError: Error {
    case missing
}

func legacyFetch(_ id: Int, completion: (Int?) -> Void) {
    completion(id > 0 ? id * 10 : nil)
}

func fetch(_ id: Int) async -> Int {
    return await withCheckedContinuation { continuation in
        legacyFetch(id) { value in
            continuation.resume(returning: value ?? -1)
        }
    }
}

func fetchOrThrow(_ id: Int) async throws -> Int {
    return try await withCheckedThrowingContinuation { (continuation: CheckedContinuation<Int, any Error>) in
        legacyFetch(id) { value in
            if let value {
                continuation.resume(returning: value)
            } else {
                continuation.resume(throwing: FetchError.missing)
            }
        }
    }
}

func notify() async {
    await withCheckedContinuation { (continuation: CheckedContinuation<Void, Never>) in
        print("notified")
        continuation.resume()
    }
}

let a = await fetch(4)
let b: String = await withUnsafeContinuation { c in
    c.resume(returning: "unsafe")
}
print(a, b)
await notify()
do {
    print(try await fetchOrThrow(2))
    print(try await fetchOrThrow(0))
} catch {
    print("error:", error)
}

// Statements around `print`, which is not async and returns nothing.
await print("a")
try await print("b")
await (print("c"))
a > 1 ? print("d") : print("e")
a > 100 ? print("f") : await print("g")
