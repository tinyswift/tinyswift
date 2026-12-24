// Tasks whose body throws: their value is read with `try await`.
struct Missing: Error {
    let key: String
}

func lookup(_ key: String) async throws -> Int {
    if key == "b" {
        throw Missing(key: key)
    }
    return key.count * 10
}

let ok = Task {
    try await lookup("a")
}
let bad: Task<Int, any Error> = Task {
    try await lookup("b")
}
let plain: Task<String, Never> = Task {
    "plain"
}

do {
    print(try await ok.value)
    print(try await bad.value)
} catch let e as Missing {
    print("missing", e.key)
} catch {
    print("other")
}
print(await plain.value)

// Fire and forget: the error is dropped.
Task {
    _ = try await lookup("b")
    print("not reached")
}
print("done")
let check = Task {
    _ = try await lookup("b")
}
do {
    try await check.value
} catch {
    print("check failed")
}
