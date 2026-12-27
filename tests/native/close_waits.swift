// swift-flags: -enable-experimental-feature Extern
// Tasks on several threads wait for file descriptors that others close.

@_extern(c) func pipe(_ fds: UnsafeMutablePointer<Int32>) -> Int32
@_extern(c) func close(_ fd: Int32) -> Int32
@_extern(c) func write(_ fd: Int32, _ buf: UnsafePointer<UInt8>, _ count: Int) -> Int
@_extern(c) func ts_co_wait_fd(_ fd: Int, _ events: Int) -> Int
@_extern(c) func ts_co_unwait_fd(_ fd: Int)

/// Two tasks wait for the read end of a pipe, which another ends the waits
/// for; every third time, data arrives just before. Returns whether both
/// waits ended.
func round(_ i: Int) async -> Bool {
    let ends = UnsafeMutablePointer<Int32>.allocate(capacity: 2)
    if pipe(ends) != 0 {
        ends.deallocate()
        return false
    }
    let input = ends[0]
    let output = ends[1]
    ends.deallocate()
    let ended = Counter()
    let waiters = (0..<2).map { _ in
        Task.detached {
            let r = ts_co_wait_fd(Int(input), 1)
            await ended.add()
            return r
        }
    }
    let closer = Task.detached {
        try? await Task.sleep(nanoseconds: UInt64(i % 7) * 20_000)
        if i % 3 == 0 {
            let byte = UnsafeMutablePointer<UInt8>.allocate(capacity: 1)
            byte.pointee = 1
            _ = write(output, UnsafePointer(byte), 1)
            byte.deallocate()
        }
        // More than once, for a task that starts to wait only now. One that
        // missed its wake-up would never end.
        while await ended.count < 2 {
            ts_co_unwait_fd(Int(input))
            try? await Task.sleep(nanoseconds: 10_000)
        }
    }
    await closer.value
    var good = true
    for w in waiters {
        let r = await w.value
        // Without data, only the end of the waits can have woken them.
        if r != 0 && i % 3 != 0 {
            good = false
        }
    }
    _ = close(input)
    _ = close(output)
    return good
}

actor Counter {
    var count = 0

    func add() {
        count += 1
    }
}

var good = 0
for batch in 0..<20 {
    let rounds = (0..<20).map { i in Task.detached { await round(batch * 20 + i) } }
    for r in rounds {
        if await r.value {
            good += 1
        }
    }
}
print("\(good) rounds")
