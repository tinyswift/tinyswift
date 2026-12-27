import Foundation

func fib(_ n: Int) -> Int {
    return n < 2 ? n : fib(n - 1) + fib(n - 2)
}

func both(_ n: Int) async -> Int {
    async let a = fib(n)
    async let b = fib(n + 1)
    return await a + b
}

final class Box: @unchecked Sendable {
    var value = 0
}

@_cdecl("work_start")
func start(_ n: Int) -> Int {
    let box = Box()
    Task {
        box.value = await both(n)
    }
    print("started")
    return box.value
}

@_cdecl("work_text")
func text(_ n: Int) -> Int {
    var s = ""
    for i in 0..<n {
        s += "\(i),"
    }
    return s.count
}
