// expect-error: 6:8: type 'S' does not conform to protocol 'P'
protocol P {
    func load() -> Int
}

struct S: P {
    func load() async -> Int { 1 }
}
