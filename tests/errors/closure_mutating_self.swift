struct Counter {
    var n = 0
    mutating func later() -> () -> Int {
        return { self.n }
    }
}
// expect-error: 4:18: escaping closure captures mutating 'self' parameter
