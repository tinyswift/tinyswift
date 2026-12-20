struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
struct K: ~Copyable, Equatable {}
// expect-error: 8:22: noncopyable struct 'K' cannot conform to 'Equatable' yet
