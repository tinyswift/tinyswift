struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
func f(_ h: H) {}
// expect-error: 8:13: parameter of noncopyable type 'H' must specify ownership
