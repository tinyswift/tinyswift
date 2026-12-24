struct H: ~Copyable {
    var n: Int
    consuming func done() {}
    borrowing func peek() -> Int { return n }
}
func take(_ h: consuming H) {}
func look(_ h: borrowing H) {}
struct Box: ~Copyable {
    var h: H
}
func f(_ b: borrowing Box) {
    take(b.h)
}
// expect-error: 12:12: cannot consume noncopyable stored property 'h'
