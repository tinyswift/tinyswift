func dup<T: ~Copyable>(_ x: borrowing T) { let y = x; _ = y }
func f() { dup(1) }
f()
