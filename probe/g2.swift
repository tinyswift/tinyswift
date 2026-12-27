func bad<T: ~Copyable>(_ x: T) { }
func ok<T: ~Copyable>(_ x: borrowing T, _ f: (borrowing T) -> Void) { f(x); f(x) }
func f() { ok(1) { print(copy $0) } }
f()
