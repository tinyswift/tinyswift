func two<T: ~Copyable>(_ x: consuming T, _ f: (consuming T) -> Void) { f(x); f(x) }
func f() { two(1) { print($0) } }
f()
