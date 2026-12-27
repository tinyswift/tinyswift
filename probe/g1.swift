struct B<T: ~Copyable>: ~Copyable { var v: T
  init(_ v: consuming T) { self.v = v }
  func get() -> T { v }
}
func pass<T: ~Copyable>(_ x: consuming T) -> T { x }
func f() { let b = B(1); print(b.v) }
f()
