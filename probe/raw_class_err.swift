final class C {}
func f() { let xs = [C()]; print(xs.span.bytes.byteCount) }
f()
