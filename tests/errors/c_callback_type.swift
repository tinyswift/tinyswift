// expect-error: 3:32: C function pointer type '(UnsafeMutablePointer<Int>) -> Int' cannot be represented in C
@_extern(c)
func visit(_ f: @convention(c) (UnsafeMutablePointer<Int>) -> Int)
