// expect-error: 3:18: '@_extern(c)' operators are not supported yet
// The name would not be one of C.
@_extern(c) func +(_ a: UnsafeRawPointer?, _ b: Int32) -> Int32
