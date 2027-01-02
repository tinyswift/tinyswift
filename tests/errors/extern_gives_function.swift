// expect-error: 2:57: '@_extern(c)' function result of type '(Int32) -> Int' cannot be represented in C
@_extern(c) func take(_ p: UnsafeMutableRawPointer?) -> (_ fd: Int32) -> Int

print(1)
