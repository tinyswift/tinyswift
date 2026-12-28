// An attribute is no name.
// expect-error: 3:26: expected parameter name after '_'
@_extern(c) func close(_ @_extern: Int32) -> Int32
print(close(1))
