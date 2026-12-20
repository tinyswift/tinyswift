// expect-error: 2:28: '@_extern(c)' function parameter of type 'String' cannot be represented in C
@_extern(c) func puts(_ s: String) -> Int32
