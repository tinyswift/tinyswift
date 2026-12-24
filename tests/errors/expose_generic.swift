// expect-error: 3:6: '@_expose(wasm)' cannot export a generic function
@_expose(wasm)
func id<T>(_ x: T) -> T { x }
print(id(1))
