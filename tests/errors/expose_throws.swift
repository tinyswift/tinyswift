// expect-error: 3:6: '@_expose(wasm)' functions cannot throw, be async or take 'inout' parameters
@_expose(wasm)
func f() throws -> Int {
    return 1
}
print(try f())
