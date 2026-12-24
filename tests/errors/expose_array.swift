// expect-error: 3:6: '@_expose(wasm)' functions may only take and return integers, floating point, 'Bool' and 'String' for now, not '[Int]'
@_expose(wasm)
func name(_ s: [Int]) -> Int {
    return s.count
}
print(name([1]))
