// expect-error: 3:6: '@_expose(wasm)' functions may only take and return integers, floating point, 'Bool', 'String' and arrays of numbers or 'Bool' for now, not '[String]'
@_expose(wasm)
func name(_ s: [String]) -> Int {
    return s.count
}
print(name(["a"]))
