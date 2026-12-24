// expect-error: 3:6: '@_expose(wasm)' functions may only take and return integers, floating point, 'Bool', 'String', arrays of those, structs of numbers and 'Bool', and enums whose cases carry at most one number or 'Bool' for now, not '[[Int]]'
@_expose(wasm)
func name(_ s: [[Int]]) -> Int {
    return s.count
}
print(name([[1]]))
