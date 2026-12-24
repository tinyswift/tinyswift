// expect-error: 2:5: a program with '@_expose(wasm)' functions cannot have top-level variables, which only '_start' initializes
var total = 0
@_expose(wasm)
func bump() -> Int {
    total += 1
    return total
}
print(bump())
