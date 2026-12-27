// `Array(repeating:count:)` whose element type comes from a local variable.
func row(_ s: String, _ n: Int) -> String {
    let element = s + "!"
    return Array(repeating: element, count: n).joined(separator: " ")
}

func double(_ x: Int) -> [Int] {
    let once = { (y: Int) -> Int in y * 2 }
    let xs = Array(repeating: once(x), count: 2)
    return xs + Array(repeating: x, count: 1)
}

print(row("a", 3))
print(double(4))
print(Array(repeating: "z", count: 2).count)
