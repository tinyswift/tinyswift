// expect-error: 5:9: immutable value 'x' may only be initialized once
func f() -> Int {
    let x: Int
    for i in 0..<3 {
        x = i
    }
    return 0
}
print(f())
