// expect-error: 6:9: immutable value 'x' may only be initialized once
func f(_ c: Bool) -> Int {
    let x: Int
    x = 1
    if c {
        x = 2
    }
    return x
}
print(f(true))
