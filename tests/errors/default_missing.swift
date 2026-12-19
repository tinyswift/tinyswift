// expect-error: 5:7: no 'f' accepts the argument labels '(_:b:)'
func f(_ a: Int, b: Int = 2, c: Int) -> Int {
    return a + b + c
}
print(f(1, b: 3))
