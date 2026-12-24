// expect-error: 2:6: 'rethrows' function must take a throwing function argument
func twice(_ x: Int) rethrows -> Int {
    return x * 2
}
print(twice(2))
