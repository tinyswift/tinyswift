// expect-error: 7:21: generic type 'Cat' is nested too deeply
struct One {}
struct Two {}
struct Cat<T, U> {}
func grow<T>(_ x: T, _ depth: Int) -> Int {
    if depth == 0 { return 1 }
    return 1 + grow(Cat<T, One>(), depth - 1) + grow(Cat<T, Two>(), depth - 1)
}
print(grow(One(), 3))
