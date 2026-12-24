// expect-error: 5:23: invalid conversion from 'async' function of type '(Int) async -> Int' to synchronous function type '(Int) -> Int'
func fetch(_ i: Int) async -> Int {
    return i
}
let f: (Int) -> Int = { x in await fetch(x) }
print(f(1))
