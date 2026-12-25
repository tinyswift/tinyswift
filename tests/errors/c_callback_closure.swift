// expect-error: 8:22: a C function pointer cannot be formed from a closure that captures context
@_extern(c)
func apply(_ f: @convention(c) (Int64) -> Int64, _ x: Int64) -> Int64

func run() -> Int64 {
    let k: Int64 = 3
    let a = apply(triple, 1)
    return a + apply({ x in x * k }, 2)
}

func triple(_ x: Int64) -> Int64 {
    return x * 3
}
