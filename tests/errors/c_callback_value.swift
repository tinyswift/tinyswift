// expect-error: 7:18: a C function pointer can only be formed from a reference to a 'func' or a literal closure
@_extern(c)
func apply(_ f: @convention(c) (Int64) -> Int64, _ x: Int64) -> Int64

func run() -> Int64 {
    let f = triple
    return apply(f, 1)
}

func triple(_ x: Int64) -> Int64 {
    return x * 3
}
