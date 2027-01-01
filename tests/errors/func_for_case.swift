// expect-error: 5:14: expected function name, found '('
func k(_ p: (Int?, Bool)) -> Int {
    switch p {
    case (1, _): return 1
        func (.some, true): return 2
    case (.some, false): return 3
    case (nil, _): return 4
    }
}
