// expect-error: 2:24: a function cannot return a 'Span': a span may not outlive the value it views
func f(_ xs: [Int]) -> Span<Int> {
    return xs.span
}
