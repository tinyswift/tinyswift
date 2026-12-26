// expect-error: 2:30: a function cannot return a 'MutableSpan': a span may not outlive the value it views
func f(_ xs: inout [Int]) -> MutableSpan<Int> {
    return xs.mutableSpan
}
