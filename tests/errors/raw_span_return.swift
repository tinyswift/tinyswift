// expect-error: 2:24: a function cannot return a 'RawSpan': a span may not outlive the value it views
func f(_ xs: [Int]) -> RawSpan {
    return xs.span.bytes
}
print(f([1]).byteCount)
