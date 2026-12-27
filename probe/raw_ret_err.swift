func f(_ xs: [Int]) -> RawSpan { return xs.span.bytes }
struct S { var r: RawSpan }
f([1])
