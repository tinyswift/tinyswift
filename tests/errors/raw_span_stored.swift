// expect-error: 3:12: stored property 'r' of 'Escapable'-conforming struct 'S' has non-Escapable type 'RawSpan'
struct S {
    var r: RawSpan
}
