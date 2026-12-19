// expect-error: 2:8: type 'V' does not conform to protocol 'Comparable'
struct V: Comparable {
    var x: Int
}
