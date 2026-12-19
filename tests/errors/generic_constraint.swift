// expect-error: 8:7: global function 'biggest' requires that 'P' conform to 'Comparable'
struct P {
    var x: Int
}
func biggest<T: Comparable>(_ a: T, _ b: T) -> T {
    return a > b ? a : b
}
print(biggest(P(x: 1), P(x: 2)).x)
