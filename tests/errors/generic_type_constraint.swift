// expect-error: 8:9: type 'P' does not conform to protocol 'Comparable'
struct P {
    var x: Int
}
struct Sorted<T: Comparable> {
    var items: [T]
}
let s = Sorted<P>(items: [])
