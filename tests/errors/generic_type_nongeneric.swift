// expect-error: 5:8: cannot specialize non-generic type 'P'
struct P {
    var x: Int
}
let p: P<Int>? = nil
