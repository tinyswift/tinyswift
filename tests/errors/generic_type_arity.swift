// expect-error: 5:8: generic type 'Box' specialized with too many type parameters (got 2, but expected 1)
struct Box<T> {
    var value: T
}
let b: Box<Int, Int>? = nil
