// expect-error: 5:9: generic parameter 'T' could not be inferred
struct Box<T> {
    var values: [T] = []
}
let b = Box()
