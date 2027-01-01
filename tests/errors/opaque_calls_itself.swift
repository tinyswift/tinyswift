// expect-error: 7:28: function declares an opaque return type, but has no return statements in its body from which to infer an underlying type
struct Bag<T>: Sequence {
    var items: [T]
    var count: Int {
        items.count
    }
    func makeIterator() -> some IteratorProtocol<T> {
        print(count)
        makeIterator()
    }
}
let bag = Bag(items: [3, 9, 4])
for x in bag {
    print(x)
}
