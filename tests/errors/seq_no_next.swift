// expect-error: 2:8: type 'Gen' does not conform to protocol 'IteratorProtocol'
struct Gen: IteratorProtocol {
    var x: Int
}
