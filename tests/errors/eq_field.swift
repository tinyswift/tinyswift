// expect-error: 5:8: type 'Item' does not conform to protocol 'Equatable'
struct Tag {
    var name: String
}
struct Item: Equatable {
    var tag: Tag
}
