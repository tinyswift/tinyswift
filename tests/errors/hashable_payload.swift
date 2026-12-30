// expect-error: 2:6: type 'Key' does not conform to protocol 'Hashable'
enum Key: Hashable {
    case plain(Plain)
}
struct Plain {}
