// expect-error: 2:13: type 'Node' does not conform to protocol 'Equatable'
final class Node: Equatable {
    var x = 0
}
