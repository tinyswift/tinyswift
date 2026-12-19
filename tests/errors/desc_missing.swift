// expect-error: 2:8: type 'Money' does not conform to protocol 'CustomStringConvertible'
struct Money: CustomStringConvertible {
    var cents: Int
}
