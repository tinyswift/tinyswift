// expect-error: 2:6: type 'Column' does not conform to protocol 'CodingKey'
enum Column: Double, CodingKey {
    case first = 1
}
