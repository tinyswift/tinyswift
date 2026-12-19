// expect-error: 2:6: conformance of 'Key' to 'Hashable' is not supported yet
enum Key: Hashable {
    case id(Int)
}
