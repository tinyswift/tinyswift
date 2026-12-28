// expect-error: 3:16: static stored properties not supported in generic types
extension Array {
    static let limit = 3
}
