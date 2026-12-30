// expect-error: 2:10: '@resultBuilder' attribute cannot be applied to this declaration
enum Sum<@resultBuilder: Numeric> {
    static func buildBlock(_ all: Int...) -> Int { return all[0] }
}
