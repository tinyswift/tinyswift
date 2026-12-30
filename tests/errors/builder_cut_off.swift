// expect-error: 8:1: expected a declaration after '@Sum'
@resultBuilder
enum Sum<Number: Numeric> {
    static func buildBlock(_ all: Number...) -> Number { return all[0] }
}
@Sum<Int> func one() -> Int { 1 }
print(one())
@Sum<
