struct E: Error {}
func each(_ xs: [Int], _ body: (Int) -> Void) {
    for x in xs { body(x) }
}
// expect-error: 6:14: invalid conversion from throwing function of type '(Int) throws -> ()' to non-throwing function type '(Int) -> ()'
each([1, 2], { x in if x > 1 { throw E() } })
