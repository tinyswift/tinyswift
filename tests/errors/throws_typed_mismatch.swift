// expect-error: 5:5: thrown expression type 'B' cannot be converted to error type 'A'
struct A: Error {}
struct B: Error {}
func f() throws(A) {
    throw B()
}
