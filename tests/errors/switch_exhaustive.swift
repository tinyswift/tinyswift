enum E { case a, b, c }
func f(_ e: E) {
    switch e {
    case .a: print(1)
    }
}
// expect-error: 3:5: switch must be exhaustive
